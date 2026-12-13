-- | Shared Sleep consolidation engine for both multi-stage
-- @fisher search --wake-sleep@ campaigns and standalone / scheduled
-- @fisher sleep@ runs.
--
-- Consolidates one or more projects across three fault-isolated steps:
--
-- 1. Lessons: mines mistakes from @runs.db@ via "Fisher.Learn.Mine"
--    ('mineRunWithGate' when 'slRunId' is 'Just', else 'mineSince'),
--    promoting/retiring lessons and regenerating @.fisher/lessons.md@ and
--    the global lessons file (skipped under 'slDryRun' or @slMineLessons = False@).
-- 2. Policy: loads fresh arm statistics ("Fisher.Learn.Stats"), recomputes
--    the per-shape 'Policy' ("Fisher.Learn.Policy"), records human-readable
--    diffs via 'policyDiff', and writes the policy atomically unless 'slDryRun'.
-- 3. Drift: computes the ATC role-drift summary ("Fisher.Learn.Drift") for
--    ONLY the specified run when 'slRunId' is 'Just' (so historical runs in
--    @runs.db@ never skew stage-to-stage planning) or project-wide via
--    'scoreRunlog' when 'slRunId' is 'Nothing'. Zero-turn runs always yield
--    'Nothing' for 'pssDriftRde' and 'pssDriftRc'.
--
-- Finally, writes a persistent JSON 'SleepReport' digest atomically under
-- @$FISHER_HOME/fisher/sleep/@ unless 'slDryRun' is 'True'.
module Fisher.Learn.Sleep
  ( SleepOpts (..)
  , defaultSleepOpts
  , SleepEnv (..)
  , ProjectSleepSummary (..)
  , SleepReport (..)
  , sleepDir
  , writeSleepReport
  , discoverProjectRoots
  , runProjectSleep
  , runSleep
  , renderSleepReportLines
  ) where

import Control.Exception (IOException, SomeAsyncException, SomeException, displayException, fromException, throwIO, try)
import Control.Monad (forM, unless)
import Data.Aeson (ToJSON (..), Value (..), object, (.=))
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (nub, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Scientific (toBoundedInteger, toRealFloat)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Numeric (showFFloat)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Fisher.Atomic (atomicWriteFile)
import Fisher.Config (getPath, lessonsAutoJudged)
import Fisher.LLM.Embed (BehaviorEncoder)
import Fisher.Learn.Drift
  ( DriftSummary (..)
  , EpisodeInput (..)
  , loadSearchEpisode
  , loadSingleRunEpisode
  , scoreEpisodeWith
  , scoreRunlog
  , summarizeEpisodes
  )
import Fisher.Learn.Lessons (Limits (..), defaultLimits)
import Fisher.Learn.Mine (MineEnv (..), MineReport (..), mineReportJson, mineRunWithGate, mineSince)
import Fisher.Learn.Policy (Defaults (..), Policy (..), computePolicy, policyDiff, policyPath, readPolicy, writePolicy)
import Fisher.Learn.Stats (loadStats, tableShapes)
import Fisher.Lessons.File (loadTemplates)
import Fisher.Role (Role)
import Fisher.Role.Agent (AskGate)
import Fisher.Role.Contract (defaultWeights)
import Fisher.Role.Subspace (RoleOps)
import Fisher.Runlog (RunKind (..), RunRow (..), Runlog, getRun, listRuns, projectKeyOf)
import Fisher.Search.GraphJobs (Ask)

-- | Controls what a Sleep consolidation pass runs and whether it mutates disk.
data SleepOpts = SleepOpts
  { slSince :: !(Maybe Double)
  -- ^ POSIX timestamp cutoff ('Nothing' = all unmined/recent runs)
  , slRunId :: !(Maybe Text)
  -- ^ When 'Just' @rid@ (in-campaign Sleep), mine and drift-score ONLY that run;
  -- when 'Nothing' (standalone/scheduled Sleep), mine via 'mineSince' and
  -- score via 'scoreRunlog'
  , slDryRun :: !Bool
  -- ^ When 'True', report what would be consolidated without mutating
  -- lessons, policy, or sleep-digest files
  , slUseJudge :: !Bool
  -- ^ Allow LLM Judge during mining ('False' under @--no-judge@ or when
  -- 'seJudge' is 'Nothing')
  , slMineLessons :: !Bool
  -- ^ 'False' under @--no-lessons@
  , slUpdatePolicy :: !Bool
  -- ^ 'False' under @--no-learn@
  }
  deriving (Eq, Show)

-- | Default Sleep options: mine lessons with judge (when available), update
-- policy, score drift, and persist the JSON digest.
defaultSleepOpts :: SleepOpts
defaultSleepOpts =
  SleepOpts
    { slSince = Nothing
    , slRunId = Nothing
    , slDryRun = False
    , slUseJudge = True
    , slMineLessons = True
    , slUpdatePolicy = True
    }

-- | Injectable environment for running Sleep consolidation offline or live.
data SleepEnv = SleepEnv
  { seRunlog :: !Runlog
  , seHome :: !FilePath
  , seConfig :: !Value
  , seNow :: !(IO Double)
  , seDefaults :: !Defaults
  , seJudge :: !(Maybe Ask)
  , seAskGate :: !(Maybe AskGate)
  , seEncoder :: !BehaviorEncoder
  , seRoleOps :: !(Maybe (Map Role RoleOps))
  }

-- | Per-project outcome of one Sleep consolidation pass.
data ProjectSleepSummary = ProjectSleepSummary
  { pssProjectKey :: !Text
  , pssProjectRoot :: !(Maybe FilePath)
  , pssMineReport :: !(Maybe MineReport)
  , pssPolicyChanges :: ![Text]
  -- ^ Human-readable policy diff lines from 'policyDiff'
  , pssDriftRde :: !(Maybe Double)
  -- ^ 'Nothing' when 'pssDriftTurns' == 0
  , pssDriftRc :: !(Maybe Double)
  -- ^ Canonical @0..100@ percentage (matching 'dsRc'); 'Nothing' when 'pssDriftTurns' == 0
  , pssDriftTurns :: !Int
  , pssWarnings :: ![Text]
  }
  deriving (Eq, Show)

instance ToJSON ProjectSleepSummary where
  toJSON s =
    object
      [ "project_key" .= pssProjectKey s
      , "project_root" .= pssProjectRoot s
      , "mine_report" .= fmap mineReportJson (pssMineReport s)
      , "policy_changes" .= pssPolicyChanges s
      , "drift_rde" .= pssDriftRde s
      , "drift_rc" .= pssDriftRc s
      , "drift_turns" .= pssDriftTurns s
      , "warnings" .= pssWarnings s
      ]

-- | Top-level Sleep consolidation report persisted as JSON under 'sleepDir'.
data SleepReport = SleepReport
  { srTimestamp :: !Double
  , srDryRun :: !Bool
  , srProjects :: ![ProjectSleepSummary]
  , srDigestPath :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

instance ToJSON SleepReport where
  toJSON r =
    object
      [ "timestamp" .= srTimestamp r
      , "dry_run" .= srDryRun r
      , "projects" .= srProjects r
      , "digest_path" .= srDigestPath r
      ]

-- | @$FISHER_HOME/fisher/sleep@.
sleepDir :: FilePath -> FilePath
sleepDir home = home </> "fisher" </> "sleep"

-- | Atomically write a 'SleepReport' JSON digest under
-- @$FISHER_HOME/fisher/sleep/<YYYYMMDD-HHMMSS>.json@ (appending a numeric
-- suffix on filename collision). Catches 'IOException' and returns 'Left'.
writeSleepReport :: FilePath -> SleepReport -> IO (Either Text FilePath)
writeSleepReport home rep = do
  let dir = sleepDir home
      stamp = formatTime defaultTimeLocale "%Y%m%d-%H%M%S" (posixSecondsToUTCTime (realToFrac (srTimestamp rep)))
  res <- try @IOException $ do
    path <- uniqueDigestPath dir stamp
    let rep' = rep {srDigestPath = Just path}
    atomicWriteFile ".sleep_.tmp" path (LBS.toStrict (A.encode rep'))
    pure path
  pure $ case res of
    Left e -> Left (T.pack (displayException e))
    Right p -> Right p

uniqueDigestPath :: FilePath -> String -> IO FilePath
uniqueDigestPath dir stamp = go (0 :: Int)
  where
    go idx = do
      let candidate = dir </> (if idx == 0 then stamp <> ".json" else stamp <> "-" <> show idx <> ".json")
      exists <- doesFileExist candidate
      if exists then go (idx + 1) else pure candidate

-- | Scan 'SearchRun' and 'LaunchRun' rows in @runs.db@ (optionally since a
-- POSIX timestamp) for distinct @(projectKeyOf root, root)@ pairs where
-- 'rrProject' is 'Just' a non-empty path.
discoverProjectRoots :: Runlog -> Maybe Double -> IO [(Text, FilePath)]
discoverProjectRoots rl mSince = do
  searchRows <- listRuns rl mSince Nothing (Just SearchRun) 0
  launchRows <- listRuns rl mSince Nothing (Just LaunchRun) 0
  let rows = sortOn (\r -> (rrStartedAt r, rrId r)) (searchRows <> launchRows)
      pairs =
        [ (projectKeyOf root, root)
        | r <- rows
        , Just root <- [rrProject r]
        , not (null root)
        ]
  pure (dedupByKey Set.empty pairs)
  where
    dedupByKey _ [] = []
    dedupByKey seen ((k, p) : rest)
      | Set.member k seen = dedupByKey seen rest
      | otherwise = (k, p) : dedupByKey (Set.insert k seen) rest

-- | Run Sleep consolidation (lessons, policy, drift) for one project.
runProjectSleep :: SleepEnv -> SleepOpts -> (Text, FilePath) -> IO ProjectSleepSummary
runProjectSleep env opts target = do
  now <- seNow env
  runProjectSleepAt now env opts target

runProjectSleepAt :: Double -> SleepEnv -> SleepOpts -> (Text, FilePath) -> IO ProjectSleepSummary
runProjectSleepAt now env opts (projKey, root) = do
  warnsRef <- newIORef ([] :: [Text])
  let addWarn msg = modifyIORef' warnsRef (<> [msg])
      cfg = seConfig env
      rl = seRunlog env

  -- Step 1: Lessons mining
  mMine <-
    if slMineLessons opts && not (slDryRun opts) && lessonsEnabled cfg
      then guardedStep addWarn "lessons" Nothing $ do
        templates <- loadTemplates (seHome env) >>= either (\e -> addWarn ("no templates: " <> e) >> pure []) pure
        let (runCap, dayCap) = judgeCapsCfg cfg
            mJudge = if slUseJudge opts && lessonsJudgeEnabled cfg then seJudge env else Nothing
            menv =
              MineEnv
                { meRunlog = rl
                , meNow = now
                , meFisherHome = seHome env
                , meRoot = root
                , meProjectKey = projKey
                , meJudge = mJudge
                , meRunCap = runCap
                , meDayCap = dayCap
                , meCallCap = judgeCallsCfg cfg
                , meJudgeTimeout = 90
                , meJudgeBudget = 300
                , meLimits = lessonsLimitsCfg cfg
                , meTemplates = templates
                , meWarn = addWarn
                }
        rep <- case slRunId opts of
          Just rid -> mineRunWithGate (seAskGate env) menv rid False
          Nothing -> mineSince menv (slSince opts) False
        pure (Just rep)
      else pure Nothing

  -- Step 2: Policy recomputation & diff
  policyChanges <-
    if slUpdatePolicy opts
      then guardedStep addWarn "policy" [] $ do
        let pPath = policyPath (seHome env) projKey
        prevPol <-
          readPolicy pPath >>= \case
            Left err -> addWarn ("policy read: " <> err) >> pure Nothing
            Right mp -> pure mp
        st <- loadStats rl projKey
        let shapes = nub (tableShapes st <> maybe [] (Map.keys . pShapes) prevPol)
            newPol = computePolicy now projKey (seDefaults env) st shapes
            diffs = map formatPolicyChange (policyDiff prevPol newPol)
        unless (slDryRun opts) $ writePolicy pPath newPol
        pure diffs
      else pure []

  -- Step 3: ATC role-drift scoring
  (mRde, mRc, turns) <- guardedStep addWarn "drift" (Nothing, Nothing, 0) $ do
    ds <- case slRunId opts of
      Just rid ->
        getRun rl rid >>= \case
          Nothing -> do
            addWarn ("drift: run " <> rid <> " not found")
            pure (summarizeEpisodes Nothing [] 0)
          Just row -> do
            ep <-
              if rrKind row `elem` [SearchRun, BenchImport, ImportRun]
                then loadSearchEpisode rl row
                else loadSingleRunEpisode rl row
            if null (eiTurns ep)
              then pure (summarizeEpisodes Nothing [] 1)
              else do
                ed <- scoreEpisodeWith defaultWeights (seEncoder env) (seRoleOps env) Nothing ep
                pure (summarizeEpisodes Nothing [ed] 0)
      Nothing ->
        scoreRunlog rl defaultWeights (seEncoder env) (seRoleOps env) (slSince opts) (Just projKey) Nothing Nothing Nothing Nothing
    pure (driftMetrics ds)

  warns <- readIORef warnsRef
  pure
    ProjectSleepSummary
      { pssProjectKey = projKey
      , pssProjectRoot = if null root then Nothing else Just root
      , pssMineReport = mMine
      , pssPolicyChanges = policyChanges
      , pssDriftRde = mRde
      , pssDriftRc = mRc
      , pssDriftTurns = turns
      , pssWarnings = warns
      }

-- | Run Sleep consolidation across all target projects and persist the JSON
-- digest under @$FISHER_HOME/fisher/sleep/@ unless 'slDryRun' is 'True'.
runSleep :: SleepEnv -> SleepOpts -> [(Text, FilePath)] -> IO SleepReport
runSleep env opts targets = do
  now <- seNow env
  summaries <- forM targets (runProjectSleepAt now env opts)
  let rep0 =
        SleepReport
          { srTimestamp = now
          , srDryRun = slDryRun opts
          , srProjects = summaries
          , srDigestPath = Nothing
          }
  if slDryRun opts
    then pure rep0
    else
      writeSleepReport (seHome env) rep0 >>= \case
        Right path -> pure rep0 {srDigestPath = Just path}
        Left _ -> pure rep0

-- | Render a concise, human-readable summary of a 'SleepReport'.
renderSleepReportLines :: SleepReport -> [Text]
renderSleepReportLines rep =
  [ "sleep consolidation (" <> utcStamp (srTimestamp rep) <> (if srDryRun rep then ", dry-run" else "") <> ")" ]
    <> ( if null (srProjects rep)
           then ["  (no projects consolidated)"]
           else concatMap renderProject (srProjects rep)
       )
    <> ["digest: " <> T.pack p | Just p <- [srDigestPath rep]]
  where
    renderProject s =
      let label = maybe (pssProjectKey s) T.pack (pssProjectRoot s)
          lessonLine = case pssMineReport s of
            Nothing -> "  lessons: skipped"
            Just mr ->
              "  lessons: mined=" <> tshow (mrMined mr)
                <> " judged=" <> tshow (mrJudged mr)
                <> " unjudged=" <> tshow (mrUnjudged mr)
                <> " promoted=" <> tshow (length (mrPromoted mr))
                <> " retired=" <> tshow (length (mrRetired mr))
          policyLines = case pssPolicyChanges s of
            [] -> ["  policy: no changes"]
            cs -> ("  policy: " <> tshow (length cs) <> " change(s)") : map ("    " <>) cs
          driftLine
            | pssDriftTurns s <= 0 = "  drift: no turns scored"
            | otherwise =
                "  drift: turns=" <> tshow (pssDriftTurns s)
                  <> " RDE=" <> maybe "-" (fixed 3) (pssDriftRde s)
                  <> " RC=" <> maybe "-" (\x -> fixed 1 x <> "%") (pssDriftRc s)
          warnLines = map ("  warning: " <>) (pssWarnings s)
       in ("project " <> label <> " (" <> pssProjectKey s <> ")")
            : lessonLine
            : policyLines
            <> [driftLine]
            <> warnLines

-- ---------------------------------------------------------------------------
-- Internal helpers

driftMetrics :: DriftSummary -> (Maybe Double, Maybe Double, Int)
driftMetrics ds
  | dsTotalTurns ds <= 0 = (Nothing, Nothing, 0)
  | otherwise = (Just (dsRde ds), Just (dsRc ds), dsTotalTurns ds)

guardedStep :: (Text -> IO ()) -> Text -> a -> IO a -> IO a
guardedStep warn what dflt act =
  try act >>= \case
    Right x -> pure x
    Left e
      | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
      | otherwise -> do
          warn (what <> ": " <> T.take 300 (T.pack (displayException (e :: SomeException))))
          pure dflt

formatPolicyChange :: (Text, Text, Value, Value) -> Text
formatPolicyChange (sh, knob, o, n) =
  sh <> " " <> knob <> ": " <> jsonCompact o <> " -> " <> jsonCompact n

jsonCompact :: Value -> Text
jsonCompact = TE.decodeUtf8 . LBS.toStrict . A.encode

lessonsEnabled :: Value -> Bool
lessonsEnabled cfg = getPath ["fisher", "lessons", "enabled"] cfg /= Just (Bool False)

lessonsJudgeEnabled :: Value -> Bool
lessonsJudgeEnabled cfg = getPath ["fisher", "lessons", "judge"] cfg /= Just (Bool False)

judgeCapsCfg :: Value -> (Double, Double)
judgeCapsCfg cfg = (dollars "judge_cap_usd" 0.25, dollars "judge_day_cap_usd" 2.0)
  where
    dollars k d = case getPath ["fisher", "lessons", k] cfg of
      Just (Number n) | n >= 0 -> toRealFloat n
      _ -> d

judgeCallsCfg :: Value -> Int
judgeCallsCfg cfg = case getPath ["fisher", "lessons", "judge_calls"] cfg of
  Just (Number n) | Just m <- toBoundedInteger n, m >= 0 -> m
  _ -> 20

lessonsLimitsCfg :: Value -> Limits
lessonsLimitsCfg cfg =
  defaultLimits
    { lMax = case getPath ["fisher", "lessons", "max"] cfg of
        Just (Number n) | Just m <- toBoundedInteger n, m > 0 -> m
        _ -> lMax defaultLimits
    , lAutoJudged = lessonsAutoJudged cfg
    }

utcStamp :: Double -> Text
utcStamp t = T.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M UTC" (posixSecondsToUTCTime (realToFrac t)))

fixed :: Int -> Double -> Text
fixed k x = T.pack (showFFloat (Just k) x "")

tshow :: Show a => a -> Text
tshow = T.pack . show
