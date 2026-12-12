-- | @fisher learn stats|show|diff|reset@: the learned search policy
-- ("Fisher.Learn.Policy") and the statistics behind it
-- ("Fisher.Learn.Stats"), for a project: @--project P@, else the Lake
-- project the working directory is in (the working directory itself when
-- none), as @fisher search@ finds it.
--
-- * @stats [--shape S]@: per knob (backends, tiers, tactics) a table of
--   arm, attempts, closes, smoothed rate, dollars per close and closes per
--   hour, at the shape's level (with @--shape@) and the project's; the
--   arms in the order the policy would put them, then any others seen.
-- * @show@: the policy file, each shape's orders and budget with its
--   evidence.
-- * @diff@: what recomputing the policy now would change in the file
--   ('policyDiff'); it writes nothing.
-- * @reset@: deletes the policy file (the next search starts from the
--   configured order and recomputes it).
--
-- The policy's bounds are the unflagged configuration's, as the search
-- saves it ('savedDefaults'). Reading never makes a run log that is not
-- there; an empty one prints the import hint.
module Fisher.Cli.Learn
  ( LearnCmd (..)
  , LearnEnv (..)
  , learnParser
  , runLearn
  , projectRootFor
  ) where

import Control.Exception (IOException, SomeAsyncException, SomeException, displayException, finally, fromException, throwIO, try)
import Control.Monad (forM_)
import Data.Aeson (Value (..))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Scientific (toRealFloat)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Numeric (showFFloat)
import System.Directory (doesFileExist, removeFile)
import System.FilePath (isAbsolute, normalise, (</>))

import Options.Applicative

import Fisher.Cli.Drift (openCacheSafely, showDriftSummaryLines, withDriftScorer)
import Fisher.Cli.Runs (emptyHint, parseSince)
import Fisher.Cli.Search (lakeRoot, policyShapes, savedDefaults)
import Fisher.LLM.Embed (BehaviorEncoder (..), EmbedConfig (..), parseEmbedConfig)
import Fisher.LLM.Http (Transport)
import Fisher.Learn.Bases
  ( BuildReport (..)
  , buildAndSaveBases
  , defaultSeedBytes
  , listInstalledBases
  , roleBasesDir
  , roleBasesPath
  )
import Fisher.Learn.Drift
  ( DriftSummary (..)
  , EpisodeInput (..)
  , loadSearchEpisode
  , loadSingleRunEpisode
  , scoreEpisodesBatchWith
  , scoreRunlogWith
  , summarizeEpisodes
  )
import Fisher.Learn.Policy
import Fisher.Learn.Stats
import Fisher.Role (Role, roleName)
import Fisher.Role.Contract (DriftWeights (..), defaultWeights)
import Fisher.Role.Subspace (Mat (..), RoleBases (..), RoleOps)
import Fisher.Runlog

data LearnCmd
  = LStats (Maybe FilePath) (Maybe Text)
  -- ^ project, shape
  | LShow (Maybe FilePath)
  | LDiff (Maybe FilePath)
  | LReset (Maybe FilePath)
  | LDrift (Maybe FilePath) (Maybe Text) (Maybe Text) (Maybe Text) (Maybe Text) (Maybe Text) (Maybe Double) Bool Bool
  -- ^ project, since, kind, backend, model, baseline, baseline-rc, no-embed, json
  | LBasesBuild (Maybe FilePath) Bool
  -- ^ seed file, force
  | LBasesShow
  deriving (Eq, Show)

-- | The run log, the Fisher home (where the policy files are), the
-- working directory, the configuration (for the tiers and embeddings),
-- the clock, how to print, HTTP transport factory, and env lookup.
data LearnEnv = LearnEnv
  { leRunlogPath :: FilePath
  , leFisherHome :: FilePath
  , leCwd :: FilePath
  , leConfig :: Value
  , leNow :: IO Double
  , lePut :: Text -> IO ()
  , leTransport :: IO Transport
  , leLookupEnv :: Text -> IO (Maybe Text)
  }

-- | The project's root: the given path (from the working directory), else
-- the Lake project above the working directory, else the working
-- directory.
projectRootFor :: FilePath -> Maybe FilePath -> IO FilePath
projectRootFor cwd = \case
  Just p -> pure (normalise (if isAbsolute p then p else cwd </> p))
  Nothing -> fromMaybe cwd <$> lakeRoot (cwd </> ".")

runLearn :: LearnEnv -> LearnCmd -> IO ()
runLearn env = \case
  LStats project shape -> do
    root <- projectRootFor (leCwd env) project
    let key = projectKeyOf root
    put ("project " <> T.pack root <> " (" <> key <> ")")
    withLog $ \case
      Nothing -> put tableHeader >> put emptyHint
      Just rl -> do
        anyRun <- listRuns rl Nothing Nothing Nothing 1
        if null anyRun
          then put tableHeader >> put emptyHint
          else do
            st <- loadStats rl key
            at <- leNow env
            let levels = [("shape " <> s, s, LShape) | Just s <- [shape]] <> [("project", "*", LProject)]
                pol = computePolicy at key defaults st (map (\(_, s, _) -> s) levels)
            forM_ [minBound .. maxBound] $ \knob ->
              forM_ levels $ \(label, sh, lvl) -> do
                put ""
                put (renderKnob knob <> " (" <> label <> ")")
                put tableHeader
                case statsTable st lvl sh knob (knobArms knob (policyFor pol sh)) of
                  [] -> put "  (none)"
                  rows -> forM_ rows (put . statsRow)
  LShow project -> do
    root <- projectRootFor (leCwd env) project
    let path = policyPath (leFisherHome env) (projectKeyOf root)
    readPolicy path >>= \case
      Left e -> put ("fisher learn: " <> e)
      Right Nothing -> put "no policy for this project"
      Right (Just p) -> do
        put ("policy " <> T.pack path <> " (computed " <> date (pComputedAt p) <> ")")
        forM_ (Map.toList (pShapes p)) $ \(sh, gp) -> do
          put ""
          put ("shape " <> sh)
          put ("  backends " <> list (gpBackends gp))
          put ("  tiers " <> list (gpTiers gp))
          put ("  tactics " <> list (gpTactics gp))
          put ("  attempt_secs " <> maybe "the configured budget" (T.pack . show) (gpAttemptSecs gp))
          mapM_ put (evidenceLines (gpEvidence gp))
  LDiff project -> do
    root <- projectRootFor (leCwd env) project
    let key = projectKeyOf root
        path = policyPath (leFisherHome env) key
    prev <- readPolicy path >>= \case
      Left e -> put ("fisher learn: ignoring " <> e) >> pure Nothing
      Right p -> pure p
    st <- withLog $ \case
      Nothing -> pure emptyStats
      Just rl -> loadStats rl key
    at <- leNow env
    let new = computePolicy at key defaults st (policyShapes [] st prev)
    case policyDiff prev new of
      [] -> put "no changes"
      changes -> forM_ changes $ \(sh, knob, o, n) -> put (sh <> " " <> knob <> ": " <> json o <> " -> " <> json n)
  LReset project -> do
    root <- projectRootFor (leCwd env) project
    let path = policyPath (leFisherHome env) (projectKeyOf root)
    there <- doesFileExist path
    if there
      then removeFile path >> put ("removed " <> T.pack path)
      else put "no policy"
  LDrift mProject mSince mKind mBackend mModel mBaseline mBaselineRc noEmbed emitJson ->
    runLearnDrift env mProject mSince mKind mBackend mModel mBaseline mBaselineRc noEmbed emitJson
  LBasesBuild mSeed force ->
    runBasesBuild env mSeed force
  LBasesShow ->
    runBasesShow env
  where
    put = lePut env
    defaults = savedDefaults (leConfig env)
    -- the log when there is one (never made here); one that cannot be
    -- opened is one line and reads as absent
    withLog :: (Maybe Runlog -> IO a) -> IO a
    withLog k = do
      there <- doesFileExist (leRunlogPath env)
      if not there
        then k Nothing
        else
          openRunlog (leRunlogPath env) >>= \case
            Left e -> put ("fisher learn: " <> e) >> k Nothing
            Right rl -> k (Just rl) `finally` closeRunlog rl

runLearnDrift ::
  LearnEnv ->
  Maybe FilePath ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Double ->
  Bool ->
  Bool ->
  IO ()
runLearnDrift env mProject mSince mKind mBackend mModel mBaseline mBaselineRc noEmbed emitJson = do
  now <- leNow env
  case (traverse (parseSince now) mSince, traverse kindOf mKind) of
    (Left e, _) -> put e
    (_, Left e) -> put e
    (Right since', Right kind') -> do
      key <- traverse (\p -> projectKeyOf <$> projectRootFor (leCwd env) (Just p)) mProject
      there <- doesFileExist (leRunlogPath env)
      if not there
        then
          if emitJson
            then put (json (A.toJSON (summarizeEpisodes mBaselineRc [] 0)))
            else put emptyHint
        else scoreFromRunlog since' kind' key
  where
    put = lePut env
    kindOf k =
      maybe
        (Left ("unknown kind " <> k <> "; one of " <> T.intercalate ", " (map renderRunKind [minBound .. maxBound])))
        Right
        (parseRunKind k)
    scoreFromRunlog since' kind' key = do
      res <- try @SomeException $
        withRunlogRo (leRunlogPath env) $ \rl ->
          withDriftScorer (leFisherHome env) (leConfig env) noEmbed (leTransport env) (leLookupEnv env) $ \enc mOps mFallbackWhy -> do
            mBaseRc <- case mBaselineRc of
              Just rc -> pure (Just rc)
              Nothing -> case mBaseline of
                Just arm -> computeBaselineRc rl defaultWeights enc mOps mFallbackWhy since' key kind' arm
                Nothing -> pure Nothing
            ds <- scoreRunlogWith rl defaultWeights enc mOps mFallbackWhy since' key kind' mBackend mModel mBaseRc
            pure (ds, mFallbackWhy, mBaseRc)
      case res of
        Left e
          | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
          | otherwise -> put ("fisher learn drift: " <> T.pack (displayException e))
        Right (ds, mFallbackWhy, mComputedBaseRc) ->
          if emitJson
            then put (json (A.toJSON ds))
            else mapM_ put (showDriftSummaryLines mProject mFallbackWhy mBaseline mBaselineRc mComputedBaseRc ds)

runBasesBuild :: LearnEnv -> Maybe FilePath -> Bool -> IO ()
runBasesBuild env mSeed force
  | T.null (T.strip (ecUrl ec)) = mapM_ put setupInstructions
  | otherwise = do
      exists <- doesFileExist outPath
      if exists && not force
        then put ("role bases already exist at " <> T.pack outPath <> " (pass --force to overwrite)")
        else readSeed >>= \case
          Left err -> put ("fisher learn bases build: " <> err)
          Right seedBytes -> do
            tr <- leTransport env
            openCacheSafely (leFisherHome env) $ \mCache -> do
              let enc = HttpEncoder ec tr mCache (leLookupEnv env)
              buildAndSaveBases (leFisherHome env) (dwBasisRank defaultWeights) (dwLambda defaultWeights) enc seedBytes >>= \case
                Left err -> put ("fisher learn bases build: " <> err)
                Right rep -> do
                  put ("built role bases: " <> T.pack (brPath rep))
                  put ("  model: " <> brModel rep <> "  dim: " <> tshow (brDim rep))
                  put ("  ranks: " <> T.intercalate ", " [roleName r <> "=" <> tshow k | (r, k) <- Map.toAscList (brRanks rep)])
                  forM_ (brWarnings rep) $ \w -> put ("  warning: " <> w)
  where
    put = lePut env
    ec = parseEmbedConfig (leConfig env)
    outPath = roleBasesPath (leFisherHome env) (ecModel ec)
    setupInstructions =
      [ "no embedding encoder configured (set fisher.drift.embedding.url in config.yaml)"
      , "example config.yaml:"
      , "  fisher:"
      , "    drift:"
      , "      embedding:"
      , "        url: \"http://127.0.0.1:11434/v1/embeddings\""
      , "        model: \"BAAI/bge-small-en-v1.5\""
      ]
    readSeed = case mSeed of
      Nothing -> pure (Right defaultSeedBytes)
      Just p -> do
        let p' = if isAbsolute p then p else leCwd env </> p
        either (\e -> Left ("cannot read seed file " <> T.pack p' <> ": " <> T.pack (displayException @IOException e))) Right
          <$> try (BS.readFile p')

runBasesShow :: LearnEnv -> IO ()
runBasesShow env = do
  entries <- listInstalledBases (leFisherHome env)
  if null entries
    then do
      put ("no role bases installed in " <> T.pack (roleBasesDir (leFisherHome env)))
      put "run 'fisher learn bases build' (after setting fisher.drift.embedding.url in config.yaml)"
    else forM_ entries $ \(path, res) -> case res of
      Left err -> put ("basis " <> T.pack path <> ": unreadable (" <> err <> ")")
      Right rb -> do
        put ("basis " <> T.pack path)
        put ("  model: " <> rbModel rb <> "  version: " <> tshow (rbVersion rb) <> "  dim: " <> tshow (rbDim rb) <> "  max_rank: " <> tshow (rbRank rb))
        put ("  built: " <> date (rbBuiltAt rb) <> "  seed_sha256: " <> rbSeedSha256 rb)
        put "  roles:"
        let roles = Map.keys (Map.union (fmap (const ()) (rbBases rb)) (fmap (const ()) (rbDemoCounts rb)))
        forM_ roles $ \r ->
          let rk = maybe "-" (tshow . mCols) (Map.lookup r (rbBases rb))
              demos = maybe "-" tshow (Map.lookup r (rbDemoCounts rb))
           in put ("    " <> T.justifyLeft 13 ' ' (roleName r) <> "rank=" <> rk <> "  demos=" <> demos)
  where
    put = lePut env

computeBaselineRc ::
  Runlog ->
  DriftWeights ->
  BehaviorEncoder ->
  Maybe (Map.Map Role RoleOps) ->
  Maybe Text ->
  Maybe Double ->
  Maybe Text ->
  Maybe RunKind ->
  Text ->
  IO (Maybe Double)
computeBaselineRc rl weights encoder mOps mSkipWhy mSince mProjectKey mKind arm = do
  rows <- listRuns rl mSince mProjectKey mKind 0
  let matching = filter matchesArm rows
      leafs = filter (not . isParentKind . rrKind) matching
      chosen = case mKind of
        Just _ -> matching
        Nothing -> if null leafs then matching else leafs
      chosenParents = Set.fromList [rrId r | r <- chosen, isParentKind (rrKind r)]
      deduped = filter (\r -> not (rrKind r == SearchAttempt && maybe False (`Set.member` chosenParents) (rrParent r))) chosen
  eps <- mapM (\r -> if isParentKind (rrKind r) then loadSearchEpisode rl r else loadSingleRunEpisode rl r) deduped
  let nonEmpty = filter (not . null . eiTurns) eps
  if null nonEmpty
    then pure Nothing
    else do
      scored <- scoreEpisodesBatchWith weights encoder mOps mSkipWhy nonEmpty
      let s = summarizeEpisodes Nothing scored 0
      pure (if dsTotalTurns s > 0 then Just (dsRc s) else Nothing)
  where
    isParentKind k = k `elem` [SearchRun, BenchImport, ImportRun]
    matchesArm r =
      rrModel r == Just arm
        || case rrBackend r of
          Nothing -> False
          Just rb
            | isParentKind (rrKind r) -> arm == rb || arm `elem` T.splitOn "," rb
            | otherwise -> arm == rb

tableHeader :: Text
tableHeader = row ["arm", "attempts", "closes", "rate", "$/close", "closes/h"]

row :: [Text] -> Text
row cols = T.stripEnd ("  " <> T.intercalate "  " (zipWith (\w c -> T.justifyLeft w ' ' c) [24, 9, 7, 6, 8, 0] cols))

-- An arm's row: its cell's attempts and closes, and the smoothed rate,
-- dollars per close and closes per hour of the entry.
statsRow :: ArmRow -> Text
statsRow a =
  row [arArm a, tshow (arAttempts a), tshow (arCloses a), fixed 2 (arRate a), maybe "-" (fixed 2) (arCostPerClose a), fixed 1 (arClosesPerHour a)]

-- The evidence of a shape's entry: per knob and arm, attempts, closes,
-- rate and dollars per close.
evidenceLines :: Value -> [Text]
evidenceLines = \case
  Object knobs ->
    [ "  evidence " <> K.toText k <> " " <> K.toText arm <> ": " <> num "attempts" e 0 <> " attempts, " <> num "closes" e 0
        <> " closes, rate " <> num "rate" e 2 <> ", $/close " <> num "cost_per_close" e 2
    | (k, Object arms) <- KM.toList knobs
    , (arm, e) <- KM.toList arms ]
  _ -> []
  where
    num f e digits = case e of
      Object o | Just (Number x) <- KM.lookup f o -> fixed digits (toRealFloat x)
      _ -> "-"

list :: [Text] -> Text
list = \case
  [] -> "(none)"
  xs -> T.intercalate ", " xs

json :: Value -> Text
json = TE.decodeUtf8 . LBS.toStrict . A.encode

date :: Double -> Text
date t = T.pack (formatTime defaultTimeLocale "%Y-%m-%d %H:%M" (posixSecondsToUTCTime (realToFrac t)))

fixed :: Int -> Double -> Text
fixed k x = T.pack (showFFloat (Just k) x "")

tshow :: Show a => a -> Text
tshow = T.pack . show

-- | @fisher learn@'s arguments.
learnParser :: Parser LearnCmd
learnParser = hsubparser
  ( command "stats"
      (info (LStats <$> project
                    <*> optional (T.pack <$> strOption (long "shape" <> metavar "S" <> help "Also the table at this goal shape")))
            (progDesc "The arms' statistics per knob: attempts, closes, rate, $/close, closes/h"))
 <> command "show" (info (LShow <$> project) (progDesc "The project's learned policy, with its evidence per shape"))
 <> command "diff" (info (LDiff <$> project) (progDesc "What recomputing the policy now would change"))
 <> command "reset" (info (LReset <$> project) (progDesc "Delete the project's policy file"))
 <> command "drift" (info driftParser (progDesc "Measure ATC role-drift energy and role consistency over logged runs"))
 <> command "bases"
      (info (hsubparser
              ( command "build"
                  (info (LBasesBuild <$> optional (strOption (long "seed" <> metavar "FILE" <> help "YAML seed demonstrations file (default: bundled 8-role seed)"))
                                     <*> switch (long "force" <> help "Overwrite an existing role-basis file for the configured model"))
                        (progDesc "Build and save 8-role behavioral subspace bases"))
             <> command "show"
                  (info (pure LBasesShow)
                        (progDesc "List installed role-basis files and metadata")) ))
            (progDesc "Build or inspect behavioral role-subspace bases")) )
  where
    project = optional (strOption (long "project" <> metavar "P" <> help "The project's root (default: the Lake project of the working directory)"))
    driftParser =
      LDrift
        <$> optional (strOption (long "project" <> metavar "P" <> help "Only runs of the project at P (default: all projects)"))
        <*> optional (T.pack <$> strOption (long "since" <> metavar "D" <> help "Runs started since a date (2026-10-01) or an age (12h, 7d, 2w)"))
        <*> optional (T.pack <$> strOption (long "kind" <> metavar "K" <> help "Runs of a kind (search, search-attempt, launch, chat, ui-run, cron, bench-import, import)"))
        <*> optional (T.pack <$> strOption (long "backend" <> metavar "B" <> help "Filter runs by backend"))
        <*> optional (T.pack <$> strOption (long "model" <> metavar "M" <> help "Filter runs by model"))
        <*> optional (T.pack <$> strOption (long "baseline" <> metavar "ARM" <> help "Baseline backend or model in runs.db for RCG/C"))
        <*> optional (option (eitherReader readBaselineRc) (long "baseline-rc" <> metavar "FLOAT" <> help "Explicit baseline RC percentage (0..100) for RCG/C"))
        <*> switch (long "no-embed" <> help "Skip behavioral embeddings (score D^ling + D^logic only)")
        <*> switch (long "json" <> help "Emit DriftSummary JSON")
    readBaselineRc s = case reads s of
      [(x, "")] | not (isNaN x) && not (isInfinite x) && x >= 0 && x <= 100 -> Right x
      _ -> Left ("--baseline-rc expects a percentage in 0..100, not " <> s)
