-- | Multi-stage Wake/Sleep campaign orchestrator for @fisher search --wake-sleep@.
--
-- Runs an iterative Wake -> Sleep -> Plan loop over a single Lean target file:
--
-- 1. Before cycle @k@, assembles 'StageContext' (remaining open goals, prior
--    'StageSummary' history, latest 'ProjectSleepSummary', remaining campaign
--    wall-clock budget and optional USD cap) and obtains a bounded 'StagePlan'
--    via 'wshPlanNext' (clamped unconditionally via 'clampStagePlan').
-- 2. Runs Wake stage @k@ into @<campaignDir>/stage-NN/@ carrying forward
--    Stage @(k - 1)@'s kernel-verified @base.lean@, then atomically updates
--    @<campaignDir>/base.lean@.
-- 3. Runs in-campaign Sleep consolidation ('wshRunSleep') on Stage @k@'s run
--    and atomically persists @<campaignDir>/campaign.json@.
-- 4. Terminates cleanly on any hard stop (@"all_goals_proved"@,
--    @"max_cycles_reached"@, @"budget_exhausted"@, @"cap_usd_exhausted"@,
--    @"idle_stagnation"@) or LLM-proposed stop (@"diminishing_returns"@).
--
-- Architecture note: this module intentionally does NOT import
-- "Fisher.Cli.Search"; @Search.hs@ imports @WakeSleep.hs@ one-way so the
-- module graph stays strictly acyclic.
module Fisher.Cli.WakeSleep
  ( WakeSleepOpts (..)
  , defaultWakeSleepOpts
  , defaultStageMinutesFor
  , WakeStageResult (..)
  , CampaignStageRecord (..)
  , CampaignReport (..)
  , WakeSleepHooks (..)
  , campaignApplyAllowed
  , runWakeSleepCampaign
  , renderCampaignLines
  ) where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Numeric (showFFloat)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Text.Printf (printf)

import Fisher.Atomic (atomicWriteFile)
import Fisher.Learn.Mine (MineReport (..))
import Fisher.Learn.Sleep (ProjectSleepSummary (..))
import Fisher.Search.Lean (Decl (..), declarations, openGoals)
import Fisher.Search.StagePlan
  ( StageContext (..)
  , StageMode (..)
  , StagePlan (..)
  , StageSummary (..)
  , clampStagePlan
  , renderStageMode
  )
import Fisher.Task.Dials (BehaviorDials (..), defaultDials)

-- | Campaign-level options for @fisher search --wake-sleep@.
data WakeSleepOpts = WakeSleepOpts
  { wsCycles :: !Int
  , wsStageMinutes :: !(Maybe Int)
  , wsMaxIdleCycles :: !Int
  , wsPlanLlm :: !Bool
  , wsTotalBudgetSecs :: !Double
  , wsCapUsd :: !(Maybe Double)
  , wsInitialMode :: !StageMode
  , wsInitialDials :: !BehaviorDials
  , wsGraphAllowed :: !Bool
  }
  deriving (Eq, Show)

-- | Default campaign options: 3 cycles, 2 max idle cycles, heuristic planner,
-- 2h total wall budget, no USD cap, starting flat with default dials.
defaultWakeSleepOpts :: WakeSleepOpts
defaultWakeSleepOpts =
  WakeSleepOpts
    { wsCycles = 3
    , wsStageMinutes = Nothing
    , wsMaxIdleCycles = 2
    , wsPlanLlm = False
    , wsTotalBudgetSecs = 7200
    , wsCapUsd = Nothing
    , wsInitialMode = StageFlat
    , wsInitialDials = defaultDials
    , wsGraphAllowed = True
    }

-- | Default per-stage duration in minutes: explicit 'wsStageMinutes' clamped
-- to the campaign's total budget minutes, else @max 5 (budgetMinutes / cycles)@
-- clamped to @[1, budgetMinutes]@.
defaultStageMinutesFor :: WakeSleepOpts -> Int
defaultStageMinutesFor opts =
  let budgetMins = max 1 (floor (wsTotalBudgetSecs opts / 60) :: Int)
      cycles = max 1 (wsCycles opts)
   in case wsStageMinutes opts of
        Just m -> max 1 (min budgetMins m)
        Nothing -> max 1 (min budgetMins (max 5 (budgetMins `div` cycles)))

-- | Result returned by one executed Wake stage.
data WakeStageResult = WakeStageResult
  { wsrRunId :: !Text
  -- ^ Runlog parent ID for this stage (passed to in-campaign Sleep as @slRunId@)
  , wsrStageDir :: !FilePath
  -- ^ Stage artifact directory (@<campaignDir>/stage-NN@)
  , wsrBaseText :: !Text
  -- ^ Kernel-verified @base.lean@ output carried forward verbatim to the next stage
  , wsrElapsedSecs :: !Double
  -- ^ Wall-clock seconds spent in this Wake stage
  , wsrSpentUsd :: !Double
  -- ^ Total USD spent during this Wake stage (workers + planner/verifier)
  }
  deriving (Eq, Show)

-- | Full persisted record for one completed Wake + Sleep cycle.
data CampaignStageRecord = CampaignStageRecord
  { csrCycle :: !Int
  , csrPlan :: !StagePlan
  , csrOutcome :: !StageSummary
  , csrSleep :: !(Maybe ProjectSleepSummary)
  , csrStageDir :: !FilePath
  , csrRunId :: !Text
  }
  deriving (Eq, Show)

instance ToJSON CampaignStageRecord where
  toJSON r =
    object
      [ "cycle" .= csrCycle r
      , "run_id" .= csrRunId r
      , "stage_dir" .= csrStageDir r
      , "plan" .= csrPlan r
      , "outcome" .= csrOutcome r
      , "sleep" .= csrSleep r
      ]

-- | Top-level persistent report written atomically to @<campaignDir>/campaign.json@.
data CampaignReport = CampaignReport
  { crFile :: !FilePath
  , crCampaignDir :: !FilePath
  , crStages :: ![CampaignStageRecord]
  , crInitialOpen :: !Int
  , crFinalOpen :: !Int
  , crOriginalInitialOpen :: !Int
  , crOriginalFinalOpen :: !Int
  , crTotalClosed :: ![Text]
  , crOriginalClosed :: ![Text]
  , crTotalSpentUsd :: !Double
  , crTotalElapsedSecs :: !Double
  , crStopReason :: !Text
  }
  deriving (Eq, Show)

instance ToJSON CampaignReport where
  toJSON r =
    object
      [ "file" .= crFile r
      , "campaign_dir" .= crCampaignDir r
      , "stages" .= crStages r
      , "initial_open" .= crInitialOpen r
      , "final_open" .= crFinalOpen r
      , "original_initial_open" .= crOriginalInitialOpen r
      , "original_final_open" .= crOriginalFinalOpen r
      , "total_closed" .= crTotalClosed r
      , "original_closed" .= crOriginalClosed r
      , "total_spent_usd" .= crTotalSpentUsd r
      , "total_elapsed_secs" .= crTotalElapsedSecs r
      , "stop_reason" .= crStopReason r
      ]

-- | Injectable I/O callbacks for 'runWakeSleepCampaign' so tests execute the
-- full multi-stage Wake -> Sleep -> Plan loop 100% offline.
data WakeSleepHooks = WakeSleepHooks
  { wshRunWake :: !(Int -> StagePlan -> FilePath -> Text -> IO WakeStageResult)
  -- ^ Run Wake stage @k@ with @plan@ into @stageDir@ starting from @baseText@.
  , wshRunSleep :: !(Int -> WakeStageResult -> IO (Maybe ProjectSleepSummary))
  -- ^ Run in-campaign Sleep consolidation for stage @k@'s finished run.
  , wshPlanNext :: !(StageContext -> IO StagePlan)
  -- ^ Plan the next stage (deterministic heuristic or optional LLM).
  , wshClockNow :: !(IO Double)
  -- ^ Wall-clock time in seconds.
  , wshOnStage :: !(CampaignStageRecord -> IO ())
  -- ^ Callback invoked after each completed Wake + Sleep stage.
  }

-- | Safety guard for @--apply@ across multi-stage campaigns: returns 'True'
-- iff EVERY open @sorry@ declaration remaining in @finalBase@ belonged to the
-- original file (preventing unproved synthetic split sublemmas absent from
-- @originalText@ from ever being written back over @FILE@).
campaignApplyAllowed :: Text -> Text -> Bool
campaignApplyAllowed originalText finalBase =
  let origNames = Set.fromList (map dName (declarations originalText))
   in all (\d -> Set.member (dName d) origNames) (openGoals finalBase)

-- | Run a multi-stage Wake -> Sleep -> Plan campaign, atomically persisting
-- @<campaignDir>/base.lean@ and @<campaignDir>/campaign.json@ after every stage.
runWakeSleepCampaign ::
  WakeSleepHooks ->
  WakeSleepOpts ->
  FilePath ->
  FilePath ->
  Text ->
  IO CampaignReport
runWakeSleepCampaign hooks opts file campaignDir initialBase = do
  createDirectoryIfMissing True campaignDir
  startTime <- wshClockNow hooks
  let origOpenNames = map dName (openGoals initialBase)
      maxCycles = max 1 (wsCycles opts)
      maxIdle = max 1 (wsMaxIdleCycles opts)
      stageMinsDefault = defaultStageMinutesFor opts
      startMode = if wsGraphAllowed opts then wsInitialMode opts else StageFlat
      basePath = campaignDir </> "base.lean"
      reportPath = campaignDir </> "campaign.json"

      writeBase txt =
        atomicWriteFile ".base_.tmp" basePath (TE.encodeUtf8 txt)

      writeReport rep =
        atomicWriteFile ".campaign_.tmp" reportPath (LBS.toStrict (encodePretty rep))

      finish currentBase records totalSpent stopReason = do
        nowEnd <- wshClockNow hooks
        writeBase currentBase
        let elapsed = max 0 (nowEnd - startTime)
            finalRep =
              buildReport
                file
                campaignDir
                origOpenNames
                currentBase
                records
                totalSpent
                elapsed
                stopReason
        writeReport finalRep
        pure finalRep

      go !k currentBase history records lastSleep currentMode currentDials !totalSpent = do
        let openDecls = openGoals currentBase
        if k > maxCycles
          then
            let stopWhy = if null openDecls then "all_goals_proved" else "max_cycles_reached"
             in finish currentBase records totalSpent stopWhy
          else do
            now <- wshClockNow hooks
            let elapsed = max 0 (now - startTime)
                remainingSecs = max 0 (wsTotalBudgetSecs opts - elapsed)
                remainingCap = fmap (\cap -> max 0 (cap - totalSpent)) (wsCapUsd opts)
                openG = [(dName d, T.length (dStatement d)) | d <- openDecls]
                ctx =
                  StageContext
                    { scNextCycle = k
                    , scMaxCycles = maxCycles
                    , scMaxIdleCycles = maxIdle
                    , scDefaultStageMinutes = stageMinsDefault
                    , scRemainingSecs = remainingSecs
                    , scRemainingCapUsd = remainingCap
                    , scOpenGoals = openG
                    , scHistory = history
                    , scLastSleep = lastSleep
                    , scCurrentMode = currentMode
                    , scCurrentDials = currentDials
                    , scGraphAllowed = wsGraphAllowed opts
                    }
            plan0 <- wshPlanNext hooks ctx
            let plan = clampStagePlan ctx plan0
            case spStop plan of
              Just stopWhy -> finish currentBase records totalSpent stopWhy
              Nothing -> do
                let stageDir = campaignDir </> printf "stage-%02d" k
                createDirectoryIfMissing True stageDir
                res <- wshRunWake hooks k plan stageDir currentBase
                let nextBase = wsrBaseText res
                writeBase nextBase
                let openBefore = map dName openDecls
                    openAfter = map dName (openGoals nextBase)
                    afterSet = Set.fromList openAfter
                    closedThisStage = [g | g <- openBefore, not (Set.member g afterSet)]
                mSleep <- wshRunSleep hooks k res
                let summary =
                      StageSummary
                        { ssCycle = k
                        , ssMode = spMode plan
                        , ssAttemptedGoals = length openBefore
                        , ssClosedGoals = closedThisStage
                        , ssRemainingGoals = openAfter
                        , ssElapsedSecs = wsrElapsedSecs res
                        , ssSpentUsd = wsrSpentUsd res
                        , ssDriftRde = mSleep >>= pssDriftRde
                        , ssDriftRc = mSleep >>= pssDriftRc
                        }
                    rec =
                      CampaignStageRecord
                        { csrCycle = k
                        , csrPlan = plan
                        , csrOutcome = summary
                        , csrSleep = mSleep
                        , csrStageDir = wsrStageDir res
                        , csrRunId = wsrRunId res
                        }
                    history' = history <> [summary]
                    records' = records <> [rec]
                    totalSpent' = totalSpent + max 0 (wsrSpentUsd res)
                wshOnStage hooks rec
                nowAfter <- wshClockNow hooks
                let interimRep =
                      buildReport
                        file
                        campaignDir
                        origOpenNames
                        nextBase
                        records'
                        totalSpent'
                        (max 0 (nowAfter - startTime))
                        "in_progress"
                writeReport interimRep
                go (k + 1) nextBase history' records' mSleep (spMode plan) (spDials plan) totalSpent'

  go 1 initialBase [] [] Nothing startMode (wsInitialDials opts) 0.0

-- | Render a concise, human-readable summary of a finished 'CampaignReport'.
renderCampaignLines :: CampaignReport -> [Text]
renderCampaignLines rep =
  [ "wake-sleep campaign (" <> T.pack (crFile rep) <> "): " <> crStopReason rep
  , "  goals: "
      <> tshow (length (crOriginalClosed rep))
      <> "/"
      <> tshow (crOriginalInitialOpen rep)
      <> " original closed, "
      <> tshow (crFinalOpen rep)
      <> " open sorries remaining ("
      <> tshow (length (crTotalClosed rep))
      <> " total closed across "
      <> tshow (length (crStages rep))
      <> " stage(s))"
  , "  totals: "
      <> tshow (round (crTotalElapsedSecs rep) :: Int)
      <> "s elapsed, $"
      <> fixed 2 (crTotalSpentUsd rep)
      <> " spent"
  ]
    <> map renderStage (crStages rep)
    <> [ "  campaign report: " <> T.pack (crCampaignDir rep </> "campaign.json")
       , "  merged base: " <> T.pack (crCampaignDir rep </> "base.lean")
       ]
  where
    renderStage rec =
      let st = csrOutcome rec
          pl = csrPlan rec
          stageTag = T.pack (printf "stage-%02d" (csrCycle rec))
          sleepNote = case csrSleep rec of
            Nothing -> ""
            Just s ->
              let minedTxt = maybe "" (\mr -> " mined=" <> tshow (mrMined mr) <> " promoted=" <> tshow (length (mrPromoted mr))) (pssMineReport s)
                  polTxt =
                    if null (pssPolicyChanges s)
                      then ""
                      else " policy_changes=" <> tshow (length (pssPolicyChanges s))
                  driftTxt = case pssDriftRde s of
                    Just r -> " RDE=" <> fixed 3 r
                    Nothing -> ""
               in minedTxt <> polTxt <> driftTxt
       in "  "
            <> stageTag
            <> " ["
            <> renderStageMode (ssMode st)
            <> ", "
            <> spSource pl
            <> "]: closed="
            <> tshow (length (ssClosedGoals st))
            <> " remaining="
            <> tshow (length (ssRemainingGoals st))
            <> " elapsed="
            <> tshow (round (ssElapsedSecs st) :: Int)
            <> "s spent=$"
            <> fixed 2 (ssSpentUsd st)
            <> sleepNote

-- ---------------------------------------------------------------------------
-- Internal helpers

buildReport ::
  FilePath ->
  FilePath ->
  [Text] ->
  Text ->
  [CampaignStageRecord] ->
  Double ->
  Double ->
  Text ->
  CampaignReport
buildReport file campaignDir origOpenNames finalBase records totalSpent elapsed stopReason =
  let finalOpenNames = map dName (openGoals finalBase)
      finalOpenSet = Set.fromList finalOpenNames
      origFinalOpen = length [g | g <- origOpenNames, Set.member g finalOpenSet]
      origClosed = [g | g <- origOpenNames, not (Set.member g finalOpenSet)]
      allClosed = dedupText (concatMap (ssClosedGoals . csrOutcome) records)
   in CampaignReport
        { crFile = file
        , crCampaignDir = campaignDir
        , crStages = records
        , crInitialOpen = length origOpenNames
        , crFinalOpen = length finalOpenNames
        , crOriginalInitialOpen = length origOpenNames
        , crOriginalFinalOpen = origFinalOpen
        , crTotalClosed = allClosed
        , crOriginalClosed = origClosed
        , crTotalSpentUsd = totalSpent
        , crTotalElapsedSecs = elapsed
        , crStopReason = stopReason
        }

dedupText :: [Text] -> [Text]
dedupText = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

fixed :: Int -> Double -> Text
fixed k x = T.pack (showFFloat (Just k) x "")

tshow :: Show a => a -> Text
tshow = T.pack . show
