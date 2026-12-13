-- | Offline tests for the multi-stage Wake/Sleep campaign orchestrator
-- ("Fisher.Cli.WakeSleep") and its 'StagePlan' -> 'RunArgs' wiring in
-- "Fisher.Cli.Search".
module Fisher.Cli.WakeSleepSpec (spec) where

import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Cli.Search
  ( RunArgs (..)
  , applyStagePlanToRunArgs
  , cascadeFor
  , checkGraph
  , defaultRunArgs
  , graphAllowedFor
  , graphConfigFor
  , parseRun
  , searchConfigFor
  )
import Fisher.Cli.WakeSleep
  ( CampaignReport (..)
  , CampaignStageRecord (..)
  , WakeSleepHooks (..)
  , WakeSleepOpts (..)
  , WakeStageResult (..)
  , campaignApplyAllowed
  , defaultWakeSleepOpts
  , renderCampaignLines
  , runWakeSleepCampaign
  )
import Fisher.Learn.Sleep (ProjectSleepSummary (..))
import Fisher.Role.AtcGate (AtcGateMode (..))
import Fisher.Search.GraphRun (GraphConfig (..))
import Fisher.Search.Scheduler (SearchConfig (..))
import Fisher.Search.StagePlan
  ( StageMode (..)
  , StagePlan (..)
  , StageSummary (..)
  , heuristicStagePlan
  )
import Fisher.Task.Dials (BehaviorDials (..), DialLevel (..), defaultDials)

okArgs :: [String] -> RunArgs
okArgs args = case checkGraph <$> parseRun args defaultRunArgs of
  Just (Right ra) -> ra
  other -> error ("expected valid RunArgs for " <> show args <> ", got " <> show other)

twoGoalSource :: T.Text
twoGoalSource =
  T.unlines
    [ "theorem short_thm : True := by"
    , "  sorry"
    , ""
    , "theorem longer_harder_theorem (n : Nat) : n + 0 = n := by"
    , "  sorry"
    ]

oneGoalClosedSource :: T.Text
oneGoalClosedSource =
  T.unlines
    [ "theorem short_thm : True := by"
    , "  trivial"
    , ""
    , "theorem longer_harder_theorem (n : Nat) : n + 0 = n := by"
    , "  sorry"
    ]

allGoalsClosedSource :: T.Text
allGoalsClosedSource =
  T.unlines
    [ "theorem short_thm : True := by"
    , "  trivial"
    , ""
    , "theorem longer_harder_theorem (n : Nat) : n + 0 = n := by"
    , "  simp"
    ]

withSyntheticSorrySource :: T.Text
withSyntheticSorrySource =
  T.unlines
    [ "theorem short_thm : True := by"
    , "  trivial"
    , ""
    , "lemma synth_helper_1 : 0 + 0 = 0 := by"
    , "  sorry"
    , ""
    , "theorem longer_harder_theorem (n : Nat) : n + 0 = n := by"
    , "  sorry"
    ]

withProvedHelperSource :: T.Text
withProvedHelperSource =
  T.unlines
    [ "theorem short_thm : True := by"
    , "  trivial"
    , ""
    , "lemma synth_helper_1 : 0 + 0 = 0 := by"
    , "  rfl"
    , ""
    , "theorem longer_harder_theorem (n : Nat) : n + 0 = n := by"
    , "  sorry"
    ]

spec :: Spec
spec = describe "WakeSleep campaign orchestrator" $ do
  describe "campaignApplyAllowed" $ do
    it "allows --apply when all sorries are closed" $
      campaignApplyAllowed twoGoalSource allGoalsClosedSource `shouldBe` True

    it "allows --apply when remaining sorries belong strictly to original declarations" $
      campaignApplyAllowed twoGoalSource oneGoalClosedSource `shouldBe` True

    it "allows --apply when synthetic helper lemmas are proved (no sorry) even if an original goal remains sorry" $
      campaignApplyAllowed twoGoalSource withProvedHelperSource `shouldBe` True

    it "refuses --apply when a synthetic split lemma absent from the original file still contains sorry" $
      campaignApplyAllowed twoGoalSource withSyntheticSorrySource `shouldBe` False

  describe "graphAllowedFor and applyStagePlanToRunArgs" $ do
    it "graphAllowedFor is True by default and for native-only backends, False for --one-per-goal or non-native backends" $ do
      graphAllowedFor (okArgs ["F.lean", "--wake-sleep"]) `shouldBe` True
      graphAllowedFor (okArgs ["F.lean", "--wake-sleep", "--backends", "fisher"]) `shouldBe` True
      graphAllowedFor (okArgs ["F.lean", "--wake-sleep", "--backends", "fisher,fisher"]) `shouldBe` True
      graphAllowedFor (okArgs ["F.lean", "--wake-sleep", "--one-per-goal"]) `shouldBe` False
      graphAllowedFor (okArgs ["F.lean", "--wake-sleep", "--backends", "claude-code"]) `shouldBe` False
      graphAllowedFor (okArgs ["F.lean", "--wake-sleep", "--backends", "claude-code,fisher"]) `shouldBe` False

    it "applies mode, dials, atc_gate, stall_rde, stage budget, and focus_goals (wired into scGoalOrder/gcGoalOrder)" $ do
      let base = okArgs ["F.lean", "--wake-sleep"]
          plan =
            StagePlan
              { spMode = StageGraph
              , spDials = BehaviorDials DialHigh DialLow DialLow
              , spAtcGate = Just (AtcGateTau 0.20)
              , spStallRde = Just 0.45
              , spStageMinutes = 15
              , spFocusGoals = ["short_thm", "longer_harder_theorem"]
              , spStop = Nothing
              , spRationale = "escalating to graph"
              , spSource = "heuristic"
              }
          applied = applyStagePlanToRunArgs base plan
          gcfg = graphConfigFor applied (cascadeFor applied [])
          scfg = searchConfigFor applied (cascadeFor applied [])
      raGraph applied `shouldBe` True
      raBackends applied `shouldBe` ["fisher"]
      raBudget applied `shouldBe` 900
      raCuriosity applied `shouldBe` Just DialHigh
      raParallelism applied `shouldBe` Just DialLow
      raIndependence applied `shouldBe` Just DialLow
      raAtcGate applied `shouldBe` Just (AtcGateTau 0.20)
      raStallRde applied `shouldBe` Just 0.45
      raFocusGoals applied `shouldBe` Just ["short_thm", "longer_harder_theorem"]
      -- Dial defaults recomputed for graph mode:
      gcSlots gcfg `shouldBe` 1
      gcMaxDepth gcfg `shouldBe` 5
      gcMaxSplits gcfg `shouldBe` 4
      gcGoalOrder gcfg `shouldBe` ["short_thm", "longer_harder_theorem"]
      scGoalOrder scfg `shouldBe` ["short_thm", "longer_harder_theorem"]

    it "preserves explicit user CLI overrides (--parallel, --max-depth, --max-splits, --atc-gate, --stall-rde, --backends, --one-per-goal)" $ do
      let baseOver =
            okArgs
              [ "F.lean"
              , "--wake-sleep"
              , "--parallel", "3"
              , "--max-depth", "2"
              , "--max-splits", "1"
              , "--atc-gate", "0.35"
              , "--stall-rde", "0.60"
              , "--independence", "high"
              ]
          plan =
            StagePlan
              { spMode = StageGraph
              , spDials = BehaviorDials DialHigh DialLow DialLow
              , spAtcGate = Just (AtcGateTau 0.20)
              , spStallRde = Just 0.45
              , spStageMinutes = 20
              , spFocusGoals = ["g1"]
              , spStop = Nothing
              , spRationale = "tighten"
              , spSource = "heuristic"
              }
          applied = applyStagePlanToRunArgs baseOver plan
          gcfg = graphConfigFor applied (cascadeFor applied [])
      raSlots applied `shouldBe` 3
      gcSlots gcfg `shouldBe` 3
      gcMaxDepth gcfg `shouldBe` 2
      gcMaxSplits gcfg `shouldBe` 1
      raAtcGate applied `shouldBe` Just (AtcGateTau 0.35)
      raStallRde applied `shouldBe` Just 0.60
      raIndependence applied `shouldBe` Just DialHigh

      -- Non-native --backends and --one-per-goal block escalation to StageGraph
      let baseClaude = okArgs ["F.lean", "--wake-sleep", "--backends", "claude-code"]
          appliedClaude = applyStagePlanToRunArgs baseClaude plan
      raGraph appliedClaude `shouldBe` False
      raBackends appliedClaude `shouldBe` ["claude-code"]

      let baseOnePerGoal = okArgs ["F.lean", "--wake-sleep", "--one-per-goal"]
          appliedOnePerGoal = applyStagePlanToRunArgs baseOnePerGoal plan
      raGraph appliedOnePerGoal `shouldBe` False
      raParallelPerGoal appliedOnePerGoal `shouldBe` False

  describe "runWakeSleepCampaign (offline mock hooks)" $ do
    it "runs Wake_1 (flat, closes 1 of 2) -> Sleep_1 -> Plan_2 (escalates to StageGraph) -> Wake_2 (receives Stage 1 base.lean, closes rest) -> Sleep_2 -> all_goals_proved" $
      withSystemTempDirectory "fisher-ws-happy" $ \tmp -> do
        let campDir = tmp </> "campaign"
            file = tmp </> "F.lean"
        clockRef <- newIORef (1000.0 :: Double)
        seenInputsRef <- newIORef ([] :: [(Int, StageMode, [T.Text], T.Text)])
        sleepCallsRef <- newIORef ([] :: [(Int, T.Text)])
        stageHooksRef <- newIORef ([] :: [Int])

        let hooks =
              WakeSleepHooks
                { wshRunWake = \k plan stageDir baseText -> do
                    modifyIORef' seenInputsRef (<> [(k, spMode plan, spFocusGoals plan, baseText)])
                    modifyIORef' clockRef (+ 120.0)
                    let nextBase = if k == 1 then oneGoalClosedSource else allGoalsClosedSource
                    pure
                      WakeStageResult
                        { wsrRunId = "run-stage-" <> T.pack (show k)
                        , wsrStageDir = stageDir
                        , wsrBaseText = nextBase
                        , wsrElapsedSecs = 120.0
                        , wsrSpentUsd = if k == 1 then 0.50 else 0.75
                        }
                , wshRunSleep = \k res -> do
                    modifyIORef' sleepCallsRef (<> [(k, wsrRunId res)])
                    pure $
                      Just
                        ProjectSleepSummary
                          { pssProjectKey = "proj-k"
                          , pssProjectRoot = Just tmp
                          , pssMineReport = Nothing
                          , pssPolicyChanges = ["shape1 backends: [a] -> [b]"]
                          , pssDriftRde = Just 0.25
                          , pssDriftRc = Just 95.0
                          , pssDriftTurns = 4
                          , pssWarnings = []
                          }
                , wshPlanNext = pure . heuristicStagePlan
                , wshClockNow = readIORef clockRef
                , wshOnStage = \rec -> modifyIORef' stageHooksRef (<> [csrCycle rec])
                }
            opts =
              defaultWakeSleepOpts
                { wsCycles = 3
                , wsStageMinutes = Just 10
                , wsMaxIdleCycles = 2
                , wsTotalBudgetSecs = 3600
                , wsCapUsd = Just 10.0
                }

        rep <- runWakeSleepCampaign hooks opts file campDir twoGoalSource

        crStopReason rep `shouldBe` "all_goals_proved"
        crInitialOpen rep `shouldBe` 2
        crFinalOpen rep `shouldBe` 0
        crOriginalInitialOpen rep `shouldBe` 2
        crOriginalFinalOpen rep `shouldBe` 0
        crTotalClosed rep `shouldBe` ["short_thm", "longer_harder_theorem"]
        crOriginalClosed rep `shouldBe` ["short_thm", "longer_harder_theorem"]
        crTotalSpentUsd rep `shouldBe` 1.25
        length (crStages rep) `shouldBe` 2

        -- Stage 1 ran flat on original source; Stage 2 escalated to graph and received Stage 1's base.lean
        seen <- readIORef seenInputsRef
        case seen of
          [(1, m1, focus1, base1), (2, m2, focus2, base2)] -> do
            m1 `shouldBe` StageFlat
            focus1 `shouldBe` ["short_thm", "longer_harder_theorem"]
            base1 `shouldBe` twoGoalSource
            m2 `shouldBe` StageGraph
            focus2 `shouldBe` ["longer_harder_theorem"]
            base2 `shouldBe` oneGoalClosedSource
          other -> expectationFailure ("unexpected Wake stages: " <> show other)

        -- In-campaign Sleep ran once per stage with that stage's run ID
        readIORef sleepCallsRef `shouldReturn` [(1, "run-stage-1"), (2, "run-stage-2")]
        readIORef stageHooksRef `shouldReturn` [1, 2]

        -- campaign.json and final base.lean were persisted atomically
        doesFileExist (campDir </> "campaign.json") `shouldReturn` True
        doesFileExist (campDir </> "base.lean") `shouldReturn` True
        finalBaseOnDisk <- TE.decodeUtf8 <$> BS.readFile (campDir </> "base.lean")
        finalBaseOnDisk `shouldBe` allGoalsClosedSource
        campaignApplyAllowed twoGoalSource finalBaseOnDisk `shouldBe` True

        rawJson <- BS.readFile (campDir </> "campaign.json")
        case A.eitherDecodeStrict rawJson of
          Right (A.Object o) -> do
            KM.lookup "stop_reason" o `shouldBe` Just (A.String "all_goals_proved")
            KM.lookup "final_open" o `shouldBe` Just (A.Number 0)
          other -> expectationFailure ("expected valid campaign.json object, got: " <> show other)

        let linesOut = renderCampaignLines rep
        any (T.isInfixOf "all_goals_proved") linesOut `shouldBe` True
        any (T.isInfixOf "stage-01") linesOut || any (T.isInfixOf "01") linesOut `shouldBe` True

    it "stops with idle_stagnation after wsMaxIdleCycles consecutive zero-close stages" $
      withSystemTempDirectory "fisher-ws-idle" $ \tmp -> do
        let campDir = tmp </> "campaign"
        clockRef <- newIORef (0.0 :: Double)
        let hooks =
              WakeSleepHooks
                { wshRunWake = \k _ stageDir baseText -> do
                    modifyIORef' clockRef (+ 60.0)
                    pure (WakeStageResult ("run-" <> T.pack (show k)) stageDir baseText 60.0 0.10)
                , wshRunSleep = \_ _ -> pure Nothing
                , wshPlanNext = pure . heuristicStagePlan
                , wshClockNow = readIORef clockRef
                , wshOnStage = \_ -> pure ()
                }
            opts =
              defaultWakeSleepOpts
                { wsCycles = 5
                , wsMaxIdleCycles = 2
                , wsTotalBudgetSecs = 3600
                }
        rep <- runWakeSleepCampaign hooks opts (tmp </> "F.lean") campDir twoGoalSource
        crStopReason rep `shouldBe` "idle_stagnation"
        length (crStages rep) `shouldBe` 2
        crTotalClosed rep `shouldBe` []

    it "stops with budget_exhausted when remaining wall time drops below 60s" $
      withSystemTempDirectory "fisher-ws-budget" $ \tmp -> do
        let campDir = tmp </> "campaign"
        clockRef <- newIORef (0.0 :: Double)
        let hooks =
              WakeSleepHooks
                { wshRunWake = \k _ stageDir _ -> do
                    modifyIORef' clockRef (+ 560.0)
                    pure (WakeStageResult ("run-" <> T.pack (show k)) stageDir oneGoalClosedSource 560.0 0.25)
                , wshRunSleep = \_ _ -> pure Nothing
                , wshPlanNext = pure . heuristicStagePlan
                , wshClockNow = readIORef clockRef
                , wshOnStage = \_ -> pure ()
                }
            opts =
              defaultWakeSleepOpts
                { wsCycles = 4
                , wsTotalBudgetSecs = 600.0
                }
        rep <- runWakeSleepCampaign hooks opts (tmp </> "F.lean") campDir twoGoalSource
        crStopReason rep `shouldBe` "budget_exhausted"
        length (crStages rep) `shouldBe` 1

    it "stops with cap_usd_exhausted when cumulative spend reaches wsCapUsd" $
      withSystemTempDirectory "fisher-ws-cap" $ \tmp -> do
        let campDir = tmp </> "campaign"
        clockRef <- newIORef (0.0 :: Double)
        let hooks =
              WakeSleepHooks
                { wshRunWake = \k _ stageDir _ -> do
                    modifyIORef' clockRef (+ 60.0)
                    pure (WakeStageResult ("run-" <> T.pack (show k)) stageDir oneGoalClosedSource 60.0 2.50)
                , wshRunSleep = \_ _ -> pure Nothing
                , wshPlanNext = pure . heuristicStagePlan
                , wshClockNow = readIORef clockRef
                , wshOnStage = \_ -> pure ()
                }
            opts =
              defaultWakeSleepOpts
                { wsCycles = 4
                , wsTotalBudgetSecs = 3600.0
                , wsCapUsd = Just 2.00
                }
        rep <- runWakeSleepCampaign hooks opts (tmp </> "F.lean") campDir twoGoalSource
        crStopReason rep `shouldBe` "cap_usd_exhausted"
        length (crStages rep) `shouldBe` 1
        crTotalSpentUsd rep `shouldBe` 2.50

    it "stays StageFlat across all cycles when wsGraphAllowed is False" $
      withSystemTempDirectory "fisher-ws-flat-only" $ \tmp -> do
        let campDir = tmp </> "campaign"
        clockRef <- newIORef (0.0 :: Double)
        modesRef <- newIORef ([] :: [StageMode])
        let hooks =
              WakeSleepHooks
                { wshRunWake = \k plan stageDir _ -> do
                    modifyIORef' modesRef (<> [spMode plan])
                    modifyIORef' clockRef (+ 60.0)
                    let nextBase = if k == 1 then oneGoalClosedSource else allGoalsClosedSource
                    pure (WakeStageResult ("run-" <> T.pack (show k)) stageDir nextBase 60.0 0.10)
                , wshRunSleep = \_ _ -> pure Nothing
                , wshPlanNext = pure . heuristicStagePlan
                , wshClockNow = readIORef clockRef
                , wshOnStage = \_ -> pure ()
                }
            opts =
              defaultWakeSleepOpts
                { wsCycles = 3
                , wsTotalBudgetSecs = 3600.0
                , wsGraphAllowed = False
                }
        rep <- runWakeSleepCampaign hooks opts (tmp </> "F.lean") campDir twoGoalSource
        crStopReason rep `shouldBe` "all_goals_proved"
        readIORef modesRef `shouldReturn` [StageFlat, StageFlat]

    it "tightens next stage plan when Sleep reports high drift (RDE >= 0.45)" $
      withSystemTempDirectory "fisher-ws-drift" $ \tmp -> do
        let campDir = tmp </> "campaign"
        clockRef <- newIORef (0.0 :: Double)
        plansRef <- newIORef ([] :: [StagePlan])
        let hooks =
              WakeSleepHooks
                { wshRunWake = \k plan stageDir _ -> do
                    modifyIORef' plansRef (<> [plan])
                    modifyIORef' clockRef (+ 60.0)
                    let nextBase = if k == 1 then oneGoalClosedSource else allGoalsClosedSource
                    pure (WakeStageResult ("run-" <> T.pack (show k)) stageDir nextBase 60.0 0.20)
                , wshRunSleep = \_ _ ->
                    pure $
                      Just
                        ProjectSleepSummary
                          { pssProjectKey = "proj-k"
                          , pssProjectRoot = Just tmp
                          , pssMineReport = Nothing
                          , pssPolicyChanges = []
                          , pssDriftRde = Just 0.62
                          , pssDriftRc = Just 78.0
                          , pssDriftTurns = 5
                          , pssWarnings = []
                          }
                , wshPlanNext = pure . heuristicStagePlan
                , wshClockNow = readIORef clockRef
                , wshOnStage = \_ -> pure ()
                }
            opts =
              defaultWakeSleepOpts
                { wsCycles = 3
                , wsTotalBudgetSecs = 3600.0
                , wsInitialDials = defaultDials
                }
        rep <- runWakeSleepCampaign hooks opts (tmp </> "F.lean") campDir twoGoalSource
        crStopReason rep `shouldBe` "all_goals_proved"
        plans <- readIORef plansRef
        case plans of
          [_, p2] -> do
            spMode p2 `shouldBe` StageGraph
            bdIndependence (spDials p2) `shouldBe` DialLow
            spAtcGate p2 `shouldBe` Just (AtcGateTau 0.20)
            spStallRde p2 `shouldBe` Just 0.45
          other -> expectationFailure ("expected 2 plans, got " <> show (length other))

    it "treats closing a synthetic split sublemma as progress and detects max_cycles_reached" $
      withSystemTempDirectory "fisher-ws-split-progress" $ \tmp -> do
        let campDir = tmp </> "campaign"
        clockRef <- newIORef (0.0 :: Double)
        baseRef <- newIORef twoGoalSource
        let hooks =
              WakeSleepHooks
                { wshRunWake = \k _ stageDir _ -> do
                    modifyIORef' clockRef (+ 60.0)
                    let nextBase = case k of
                          1 -> withSyntheticSorrySource
                          _ -> withProvedHelperSource
                    writeIORef baseRef nextBase
                    pure (WakeStageResult ("run-" <> T.pack (show k)) stageDir nextBase 60.0 0.15)
                , wshRunSleep = \_ _ -> pure Nothing
                , wshPlanNext = pure . heuristicStagePlan
                , wshClockNow = readIORef clockRef
                , wshOnStage = \_ -> pure ()
                }
            opts =
              defaultWakeSleepOpts
                { wsCycles = 2
                , wsMaxIdleCycles = 1
                , wsTotalBudgetSecs = 3600.0
                }
        rep <- runWakeSleepCampaign hooks opts (tmp </> "F.lean") campDir twoGoalSource
        crStopReason rep `shouldBe` "max_cycles_reached"
        length (crStages rep) `shouldBe` 2
        -- Stage 1 closed short_thm; Stage 2 closed synthetic synth_helper_1
        map (ssClosedGoals . csrOutcome) (crStages rep) `shouldBe` [["short_thm"], ["synth_helper_1"]]
        crOriginalClosed rep `shouldBe` ["short_thm"]
        crOriginalFinalOpen rep `shouldBe` 1
        finalBase <- readIORef baseRef
        campaignApplyAllowed twoGoalSource finalBase `shouldBe` True
