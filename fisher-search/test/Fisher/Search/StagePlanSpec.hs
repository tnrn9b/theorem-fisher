module Fisher.Search.StagePlanSpec (spec) where

import Data.Aeson (Value (..), toJSON)
import qualified Data.Aeson.KeyMap as KM
import Data.Either (isLeft)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Fisher.Learn.Sleep (ProjectSleepSummary (..))
import Fisher.Role.AtcGate (AtcGateMode (..))
import Fisher.Search.StagePlan
import Fisher.Task.Dials (BehaviorDials (..), DialLevel (..), defaultDials)

baseCtx :: StageContext
baseCtx =
  StageContext
    { scNextCycle = 1
    , scMaxCycles = 3
    , scMaxIdleCycles = 2
    , scDefaultStageMinutes = 10
    , scRemainingSecs = 1800
    , scRemainingCapUsd = Just 5.0
    , scOpenGoals = [("lemma_long", 120), ("lemma_b", 40), ("lemma_a", 40)]
    , scHistory = []
    , scLastSleep = Nothing
    , scCurrentMode = StageFlat
    , scCurrentDials = defaultDials
    , scGraphAllowed = True
    }

mkSummary :: Int -> StageMode -> [Text] -> Maybe Double -> Maybe Double -> StageSummary
mkSummary cyc mode closed mRde mRc =
  StageSummary
    { ssCycle = cyc
    , ssMode = mode
    , ssAttemptedGoals = 3
    , ssClosedGoals = closed
    , ssRemainingGoals = ["lemma_long"]
    , ssElapsedSecs = 300
    , ssSpentUsd = 0.25
    , ssDriftRde = mRde
    , ssDriftRc = mRc
    }

mkSleep :: Maybe Double -> Maybe Double -> Int -> ProjectSleepSummary
mkSleep mRde mRc turns =
  ProjectSleepSummary
    { pssProjectKey = "proj-key"
    , pssProjectRoot = Just "/tmp/proj"
    , pssMineReport = Nothing
    , pssPolicyChanges = []
    , pssDriftRde = mRde
    , pssDriftRc = mRc
    , pssDriftTurns = turns
    , pssWarnings = []
    }

spec :: Spec
spec = describe "Fisher.Search.StagePlan" $ do
  describe "StageMode render and parse" $ do
    it "roundtrips flat and graph case-insensitively and rejects unknown modes" $ do
      renderStageMode StageFlat `shouldBe` "flat"
      renderStageMode StageGraph `shouldBe` "graph"
      parseStageMode "flat" `shouldBe` Right StageFlat
      parseStageMode " GRAPH " `shouldBe` Right StageGraph
      parseStageMode "hybrid" `shouldSatisfy` isLeft

  describe "heuristicStagePlan hard stop rules" $ do
    it "stops with all_goals_proved when scOpenGoals is empty" $ do
      let plan = heuristicStagePlan baseCtx {scOpenGoals = []}
      spStop plan `shouldBe` Just "all_goals_proved"
      spFocusGoals plan `shouldBe` []
      spSource plan `shouldBe` "heuristic"

    it "stops with max_cycles_reached when scNextCycle > scMaxCycles" $ do
      let plan = heuristicStagePlan baseCtx {scNextCycle = 4, scMaxCycles = 3}
      spStop plan `shouldBe` Just "max_cycles_reached"

    it "stops with budget_exhausted when scRemainingSecs < 60 and continues at 60" $ do
      spStop (heuristicStagePlan baseCtx {scRemainingSecs = 59.9}) `shouldBe` Just "budget_exhausted"
      spStop (heuristicStagePlan baseCtx {scRemainingSecs = 60.0}) `shouldBe` Nothing

    it "stops with cap_usd_exhausted when remaining USD cap <= 0" $ do
      spStop (heuristicStagePlan baseCtx {scRemainingCapUsd = Just 0.0}) `shouldBe` Just "cap_usd_exhausted"
      spStop (heuristicStagePlan baseCtx {scRemainingCapUsd = Just (-0.25)}) `shouldBe` Just "cap_usd_exhausted"
      spStop (heuristicStagePlan baseCtx {scRemainingCapUsd = Just 0.01}) `shouldBe` Nothing
      spStop (heuristicStagePlan baseCtx {scRemainingCapUsd = Nothing}) `shouldBe` Nothing

    it "stops with idle_stagnation on trailing zero-close stages and resets after progress" $ do
      let stagnant =
            baseCtx
              { scNextCycle = 3
              , scMaxCycles = 5
              , scMaxIdleCycles = 2
              , scHistory =
                  [ mkSummary 1 StageFlat ["g0"] Nothing Nothing
                  , mkSummary 2 StageGraph [] Nothing Nothing
                  , mkSummary 3 StageGraph [] Nothing Nothing
                  ]
              }
      spStop (heuristicStagePlan stagnant) `shouldBe` Just "idle_stagnation"

      let resetAfterProgress =
            baseCtx
              { scNextCycle = 4
              , scMaxCycles = 6
              , scMaxIdleCycles = 2
              , scHistory =
                  [ mkSummary 1 StageFlat [] Nothing Nothing
                  , mkSummary 2 StageGraph [] Nothing Nothing
                  , mkSummary 3 StageGraph ["g0"] Nothing Nothing
                  , mkSummary 4 StageGraph [] Nothing Nothing
                  ]
              }
      spStop (heuristicStagePlan resetAfterProgress) `shouldBe` Nothing

  describe "heuristicStagePlan mode escalation" $ do
    it "stays StageFlat on cycle 1 with empty history" $ do
      let plan = heuristicStagePlan baseCtx
      spMode plan `shouldBe` StageFlat
      spStop plan `shouldBe` Nothing

    it "escalates StageFlat -> StageGraph after a flat stage when scGraphAllowed is True" $ do
      let ctx =
            baseCtx
              { scNextCycle = 2
              , scHistory = [mkSummary 1 StageFlat ["g0"] (Just 0.1) (Just 95.0)]
              , scCurrentMode = StageFlat
              , scGraphAllowed = True
              }
      spMode (heuristicStagePlan ctx) `shouldBe` StageGraph

    it "stays StageFlat when scGraphAllowed is False" $ do
      let ctx =
            baseCtx
              { scNextCycle = 2
              , scHistory = [mkSummary 1 StageFlat ["g0"] (Just 0.1) (Just 95.0)]
              , scCurrentMode = StageFlat
              , scGraphAllowed = False
              }
      spMode (heuristicStagePlan ctx) `shouldBe` StageFlat

  describe "heuristicStagePlan drift-aware tuning" $ do
    it "tightens independence, atc_gate, and stall_rde when RDE >= 0.45" $ do
      let ctx =
            baseCtx
              { scNextCycle = 2
              , scHistory = [mkSummary 1 StageGraph ["g0"] (Just 0.10) (Just 95.0)]
              , scLastSleep = Just (mkSleep (Just 0.45) (Just 92.0) 6)
              , scCurrentMode = StageGraph
              }
          plan = heuristicStagePlan ctx
      bdIndependence (spDials plan) `shouldBe` DialLow
      spAtcGate plan `shouldBe` Just (AtcGateTau 0.20)
      spStallRde plan `shouldBe` Just 0.45

    it "tightens when RC < 85.0 on canonical 0..100 scale (falling back to scHistory when scLastSleep is Nothing)" $ do
      let ctx =
            baseCtx
              { scNextCycle = 2
              , scHistory = [mkSummary 1 StageGraph ["g0"] (Just 0.20) (Just 84.9)]
              , scLastSleep = Nothing
              , scCurrentMode = StageGraph
              }
          plan = heuristicStagePlan ctx
      bdIndependence (spDials plan) `shouldBe` DialLow
      spAtcGate plan `shouldBe` Just (AtcGateTau 0.20)
      spStallRde plan `shouldBe` Just 0.45

    it "does NOT trigger drift tightening on zero-turn Nothing drift or healthy metrics" $ do
      let zeroTurnCtx =
            baseCtx
              { scNextCycle = 2
              , scHistory = [mkSummary 1 StageGraph ["g0"] Nothing Nothing]
              , scLastSleep = Just (mkSleep Nothing Nothing 0)
              , scCurrentMode = StageGraph
              }
          zeroPlan = heuristicStagePlan zeroTurnCtx
      bdIndependence (spDials zeroPlan) `shouldBe` DialMedium
      spAtcGate zeroPlan `shouldBe` Nothing
      spStallRde zeroPlan `shouldBe` Nothing

      let healthyCtx =
            baseCtx
              { scNextCycle = 2
              , scHistory = [mkSummary 1 StageGraph ["g0"] (Just 0.44) (Just 85.0)]
              , scLastSleep = Just (mkSleep (Just 0.44) (Just 85.0) 10)
              , scCurrentMode = StageGraph
              }
          healthyPlan = heuristicStagePlan healthyCtx
      bdIndependence (spDials healthyPlan) `shouldBe` DialMedium
      spAtcGate healthyPlan `shouldBe` Nothing
      spStallRde healthyPlan `shouldBe` Nothing

    it "bumps bdCuriosity up one level when stalled in StageGraph with low drift" $ do
      let ctxLow =
            baseCtx
              { scNextCycle = 2
              , scMaxIdleCycles = 3
              , scCurrentMode = StageGraph
              , scCurrentDials = defaultDials {bdCuriosity = DialLow}
              , scHistory = [mkSummary 1 StageGraph [] (Just 0.15) (Just 95.0)]
              , scLastSleep = Just (mkSleep (Just 0.15) (Just 95.0) 5)
              }
          planMed = heuristicStagePlan ctxLow
      bdCuriosity (spDials planMed) `shouldBe` DialMedium
      spAtcGate planMed `shouldBe` Just AtcGateAuto

      let ctxMed = ctxLow {scCurrentDials = defaultDials {bdCuriosity = DialMedium}}
      bdCuriosity (spDials (heuristicStagePlan ctxMed)) `shouldBe` DialHigh

  describe "heuristicStagePlan focus ordering and budget clamping" $ do
    it "orders spFocusGoals shortest-statement-first with alphabetical tiebreak" $ do
      let plan = heuristicStagePlan baseCtx
      spFocusGoals plan `shouldBe` ["lemma_a", "lemma_b", "lemma_long"]

    it "clamps spStageMinutes to [1, floor (remainingSecs / 60)]" $ do
      spStageMinutes (heuristicStagePlan baseCtx {scDefaultStageMinutes = 25, scRemainingSecs = 600}) `shouldBe` 10
      spStageMinutes (heuristicStagePlan baseCtx {scDefaultStageMinutes = 5, scRemainingSecs = 600}) `shouldBe` 5
      spStageMinutes (heuristicStagePlan baseCtx {scDefaultStageMinutes = 5, scRemainingSecs = 90}) `shouldBe` 1
      spStageMinutes (heuristicStagePlan baseCtx {scDefaultStageMinutes = 0, scRemainingSecs = 600}) `shouldBe` 1

    it "is idempotent under clampStagePlan" $ do
      let plan = heuristicStagePlan baseCtx
      clampStagePlan baseCtx plan `shouldBe` plan

  describe "buildStagePlanPrompt" $ do
    it "builds a redacted prompt containing open goals and budget without leaking secrets or project paths" $ do
      let ctx =
            baseCtx
              { scOpenGoals = [("lemma.sk-1234567890abcdef1234", 50)]
              , scLastSleep = Just (mkSleep (Just 0.1) (Just 95.0) 3)
              }
          (sysPrompt, usrPrompt) = buildStagePlanPrompt ctx
      T.null sysPrompt `shouldBe` False
      T.isInfixOf "remaining_secs" usrPrompt `shouldBe` True
      T.isInfixOf "sk-1234567890abcdef1234" usrPrompt `shouldBe` False
      T.isInfixOf "/tmp/proj" usrPrompt `shouldBe` False

  describe "parseAndClampStagePlan" $ do
    let validJson =
          T.unlines
            [ "{"
            , "  \"mode\": \"graph\","
            , "  \"dials\": {\"curiosity\": \"high\", \"parallelism\": \"medium\", \"independence\": \"low\"},"
            , "  \"atc_gate\": \"0.25\","
            , "  \"stall_rde\": 0.40,"
            , "  \"stage_minutes\": 8,"
            , "  \"focus_goals\": [\"lemma_b\", \"lemma_a\"],"
            , "  \"stop\": null,"
            , "  \"rationale\": \"Escalate to graph and focus on short lemmas.\""
            , "}"
            ]

    it "parses valid JSON wrapped in <THINK> (with Unicode İ) and markdown code fences" $ do
      let raw = "<THINK>Analyzing İ drift and budget...</THINK>\n```json\n" <> validJson <> "```\n"
      case parseAndClampStagePlan baseCtx raw of
        Left err -> expectationFailure ("expected Right, got Left: " <> T.unpack err)
        Right plan -> do
          spSource plan `shouldBe` "llm"
          spMode plan `shouldBe` StageGraph
          spDials plan `shouldBe` BehaviorDials DialHigh DialMedium DialLow
          spAtcGate plan `shouldBe` Just (AtcGateTau 0.25)
          spStallRde plan `shouldBe` Just 0.40
          spStageMinutes plan `shouldBe` 8
          spFocusGoals plan `shouldBe` ["lemma_b", "lemma_a"]
          spStop plan `shouldBe` Nothing

    it "rejects schema violations (missing fields, bad enums, extra properties)" $ do
      parseAndClampStagePlan baseCtx "{\"mode\":\"graph\"}" `shouldSatisfy` isLeft
      let badMode = T.replace "\"graph\"" "\"turbo\"" validJson
      parseAndClampStagePlan baseCtx badMode `shouldSatisfy` isLeft
      let extraProp = T.replace "\"stop\": null," "\"stop\": null, \"unknown\": 1," validJson
      parseAndClampStagePlan baseCtx extraProp `shouldSatisfy` isLeft

    it "clamps over-budget stage_minutes, strips hallucinated goals, and clamps stall_rde" $ do
      let overJson =
            T.unlines
              [ "{"
              , "  \"mode\": \"graph\","
              , "  \"dials\": {\"curiosity\": \"medium\", \"parallelism\": \"medium\", \"independence\": \"medium\"},"
              , "  \"atc_gate\": \"auto\","
              , "  \"stall_rde\": 9.5,"
              , "  \"stage_minutes\": 999,"
              , "  \"focus_goals\": [\"hallucinated_1\", \"lemma_long\", \"hallucinated_2\"],"
              , "  \"stop\": null,"
              , "  \"rationale\": \"Try long budget.\""
              , "}"
              ]
          ctx = baseCtx {scRemainingSecs = 420}
      case parseAndClampStagePlan ctx overJson of
        Left err -> expectationFailure (T.unpack err)
        Right plan -> do
          spStageMinutes plan `shouldBe` 7
          spFocusGoals plan `shouldBe` ["lemma_long"]
          spStallRde plan `shouldBe` Just 2.00

    it "falls back to shortest-first all open goals when all proposed focus_goals are hallucinated" $ do
      let badGoals = T.replace "[\"lemma_b\", \"lemma_a\"]" "[\"nope_1\", \"nope_2\"]" validJson
      case parseAndClampStagePlan baseCtx badGoals of
        Left err -> expectationFailure (T.unpack err)
        Right plan ->
          spFocusGoals plan `shouldBe` ["lemma_a", "lemma_b", "lemma_long"]

    it "clamps low stall_rde to 0.05 and rejects non-finite stall_rde" $ do
      let lowRde = T.replace "0.40" "0.01" validJson
      case parseAndClampStagePlan baseCtx lowRde of
        Left err -> expectationFailure (T.unpack err)
        Right plan -> spStallRde plan `shouldBe` Just 0.05

      let nanRde = T.replace "0.40" "NaN" validJson
      parseAndClampStagePlan baseCtx nanRde `shouldSatisfy` isLeft

      let infRde = T.replace "0.40" "Infinity" validJson
      parseAndClampStagePlan baseCtx infRde `shouldSatisfy` isLeft

    it "forces StageFlat when scGraphAllowed is False" $ do
      case parseAndClampStagePlan baseCtx {scGraphAllowed = False} validJson of
        Left err -> expectationFailure (T.unpack err)
        Right plan -> spMode plan `shouldBe` StageFlat

    it "enforces hard stop rules even when the LLM asks to continue" $ do
      let exhaustedCtx = baseCtx {scRemainingSecs = 30}
      case parseAndClampStagePlan exhaustedCtx validJson of
        Left err -> expectationFailure (T.unpack err)
        Right plan -> spStop plan `shouldBe` Just "budget_exhausted"

      let allProvedCtx = baseCtx {scOpenGoals = []}
      case parseAndClampStagePlan allProvedCtx validJson of
        Left err -> expectationFailure (T.unpack err)
        Right plan -> do
          spStop plan `shouldBe` Just "all_goals_proved"
          spFocusGoals plan `shouldBe` []

    it "preserves LLM-proposed stop reason when no hard stop applies" $ do
      let stopJson = T.replace "\"stop\": null" "\"stop\": \"diminishing_returns\"" validJson
      case parseAndClampStagePlan baseCtx stopJson of
        Left err -> expectationFailure (T.unpack err)
        Right plan -> spStop plan `shouldBe` Just "diminishing_returns"

    it "accepts numeric, off, and null atc_gate values and sanitizes invalid values in clampStagePlan" $ do
      let numGate = T.replace "\"0.25\"" "0.3" validJson
      case parseAndClampStagePlan baseCtx numGate of
        Left err -> expectationFailure (T.unpack err)
        Right plan -> spAtcGate plan `shouldBe` Just (AtcGateTau 0.3)

      let offGate = T.replace "\"0.25\"" "\"off\"" validJson
      case parseAndClampStagePlan baseCtx offGate of
        Left err -> expectationFailure (T.unpack err)
        Right plan -> spAtcGate plan `shouldBe` Just AtcGateOff

      let nullGate = T.replace "\"0.25\"" "null" validJson
      case parseAndClampStagePlan baseCtx nullGate of
        Left err -> expectationFailure (T.unpack err)
        Right plan -> spAtcGate plan `shouldBe` Nothing

      let badPlan =
            (heuristicStagePlan baseCtx)
              { spStallRde = Just (0 / 0)
              , spAtcGate = Just (AtcGateTau (-0.5))
              }
          clamped = clampStagePlan baseCtx badPlan
      spStallRde clamped `shouldBe` Nothing
      spAtcGate clamped `shouldBe` Nothing

  describe "planNextStage" $ do
    it "uses heuristicStagePlan directly when LLM callback is Nothing" $ do
      plan <- planNextStage Nothing baseCtx
      plan `shouldBe` heuristicStagePlan baseCtx

    it "skips calling the LLM when a hard stop rule already holds" $ do
      calls <- newIORef (0 :: Int)
      let fakeLlm _ _ = do
            modifyIORef' calls (+ 1)
            pure (Right "{}")
      plan <- planNextStage (Just fakeLlm) baseCtx {scRemainingCapUsd = Just 0.0}
      n <- readIORef calls
      n `shouldBe` 0
      spStop plan `shouldBe` Just "cap_usd_exhausted"
      spSource plan `shouldBe` "heuristic"

    it "returns clamped LLM plan with spSource == llm on valid reply" $ do
      let reply =
            "{\"mode\":\"graph\",\"dials\":{\"curiosity\":\"high\",\"parallelism\":\"low\",\"independence\":\"medium\"},"
              <> "\"atc_gate\":\"auto\",\"stall_rde\":0.5,\"stage_minutes\":12,"
              <> "\"focus_goals\":[\"lemma_a\"],\"stop\":null,\"rationale\":\"Focus on lemma_a.\"}"
      plan <- planNextStage (Just (\_ _ -> pure (Right reply))) baseCtx
      spSource plan `shouldBe` "llm"
      spMode plan `shouldBe` StageGraph
      spFocusGoals plan `shouldBe` ["lemma_a"]

    it "falls back cleanly to heuristicStagePlan on LLM transport error or malformed reply" $ do
      let heur = heuristicStagePlan baseCtx
      p1 <- planNextStage (Just (\_ _ -> pure (Left "timeout"))) baseCtx
      spSource p1 `shouldBe` "heuristic"
      spMode p1 `shouldBe` spMode heur
      spFocusGoals p1 `shouldBe` spFocusGoals heur
      T.isInfixOf "fallback" (T.toLower (spRationale p1)) `shouldBe` True

      p2 <- planNextStage (Just (\_ _ -> pure (Right "not json at all"))) baseCtx
      spSource p2 `shouldBe` "heuristic"
      spMode p2 `shouldBe` spMode heur
      spFocusGoals p2 `shouldBe` spFocusGoals heur

      p3 <- planNextStage (Just (\_ _ -> ioError (userError "network down"))) baseCtx
      spSource p3 `shouldBe` "heuristic"
      spMode p3 `shouldBe` spMode heur
      T.isInfixOf "fallback" (T.toLower (spRationale p3)) `shouldBe` True

  describe "ToJSON serialization" $ do
    it "serializes StagePlan with expected top-level keys" $ do
      let val = toJSON (heuristicStagePlan baseCtx)
      case val of
        Object o -> do
          KM.member "mode" o `shouldBe` True
          KM.member "dials" o `shouldBe` True
          KM.member "atc_gate" o `shouldBe` True
          KM.member "stall_rde" o `shouldBe` True
          KM.member "stage_minutes" o `shouldBe` True
          KM.member "focus_goals" o `shouldBe` True
          KM.member "stop" o `shouldBe` True
          KM.member "rationale" o `shouldBe` True
          KM.member "source" o `shouldBe` True
        other -> expectationFailure ("expected JSON object, got: " <> show other)
