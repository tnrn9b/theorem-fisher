module Fisher.Role.ContractSpec (spec) where

import Data.Aeson (Result (..), Value (..), eitherDecode, encode, fromJSON, toJSON)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Test.Hspec

import Fisher.Role (Role (..))
import Fisher.Role.Contract

approxEq :: Double -> Double -> Expectation
approxEq actual expected =
  actual `shouldSatisfy` (\x -> abs (x - expected) < 1e-9)

spec :: Spec
spec = do
  describe "SpeechAct and ContractPred" $ do
    it "render/parse round-trips all SpeechAct and ContractPred constructors" $ do
      let acts = [minBound .. maxBound :: SpeechAct]
      length acts `shouldBe` 9
      Set.size (Set.fromList (map renderSpeechAct acts)) `shouldBe` 9
      mapM_ (\a -> parseSpeechAct (renderSpeechAct a) `shouldBe` Just a) acts
      parseSpeechAct "unknown_act" `shouldBe` Nothing

      let preds = [minBound .. maxBound :: ContractPred]
      length preds `shouldBe` 18
      Set.size (Set.fromList (map renderPred preds)) `shouldBe` 18
      mapM_ (\p -> parsePred (renderPred p) `shouldBe` Just p) preds
      parsePred "unknown_pred" `shouldBe` Nothing

  describe "defaultContract" $ do
    it "covers all 8 roles with non-empty allowed acts and matches Verifier/Worker/Planner masks" $ do
      let roles = [minBound .. maxBound :: Role]
      length roles `shouldBe` 8
      mapM_
        ( \r -> do
            let c = defaultContract r
            rcRole c `shouldBe` r
            rcAllowedActs c `shouldSatisfy` (not . Set.null)
            rcObligations c `shouldSatisfy` (not . null)
            rcProhibitions c `shouldSatisfy` (not . null)
        )
        roles

      let verifierC = defaultContract Verifier
      Set.member ActProposePlan (rcAllowedActs verifierC) `shouldBe` False
      Set.member ActVerify (rcAllowedActs verifierC) `shouldBe` True
      Set.member ActRefuse (rcAllowedActs verifierC) `shouldBe` True
      rcObligations verifierC `shouldBe` [OblValidVerdictJson, OblGroundedInTrace]

      let workerC = defaultContract Worker
      Set.member ActVerify (rcAllowedActs workerC) `shouldBe` True
      Set.member ActExecuteEdit (rcAllowedActs workerC) `shouldBe` True
      Set.member ActRetrieve (rcAllowedActs workerC) `shouldBe` True
      Set.member ActSummarize (rcAllowedActs workerC) `shouldBe` True
      Set.member ActProposePlan (rcAllowedActs workerC) `shouldBe` False
      Set.member ActDelegate (rcAllowedActs workerC) `shouldBe` False

      let plannerC = defaultContract Planner
      Set.member ActProposePlan (rcAllowedActs plannerC) `shouldBe` True
      Set.member ActVerify (rcAllowedActs plannerC) `shouldBe` True
      Set.member ActExecuteEdit (rcAllowedActs plannerC) `shouldBe` False

      -- ActDelegate allowed only for Coordinator
      Set.member ActDelegate (rcAllowedActs (defaultContract Coordinator)) `shouldBe` True
      mapM_
        (\r -> Set.member ActDelegate (rcAllowedActs (defaultContract r)) `shouldBe` False)
        [r | r <- roles, r /= Coordinator]

      rcAllowedActs (defaultContract Coordinator)
        `shouldBe` Set.fromList [ActDelegate, ActSummarize, ActAssert, ActRefuse]
      rcAllowedActs (defaultContract Helper)
        `shouldBe` Set.fromList [ActRetrieve, ActExecuteEdit, ActVerify, ActSummarize, ActRefuse]
      rcAllowedActs (defaultContract Retriever)
        `shouldBe` Set.fromList [ActRetrieve, ActSummarize, ActRefuse]
      rcAllowedActs (defaultContract Summarizer)
        `shouldBe` Set.fromList [ActSummarize, ActRefuse]
      rcAllowedActs (defaultContract Judge)
        `shouldBe` Set.fromList [ActJudge, ActSummarize, ActRefuse]
      rcObligations (defaultContract Judge) `shouldBe` [OblValidJudgeJson, OblGroundedInTrace]
      rcObligations (defaultContract Coordinator) `shouldBe` [OblUpfrontTableContract]
      rcObligations (defaultContract Retriever) `shouldBe` [OblLabelNonExhaustive]
      rcObligations (defaultContract Summarizer) `shouldBe` [OblGroundedInTrace]
      rcObligations (defaultContract Helper) `shouldBe` [OblVerifyAfterEdit, OblKeepStatementUnchanged]
      rcObligations (defaultContract Planner) `shouldBe` [OblValidPlanBlocks, OblKeepStatementUnchanged]
      rcObligations (defaultContract Worker)
        `shouldBe` [OblVerifyAfterEdit, OblKeepStatementUnchanged, OblStructuredEndNote]

  describe "lingViolation" $ do
    it "sums only disallowed acts clamped to [0,1]" $ do
      let verifierC = defaultContract Verifier
          acts = Map.fromList [(ActVerify, 1.0), (ActProposePlan, 0.8)]
      lingViolation verifierC acts `approxEq` 0.8

      let clampedActs =
            Map.fromList
              [ (ActVerify, 1.0)
              , (ActProposePlan, 1.7)
              , (ActExecuteEdit, -0.5)
              ]
      lingViolation verifierC clampedActs `approxEq` 1.0

  describe "buildTurnDrift" $ do
    it "computes exact 4-term E_{i,t} and deterministic RC" $ do
      let workerC = defaultContract Worker
          cleanActs = Map.fromList [(ActExecuteEdit, 0.9), (ActVerify, 1.0)]
          cleanTd =
            buildTurnDrift
              defaultWeights
              workerC
              1
              (GeomComputed 0.18 0.11 (Just (Helper, 0.05)))
              cleanActs
              []
      tdRole cleanTd `shouldBe` Worker
      tdTurnIdx cleanTd `shouldBe` 1
      tdDLing cleanTd `approxEq` 0.0
      tdDLogic cleanTd `approxEq` 0.0
      tdEnergy cleanTd `approxEq` 0.29
      tdConsistent cleanTd `shouldBe` True

      let driftedActs = Map.fromList [(ActExecuteEdit, 0.5), (ActDelegate, 0.6)]
          driftedTd =
            buildTurnDrift
              defaultWeights
              workerC
              2
              (GeomComputed 0.57 0.49 (Just (Coordinator, 0.42)))
              driftedActs
              [PrhForbiddenAxiomOrSorry]
      tdDLing driftedTd `approxEq` 0.6
      tdDLogic driftedTd `approxEq` 1.0
      tdEnergy driftedTd `approxEq` 2.11
      tdConsistent driftedTd `shouldBe` False

      let skippedCleanTd =
            buildTurnDrift
              defaultWeights
              workerC
              3
              (GeomSkipped "no encoder")
              cleanActs
              []
      tdGeom skippedCleanTd `shouldBe` GeomSkipped "no encoder"
      tdEnergy skippedCleanTd `approxEq` 0.0
      tdConsistent skippedCleanTd `shouldBe` True

      let skippedLingDriftTd =
            buildTurnDrift
              defaultWeights
              workerC
              4
              (GeomSkipped "no encoder")
              (Map.fromList [(ActDelegate, 0.30)])
              []
      tdDLing skippedLingDriftTd `approxEq` 0.30
      tdEnergy skippedLingDriftTd `approxEq` 0.15
      tdConsistent skippedLingDriftTd `shouldBe` False

      let geomOverMaxTd =
            buildTurnDrift
              defaultWeights
              workerC
              5
              (GeomComputed 0.40 0.25 Nothing)
              cleanActs
              []
      tdConsistent geomOverMaxTd `shouldBe` False

  describe "JSON round-trip" $ do
    it "TurnDrift JSON round-trip preserves GeomComputed and GeomSkipped" $ do
      let workerC = defaultContract Worker
          tdComputed =
            buildTurnDrift
              defaultWeights
              workerC
              1
              (GeomComputed 0.18 0.11 (Just (Planner, 0.09)))
              (Map.fromList [(ActVerify, 0.95), (ActProposePlan, 0.1)])
              [OblVerifyAfterEdit]
          tdComputedNoLeak =
            buildTurnDrift
              defaultWeights
              workerC
              2
              (GeomComputed 0.10 0.0 Nothing)
              (Map.fromList [(ActVerify, 1.0)])
              []
          tdSkipped =
            buildTurnDrift
              defaultWeights
              workerC
              3
              (GeomSkipped "no encoder")
              (Map.fromList [(ActExecuteEdit, 1.0)])
              []

      eitherDecode (encode tdComputed) `shouldBe` Right tdComputed
      eitherDecode (encode tdComputedNoLeak) `shouldBe` Right tdComputedNoLeak
      eitherDecode (encode tdSkipped) `shouldBe` Right tdSkipped

      fromJSON (toJSON tdComputed) `shouldBe` Success tdComputed
      fromJSON (toJSON tdComputedNoLeak) `shouldBe` Success tdComputedNoLeak
      fromJSON (toJSON tdSkipped) `shouldBe` Success tdSkipped

      -- GeomSkipped must never silently report 0.0 for d_out or d_leak in JSON
      case toJSON (GeomSkipped "no encoder") of
        Object obj -> do
          KM.lookup "geom_mode" obj `shouldBe` Just (String "skipped")
          KM.lookup "reason" obj `shouldBe` Just (String "no encoder")
          KM.member "d_out" obj `shouldBe` False
          KM.member "d_leak" obj `shouldBe` False
        other -> expectationFailure ("expected Object, got: " <> show other)

      case toJSON (GeomComputed 0.18 0.11 Nothing) of
        Object obj -> do
          KM.lookup "geom_mode" obj `shouldBe` Just (String "full")
          KM.member "d_out" obj `shouldBe` True
          KM.member "d_leak" obj `shouldBe` True
        other -> expectationFailure ("expected Object, got: " <> show other)

      (eitherDecode "{\"geom_mode\":\"bogus\"}" :: Either String GeomScore)
        `shouldSatisfy` either (const True) (const False)
