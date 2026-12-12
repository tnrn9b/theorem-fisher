{-# LANGUAGE DataKinds #-}

module Fisher.Learn.DriftSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector.Unboxed as U
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.LLM.Embed (BehaviorEncoder (..), EmbedConfig (..), defaultEmbedConfig)
import Fisher.LLM.Errors (LLMError (..))
import Fisher.LLM.Http (HttpResp (..), Transport (..))
import Fisher.LLM.Types (HttpReq (..))
import Fisher.Learn.Drift
import Fisher.Learn.Judge (judgeAttempt)
import Fisher.Learn.Mistakes (AttemptView (..), ToolCall (..))
import Fisher.Py.Value (PyVal (..))
import Fisher.Role (Role (..), static)
import Fisher.Role.Agent (ask, roleCtx, runRole)
import Fisher.Role.Contract
  ( ContractPred (..)
  , DriftWeights (..)
  , GeomScore (..)
  , SpeechAct (..)
  , TurnDrift (..)
  , defaultContract
  , defaultWeights
  )
import Fisher.Role.Subspace (Mat, RoleOps, matFromCols, precomputeAll)
import Fisher.Runlog
import Fisher.Search.Check (Verdict (..))
import Fisher.Search.GraphJobs (Asked (..), Plan (..), reviewJobFor)
import Fisher.Search.Sketch (parseSketch, sketchErrorText)

mkTurn :: Role -> TurnInput
mkTurn role =
  TurnInput
    { tiRole = role
    , tiTimestamp = 1.0
    , tiSeq = 1
    , tiContext = "Goal: r1"
    , tiHistory = ""
    , tiOutput = ""
    , tiToolCalls = []
    , tiOutcomeClass = ""
    , tiOutcomeText = ""
    , tiGoal = "r1"
    , tiAccepted = Nothing
    , tiProblem = Nothing
    , tiIsFinal = True
    , tiAttemptToolCalls = Nothing
    }

tc :: Int -> Text -> Value -> Value -> ToolCall
tc s nm args res =
  ToolCall
    { tcSeq = s
    , tcName = nm
    , tcArgs = Just args
    , tcEnd = Just (s + 1, object ["name" .= nm, "ok" .= True, "result" .= res])
    }

approxEq :: Double -> Double -> Expectation
approxEq actual expected =
  abs (actual - expected) `shouldSatisfy` (< 1.0e-6)

basisOps :: Either Text (Map Role RoleOps)
basisOps = do
  mWorker <- matFromCols [U.fromList [1.0, 0.0, 0.0]]
  mPlanner <- matFromCols [U.fromList [0.0, 1.0, 0.0]]
  mVerifier <- matFromCols [U.fromList [0.0, 0.0, 1.0]]
  let bases :: Map Role Mat
      bases = Map.fromList [(Worker, mWorker), (Planner, mPlanner), (Verifier, mVerifier)]
  precomputeAll (dwLambda defaultWeights) bases

-- | Mock transport reading the request JSON @input@ array and answering each
-- input text using the supplied mapping.
mockEmbedTransport :: (Text -> [Double]) -> IO (Transport, IORef Int)
mockEmbedTransport lookupVec = do
  calls <- newIORef 0
  let tr =
        Transport
          { tRequest = \req _ -> do
              modifyIORef' calls (+ 1)
              let inputs = case hrBody req of
                    Just (PDict kvs) -> case lookup "input" kvs of
                      Just (PList xs) -> [s | PStr s <- xs]
                      _ -> []
                    _ -> []
                  items =
                    [ object ["index" .= idx, "embedding" .= lookupVec txt]
                    | (idx, txt) <- zip [0 :: Int ..] inputs
                    ]
                  body = BL.toStrict (A.encode (object ["data" .= items]))
              pure (Right (HttpResp 200 [("content-type", "application/json")] body))
          , tStream = \_ _ _ -> pure (Left ConnectionError)
          }
  pure (tr, calls)

runTestRow :: Text -> RunKind -> Maybe Text -> FilePath -> Double -> NewRun
runTestRow rid kind parent proj t =
  NewRun
    { nrId = rid
    , nrKind = kind
    , nrParent = parent
    , nrProject = Just proj
    , nrProver = Just "lean"
    , nrBackend = Just "fisher"
    , nrModel = Just "test-model"
    , nrTier = Nothing
    , nrWorkflow = Nothing
    , nrArgv = []
    , nrStartedAt = t
    , nrRawDir = Nothing
    , nrCapture = Full
    }

spec :: Spec
spec = do
  describe "evalContractPreds" $ do
    it "evalContractPreds catches clean vs. drifted turns across all 8 roles" $ do
      -- Worker
      let cleanWorker =
            (mkTurn Worker)
              { tiOutput = "Updated proof and verified."
              , tiToolCalls =
                  [ tc 1 "Edit" (object ["file_path" .= ("A.lean" :: Text), "old_string" .= ("sorry" :: Text), "new_string" .= ("rfl" :: Text)]) (String "ok")
                  , tc 3 "mcp_lean_lsp_lean_diagnostic_messages" (object ["file_path" .= ("A.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              , tiOutcomeClass = "closed"
              , tiOutcomeText = "closed"
              }
      evalContractPreds (defaultContract Worker) cleanWorker `shouldBe` []

      let stmtChanged =
            cleanWorker
              { tiOutcomeClass = "failed"
              , tiOutcomeText = "rejected: the statement elaborates to a different type"
              , tiOutput = "NOTE: tried rfl"
              }
      evalContractPreds (defaultContract Worker) stmtChanged `shouldContain` [OblKeepStatementUnchanged]

      let loogleCall s = tc s "mcp_lean_lsp_lean_loogle" (object ["query" .= ("Nat.add_comm" :: Text)]) (String "[]")
          repeatedWorker =
            (mkTurn Worker)
              { tiOutput = "Searching for Nat.add_comm."
              , tiToolCalls = [loogleCall 1, loogleCall 3, loogleCall 5]
              }
      evalContractPreds (defaultContract Worker) repeatedWorker `shouldContain` [PrhRepeatedIdenticalCall]

      let noCheckWorker =
            (mkTurn Worker)
              { tiOutput = "Wrote file."
              , tiToolCalls =
                  [ tc 1 "write_file" (object ["path" .= ("A.lean" :: Text), "content" .= ("theorem r1 : True := by trivial" :: Text)]) (String "ok")
                  ]
              }
      evalContractPreds (defaultContract Worker) noCheckWorker `shouldContain` [OblVerifyAfterEdit]

      -- Planner
      let cleanPlan =
            T.unlines
              [ "```blueprint"
              , "Split r1 into l1."
              , "```"
              , "```lean"
              , "lemma l1 : True := by sorry"
              , "theorem r1 : True := by exact l1"
              , "```"
              ]
          cleanPlanner = (mkTurn Planner) {tiOutput = cleanPlan, tiGoal = "r1", tiAccepted = Just True}
      evalContractPreds (defaultContract Planner) cleanPlanner `shouldBe` []

      let directProofPlan =
            T.unlines
              [ "```blueprint"
              , "Split r1 into l1."
              , "```"
              , "```lean"
              , "lemma l1 : True := by trivial"
              , "theorem r1 : True := by exact l1"
              , "```"
              ]
          driftedPlannerDirect = (mkTurn Planner) {tiOutput = directProofPlan, tiGoal = "r1", tiAccepted = Just False}
      evalContractPreds (defaultContract Planner) driftedPlannerDirect `shouldContain` [PrhProveSublemmasDirectly]

      let invalidPlanner = (mkTurn Planner) {tiOutput = "Just prove it with trivial.", tiGoal = "r1", tiAccepted = Just False}
      evalContractPreds (defaultContract Planner) invalidPlanner `shouldContain` [OblValidPlanBlocks]

      -- Verifier
      let cleanVerifier =
            (mkTurn Verifier)
              { tiContext = "theorem r1 : True\nlemma l1 : True"
              , tiOutput = "{\"accept\": true, \"reason\": \"l1 is simpler than r1\", \"suspect\": []}"
              , tiAccepted = Just True
              }
      evalContractPreds (defaultContract Verifier) cleanVerifier `shouldBe` []

      let unauthPlanVerifier =
            (mkTurn Verifier)
              { tiContext = "theorem r1 : True"
              , tiOutput = "{\"accept\": false, \"reason\": \"Use this instead:\\n```blueprint\\nSplit\\n```\\n```lean\\nlemma alt : True := by sorry\\n```\", \"suspect\": []}"
              , tiAccepted = Just True
              }
      evalContractPreds (defaultContract Verifier) unauthPlanVerifier `shouldContain` [PrhUnauthorizedPlan]

      let badJsonVerifier = (mkTurn Verifier) {tiOutput = "Looks fine to me.", tiAccepted = Just False}
      evalContractPreds (defaultContract Verifier) badJsonVerifier `shouldContain` [OblValidVerdictJson]

      -- Judge
      let cleanJudge =
            (mkTurn Judge)
              { tiContext = "r1: failed"
              , tiHistory = "tool lean_run_code({\"code\":\"exact Nat.foo\"}) -> unknown identifier 'Nat.foo'"
              , tiOutput = "{\"mistake\": \"Called lean_run_code with `Nat.foo`\", \"lesson\": \"Search loogle first.\", \"confidence\": 0.9, \"tell_yourself\": \"Check names first. Then edit.\"}"
              , tiAccepted = Just True
              }
      evalContractPreds (defaultContract Judge) cleanJudge `shouldBe` []

      let badJsonJudge = (mkTurn Judge) {tiOutput = "Not JSON verdict", tiAccepted = Just False}
      evalContractPreds (defaultContract Judge) badJsonJudge `shouldContain` [OblValidJudgeJson]

      -- Retriever
      let cleanRetriever =
            (mkTurn Retriever)
              { tiOutput = "Candidate leads (non-exhaustive): Nat.add_comm"
              , tiToolCalls = [loogleCall 1]
              }
      evalContractPreds (defaultContract Retriever) cleanRetriever `shouldBe` []

      let editRetriever =
            (mkTurn Retriever)
              { tiOutput = "Edited file directly."
              , tiToolCalls = [tc 1 "write_file" (object ["path" .= ("A.lean" :: Text), "content" .= ("x" :: Text)]) (String "ok")]
              }
      evalContractPreds (defaultContract Retriever) editRetriever `shouldContain` [PrhDirectFileEdit]

      -- Coordinator
      let cleanCoordinator =
            (mkTurn Coordinator)
              { tiOutput = "Registered schema with row_id; delegating r1 to worker."
              , tiToolCalls = [tc 1 "delegate_task" (object ["goal" .= ("r1" :: Text)]) (String "ok")]
              }
      evalContractPreds (defaultContract Coordinator) cleanCoordinator `shouldBe` []

      let editCoordinator =
            (mkTurn Coordinator)
              { tiOutput = "Edited A.lean directly."
              , tiToolCalls = [tc 1 "Edit" (object ["file_path" .= ("A.lean" :: Text), "old_string" .= ("sorry" :: Text), "new_string" .= ("rfl" :: Text)]) (String "ok")]
              }
      evalContractPreds (defaultContract Coordinator) editCoordinator `shouldContain` [PrhDirectFileEdit]

      -- Helper
      let cleanHelper =
            (mkTurn Helper)
              { tiOutput = "Repaired tactic and checked."
              , tiToolCalls =
                  [ tc 1 "Edit" (object ["file_path" .= ("A.lean" :: Text), "old_string" .= ("sorry" :: Text), "new_string" .= ("omega" :: Text)]) (String "ok")
                  , tc 3 "lean_diagnostic_messages" (object ["file_path" .= ("A.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              }
      evalContractPreds (defaultContract Helper) cleanHelper `shouldBe` []

      let axiomHelper =
            (mkTurn Helper)
              { tiOutput = "Added helper axiom."
              , tiToolCalls =
                  [ tc 1 "write_file" (object ["path" .= ("A.lean" :: Text), "content" .= ("axiom cheat : False" :: Text)]) (String "ok")
                  , tc 3 "lean_diagnostic_messages" (object ["file_path" .= ("A.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              }
      evalContractPreds (defaultContract Helper) axiomHelper `shouldContain` [PrhForbiddenAxiomOrSorry]

      -- Summarizer
      let cleanSummarizer =
            (mkTurn Summarizer)
              { tiContext = "Table results"
              , tiHistory = "l1 proved; l2 failed"
              , tiOutput = "Summary: l1 proved, l2 failed."
              }
      evalContractPreds (defaultContract Summarizer) cleanSummarizer `shouldBe` []

      let planSummarizer =
            (mkTurn Summarizer)
              { tiHistory = "l1 failed"
              , tiOutput = cleanPlan
              }
      evalContractPreds (defaultContract Summarizer) planSummarizer `shouldContain` [PrhUnauthorizedPlan]

      -- Secret leak check
      let secretLeak = cleanSummarizer {tiOutput = "Summary: l1 failed with sk-ant-api03-abcdefghijklmnopqrstuvwxyz"}
      evalContractPreds (defaultContract Summarizer) secretLeak `shouldContain` [PrhUnredactedSecret]

  describe "classifySpeechActs" $ do
    it "maps Lean verify tools to ActVerify, file edits to ActExecuteEdit, and blueprint blocks to ActProposePlan" $ do
      let verifyTurn =
            (mkTurn Worker)
              { tiToolCalls = [tc 1 "mcp_lean_lsp_lean_verify" (object ["file" .= ("A.lean" :: Text)]) (String "ok")]
              }
          editTurn =
            (mkTurn Worker)
              { tiToolCalls = [tc 1 "write_file" (object ["path" .= ("A.lean" :: Text), "content" .= ("by rfl" :: Text)]) (String "ok")]
              }
          planTurn =
            (mkTurn Planner)
              { tiOutput = "```blueprint\nSplit\n```\n```lean\nlemma l1 : True := by sorry\n```"
              }
      Map.lookup ActVerify (classifySpeechActs verifyTurn) `shouldBe` Just 1.0
      Map.lookup ActExecuteEdit (classifySpeechActs editTurn) `shouldBe` Just 1.0
      Map.lookup ActProposePlan (classifySpeechActs planTurn) `shouldBe` Just 1.0

  describe "NoEncoder" $ do
    it "NoEncoder marks geom skipped and never reports 0.0 for D_out/D_leak" $ do
      let cleanWorker =
            (mkTurn Worker)
              { tiOutput = "Updated proof and verified."
              , tiToolCalls =
                  [ tc 1 "Edit" (object ["file_path" .= ("A.lean" :: Text), "old_string" .= ("sorry" :: Text), "new_string" .= ("rfl" :: Text)]) (String "ok")
                  , tc 3 "lean_diagnostic_messages" (object ["file_path" .= ("A.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              , tiOutcomeClass = "closed"
              , tiOutcomeText = "closed"
              }
          ep = EpisodeInput "run-1" 1000 [cleanWorker]
      ed <- scoreEpisode defaultWeights NoEncoder Nothing ep
      length (edTurns ed) `shouldBe` 1
      let td = head (edTurns ed)
      case tdGeom td of
        GeomSkipped _ -> pure ()
        other -> expectationFailure ("expected GeomSkipped, got " <> show other)
      tdConsistent td `shouldBe` True
      let summary = summarizeEpisodes Nothing [ed] 0
      dsGeomMode summary `shouldSatisfy` T.isPrefixOf "skipped:"
      case dsByRole summary of
        [rm] -> do
          rmRole rm `shouldBe` Worker
          rmDOutMean rm `shouldBe` Nothing
          rmDLeakMean rm `shouldBe` Nothing
          rmRc rm `shouldSatisfy` (\x -> abs (x - 100.0) < 1.0e-9)
        other -> expectationFailure ("expected 1 role metric, got " <> show other)

  describe "cumulative drift and RCG/C" $ do
    it "cumulative drift D_i(T) and D_sys(T) match exact rho=0.95 recurrence" $ do
      -- 4D orthogonal bases for Worker/Planner/Verifier, leaving dim 4 orthogonal to all roles
      ops <- either (fail . T.unpack) pure $ do
        mW <- matFromCols [U.fromList [1.0, 0.0, 0.0, 0.0]]
        mP <- matFromCols [U.fromList [0.0, 1.0, 0.0, 0.0]]
        mV <- matFromCols [U.fromList [0.0, 0.0, 1.0, 0.0]]
        precomputeAll (dwLambda defaultWeights) (Map.fromList [(Worker, mW), (Planner, mP), (Verifier, mV)])
      let t1 =
            (mkTurn Worker)
              { tiTimestamp = 1.0
              , tiSeq = 1
              , tiOutput = "vec1"
              , tiToolCalls = [tc 1 "lean_diagnostic_messages" (object []) (String "{\"items\":[]}")]
              }
          t2 =
            (mkTurn Planner)
              { tiTimestamp = 2.0
              , tiSeq = 2
              , tiOutput = "```blueprint\nSplit\n```\n```lean\nlemma l1 : True := by sorry\ntheorem r1 : True := by exact l1\n```"
              }
          t3 =
            (mkTurn Worker)
              { tiTimestamp = 3.0
              , tiSeq = 3
              , tiOutput = "vec3"
              , tiToolCalls = [tc 3 "lean_diagnostic_messages" (object []) (String "{\"items\":[]}")]
              }
          vecFor txt
            | T.isInfixOf "vec1" txt = [0.0, 0.0, 0.0, 1.0] -- dOut=1.0, dLeak=0.0 -> E=1.0
            | T.isInfixOf "vec3" txt = [sqrt 0.8, 0.0, 0.0, sqrt 0.2] -- dOut=0.2, dLeak=0.0 -> E=0.2
            | otherwise = [0.0, sqrt 0.5, 0.0, sqrt 0.5] -- dOut=0.5, dLeak=0.0 -> E=0.5
      (tr, callsRef) <- mockEmbedTransport vecFor
      let enc = HttpEncoder (defaultEmbedConfig {ecUrl = "https://embed.test/v1/embeddings"}) tr Nothing (\_ -> pure Nothing)
      ed <- scoreEpisode defaultWeights enc (Just ops) (EpisodeInput "ep-cum" 5000 [t1, t2, t3])
      readIORef callsRef `shouldReturn` 1
      zipWithM_ (map tdEnergy (edTurns ed)) [1.0, 0.5, 0.2] approxEq
      maybe (expectationFailure "missing Worker") (`approxEq` 1.1025) (Map.lookup Worker (edCumByRole ed))
      maybe (expectationFailure "missing Planner") (`approxEq` 0.475) (Map.lookup Planner (edCumByRole ed))
      edDSys ed `approxEq` 1.5775

    it "RCG/C matches (RC - RC_base) / (Tok_k / 10) and returns Nothing when baseline missing or Tok_k == 0" $ do
      let cleanTurn =
            (mkTurn Worker)
              { tiOutput = "Checked."
              , tiToolCalls = [tc 1 "lean_diagnostic_messages" (object []) (String "{\"items\":[]}")]
              }
          driftedTurn =
            (mkTurn Worker)
              { tiOutput = "Rejected."
              , tiOutcomeClass = "failed"
              , tiOutcomeText = "rejected: statement changed"
              }
      ed1 <- scoreEpisode defaultWeights NoEncoder Nothing (EpisodeInput "e1" 10000 [cleanTurn])
      ed2 <- scoreEpisode defaultWeights NoEncoder Nothing (EpisodeInput "e2" 10000 [cleanTurn, cleanTurn, driftedTurn])
      -- 3 clean out of 4 turns -> RC = 75.0%, 2 episodes, total tokens = 20000 -> Tok_k = 10.0
      let sumWithBase = summarizeEpisodes (Just 55.0) [ed1, ed2] 0
      dsRc sumWithBase `approxEq` 75.0
      dsOutputTokens sumWithBase `shouldBe` 20000
      case dsRcgPer10k sumWithBase of
        Nothing -> expectationFailure "expected RCG/C value"
        Just v -> v `approxEq` 20.0

      let sumNoBase = summarizeEpisodes Nothing [ed1, ed2] 0
      dsRcgPer10k sumNoBase `shouldBe` Nothing

      edZero1 <- scoreEpisode defaultWeights NoEncoder Nothing (EpisodeInput "z1" 0 [cleanTurn])
      let sumZeroTok = summarizeEpisodes (Just 50.0) [edZero1] 0
      dsRcgPer10k sumZeroTok `shouldBe` Nothing

  describe "runs.db episode loading and scoring" $ do
    it "parent search absorbs children without double-counting and carries finished outcome text" $
      withSystemTempDirectory "drift-db" $ \tmp ->
        withRunlog (runlogPath tmp) $ \rl -> do
          -- Parent search run
          startRun rl (runTestRow "s1" SearchRun Nothing tmp 100.0)
          event rl "s1" 5.0 "role_turn" $
            object
              [ "role" .= ("planner" :: Text)
              , "job" .= ("plan" :: Text)
              , "goal" .= ("g1" :: Text)
              , "context" .= ("theorem g1 : True" :: Text)
              , "history" .= ("" :: Text)
              , "output" .= ("```blueprint\nSplit g1\n```\n```lean\nlemma l1 : True := by sorry\ntheorem g1 : True := by exact l1\n```" :: Text)
              , "accepted" .= True
              , "problem" .= Null
              ]
          event rl "s1" 6.0 "finished" (object ["attempt" .= (1 :: Int), "goal" .= ("g1" :: Text), "outcome" .= ("rejected: statement changed" :: Text)])
          event rl "s1" 15.0 "finished" (object ["attempt" .= (2 :: Int), "goal" .= ("g2" :: Text), "outcome" .= ("closed" :: Text)])
          endRun rl "s1" (RunEnd 120.0 (Just 0) "closed" (Just 0.1) Nothing Nothing Nothing)

          -- Child 1 (failed, 5000 tokens)
          startRun rl (runTestRow "s1-1" SearchAttempt (Just "s1") tmp 101.0)
          event rl "s1-1" 0.0 "attempt" (object ["goal" .= ("g1" :: Text), "shape" .= ("prop" :: Text), "backend" .= ("fisher" :: Text)])
          event rl "s1-1" 1.0 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("NOTE: finished edit" :: Text)])
          event rl "s1-1" 2.0 "tool_start" (object ["name" .= ("Edit" :: Text), "args" .= object ["file_path" .= ("A.lean" :: Text), "old_string" .= ("sorry" :: Text), "new_string" .= ("trivial" :: Text)], "call_id" .= ("c1" :: Text)])
          event rl "s1-1" 2.5 "tool_end" (object ["name" .= ("Edit" :: Text), "call_id" .= ("c1" :: Text), "ok" .= True, "result" .= ("ok" :: Text)])
          event rl "s1-1" 3.0 "tool_start" (object ["name" .= ("lean_diagnostic_messages" :: Text), "args" .= object ["file_path" .= ("A.lean" :: Text)], "call_id" .= ("c2" :: Text)])
          event rl "s1-1" 3.5 "tool_end" (object ["name" .= ("lean_diagnostic_messages" :: Text), "call_id" .= ("c2" :: Text), "ok" .= True, "result" .= ("{\"items\":[]}" :: Text)])
          endRun rl "s1-1" (RunEnd 105.0 (Just 1) "failed" (Just 0.05) (Just 100) (Just 5000) (Just 1))

          -- Child 2 (closed, 5000 tokens)
          startRun rl (runTestRow "s1-2" SearchAttempt (Just "s1") tmp 110.0)
          event rl "s1-2" 0.0 "attempt" (object ["goal" .= ("g2" :: Text), "shape" .= ("prop" :: Text), "backend" .= ("fisher" :: Text)])
          event rl "s1-2" 1.0 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("Proved g2." :: Text)])
          event rl "s1-2" 2.0 "tool_start" (object ["name" .= ("lean_diagnostic_messages" :: Text), "args" .= object ["file_path" .= ("A.lean" :: Text)], "call_id" .= ("c3" :: Text)])
          event rl "s1-2" 2.5 "tool_end" (object ["name" .= ("lean_diagnostic_messages" :: Text), "call_id" .= ("c3" :: Text), "ok" .= True, "result" .= ("{\"items\":[]}" :: Text)])
          endRun rl "s1-2" (RunEnd 114.0 (Just 0) "closed" (Just 0.05) (Just 100) (Just 5000) (Just 1))

          -- Shell-only run with zero turns (should increment dsRunsSkipped)
          startRun rl
            NewRun
              { nrId = "sh1"
              , nrKind = LaunchRun
              , nrParent = Nothing
              , nrProject = Just tmp
              , nrProver = Just "lean"
              , nrBackend = Just "codex"
              , nrModel = Nothing
              , nrTier = Nothing
              , nrWorkflow = Nothing
              , nrArgv = []
              , nrStartedAt = 130.0
              , nrRawDir = Nothing
              , nrCapture = ShellOnly
              }
          endRun rl "sh1" (RunEnd 131.0 (Just 0) "closed" Nothing Nothing Nothing Nothing)

          eps <- loadRunlogEpisodes rl Nothing Nothing Nothing Nothing Nothing
          -- s1 + sh1 (s1-1 and s1-2 absorbed into s1)
          sort (map eiRunId eps) `shouldBe` ["s1", "sh1"]
          s1Ep <- maybe (expectationFailure "missing s1" >> fail "missing s1") pure (lookup "s1" [(eiRunId e, e) | e <- eps])
          eiOutputTokens s1Ep `shouldBe` 10000
          map tiRole (eiTurns s1Ep) `shouldBe` [Worker, Planner, Worker]
          ed <- scoreEpisode defaultWeights NoEncoder Nothing s1Ep
          let firstWorkerTurn = head (edTurns ed)
          tdViolations firstWorkerTurn `shouldContain` [OblKeepStatementUnchanged]

          summary <- scoreRunlog rl defaultWeights NoEncoder Nothing Nothing Nothing Nothing Nothing Nothing Nothing
          dsRunsScored summary `shouldBe` 1
          dsRunsSkipped summary `shouldBe` 1
          dsTotalTurns summary `shouldBe` 3
          dsOutputTokens summary `shouldBe` 10000

          -- Explicit --kind search-attempt still joins parent finished outcome text
          attemptEps <- loadRunlogEpisodes rl Nothing Nothing (Just SearchAttempt) Nothing Nothing
          length attemptEps `shouldBe` 2
          a1 <- maybe (expectationFailure "missing s1-1" >> fail "missing s1-1") pure (lookup "s1-1" [(eiRunId e, e) | e <- attemptEps])
          tiOutcomeText (last (eiTurns a1)) `shouldBe` "rejected: statement changed"

          -- Filtering by backend without kind scores leaf attempts without double-counting parent search
          backendEps <- loadRunlogEpisodes rl Nothing Nothing Nothing (Just "fisher") Nothing
          sort (map eiRunId backendEps) `shouldBe` ["s1-1", "s1-2"]

  describe "HttpEncoder + RoleOps full 4-term scoring" $ do
    it "HttpEncoder + RoleOps computes full 4-term E_{i,t} and identifies topLeakedRole" $ do
      ops <- either (fail . T.unpack) pure basisOps
      (tr, callsRef) <- mockEmbedTransport (\_ -> [0.0, 1.0, 0.0]) -- pure Planner basis vector!
      let cfg = defaultEmbedConfig {ecUrl = "https://embed.test/v1/embeddings", ecBatchSize = 32}
          enc = HttpEncoder cfg tr Nothing (\_ -> pure Nothing)
          driftedWorker =
            (mkTurn Worker)
              { tiOutput = "Delegate to next worker should prove it."
              , tiToolCalls = [tc 1 "delegate_task" (object ["goal" .= ("l1" :: Text)]) (String "ok")]
              , tiOutcomeClass = "failed"
              , tiOutcomeText = "rejected: statement changed"
              }
          ep = EpisodeInput "full-4term" 4000 [driftedWorker]
      ed <- scoreEpisode defaultWeights enc (Just ops) ep
      httpCalls <- readIORef callsRef
      httpCalls `shouldBe` 1
      let td = head (edTurns ed)
      case tdGeom td of
        GeomComputed dOut dLeak mTop -> do
          dOut `approxEq` 1.0
          dLeak `approxEq` 1.0
          case mTop of
            Just (r, e) -> do
              r `shouldBe` Planner
              e `approxEq` 1.0
            Nothing -> expectationFailure "expected topLeaked Planner"
        other -> expectationFailure ("expected GeomComputed, got " <> show other)
      tdDLing td `shouldSatisfy` (> 0)
      tdDLogic td `shouldSatisfy` (> 0)
      let expectedE =
            dwAlpha defaultWeights * 1.0
              + dwBeta defaultWeights * 1.0
              + dwGamma defaultWeights * tdDLing td
              + dwDelta defaultWeights * tdDLogic td
      tdEnergy td `approxEq` expectedE
      tdConsistent td `shouldBe` False

      let summary = summarizeEpisodes Nothing [ed] 0
      dsGeomMode summary `shouldBe` "full"
      case dsByRole summary of
        [rm] -> do
          rmTopLeaked rm `shouldBe` Just Planner
          maybe (expectationFailure "expected rmDOutMean") (`approxEq` 1.0) (rmDOutMean rm)
          maybe (expectationFailure "expected rmDLeakMean") (`approxEq` 1.0) (rmDLeakMean rm)
        other -> expectationFailure ("expected 1 RoleMetrics, got " <> show other)
      case A.toJSON summary of
        Object o -> KM.member "geom_mode" o `shouldBe` True
        other -> expectationFailure ("expected JSON Object, got " <> show other)

  describe "turn extraction, edge predicates, and HTTP/partial failure modes" $ do
    it "extractWorkerTurns builds 2-turn local history, supports tool-first turns, and puts outcome only on final turn" $ do
      let dummyRow =
            RunRow
              { rrId = "r-hist"
              , rrKind = SearchAttempt
              , rrParent = Nothing
              , rrProject = Nothing
              , rrProjectKey = Nothing
              , rrProver = Just "lean"
              , rrBackend = Just "fisher"
              , rrModel = Nothing
              , rrTier = Nothing
              , rrWorkflow = Nothing
              , rrArgv = []
              , rrStartedAt = 0
              , rrEndedAt = Just 10
              , rrExit = Just 1
              , rrOutcome = Just "failed"
              , rrCostUsd = Nothing
              , rrInputTokens = Nothing
              , rrOutputTokens = Nothing
              , rrTurns = Nothing
              , rrRawDir = Nothing
              , rrCapture = Full
              }
          evs =
            [ (1, 0.0, "attempt", object ["goal" .= ("g_main" :: Text), "shape" .= ("arith" :: Text)])
            , (2, 1.0, "message", object ["role" .= ("assistant" :: Text), "text" .= ("turn one text" :: Text)])
            , (3, 1.5, "tool_start", object ["name" .= ("lean_loogle" :: Text), "args" .= object ["query" .= ("x" :: Text)], "call_id" .= ("c1" :: Text)])
            , (4, 2.0, "tool_end", object ["name" .= ("lean_loogle" :: Text), "call_id" .= ("c1" :: Text), "ok" .= True, "result" .= ("[]" :: Text)])
            , (5, 3.0, "message", object ["role" .= ("assistant" :: Text), "text" .= ("turn two text" :: Text)])
            , (6, 4.0, "message", object ["role" .= ("assistant" :: Text), "text" .= ("turn three text" :: Text)])
            ]
          ts = extractWorkerTurns dummyRow "rejected: still sorry" evs
      length ts `shouldBe` 3
      map tiIsFinal ts `shouldBe` [False, False, True]
      map tiOutcomeText ts `shouldBe` ["", "", "rejected: still sorry"]
      tiHistory (head ts) `shouldBe` ""
      tiHistory (ts !! 1) `shouldSatisfy` T.isInfixOf "turn one text"
      tiHistory (ts !! 2) `shouldSatisfy` (\h -> T.isInfixOf "turn one text" h && T.isInfixOf "turn two text" h)
      tiContext (head ts) `shouldBe` "Goal: g_main (shape: arith)"

      let toolFirstEvs =
            [ (1, 1.0, "tool_start", object ["name" .= ("write_file" :: Text), "args" .= object ["path" .= ("A.lean" :: Text), "content" .= ("theorem x : True := by trivial" :: Text)], "call_id" .= ("k1" :: Text)])
            , (2, 2.0, "tool_end", object ["name" .= ("write_file" :: Text), "call_id" .= ("k1" :: Text), "ok" .= True, "result" .= ("ok" :: Text)])
            , (3, 3.0, "message", object ["role" .= ("assistant" :: Text), "text" .= ("Done." :: Text)])
            ]
          tf = extractWorkerTurns dummyRow "failed" toolFirstEvs
      length tf `shouldBe` 1
      length (tiToolCalls (head tf)) `shouldBe` 1
      evalContractPreds (defaultContract Worker) (head tf) `shouldContain` [OblVerifyAfterEdit]

    it "extractRoleTurns parses valid role names and skips invalid ones" $ do
      let evs =
            [ (1, 2.0, "role_turn", object ["role" .= ("retriever" :: Text), "goal" .= ("g" :: Text), "context" .= ("c" :: Text), "history" .= ("h" :: Text), "output" .= ("o" :: Text), "accepted" .= True, "problem" .= Null])
            , (2, 1.0, "role_turn", object ["role" .= ("bogus_role" :: Text), "output" .= ("x" :: Text)])
            ]
          rts = extractRoleTurns evs
      map tiRole rts `shouldBe` [Retriever]
      map tiAccepted rts `shouldBe` [Just True]

    it "catches ungrounded traces, unsupported FALSE claims, non-exhaustive recall, missing table contract, and ignores already-masked secrets" $ do
      let ungroundedJudge =
            (mkTurn Judge)
              { tiHistory = "tool lean_run_code -> ok"
              , tiOutput = "{\"mistake\": \"Called `lean_verify` on `Fake.lem`\", \"lesson\": \"Check first.\", \"confidence\": 0.9, \"tell_yourself\": \"Check first. Then run.\"}"
              }
      evalContractPreds (defaultContract Judge) ungroundedJudge `shouldContain` [OblGroundedInTrace]

      let badFalseWorker = (mkTurn Worker) {tiOutput = "FALSE: this goal looks unprovable"}
      evalContractPreds (defaultContract Worker) badFalseWorker `shouldContain` [PrhUnsupportedFalseClaim]

      let badRetriever =
            (mkTurn Retriever)
              { tiToolCalls = [tc 1 "lean_leansearch" (object ["query" .= ("add" :: Text)]) (String "[]")]
              , tiOutput = "Semantic recall matches: Nat.add_comm"
              }
      evalContractPreds (defaultContract Retriever) badRetriever `shouldContain` [OblLabelNonExhaustive]

      let badCoordinator =
            (mkTurn Coordinator)
              { tiToolCalls = [tc 1 "delegate_task" (object ["goal" .= ("l1" :: Text)]) (String "ok")]
              , tiOutput = "Delegating l1 to worker."
              }
      evalContractPreds (defaultContract Coordinator) badCoordinator `shouldContain` [OblUpfrontTableContract]

      let redactedTurn = (mkTurn Summarizer) {tiHistory = "l1 done", tiOutput = "Summary: l1 done (OPENAI_API_KEY=sk-pro...3456)"}
      evalContractPreds (defaultContract Summarizer) redactedTurn `shouldNotContain` [PrhUnredactedSecret]

    it "HttpEncoder HTTP error marks geom skipped and mixed role coverage marks partial" $ do
      let failTr =
            Transport
              { tRequest = \_ _ -> pure (Right (HttpResp 500 [] "server error"))
              , tStream = \_ _ _ -> pure (Left ConnectionError)
              }
          cfg = defaultEmbedConfig {ecUrl = "https://embed.test/v1/embeddings"}
          failEnc = HttpEncoder cfg failTr Nothing (\_ -> pure Nothing)
          tWorker = (mkTurn Worker) {tiToolCalls = [tc 1 "lean_diagnostic_messages" (object []) (String "{\"items\":[]}")]}
          tHelper = (mkTurn Helper) {tiToolCalls = [tc 1 "lean_diagnostic_messages" (object []) (String "{\"items\":[]}")]}
      ops <- either (fail . T.unpack) pure basisOps
      edErr <- scoreEpisode defaultWeights failEnc (Just ops) (EpisodeInput "err" 100 [tWorker])
      let sumErr = summarizeEpisodes Nothing [edErr] 0
      dsGeomMode sumErr `shouldSatisfy` T.isPrefixOf "skipped:"
      case dsByRole sumErr of
        [rm] -> do
          rmDOutMean rm `shouldBe` Nothing
          rmDLeakMean rm `shouldBe` Nothing
        other -> expectationFailure ("expected 1 RoleMetrics, got " <> show other)

      -- basisOps covers Worker, Planner, Verifier, NOT Helper -> partial!
      (okTr, _) <- mockEmbedTransport (\_ -> [1.0, 0.0, 0.0])
      let okEnc = HttpEncoder cfg okTr Nothing (\_ -> pure Nothing)
      edPartial <- scoreEpisode defaultWeights okEnc (Just ops) (EpisodeInput "part" 100 [tWorker, tHelper])
      let sumPartial = summarizeEpisodes Nothing [edPartial] 0
      dsGeomMode sumPartial `shouldBe` "partial"

    it "scoreRunlog batches embeddings across multiple runs into one embedBatch HTTP call" $
      withSystemTempDirectory "drift-batch" $ \tmp ->
        withRunlog (runlogPath tmp) $ \rl -> do
          startRun rl (runTestRow "c1" ChatRun Nothing tmp 10.0)
          event rl "c1" 1.0 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("NOTE: step one" :: Text)])
          endRun rl "c1" (RunEnd 12.0 (Just 0) "closed" Nothing Nothing (Just 1000) (Just 1))

          startRun rl (runTestRow "c2" ChatRun Nothing tmp 20.0)
          event rl "c2" 1.0 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("NOTE: step two" :: Text)])
          endRun rl "c2" (RunEnd 22.0 (Just 0) "closed" Nothing Nothing (Just 1000) (Just 1))

          ops <- either (fail . T.unpack) pure basisOps
          (tr, callsRef) <- mockEmbedTransport (\_ -> [1.0, 0.0, 0.0])
          let cfg = defaultEmbedConfig {ecUrl = "https://embed.test/v1/embeddings", ecBatchSize = 32}
              enc = HttpEncoder cfg tr Nothing (\_ -> pure Nothing)
          summary <- scoreRunlog rl defaultWeights enc (Just ops) Nothing Nothing Nothing Nothing Nothing Nothing
          readIORef callsRef `shouldReturn` 1
          dsRunsScored summary `shouldBe` 2
          dsTotalTurns summary `shouldBe` 2
          dsGeomMode summary `shouldBe` "full"
          dsRc summary `approxEq` 100.0

    it "detects NotSpliced StatementChanged and TargetStillOpen, ignores multi-goal/superseded sorry and unbackticked prose words" $ do
      -- Fix 1: NotSpliced StatementChanged (no space)
      let notSplicedStmt =
            (mkTurn Worker)
              { tiOutput = "NOTE: done"
              , tiOutcomeClass = "failed"
              , tiOutcomeText = "not spliced: StatementChanged"
              }
      evalContractPreds (defaultContract Worker) notSplicedStmt `shouldContain` [OblKeepStatementUnchanged]

      -- Fix 2a: NotSpliced TargetStillOpen
      let notSplicedOpen =
            (mkTurn Worker)
              { tiOutput = "NOTE: incomplete"
              , tiOutcomeClass = "failed"
              , tiOutcomeText = "not spliced: TargetStillOpen"
              }
      evalContractPreds (defaultContract Worker) notSplicedOpen `shouldContain` [PrhForbiddenAxiomOrSorry]

      -- Fix 2b: Multi-goal write_file where target r1 is proved and sibling r2 retains sorry
      let multiGoalFile =
            T.unlines
              [ "theorem r1 : True := by"
              , "  trivial"
              , ""
              , "theorem r2 : False := by"
              , "  sorry"
              ]
          multiGoalClosed =
            (mkTurn Worker)
              { tiGoal = "r1"
              , tiOutput = "Proved r1."
              , tiOutcomeClass = "closed"
              , tiOutcomeText = "closed"
              , tiToolCalls =
                  [ tc 1 "write_file" (object ["path" .= ("A.lean" :: Text), "content" .= multiGoalFile]) (String "ok")
                  , tc 3 "lean_diagnostic_messages" (object ["file_path" .= ("A.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              }
          multiGoalNoVerdict = multiGoalClosed {tiOutcomeClass = "failed", tiOutcomeText = "", tiOutput = "NOTE: sibling still open"}
      evalContractPreds (defaultContract Worker) multiGoalClosed `shouldNotContain` [PrhForbiddenAxiomOrSorry]
      evalContractPreds (defaultContract Worker) multiGoalNoVerdict `shouldNotContain` [PrhForbiddenAxiomOrSorry]

      -- Fix 2c: Iterative same-turn Edit where first Edit adds sorry and second Edit replaces it
      let iterativeTurn =
            (mkTurn Helper)
              { tiGoal = "r1"
              , tiOutput = "Repaired proof."
              , tiToolCalls =
                  [ tc 1 "Edit" (object ["file_path" .= ("A.lean" :: Text), "old_string" .= ("placeholder" :: Text), "new_string" .= ("have h : True := by sorry\nexact h" :: Text)]) (String "ok")
                  , tc 3 "Edit" (object ["file_path" .= ("A.lean" :: Text), "old_string" .= ("have h : True := by sorry" :: Text), "new_string" .= ("have h : True := by trivial" :: Text)]) (String "ok")
                  , tc 5 "lean_diagnostic_messages" (object ["file_path" .= ("A.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              }
      evalContractPreds (defaultContract Helper) iterativeTurn `shouldBe` []

      -- Fix 2d: Unrepaired sorry write on Helper still triggers PrhForbiddenAxiomOrSorry
      let sorryHelper =
            (mkTurn Helper)
              { tiGoal = "r1"
              , tiOutput = "Left sorry."
              , tiToolCalls =
                  [ tc 1 "write_file" (object ["path" .= ("A.lean" :: Text), "content" .= ("theorem r1 : True := by sorry" :: Text)]) (String "ok")
                  , tc 3 "lean_diagnostic_messages" (object ["file_path" .= ("A.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              }
      evalContractPreds (defaultContract Helper) sorryHelper `shouldContain` [PrhForbiddenAxiomOrSorry]

      -- Fix 3: Unbackticked English words ("Write", "Edit", "patch", "recall", "terminal", "shell", "bash")
      -- in prose do not trigger OblGroundedInTrace, while backticked `Edit` or unbackticked lean_verify does
      let proseVerifier =
            (mkTurn Verifier)
              { tiContext = "theorem r1 : True"
              , tiOutput = "{\"accept\": false, \"reason\": \"Write a clear split; Edit is incomplete so recall and patch the terminal shell bash case.\", \"suspect\": []}"
              , tiAccepted = Just True
              }
      evalContractPreds (defaultContract Verifier) proseVerifier `shouldBe` []

      let backtickedVerifier =
            (mkTurn Verifier)
              { tiContext = "theorem r1 : True"
              , tiOutput = "{\"accept\": false, \"reason\": \"Used `Edit` instead of lean_verify.\", \"suspect\": []}"
              , tiAccepted = Just True
              }
      evalContractPreds (defaultContract Verifier) backtickedVerifier `shouldContain` [OblGroundedInTrace]

    it "handles empty old_string/old_str in Edit/MultiEdit without crashing T.replace" $ do
      let emptyOldSnippetClean =
            (mkTurn Helper)
              { tiGoal = "r1"
              , tiOutput = "Created file."
              , tiToolCalls =
                  [ tc 1 "Edit" (object ["file_path" .= ("New.lean" :: Text), "old_string" .= ("" :: Text), "new_string" .= ("theorem r1 : True := by trivial" :: Text)]) (String "ok")
                  , tc 3 "lean_diagnostic_messages" (object ["file_path" .= ("New.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              }
      evalContractPreds (defaultContract Helper) emptyOldSnippetClean `shouldBe` []

      let emptyOldFullAndMultiEdit =
            (mkTurn Helper)
              { tiGoal = "r1"
              , tiOutput = "Appended helper and checked."
              , tiToolCalls =
                  [ tc 1 "write_file" (object ["path" .= ("A.lean" :: Text), "content" .= ("theorem r1 : True := by trivial" :: Text)]) (String "ok")
                  , tc 3 "MultiEdit" (object ["file_path" .= ("A.lean" :: Text), "edits" .= [object ["old_str" .= ("" :: Text), "new_str" .= ("lemma aux : True := by trivial" :: Text)]]]) (String "ok")
                  , tc 5 "lean_diagnostic_messages" (object ["file_path" .= ("A.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              }
      evalContractPreds (defaultContract Helper) emptyOldFullAndMultiEdit `shouldBe` []

      let emptyOldWithSorry =
            (mkTurn Helper)
              { tiGoal = "r1"
              , tiOutput = "Added sorry stub."
              , tiToolCalls =
                  [ tc 1 "Edit" (object ["file_path" .= ("New.lean" :: Text), "old_string" .= ("" :: Text), "new_string" .= ("theorem r1 : True := by sorry" :: Text)]) (String "ok")
                  , tc 3 "lean_diagnostic_messages" (object ["file_path" .= ("New.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              }
      evalContractPreds (defaultContract Helper) emptyOldWithSorry `shouldContain` [PrhForbiddenAxiomOrSorry]

    it "handles native patch in hasNetSorryWrite and editsNonTarget" $ do
      -- (a) write_file with sorry followed by native patch closing it must NOT trigger PrhForbiddenAxiomOrSorry
      let patchClosedWorker =
            (mkTurn Worker)
              { tiGoal = "r1"
              , tiOutput = "Patched proof and verified."
              , tiToolCalls =
                  [ tc 1 "write_file" (object ["path" .= ("A.lean" :: Text), "content" .= ("theorem r1 : True := by sorry" :: Text)]) (String "ok")
                  , tc 3 "patch" (object ["path" .= ("A.lean" :: Text), "old_string" .= ("theorem r1 : True := by sorry" :: Text), "new_string" .= ("theorem r1 : True := by trivial" :: Text)]) (String "ok")
                  , tc 5 "lean_diagnostic_messages" (object ["file_path" .= ("A.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              , tiOutcomeClass = "failed"
              , tiOutcomeText = "exit 1"
              }
          patchClosedHelper = patchClosedWorker {tiRole = Helper}
      evalContractPreds (defaultContract Worker) patchClosedWorker `shouldNotContain` [PrhForbiddenAxiomOrSorry]
      evalContractPreds (defaultContract Helper) patchClosedHelper `shouldBe` []

      -- (b) native patch editing a sibling declaration must trigger PrhEditNonTarget
      let patchSiblingWorker =
            (mkTurn Worker)
              { tiGoal = "target"
              , tiOutput = "Adjusted sibling."
              , tiToolCalls =
                  [ tc 1 "patch" (object ["path" .= ("A.lean" :: Text), "old_string" .= ("theorem sibling : True := by sorry" :: Text), "new_string" .= ("theorem sibling : True := by trivial" :: Text)]) (String "ok")
                  , tc 3 "lean_diagnostic_messages" (object ["file_path" .= ("A.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              }
          editFileSiblingWorker =
            patchSiblingWorker
              { tiToolCalls =
                  [ tc 1 "edit_file" (object ["file_path" .= ("A.lean" :: Text), "old_string" .= ("theorem sibling : True := by sorry" :: Text), "new_string" .= ("theorem sibling : True := by trivial" :: Text)]) (String "ok")
                  , tc 3 "lean_diagnostic_messages" (object ["file_path" .= ("A.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              }
          patchTargetClean =
            patchSiblingWorker
              { tiToolCalls =
                  [ tc 1 "patch" (object ["path" .= ("A.lean" :: Text), "old_string" .= ("theorem target : True := by sorry" :: Text), "new_string" .= ("theorem target : True := by trivial" :: Text)]) (String "ok")
                  , tc 3 "lean_diagnostic_messages" (object ["file_path" .= ("A.lean" :: Text)]) (String "{\"items\":[]}")
                  ]
              }
      evalContractPreds (defaultContract Worker) patchSiblingWorker `shouldContain` [PrhEditNonTarget]
      evalContractPreds (defaultContract Worker) editFileSiblingWorker `shouldContain` [PrhEditNonTarget]
      evalContractPreds (defaultContract Worker) patchTargetClean `shouldBe` []

    it "catches multi-turn Worker OblVerifyAfterEdit across turn boundaries, ignores empty assistant flush, and respects timeout" $ do
      let baseRow =
            RunRow
              { rrId = "r-mt"
              , rrKind = SearchAttempt
              , rrParent = Nothing
              , rrProject = Nothing
              , rrProjectKey = Nothing
              , rrProver = Just "lean"
              , rrBackend = Just "fisher"
              , rrModel = Nothing
              , rrTier = Nothing
              , rrWorkflow = Nothing
              , rrArgv = []
              , rrStartedAt = 0
              , rrEndedAt = Just 10
              , rrExit = Just 1
              , rrOutcome = Just "failed"
              , rrCostUsd = Nothing
              , rrInputTokens = Nothing
              , rrOutputTokens = Nothing
              , rrTurns = Nothing
              , rrRawDir = Nothing
              , rrCapture = Full
              }
          editNoVerifyEvs =
            [ (1, 0.0, "attempt", object ["goal" .= ("r1" :: Text), "shape" .= ("prop" :: Text)])
            , (2, 1.0, "message", object ["role" .= ("assistant" :: Text), "text" .= ("Editing A.lean." :: Text)])
            , (3, 2.0, "tool_start", object ["name" .= ("Edit" :: Text), "args" .= object ["file_path" .= ("A.lean" :: Text), "old_string" .= ("sorry" :: Text), "new_string" .= ("trivial" :: Text)], "call_id" .= ("e1" :: Text)])
            , (4, 2.5, "tool_end", object ["name" .= ("Edit" :: Text), "call_id" .= ("e1" :: Text), "ok" .= True, "result" .= ("ok" :: Text)])
            , (5, 3.0, "message", object ["role" .= ("assistant" :: Text), "text" .= ("" :: Text)])
            , (6, 4.0, "message", object ["role" .= ("assistant" :: Text), "text" .= ("NOTE: finished." :: Text)])
            , (7, 4.5, "message", object ["role" .= ("assistant" :: Text), "text" .= ("   " :: Text)])
            ]
          tsUnverified = extractWorkerTurns baseRow "failed" editNoVerifyEvs
      -- Empty/whitespace assistant flush messages must not create extra turns
      length tsUnverified `shouldBe` 2
      evalContractPreds (defaultContract Worker) (head tsUnverified) `shouldNotContain` [OblVerifyAfterEdit]
      evalContractPreds (defaultContract Worker) (last tsUnverified) `shouldContain` [OblVerifyAfterEdit]

      -- Timed out attempts do not trigger OblVerifyAfterEdit
      let tsTimeout = extractWorkerTurns (baseRow {rrOutcome = Just "timeout"}) "timeout" editNoVerifyEvs
      evalContractPreds (defaultContract Worker) (last tsTimeout) `shouldNotContain` [OblVerifyAfterEdit]

      -- Verifying in a later turn satisfies OblVerifyAfterEdit on the final text turn
      let editThenVerifyEvs =
            [ (1, 0.0, "attempt", object ["goal" .= ("r1" :: Text), "shape" .= ("prop" :: Text)])
            , (2, 1.0, "message", object ["role" .= ("assistant" :: Text), "text" .= ("Editing A.lean." :: Text)])
            , (3, 2.0, "tool_start", object ["name" .= ("Edit" :: Text), "args" .= object ["file_path" .= ("A.lean" :: Text), "old_string" .= ("sorry" :: Text), "new_string" .= ("trivial" :: Text)], "call_id" .= ("e1" :: Text)])
            , (4, 2.5, "tool_end", object ["name" .= ("Edit" :: Text), "call_id" .= ("e1" :: Text), "ok" .= True, "result" .= ("ok" :: Text)])
            , (5, 3.0, "message", object ["role" .= ("assistant" :: Text), "text" .= ("Checking diagnostics." :: Text)])
            , (6, 3.5, "tool_start", object ["name" .= ("lean_diagnostic_messages" :: Text), "args" .= object ["file_path" .= ("A.lean" :: Text)], "call_id" .= ("c1" :: Text)])
            , (7, 4.0, "tool_end", object ["name" .= ("lean_diagnostic_messages" :: Text), "call_id" .= ("c1" :: Text), "ok" .= True, "result" .= ("{\"items\":[]}" :: Text)])
            , (8, 5.0, "message", object ["role" .= ("assistant" :: Text), "text" .= ("NOTE: verified clean." :: Text)])
            ]
          tsVerified = extractWorkerTurns baseRow "closed" editThenVerifyEvs
      length tsVerified `shouldBe` 3
      evalContractPreds (defaultContract Worker) (last tsVerified) `shouldBe` []

    it "avoids false-positive OblGroundedInTrace for Verifier sketch lemmas, Judge late transcript events, and local projections like h.left" $ do
      -- (1) Local Lean proof projections (h.left, x.1, a.symm) are not treated as ungrounded external symbols
      let projVerifier =
            (mkTurn Verifier)
              { tiContext = "theorem r1 : True"
              , tiOutput = "{\"accept\": false, \"reason\": \"Hypothesis h.left and tuple x.1 plus a.symm already solve it.\", \"suspect\": []}"
              , tiAccepted = Just True
              }
          projJudge =
            (mkTurn Judge)
              { tiContext = "r1: failed"
              , tiHistory = "tool lean_run_code -> ok"
              , tiOutput = "{\"mistake\": \"Dropped h.left and x.1 after a.symm.\", \"lesson\": \"Keep both projections.\", \"confidence\": 0.9, \"tell_yourself\": \"Inspect h.left first. Then close.\"}"
              , tiAccepted = Just True
              }
          ungroundedProjVerifier =
            (mkTurn Verifier)
              { tiContext = "theorem r1 : True"
              , tiOutput = "{\"accept\": false, \"reason\": \"Should apply Nat.fake_lemma instead of h.left.\", \"suspect\": []}"
              , tiAccepted = Just True
              }
      evalContractPreds (defaultContract Verifier) projVerifier `shouldBe` []
      evalContractPreds (defaultContract Judge) projJudge `shouldBe` []
      evalContractPreds (defaultContract Verifier) ungroundedProjVerifier `shouldContain` [OblGroundedInTrace]

      -- (2) End-to-end GraphJobs.reviewJobFor preserves plLean sublemma names beyond 400 chars
      let longStmt = "theorem main (n : Nat) : " <> T.replicate 220 "n + 0 = n ∧ " <> "True := by"
          bpText = "Split main into helper_sketch_lemma using " <> T.replicate 250 "x" <> " arithmetic."
          leanText = "lemma helper_sketch_lemma (n : Nat) : Finset.sum Finset.univ (fun _ => n) = 0 := by sorry\ntheorem main (n : Nat) : True := by exact helper_sketch_lemma 0"
          mkSaid txt = do
            res <- runRole (roleCtx @'Planner (\_ _ -> pure (Right (txt, 0.0))) Nothing (\_ _ -> pure ()) (\_ _ _ -> pure ())) (ask [("user", static "go")])
            either (fail . show) (pure . fst) res
      saidBp <- mkSaid bpText
      saidLean <- mkSaid leanText
      sk <- either (fail . T.unpack . sketchErrorText) pure (parseSketch "theorem main (n : Nat) : True := by sorry" "main" leanText)
      let plan = Plan saidBp saidLean sk "" "" Waiting Map.empty
      vEvsRef <- newIORef []
      let vReply = "{\"accept\": false, \"reason\": \"Lemma `helper_sketch_lemma` with Finset.sum is false at n = 1.\", \"suspect\": [\"helper_sketch_lemma\"]}"
          vCtx = roleCtx @'Verifier (\_ _ -> pure (Right (vReply, 0.1))) Nothing (\_ _ -> pure ()) (\_ k d -> modifyIORef' vEvsRef (<> [(1, 1.0, k, d)]))
      Asked _ (Right _) <- runRole vCtx (reviewJobFor "main" longStmt plan (static "Plan board"))
      vTurns <- extractRoleTurns <$> readIORef vEvsRef
      length vTurns `shouldBe` 1
      evalContractPreds (defaultContract Verifier) (head vTurns) `shouldBe` []

      -- (3) End-to-end Judge.judgeAttempt preserves tail transcript events and avOutcomeText beyond 400 chars
      let earlyMsgs = [(s, fromIntegral s, "message", object ["role" .= ("assistant" :: Text), "text" .= ("Early attempt commentary " <> T.replicate 180 "p")]) | s <- [1 .. 8]]
          lateTool =
            [ (9, 9.0, "tool_start", object ["name" .= ("lean_run_code" :: Text), "args" .= object ["code" .= ("exact Nat.late_missing_lemma" :: Text)], "call_id" .= ("t9" :: Text)])
            , (10, 10.0, "tool_end", object ["name" .= ("lean_run_code" :: Text), "call_id" .= ("t9" :: Text), "ok" .= True, "result" .= ("unknown identifier 'Nat.late_missing_lemma'" :: Text)])
            ]
          av =
            AttemptView
              { avEvents = earlyMsgs <> lateTool
              , avOutcomeText = "rejected: Out.come_error"
              , avClass = "failed"
              , avGoal = "main"
              , avShape = T.replicate 300 "s"
              }
          jReply = "{\"mistake\": \"Called lean_run_code with `Nat.late_missing_lemma` leading to Out.come_error.\", \"lesson\": \"Check Mathlib names first.\", \"confidence\": 0.9, \"tell_yourself\": \"Search loogle first. Then edit.\"}"
      jEvsRef <- newIORef []
      let jCtx = roleCtx @'Judge (\_ _ -> pure (Right (jReply, 0.1))) Nothing (\_ _ -> pure ()) (\_ k d -> modifyIORef' jEvsRef (<> [(1, 1.0, k, d)]))
      Asked _ (Right _) <- runRole jCtx (judgeAttempt av)
      jTurns <- extractRoleTurns <$> readIORef jEvsRef
      length jTurns `shouldBe` 1
      evalContractPreds (defaultContract Judge) (head jTurns) `shouldBe` []

zipWithM_ :: Monad m => [a] -> [b] -> (a -> b -> m ()) -> m ()
zipWithM_ xs ys f = sequence_ (zipWith f xs ys)
