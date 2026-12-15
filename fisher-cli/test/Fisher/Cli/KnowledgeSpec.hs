module Fisher.Cli.KnowledgeSpec (spec) where

import Data.Aeson (Value (..), eitherDecodeStrict, object, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import qualified Data.Vector as V
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Cli.Knowledge
import Fisher.Cli.ResearchMcp
import Fisher.Cli.Tasks
import Fisher.Knowledge
import Fisher.Task.Store
import Fisher.Task.Types

spec :: Spec
spec = describe "Fisher.Cli.Knowledge, Tasks & ResearchMcp" $ do
  it "parses fisher claims and fisher tasks subcommands cleanly" $ do
    let parseClaims args = execParserPure defaultPrefs (info claimsOptsParser mempty) args
        parseTasks args = execParserPure defaultPrefs (info tasksOptsParser mempty) args
    case parseClaims ["--json", "list", "--kind", "formal_proof", "--min-priority", "high"] of
      Success opts -> do
        coJson opts `shouldBe` True
        coCmd opts `shouldBe` ClaimsList (Just KtFormalProof) (Just RpHigh)
      other -> expectationFailure ("unexpected list parse: " <> show other)
    case parseClaims ["capture-file", "out.log", "-t", "Score", "-q", "acc=0.9", "-p", "high"] of
      Success opts ->
        coCmd opts `shouldBe` ClaimsCaptureFile "out.log" "Score" "acc=0.9" Nothing RpHigh
      other -> expectationFailure ("unexpected capture-file parse: " <> show other)
    case parseClaims ["add-finding", "-t", "Conclusion", "-c", "It improved.", "-s", "C-1", "-s", "C-2"] of
      Success opts ->
        coCmd opts `shouldBe` ClaimsAddFinding "Conclusion" "It improved." [ClaimId "C-1", ClaimId "C-2"] RpMedium
      other -> expectationFailure ("unexpected add-finding parse: " <> show other)
    case parseTasks ["--json", "list", "--kind", "idea", "--ready"] of
      Success opts -> do
        toJson opts `shouldBe` True
        toCmd opts `shouldBe` TasksList (Just IdeaTask) Nothing Nothing True
      other -> expectationFailure ("unexpected tasks list parse: " <> show other)
    case parseTasks ["add-idea", "-t", "Try omega", "-d", "Test omega on linear goals", "--require", "proof_claim:str"] of
      Success opts ->
        toCmd opts
          `shouldBe` TasksAddIdea
            "Try omega"
            "Test omega on linear goals"
            "research"
            Nothing
            []
            Nothing
            [EvidenceSlotSpec "proof_claim" EstStr Nothing]
      other -> expectationFailure ("unexpected tasks add-idea parse: " <> show other)

  it "serves all 20 research MCP tools over JSON-RPC" $
    withSystemTempDirectory "fisher-research-mcp-test" $ \dir -> do
      let ws = dir </> "ws"
          db = dir </> "knowledge.sqlite"
          tdb = dir </> "tasks.sqlite"
      createDirectoryIfMissing True (ws </> "lean")
      TIO.writeFile (ws </> "results.txt") "metric_a = 0.85\nmetric_b = 0.93\n"
      TIO.writeFile
        (ws </> "lean" </> "Demo.lean")
        ( T.unlines
            [ "namespace DemoPkg"
            , "def helper (n : Nat) : Nat := n + 1"
            , "theorem demo_ok (n : Nat) : helper n = n + 1 := rfl"
            , "end DemoPkg"
            ]
        )

      withKnowledgeStore db ws $ \ks ->
        withTaskStore tdb $ \ts -> do
          -- initialize
          Just (Object initResp) <-
            handleResearchMcpMessage
              ks
              ts
              ( object
                  [ "jsonrpc" .= ("2.0" :: T.Text)
                  , "id" .= (1 :: Int)
                  , "method" .= ("initialize" :: T.Text)
                  , "params" .= object ["protocolVersion" .= ("2025-11-25" :: T.Text)]
                  ]
              )
          KM.member "result" initResp `shouldBe` True

          -- tools/list exposes all 20 tools (7 knowledge + 7 task/idea DAG + 3 table/metric + 2 guardrails + 1 live telemetry)
          Just (Object listResp) <-
            handleResearchMcpMessage
              ks
              ts
              (object ["jsonrpc" .= ("2.0" :: T.Text), "id" .= (2 :: Int), "method" .= ("tools/list" :: T.Text)])
          case KM.lookup "result" listResp of
            Just (Object r) | Just (Array toolsArr) <- KM.lookup "tools" r ->
              V.length toolsArr `shouldBe` 20
            other -> expectationFailure ("unexpected tools/list: " <> show other)

          -- capture_formal_proof on nested relative lean/Demo.lean :: demo_ok
          fpPayload <-
            callToolOk ks ts 3 "capture_formal_proof" $
              object
                [ "path" .= ("lean/Demo.lean" :: T.Text)
                , "declaration" .= ("demo_ok" :: T.Text)
                ]
          fpId <- extractField "claim_id" fpPayload
          T.isPrefixOf "C-" fpId `shouldBe` True

          -- capture_file_evidence
          evPayload <-
            callToolOk ks ts 4 "capture_file_evidence" $
              object
                [ "title" .= ("Metric B result" :: T.Text)
                , "sources" .= [object ["file_path" .= ("results.txt" :: T.Text), "content" .= ("metric_b = 0.93" :: T.Text)]]
                ]
          evId <- extractField "claim_id" evPayload

          -- add_finding citing the formal_proof + file evidence
          fPayload <-
            callToolOk ks ts 5 "add_finding" $
              object
                [ "title" .= ("Verified demo_ok and metric B" :: T.Text)
                , "content" .= ("demo_ok compiles cleanly with 0 sorries and metric B reaches 0.93." :: T.Text)
                , "sources" .= ([fpId, evId] :: [T.Text])
                , "recall_priority" .= ("high" :: T.Text)
                ]
          fId <- extractField "claim_id" fPayload

          -- create_agent + add_tasks (idea + dependent work) + update_task (start, fill_evidence, complete)
          agPayload <-
            callToolOk ks ts 6 "create_agent" $
              object ["role" .= ("helper" :: T.Text), "domain" .= ("lean4" :: T.Text)]
          agId <- extractField "agent_id" agPayload

          batchPayload <-
            callToolOk ks ts 7 "add_tasks" $
              object
                [ "tasks"
                    .= [ object
                           [ "temp_key" .= ("i1" :: T.Text)
                           , "kind" .= ("idea" :: T.Text)
                           , "title" .= ("Prove demo_ok" :: T.Text)
                           , "objective" .= ("Prove and verify demo_ok in Demo.lean." :: T.Text)
                           , "domain" .= ("lean4" :: T.Text)
                           , "required_evidence" .= [object ["name" .= ("proof_claim" :: T.Text), "type" .= ("str" :: T.Text)]]
                           ]
                       , object
                           [ "temp_key" .= ("w1" :: T.Text)
                           , "kind" .= ("work" :: T.Text)
                           , "title" .= ("Summarize audit" :: T.Text)
                           , "objective" .= ("Summarize findings after demo_ok proof." :: T.Text)
                           , "domain" .= ("lean4" :: T.Text)
                           , "assigned_to" .= agId
                           , "blocked_by_batch" .= (["i1"] :: [T.Text])
                           ]
                       ]
                ]
          (tIdea, tWork) <- case batchPayload of
            Object o | Just (Array arr) <- KM.lookup "task_ids" o, [String a, String b] <- V.toList arr -> pure (a, b)
            other -> fail ("unexpected add_tasks payload: " <> show other)

          -- Start and complete idea task by filling its required evidence with fpId
          _ <- callToolOk ks ts 8 "update_task" (object ["task_id" .= tIdea, "new_status" .= ("in_progress" :: T.Text)])
          _ <-
            callToolOk ks ts 9 "update_task" $
              object
                [ "task_id" .= tIdea
                , "new_status" .= ("completed" :: T.Text)
                , "result_summary" .= ("demo_ok proved" :: T.Text)
                , "fill_evidence" .= [object ["name" .= ("proof_claim" :: T.Text), "claim_id" .= fpId]]
                ]

          -- get_tasks confirms w1 is now ready and shows causal lineage back to tIdea
          tPayload <-
            callToolOk ks ts 10 "get_tasks" $
              object ["task_id" .= tWork, "include_lineage" .= True]
          case tPayload of
            Object o -> do
              KM.lookup "lineage" o `shouldBe` Just (Array (V.singleton (String tIdea)))
              KM.lookup "ready_ids" o `shouldBe` Just (Array (V.singleton (String tWork)))
            other -> expectationFailure ("unexpected get_tasks payload: " <> show other)

          -- check_guardrails verifies demo_ok is satisfied by fpId formal_proof claim
          grPass <-
            callToolOk ks ts 11 "check_guardrails" $
              object ["agent_id" .= ("self" :: T.Text), "target_goals" .= (["demo_ok"] :: [T.Text])]
          case grPass of
            Object o -> KM.lookup "verdict" o `shouldBe` Just (String "pass")
            other -> expectationFailure ("unexpected check_guardrails pass: " <> show other)

          -- check_guardrails blocks on an unverified target goal even with skip_reason
          grBlk <-
            callToolOk ks ts 12 "check_guardrails" $
              object
                [ "agent_id" .= ("self" :: T.Text)
                , "target_goals" .= (["unproved_thm"] :: [T.Text])
                , "skip_reason" .= ("Trying to bypass unskippable goal" :: T.Text)
                ]
          case grBlk of
            Object o -> KM.lookup "verdict" o `shouldBe` Just (String "blocked")
            other -> expectationFailure ("unexpected check_guardrails block: " <> show other)

          -- create_live_data ingests local W&B JSONL telemetry into a canonical table
          let wandbRunDir = ws </> "wandb" </> "run-alpha" </> "files"
          createDirectoryIfMissing True wandbRunDir
          TIO.writeFile
            (wandbRunDir </> "wandb-history.jsonl")
            ( T.unlines
                [ "{\"_step\": 0, \"loss\": 1.25, \"acc\": 0.55, \"_runtime\": 1.2}"
                , "{\"_step\": 1, \"loss\": 0.62, \"acc\": 0.89, \"_runtime\": 2.4}"
                ]
            )
          livePayload <-
            callToolOk ks ts 13 "create_live_data" $
              object
                [ "path" .= ("wandb" :: T.Text)
                , "table_name" .= ("wandb-telemetry" :: T.Text)
                , "metrics" .= (["acc"] :: [T.Text])
                ]
          case livePayload of
            Object o -> do
              KM.lookup "rows_written" o `shouldBe` Just (Number 2)
              KM.lookup "discovered_runs" o `shouldBe` Just (Array (V.singleton (String "run-alpha")))
              KM.lookup "discovered_metrics" o `shouldBe` Just (Array (V.singleton (String "acc")))
            other -> expectationFailure ("unexpected create_live_data payload: " <> show other)

          tblPayload <-
            callToolOk ks ts 14 "read_table" $
              object ["table_name" .= ("wandb-telemetry" :: T.Text)]
          case tblPayload of
            Object o | Just (Array rows) <- KM.lookup "rows" o -> V.length rows `shouldBe` 2
            other -> expectationFailure ("unexpected read_table payload: " <> show other)

          -- delete_finding cleans up
          delPayload <- callToolOk ks ts 15 "delete_finding" (object ["claim_id" .= fId])
          case delPayload of
            Object o -> KM.lookup "deleted" o `shouldBe` Just (Bool True)
            other -> expectationFailure ("unexpected delete_finding payload: " <> show other)

callToolOk :: KnowledgeStore -> TaskStore -> Int -> T.Text -> Value -> IO Value
callToolOk ks ts rid name args = do
  mResp <-
    handleResearchMcpMessage
      ks
      ts
      ( object
          [ "jsonrpc" .= ("2.0" :: T.Text)
          , "id" .= rid
          , "method" .= ("tools/call" :: T.Text)
          , "params" .= object ["name" .= name, "arguments" .= args]
          ]
      )
  case mResp of
    Just (Object resp)
      | Just (Object res) <- KM.lookup "result" resp
      , KM.lookup "isError" res == Just (Bool False)
      , Just (Array content) <- KM.lookup "content" res
      , (Object c0 : _) <- V.toList content
      , Just (String txt) <- KM.lookup "text" c0 ->
          either fail pure (eitherDecodeStrict (TE.encodeUtf8 txt))
    other -> fail ("tool " <> T.unpack name <> " failed: " <> show other)

extractField :: KM.Key -> Value -> IO T.Text
extractField k (Object o) = case KM.lookup k o of
  Just (String v) -> pure v
  other -> fail ("missing field " <> show k <> ": " <> show other)
extractField k other = fail ("expected JSON object for " <> show k <> ", got: " <> show other)
