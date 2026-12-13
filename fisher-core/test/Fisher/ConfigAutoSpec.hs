module Fisher.ConfigAutoSpec (spec) where

import Data.Aeson (Value (..), (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import Data.Either (isLeft)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Test.Hspec

import Fisher.Config.Auto
import Fisher.JsonSchema (validateSchema)
import Fisher.Py.Value (PyVal (..), getPath, obj, str)

emptyCfg :: Value
emptyCfg = Object KM.empty

spec :: Spec
spec = describe "Fisher.Config.Auto" $ do
  describe "allowedConfigSpecs and autoConfigResponseSchema" $ do
    it "defines the exact 16 unique allow-listed keys with matching dotted paths" $ do
      let keys = map csKey allowedConfigSpecs
          expected =
            [ "agent.max_turns"
            , "compression.enabled"
            , "compression.threshold"
            , "fisher.context"
            , "fisher.loop_hygiene"
            , "fisher.tools.deferred"
            , "fisher.spill_store"
            , "fisher.tool_calling"
            , "fisher.drift.enabled"
            , "fisher.drift.gate.enabled"
            , "fisher.drift.gate.tau"
            , "fisher.search.stall_rde"
            , "fisher.smt.enabled"
            , "fisher.smt.solver"
            , "fisher.learn.enabled"
            , "fisher.lessons.enabled"
            ]
      length allowedConfigSpecs `shouldBe` 16
      length (nub keys) `shouldBe` 16
      keys `shouldBe` expected
      map (T.intercalate "." . csPath) allowedConfigSpecs `shouldBe` keys

    it "keeps autoConfigResponseSchema key enum in exact sync with allowedConfigSpecs" $ do
      let enumPath = ["properties", "changes", "items", "properties", "key", "enum"]
      getPath enumPath autoConfigResponseSchema
        `shouldBe` Just (PList (map (str . csKey) allowedConfigSpecs))
      let validPayload =
            obj
              [ ("summary", str "Enable two-stage tool calling")
              , ( "changes"
                , PList
                    [ obj
                        [ ("key", str "fisher.tool_calling")
                        , ("value", str "two_stage")
                        , ("reason", str "Local model benefits from grammar-constrained calls")
                        ]
                    ]
                )
              ]
      validateSchema autoConfigResponseSchema validPayload `shouldBe` Nothing
      let unknownKeyPayload =
            obj
              [ ("summary", str "Bad")
              , ( "changes"
                , PList
                    [ obj
                        [ ("key", str "OPENAI_API_KEY")
                        , ("value", str "sk-bad")
                        , ("reason", str "nope")
                        ]
                    ]
                )
              ]
      validateSchema autoConfigResponseSchema unknownKeyPayload `shouldNotBe` Nothing

  describe "isLocalBaseUrl" $ do
    it "classifies loopback and *.localhost URLs as local" $ do
      isLocalBaseUrl "http://127.0.0.1:11434/v1" `shouldBe` True
      isLocalBaseUrl "http://localhost:8000/v1" `shouldBe` True
      isLocalBaseUrl "http://[::1]:8080/v1" `shouldBe` True
      isLocalBaseUrl "http://0.0.0.0:8000/v1" `shouldBe` True
      isLocalBaseUrl "http://ollama.localhost:11434/v1" `shouldBe` True
      isLocalBaseUrl "http://LOCALHOST:11434/v1" `shouldBe` True
      isLocalBaseUrl "localhost:11434/v1" `shouldBe` True
      isLocalBaseUrl "127.0.0.1:11434/v1" `shouldBe` True
      isLocalBaseUrl "[::1]:8080/v1" `shouldBe` True
      isLocalBaseUrl "::1" `shouldBe` True
      isLocalBaseUrl "http://user:supersecret@localhost:11434/v1?token=leak" `shouldBe` True

    it "classifies remote, empty, and lookalike URLs as non-local" $ do
      isLocalBaseUrl "https://openrouter.ai/api/v1" `shouldBe` False
      isLocalBaseUrl "https://api.openai.com/v1" `shouldBe` False
      isLocalBaseUrl "https://localhost.evil.com/v1" `shouldBe` False
      isLocalBaseUrl "https://evil.com/localhost" `shouldBe` False
      isLocalBaseUrl "" `shouldBe` False
      isLocalBaseUrl "   " `shouldBe` False

  describe "buildAutoSnapshot and buildAutoPrompt" $ do
    let secretCfg =
          A.object
            [ "agent" .= A.object ["max_turns" .= (120 :: Int)]
            , "fisher" .= A.object ["context" .= ("clm" :: Text)]
            , "custom_providers"
                .= A.Array
                  ( V.fromList
                      [ A.object
                          [ "name" .= ("Local Ollama" :: Text)
                          , "base_url" .= ("http://127.0.0.1:11434/v1?key=CP_LOCAL_SECRET" :: Text)
                          , "api_key" .= ("sk-local-secret-123" :: Text)
                          ]
                      , A.object
                          [ "name" .= ("Lab Cloud" :: Text)
                          , "base_url" .= ("https://lab.example/v1" :: Text)
                          , "api_key" .= ("sk-remote-secret-456" :: Text)
                          ]
                      ]
                  )
            , "auxiliary"
                .= A.object
                  [ "vision"
                      .= A.object
                        [ "api_key" .= ("sk-aux-vision-789" :: Text)
                        , "base_url" .= ("https://aux.example/v1" :: Text)
                        ]
                  ]
            , "delegation" .= A.object ["api_key" .= ("sk-delegation-000" :: Text)]
            , "terminal" .= A.object ["backend" .= ("docker" :: Text)]
            ]

    it "redacts secrets, classifies custom providers, and includes only allow-listed keys" $ do
      let snap =
            buildAutoSnapshot
              "ollama"
              "qwen2.5:7b"
              "chat_completions"
              "http://user:BASE_URL_SECRET@127.0.0.1:11434/v1?api_key=QUERY_SECRET"
              ["lean", "z3"]
              (Just "my-lean-project")
              secretCfg
              (Just "local 7B model on laptop")
      asProvider snap `shouldBe` "ollama"
      asModel snap `shouldBe` "qwen2.5:7b"
      asApiMode snap `shouldBe` "chat_completions"
      asIsLocalEndpoint snap `shouldBe` True
      asCustomProviders snap
        `shouldBe` [ CustomProviderInfo "Local Ollama" True
                   , CustomProviderInfo "Lab Cloud" False
                   ]
      asProvers snap `shouldBe` ["lean", "z3"]
      asActiveProject snap `shouldBe` Just "my-lean-project"
      asGoal snap `shouldBe` Just "local 7B model on laptop"
      map fst (asCurrentValues snap) `shouldBe` map csKey allowedConfigSpecs
      lookup "agent.max_turns" (asCurrentValues snap) `shouldBe` Just (Just (Number 120))
      lookup "fisher.context" (asCurrentValues snap) `shouldBe` Just (Just (String "clm"))
      lookup "fisher.tool_calling" (asCurrentValues snap) `shouldBe` Just Nothing

    it "emits prompt text containing all allow-listed keys and zero secrets" $ do
      let snap =
            buildAutoSnapshot
              "openrouter"
              "anthropic/claude-opus-4.6"
              "chat_completions"
              "https://user:BASE_URL_SECRET@openrouter.ai/api/v1?key=QUERY_SECRET"
              ["lean"]
              Nothing
              secretCfg
              (Just "long proofs")
          (sysPrompt, userPrompt) = buildAutoPrompt snap
          combined = sysPrompt <> "\n" <> userPrompt
      asIsLocalEndpoint snap `shouldBe` False
      mapM_ (\s -> sysPrompt `shouldSatisfy` T.isInfixOf (csKey s)) allowedConfigSpecs
      combined `shouldSatisfy` (not . T.isInfixOf "BASE_URL_SECRET")
      combined `shouldSatisfy` (not . T.isInfixOf "QUERY_SECRET")
      combined `shouldSatisfy` (not . T.isInfixOf "CP_LOCAL_SECRET")
      combined `shouldSatisfy` (not . T.isInfixOf "sk-local-secret-123")
      combined `shouldSatisfy` (not . T.isInfixOf "sk-remote-secret-456")
      combined `shouldSatisfy` (not . T.isInfixOf "sk-aux-vision-789")
      combined `shouldSatisfy` (not . T.isInfixOf "sk-delegation-000")
      combined `shouldSatisfy` (not . T.isInfixOf "lab.example")
      combined `shouldSatisfy` (not . T.isInfixOf "aux.example")
      userPrompt `shouldSatisfy` T.isInfixOf "default: monolithic"
      userPrompt `shouldSatisfy` T.isInfixOf "120"

  describe "parseAndValidateProposal" $ do
    let sampleJson =
          "{\"summary\":\"Tune for local model\",\"changes\":[{\"key\":\"fisher.tool_calling\",\"value\":\"two_stage\",\"reason\":\"Better grammar compliance\"}]}"

    it "parses raw JSON, markdown-fenced JSON, and <think>-prefixed JSON" $ do
      let rawRes = parseAndValidateProposal emptyCfg sampleJson
          fencedRes = parseAndValidateProposal emptyCfg ("```json\n" <> sampleJson <> "\n```")
          plainFencedRes = parseAndValidateProposal emptyCfg ("```\n" <> sampleJson <> "\n```")
          thinkRes = parseAndValidateProposal emptyCfg ("<think>\nLet me reason about settings.\n</think>\n" <> sampleJson)
          thinkFencedRes = parseAndValidateProposal emptyCfg ("<think>hmm</think>\n\n```json\n" <> sampleJson <> "\n```")
          unicodeThinkRes = parseAndValidateProposal emptyCfg ("<THINK>\x0130stanbul \x0130\x0130 reasoning</THINK>\n" <> sampleJson)
      case rawRes of
        Left e -> expectationFailure ("raw JSON failed: " <> T.unpack e)
        Right p -> do
          apSummary p `shouldBe` "Tune for local model"
          apRejected p `shouldBe` []
          map pcKey (apChanges p) `shouldBe` ["fisher.tool_calling"]
          map pcNew (apChanges p) `shouldBe` [String "two_stage"]
      fencedRes `shouldBe` rawRes
      plainFencedRes `shouldBe` rawRes
      thinkRes `shouldBe` rawRes
      thinkFencedRes `shouldBe` rawRes
      unicodeThinkRes `shouldBe` rawRes

    it "enforces exact types, bounds, finite numbers, and enums across all 4 AllowedKind variants" $ do
      let payload =
            T.concat
              [ "{\"summary\":\"Invalid value tests\",\"changes\":["
              , "{\"key\":\"agent.max_turns\",\"value\":45.5,\"reason\":\"fractional int\"},"
              , "{\"key\":\"agent.max_turns\",\"value\":9999,\"reason\":\"too high\"},"
              , "{\"key\":\"agent.max_turns\",\"value\":18446744073709551616,\"reason\":\"overflow int\"},"
              , "{\"key\":\"compression.threshold\",\"value\":1.5,\"reason\":\"above max\"},"
              , "{\"key\":\"fisher.drift.gate.tau\",\"value\":NaN,\"reason\":\"nan double\"},"
              , "{\"key\":\"fisher.search.stall_rde\",\"value\":Infinity,\"reason\":\"inf double\"},"
              , "{\"key\":\"fisher.context\",\"value\":\"bogus\",\"reason\":\"bad enum\"},"
              , "{\"key\":\"fisher.loop_hygiene\",\"value\":\"yes\",\"reason\":\"string not bool\"},"
              , "{\"key\":\"fisher.tools.deferred\",\"value\":true,\"reason\":\"   \"}"
              , "]}"
              ]
      case parseAndValidateProposal emptyCfg payload of
        Left e -> expectationFailure ("expected Right with apRejected, got Left: " <> T.unpack e)
        Right p -> do
          apChanges p `shouldBe` []
          length (apRejected p) `shouldBe` 9
          map fst (apRejected p)
            `shouldBe` [ "agent.max_turns"
                       , "agent.max_turns"
                       , "agent.max_turns"
                       , "compression.threshold"
                       , "fisher.drift.gate.tau"
                       , "fisher.search.stall_rde"
                       , "fisher.context"
                       , "fisher.loop_hygiene"
                       , "fisher.tools.deferred"
                       ]

    it "accepts boundary values and integral floats on AkInt and integers on AkDouble" $ do
      let payload =
            T.concat
              [ "{\"summary\":\"Boundary checks\",\"changes\":["
              , "{\"key\":\"agent.max_turns\",\"value\":10.0,\"reason\":\"min int as whole float\"},"
              , "{\"key\":\"compression.threshold\",\"value\":0.95,\"reason\":\"max threshold\"},"
              , "{\"key\":\"fisher.drift.gate.tau\",\"value\":1,\"reason\":\"int accepted for double\"},"
              , "{\"key\":\"fisher.smt.solver\",\"value\":\"cvc5\",\"reason\":\"enum option\"}"
              , "]}"
              ]
      case parseAndValidateProposal emptyCfg payload of
        Left e -> expectationFailure (T.unpack e)
        Right p -> do
          apRejected p `shouldBe` []
          map (\c -> (pcKey c, pcNew c)) (apChanges p)
            `shouldBe` [ ("agent.max_turns", Number 10)
                       , ("compression.threshold", Number 0.95)
                       , ("fisher.drift.gate.tau", Number 1.0)
                       , ("fisher.smt.solver", String "cvc5")
                       ]

    it "quarantines unknown and credential keys into apRejected and never into apChanges" $ do
      let payload =
            T.concat
              [ "{\"summary\":\"Attempted bad keys\",\"changes\":["
              , "{\"key\":\"OPENAI_API_KEY\",\"value\":\"sk-bad\",\"reason\":\"bad\"},"
              , "{\"key\":\"terminal.backend\",\"value\":\"docker\",\"reason\":\"disallowed\"},"
              , "{\"key\":\"bogus.key\",\"value\":true,\"reason\":\"unknown\"},"
              , "{\"key\":\"fisher.tools.deferred\",\"value\":true,\"reason\":\"allowed\"}"
              , "]}"
              ]
      case parseAndValidateProposal emptyCfg payload of
        Left e -> expectationFailure (T.unpack e)
        Right p -> do
          map pcKey (apChanges p) `shouldBe` ["fisher.tools.deferred"]
          map fst (apRejected p) `shouldBe` ["OPENAI_API_KEY", "terminal.backend", "bogus.key"]

    it "preserves earlier invalid duplicate in apRejected even when a later duplicate is valid (Review Focus #1)" $ do
      let payload =
            T.concat
              [ "{\"summary\":\"Duplicate key mix\",\"changes\":["
              , "{\"key\":\"agent.max_turns\",\"value\":9999,\"reason\":\"invalid first\"},"
              , "{\"key\":\"agent.max_turns\",\"value\":120,\"reason\":\"valid second\"}"
              , "]}"
              ]
      case parseAndValidateProposal emptyCfg payload of
        Left e -> expectationFailure (T.unpack e)
        Right p -> do
          map fst (apRejected p) `shouldBe` ["agent.max_turns"]
          map (\c -> (pcKey c, pcNew c)) (apChanges p) `shouldBe` [("agent.max_turns", Number 120)]

    it "deduplicates repeated valid keys keeping the last valid value" $ do
      let payload =
            T.concat
              [ "{\"summary\":\"Duplicate valid keys\",\"changes\":["
              , "{\"key\":\"agent.max_turns\",\"value\":120,\"reason\":\"first\"},"
              , "{\"key\":\"fisher.context\",\"value\":\"clm\",\"reason\":\"mid\"},"
              , "{\"key\":\"agent.max_turns\",\"value\":150,\"reason\":\"second\"}"
              , "]}"
              ]
      case parseAndValidateProposal emptyCfg payload of
        Left e -> expectationFailure (T.unpack e)
        Right p -> do
          apRejected p `shouldBe` []
          map (\c -> (pcKey c, pcNew c, pcReason c)) (apChanges p)
            `shouldBe` [ ("agent.max_turns", Number 150, "second")
                       , ("fisher.context", String "clm", "mid")
                       ]

    it "filters no-ops correctly for single-default vs Nothing-default keys (Review Focus #3)" $ do
      let payload =
            T.concat
              [ "{\"summary\":\"No-op filtering\",\"changes\":["
              , "{\"key\":\"fisher.smt.enabled\",\"value\":true,\"reason\":\"matches single default\"},"
              , "{\"key\":\"fisher.context\",\"value\":\"compress\",\"reason\":\"matches single default\"},"
              , "{\"key\":\"compression.threshold\",\"value\":0.50,\"reason\":\"matches numeric default\"},"
              , "{\"key\":\"fisher.loop_hygiene\",\"value\":true,\"reason\":\"split default\"},"
              , "{\"key\":\"fisher.spill_store\",\"value\":false,\"reason\":\"split default\"},"
              , "{\"key\":\"fisher.search.stall_rde\",\"value\":0.45,\"reason\":\"unset default\"}"
              , "]}"
              ]
      case parseAndValidateProposal emptyCfg payload of
        Left e -> expectationFailure (T.unpack e)
        Right p -> do
          apRejected p `shouldBe` []
          map pcKey (apChanges p)
            `shouldBe` ["fisher.loop_hygiene", "fisher.spill_store", "fisher.search.stall_rde"]
          map pcOld (apChanges p) `shouldBe` [Nothing, Nothing, Nothing]

      let explicitCfg =
            A.object
              [ "fisher"
                  .= A.object
                    [ "loop_hygiene" .= True
                    , "spill_store" .= False
                    , "search" .= A.object ["stall_rde" .= (0.45 :: Double)]
                    , "smt" .= A.object ["enabled" .= False]
                    ]
              ]
      case parseAndValidateProposal explicitCfg payload of
        Left e -> expectationFailure (T.unpack e)
        Right p -> do
          apRejected p `shouldBe` []
          map (\c -> (pcKey c, pcOld c, pcNew c)) (apChanges p)
            `shouldBe` [("fisher.smt.enabled", Just (Bool False), Bool True)]

    it "returns Left on malformed JSON or invalid top-level structure" $ do
      parseAndValidateProposal emptyCfg "not json" `shouldSatisfy` isLeft
      parseAndValidateProposal emptyCfg "[]" `shouldSatisfy` isLeft
      parseAndValidateProposal emptyCfg "{\"changes\":[]}" `shouldSatisfy` isLeft
      parseAndValidateProposal emptyCfg "{\"summary\":\"   \",\"changes\":[]}" `shouldSatisfy` isLeft
      parseAndValidateProposal emptyCfg "{\"summary\":\"ok\"}" `shouldSatisfy` isLeft
      parseAndValidateProposal emptyCfg "{\"summary\":\"ok\",\"changes\":\"nope\"}" `shouldSatisfy` isLeft
      parseAndValidateProposal emptyCfg "{\"summary\":\"ok\",\"changes\":[42]}" `shouldSatisfy` isLeft
      parseAndValidateProposal emptyCfg "{\"summary\":\"ok\",\"changes\":[{\"key\":\"agent.max_turns\"}]}" `shouldSatisfy` isLeft

  describe "renderProposalLines, proposalToJson, and errorToJson" $ do
    let sampleProposal =
          AutoProposal
            { apSummary = "Enable local-model safeguards"
            , apChanges =
                [ ProposedChange
                    { pcKey = "fisher.tool_calling"
                    , pcPath = ["fisher", "tool_calling"]
                    , pcOld = Nothing
                    , pcDefaultNote = "monolithic"
                    , pcNew = String "two_stage"
                    , pcReason = "Smaller model reliability"
                    }
                , ProposedChange
                    { pcKey = "agent.max_turns"
                    , pcPath = ["agent", "max_turns"]
                    , pcOld = Just (Number 90)
                    , pcDefaultNote = "90"
                    , pcNew = Number 150
                    , pcReason = "Longer proof runs"
                    }
                ]
            , apRejected = [("OPENAI_API_KEY", "unknown or disallowed configuration key")]
            }

    it "renders summary, before -> after diffs, default notes, reasons, and rejections" $ do
      let txt = T.unlines (renderProposalLines sampleProposal)
      txt `shouldSatisfy` T.isInfixOf "Enable local-model safeguards"
      txt `shouldSatisfy` T.isInfixOf "fisher.tool_calling"
      txt `shouldSatisfy` T.isInfixOf "(default: monolithic)"
      txt `shouldSatisfy` T.isInfixOf "two_stage"
      txt `shouldSatisfy` T.isInfixOf "90"
      txt `shouldSatisfy` T.isInfixOf "150"
      txt `shouldSatisfy` T.isInfixOf "Smaller model reliability"
      txt `shouldSatisfy` T.isInfixOf "OPENAI_API_KEY"

    it "formats proposalToJson with exact ok, summary, changes, rejected, and applied fields" $ do
      let val = proposalToJson True sampleProposal
      val
        `shouldBe` A.object
          [ "ok" .= True
          , "summary" .= ("Enable local-model safeguards" :: Text)
          , "changes"
              .= [ A.object
                    [ "key" .= ("fisher.tool_calling" :: Text)
                    , "old" .= Null
                    , "default" .= ("monolithic" :: Text)
                    , "new" .= ("two_stage" :: Text)
                    , "reason" .= ("Smaller model reliability" :: Text)
                    ]
                 , A.object
                    [ "key" .= ("agent.max_turns" :: Text)
                    , "old" .= (90 :: Int)
                    , "default" .= ("90" :: Text)
                    , "new" .= (150 :: Int)
                    , "reason" .= ("Longer proof runs" :: Text)
                    ]
                 ]
          , "rejected"
              .= [ A.object
                    [ "key" .= ("OPENAI_API_KEY" :: Text)
                    , "reason" .= ("unknown or disallowed configuration key" :: Text)
                    ]
                 ]
          , "applied" .= True
          ]

    it "formats errorToJson with exact ok=false, error, applied=false, and rejected fields" $ do
      errorToJson "Validation failed" [("OPENAI_API_KEY", "disallowed")]
        `shouldBe` A.object
          [ "ok" .= False
          , "error" .= ("Validation failed" :: Text)
          , "applied" .= False
          , "rejected"
              .= [ A.object
                    [ "key" .= ("OPENAI_API_KEY" :: Text)
                    , "reason" .= ("disallowed" :: Text)
                    ]
                 ]
          ]
