module Fisher.LLM.TwoStageSpec (spec) where

import Data.IORef (readIORef)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Hspec

import qualified Fisher.LLM.Chat as Chat
import Fisher.LLM.Client
import Fisher.LLM.Errors (LLMError, errorClass, errorText)
import Fisher.LLM.GoldenSpec (canned, quietRuntime, stubEnv)
import Fisher.LLM.Http (HttpResp (..))
import Fisher.LLM.Normalize (Outcome (..), Usage (..))
import Fisher.LLM.TwoStage
import Fisher.LLM.Types
import Fisher.Py.Value

describeCallResult :: Either LLMError CallResult -> String
describeCallResult = \case
  Left e -> "Left (" <> T.unpack (errorClass e) <> ": " <> T.unpack (errorText e) <> ")"
  Right (CallInvalid v) -> "Right (CallInvalid " <> show v <> ")"
  Right (CallOk o _) -> "Right (CallOk finish=" <> show (oFinish o) <> " msg=" <> show (oMessage o) <> ")"

readFileTool :: PyVal
readFileTool =
  obj
    [ ("type", str "function")
    , ( "function"
      , obj
          [ ("name", str "read_file")
          , ("description", str "Read the contents of a file on disk.\nSupports line ranges.")
          , ( "parameters"
            , obj
                [ ("type", str "object")
                , ( "properties"
                  , obj
                      [ ("path", obj [("type", str "string")])
                      , ("offset", obj [("type", str "integer"), ("minimum", PInt 1)])
                      ]
                  )
                , ("required", PList [str "path"])
                ]
            )
          ]
      )
    ]

editFileTool :: PyVal
editFileTool =
  obj
    [ ("type", str "function")
    , ( "function"
      , obj
          [ ("name", str "edit_file")
          , ("description", str "Edit a file on disk with a replacement string.")
          , ( "parameters"
            , obj
                [ ("type", str "object")
                , ( "properties"
                  , obj
                      [ ("path", obj [("type", str "string")])
                      , ("content", obj [("type", str "string")])
                      ]
                  )
                , ("required", PList [str "path", str "content"])
                ]
            )
          ]
      )
    ]

chatOkResp :: T.Text -> Integer -> Integer -> Double -> HttpResp
chatOkResp content promptToks compToks cost =
  let body =
        obj
          [ ( "choices"
            , PList
                [ obj
                    [ ("index", PInt 0)
                    , ("finish_reason", str "stop")
                    , ("message", obj [("role", str "assistant"), ("content", str content)])
                    ]
                ]
            )
          , ( "usage"
            , obj
                [ ("prompt_tokens", PInt promptToks)
                , ("completion_tokens", PInt compToks)
                , ("total_tokens", PInt (promptToks + compToks))
                , ("cost", PFloat cost)
                ]
            )
          ]
   in HttpResp 200 [("content-type", "application/json")] (TE.encodeUtf8 (dumpsUnicode body))

anthropicOkResp :: T.Text -> HttpResp
anthropicOkResp content =
  let body =
        obj
          [ ("id", str "msg_1")
          , ("type", str "message")
          , ("role", str "assistant")
          , ("stop_reason", str "end_turn")
          , ("content", PList [obj [("type", str "text"), ("text", str content)]])
          , ("usage", obj [("input_tokens", PInt 10), ("output_tokens", PInt 5)])
          ]
   in HttpResp 200 [("content-type", "application/json")] (TE.encodeUtf8 (dumpsUnicode body))

twoStageSettings :: Settings
twoStageSettings =
  defaultSettings
    { sMode = ChatCompletions
    , sBaseUrl = "https://openrouter.ai/api/v1"
    , sApiKey = "test-key"
    , sModel = "qwen/qwen3-8b"
    , sProvider = "openrouter"
    , sTools = Just [readFileTool, editFileTool]
    , sToolCalling = TwoStage
    }

spec :: Spec
spec = do
  describe "ToolCallingMode parsing and naming" $ do
    it "round-trips monolithic and two_stage modes" $ do
      toolCallingModeName Monolithic `shouldBe` "monolithic"
      toolCallingModeName TwoStage `shouldBe` "two_stage"
      parseToolCallingMode "monolithic" `shouldBe` Just Monolithic
      parseToolCallingMode "default" `shouldBe` Just Monolithic
      parseToolCallingMode "NATIVE" `shouldBe` Just Monolithic
      parseToolCallingMode "two_stage" `shouldBe` Just TwoStage
      parseToolCallingMode "  two-stage  " `shouldBe` Just TwoStage
      parseToolCallingMode "TwoStage" `shouldBe` Just TwoStage
      parseToolCallingMode "invalid" `shouldBe` Nothing
      parseToolCallingMode "" `shouldBe` Nothing

  describe "Chat.buildBody parity and structured output" $ do
    it "preserves tools and OpenRouter auto-reasoning when response_format and temperature are Nothing" $ do
      let s =
            defaultSettings
              { sBaseUrl = "https://openrouter.ai/api/v1"
              , sModel = "qwen/qwen3-8b"
              , sTools = Just [readFileTool]
              }
          body = Chat.buildBody s [obj [("role", str "user"), ("content", str "hi")]]
      has "tools" body `shouldBe` True
      get "reasoning" body `shouldBe` Just (obj [("enabled", PBool True), ("effort", str "medium")])
      has "response_format" body `shouldBe` False
      has "temperature" body `shouldBe` False

    it "emits response_format and temperature while omitting tools and reasoning on OpenRouter qwen/qwen3" $ do
      let rf = obj [("type", str "json_schema"), ("json_schema", obj [("name", str "next_action"), ("strict", PBool True), ("schema", stage1Schema ["read_file"])])]
          s =
            defaultSettings
              { sBaseUrl = "https://openrouter.ai/api/v1"
              , sModel = "qwen/qwen3-8b"
              , sTools = Nothing
              , sTemperature = Just 0.0
              , sResponseFormat = Just rf
              }
          body = Chat.buildBody s [obj [("role", str "user"), ("content", str "hi")]]
      get "response_format" body `shouldBe` Just rf
      get "temperature" body `shouldBe` Just (PFloat 0.0)
      has "tools" body `shouldBe` False
      has "reasoning" body `shouldBe` False

    it "omits tools when sTools is Just [] and sResponseFormat is set" $ do
      let rf = obj [("type", str "json_schema"), ("json_schema", obj [("name", str "next_action"), ("strict", PBool True), ("schema", stage1Schema [])])]
          s =
            defaultSettings
              { sBaseUrl = "https://openrouter.ai/api/v1"
              , sModel = "qwen/qwen3-8b"
              , sTools = Just []
              , sResponseFormat = Just rf
              }
          body = Chat.buildBody s [obj [("role", str "user"), ("content", str "hi")]]
      has "tools" body `shouldBe` False
      has "reasoning" body `shouldBe` False

  describe "Stage 1 catalog, rubric, schema, and sliding window helpers" $ do
    it "enforces <= 125-char line cap, collapses newlines, and deduplicates tools" $ do
      let longTool =
            obj
              [ ("type", str "function")
              , ( "function"
                , obj
                    [ ("name", str "verbose_tool")
                    , ("description", str ("Line one\nLine two\n" <> T.replicate 200 "x"))
                    , ("parameters", obj [("type", str "object"), ("properties", obj [])])
                    ]
                )
              ]
          entries = extractToolEntries 125 [readFileTool, longTool, readFileTool]
      map teName entries `shouldBe` ["read_file", "verbose_tool"]
      let catalog = renderStage1Catalog entries
          ls = T.lines catalog
      length ls `shouldBe` 2
      all (\l -> T.length l <= 125) ls `shouldBe` True
      all (not . T.isInfixOf "\n") ls `shouldBe` True
      T.isSuffixOf "..." (ls !! 1) `shouldBe` True

    it "distills system rubric with blank-run normalization and max-char cap" $ do
      let msgs =
            [ obj [("role", str "system"), ("content", str ("Rule A.\n\n\n\nRule B.\n" <> T.replicate 500 "z"))]
            , obj [("role", str "user"), ("content", str "hello")]
            ]
          rubric = distillRoutingRubric 60 msgs
      T.length rubric `shouldSatisfy` (<= 60)
      T.isInfixOf "\n\n\n" rubric `shouldBe` False

    it "expands sliding window backward to include matching assistant tool_calls when cut hits role: tool" $ do
      let asstCall =
            obj
              [ ("role", str "assistant")
              , ("content", str "")
              , ( "tool_calls"
                , PList
                    [ obj
                        [ ("id", str "call_1")
                        , ("type", str "function")
                        , ("function", obj [("name", str "read_file"), ("arguments", str "{\"path\":\"A.lean\"}")])
                        ]
                    ]
                )
              ]
          toolMsg = obj [("role", str "tool"), ("tool_call_id", str "call_1"), ("content", str (T.replicate 700 "a"))]
          u1 = obj [("role", str "user"), ("content", str "first")]
          u2 = obj [("role", str "user"), ("content", str "second")]
          a2 = obj [("role", str "assistant"), ("content", str "done")]
          msgs = [u1, asstCall, toolMsg, u2, a2]
          win = trimSlidingWindow 3 msgs
      map (get "role") win `shouldBe` [Just (str "assistant"), Just (str "tool"), Just (str "user"), Just (str "assistant")]
      -- Tool output in Stage 1 window is capped to 500 chars
      case get "content" (win !! 1) of
        Just (PStr c) -> T.length c `shouldSatisfy` (<= 500)
        other -> expectationFailure ("expected string content, got " <> show other)

    it "drops leading orphaned role: tool messages when no matching assistant tool_calls precedes them" $ do
      let orphanTool = obj [("role", str "tool"), ("tool_call_id", str "call_missing"), ("content", str "orphan")]
          u1 = obj [("role", str "user"), ("content", str "hi")]
          a1 = obj [("role", str "assistant"), ("content", str "hello")]
          win = trimSlidingWindow 3 [orphanTool, u1, a1]
      map (get "role") win `shouldBe` [Just (str "user"), Just (str "assistant")]

    it "normalizes tool parameter schemas without stripping constraints" $ do
      let raw = obj [("properties", obj [("n", obj [("type", str "integer"), ("minimum", PInt 1)])]), ("required", PList [str "n"])]
          norm = normalizeToolParamSchema raw
      get "type" norm `shouldBe` Just (str "object")
      get "required" norm `shouldBe` Just (PList [str "n"])
      normalizeToolParamSchema PNull `shouldBe` obj [("type", str "object"), ("properties", obj [])]

    it "detects Stage 1 request bodies via response_format.json_schema.name == next_action" $ do
      let rf1 = obj [("type", str "json_schema"), ("json_schema", obj [("name", str "next_action"), ("strict", PBool True), ("schema", stage1Schema ["read_file"])])]
          rf2 = obj [("type", str "json_schema"), ("json_schema", obj [("name", str "tool_args_read_file"), ("strict", PBool False), ("schema", obj [])])]
      isStage1RequestBody (Just (obj [("response_format", rf1)])) `shouldBe` True
      isStage1RequestBody (Just (obj [("response_format", rf2)])) `shouldBe` False
      isStage1RequestBody Nothing `shouldBe` False

    it "detects leaked tool JSON and [call ...] lines while ignoring ordinary prose JSON" $ do
      hasLeakedToolJson ["read_file"] "{\"name\": \"read_file\", \"arguments\": {\"path\": \"A.lean\"}}" `shouldBe` True
      hasLeakedToolJson ["read_file"] "```json\n{\"tool\": \"read_file\", \"params\": {\"path\": \"A.lean\"}}\n```" `shouldBe` True
      hasLeakedToolJson ["read_file"] "[call read_file {\"path\": \"A.lean\"}]" `shouldBe` True
      hasLeakedToolJson ["read_file"] "{\"name\": \"Theorem 1\", \"status\": \"open\"}" `shouldBe` False
      hasLeakedToolJson ["read_file"] "All done, proof verified." `shouldBe` False

    it "detects canonical repeated non-mutating calls and allows mutating calls" $ do
      let histSuccess =
            [ obj [("role", str "user"), ("content", str "inspect A")]
            , obj
                [ ("role", str "assistant")
                , ("content", str "")
                , ( "tool_calls"
                  , PList
                      [ obj
                          [ ("id", str "c1")
                          , ("type", str "function")
                          , ("function", obj [("name", str "read_file"), ("arguments", str "{\"status\": \"reading\", \"path\": \"A.lean\"}")])
                          ]
                      ]
                  )
                ]
            , obj [("role", str "tool"), ("tool_call_id", str "c1"), ("content", str "theorem t : True := trivial")]
            ]
          argsSame = obj [("path", str "A.lean"), ("status", str "rechecking")]
      detectRepeatFromMessages "read_file" argsSame histSuccess `shouldSatisfy` maybe False (const True)
      detectRepeatFromMessages "edit_file" (obj [("path", str "A.lean"), ("content", str "x")]) histSuccess `shouldBe` Nothing
      let histFail1 =
            [ obj [("role", str "assistant"), ("content", str ""), ("tool_calls", PList [obj [("id", str "c1"), ("type", str "function"), ("function", obj [("name", str "read_file"), ("arguments", str "{\"path\": \"A.lean\"}")])]])]
            , obj [("role", str "tool"), ("tool_call_id", str "c1"), ("content", str "Error: not found")]
            ]
          histFail2 =
            histFail1
              <> [ obj [("role", str "assistant"), ("content", str ""), ("tool_calls", PList [obj [("id", str "c2"), ("type", str "function"), ("function", obj [("name", str "read_file"), ("arguments", str "{\"path\": \"A.lean\"}")])]])]
                 , obj [("role", str "tool"), ("tool_call_id", str "c2"), ("content", str "Error: still not found")]
                 ]
      detectRepeatFromMessages "read_file" (obj [("path", str "A.lean")]) histFail1 `shouldBe` Nothing
      detectRepeatFromMessages "read_file" (obj [("path", str "A.lean")]) histFail2 `shouldSatisfy` maybe False (const True)

    it "combines Usage cleanly across sub-calls" $ do
      let u1 = Usage 100 10 110 (Just 20) Nothing (Just 0.001)
          u2 = Usage 200 40 240 (Just 30) (Just 5) (Just 0.004)
      combineUsage Nothing (Just u1) `shouldBe` Just u1
      combineUsage (Just u1) Nothing `shouldBe` Just u1
      combineUsage (Just u1) (Just u2) `shouldBe` Just (Usage 300 50 350 (Just 50) (Just 5) (Just 0.005))

  describe "callModel with TwoStage end-to-end" $ do
    it "routes Stage 1 -> reply -> Stage 2a with full messages and summed usage" $ do
      env <- stubEnv
      let longToolOut = T.replicate 800 "x"
          msgs =
            [ obj [("role", str "system"), ("content", str "You are a helpful prover.")]
            , obj [("role", str "user"), ("content", str "Summarize the file.")]
            , obj [("role", str "assistant"), ("content", str ""), ("tool_calls", PList [obj [("id", str "c0"), ("type", str "function"), ("function", obj [("name", str "read_file"), ("arguments", str "{\"path\":\"A.lean\"}")])]])]
            , obj [("role", str "tool"), ("tool_call_id", str "c0"), ("content", str longToolOut)]
            ]
      (tr, seenRef) <-
        canned
          [ chatOkResp "{\"next\": \"reply\"}" 80 6 0.001
          , chatOkResp "The file contains 800 x characters." 300 20 0.004
          ]
      res <- callModel quietRuntime tr env twoStageSettings msgs
      seen <- readIORef seenRef
      length seen `shouldBe` 2
      -- Stage 1 checks
      let b1 = maybe (obj []) id (hrBody (seen !! 0))
      isStage1RequestBody (hrBody (seen !! 0)) `shouldBe` True
      get "temperature" b1 `shouldBe` Just (PFloat 0.0)
      (get "response_format" b1 >>= get "json_schema" >>= get "strict") `shouldBe` Just (PBool True)
      (get "response_format" b1 >>= get "json_schema" >>= get "name") `shouldBe` Just (str "next_action")
      has "tools" b1 `shouldBe` False
      has "reasoning" b1 `shouldBe` False
      -- Stage 2a checks
      let b2 = maybe (obj []) id (hrBody (seen !! 1))
      has "response_format" b2 `shouldBe` False
      has "tools" b2 `shouldBe` False
      get "messages" b2 `shouldBe` Just (PList msgs)
      -- Result checks
      case res of
        Right (CallOk o _) -> do
          get "content" (oMessage o) `shouldBe` Just (str "The file contains 800 x characters.")
          oUsage o `shouldBe` Just (Usage 380 26 406 Nothing Nothing (Just 0.005))
        other -> expectationFailure ("expected CallOk, got " <> describeCallResult other)

    it "routes Stage 1 -> read_file -> Stage 2b and returns normalized tool_calls with summed usage" $ do
      env <- stubEnv
      let msgs = [obj [("role", str "user"), ("content", str "Read A.lean")]]
      (tr, seenRef) <-
        canned
          [ chatOkResp "{\"next\": \"read_file\"}" 60 5 0.001
          , chatOkResp "{\"path\": \"A.lean\", \"offset\": 2}" 120 12 0.002
          ]
      res <- callModel quietRuntime tr env twoStageSettings msgs
      seen <- readIORef seenRef
      length seen `shouldBe` 2
      -- Stage 2b checks
      let b2 = maybe (obj []) id (hrBody (seen !! 1))
      get "temperature" b2 `shouldBe` Just (PFloat 0.0)
      (get "response_format" b2 >>= get "json_schema" >>= get "strict") `shouldBe` Just (PBool False)
      (get "response_format" b2 >>= get "json_schema" >>= get "name") `shouldBe` Just (str "tool_args_read_file")
      has "tools" b2 `shouldBe` False
      has "reasoning" b2 `shouldBe` False
      case res of
        Right (CallOk o _) -> do
          oFinish o `shouldBe` str "tool_calls"
          oPreFinish o `shouldBe` str "tool_calls"
          oUsage o `shouldBe` Just (Usage 180 17 197 Nothing Nothing (Just 0.003))
          case get "tool_calls" (oMessage o) of
            Just (PList [tc]) -> do
              (get "function" tc >>= get "name") `shouldBe` Just (str "read_file")
              case get "function" tc >>= get "arguments" of
                Just (PStr argJson) ->
                  loads (TE.encodeUtf8 argJson) `shouldBe` Right (obj [("path", str "A.lean"), ("offset", PInt 2)])
                other -> expectationFailure ("expected JSON arguments string, got " <> show other)
            other -> expectationFailure ("expected 1 tool_call, got " <> show other)
        other -> expectationFailure ("expected CallOk, got " <> describeCallResult other)

    it "retries Stage 2a once when assistant leaks raw JSON or [call ...] tool syntax" $ do
      env <- stubEnv
      let msgs = [obj [("role", str "user"), ("content", str "Answer me")]]
      (tr, seenRef) <-
        canned
          [ chatOkResp "{\"next\": \"reply\"}" 50 5 0.001
          , chatOkResp "{\"name\": \"read_file\", \"arguments\": {\"path\": \"A.lean\"}}" 100 15 0.002
          , chatOkResp "Here is the plain text answer." 140 10 0.002
          ]
      res <- callModel quietRuntime tr env twoStageSettings msgs
      seen <- readIORef seenRef
      length seen `shouldBe` 3
      case res of
        Right (CallOk o _) -> do
          get "content" (oMessage o) `shouldBe` Just (str "Here is the plain text answer.")
          oUsage o `shouldBe` Just (Usage 290 30 320 Nothing Nothing (Just 0.005))
        other -> expectationFailure ("expected CallOk, got " <> describeCallResult other)

      -- Also verify [call ...] detection
      (tr2, seenRef2) <-
        canned
          [ chatOkResp "{\"next\": \"reply\"}" 50 5 0.001
          , chatOkResp "[call read_file {\"path\": \"A.lean\"}]" 100 15 0.002
          , chatOkResp "Clean answer after [call] retry." 140 10 0.002
          ]
      res2 <- callModel quietRuntime tr2 env twoStageSettings msgs
      length <$> readIORef seenRef2 `shouldReturn` 3
      case res2 of
        Right (CallOk o _) -> get "content" (oMessage o) `shouldBe` Just (str "Clean answer after [call] retry.")
        other -> expectationFailure ("expected CallOk, got " <> describeCallResult other)

    it "accepts markdown-fenced valid JSON in Stage 2b without retrying" $ do
      env <- stubEnv
      let msgs = [obj [("role", str "user"), ("content", str "Read A.lean")]]
      (tr, seenRef) <-
        canned
          [ chatOkResp "{\"next\": \"read_file\"}" 50 5 0.001
          , chatOkResp "```json\n{\"path\": \"A.lean\"}\n```" 100 12 0.002
          ]
      res <- callModel quietRuntime tr env twoStageSettings msgs
      length <$> readIORef seenRef `shouldReturn` 2
      case res of
        Right (CallOk o _) -> do
          oFinish o `shouldBe` str "tool_calls"
          case get "tool_calls" (oMessage o) of
            Just (PList [tc]) -> (get "function" tc >>= get "name") `shouldBe` Just (str "read_file")
            other -> expectationFailure ("expected 1 tool_call, got " <> show other)
        other -> expectationFailure ("expected CallOk, got " <> describeCallResult other)

    it "retries Stage 2b once on invalid schema and succeeds when repaired" $ do
      env <- stubEnv
      let msgs = [obj [("role", str "user"), ("content", str "Read A.lean")]]
      (tr, seenRef) <-
        canned
          [ chatOkResp "{\"next\": \"read_file\"}" 50 5 0.001
          , chatOkResp "{\"offset\": 1}" 100 8 0.001 -- missing required "path"
          , chatOkResp "{\"path\": \"A.lean\", \"offset\": 1}" 140 12 0.002
          ]
      res <- callModel quietRuntime tr env twoStageSettings msgs
      length <$> readIORef seenRef `shouldReturn` 3
      case res of
        Right (CallOk o _) -> do
          oFinish o `shouldBe` str "tool_calls"
          oUsage o `shouldBe` Just (Usage 290 25 315 Nothing Nothing (Just 0.004))
          case get "tool_calls" (oMessage o) of
            Just (PList [tc]) -> do
              (get "function" tc >>= get "name") `shouldBe` Just (str "read_file")
              case get "function" tc >>= get "arguments" of
                Just (PStr s) -> loads (TE.encodeUtf8 s) `shouldBe` Right (obj [("path", str "A.lean"), ("offset", PInt 1)])
                other -> expectationFailure ("expected JSON arguments string, got " <> show other)
            other -> expectationFailure ("expected 1 tool_call, got " <> show other)
        other -> expectationFailure ("expected CallOk, got " <> describeCallResult other)

    it "degrades to Stage 2a forced reply when Stage 2b validation retries exhaust" $ do
      env <- stubEnv
      let msgs = [obj [("role", str "user"), ("content", str "Read A.lean")]]
      (tr, seenRef) <-
        canned
          [ chatOkResp "{\"next\": \"read_file\"}" 50 5 0.001
          , chatOkResp "{\"offset\": 0}" 100 8 0.001 -- invalid
          , chatOkResp "{\"offset\": \"bad\"}" 120 8 0.001 -- still invalid
          , chatOkResp "I could not validate the file arguments, please specify the path." 150 15 0.002
          ]
      res <- callModel quietRuntime tr env twoStageSettings msgs
      length <$> readIORef seenRef `shouldReturn` 4
      case res of
        Right (CallOk o _) -> do
          oFinish o `shouldBe` str "stop"
          has "tool_calls" (oMessage o) `shouldBe` False
          get "content" (oMessage o) `shouldBe` Just (str "I could not validate the file arguments, please specify the path.")
          oUsage o `shouldBe` Just (Usage 420 36 456 Nothing Nothing (Just 0.005))
        other -> expectationFailure ("expected CallOk, got " <> describeCallResult other)

    it "intercepts repeated canonical non-mutating tool calls and forces Stage 2a reply, while allowing mutating calls" $ do
      env <- stubEnv
      let msgsAfterRead =
            [ obj [("role", str "user"), ("content", str "Read A.lean")]
            , obj
                [ ("role", str "assistant")
                , ("content", str "")
                , ( "tool_calls"
                  , PList
                      [ obj
                          [ ("id", str "call_prev")
                          , ("type", str "function")
                          , ("function", obj [("name", str "read_file"), ("arguments", str "{\"path\": \"A.lean\", \"status\": \"first\"}")])
                          ]
                      ]
                  )
                ]
            , obj [("role", str "tool"), ("tool_call_id", str "call_prev"), ("content", str "theorem foo : True := trivial")]
            ]
      (tr, seenRef) <-
        canned
          [ chatOkResp "{\"next\": \"read_file\"}" 50 5 0.001
          , chatOkResp "{\"path\": \"A.lean\"}" 100 10 0.001
          , chatOkResp "A.lean already defines theorem foo : True := trivial." 130 14 0.002
          ]
      res <- callModel quietRuntime tr env twoStageSettings msgsAfterRead
      length <$> readIORef seenRef `shouldReturn` 3
      case res of
        Right (CallOk o _) -> do
          has "tool_calls" (oMessage o) `shouldBe` False
          get "content" (oMessage o) `shouldBe` Just (str "A.lean already defines theorem foo : True := trivial.")
        other -> expectationFailure ("expected CallOk, got " <> describeCallResult other)

      -- Mutating edit_file passes through even if identical to previous call
      let msgsAfterEdit =
            [ obj [("role", str "user"), ("content", str "Edit A.lean")]
            , obj
                [ ("role", str "assistant")
                , ("content", str "")
                , ( "tool_calls"
                  , PList
                      [ obj
                          [ ("id", str "call_edit1")
                          , ("type", str "function")
                          , ("function", obj [("name", str "edit_file"), ("arguments", str "{\"path\": \"A.lean\", \"content\": \"ok\"}")])
                          ]
                      ]
                  )
                ]
            , obj [("role", str "tool"), ("tool_call_id", str "call_edit1"), ("content", str "written")]
            ]
      (tr2, seenRef2) <-
        canned
          [ chatOkResp "{\"next\": \"edit_file\"}" 50 5 0.001
          , chatOkResp "{\"path\": \"A.lean\", \"content\": \"ok\"}" 100 12 0.002
          ]
      res2 <- callModel quietRuntime tr2 env twoStageSettings msgsAfterEdit
      length <$> readIORef seenRef2 `shouldReturn` 2
      case res2 of
        Right (CallOk o _) -> do
          oFinish o `shouldBe` str "tool_calls"
          case get "tool_calls" (oMessage o) of
            Just (PList [tc]) -> (get "function" tc >>= get "name") `shouldBe` Just (str "edit_file")
            other -> expectationFailure ("expected edit_file tool_call, got " <> show other)
        other -> expectationFailure ("expected CallOk, got " <> describeCallResult other)

    it "falls back to monolithic when sMode is AnthropicMessages" $ do
      env <- stubEnv
      let s =
            twoStageSettings
              { sMode = AnthropicMessages
              , sBaseUrl = "https://api.anthropic.com"
              , sModel = "claude-sonnet-4"
              }
          msgs = [obj [("role", str "user"), ("content", str "hi")]]
      (tr, seenRef) <- canned [anthropicOkResp "Hello from Anthropic"]
      res <- callModel quietRuntime tr env s msgs
      seen <- readIORef seenRef
      length seen `shouldBe` 1
      isStage1RequestBody (hrBody (head seen)) `shouldBe` False
      case res of
        Right (CallOk o _) -> get "content" (oMessage o) `shouldBe` Just (str "Hello from Anthropic")
        other -> expectationFailure ("expected CallOk, got " <> describeCallResult other)

    it "retries Stage 1 once on invalid JSON and degrades safely to Stage 2a when exhausted" $ do
      env <- stubEnv
      let msgs = [obj [("role", str "user"), ("content", str "hi")]]
      (tr, seenRef) <-
        canned
          [ chatOkResp "not json" 40 4 0.001
          , chatOkResp "{\"next\": \"nonexistent_tool\"}" 50 5 0.001
          , chatOkResp "Fallback direct answer." 80 8 0.002
          ]
      res <- callModel quietRuntime tr env twoStageSettings msgs
      length <$> readIORef seenRef `shouldReturn` 3
      case res of
        Right (CallOk o _) -> do
          get "content" (oMessage o) `shouldBe` Just (str "Fallback direct answer.")
          oUsage o `shouldBe` Just (Usage 170 17 187 Nothing Nothing (Just 0.004))
        other -> expectationFailure ("expected CallOk, got " <> describeCallResult other)

    it "propagates HTTP LLMError and CallInvalid directly" $ do
      env <- stubEnv
      let msgs = [obj [("role", str "user"), ("content", str "hi")]]
      (trErr, _) <- canned [HttpResp 400 [] "bad request"]
      resErr <- callModel quietRuntime trErr env twoStageSettings msgs
      case resErr of
        Left e -> errorText e `shouldBe` "bad request"
        other -> expectationFailure ("expected Left LLMError, got " <> describeCallResult other)

      (trInv, _) <- canned [HttpResp 200 [("content-type", "application/json")] "{\"choices\":[]}"]
      resInv <- callModel quietRuntime trInv env twoStageSettings msgs
      case resInv of
        Right (CallInvalid _) -> pure ()
        other -> expectationFailure ("expected CallInvalid, got " <> describeCallResult other)

    it "sanitizes and caps Stage 2b schema names to <= 64 safe ASCII chars" $ do
      env <- stubEnv
      let oddName = "mcp.server/very.long.tool.name." <> T.replicate 60 "x"
          oddTool =
            obj
              [ ("type", str "function")
              , ( "function"
                , obj
                    [ ("name", str oddName)
                    , ("description", str "Tool with dots and slashes")
                    , ("parameters", obj [("type", str "object"), ("properties", obj [])])
                    ]
                )
              ]
          s = twoStageSettings {sTools = Just [oddTool]}
          msgs = [obj [("role", str "user"), ("content", str "call it")]]
      (tr, seenRef) <-
        canned
          [ chatOkResp ("{\"next\": \"" <> oddName <> "\"}") 40 5 0.001
          , chatOkResp "{}" 60 2 0.001
          ]
      res <- callModel quietRuntime tr env s msgs
      seen <- readIORef seenRef
      length seen `shouldBe` 2
      let b2 = maybe (obj []) id (hrBody (seen !! 1))
      case get "response_format" b2 >>= get "json_schema" >>= get "name" of
        Just (PStr nm) -> do
          T.length nm `shouldSatisfy` (<= 64)
          T.isPrefixOf "tool_args_" nm `shouldBe` True
          T.all (\c -> (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_' || c == '-') nm `shouldBe` True
        other -> expectationFailure ("expected schema name string, got " <> show other)
      case res of
        Right (CallOk o _) -> oFinish o `shouldBe` str "tool_calls"
        other -> expectationFailure ("expected CallOk, got " <> describeCallResult other)
