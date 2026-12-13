-- | Offline end-to-end tests for @fisher config auto@ ("Fisher.Cli.ConfigAuto"):
-- CLI flag parsing, dry-run/yes/interactive/non-interactive/json state machine,
-- single repair retry, strict all-or-nothing rejection quarantine, secret
-- redaction in outgoing HTTP bodies, Anthropic wire mode, and no-op handling.
module Fisher.Cli.ConfigAutoSpec (spec) where

import Data.Aeson (Value (..))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (utc)
import qualified Data.Vector as V
import qualified Data.Yaml as Y
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Cli.ConfigAuto
import Fisher.Config (getPath)
import Fisher.LLM.Errors (LLMError (..))
import Fisher.LLM.Http (HttpResp (..), Runtime (..), Transport (..))
import Fisher.LLM.Sys (HttpFail (..), Sys (..))
import Fisher.LLM.Types (HttpReq (..))
import Fisher.Paths (configPathIn, envPathIn)
import Fisher.Py.Value (PyVal (..), dumpsAscii, dumpsUnicode, get, has)

-- | Minimal offline 'Runtime' with zero sleeps.
testRuntime :: Runtime
testRuntime =
  Runtime
    { rtNow = pure 1790000000
    , rtSleep = \_ -> pure ()
    , rtRandom = pure 0.5
    }

-- | Build a fake 'Sys' backed by an in-memory environment map and a temporary
-- Fisher home directory.
mkFakeSys :: FilePath -> FilePath -> [(Text, Text)] -> IO (Sys, IORef [Text])
mkFakeSys userHome fisherHome initialEnv = do
  envRef <- newIORef (M.fromList (("HOME", T.pack userHome) : initialEnv))
  outRef <- newIORef ([] :: [Text])
  let sys =
        Sys
          { sysNow = pure 1790000000
          , sysMonotonic = pure 1000
          , sysSleep = \_ -> pure ()
          , sysGetEnv = \k -> M.lookup k <$> readIORef envRef
          , sysSetEnv = \k v -> modifyIORef envRef (M.insert k v)
          , sysHttp = \_ -> pure (Left (HttpFail "ConnectError" "no network in test"))
          , sysOpenBrowser = \_ -> pure False
          , sysRun = \_ -> pure (Left "no subprocess in test")
          , sysRunInteractive = \_ -> pure (Left "no subprocess in test")
          , sysWhich = \_ -> pure Nothing
          , sysPlatform = "linux"
          , sysUuidHex = pure "00000000000000000000000000000001"
          , sysTimeZoneAt = \_ -> pure utc
          , sysHome = userHome
          , sysFisherHome = fisherHome
          , sysOut = \t -> modifyIORef outRef (<> [t])
          , sysInput = \_ -> pure Nothing
          , sysGetPass = \_ -> pure Nothing
          , sysStdinTty = pure False
          , sysStdoutTty = pure False
          , sysPid = 4242
          }
  pure (sys, outRef)

-- | Build a ChatCompletions JSON HTTP response carrying @content@.
chatOkResp :: Text -> HttpResp
chatOkResp content =
  let payload =
        PDict
          [ ("id", PStr "chatcmpl-auto-1")
          , ( "choices"
            , PList
                [ PDict
                    [ ("index", PInt 0)
                    , ("message", PDict [("role", PStr "assistant"), ("content", PStr content)])
                    , ("finish_reason", PStr "stop")
                    ]
                ]
            )
          , ("usage", PDict [("prompt_tokens", PInt 120), ("completion_tokens", PInt 60), ("total_tokens", PInt 180)])
          ]
   in HttpResp 200 [("content-type", "application/json")] (TE.encodeUtf8 (dumpsAscii payload))

-- | Build an Anthropic Messages JSON HTTP response carrying @content@.
anthropicOkResp :: Text -> HttpResp
anthropicOkResp content =
  let payload =
        PDict
          [ ("id", PStr "msg_auto_1")
          , ("type", PStr "message")
          , ("role", PStr "assistant")
          , ("content", PList [PDict [("type", PStr "text"), ("text", PStr content)]])
          , ("stop_reason", PStr "end_turn")
          , ("usage", PDict [("input_tokens", PInt 100), ("output_tokens", PInt 50)])
          ]
   in HttpResp 200 [("content-type", "application/json")] (TE.encodeUtf8 (dumpsAscii payload))

-- | Scripted mock 'Transport' that records every 'HttpReq' and replays canned
-- 'HttpResp' values in sequence.
mkScriptedTransport :: [HttpResp] -> IO (Transport, IORef [HttpReq])
mkScriptedTransport responses = do
  reqsRef <- newIORef ([] :: [HttpReq])
  queueRef <- newIORef responses
  let tr =
        Transport
          { tRequest = \req _ -> do
              modifyIORef reqsRef (<> [req])
              atomicModifyIORef' queueRef $ \case
                (r : rs) -> (rs, Right r)
                [] -> ([], Left (ApiError "Unexpected extra HTTP request in test"))
          , tStream = \_ _ _ -> pure (Left ConnectionError)
          }
  pure (tr, reqsRef)

-- | Harness result from a single 'runConfigAuto' invocation.
data RunResult = RunResult
  { rrCode :: !Int
  , rrOut :: ![Text]
  , rrErr :: ![Text]
  , rrReqs :: ![HttpReq]
  , rrConfirmPrompts :: ![Text]
  , rrSysOut :: ![Text]
  }

-- | Run 'runConfigAuto' inside an isolated temp Fisher home with scripted
-- responses, optional initial config/.env contents, and configurable TTY/confirm.
withAutoHarness
  :: [(Text, Text)]
  -> Maybe Text
  -> Maybe Text
  -> [HttpResp]
  -> Bool
  -> Bool
  -> AutoOpts
  -> (FilePath -> RunResult -> IO a)
  -> IO a
withAutoHarness envVars mConfigYaml mDotenv responses isTty confirmAns opts check =
  withSystemTempDirectory "fisher-config-auto-spec" $ \tmp -> do
    let userHome = tmp </> "home"
        fisherHome = userHome </> ".fisher"
    createDirectoryIfMissing True fisherHome
    maybe (pure ()) (\txt -> BS.writeFile (configPathIn fisherHome) (TE.encodeUtf8 txt)) mConfigYaml
    maybe (pure ()) (\txt -> BS.writeFile (envPathIn fisherHome) (TE.encodeUtf8 txt)) mDotenv
    (sys, sysOutRef) <- mkFakeSys userHome fisherHome envVars
    (tr, reqsRef) <- mkScriptedTransport responses
    outRef <- newIORef ([] :: [Text])
    errRef <- newIORef ([] :: [Text])
    confirmRef <- newIORef ([] :: [Text])
    let env =
          AutoEnv
            { aeSys = sys
            , aeRuntime = testRuntime
            , aeTransport = pure tr
            , aeHome = fisherHome
            , aeProvers = pure ["lean"]
            , aeProject = pure (Just "lean4: DemoProject (/tmp/demo)")
            , aeInteractive = pure isTty
            , aeConfirm = \prompt -> do
                modifyIORef confirmRef (<> [prompt])
                pure confirmAns
            , aeOut = \line -> modifyIORef outRef (<> [line])
            , aeErr = \line -> modifyIORef errRef (<> [line])
            }
    code <- runConfigAuto env opts
    res <-
      RunResult code
        <$> readIORef outRef
        <*> readIORef errRef
        <*> readIORef reqsRef
        <*> readIORef confirmRef
        <*> readIORef sysOutRef
    check fisherHome res

validProposalJson :: Text
validProposalJson =
  "{\"summary\":\"Tune Fisher for a local 8B model with safer tool calling and loop hygiene.\",\"changes\":["
    <> "{\"key\":\"fisher.tool_calling\",\"value\":\"two_stage\",\"reason\":\"Grammar-constrained two-stage tool calls improve small model reliability.\"},"
    <> "{\"key\":\"fisher.loop_hygiene\",\"value\":true,\"reason\":\"Prevent repeated identical tool loops.\"}"
    <> "]}"

decodeJsonText :: Text -> Either String Value
decodeJsonText = A.eitherDecode . BL.fromStrict . TE.encodeUtf8

spec :: Spec
spec = describe "Fisher.Cli.ConfigAuto" $ do
  describe "parseAutoArgs and autoOptsParser" $ do
    it "parses empty args to defaultAutoOpts" $ do
      parseAutoArgs [] `shouldBe` Right defaultAutoOpts
      case execParserPure defaultPrefs (info autoOptsParser mempty) [] of
        Success o -> o `shouldBe` defaultAutoOpts
        other -> expectationFailure ("expected Success, got: " <> show other)

    it "parses goal words and all flags in any order" $ do
      let expected =
            AutoOpts
              { aoGoal = Just "local 8B ollama laptop"
              , aoDryRun = True
              , aoYes = True
              , aoJson = True
              , aoModel = Just "qwen3:8b"
              , aoProvider = Just "ollama"
              }
      parseAutoArgs
        ["local", "--dry-run", "8B", "-y", "--model", "qwen3:8b", "ollama", "--json", "-p", "ollama", "laptop"]
        `shouldBe` Right expected
      parseAutoArgs
        ["--yes", "--provider", "ollama", "-m", "qwen3:8b", "--dry-run", "--json", "local", "8B", "ollama", "laptop"]
        `shouldBe` Right expected
      case execParserPure
        defaultPrefs
        (info autoOptsParser mempty)
        ["local", "8B", "--dry-run", "--yes", "--json", "--model", "qwen3:8b", "--provider", "ollama", "ollama", "laptop"] of
        Success o -> o `shouldBe` expected
        other -> expectationFailure ("expected Success, got: " <> show other)

    it "treats whitespace-only goal arguments as Nothing" $ do
      parseAutoArgs ["   ", "  "] `shouldBe` Right defaultAutoOpts

    it "rejects unknown flags" $ do
      case parseAutoArgs ["--bogus-flag"] of
        Left err -> T.null err `shouldBe` False
        Right o -> expectationFailure ("expected failure for unknown flag, got: " <> show o)
      case execParserPure defaultPrefs (info autoOptsParser mempty) ["--unknown"] of
        Failure _ -> pure ()
        other -> expectationFailure ("expected Failure for unknown flag, got: " <> show other)

  describe "runConfigAuto" $ do
    it "--dry-run prints proposal diff, returns 0, never prompts, and writes nothing to config.yaml" $
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        Nothing
        Nothing
        [chatOkResp validProposalJson]
        True
        True
        defaultAutoOpts {aoDryRun = True, aoGoal = Just "local 8B model"}
        $ \fisherHome res -> do
          rrCode res `shouldBe` 0
          rrConfirmPrompts res `shouldBe` []
          rrErr res `shouldBe` []
          let joined = T.unlines (rrOut res)
          joined `shouldSatisfy` T.isInfixOf "Summary:"
          joined `shouldSatisfy` T.isInfixOf "fisher.tool_calling"
          joined `shouldSatisfy` T.isInfixOf "two_stage"
          joined `shouldSatisfy` T.isInfixOf "fisher.loop_hygiene"
          doesFileExist (configPathIn fisherHome) `shouldReturn` False

    it "--yes atomically writes approved settings to config.yaml while preserving existing keys" $
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        (Just "model:\n  default: openai/gpt-5\ncustom_note: keep-me\n")
        Nothing
        [chatOkResp validProposalJson]
        False
        False
        defaultAutoOpts {aoYes = True}
        $ \fisherHome res -> do
          rrCode res `shouldBe` 0
          rrConfirmPrompts res `shouldBe` []
          rrErr res `shouldBe` []
          let joined = T.unlines (rrOut res)
          joined `shouldSatisfy` T.isInfixOf "Applied 2 setting(s)"
          decoded <- Y.decodeFileEither (configPathIn fisherHome)
          case decoded of
            Left err -> expectationFailure ("failed to decode persisted config.yaml: " <> show err)
            Right val -> do
              getPath ["fisher", "tool_calling"] val `shouldBe` Just (String "two_stage")
              getPath ["fisher", "loop_hygiene"] val `shouldBe` Just (Bool True)
              getPath ["custom_note"] val `shouldBe` Just (String "keep-me")
              getPath ["model", "default"] val `shouldBe` Just (String "openai/gpt-5")

    it "interactive confirm y writes changes and returns 0" $
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        Nothing
        Nothing
        [chatOkResp validProposalJson]
        True
        True
        defaultAutoOpts
        $ \fisherHome res -> do
          rrCode res `shouldBe` 0
          length (rrConfirmPrompts res) `shouldBe` 1
          head (rrConfirmPrompts res) `shouldSatisfy` T.isInfixOf "config.yaml"
          decoded <- Y.decodeFileEither (configPathIn fisherHome)
          case decoded of
            Left err -> expectationFailure ("failed to decode config.yaml: " <> show err)
            Right val -> do
              getPath ["fisher", "tool_calling"] val `shouldBe` Just (String "two_stage")
              getPath ["fisher", "loop_hygiene"] val `shouldBe` Just (Bool True)

    it "interactive confirm n writes nothing and returns 0" $
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        Nothing
        Nothing
        [chatOkResp validProposalJson]
        True
        False
        defaultAutoOpts
        $ \fisherHome res -> do
          rrCode res `shouldBe` 0
          length (rrConfirmPrompts res) `shouldBe` 1
          T.unlines (rrOut res) `shouldSatisfy` T.isInfixOf "Cancelled"
          doesFileExist (configPathIn fisherHome) `shouldReturn` False

    it "non-interactive without --yes or --dry-run writes nothing and prints hint with exit 0" $
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        Nothing
        Nothing
        [chatOkResp validProposalJson]
        False
        True
        defaultAutoOpts
        $ \fisherHome res -> do
          rrCode res `shouldBe` 0
          rrConfirmPrompts res `shouldBe` []
          let joined = T.unlines (rrOut res)
          joined `shouldSatisfy` T.isInfixOf "--yes"
          joined `shouldSatisfy` T.isInfixOf "--dry-run"
          doesFileExist (configPathIn fisherHome) `shouldReturn` False

    it "--json without --yes never prompts even on a TTY and emits valid JSON with ok=true, applied=false" $
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        Nothing
        Nothing
        [chatOkResp validProposalJson]
        True
        True
        defaultAutoOpts {aoJson = True}
        $ \fisherHome res -> do
          rrCode res `shouldBe` 0
          rrConfirmPrompts res `shouldBe` []
          rrErr res `shouldBe` []
          rrSysOut res `shouldBe` []
          doesFileExist (configPathIn fisherHome) `shouldReturn` False
          case decodeJsonText (T.unlines (rrOut res)) of
            Left err -> expectationFailure ("expected pure valid JSON on stdout, got error: " <> err <> "\nraw: " <> show (rrOut res))
            Right (Object o) -> do
              KM.lookup "ok" o `shouldBe` Just (Bool True)
              KM.lookup "applied" o `shouldBe` Just (Bool False)
              KM.lookup "rejected" o `shouldBe` Just (Array V.empty)
              case KM.lookup "changes" o of
                Just (Array xs) -> V.length xs `shouldBe` 2
                other -> expectationFailure ("expected 2 changes, got: " <> show other)
            Right other -> expectationFailure ("expected JSON object, got: " <> show other)

    it "--json --yes applies atomically and emits ok=true, applied=true" $
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        Nothing
        Nothing
        [chatOkResp validProposalJson]
        True
        False
        defaultAutoOpts {aoJson = True, aoYes = True}
        $ \fisherHome res -> do
          rrCode res `shouldBe` 0
          rrConfirmPrompts res `shouldBe` []
          rrErr res `shouldBe` []
          case decodeJsonText (T.unlines (rrOut res)) of
            Left err -> expectationFailure ("expected pure valid JSON on stdout, got: " <> err)
            Right (Object o) -> do
              KM.lookup "ok" o `shouldBe` Just (Bool True)
              KM.lookup "applied" o `shouldBe` Just (Bool True)
            Right other -> expectationFailure ("expected JSON object, got: " <> show other)
          decoded <- Y.decodeFileEither (configPathIn fisherHome)
          case decoded of
            Left err -> expectationFailure ("failed to decode config.yaml: " <> show err)
            Right val -> getPath ["fisher", "tool_calling"] val `shouldBe` Just (String "two_stage")

    it "performs one repair retry on malformed JSON and succeeds on a valid second reply" $
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        Nothing
        Nothing
        [chatOkResp "not valid json {{{", chatOkResp validProposalJson]
        False
        False
        defaultAutoOpts {aoYes = True}
        $ \fisherHome res -> do
          rrCode res `shouldBe` 0
          length (rrReqs res) `shouldBe` 2
          -- Second request carries corrective user message mentioning JSON parse failure.
          let secondBody = maybe "" dumpsUnicode (hrBody (rrReqs res !! 1))
          secondBody `shouldSatisfy` T.isInfixOf "Invalid JSON"
          decoded <- Y.decodeFileEither (configPathIn fisherHome)
          case decoded of
            Left err -> expectationFailure ("failed to decode config.yaml: " <> show err)
            Right val -> getPath ["fisher", "tool_calling"] val `shouldBe` Just (String "two_stage")

    it "performs repair retry on rejected key (OPENAI_API_KEY) and succeeds when model fixes it" $ do
      let badFirst =
            "{\"summary\":\"Attempt with credential key.\",\"changes\":["
              <> "{\"key\":\"OPENAI_API_KEY\",\"value\":\"sk-bad\",\"reason\":\"Should be rejected.\"},"
              <> "{\"key\":\"fisher.tool_calling\",\"value\":\"two_stage\",\"reason\":\"Safe setting.\"}"
              <> "]}"
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        Nothing
        Nothing
        [chatOkResp badFirst, chatOkResp validProposalJson]
        False
        False
        defaultAutoOpts {aoYes = True}
        $ \fisherHome res -> do
          rrCode res `shouldBe` 0
          length (rrReqs res) `shouldBe` 2
          let secondBody = maybe "" dumpsUnicode (hrBody (rrReqs res !! 1))
          secondBody `shouldSatisfy` T.isInfixOf "OPENAI_API_KEY"
          decoded <- Y.decodeFileEither (configPathIn fisherHome)
          case decoded of
            Left err -> expectationFailure ("failed to decode config.yaml: " <> show err)
            Right val -> do
              getPath ["fisher", "tool_calling"] val `shouldBe` Just (String "two_stage")
              getPath ["OPENAI_API_KEY"] val `shouldBe` Nothing

    it "refuses to write ANYTHING (even under --yes) if rejected key persists after retry, and emits structured error JSON under --json" $ do
      let persistentBad =
            "{\"summary\":\"Still includes credential key.\",\"changes\":["
              <> "{\"key\":\"OPENAI_API_KEY\",\"value\":\"sk-bad\",\"reason\":\"Disallowed credential.\"},"
              <> "{\"key\":\"fisher.loop_hygiene\",\"value\":true,\"reason\":\"Valid setting mixed with bad key.\"}"
              <> "]}"
      -- Under --json --yes
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        Nothing
        Nothing
        [chatOkResp persistentBad, chatOkResp persistentBad]
        False
        False
        defaultAutoOpts {aoJson = True, aoYes = True}
        $ \fisherHome res -> do
          rrCode res `shouldBe` 1
          length (rrReqs res) `shouldBe` 2
          doesFileExist (configPathIn fisherHome) `shouldReturn` False
          case decodeJsonText (T.unlines (rrOut res)) of
            Left err -> expectationFailure ("expected valid error JSON, got: " <> err <> "\nraw: " <> show (rrOut res))
            Right (Object o) -> do
              KM.lookup "ok" o `shouldBe` Just (Bool False)
              KM.lookup "applied" o `shouldBe` Just (Bool False)
              case KM.lookup "error" o of
                Just (String e) -> T.null e `shouldBe` False
                other -> expectationFailure ("expected error string, got: " <> show other)
              case KM.lookup "rejected" o of
                Just (Array xs) -> do
                  V.length xs `shouldBe` 1
                  case V.head xs of
                    Object r -> KM.lookup "key" r `shouldBe` Just (String "OPENAI_API_KEY")
                    other -> expectationFailure ("expected rejected entry object, got: " <> show other)
                other -> expectationFailure ("expected non-empty rejected array, got: " <> show other)
            Right other -> expectationFailure ("expected JSON object, got: " <> show other)
      -- Human mode under --yes also writes nothing and reports to aeErr
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        Nothing
        Nothing
        [chatOkResp persistentBad, chatOkResp persistentBad]
        False
        False
        defaultAutoOpts {aoYes = True}
        $ \fisherHome res -> do
          rrCode res `shouldBe` 1
          doesFileExist (configPathIn fisherHome) `shouldReturn` False
          T.unlines (rrErr res) `shouldSatisfy` T.isInfixOf "OPENAI_API_KEY"

    it "never leaks api_key, .env secrets, custom_providers api_key, or raw base_url credentials into the outgoing HTTP request body" $ do
      let envSecret = "sk-or-super-secret-env-99999"
          extraDotenvSecret = "tok-ultra-secret-88888"
          customProviderSecret = "cp-secret-key-77777"
          urlQuerySecret = "url-secret-66666"
          auxSecret = "aux-secret-55555"
          cfgYaml =
            T.unlines
              [ "model:"
              , "  default: anthropic/claude-opus-4.6"
              , "custom_providers:"
              , "  - name: local-ollama"
              , "    base_url: http://127.0.0.1:11434/v1?token=" <> urlQuerySecret
              , "    api_key: " <> customProviderSecret
              , "auxiliary:"
              , "  vision:"
              , "    api_key: " <> auxSecret
              ]
          dotenvTxt =
            T.unlines
              [ "OPENROUTER_API_KEY=" <> envSecret
              , "EXTRA_SECRET_TOKEN=" <> extraDotenvSecret
              ]
      withAutoHarness
        []
        (Just cfgYaml)
        (Just dotenvTxt)
        [chatOkResp validProposalJson]
        False
        False
        defaultAutoOpts {aoDryRun = True}
        $ \_ res -> do
          rrCode res `shouldBe` 0
          length (rrReqs res) `shouldBe` 1
          let req = head (rrReqs res)
          case hrBody req of
            Nothing -> expectationFailure "expected JSON request body"
            Just bodyVal -> do
              let bodyTxt = dumpsUnicode bodyVal
              bodyTxt `shouldNotSatisfy` T.isInfixOf envSecret
              bodyTxt `shouldNotSatisfy` T.isInfixOf extraDotenvSecret
              bodyTxt `shouldNotSatisfy` T.isInfixOf customProviderSecret
              bodyTxt `shouldNotSatisfy` T.isInfixOf urlQuerySecret
              bodyTxt `shouldNotSatisfy` T.isInfixOf auxSecret
              -- Safe redacted custom provider name IS present
              bodyTxt `shouldSatisfy` T.isInfixOf "local-ollama"
              -- ChatCompletions sends response_format, temperature=0, and omits tools & reasoning
              has "response_format" bodyVal `shouldBe` True
              get "temperature" bodyVal `shouldBe` Just (PFloat 0.0)
              has "tools" bodyVal `shouldBe` False
              has "reasoning" bodyVal `shouldBe` False

    it "works cleanly in AnthropicMessages wire mode without response_format and persists approved changes" $ do
      let antSecret = "sk-ant-api03-test-secret-44444"
      withAutoHarness
        [("ANTHROPIC_API_KEY", antSecret)]
        Nothing
        Nothing
        [anthropicOkResp validProposalJson]
        False
        False
        defaultAutoOpts {aoYes = True, aoProvider = Just "anthropic", aoModel = Just "claude-sonnet-4-6"}
        $ \fisherHome res -> do
          rrCode res `shouldBe` 0
          length (rrReqs res) `shouldBe` 1
          let req = head (rrReqs res)
          hrUrl req `shouldSatisfy` T.isSuffixOf "/v1/messages"
          case hrBody req of
            Nothing -> expectationFailure "expected Anthropic request body"
            Just bodyVal -> do
              has "response_format" bodyVal `shouldBe` False
              has "tools" bodyVal `shouldBe` False
              has "system" bodyVal `shouldBe` True
              dumpsUnicode bodyVal `shouldNotSatisfy` T.isInfixOf antSecret
          decoded <- Y.decodeFileEither (configPathIn fisherHome)
          case decoded of
            Left err -> expectationFailure ("failed to decode config.yaml: " <> show err)
            Right val -> do
              getPath ["fisher", "tool_calling"] val `shouldBe` Just (String "two_stage")
              getPath ["fisher", "loop_hygiene"] val `shouldBe` Just (Bool True)

    it "handles no-op recommendations cleanly with exit 0 and zero disk writes" $ do
      let noopJson = "{\"summary\":\"Defaults are already ideal for this setup.\",\"changes\":[]}"
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        Nothing
        Nothing
        [chatOkResp noopJson]
        True
        True
        defaultAutoOpts {aoYes = True}
        $ \fisherHome res -> do
          rrCode res `shouldBe` 0
          rrConfirmPrompts res `shouldBe` []
          doesFileExist (configPathIn fisherHome) `shouldReturn` False
          T.unlines (rrOut res) `shouldSatisfy` T.isInfixOf "Current configuration already matches the recommendation; nothing to change."
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        Nothing
        Nothing
        [chatOkResp noopJson]
        False
        False
        defaultAutoOpts {aoJson = True, aoYes = True}
        $ \fisherHome res -> do
          rrCode res `shouldBe` 0
          doesFileExist (configPathIn fisherHome) `shouldReturn` False
          case decodeJsonText (T.unlines (rrOut res)) of
            Left err -> expectationFailure ("expected valid JSON, got: " <> err)
            Right (Object o) -> do
              KM.lookup "ok" o `shouldBe` Just (Bool True)
              KM.lookup "applied" o `shouldBe` Just (Bool False)
              KM.lookup "changes" o `shouldBe` Just (Array V.empty)
            Right other -> expectationFailure ("expected JSON object, got: " <> show other)

    it "reports provider resolution failures cleanly in human and --json modes" $ do
      withAutoHarness
        []
        Nothing
        Nothing
        []
        False
        False
        defaultAutoOpts {aoProvider = Just "nonexistent-provider-xyz", aoJson = True}
        $ \_ res -> do
          rrCode res `shouldBe` 1
          rrReqs res `shouldBe` []
          case decodeJsonText (T.unlines (rrOut res)) of
            Left err -> expectationFailure ("expected valid error JSON, got: " <> err)
            Right (Object o) -> do
              KM.lookup "ok" o `shouldBe` Just (Bool False)
              KM.lookup "applied" o `shouldBe` Just (Bool False)
            Right other -> expectationFailure ("expected JSON object, got: " <> show other)
      withAutoHarness
        []
        Nothing
        Nothing
        []
        False
        False
        defaultAutoOpts {aoProvider = Just "nonexistent-provider-xyz"}
        $ \_ res -> do
          rrCode res `shouldBe` 1
          rrReqs res `shouldBe` []
          T.unlines (rrErr res) `shouldSatisfy` T.isInfixOf "Could not resolve a provider"

    it "returns exit 1 and emits valid error JSON under --json --yes when config.yaml target is blocked by a directory" $
      withSystemTempDirectory "fisher-config-auto-blocked" $ \tmp -> do
        let userHome = tmp </> "home"
            fisherHome = userHome </> ".fisher"
        createDirectoryIfMissing True (configPathIn fisherHome)
        (sys, _) <- mkFakeSys userHome fisherHome [("OPENROUTER_API_KEY", "sk-or-test-key")]
        (tr, _) <- mkScriptedTransport [chatOkResp validProposalJson]
        outRef <- newIORef ([] :: [Text])
        errRef <- newIORef ([] :: [Text])
        let env =
              AutoEnv
                { aeSys = sys
                , aeRuntime = testRuntime
                , aeTransport = pure tr
                , aeHome = fisherHome
                , aeProvers = pure ["lean"]
                , aeProject = pure Nothing
                , aeInteractive = pure False
                , aeConfirm = \_ -> pure False
                , aeOut = \line -> modifyIORef outRef (<> [line])
                , aeErr = \line -> modifyIORef errRef (<> [line])
                }
        code <- runConfigAuto env defaultAutoOpts {aoJson = True, aoYes = True}
        outLines <- readIORef outRef
        errLines <- readIORef errRef
        code `shouldBe` 1
        errLines `shouldBe` []
        case decodeJsonText (T.unlines outLines) of
          Left err -> expectationFailure ("expected valid error JSON, got: " <> err <> "\nraw: " <> show outLines)
          Right (Object o) -> do
            KM.lookup "ok" o `shouldBe` Just (Bool False)
            KM.lookup "applied" o `shouldBe` Just (Bool False)
            KM.lookup "rejected" o `shouldBe` Just (Array V.empty)
            case KM.lookup "error" o of
              Just (String e) -> T.null e `shouldBe` False
              other -> expectationFailure ("expected non-empty error string, got: " <> show other)
          Right other -> expectationFailure ("expected JSON object, got: " <> show other)

    it "returns exit 1 and emits valid error JSON under --json when loadConfigAt or aeTransport fails" $ do
      -- loadConfigAt IOException (aeHome is a regular file)
      withSystemTempDirectory "fisher-config-auto-badhome" $ \tmp -> do
        let userHome = tmp </> "home"
            validSysHome = userHome </> ".fisher"
            blockedHome = tmp </> "blocked-fisher-home"
        createDirectoryIfMissing True validSysHome
        BS.writeFile blockedHome "regular file\n"
        (sys, _) <- mkFakeSys userHome validSysHome [("OPENROUTER_API_KEY", "sk-or-test-key")]
        (tr, _) <- mkScriptedTransport []
        outRef <- newIORef ([] :: [Text])
        errRef <- newIORef ([] :: [Text])
        let env =
              AutoEnv
                { aeSys = sys
                , aeRuntime = testRuntime
                , aeTransport = pure tr
                , aeHome = blockedHome
                , aeProvers = pure []
                , aeProject = pure Nothing
                , aeInteractive = pure False
                , aeConfirm = \_ -> pure False
                , aeOut = \line -> modifyIORef outRef (<> [line])
                , aeErr = \line -> modifyIORef errRef (<> [line])
                }
        code <- runConfigAuto env defaultAutoOpts {aoJson = True}
        outLines <- readIORef outRef
        errLines <- readIORef errRef
        code `shouldBe` 1
        errLines `shouldBe` []
        case decodeJsonText (T.unlines outLines) of
          Left err -> expectationFailure ("expected valid error JSON, got: " <> err <> "\nraw: " <> show outLines)
          Right (Object o) -> do
            KM.lookup "ok" o `shouldBe` Just (Bool False)
            KM.lookup "applied" o `shouldBe` Just (Bool False)
            KM.lookup "rejected" o `shouldBe` Just (Array V.empty)
            case KM.lookup "error" o of
              Just (String e) -> e `shouldSatisfy` T.isInfixOf "Failed to load configuration"
              other -> expectationFailure ("expected error string, got: " <> show other)
          Right other -> expectationFailure ("expected JSON object, got: " <> show other)
      -- aeTransport exception
      withSystemTempDirectory "fisher-config-auto-badtransport" $ \tmp -> do
        let userHome = tmp </> "home"
            fisherHome = userHome </> ".fisher"
        createDirectoryIfMissing True fisherHome
        (sys, _) <- mkFakeSys userHome fisherHome [("OPENROUTER_API_KEY", "sk-or-test-key")]
        outRef <- newIORef ([] :: [Text])
        errRef <- newIORef ([] :: [Text])
        let env =
              AutoEnv
                { aeSys = sys
                , aeRuntime = testRuntime
                , aeTransport = ioError (userError "tls init boom")
                , aeHome = fisherHome
                , aeProvers = pure []
                , aeProject = pure Nothing
                , aeInteractive = pure False
                , aeConfirm = \_ -> pure False
                , aeOut = \line -> modifyIORef outRef (<> [line])
                , aeErr = \line -> modifyIORef errRef (<> [line])
                }
        code <- runConfigAuto env defaultAutoOpts {aoJson = True}
        outLines <- readIORef outRef
        errLines <- readIORef errRef
        code `shouldBe` 1
        errLines `shouldBe` []
        case decodeJsonText (T.unlines outLines) of
          Left err -> expectationFailure ("expected valid error JSON, got: " <> err <> "\nraw: " <> show outLines)
          Right (Object o) -> do
            KM.lookup "ok" o `shouldBe` Just (Bool False)
            KM.lookup "applied" o `shouldBe` Just (Bool False)
            KM.lookup "rejected" o `shouldBe` Just (Array V.empty)
            case KM.lookup "error" o of
              Just (String e) -> e `shouldSatisfy` T.isInfixOf "tls init boom"
              other -> expectationFailure ("expected error string, got: " <> show other)
          Right other -> expectationFailure ("expected JSON object, got: " <> show other)

    it "treats null assistant content as empty text (not \"None\") when triggering repair retry" $ do
      let nullContentPayload =
            PDict
              [ ("id", PStr "chatcmpl-null-1")
              , ( "choices"
                , PList
                    [ PDict
                        [ ("index", PInt 0)
                        , ("message", PDict [("role", PStr "assistant"), ("content", PNull)])
                        , ("finish_reason", PStr "stop")
                        ]
                    ]
                )
              ]
          nullContentResp =
            HttpResp 200 [("content-type", "application/json")] (TE.encodeUtf8 (dumpsAscii nullContentPayload))
      withAutoHarness
        [("OPENROUTER_API_KEY", "sk-or-test-key")]
        Nothing
        Nothing
        [nullContentResp, chatOkResp validProposalJson]
        False
        False
        defaultAutoOpts {aoYes = True}
        $ \fisherHome res -> do
          rrCode res `shouldBe` 0
          length (rrReqs res) `shouldBe` 2
          let secondBody = maybe "" dumpsUnicode (hrBody (rrReqs res !! 1))
          secondBody `shouldSatisfy` T.isInfixOf "(empty response)"
          secondBody `shouldNotSatisfy` T.isInfixOf "\"None\""
          decoded <- Y.decodeFileEither (configPathIn fisherHome)
          case decoded of
            Left err -> expectationFailure ("failed to decode config.yaml: " <> show err)
            Right val -> getPath ["fisher", "tool_calling"] val `shouldBe` Just (String "two_stage")
