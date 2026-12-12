-- | Tests for @fisher chat@ loop-hygiene, deferred-tools, and spill-store
-- flag parsing, precedence, and @buildAgent@ wiring.
module Fisher.Cli.AgentChatSpec (spec) where

import qualified Data.ByteString as BS
import Data.IORef
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (LocalTime (..), TimeOfDay (..), fromGregorian, utc)
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Agent.Loop (ToolRunner (..))
import Fisher.Cli.AgentChat
import Fisher.LLM.Errors (LLMError (..))
import Fisher.LLM.Http (HttpResp (..), Runtime (..), Transport (..))
import Fisher.LLM.Sys (HttpFail (..), Sys (..))
import Fisher.LLM.Types (HttpReq (..), ToolCallingMode (..))
import Fisher.Py.Value (PyVal (..), dumpsAscii, get, loads, pyStrOf)

cfgWith :: PyVal -> PyVal
cfgWith v = PDict [("fisher", PDict [("loop_hygiene", v)])]

cfgDeferredWith :: PyVal -> PyVal
cfgDeferredWith v = PDict [("fisher", PDict [("tools", PDict [("deferred", v)])])]

cfgSpillWith :: PyVal -> PyVal
cfgSpillWith v = PDict [("fisher", PDict [("spill_store", v)])]

spec :: Spec
spec = describe "Fisher.Cli.AgentChat" $ do
  it "resolveLoopHygiene follows CLI > FISHER_LOOP_HYGIENE > config.yaml > False precedence and fisher chat parses --loop-hygiene / --no-loop-hygiene" $ do
    -- Default ChatOptions keeps coLoopHygiene = Nothing (preserves upstream parity).
    coLoopHygiene defaultChatOptions `shouldBe` Nothing

    -- parseQueryArgs handles --loop-hygiene and --no-loop-hygiene (last flag wins).
    fmap (coLoopHygiene . qaOpts) (parseQueryArgs ["-q", "hello"]) `shouldBe` Right Nothing
    fmap (coLoopHygiene . qaOpts) (parseQueryArgs ["--loop-hygiene", "-q", "hello"]) `shouldBe` Right (Just True)
    fmap (coLoopHygiene . qaOpts) (parseQueryArgs ["--no-loop-hygiene", "-q", "hello"]) `shouldBe` Right (Just False)
    fmap (coLoopHygiene . qaOpts) (parseQueryArgs ["--loop-hygiene", "--no-loop-hygiene"]) `shouldBe` Right (Just False)
    fmap (coLoopHygiene . qaOpts) (parseQueryArgs ["--no-loop-hygiene", "--loop-hygiene"]) `shouldBe` Right (Just True)

    -- Default fallback is False.
    resolveLoopHygiene Nothing Nothing (PDict []) `shouldBe` False

    -- config.yaml fisher.loop_hygiene
    resolveLoopHygiene Nothing Nothing (cfgWith (PBool True)) `shouldBe` True
    resolveLoopHygiene Nothing Nothing (cfgWith (PBool False)) `shouldBe` False
    resolveLoopHygiene Nothing Nothing (cfgWith (PStr "true")) `shouldBe` False

    -- FISHER_LOOP_HYGIENE env var overrides config.yaml (trimmed, case-insensitive).
    resolveLoopHygiene Nothing (Just "1") (cfgWith (PBool False)) `shouldBe` True
    resolveLoopHygiene Nothing (Just " true ") (cfgWith (PBool False)) `shouldBe` True
    resolveLoopHygiene Nothing (Just "YES") (cfgWith (PBool False)) `shouldBe` True
    resolveLoopHygiene Nothing (Just "0") (cfgWith (PBool True)) `shouldBe` False
    resolveLoopHygiene Nothing (Just "False") (cfgWith (PBool True)) `shouldBe` False
    resolveLoopHygiene Nothing (Just " no ") (cfgWith (PBool True)) `shouldBe` False

    -- Unrecognized or blank env var falls through to config.yaml.
    resolveLoopHygiene Nothing (Just "") (cfgWith (PBool True)) `shouldBe` True
    resolveLoopHygiene Nothing (Just "maybe") (cfgWith (PBool True)) `shouldBe` True
    resolveLoopHygiene Nothing (Just "maybe") (PDict []) `shouldBe` False

    -- Explicit CLI flag overrides both env var and config.yaml.
    resolveLoopHygiene (Just True) (Just "0") (cfgWith (PBool False)) `shouldBe` True
    resolveLoopHygiene (Just False) (Just "1") (cfgWith (PBool True)) `shouldBe` False

  it "resolveDeferredTools and resolveSpillStore follow CLI > env > config.yaml > False precedence and fisher chat parses --deferred-tools/--no-deferred-tools/--spill-store/--no-spill-store" $ do
    -- Default ChatOptions keeps both opt-in flags as Nothing.
    coDeferredTools defaultChatOptions `shouldBe` Nothing
    coSpillStore defaultChatOptions `shouldBe` Nothing

    -- parseQueryArgs parses --deferred-tools / --no-deferred-tools and --spill-store / --no-spill-store.
    fmap (coDeferredTools . qaOpts) (parseQueryArgs ["-q", "hello"]) `shouldBe` Right Nothing
    fmap (coDeferredTools . qaOpts) (parseQueryArgs ["--deferred-tools", "-q", "hello"]) `shouldBe` Right (Just True)
    fmap (coDeferredTools . qaOpts) (parseQueryArgs ["--no-deferred-tools", "-q", "hello"]) `shouldBe` Right (Just False)
    fmap (coDeferredTools . qaOpts) (parseQueryArgs ["--deferred-tools", "--no-deferred-tools"]) `shouldBe` Right (Just False)
    fmap (coDeferredTools . qaOpts) (parseQueryArgs ["--no-deferred-tools", "--deferred-tools"]) `shouldBe` Right (Just True)

    fmap (coSpillStore . qaOpts) (parseQueryArgs ["-q", "hello"]) `shouldBe` Right Nothing
    fmap (coSpillStore . qaOpts) (parseQueryArgs ["--spill-store", "-q", "hello"]) `shouldBe` Right (Just True)
    fmap (coSpillStore . qaOpts) (parseQueryArgs ["--no-spill-store", "-q", "hello"]) `shouldBe` Right (Just False)
    fmap (coSpillStore . qaOpts) (parseQueryArgs ["--spill-store", "--no-spill-store"]) `shouldBe` Right (Just False)
    fmap (coSpillStore . qaOpts) (parseQueryArgs ["--no-spill-store", "--spill-store"]) `shouldBe` Right (Just True)

    -- resolveDeferredTools precedence: CLI > FISHER_DEFERRED_TOOLS > fisher.tools.deferred > False
    resolveDeferredTools Nothing Nothing (PDict []) `shouldBe` False
    resolveDeferredTools Nothing Nothing (cfgDeferredWith (PBool True)) `shouldBe` True
    resolveDeferredTools Nothing Nothing (cfgDeferredWith (PBool False)) `shouldBe` False
    resolveDeferredTools Nothing Nothing (cfgDeferredWith (PStr "true")) `shouldBe` False
    resolveDeferredTools Nothing (Just "1") (cfgDeferredWith (PBool False)) `shouldBe` True
    resolveDeferredTools Nothing (Just " true ") (cfgDeferredWith (PBool False)) `shouldBe` True
    resolveDeferredTools Nothing (Just "YES") (cfgDeferredWith (PBool False)) `shouldBe` True
    resolveDeferredTools Nothing (Just "0") (cfgDeferredWith (PBool True)) `shouldBe` False
    resolveDeferredTools Nothing (Just "False") (cfgDeferredWith (PBool True)) `shouldBe` False
    resolveDeferredTools Nothing (Just " no ") (cfgDeferredWith (PBool True)) `shouldBe` False
    resolveDeferredTools Nothing (Just "") (cfgDeferredWith (PBool True)) `shouldBe` True
    resolveDeferredTools Nothing (Just "maybe") (cfgDeferredWith (PBool True)) `shouldBe` True
    resolveDeferredTools (Just True) (Just "0") (cfgDeferredWith (PBool False)) `shouldBe` True
    resolveDeferredTools (Just False) (Just "1") (cfgDeferredWith (PBool True)) `shouldBe` False

    -- resolveSpillStore precedence: CLI > FISHER_SPILL_STORE > fisher.spill_store > False
    resolveSpillStore Nothing Nothing (PDict []) `shouldBe` False
    resolveSpillStore Nothing Nothing (cfgSpillWith (PBool True)) `shouldBe` True
    resolveSpillStore Nothing Nothing (cfgSpillWith (PBool False)) `shouldBe` False
    resolveSpillStore Nothing Nothing (cfgSpillWith (PStr "true")) `shouldBe` False
    resolveSpillStore Nothing (Just "1") (cfgSpillWith (PBool False)) `shouldBe` True
    resolveSpillStore Nothing (Just " true ") (cfgSpillWith (PBool False)) `shouldBe` True
    resolveSpillStore Nothing (Just "YES") (cfgSpillWith (PBool False)) `shouldBe` True
    resolveSpillStore Nothing (Just "0") (cfgSpillWith (PBool True)) `shouldBe` False
    resolveSpillStore Nothing (Just "False") (cfgSpillWith (PBool True)) `shouldBe` False
    resolveSpillStore Nothing (Just " no ") (cfgSpillWith (PBool True)) `shouldBe` False
    resolveSpillStore Nothing (Just "") (cfgSpillWith (PBool True)) `shouldBe` True
    resolveSpillStore Nothing (Just "maybe") (cfgSpillWith (PBool True)) `shouldBe` True
    resolveSpillStore (Just True) (Just "0") (cfgSpillWith (PBool False)) `shouldBe` True
    resolveSpillStore (Just False) (Just "1") (cfgSpillWith (PBool True)) `shouldBe` False

  it "wires --deferred-tools into stream-json system/init (pre-deferral MCP status, constant eager+proxy tools) and routes search_tools" $
    withSystemTempDirectory "fisher-deferred-cli" $ \tmp -> do
      let home = tmp </> "home"
          fisher = home </> ".fisher"
          work = tmp </> "work"
          mcpPath = tmp </> "mcp.json"
      createDirectoryIfMissing True fisher
      createDirectoryIfMissing True work
      BS.writeFile mcpPath "{\"mcpServers\": {\"lean\": {\"command\": \"false\"}}}"

      let mkToolDef name desc =
            PDict
              [ ("type", PStr "function")
              , ( "function"
                , PDict
                    [ ("name", PStr name)
                    , ("description", PStr desc)
                    , ("parameters", PDict [("type", PStr "object"), ("properties", PDict []), ("required", PList [])])
                    ]
                )
              ]
          customDefs =
            [ mkToolDef "read_file" "Read a file"
            , mkToolDef "web_search" "Search the web"
            , mkToolDef "mcp_lean_check" "Run Lean typecheck on a theorem"
            ]
          turn1 =
            PDict
              [ ("role", PStr "assistant")
              , ("content", PStr "")
              , ( "tool_calls"
                , PList
                    [ PDict
                        [ ("id", PStr "c1")
                        , ("type", PStr "function")
                        , ("function", PDict [("name", PStr "search_tools"), ("arguments", PStr "{\"select\": [\"mcp_lean_check\", \"web_search\"]}")])
                        ]
                    ]
                )
              ]
          turn2 =
            PDict
              [ ("role", PStr "assistant")
              , ("content", PStr "")
              , ( "tool_calls"
                , PList
                    [ PDict
                        [ ("id", PStr "c2")
                        , ("type", PStr "function")
                        , ("function", PDict [("name", PStr "call_tool"), ("arguments", PStr "{\"name\": \"web_search\", \"arguments\": {}}")])
                        ]
                    , PDict
                        [ ("id", PStr "c3")
                        , ("type", PStr "function")
                        , ("function", PDict [("name", PStr "call_tool"), ("arguments", PStr "{\"name\": \"call_tool\", \"arguments\": {}}")])
                        ]
                    ]
                )
              ]
          turn3 = PDict [("role", PStr "assistant"), ("content", PStr "Found schema and dispatched.")]
          wrapResp msg =
            PDict
              [ ("id", PStr "r1")
              , ("choices", PList [PDict [("index", PInt 0), ("message", msg), ("finish_reason", PStr "stop")]])
              , ("usage", PDict [("prompt_tokens", PInt 10), ("completion_tokens", PInt 5), ("total_tokens", PInt 15)])
              ]

      outBuf <- newIORef ([] :: [Text])
      reqs <- newIORef ([] :: [HttpReq])
      queue <- newIORef [wrapResp turn1, wrapResp turn2, wrapResp turn3]
      env <- newIORef (M.fromList [("HOME", T.pack home), ("OPENROUTER_API_KEY", "sk-or-test-1234567890"), ("FISHER_FORCE_PLAIN_OUTPUT", "1")])
      let sys =
            Sys
              { sysNow = pure 1790000000, sysMonotonic = pure 1000, sysSleep = \_ -> pure ()
              , sysGetEnv = \k -> M.lookup k <$> readIORef env
              , sysSetEnv = \k v -> modifyIORef env (M.insert k v)
              , sysHttp = \_ -> pure (Left (HttpFail "ConnectError" "no network"))
              , sysOpenBrowser = \_ -> pure False, sysRun = \_ -> pure (Left "no"), sysRunInteractive = \_ -> pure (Left "no")
              , sysWhich = \_ -> pure Nothing, sysPlatform = "linux", sysUuidHex = pure "00000000000000000000000000000001"
              , sysTimeZoneAt = \_ -> pure utc, sysHome = home, sysFisherHome = fisher
              , sysOut = \t -> modifyIORef outBuf (<> [t]), sysInput = \_ -> pure Nothing, sysGetPass = \_ -> pure Nothing
              , sysStdinTty = pure False, sysStdoutTty = pure False, sysPid = 4242 }
          respond hr = do
            if hrMethod hr == "GET"
              then pure (Right (HttpResp 200 [] "{\"data\": []}"))
              else do
                modifyIORef reqs (<> [hr])
                q <- readIORef queue
                case q of
                  [] -> pure (Right (HttpResp 500 [] "{\"error\": {\"message\": \"empty\"}}"))
                  (r : rest) -> writeIORef queue rest >> pure (Right (HttpResp 200 [] (TE.encodeUtf8 (dumpsAscii r))))
          deps =
            ChatDeps
              { cdTransport = pure (Transport (\hr _ -> respond hr) (\_ _ _ -> pure (Left ConnectionError)))
              , cdTools = Just (customDefs, id)
              , cdNowLocal = pure (LocalTime (fromGregorian 2026 12 12) (TimeOfDay 12 0 0))
              , cdRuntime = Runtime (pure 1790000000) (\_ -> pure ()) (pure 0)
              , cdChoice = \_ -> pure 0
              , cdAnimate = pure False
              , cdCwd = pure work
              , cdWhich = \_ -> pure Nothing
              , cdBannerInfo = pure ("<WORK>", Nothing, True) }
      code <- chatMain deps sys ["-p", "find lean check", "--deferred-tools", "--mcp-config", T.pack mcpPath, "--output-format", "stream-json"]
      code `shouldBe` 0
      out <- T.concat <$> readIORef outBuf
      let evs = [v | l <- T.lines out, not (T.null (T.strip l)), Right v <- [loads (TE.encodeUtf8 l)]]
      case [v | v <- evs, get "type" v == Just (PStr "system"), get "subtype" v == Just (PStr "init")] of
        [initEv] -> do
          -- Pre-deferral MCP server status still reports "connected" even though mcp_lean_check is deferred!
          get "mcp_servers" initEv `shouldBe` Just (PList [PDict [("name", PStr "lean"), ("status", PStr "connected")]])
          -- Active tools list contains eager read_file + search_tools + call_tool, NOT mcp_lean_check.
          get "tools" initEv `shouldBe` Just (PList [PStr "read_file", PStr "search_tools", PStr "call_tool"])
        other -> expectationFailure ("expected single system/init event, got: " <> show other)

      -- Top-level tools array sent to the model stays constant across all 3 turns,
      -- search_tools returned mcp_lean_check schema, and call_tool dispatched web_search
      -- while blocking recursive call_tool.
      postReqs <- readIORef reqs
      length postReqs `shouldBe` 3
      let reqTools hr = hrBody hr >>= get "tools"
      reqTools (head postReqs) `shouldBe` reqTools (postReqs !! 1)
      reqTools (head postReqs) `shouldBe` reqTools (postReqs !! 2)
      let thirdMsgs = case hrBody (postReqs !! 2) >>= get "messages" of
            Just (PList ms) -> ms
            _ -> []
          toolContents = [pyStrOf c | m <- thirdMsgs, get "role" m == Just (PStr "tool"), Just c <- [get "content" m]]
      any (T.isInfixOf "mcp_lean_check") toolContents `shouldBe` True
      any (T.isInfixOf "Recursive deferred call to 'call_tool' is not allowed") toolContents `shouldBe` True
      -- web_search was dispatched through handleFunctionCall (not rejected as unknown/disabled)
      any (\c -> T.isInfixOf "error" c && not (T.isInfixOf "not a deferred tool" c) && not (T.isInfixOf "not enabled" c) && not (T.isInfixOf "Recursive" c)) toolContents `shouldBe` True

  it "wires --spill-store into AgentConfig so oversized tool outputs spill to disk and can be read via read_stored" $
    withSystemTempDirectory "fisher-spill-cli" $ \tmp -> do
      let home = tmp </> "home"
          fisher = home </> ".fisher"
          work = tmp </> "work"
      createDirectoryIfMissing True fisher
      createDirectoryIfMissing True work
      let mkToolDef name desc =
            PDict
              [ ("type", PStr "function")
              , ( "function"
                , PDict
                    [ ("name", PStr name)
                    , ("description", PStr desc)
                    , ("parameters", PDict [("type", PStr "object"), ("properties", PDict []), ("required", PList [])])
                    ]
                )
              ]
          bigOutput = T.unlines ["line " <> T.pack (show i) <> ": " <> (if i == 180 then "TARGET_LEMMA_PROOF" else T.replicate 60 "x") | i <- [1 .. 200 :: Int]]
          turn1 =
            PDict
              [ ("role", PStr "assistant")
              , ("content", PStr "")
              , ( "tool_calls"
                , PList
                    [ PDict
                        [ ("id", PStr "call_big_1")
                        , ("type", PStr "function")
                        , ("function", PDict [("name", PStr "read_file"), ("arguments", PStr "{}")])
                        ]
                    ]
                )
              ]
          turn2 =
            PDict
              [ ("role", PStr "assistant")
              , ("content", PStr "")
              , ( "tool_calls"
                , PList
                    [ PDict
                        [ ("id", PStr "call_read_2")
                        , ("type", PStr "function")
                        , ("function", PDict [("name", PStr "read_stored"), ("arguments", PStr "{\"id\": \"stored:call_big_1\", \"from_line\": 1, \"to_line\": 200, \"grep_pattern\": \"TARGET_LEMMA\"}")])
                        ]
                    ]
                )
              ]
          turn3 = PDict [("role", PStr "assistant"), ("content", PStr "Done.")]
          wrapResp msg =
            PDict
              [ ("id", PStr "r1")
              , ("choices", PList [PDict [("index", PInt 0), ("message", msg), ("finish_reason", PStr "stop")]])
              , ("usage", PDict [("prompt_tokens", PInt 10), ("completion_tokens", PInt 5), ("total_tokens", PInt 15)])
              ]
      outBuf <- newIORef ([] :: [Text])
      reqs <- newIORef ([] :: [HttpReq])
      queue <- newIORef [wrapResp turn1, wrapResp turn2, wrapResp turn3]
      env <- newIORef (M.fromList [("HOME", T.pack home), ("OPENROUTER_API_KEY", "sk-or-test-1234567890"), ("FISHER_FORCE_PLAIN_OUTPUT", "1")])
      let sys =
            Sys
              { sysNow = pure 1790000000, sysMonotonic = pure 1000, sysSleep = \_ -> pure ()
              , sysGetEnv = \k -> M.lookup k <$> readIORef env
              , sysSetEnv = \k v -> modifyIORef env (M.insert k v)
              , sysHttp = \_ -> pure (Left (HttpFail "ConnectError" "no network"))
              , sysOpenBrowser = \_ -> pure False, sysRun = \_ -> pure (Left "no"), sysRunInteractive = \_ -> pure (Left "no")
              , sysWhich = \_ -> pure Nothing, sysPlatform = "linux", sysUuidHex = pure "00000000000000000000000000000002"
              , sysTimeZoneAt = \_ -> pure utc, sysHome = home, sysFisherHome = fisher
              , sysOut = \t -> modifyIORef outBuf (<> [t]), sysInput = \_ -> pure Nothing, sysGetPass = \_ -> pure Nothing
              , sysStdinTty = pure False, sysStdoutTty = pure False, sysPid = 4242 }
          respond hr = do
            if hrMethod hr == "GET"
              then pure (Right (HttpResp 200 [] "{\"data\": []}"))
              else do
                modifyIORef reqs (<> [hr])
                q <- readIORef queue
                case q of
                  [] -> pure (Right (HttpResp 500 [] "{\"error\": {\"message\": \"empty\"}}"))
                  (r : rest) -> writeIORef queue rest >> pure (Right (HttpResp 200 [] (TE.encodeUtf8 (dumpsAscii r))))
          deps =
            ChatDeps
              { cdTransport = pure (Transport (\hr _ -> respond hr) (\_ _ _ -> pure (Left ConnectionError)))
              , cdTools = Just ([mkToolDef "read_file" "Read a file"], \tr -> tr {trCall = \_ _ _ _ -> pure bigOutput})
              , cdNowLocal = pure (LocalTime (fromGregorian 2026 12 12) (TimeOfDay 12 0 0))
              , cdRuntime = Runtime (pure 1790000000) (\_ -> pure ()) (pure 0)
              , cdChoice = \_ -> pure 0
              , cdAnimate = pure False
              , cdCwd = pure work
              , cdWhich = \_ -> pure Nothing
              , cdBannerInfo = pure ("<WORK>", Nothing, True) }
      code <- chatMain deps sys ["-p", "read big file", "--spill-store"]
      code `shouldBe` 0
      -- Artifact spilled to <fisherHome>/fisher/artifacts/<sid>/call_big_1.json
      let artRoot = fisher </> "fisher" </> "artifacts"
      sids <- listDirectory artRoot
      length sids `shouldBe` 1
      doesFileExist (artRoot </> head sids </> "call_big_1.json") `shouldReturn` True
      -- Third request carries the grep result from read_stored
      postReqs <- readIORef reqs
      length postReqs `shouldBe` 3
      let thirdMsgs = case hrBody (postReqs !! 2) >>= get "messages" of
            Just (PList ms) -> ms
            _ -> []
          toolContents = [pyStrOf c | m <- thirdMsgs, get "role" m == Just (PStr "tool"), Just c <- [get "content" m]]
      any (T.isInfixOf "stored:call_big_1") toolContents `shouldBe` True
      any (T.isInfixOf "TARGET_LEMMA_PROOF") toolContents `shouldBe` True

  it "parseQueryArgs parses --tool-calling and resolveToolCalling honors exact 6-level precedence" $ do
    -- Default ChatOptions keeps coToolCalling = Nothing.
    coToolCalling defaultChatOptions `shouldBe` Nothing

    -- parseQueryArgs accepts monolithic / two_stage (and variants), rejects invalid values.
    fmap (coToolCalling . qaOpts) (parseQueryArgs ["-q", "hello"]) `shouldBe` Right Nothing
    fmap (coToolCalling . qaOpts) (parseQueryArgs ["--tool-calling", "two_stage", "-q", "hello"]) `shouldBe` Right (Just TwoStage)
    fmap (coToolCalling . qaOpts) (parseQueryArgs ["--tool-calling", "monolithic", "-q", "hello"]) `shouldBe` Right (Just Monolithic)
    fmap (coToolCalling . qaOpts) (parseQueryArgs ["--tool-calling", "two_stage", "--tool-calling", "monolithic"]) `shouldBe` Right (Just Monolithic)
    case parseQueryArgs ["--tool-calling", "bogus", "-q", "hello"] of
      Left err -> err `shouldSatisfy` T.isInfixOf "--tool-calling"
      Right _ -> expectationFailure "expected parseQueryArgs to reject invalid --tool-calling mode"

    -- Full config with every layer populated for precedence testing.
    let fullCfg =
          PDict
            [ ( "fisher"
              , PDict
                  [ ("tool_calling", PStr "two_stage")
                  , ( "tool_calling_models"
                    , PDict
                        [ ("ollama/qwen3:8b", PStr "two_stage")
                        , ("anthropic/claude-sonnet-4", PStr "monolithic")
                        ]
                    )
                  ]
              )
            , ("model", PDict [("tool_calling", PStr "monolithic")])
            , ( "custom_providers"
              , PList
                  [ PDict [("name", PStr "Local Ollama"), ("base_url", PStr "http://localhost:11434/v1"), ("tool_calling", PStr "two_stage")]
                  , PDict [("name", PStr "Vllm Box"), ("base_url", PStr "http://localhost:8000/v1"), ("tool_calling", PStr "monolithic")]
                  ]
              )
            ]

    -- Level 6: default Monolithic when nothing configured.
    resolveToolCalling Nothing Nothing "any/model" "openrouter" (PDict []) `shouldBe` Monolithic

    -- Level 5: model.tool_calling > fisher.tool_calling.
    let cfgFisherOnly = PDict [("fisher", PDict [("tool_calling", PStr "two_stage")])]
        cfgModelAndFisher =
          PDict
            [ ("model", PDict [("tool_calling", PStr "monolithic")])
            , ("fisher", PDict [("tool_calling", PStr "two_stage")])
            ]
    resolveToolCalling Nothing Nothing "any/model" "openrouter" cfgFisherOnly `shouldBe` TwoStage
    resolveToolCalling Nothing Nothing "any/model" "openrouter" cfgModelAndFisher `shouldBe` Monolithic

    -- Level 4: matching custom_providers entry via "custom_provider:<name>" overrides model.tool_calling / fisher.tool_calling.
    resolveToolCalling Nothing Nothing "unlisted/model" "custom_provider:Local Ollama" fullCfg `shouldBe` TwoStage
    resolveToolCalling Nothing Nothing "unlisted/model" "custom_provider:local-ollama" fullCfg `shouldBe` TwoStage
    resolveToolCalling Nothing Nothing "unlisted/model" "custom_provider:Vllm Box" fullCfg `shouldBe` Monolithic
    -- Non-custom runtimeSource falls through to level 5 (model.tool_calling = monolithic).
    resolveToolCalling Nothing Nothing "unlisted/model" "openrouter" fullCfg `shouldBe` Monolithic

    -- Level 3: fisher.tool_calling_models.<resolvedModel> exact key match overrides custom_providers and level 5.
    resolveToolCalling Nothing Nothing "ollama/qwen3:8b" "custom_provider:Vllm Box" fullCfg `shouldBe` TwoStage
    resolveToolCalling Nothing Nothing "anthropic/claude-sonnet-4" "custom_provider:Local Ollama" fullCfg `shouldBe` Monolithic

    -- Level 2: FISHER_TOOL_CALLING env var overrides fisher.tool_calling_models.
    resolveToolCalling Nothing (Just "two_stage") "anthropic/claude-sonnet-4" "openrouter" fullCfg `shouldBe` TwoStage
    resolveToolCalling Nothing (Just "monolithic") "ollama/qwen3:8b" "custom_provider:Local Ollama" fullCfg `shouldBe` Monolithic
    -- Unrecognized/blank env var falls through to level 3.
    resolveToolCalling Nothing (Just "invalid") "ollama/qwen3:8b" "openrouter" fullCfg `shouldBe` TwoStage

    -- Level 1: explicit CLI flag overrides env var and everything below.
    resolveToolCalling (Just Monolithic) (Just "two_stage") "ollama/qwen3:8b" "custom_provider:Local Ollama" fullCfg `shouldBe` Monolithic
    resolveToolCalling (Just TwoStage) (Just "monolithic") "anthropic/claude-sonnet-4" "openrouter" fullCfg `shouldBe` TwoStage

  it "wires --tool-calling two_stage through buildAgent into AgentConfig so ChatCompletions emits Stage 1 next_action schema" $
    withSystemTempDirectory "fisher-twostage-cli" $ \tmp -> do
      let home = tmp </> "home"
          fisher = home </> ".fisher"
          work = tmp </> "work"
      createDirectoryIfMissing True fisher
      createDirectoryIfMissing True work
      let mkToolDef name desc =
            PDict
              [ ("type", PStr "function")
              , ( "function"
                , PDict
                    [ ("name", PStr name)
                    , ("description", PStr desc)
                    , ("parameters", PDict [("type", PStr "object"), ("properties", PDict []), ("required", PList [])])
                    ]
                )
              ]
          wrapResp content =
            PDict
              [ ("id", PStr "r1")
              , ("choices", PList [PDict [("index", PInt 0), ("message", PDict [("role", PStr "assistant"), ("content", PStr content)]), ("finish_reason", PStr "stop")]])
              , ("usage", PDict [("prompt_tokens", PInt 10), ("completion_tokens", PInt 5), ("total_tokens", PInt 15)])
              ]
      outBuf <- newIORef ([] :: [Text])
      reqs <- newIORef ([] :: [HttpReq])
      -- Stage 1 routes to "reply", Stage 2a emits the answer.
      queue <- newIORef [wrapResp "{\"next\": \"reply\"}", wrapResp "Two-stage reply works."]
      env <- newIORef (M.fromList [("HOME", T.pack home), ("OPENROUTER_API_KEY", "sk-or-test-1234567890"), ("FISHER_FORCE_PLAIN_OUTPUT", "1")])
      let sys =
            Sys
              { sysNow = pure 1790000000, sysMonotonic = pure 1000, sysSleep = \_ -> pure ()
              , sysGetEnv = \k -> M.lookup k <$> readIORef env
              , sysSetEnv = \k v -> modifyIORef env (M.insert k v)
              , sysHttp = \_ -> pure (Left (HttpFail "ConnectError" "no network"))
              , sysOpenBrowser = \_ -> pure False, sysRun = \_ -> pure (Left "no"), sysRunInteractive = \_ -> pure (Left "no")
              , sysWhich = \_ -> pure Nothing, sysPlatform = "linux", sysUuidHex = pure "00000000000000000000000000000003"
              , sysTimeZoneAt = \_ -> pure utc, sysHome = home, sysFisherHome = fisher
              , sysOut = \t -> modifyIORef outBuf (<> [t]), sysInput = \_ -> pure Nothing, sysGetPass = \_ -> pure Nothing
              , sysStdinTty = pure False, sysStdoutTty = pure False, sysPid = 4242 }
          respond hr = do
            if hrMethod hr == "GET"
              then pure (Right (HttpResp 200 [] "{\"data\": []}"))
              else do
                modifyIORef reqs (<> [hr])
                q <- readIORef queue
                case q of
                  [] -> pure (Right (HttpResp 500 [] "{\"error\": {\"message\": \"empty\"}}"))
                  (r : rest) -> writeIORef queue rest >> pure (Right (HttpResp 200 [] (TE.encodeUtf8 (dumpsAscii r))))
          deps =
            ChatDeps
              { cdTransport = pure (Transport (\hr _ -> respond hr) (\_ _ _ -> pure (Left ConnectionError)))
              , cdTools = Just ([mkToolDef "read_file" "Read a file"], id)
              , cdNowLocal = pure (LocalTime (fromGregorian 2026 12 12) (TimeOfDay 12 0 0))
              , cdRuntime = Runtime (pure 1790000000) (\_ -> pure ()) (pure 0)
              , cdChoice = \_ -> pure 0
              , cdAnimate = pure False
              , cdCwd = pure work
              , cdWhich = \_ -> pure Nothing
              , cdBannerInfo = pure ("<WORK>", Nothing, True) }
      code <- chatMain deps sys ["-p", "say hi", "--tool-calling", "two_stage"]
      code `shouldBe` 0
      postReqs <- readIORef reqs
      length postReqs `shouldBe` 2
      -- First request must be Stage 1 with response_format.json_schema.name == "next_action" and temperature == 0.
      let req1Body = hrBody (head postReqs)
      (req1Body >>= get "response_format" >>= get "json_schema" >>= get "name") `shouldBe` Just (PStr "next_action")
      (req1Body >>= get "temperature") `shouldBe` Just (PFloat 0.0)
      out <- T.concat <$> readIORef outBuf
      out `shouldSatisfy` T.isInfixOf "Two-stage reply works."
