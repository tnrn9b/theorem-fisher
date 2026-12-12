-- | 'Fisher.Agent.Loop' against @AIAgent.run_conversation@
-- (@test/golden/b3/loop.json@, from tools/corpus/b3_loop.py). Each case
-- builds the agent the way the CLI does and runs its turns with the HTTP
-- answers upstream got (in order, including the OpenRouter model list and
-- the auxiliary summary calls), the tool results upstream's tools gave,
-- the clock fixed and moved only by sleeps. Per turn the spec compares
-- every request, sleep, callback, tool call, the printed output, the
-- result, the session database rows and the session log.
module Fisher.Agent.LoopSpec (spec, scenarioConfig, runCaseWith, DbFactory, hasInterrupts) where

import Control.Monad (forM, forM_, void, when)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import Data.IORef
import Data.List (sortOn)
import Data.Maybe (fromJust, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (LocalTime (..), TimeOfDay (..), fromGregorian)
import Database.SQLite.Simple (Only (..), close, open, query)
import Numeric (showHex)
import System.Directory
import System.FilePath
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Agent.Aux
import Fisher.Agent.AuxSpec (testSys)
import Fisher.Agent.Context.Clm (ClmConfig (..), ClmSetup (..), MirrorIO (..), defaultClmConfig)
import Fisher.Agent.Display (defaultSkin)
import Fisher.Agent.Hygiene (leakedToolCallNote)
import Fisher.Agent.Ledger (openLedger)
import Fisher.Agent.Loop
import Fisher.Agent.Metadata
import Fisher.Agent.Replay
import Fisher.Agent.Session
import Fisher.Agent.TestUtil
import Fisher.Agent.Types (AuxError (..))
import Fisher.Agent.UiHooks (newUiHooks, uiClose, uiEnd, uiTransport)
import Fisher.LLM.Auth.PyYaml (loadConfigOrdered)
import Fisher.LLM.Errors (LLMError (..))
import Fisher.LLM.Http
import Fisher.LLM.Sys
import Fisher.LLM.Types
import Fisher.Py.Value
import Fisher.Runlog (Capture (..), NewRun (..), RunKind (..), RunRow (..), closeRunlog, getRun, openRunlog, startRun)
import Fisher.Tools.Agent (AgentTools (..), newAgentTools)
import Fisher.Agent.Tools.Memory (memoryToolDef)
import Fisher.Agent.Tools.Todo (todoToolDef)
import Fisher.Tools.Registry (Toolset (..), checkToolsetRequirements, createCustomToolset, emojiFor, getToolDefinitions, register)

clock0 :: Double
clock0 = 1790000000

fixedTime :: LocalTime
fixedTime = LocalTime (fromGregorian 2026 10 2) (TimeOfDay 4 50 7)

keepHeaders :: [Text]
keepHeaders =
  [ "authorization", "content-type", "accept", "http-referer", "x-openrouter-title", "x-openrouter-categories"
  , "x-api-key", "anthropic-version", "anthropic-beta" ]

-- | The request as the corpus records it; the body's top-level keys in
-- name order (the SDK and Fisher put them in different orders).
reqVal :: HttpReq -> PyVal
reqVal hr =
  PDict
    [ ("method", PStr (hrMethod hr)), ("url", PStr (hrUrl hr))
    , ("headers", PDict (sortOn fst [(k, PStr v) | (k, v) <- hrHeaders hr, k `elem` keepHeaders]))
    , ("body", maybe PNull sortTop (hrBody hr)) ]

sortTop :: PyVal -> PyVal
sortTop = \case
  PDict kvs -> PDict (sortOn fst kvs)
  v -> v

goldenReq :: PyVal -> PyVal
goldenReq r =
  PDict
    [ ("method", field "method" r), ("url", field "url" r)
    , ("headers", case field "headers" r of PDict kvs -> PDict (sortOn fst kvs); v -> v)
    , ("body", sortTop (field "body" r)) ]

-- | What is left on each line once carriage returns have done their work.
normalizeOut :: Text -> Text
normalizeOut = T.intercalate "\n" . map (last . T.splitOn "\r") . T.splitOn "\n"

dropUnorderedLines :: Text -> Text
dropUnorderedLines = T.intercalate "\n" . filter (not . ("✅ Enabled toolset '" `T.isPrefixOf`)) . T.splitOn "\n"

uuidAt :: Int -> Text
uuidAt n = T.justifyRight 32 '0' (T.pack (showHex (toInteger n * 0x1F2E3D * 2 ^ (104 :: Int)) ""))

scenarioToolsets :: PyVal -> [Text]
scenarioToolsets sc = case get "toolsets" sc of
  Just (PList ts) -> [t | PStr t <- ts]
  _ -> ["fisher-cli"]

scenarioConfig :: PyVal -> Text -> AgentConfig
scenarioConfig sc _ =
  let baseUrl = case get "base_url" sc of
        Just (PStr b) -> b
        _ -> "https://openrouter.ai/api/v1"
      local = baseUrl == "http://127.0.0.1:8080/v1"
      routing = maybe False truthy (get "routing" sc)
   in defaultAgentConfig
        { cfgModel = maybe "anthropic/claude-opus-4.6" pyStrOf (get "model" sc)
        , cfgApiKey = if local then "sk-local-key-12345" else "sk-or-test-1234567890"
        , cfgBaseUrl = baseUrl
        , cfgBaseUrlGiven = True
        , cfgProvider = maybe "openrouter" pyStrOf (get "provider" sc)
        , cfgApiMode = ChatCompletions
        , cfgMaxIterations = case get "max_iterations" sc of
            Just (PInt n) -> fromIntegral n
            _ -> 90
        , cfgEnabledToolsets = Just (scenarioToolsets sc)
        , cfgVerbose = False
        , cfgQuiet = maybe True truthy (get "quiet" sc)
        , cfgEphemeral = case get "ephemeral" sc of
            Just (PStr e) -> Just e
            _ -> Nothing
        , cfgPrefill = case get "prefill" sc of
            Just (PList ps) -> ps
            _ -> []
        , cfgReasoning = case get "reasoning_config" sc of
            Just v | truthy v -> Just v
            _ -> Nothing
        , cfgRouting =
            if routing
              then Routing ["anthropic"] ["deepinfra"] [] (Just "throughput") True (Just "deny")
              else noRouting
        , cfgSessionId = Just "20261002_045007_abc123"
        , cfgPlatform = Just "cli"
        , cfgPassSessionId = maybe False truthy (get "pass_session_id" sc)
        , cfgFallback = case get "fallback" sc of
            Just f | Just (PStr p) <- get "provider" f, Just (PStr m) <- get "model" f -> Just (p, m)
            _ -> Nothing }

spec :: Spec
spec = do
  cases <- runIO (loadCases "test/golden/b3/loop.json")
  describe "AIAgent.run_conversation" $
    forM_ cases $ \c -> it (T.unpack (txt "name" c)) $ runCaseWith memoryDb Nothing c
  b4 <- runIO (loadCases "test/golden/b4/loop.json")
  describe "AIAgent.run_conversation: todo and memory" $
    forM_ b4 $ \c -> it (T.unpack (txt "name" c)) $ runCaseWith memoryDb Nothing c
  describe "Opt-in worker loop hygiene" $ do
    it "cfgRepeatBreaker=True intercepts identical repeat calls across turns and within a multi-call batch, and resets after an intervening write_file" $ do
      let batchRepeatResp =
            chatToolResp
              [ ("c1", "read_file", "{\"path\":\"A.lean\",\"offset\":1,\"status\":\"first\"}")
              , ("c2", "read_file", "{\"offset\":1,\"path\":\"A.lean\",\"status\":\"second\"}") ]
          acrossTurnRepeatResp =
            chatToolResp [("c3", "read_file", "{\"path\":\"A.lean\",\"offset\":1}")]
          writeResp =
            chatToolResp [("c4", "write_file", "{\"path\":\"A.lean\",\"content\":\"updated\"}")]
          readAfterWriteResp =
            chatToolResp [("c5", "read_file", "{\"path\":\"A.lean\",\"offset\":1}")]
          distinctBatchResp =
            chatToolResp
              [ ("c6", "read_file", "{\"path\":\"B.lean\"}")
              , ("c7", "read_file", "{\"path\":\"C.lean\"}") ]
          repeatLastOfConcurrentResp =
            chatToolResp [("c8", "read_file", "{\"path\":\"C.lean\"}")]
          finalResp = chatTextResp "Done."
      (res1, invoked1, doneEvs1, reqs1, ag) <-
        runHygieneCase
          (\c -> c {cfgRepeatBreaker = True})
          (\_ -> pure ())
          [batchRepeatResp, acrossTurnRepeatResp, writeResp, readAfterWriteResp, finalResp]
          (\name args -> pure (name <> ":" <> dumpsAscii args))
      case res1 of
        RunDone r -> do
          get "completed" r `shouldBe` Just (PBool True)
          get "final_response" r `shouldBe` Just (PStr "Done.")
        other -> expectationFailure ("expected RunDone, got: " <> show other)
      -- c1 (read A), c4 (write A), c5 (read A) actually ran; c2 and c3 were intercepted
      map fst invoked1 `shouldBe` ["read_file", "write_file", "read_file"]
      -- cbToolDone fired for all 5 calls, with synthetic Loop Hygiene results for c2 and c3
      length doneEvs1 `shouldBe` 5
      case doneEvs1 of
        [(_, "c1", Right r1), (_, "c2", Right r2), (_, "c3", Right r3), (_, "c4", Right r4), (_, "c5", Right r5)] -> do
          T.isPrefixOf "read_file:" r1 `shouldBe` True
          T.isInfixOf "[Loop Hygiene:" r2 `shouldBe` True
          T.isInfixOf "[Loop Hygiene:" r3 `shouldBe` True
          T.isPrefixOf "write_file:" r4 `shouldBe` True
          T.isPrefixOf "read_file:" r5 `shouldBe` True
        other -> expectationFailure ("unexpected cbToolDone events: " <> show other)
      -- Request 2 sees the synthetic Loop Hygiene message for c2
      let req2Msgs = reqMessages (reqs1 !! 1)
          c2Content = [c | m <- req2Msgs, get "tool_call_id" m == Just (PStr "c2"), Just (PStr c) <- [get "content" m]]
      length c2Content `shouldBe` 1
      T.isInfixOf "[Loop Hygiene:" (head c2Content) `shouldBe` True
      -- Also check concurrent distinct batch updates breaker in batch order and reset across conversations
      (res2, invoked2, doneEvs2, _, _) <-
        runHygieneCase
          (\c -> c {cfgRepeatBreaker = True})
          (\_ -> pure ())
          [distinctBatchResp, repeatLastOfConcurrentResp, finalResp]
          (\name args -> pure (name <> ":" <> dumpsAscii args))
      case res2 of
        RunDone r -> get "final_response" r `shouldBe` Just (PStr "Done.")
        other -> expectationFailure ("expected RunDone, got: " <> show other)
      length invoked2 `shouldBe` 2
      length doneEvs2 `shouldBe` 3
      case doneEvs2 !! 2 of
        (_, "c8", Right r8) -> T.isInfixOf "[Loop Hygiene:" r8 `shouldBe` True
        other -> expectationFailure ("expected intercepted c8, got: " <> show other)
      -- Silence unused ag binding cleanly while confirming defaultAgentConfig defaults are False
      cfgRepeatBreaker defaultAgentConfig `shouldBe` False
      cfgLeakedCallGuard defaultAgentConfig `shouldBe` False
      void (agentCachedPrompt ag)

    it "cfgRepeatBreaker=True runs [read_file(A), write_file(A), read_file(A)] sequentially in a single multi-tool turn and resets mid-batch so the second read_file(A) executes" $ do
      fileState <- newIORef ("v1" :: Text)
      let multiToolTurn =
            chatToolResp
              [ ("m1", "read_file", "{\"path\":\"A.lean\",\"offset\":1}")
              , ("m2", "write_file", "{\"path\":\"A.lean\",\"content\":\"v2\"}")
              , ("m3", "read_file", "{\"path\":\"A.lean\",\"offset\":1}")
              ]
          finalResp = chatTextResp "Done."
          toolFn name args = case name of
            "write_file" -> do
              writeIORef fileState "v2"
              pure ("write_file:" <> dumpsAscii args)
            "read_file" -> do
              v <- readIORef fileState
              pure ("read_file:" <> v)
            _ -> pure (name <> ":" <> dumpsAscii args)
      (res, invoked, doneEvs, _, _) <-
        runHygieneCase
          (\c -> c {cfgRepeatBreaker = True})
          (\_ -> pure ())
          [multiToolTurn, finalResp]
          toolFn
      case res of
        RunDone r -> do
          get "completed" r `shouldBe` Just (PBool True)
          get "final_response" r `shouldBe` Just (PStr "Done.")
        other -> expectationFailure ("expected RunDone, got: " <> show other)
      -- All 3 calls executed sequentially in exact order; m3 was NOT intercepted
      map fst invoked `shouldBe` ["read_file", "write_file", "read_file"]
      case doneEvs of
        [("read_file", "m1", Right r1), ("write_file", "m2", Right r2), ("read_file", "m3", Right r3)] -> do
          r1 `shouldBe` "read_file:v1"
          T.isPrefixOf "write_file:" r2 `shouldBe` True
          r3 `shouldBe` "read_file:v2"
          T.isInfixOf "[Loop Hygiene:" r3 `shouldBe` False
        other -> expectationFailure ("unexpected cbToolDone events: " <> show other)

    it "cfgRepeatBreaker=True resets repeat breaker state between runConversation calls on the same Agent" $ do
      let conv1 =
            [ chatToolResp [("c1", "read_file", "{\"path\":\"A.lean\",\"offset\":1}")]
            , chatTextResp "Conv 1 done."
            ]
          conv2 =
            [ chatToolResp [("c2", "read_file", "{\"path\":\"A.lean\",\"offset\":1}")]
            , chatToolResp [("c3", "read_file", "{\"path\":\"A.lean\",\"offset\":1}")]
            , chatTextResp "Conv 2 done."
            ]
      (runs, _) <-
        runHygieneConversations
          (\c -> c {cfgRepeatBreaker = True})
          (\_ -> pure ())
          [conv1, conv2]
          (\name args -> pure (name <> ":" <> dumpsAscii args))
      case runs of
        [(res1, inv1, evs1, _), (res2, inv2, evs2, _)] -> do
          case res1 of
            RunDone r -> get "final_response" r `shouldBe` Just (PStr "Conv 1 done.")
            other -> expectationFailure ("expected Conv 1 RunDone, got: " <> show other)
          map fst inv1 `shouldBe` ["read_file"]
          case evs1 of
            [("read_file", "c1", Right r1)] -> T.isPrefixOf "read_file:" r1 `shouldBe` True
            other -> expectationFailure ("unexpected Conv 1 events: " <> show other)

          case res2 of
            RunDone r -> get "final_response" r `shouldBe` Just (PStr "Conv 2 done.")
            other -> expectationFailure ("expected Conv 2 RunDone, got: " <> show other)
          -- c2 MUST actually run (breaker was reset on the second runConversation call),
          -- while c3 (repeat within conversation 2) is intercepted.
          map fst inv2 `shouldBe` ["read_file"]
          case evs2 of
            [("read_file", "c2", Right r2), ("read_file", "c3", Right r3)] -> do
              T.isPrefixOf "read_file:" r2 `shouldBe` True
              T.isInfixOf "[Loop Hygiene:" r2 `shouldBe` False
              T.isInfixOf "[Loop Hygiene:" r3 `shouldBe` True
            other -> expectationFailure ("unexpected Conv 2 events: " <> show other)
        other -> expectationFailure ("expected 2 conversation runs, got " <> show (length other))

    it "cfgLeakedCallGuard=True rejects raw leaked tool-call JSON in non-CLM prose (at most twice) and accepts clean final reply, while cfgLeakedCallGuard=False leaves non-CLM unchanged" $ do
      let leaked1 = "{\"name\": \"read_file\", \"arguments\": {\"path\": \"A.lean\"}}"
          leaked2 = "Let me call this:\n{\"tool\": \"read_file\", \"args\": {\"path\": \"A.lean\"}}"
          leaked3 = "{\"name\": \"read_file\", \"arguments\": {\"path\": \"B.lean\"}}"
      -- Case 1: cfgLeakedCallGuard=True rejects twice and accepts clean 3rd reply
      (resClean, _, _, reqsClean, _) <-
        runHygieneCase
          (\c -> c {cfgLeakedCallGuard = True})
          (\_ -> pure ())
          [chatTextResp leaked1, chatTextResp leaked2, chatTextResp "Final clean answer."]
          (\_ _ -> pure "ok")
      case resClean of
        RunDone r -> do
          get "final_response" r `shouldBe` Just (PStr "Final clean answer.")
          get "api_calls" r `shouldBe` Just (PInt 3)
          get "completed" r `shouldBe` Just (PBool True)
        other -> expectationFailure ("expected RunDone, got: " <> show other)
      let req3UserMsgs = [c | m <- reqMessages (reqsClean !! 2), get "role" m == Just (PStr "user"), Just (PStr c) <- [get "content" m]]
      length (filter (== leakedToolCallNote) req3UserMsgs) `shouldBe` 2

      -- Case 2: cfgLeakedCallGuard=True caps rejections at 2 (accepts 3rd leaked reply)
      (resCap, _, _, _, _) <-
        runHygieneCase
          (\c -> c {cfgLeakedCallGuard = True})
          (\_ -> pure ())
          [chatTextResp leaked1, chatTextResp leaked2, chatTextResp leaked3]
          (\_ _ -> pure "ok")
      case resCap of
        RunDone r -> do
          get "final_response" r `shouldBe` Just (PStr leaked3)
          get "api_calls" r `shouldBe` Just (PInt 3)
        other -> expectationFailure ("expected RunDone, got: " <> show other)

      -- Case 3: cfgLeakedCallGuard=False leaves non-CLM unchanged
      (resOff, _, _, _, _) <-
        runHygieneCase
          (\c -> c {cfgLeakedCallGuard = False})
          (\_ -> pure ())
          [chatTextResp leaked1]
          (\_ _ -> pure "ok")
      case resOff of
        RunDone r -> do
          get "final_response" r `shouldBe` Just (PStr leaked1)
          get "api_calls" r `shouldBe` Just (PInt 1)
        other -> expectationFailure ("expected RunDone, got: " <> show other)

    it "setGuidanceSource injects compact <guidance_refresh> deltas at tool boundaries and deduplicates unchanged sections without mutating cached system prompt" $ do
      stepRef <- newIORef (0 :: Int)
      guidanceRef <- newIORef ([("policy", "Check goals first.")] :: [(Text, Text)])
      let call1 = chatToolResp [("g1", "read_file", "{\"path\":\"A.lean\"}")]
          call2 = chatToolResp [("g2", "read_file", "{\"path\":\"B.lean\"}")]
          call3 = chatToolResp [("g3", "read_file", "{\"path\":\"C.lean\"}")]
          finalResp = chatTextResp "All set."
          toolHandler _ _ = do
            k <- atomicModifyIORef' stepRef (\n -> (n + 1, n + 1))
            case k of
              1 -> writeIORef guidanceRef [("policy", "Check goals first.")]
              2 -> writeIORef guidanceRef [("policy", "  Check goals first.  "), ("empty", "   ")]
              3 -> writeIORef guidanceRef [("policy", "Updated policy."), ("task", "Focus on lemma 2.")]
              _ -> pure ()
            pure "ok"
      (res, _, _, reqs, ag) <-
        runHygieneCase
          id
          (\a -> setGuidanceSource a (readIORef guidanceRef))
          [call1, call2, call3, finalResp]
          toolHandler
      case res of
        RunDone r -> get "final_response" r `shouldBe` Just (PStr "All set.")
        other -> expectationFailure ("expected RunDone, got: " <> show other)
      length reqs `shouldBe` 4
      let sysPrompts = [sysMsg | req <- reqs, let sysMsg = [c | m <- reqMessages req, get "role" m == Just (PStr "system"), Just (PStr c) <- [get "content" m]]]
      -- System prompt is identical across all 4 requests and matches agentCachedPrompt
      case sysPrompts of
        ([p1] : rest) -> do
          forM_ rest $ \ps -> ps `shouldBe` [p1]
          cached <- agentCachedPrompt ag
          cached `shouldBe` Just p1
        other -> expectationFailure ("expected single system message per request, got: " <> show other)
      let userTexts req = [c | m <- reqMessages req, get "role" m == Just (PStr "user"), Just (PStr c) <- [get "content" m]]
          refreshes req = filter ("<guidance_refresh " `T.isPrefixOf`) (userTexts req)
      -- Request 1: none yet (before first tool boundary)
      refreshes (reqs !! 0) `shouldBe` []
      -- Request 2: initial policy delta injected
      refreshes (reqs !! 1) `shouldBe` ["<guidance_refresh section=\"policy\">\nCheck goals first.\n</guidance_refresh>"]
      -- Request 3: unchanged policy + empty section deduplicated/skipped (no new refresh!)
      refreshes (reqs !! 2) `shouldBe` ["<guidance_refresh section=\"policy\">\nCheck goals first.\n</guidance_refresh>"]
      -- Request 4: updated policy + new task section injected
      refreshes (reqs !! 3)
        `shouldBe`
          [ "<guidance_refresh section=\"policy\">\nCheck goals first.\n</guidance_refresh>"
          , "<guidance_refresh section=\"policy\">\nUpdated policy.\n</guidance_refresh>"
          , "<guidance_refresh section=\"task\">\nFocus on lemma 2.\n</guidance_refresh>" ]

    it "cfgSpillStore=True spills oversized tool outputs in default compressor mode, serves read_stored with grep_pattern, performs zero disk writes when envWriteFiles=False, and avoids duplicate read_stored schemas when CLM-with-store is active" $ do
      -- 1. Defaults & Replay config round-trip (default omits keys, non-default emits them)
      cfgSpillStore defaultAgentConfig `shouldBe` False
      cfgSpillThreshold defaultAgentConfig `shouldBe` 8000
      let defaultPy = configToPy defaultAgentConfig
      has "spill_store" defaultPy `shouldBe` False
      has "spill_threshold" defaultPy `shouldBe` False
      let rtDefault = configFromPy "sk-test" defaultPy
      cfgSpillStore rtDefault `shouldBe` False
      cfgSpillThreshold rtDefault `shouldBe` 8000
      let nonDefCfg = defaultAgentConfig {cfgSpillStore = True, cfgSpillThreshold = 4096}
          nonDefPy = configToPy nonDefCfg
      get "spill_store" nonDefPy `shouldBe` Just (PBool True)
      get "spill_threshold" nonDefPy `shouldBe` Just (PInt 4096)
      let rtNonDef = configFromPy "sk-test" nonDefPy
      cfgSpillStore rtNonDef `shouldBe` True
      cfgSpillThreshold rtNonDef `shouldBe` 4096

      -- 2. Default compressor mode: concurrent + sequential spill, read_stored with grep_pattern, zero disk writes when envWriteFiles=False
      let bigLines =
            [ if i == 350
                then "theorem secret_target : 2 + 2 = 4 := rfl"
                else "filler line " <> T.pack (show i) <> " with padding content for spill test"
            | i <- [1 :: Int .. 400]
            ]
          bigOutput = T.intercalate "\n" bigLines
          turn1Batch =
            chatToolResp
              [ ("call_big_1", "read_file", "{\"path\":\"Big.lean\"}")
              , ("call_small_1", "read_file", "{\"path\":\"Small.lean\"}")
              ]
          turn2ReadStored =
            chatToolResp
              [ ("call_rs_1", "read_stored", "{\"id\":\"stored:call_big_1\",\"grep_pattern\":\"secret_target\"}")
              ]
          turn3Final = chatTextResp "Found secret_target."
          reqToolNames hr =
            [ n
            | Just (PList ts) <- [hrBody hr >>= get "tools"]
            , t <- ts
            , Just (PStr n) <- [get "function" t >>= get "name"]
            ]
      (res1, reqs1, artifactsExisted) <-
        runSpillCase
          (\c -> c {cfgSpillStore = True, cfgSpillThreshold = 200})
          (\_ -> pure ())
          [turn1Batch, turn2ReadStored, turn3Final]
          (\_ args -> pure $ if get "path" args == Just (PStr "Big.lean") then bigOutput else "short ok")
      case res1 of
        RunDone r -> get "final_response" r `shouldBe` Just (PStr "Found secret_target.")
        other -> expectationFailure ("expected RunDone, got: " <> show other)
      artifactsExisted `shouldBe` False
      length reqs1 `shouldBe` 3
      -- read_stored offered exactly once in request tools
      length (filter (== "read_stored") (reqToolNames (reqs1 !! 0))) `shouldBe` 1
      -- Request 2 sees spilled handle for call_big_1 (without line 350) and raw output for call_small_1
      let req2Msgs = reqMessages (reqs1 !! 1)
          bigMsg = [c | m <- req2Msgs, get "tool_call_id" m == Just (PStr "call_big_1"), Just (PStr c) <- [get "content" m]]
          smallMsg = [c | m <- req2Msgs, get "tool_call_id" m == Just (PStr "call_small_1"), Just (PStr c) <- [get "content" m]]
      case bigMsg of
        [txtBig] -> do
          T.isInfixOf "[stored:stored:call_big_1" txtBig `shouldBe` True
          T.isInfixOf "secret_target" txtBig `shouldBe` False
        other -> expectationFailure ("expected 1 big tool message, got: " <> show other)
      smallMsg `shouldBe` ["short ok"]
      -- Request 3 sees grep match at line 350 from read_stored
      let req3Msgs = reqMessages (reqs1 !! 2)
          rsMsg = [c | m <- req3Msgs, get "tool_call_id" m == Just (PStr "call_rs_1"), Just (PStr c) <- [get "content" m]]
      case rsMsg of
        [txtRs] -> T.isInfixOf "L350: theorem secret_target : 2 + 2 = 4 := rfl" txtRs `shouldBe` True
        other -> expectationFailure ("expected 1 read_stored tool message, got: " <> show other)

      -- 3. CLM-with-store + cfgSpillStore=True: no spillReadStoredSchema before first CLM store item,
      --    and exactly ONE read_stored schema after CLM spills S1, plus grep_pattern support on S1.
      mirrorRef <- newIORef (Nothing :: Maybe BS.ByteString)
      let clmBigLines =
            [ if i == 120
                then "lemma clm_needle : True := trivial"
                else "clm line " <> T.pack (show i) <> " " <> T.replicate 60 "x"
            | i <- [1 :: Int .. 200]
            ]
          clmBigOut = T.intercalate "\n" clmBigLines
          clmTurn1 = chatToolResp [("clm_c1", "read_file", "{\"path\":\"Huge.lean\"}")]
          clmTurn2 = chatToolResp [("clm_c2", "read_stored", "{\"id\":\"S1\",\"from_line\":1,\"to_line\":300,\"grep_pattern\":\"clm_needle\"}")]
          clmTurn3 = chatTextResp "CLM grep done."
          setupClmWithStore ag = do
            let clmCfg = defaultClmConfig {ccBudget = 4000, ccReserve = 400, ccStore = True, ccSpill = 0.2}
                io = MirrorIO "/tmp/context.txt" (writeIORef mirrorRef . Just . TE.encodeUtf8) (readIORef mirrorRef) (\_ -> pure ())
                setup =
                  ClmSetup
                    { csConfig = clmCfg
                    , csIO = io
                    , csObserve = \_ -> pure ()
                    , csSessionId = "clm-spill-test"
                    , csLoad = pure Nothing
                    , csSave = \_ -> pure ()
                    , csStoreLoad = pure Nothing
                    , csStoreSave = \_ -> pure ()
                    , csOnSpill = \_ -> pure ()
                    , csOnArchive = \_ _ -> pure ()
                    , csRecall = Nothing
                    , csOnRecall = \_ _ -> pure ()
                    }
            setContextStrategy ag (UseClm setup)
      (resClm, reqsClm, clmArtifactsExisted) <-
        runSpillCase
          (\c -> c {cfgSpillStore = True, cfgSpillThreshold = 200})
          setupClmWithStore
          [clmTurn1, clmTurn2, clmTurn3]
          (\_ _ -> pure clmBigOut)
      case resClm of
        RunDone r -> get "final_response" r `shouldBe` Just (PStr "CLM grep done.")
        other -> expectationFailure ("expected CLM RunDone, got: " <> show other)
      clmArtifactsExisted `shouldBe` False
      length reqsClm `shouldBe` 3
      -- Before any CLM item is stored: 0 read_stored tools (lazy CLM offer preserved, spillReadStoredSchema stripped!)
      length (filter (== "read_stored") (reqToolNames (reqsClm !! 0))) `shouldBe` 0
      -- After CLM spills S1: EXACTLY 1 read_stored tool (never duplicated!)
      length (filter (== "read_stored") (reqToolNames (reqsClm !! 1))) `shouldBe` 1
      -- Tool result was spilled by CLM (S1), not SpillStore
      let clmReq2Msgs = reqMessages (reqsClm !! 1)
          clmC1Msg = [c | m <- clmReq2Msgs, get "tool_call_id" m == Just (PStr "clm_c1"), Just (PStr c) <- [get "content" m]]
      case clmC1Msg of
        [txtC1] -> do
          T.isInfixOf "[stored as S1:" txtC1 `shouldBe` True
          T.isInfixOf "[stored:stored:" txtC1 `shouldBe` False
        other -> expectationFailure ("expected 1 CLM spilled message, got: " <> show other)
      -- read_stored with grep_pattern under CLM returns the matching line
      let clmReq3Msgs = reqMessages (reqsClm !! 2)
          clmRsMsg = [c | m <- clmReq3Msgs, get "tool_call_id" m == Just (PStr "clm_c2"), Just (PStr c) <- [get "content" m]]
      case clmRsMsg of
        [txtClmRs] -> T.isInfixOf "120: lemma clm_needle : True := trivial" txtClmRs `shouldBe` True
        other -> expectationFailure ("expected 1 CLM read_stored message, got: " <> show other)

  describe "Two-stage tool calling wiring" $ do
    it "defaults cfgToolCalling to Monolithic, omits tool_calling in configToPy on default, and round-trips TwoStage via configFromPy" $ do
      cfgToolCalling defaultAgentConfig `shouldBe` Monolithic
      let defPy = configToPy defaultAgentConfig
      has "tool_calling" defPy `shouldBe` False
      cfgToolCalling (configFromPy "sk-test" defPy) `shouldBe` Monolithic

      let twoStageCfg = defaultAgentConfig {cfgToolCalling = TwoStage}
          twoStagePy = configToPy twoStageCfg
      get "tool_calling" twoStagePy `shouldBe` Just (PStr "two_stage")
      cfgToolCalling (configFromPy "sk-test" twoStagePy) `shouldBe` TwoStage

      let badPy = set "tool_calling" (PStr "bogus") defPy
      cfgToolCalling (configFromPy "sk-test" badPy) `shouldBe` Monolithic

    it "runs a full tool-call + final-answer turn through Loop.hs when cfgToolCalling = TwoStage" $ do
      let stage1Read = chatTextRespWithUsage "{\"next\": \"read_file\"}" 10 5 0.001
          stage2bArgs = chatTextRespWithUsage "{\"path\": \"A.lean\"}" 20 8 0.002
          stage1Reply = chatTextRespWithUsage "{\"next\": \"reply\"}" 15 5 0.001
          stage2aProse = chatTextRespWithUsage "A.lean defines theorem foo." 25 12 0.003
          schemaNameOf hr =
            case hrBody hr >>= get "response_format" >>= get "json_schema" >>= get "name" of
              Just (PStr nm) -> Just nm
              _ -> Nothing
      (res, invoked, doneEvs, reqs, ag) <-
        runHygieneCase
          (\c -> c {cfgToolCalling = TwoStage})
          (\_ -> pure ())
          [stage1Read, stage2bArgs, stage1Reply, stage2aProse]
          (\name args -> pure (name <> ":" <> dumpsAscii args))
      case res of
        RunDone r -> do
          get "completed" r `shouldBe` Just (PBool True)
          get "final_response" r `shouldBe` Just (PStr "A.lean defines theorem foo.")
          get "api_calls" r `shouldBe` Just (PInt 2)
        other -> expectationFailure ("expected RunDone, got: " <> show other)
      invoked `shouldBe` [("read_file", PDict [("path", PStr "A.lean")])]
      length doneEvs `shouldBe` 1
      map schemaNameOf reqs
        `shouldBe` [Just "next_action", Just "tool_args_read_file", Just "next_action", Nothing]
      (mCost, _, _) <- agentSessionCost ag
      case mCost of
        Just totalDollars -> abs (totalDollars - 0.007) `shouldSatisfy` (< 1e-9)
        Nothing -> expectationFailure "expected summed session cost across two-stage turns"

    it "tags Stage 1 next_action cost ledger rows with substage=true while leaving Stage 2 and monolithic cost rows unchanged" $
      withSystemTempDirectory "fisher-uihooks-twostage" $ \tmp -> do
        let dbPath = tmp </> "state.db"
            stepsPath = tmp </> "steps.jsonl"
            runsPath = tmp </> "runs.db"
        lg <- openLedger dbPath "ts-session"
        rl <- openRunlog runsPath >>= either (fail . T.unpack) pure
        startRun rl
          NewRun
            { nrId = "run-ts-1"
            , nrKind = ChatRun
            , nrParent = Nothing
            , nrProject = Nothing
            , nrProver = Nothing
            , nrBackend = Just "native"
            , nrModel = Just "local/qwen3:8b"
            , nrTier = Nothing
            , nrWorkflow = Nothing
            , nrArgv = []
            , nrStartedAt = 100
            , nrRawDir = Nothing
            , nrCapture = Full
            }
        hooks <- newUiHooks (Just lg) stepsPath (\_ p -> pure (T.unpack p)) (Just (rl, "run-ts-1", 100))
        let mkResp dollars inp outp =
              HttpResp 200 [] $
                TE.encodeUtf8 $
                  dumpsAscii $
                    PDict
                      [ ( "usage"
                        , PDict
                            [ ("cost", PFloat dollars)
                            , ("prompt_tokens", PInt inp)
                            , ("completion_tokens", PInt outp) ] ) ]
        respsRef <- newIORef [mkResp 0.01 100 10, mkResp 0.02 200 20, mkResp 0.03 300 30]
        let baseTr =
              Transport
                { tRequest = \_ _ ->
                    atomicModifyIORef' respsRef (\case (x : xs) -> (xs, Right x); [] -> ([], Left ConnectionError))
                , tStream = \_ _ _ -> pure (Left ConnectionError)
                }
            tr = uiTransport hooks baseTr
            stage1Body =
              PDict
                [ ("model", PStr "local/qwen3:8b")
                , ( "response_format"
                  , PDict
                      [ ("type", PStr "json_schema")
                      , ("json_schema", PDict [("name", PStr "next_action"), ("strict", PBool True), ("schema", PDict [])]) ] ) ]
            stage2bBody =
              PDict
                [ ("model", PStr "local/qwen3:8b")
                , ( "response_format"
                  , PDict
                      [ ("type", PStr "json_schema")
                      , ("json_schema", PDict [("name", PStr "tool_args_read_file"), ("strict", PBool False), ("schema", PDict [])]) ] ) ]
            monolithicBody = PDict [("model", PStr "local/qwen3:8b")]
            mkReq body = HttpReq "POST" "http://127.0.0.1:8080/v1/chat/completions" [] (Just body) False
        _ <- tRequest tr (mkReq stage1Body) chatTimeouts
        _ <- tRequest tr (mkReq stage2bBody) chatTimeouts
        _ <- tRequest tr (mkReq monolithicBody) chatTimeouts
        uiEnd hooks "completed"
        uiClose hooks

        c <- open dbPath
        rows <- query c "SELECT kind, data FROM ui_events WHERE session_id = ? AND kind = 'cost' ORDER BY seq" (Only ("ts-session" :: Text)) :: IO [(Text, Text)]
        close c
        let decoded = [fromJust (A.decodeStrict (TE.encodeUtf8 d)) | (_, d) <- rows]
        decoded
          `shouldBe`
            [ A.object [("dollars", A.toJSON (0.01 :: Double)), ("input", A.toJSON (100 :: Int)), ("output", A.toJSON (10 :: Int)), ("substage", A.Bool True)]
            , A.object [("dollars", A.toJSON (0.02 :: Double)), ("input", A.toJSON (200 :: Int)), ("output", A.toJSON (20 :: Int))]
            , A.object [("dollars", A.toJSON (0.03 :: Double)), ("input", A.toJSON (300 :: Int)), ("output", A.toJSON (30 :: Int))]
            ]

        -- Runlog totals still include Stage 1 dollars and tokens
        rl2 <- openRunlog runsPath >>= either (fail . T.unpack) pure
        mRun <- getRun rl2 "run-ts-1"
        closeRunlog rl2
        case mRun of
          Just rr -> do
            case rrCostUsd rr of
              Just d -> abs (d - 0.06) `shouldSatisfy` (< 1e-9)
              Nothing -> expectationFailure "expected rrCostUsd to be Just 0.06"
            rrInputTokens rr `shouldBe` Just 600
            rrOutputTokens rr `shouldBe` Just 60
          Nothing -> expectationFailure "expected run-ts-1 in runs.db"
  where
    memoryDb _ = do
      (db, mdb) <- memorySessionDB
      pure (db, memorySnapshot mdb)

-- | Makes the session database for a case (given the Fisher home): the
-- database and how to read its rows back.
type DbFactory = FilePath -> IO (SessionDB, IO PyVal)

-- | Whether a case interrupts the agent (a replay cannot: interrupts are
-- not in the log).
hasInterrupts :: PyVal -> Bool
hasInterrupts c =
  maybe False truthy (get "tool_hooks" (field "scenario" c))
    || or [has "interrupt" r | t <- list "turns" c, r <- list "requests" t]

runCaseWith :: DbFactory -> Maybe ReplayLog -> PyVal -> IO ()
runCaseWith mkDb rec c = withSystemTempDirectory "fisher-loop" $ \tmp0 -> do
  tmp <- canonicalizePath tmp0
  let sc = field "scenario" c
      home = tmp </> "home"
      fisher = home </> ".fisher"
      work = tmp </> "work"
  createDirectoryIfMissing True (fisher </> "memories")
  createDirectoryIfMissing True work
  case get "memories" sc of
    Just (PDict kvs) -> forM_ kvs $ \(n, v) -> BS.writeFile (fisher </> "memories" </> T.unpack n) (TE.encodeUtf8 (pyStrOf v))
    _ -> pure ()
  case get "config" sc of
    Just (PStr y) -> BS.writeFile (fisher </> "config.yaml") (TE.encodeUtf8 y)
    _ -> pure ()
  case get "fixture_extra" sc of
    Just (PDict kvs) -> forM_ kvs $ \(n, v) -> BS.writeFile (work </> T.unpack n) (TE.encodeUtf8 (pyStrOf v))
    _ -> pure ()
  offset <- newIORef (0 :: Double)
  sleeps <- newIORef []
  uuidN <- newIORef (0 :: Int)
  outBuf <- newIORef []
  reqs <- newIORef []
  queue <- newIORef []
  events <- newIORef []
  toolsSeen <- newIORef []
  toolQueue <- newIORef []
  agentRef <- newIORef Nothing
  readHistory <- newIORef []
  let envVars =
        [("HOME", T.pack home), ("FISHER_TIMEZONE", "UTC")]
          <> [("OPENROUTER_API_KEY", "sk-or-test-1234567890") | not (maybe False truthy (get "no_aux_key" sc))]
      base = testSys home envVars (\t -> modifyIORef outBuf (<> [t]))
      clock = (clock0 +) <$> readIORef offset
      sleep d = modifyIORef sleeps (<> [d]) >> modifyIORef offset (+ d)
      sys0 =
        base
          { sysNow = clock
          , sysSleep = sleep
          , sysUuidHex = atomicModifyIORef' uuidN (\n -> (n + 1, uuidAt (n + 1))) }
      rt = Runtime clock sleep (pure 0)
      modelsAnswer = field "models_answer" (field "init" c)
      respond hr = do
        modifyIORef reqs (<> [hr])
        if hrMethod hr == "GET"
          then pure $ case modelsAnswer of
            PNull -> Left ConnectionError
            v -> Right (HttpResp 200 [] (TE.encodeUtf8 (dumpsAscii v)))
          else do
            q <- readIORef queue
            case q of
              [] -> pure (Right (HttpResp 500 [] "{\"error\": {\"message\": \"no canned answer\"}}"))
              (r : rest) -> do
                writeIORef queue rest
                case get "interrupt" r of
                  Just m -> do
                    ag <- readIORef agentRef
                    forM_ ag $ \a -> interruptAgent a (case m of PStr t | not (T.null t) -> Just t; _ -> Nothing)
                  Nothing -> pure ()
                let resp = field "response" r
                pure $
                  if maybe False truthy (get "connect_error" resp)
                    then Left ConnectionError
                    else
                      Right
                        ( HttpResp
                            (fromIntegral (int "status" resp))
                            (case field "headers" resp of PDict kvs -> [(k, pyStrOf v) | (k, v) <- kvs]; _ -> [])
                            (TE.encodeUtf8 (dumpsAscii (field "body" resp))) )
      tr0 = Transport (\hr _ -> respond hr) (\_ _ _ -> pure (Left ConnectionError))
      tr = maybe tr0 (`recordTransport` tr0) rec
      sys = maybe sys0 (`recordUuids` sys0) rec
  at <- newAgentTools fisher
  registerOfflineTools (atRegistry at) fisher
  -- todo and memory, as a process's second agent sees them
  register (atRegistry at) todoToolDef
  register (atRegistry at) memoryToolDef
  case get "custom_toolsets" sc of
    Just (PDict kvs) -> forM_ kvs $ \(n, ts) -> createCustomToolset (atRegistry at) n (Toolset "B4 loop scenarios" [t | PStr t <- asL ts] [])
    _ -> pure ()
  (defs, printed) <- getToolDefinitions (atRegistry at) (Just (scenarioToolsets sc)) Nothing
  emojis <- forM ["read_file", "write_file", "patch", "search_files", "todo", "memory"] $ \n -> (,) n <$> emojiFor (atRegistry at) n
  let hooks = case get "tool_hooks" sc of
        Just (PDict kvs) -> [(read (T.unpack k) :: Int, v) | (k, v) <- kvs]
        _ -> []
      runner0 =
        ToolRunner
          { trDefinitions = defs
          , trPrinted = printed
          , trCall = \name args task _ -> do
              modifyIORef toolsSeen (<> [PDict [("name", PStr name), ("args", args), ("task_id", PStr task)]])
              when (name == "read_file") $ do
                let path = maybe "" pyStrOf (get "path" args)
                    off = case get "offset" args of Just (PInt o) -> o; _ -> 1
                    lim = case get "limit" args of Just (PInt l) -> l; _ -> 500
                modifyIORef readHistory (\h -> if (path, off, lim) `elem` h then h else h <> [(path, off, lim)])
              q <- readIORef toolQueue
              case break (\t -> field "name" t == PStr name && field "args" t == args) q of
                (_, []) -> pure "{\"error\": \"no recorded result\"}"
                (pre, t : post) -> do
                  writeIORef toolQueue (pre <> post)
                  k <- length <$> readIORef toolsSeen
                  forM_ (lookup k hooks) $ \m -> do
                    ag <- readIORef agentRef
                    forM_ ag $ \a -> interruptAgent a (case m of PStr x | not (T.null x) -> Just x; _ -> Nothing)
                  pure (txt "result" t)
          , trEmoji = \n -> lookup n emojis
          , trReadFilesSummary = \_ -> do
              h <- readIORef readHistory
              let paths = sortOn id (foldr (\(p, _, _) acc -> if p `elem` acc then acc else p : acc) [] h)
              pure [(p, sortOn id ["lines " <> T.pack (show o) <> "-" <> T.pack (show (o + l - 1)) | (p', o, l) <- h, p' == p]) | p <- paths]
          , trCleanup = \_ -> pure ()
          , trSetInterrupt = \_ -> pure ()
          , trRequirements = withUnportedToolsets <$> checkToolsetRequirements (atRegistry at) }
      runner = maybe runner0 (`recordToolRunner` runner0) rec
  (db, snapshotDb) <- mkDb fisher
  cache <- newModelCache
  auxState <- newAuxState
  let cfgLoad = loadConfigOrdered sys
  config <- cfgLoad
  let auxEnv = AuxEnv sys rt tr cfgLoad (\_ -> pure ()) auxState
      env =
        AgentEnv
          { envSys = sys, envRuntime = rt, envTransport = tr
          , envLlm = Env (sysUuidHex sys) (\_ r -> pure ("[The " <> r <> " attached an image.]"))
          , envNowLocal = pure fixedTime, envPromptNow = pure fixedTime, envCwd = pure work
          , envChoice = \_ -> pure 0, envAnimate = False, envDb = Just db, envTools = runner
          , envAux = callLlm auxEnv, envAuxEnv = Just auxEnv
          , envMeta = MetaEnv tr clock fisher cache (\_ -> pure ())
          , envSkin = defaultSkin, envConfig = config
          , envCallbacks =
              Callbacks
                { cbThinking = Just (\t -> modifyIORef events (<> [PList [PStr "thinking", PStr t]]))
                , cbToolProgress = Just (\_ n p a -> modifyIORef events (<> [PList [PStr "progress", PStr n, fromMaybe PNull p, a]]))
                , cbStep = Nothing, cbToolDone = Nothing }
          , envWarn = \_ -> pure ()
          , envPromptHook = maybe pure recordPromptHook rec
          , envWriteFiles = True, envLocalTool = maybe (\_ _ act -> act) recordLocalTool rec, envInbox = pure [] }
      cfg = scenarioConfig sc ""
      mask t = T.replace (T.pack fisher) "<FISHER_HOME>" (T.replace (T.pack work) "<WORK>" t)
      takeOut = do
        o <- T.concat <$> readIORef outBuf
        writeIORef outBuf []
        pure (mask o)
      takeReqs = do
        r <- readIORef reqs
        writeIORef reqs []
        pure (PList (map reqVal r))
  agent <- newAgent cfg env
  forM_ rec $ \l -> snapshotEnv sys >>= logAgent l cfg runner
  writeIORef agentRef (Just agent)
  case get "title" sc of
    Just (PStr t) -> dbSetSessionTitle db "20261002_045007_abc123" t
    _ -> pure ()
  let ini = field "init" c
  initOut <- takeOut
  dropUnorderedLines (normalizeOut initOut) `shouldBe` dropUnorderedLines (normalizeOut (txt "stdout" ini))
  initReqs <- takeReqs
  shouldMatch "init requests" initReqs (PList (map goldenReq (list "requests" ini)))
  forM_ (zip [1 :: Int ..] (list "turns" c)) $ \(ti, turn) -> do
    writeIORef queue (list "requests" turn)
    writeIORef toolQueue (list "tools" turn)
    writeIORef toolsSeen []
    writeIORef events []
    writeIORef sleeps []
    let ri = (runInput (txt "user" turn)) {riHistory = list "history" turn, riTaskId = Just "20261002_045007_abc123"}
    forM_ rec (`logTurn` ri)
    res <- runConversation agent ri
    forM_ rec (`logOutcome` res)
    let label s' = "turn " <> show ti <> " " <> s'
    o <- takeOut
    rs <- takeReqs
    shouldMatch (label "stdout") (PList (map PStr (T.splitOn "\n" (normalizeOut o)))) (PList (map PStr (T.splitOn "\n" (normalizeOut (txt "stdout" turn)))))
    shouldMatch (label "requests") rs (PList (map goldenReq (list "requests" turn)))
    sl <- readIORef sleeps
    (label "sleeps", PList (map PFloat sl)) `shouldBe` (label "sleeps", PList [PFloat (num d) | PList [_, d] <- list "sleeps" turn])
    ev <- readIORef events
    shouldMatch (label "events") (PList ev) (field "events" turn)
    ts <- readIORef toolsSeen
    shouldMatch (label "tools") (PList (sortOn dumpsAscii ts)) (PList $ sortOn dumpsAscii [PDict [("name", field "name" t), ("args", field "args" t), ("task_id", field "task_id" t)] | t <- list "tools" turn])
    case res of
      RunDone r -> shouldMatch (label "result") r (field "result" turn)
      RunRaised cls m -> (label "raises", PDict [("type", PStr cls), ("message", PStr m)]) `shouldBe` (label "raises", field "raises" turn)
    snap <- snapshotDb
    shouldMatch (label "db") snap (field "db" turn)
    sid <- agentSessionId agent
    (label "session id", PStr sid) `shouldBe` (label "session id", field "session_id_after" turn)
    let logPath = fisher </> "sessions" </> "session_20261002_045007_abc123.json"
    exists <- doesFileExist logPath
    logV <- if exists then either (const PNull) id . loads <$> BS.readFile logPath else pure PNull
    shouldMatch (label "log") logV (field "log" turn)
    when (has "memories" turn) $ do
      let memDir = fisher </> "memories"
      names <- sortOn id . filter (".md" `T.isSuffixOf`) . map T.pack <$> listDirectory memDir
      files <- forM names $ \n -> (,) n . PStr . TE.decodeUtf8 <$> BS.readFile (memDir </> T.unpack n)
      shouldMatch (label "memories") (PDict files) (field "memories" turn)
  where
    num = \case
      PFloat d -> d
      PInt n -> fromIntegral n
      _ -> 0
    asL = \case
      PList xs -> xs
      _ -> []

chatTextResp :: Text -> PyVal
chatTextResp content =
  PDict
    [ ("id", PStr "chatcmpl-test")
    , ("object", PStr "chat.completion")
    , ( "choices"
      , PList
          [ PDict
              [ ("index", PInt 0)
              , ("finish_reason", PStr "stop")
              , ("message", PDict [("role", PStr "assistant"), ("content", PStr content)]) ] ] ) ]

chatTextRespWithUsage :: Text -> Integer -> Integer -> Double -> PyVal
chatTextRespWithUsage content promptToks completionToks costUsd =
  PDict
    [ ("id", PStr "chatcmpl-test")
    , ("object", PStr "chat.completion")
    , ( "choices"
      , PList
          [ PDict
              [ ("index", PInt 0)
              , ("finish_reason", PStr "stop")
              , ("message", PDict [("role", PStr "assistant"), ("content", PStr content)]) ] ] )
    , ( "usage"
      , PDict
          [ ("prompt_tokens", PInt promptToks)
          , ("completion_tokens", PInt completionToks)
          , ("total_tokens", PInt (promptToks + completionToks))
          , ("cost", PFloat costUsd) ] ) ]

chatToolResp :: [(Text, Text, Text)] -> PyVal
chatToolResp calls =
  PDict
    [ ("id", PStr "chatcmpl-test")
    , ("object", PStr "chat.completion")
    , ( "choices"
      , PList
          [ PDict
              [ ("index", PInt 0)
              , ("finish_reason", PStr "tool_calls")
              , ( "message"
                , PDict
                    [ ("role", PStr "assistant")
                    , ("content", PNull)
                    , ( "tool_calls"
                      , PList
                          [ PDict
                              [ ("id", PStr cid)
                              , ("type", PStr "function")
                              , ("function", PDict [("name", PStr nm), ("arguments", PStr argsJson)]) ]
                          | (cid, nm, argsJson) <- calls ] ) ] ) ] ] ) ]

reqMessages :: HttpReq -> [PyVal]
reqMessages hr = case hrBody hr >>= get "messages" of
  Just (PList ms) -> ms
  _ -> []

runHygieneCase ::
  (AgentConfig -> AgentConfig) ->
  (Agent -> IO ()) ->
  [PyVal] ->
  (Text -> PyVal -> IO Text) ->
  IO (AgentResult, [(Text, PyVal)], [(Text, Text, Either Text Text)], [HttpReq], Agent)
runHygieneCase modCfg setupAgent responses toolFn = do
  (runs, ag) <- runHygieneConversations modCfg setupAgent [responses] toolFn
  case runs of
    [(res, inv, evs, rs)] -> pure (res, inv, evs, rs, ag)
    _ -> error "runHygieneCase: expected exactly one conversation result"

runHygieneConversations ::
  (AgentConfig -> AgentConfig) ->
  (Agent -> IO ()) ->
  [[PyVal]] ->
  (Text -> PyVal -> IO Text) ->
  IO ([(AgentResult, [(Text, PyVal)], [(Text, Text, Either Text Text)], [HttpReq])], Agent)
runHygieneConversations modCfg setupAgent convBatches toolFn = withSystemTempDirectory "fisher-hygiene-loop" $ \tmp0 -> do
  tmp <- canonicalizePath tmp0
  let home = tmp </> "home"
      fisher = home </> ".fisher"
      work = tmp </> "work"
  createDirectoryIfMissing True fisher
  createDirectoryIfMissing True work
  uuidN <- newIORef (0 :: Int)
  reqs <- newIORef []
  queue <- newIORef []
  invoked <- newIORef []
  doneEvs <- newIORef []
  let sys0 = testSys home [("HOME", T.pack home), ("FISHER_TIMEZONE", "UTC")] (\_ -> pure ())
      sys = sys0 {sysNow = pure clock0, sysSleep = \_ -> pure (), sysUuidHex = atomicModifyIORef' uuidN (\n -> (n + 1, uuidAt (n + 1)))}
      rt = Runtime (pure clock0) (\_ -> pure ()) (pure 0)
      respond hr =
        if hrMethod hr == "GET"
          then pure (Right (HttpResp 200 [] "{\"data\":[]}"))
          else do
            modifyIORef reqs (<> [hr])
            q <- readIORef queue
            case q of
              [] -> pure (Right (HttpResp 500 [] "{\"error\":{\"message\":\"no canned response\"}}"))
              (r : rest) -> do
                writeIORef queue rest
                pure (Right (HttpResp 200 [] (TE.encodeUtf8 (dumpsAscii r))))
      tr = Transport (\hr _ -> respond hr) (\_ _ _ -> pure (Left ConnectionError))
      mkDef nm =
        PDict
          [ ("type", PStr "function")
          , ( "function"
            , PDict
                [ ("name", PStr nm)
                , ("description", PStr ("test " <> nm))
                , ("parameters", PDict [("type", PStr "object"), ("properties", PDict [])]) ] ) ]
      runner =
        ToolRunner
          { trDefinitions = [mkDef "read_file", mkDef "write_file"]
          , trPrinted = []
          , trCall = \nm args _ _ -> do
              atomicModifyIORef' invoked (\xs -> (xs <> [(nm, args)], ()))
              toolFn nm args
          , trEmoji = const Nothing
          , trReadFilesSummary = \_ -> pure []
          , trCleanup = \_ -> pure ()
          , trSetInterrupt = \_ -> pure ()
          , trRequirements = pure [] }
  cache <- newModelCache
  let env =
        AgentEnv
          { envSys = sys
          , envRuntime = rt
          , envTransport = tr
          , envLlm = Env (sysUuidHex sys) (\_ _ -> pure "")
          , envNowLocal = pure fixedTime
          , envPromptNow = pure fixedTime
          , envCwd = pure work
          , envChoice = \_ -> pure 0
          , envAnimate = False
          , envDb = Nothing
          , envTools = runner
          , envAux = \_ -> pure (Left (AuxNoProvider ""))
          , envAuxEnv = Nothing
          , envMeta = MetaEnv tr (pure clock0) fisher cache (\_ -> pure ())
          , envSkin = defaultSkin
          , envConfig = PDict []
          , envCallbacks =
              noCallbacks
                { cbToolDone = Just (\_ cid nm _ res -> atomicModifyIORef' doneEvs (\xs -> (xs <> [(nm, cid, res)], ()))) }
          , envWarn = \_ -> pure ()
          , envPromptHook = pure
          , envWriteFiles = False
          , envLocalTool = \_ _ act -> act
          , envInbox = pure [] }
      cfg =
        modCfg
          defaultAgentConfig
            { cfgModel = "test/model"
            , cfgApiKey = "sk-test-1234567890"
            , cfgBaseUrl = "http://127.0.0.1:8080/v1"
            , cfgProvider = "custom"
            , cfgToolDelay = 0
            , cfgQuiet = True
            , cfgSkipContextFiles = True
            , cfgSkipMemory = True
            , cfgSessionId = Just "hygiene-test-session" }
  ag <- newAgent cfg env
  setupAgent ag
  runs <- forM convBatches $ \responses -> do
    writeIORef queue responses
    writeIORef invoked []
    writeIORef doneEvs []
    writeIORef reqs []
    res <- runConversation ag (runInput "Solve the test task.")
    inv <- readIORef invoked
    evs <- readIORef doneEvs
    rs <- readIORef reqs
    pure (res, inv, evs, rs)
  pure (runs, ag)

runSpillCase ::
  (AgentConfig -> AgentConfig) ->
  (Agent -> IO ()) ->
  [PyVal] ->
  (Text -> PyVal -> IO Text) ->
  IO (AgentResult, [HttpReq], Bool)
runSpillCase modCfg setupAgent responses toolFn = withSystemTempDirectory "fisher-spill-loop" $ \tmp0 -> do
  tmp <- canonicalizePath tmp0
  let home = tmp </> "home"
      fisher = home </> ".fisher"
      work = tmp </> "work"
  createDirectoryIfMissing True fisher
  createDirectoryIfMissing True work
  uuidN <- newIORef (0 :: Int)
  reqs <- newIORef []
  queue <- newIORef responses
  let sys0 = testSys home [("HOME", T.pack home), ("FISHER_TIMEZONE", "UTC")] (\_ -> pure ())
      sys = sys0 {sysNow = pure clock0, sysSleep = \_ -> pure (), sysUuidHex = atomicModifyIORef' uuidN (\n -> (n + 1, uuidAt (n + 1)))}
      rt = Runtime (pure clock0) (\_ -> pure ()) (pure 0)
      respond hr =
        if hrMethod hr == "GET"
          then pure (Right (HttpResp 200 [] "{\"data\":[]}"))
          else do
            modifyIORef reqs (<> [hr])
            q <- readIORef queue
            case q of
              [] -> pure (Right (HttpResp 500 [] "{\"error\":{\"message\":\"no canned response\"}}"))
              (r : rest) -> do
                writeIORef queue rest
                pure (Right (HttpResp 200 [] (TE.encodeUtf8 (dumpsAscii r))))
      tr = Transport (\hr _ -> respond hr) (\_ _ _ -> pure (Left ConnectionError))
      mkDef nm =
        PDict
          [ ("type", PStr "function")
          , ( "function"
            , PDict
                [ ("name", PStr nm)
                , ("description", PStr ("test " <> nm))
                , ("parameters", PDict [("type", PStr "object"), ("properties", PDict [])]) ] ) ]
      runner =
        ToolRunner
          { trDefinitions = [mkDef "read_file", mkDef "write_file"]
          , trPrinted = []
          , trCall = \nm args _ _ -> toolFn nm args
          , trEmoji = const Nothing
          , trReadFilesSummary = \_ -> pure []
          , trCleanup = \_ -> pure ()
          , trSetInterrupt = \_ -> pure ()
          , trRequirements = pure [] }
  cache <- newModelCache
  let env =
        AgentEnv
          { envSys = sys
          , envRuntime = rt
          , envTransport = tr
          , envLlm = Env (sysUuidHex sys) (\_ _ -> pure "")
          , envNowLocal = pure fixedTime
          , envPromptNow = pure fixedTime
          , envCwd = pure work
          , envChoice = \_ -> pure 0
          , envAnimate = False
          , envDb = Nothing
          , envTools = runner
          , envAux = \_ -> pure (Left (AuxNoProvider ""))
          , envAuxEnv = Nothing
          , envMeta = MetaEnv tr (pure clock0) fisher cache (\_ -> pure ())
          , envSkin = defaultSkin
          , envConfig = PDict []
          , envCallbacks = noCallbacks
          , envWarn = \_ -> pure ()
          , envPromptHook = pure
          , envWriteFiles = False
          , envLocalTool = \_ _ act -> act
          , envInbox = pure [] }
      cfg =
        modCfg
          defaultAgentConfig
            { cfgModel = "test/model"
            , cfgApiKey = "sk-test-1234567890"
            , cfgBaseUrl = "http://127.0.0.1:8080/v1"
            , cfgProvider = "custom"
            , cfgToolDelay = 0
            , cfgQuiet = True
            , cfgSkipContextFiles = True
            , cfgSkipMemory = True
            , cfgSessionId = Just "spill-test-session" }
  ag <- newAgent cfg env
  setupAgent ag
  res <- runConversation ag (runInput "Solve the spill test task.")
  rs <- readIORef reqs
  artExists <- doesPathExist (fisher </> "fisher" </> "artifacts")
  pure (res, rs, artExists)
