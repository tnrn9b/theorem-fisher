-- | 'Fisher.Agent.Tools.Web' against @tools/web_tools.py@ with
-- firecrawl-py (@test/golden/b4/web.json@): each case's tool result, the
-- requests sent to Firecrawl, the sleeps, and the summariser calls.
module Fisher.Agent.WebSpec (spec) where

import Control.Monad (forM_)
import Data.IORef
import Data.List (sort)
import Data.Maybe (isNothing)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Hspec

import Fisher.Agent.TestUtil
import Fisher.Agent.Tools.Web
import Fisher.Agent.Types
import Fisher.LLM.Errors (LLMError (..))
import Fisher.LLM.Http (HttpResp (..), Transport (..))
import Fisher.LLM.Types (HttpReq (..))
import Fisher.Py.Value
import Fisher.Tools.Registry

-- | @{"$gen": [[text, n], ...]}@ back to the text.
expand :: PyVal -> PyVal
expand = \case
  PDict [("$gen", PList parts)] -> PStr (T.concat [T.replicate (fromIntegral n) t | PList [PStr t, PInt n] <- parts])
  PDict kvs -> PDict [(k, expand v) | (k, v) <- kvs]
  PList xs -> PList (map expand xs)
  v -> v

spec :: Spec
spec = do
  cases <- runIO (loadCases "test/golden/b4/web.json")
  describe "tools/web_tools.py" $
    forM_ cases $ \c -> it (T.unpack (txt "name" c)) $ do
      answers <- newIORef (map expand (list "answers" c))
      llmAnswers <- newIORef (list "llm_answers" c)
      reqs <- newIORef []
      sleeps <- newIORef []
      calls <- newIORef []
      let next q = atomicModifyIORef' q (\case [] -> ([], Nothing); (x : xs) -> (xs, Just x))
          respond hr = do
            modifyIORef reqs (<> [hr])
            a <- next answers
            pure $ case a of
              Nothing -> Left ConnectionError
              Just ans
                | Just (PStr _) <- get "raise" ans -> Left (ApiError (maybe "boom" pyStrOf (get "message" ans)))
                | otherwise ->
                    let body = case get "body" ans of
                          Just (PStr b) -> b
                          _ -> dumpsAscii (field "json" ans)
                        hs = case get "headers" ans of
                          Just (PDict kvs) -> [(k, pyStrOf v) | (k, v) <- kvs]
                          _ -> [("Content-Type", "application/json")]
                     in Right (HttpResp (fromIntegral (case get "status" ans of Just (PInt s) -> s; _ -> 200)) hs (TE.encodeUtf8 body))
          tr = Transport (\hr _ -> respond hr) (\_ _ _ -> pure (Left ConnectionError))
          env0 = PDict [(k, v) | (k, v) <- case field "env" c of PDict kvs -> kvs; _ -> []]
          getEnv k = pure (case get k env0 of Just (PStr v) -> Just v; _ -> Nothing)
          aux call = do
            modifyIORef calls (<> [call])
            a <- next llmAnswers
            pure $ case a of
              Nothing -> Left (AuxFailed "no scripted answer")
              Just ans -> case get "raise" ans of
                Just (PStr "RuntimeError") -> Left (AuxNoProvider "no provider")
                Just (PStr m) -> Left (AuxFailed m)
                _ -> Right (PDict [("choices", PList [PDict [("message", PDict [("content", field "content" ans)])]])])
      env <- newWebEnv tr getEnv (\s -> modifyIORef sleeps (<> [s])) aux (pure (field "interrupted" c == PBool True))
      reg <- newRegistry
      registerWebTools reg env
      out <- dispatch reg defaultCtx (txt "tool" c) (field "args" c)
      out `shouldBe` txt "result" c
      rs <- readIORef reqs
      PList [PDict [("method", PStr (hrMethod r)), ("url", PStr (hrUrl r)), ("headers", PDict [(k, PStr v) | (k, v) <- hrHeaders r]), ("body", PStr (maybe "" dumpsAscii (hrBody r)))] | r <- rs]
        `shouldBe` PList [PDict [(k, field k r) | k <- ["method", "url", "headers", "body"]] | r <- list "requests" c]
      ss <- readIORef sleeps
      sort ss `shouldBe` sort [case v of PInt n -> fromIntegral n; PFloat d -> d; _ -> 0 | v <- list "sleeps" c]
      cs <- readIORef calls
      let shown call =
            dumpsAscii . PDict $
              [ ("task", maybe PNull PStr (axTask call))
              , ("messages", PList [PDict [("role", field "role" m), ("content", squeeze (field "content" m))] | m <- axMessages call]) ]
                <> [("model", PStr m) | Just m <- [axModel call]]
                <> [("temperature", maybe PNull PFloat (axTemperature call)), ("max_tokens", maybe PNull PInt (axMaxTokens call))]
          squeeze = \case
            PStr s | T.length s > 20000 -> PDict [("len", PInt (fromIntegral (T.length s))), ("head", PStr (T.take 400 s)), ("tail", PStr (T.takeEnd 400 s))]
            v -> v
          recorded r =
            dumpsAscii . PDict $
              [("task", field "task" r), ("messages", field "messages" r)]
                <> [("model", m) | Just m <- [get "model" r]]
                <> [("temperature", field "temperature" r), ("max_tokens", field "max_tokens" r)]
      sort (map shown cs) `shouldBe` sort (map recorded (list "llm_calls" c))
  describe "web tool registration" $
    it "matches upstream's entries" $ do
      doc <- loadDoc "test/golden/b4/web.json"
      reg <- newRegistry
      tr <- pure (Transport (\_ _ -> pure (Left ConnectionError)) (\_ _ _ -> pure (Left ConnectionError)))
      env <- newWebEnv tr (\_ -> pure Nothing) (\_ -> pure ()) (\_ -> pure (Left (AuxNoProvider ""))) (pure False)
      registerWebTools reg env
      forM_ ["web_search", "web_extract"] $ \n -> do
        Just td <- lookupTool reg n
        let e = field n (field "entries" doc)
        (n, tdSchema td, tdToolset td, tdEmoji td) `shouldBe` (n, field "schema" e, txt "toolset" e, txt "emoji" e)
        PList (map PStr (tdRequiresEnv td)) `shouldBe` field "requires_env" e
  describe "webFetch" $
    it "webFetch caches successful prompt-guided extractions for 900s, re-fetches after TTL expiry, prefers .md/llms.txt candidates, falls back to cleaned raw text on AuxNoProvider/AuxFailed, never caches HTTP errors, and registers without FIRECRAWL_API_KEY" $ do
      -- Constants
      webFetchTtlSeconds `shouldBe` 900.0
      webFetchDefaultMaxChars `shouldBe` 12000

      -- preferDocUrl candidates
      preferDocUrl "https://docs.example.com/guide"
        `shouldBe` ["https://docs.example.com/guide.md", "https://docs.example.com/guide"]
      preferDocUrl "https://docs.example.com"
        `shouldBe` ["https://docs.example.com/llms.txt", "https://docs.example.com"]
      preferDocUrl "https://docs.example.com/"
        `shouldBe` ["https://docs.example.com/llms.txt", "https://docs.example.com/"]
      preferDocUrl "https://docs.example.com/guide.md"
        `shouldBe` ["https://docs.example.com/guide.md"]
      preferDocUrl "https://docs.example.com/llms.txt"
        `shouldBe` ["https://docs.example.com/llms.txt"]
      preferDocUrl "https://docs.example.com/guide?tab=1"
        `shouldBe` ["https://docs.example.com/guide?tab=1"]

      -- Setup mock clock, transport, and aux LLM
      clockRef <- newIORef (1000.0 :: Double)
      reqUrlsRef <- newIORef ([] :: [T.Text])
      auxCountRef <- newIORef (0 :: Int)
      auxModeRef <- newIORef ("ok" :: T.Text)
      errAttemptRef <- newIORef (0 :: Int)

      let respond hr = do
            let u = hrUrl hr
            modifyIORef reqUrlsRef (<> [u])
            case u of
              "https://docs.example.com/guide.md" ->
                pure (Right (HttpResp 200 [("Content-Type", "text/markdown")] "# Guide\nRaw markdown doc body"))
              "https://html.example.com/page.md" ->
                pure (Right (HttpResp 404 [] "not found"))
              "https://html.example.com/page" ->
                pure
                  ( Right
                      ( HttpResp
                          200
                          [("Content-Type", "text/html")]
                          ( TE.encodeUtf8
                              ( "<html><head><style>body{color:red}</style><script>evil()</script></head><body>"
                                  <> "<h1>Title</h1><p>Clean &amp; useful paragraph with image data:image/png;base64,AAAA1234== "
                                  <> T.replicate 20 "extra text "
                                  <> "</p></body></html>"
                              )
                          )
                      )
                  )
              "https://err.example.com/flaky.md" ->
                pure (Right (HttpResp 500 [] "server error"))
              "https://err.example.com/flaky" -> do
                k <- atomicModifyIORef' errAttemptRef (\n -> (n + 1, n + 1))
                if k == 1
                  then pure (Right (HttpResp 500 [] "temporary failure"))
                  else pure (Right (HttpResp 200 [] "Recovered content after transient 500"))
              _ -> pure (Left ConnectionError)
          tr = Transport (\hr _ -> respond hr) (\_ _ _ -> pure (Left ConnectionError))
          aux _ = do
            k <- atomicModifyIORef' auxCountRef (\n -> (n + 1, n + 1))
            mode <- readIORef auxModeRef
            pure $ case mode of
              "ok" -> Right (PDict [("choices", PList [PDict [("message", PDict [("content", PStr ("Extracted v" <> T.pack (show k)))])]])])
              "none" -> Left (AuxNoProvider "no provider")
              _ -> Left (AuxFailed "aux timeout")
          parseJson t = case loads (TE.encodeUtf8 t) of
            Right v -> pure v
            Left err -> expectationFailure ("invalid JSON: " <> err <> " in " <> T.unpack t) >> pure PNull

      env <- newWebEnv tr (\_ -> pure Nothing) (\_ -> pure ()) aux (pure False)
      setWebClock env (readIORef clockRef)

      -- Empty url/prompt validation
      badUrl <- parseJson =<< webFetch env "   " "summarize" Nothing
      has "error" badUrl `shouldBe` True
      badPrompt <- parseJson =<< webFetch env "https://docs.example.com/guide" "" Nothing
      has "error" badPrompt `shouldBe` True

      -- 1. Cache miss at t=1000: prefers .md, calls aux, returns cached=false, extracted=true
      r1 <- parseJson =<< webFetch env "https://docs.example.com/guide" "summarize" Nothing
      get "cached" r1 `shouldBe` Just (PBool False)
      get "extracted" r1 `shouldBe` Just (PBool True)
      get "truncated" r1 `shouldBe` Just (PBool False)
      get "content" r1 `shouldBe` Just (PStr "Extracted v1")
      readIORef reqUrlsRef `shouldReturn` ["https://docs.example.com/guide.md"]
      readIORef auxCountRef `shouldReturn` 1

      -- 2. Cache hit at t=1500 (within 900s TTL): zero HTTP or aux calls!
      writeIORef clockRef 1500.0
      r2 <- parseJson =<< webFetch env "https://docs.example.com/guide" "summarize" Nothing
      get "cached" r2 `shouldBe` Just (PBool True)
      get "extracted" r2 `shouldBe` Just (PBool True)
      get "content" r2 `shouldBe` Just (PStr "Extracted v1")
      readIORef reqUrlsRef `shouldReturn` ["https://docs.example.com/guide.md"]
      readIORef auxCountRef `shouldReturn` 1

      -- 3. Cache expiry at t=1901 (> 900s TTL): re-fetches!
      writeIORef clockRef 1901.0
      r3 <- parseJson =<< webFetch env "https://docs.example.com/guide" "summarize" Nothing
      get "cached" r3 `shouldBe` Just (PBool False)
      get "content" r3 `shouldBe` Just (PStr "Extracted v2")
      readIORef reqUrlsRef `shouldReturn` ["https://docs.example.com/guide.md", "https://docs.example.com/guide.md"]
      readIORef auxCountRef `shouldReturn` 2

      -- 4. Fallback on .md 404 -> HTML cleaning + AuxNoProvider + maxChars truncation cap
      writeIORef auxModeRef "none"
      rNoProv <- parseJson =<< webFetch env "https://html.example.com/page" "extract body" (Just 70)
      get "extracted" rNoProv `shouldBe` Just (PBool False)
      get "truncated" rNoProv `shouldBe` Just (PBool True)
      get "cached" rNoProv `shouldBe` Just (PBool False)
      case get "content" rNoProv of
        Just (PStr c) -> do
          T.length c `shouldSatisfy` (<= 70)
          T.isInfixOf "evil()" c `shouldBe` False
          T.isInfixOf "AAAA1234" c `shouldBe` False
          T.isInfixOf "Title" c `shouldBe` True
        other -> expectationFailure ("expected content string, got: " <> show other)

      -- 5. Fallback on AuxFailed (different prompt -> cache miss)
      writeIORef auxModeRef "fail"
      rAuxFail <- parseJson =<< webFetch env "https://html.example.com/page" "another prompt" (Just 500)
      get "extracted" rAuxFail `shouldBe` Just (PBool False)
      get "truncated" rAuxFail `shouldBe` Just (PBool False)
      case get "content" rAuxFail of
        Just (PStr c) -> do
          T.isInfixOf "Clean & useful paragraph" c `shouldBe` True
          T.isInfixOf "evil()" c `shouldBe` False
        other -> expectationFailure ("expected content string, got: " <> show other)

      -- 6. HTTP errors are NEVER cached (retry at exact same timestamp succeeds!)
      writeIORef auxModeRef "none"
      rErr <- parseJson =<< webFetch env "https://err.example.com/flaky" "check status" Nothing
      has "error" rErr `shouldBe` True
      rRecov <- parseJson =<< webFetch env "https://err.example.com/flaky" "check status" Nothing
      has "error" rRecov `shouldBe` False
      get "cached" rRecov `shouldBe` Just (PBool False)
      get "content" rRecov `shouldBe` Just (PStr "Recovered content after transient 500")

      -- 7. Registration without FIRECRAWL_API_KEY in own "web_fetch" toolset, without mutating "web"
      reg <- newRegistry
      registerWebTools reg env
      registerWebFetchTool reg env
      Just td <- lookupTool reg "web_fetch"
      tdToolset td `shouldBe` "web_fetch"
      tdRequiresEnv td `shouldBe` []
      isNothing (tdCheck td) `shouldBe` True
      (defs, _) <- getToolDefinitions reg (Just ["web_fetch"]) Nothing
      length defs `shouldBe` 1
      resolveToolset reg "web" `shouldReturn` ["web_search"]
      dispOut <- parseJson =<< dispatch reg defaultCtx "web_fetch" (PDict [("url", PStr "https://docs.example.com/guide"), ("prompt", PStr "summarize")])
      get "cached" dispOut `shouldBe` Just (PBool True)
      get "content" dispOut `shouldBe` Just (PStr "Extracted v2")

      -- 8. Cached hits respect both smaller and larger max_chars overrides without re-fetching
      reqsBeforeCacheOverride <- readIORef reqUrlsRef
      auxBeforeCacheOverride <- readIORef auxCountRef
      rSmallHit <- parseJson =<< webFetch env "https://html.example.com/page" "extract body" (Just 35)
      get "cached" rSmallHit `shouldBe` Just (PBool True)
      get "truncated" rSmallHit `shouldBe` Just (PBool True)
      case get "content" rSmallHit of
        Just (PStr c) -> T.length c `shouldSatisfy` (<= 35)
        other -> expectationFailure ("expected content string, got: " <> show other)

      rLargeHit <- parseJson =<< webFetch env "https://html.example.com/page" "extract body" (Just 500)
      get "cached" rLargeHit `shouldBe` Just (PBool True)
      get "truncated" rLargeHit `shouldBe` Just (PBool False)
      case get "content" rLargeHit of
        Just (PStr c) -> do
          T.length c `shouldSatisfy` (> 70)
          T.isInfixOf "Clean & useful paragraph" c `shouldBe` True
        other -> expectationFailure ("expected content string, got: " <> show other)
      readIORef reqUrlsRef `shouldReturn` reqsBeforeCacheOverride
      readIORef auxCountRef `shouldReturn` auxBeforeCacheOverride

      -- 9. registerWebFetchTool rejects PNull url/prompt with validation errors and zero HTTP requests
      nullUrlOut <- parseJson =<< dispatch reg defaultCtx "web_fetch" (PDict [("url", PNull), ("prompt", PStr "summarize")])
      get "error" nullUrlOut `shouldBe` Just (PStr "URL cannot be empty")
      nullPromptOut <- parseJson =<< dispatch reg defaultCtx "web_fetch" (PDict [("url", PStr "https://docs.example.com/guide"), ("prompt", PNull)])
      get "error" nullPromptOut `shouldBe` Just (PStr "Prompt cannot be empty")
      readIORef reqUrlsRef `shouldReturn` reqsBeforeCacheOverride

      -- 10. Huge max_chars (2^64) clamps safely in Integer without overflowing Int
      hugeCapOut <- parseJson =<< dispatch reg defaultCtx "web_fetch" (PDict [("url", PStr "https://docs.example.com/guide"), ("prompt", PStr "fresh huge cap"), ("max_chars", PInt (2 ^ (64 :: Int)))])
      has "error" hugeCapOut `shouldBe` False
      get "truncated" hugeCapOut `shouldBe` Just (PBool False)
