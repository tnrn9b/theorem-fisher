module Fisher.LLM.EmbedSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector.Unboxed as U
import qualified Data.Aeson as A
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.EmbedCache (embedCachePath, lookupBatch, withEmbedCache)
import Fisher.LLM.Embed
import Fisher.LLM.Errors (LLMError (..))
import Fisher.LLM.GoldenSpec (canned)
import Fisher.LLM.Http (HttpResp (..), Transport (..))
import Fisher.LLM.Types (HttpReq (..))
import Fisher.Py.Value (PyVal (..))

failingTransport :: Transport
failingTransport =
  Transport
    { tRequest = \_ _ -> expectationFailure "Transport.tRequest should not be called" >> pure (Left ConnectionError)
    , tStream = \_ _ _ -> expectationFailure "Transport.tStream should not be called" >> pure (Left ConnectionError)
    }

mkEmbedResp :: [(Int, [Double])] -> HttpResp
mkEmbedResp items =
  HttpResp 200 [("content-type", "application/json")] $
    BL.toStrict $
      A.encode $
        object
          [ "data" .= [object ["index" .= idx, "embedding" .= vec] | (idx, vec) <- items]
          ]

approxEqVec :: U.Vector Double -> U.Vector Double -> Expectation
approxEqVec a b = do
  U.length a `shouldBe` U.length b
  let diff = U.maximum (U.map abs (U.zipWith (-) a b))
  diff `shouldSatisfy` (< 1.0e-12)

spec :: Spec
spec = do
  it "NoEncoder returns Right Nothing without touching Transport" $ do
    res <- embedBatch NoEncoder ["hello", "world"]
    res `shouldBe` Right Nothing

  it "formatBehaviorInput excludes any role header, omits blank context/history, and enforces 400/400/2000 char caps" $ do
    let onlyOut = formatBehaviorInput "" "   \n\t " "proved goal"
    onlyOut `shouldBe` "OUTPUT: proved goal"
    T.isInfixOf "ROLE:" onlyOut `shouldBe` False
    T.isInfixOf "CONTEXT:" onlyOut `shouldBe` False
    T.isInfixOf "HISTORY:" onlyOut `shouldBe` False

    let longCtx = T.replicate 500 "c"
        longHist = T.replicate 500 "h"
        longOut = T.replicate 2500 "o"
        formatted = formatBehaviorInput longCtx longHist longOut
    T.lines formatted
      `shouldBe` [ "CONTEXT: " <> T.replicate 400 "c"
                 , "HISTORY: " <> T.replicate 400 "h"
                 , "OUTPUT: " <> T.replicate 2000 "o"
                 ]

  it "parseEmbedConfig reads fisher.drift.embedding and falls back to defaultEmbedConfig" $ do
    parseEmbedConfig Null `shouldBe` defaultEmbedConfig
    let cfgVal =
          object
            [ "fisher"
                .= object
                  [ "drift"
                      .= object
                        [ "embedding"
                            .= object
                              [ "url" .= ("http://127.0.0.1:11434/v1/embeddings" :: Text)
                              , "model" .= ("nomic-embed-text" :: Text)
                              , "api_key_env" .= ("" :: Text)
                              , "timeout_s" .= (12.5 :: Double)
                              , "batch_size" .= (16 :: Int)
                              ]
                        ]
                  ]
            ]
    parseEmbedConfig cfgVal
      `shouldBe` EmbedConfig
        { ecUrl = "http://127.0.0.1:11434/v1/embeddings"
        , ecModel = "nomic-embed-text"
        , ecApiKeyEnv = Nothing
        , ecTimeoutS = 12.5
        , ecBatchSize = 16
        }
    let withKey =
          object
            [ "fisher"
                .= object
                  [ "drift"
                      .= object
                        [ "embedding"
                            .= object
                              [ "api_key_env" .= ("OPENROUTER_API_KEY" :: Text)
                              , "batch_size" .= (0 :: Int)
                              , "timeout_s" .= (-1.0 :: Double)
                              ]
                        ]
                  ]
            ]
    parseEmbedConfig withKey
      `shouldBe` defaultEmbedConfig {ecApiKeyEnv = Just "OPENROUTER_API_KEY"}

  it "modelSlug produces filesystem-safe slugs" $ do
    modelSlug "BAAI/bge-small-en-v1.5" `shouldBe` "baai-bge-small-en-v1.5"
    modelSlug "../etc/passwd" `shouldSatisfy` (\s -> not (T.null s) && not (T.isInfixOf "/" s) && not (T.isInfixOf ".." s))

  it "HttpEncoder sends OpenAI-compatible POST body, optional Bearer header, and L2-normalizes vectors" $ do
    (tr, seen) <- canned [mkEmbedResp [(0, [3.0, 4.0])]]
    let cfg =
          defaultEmbedConfig
            { ecUrl = "https://embed.example/v1/embeddings"
            , ecModel = "BAAI/bge-small-en-v1.5"
            , ecApiKeyEnv = Just "TEST_EMBED_KEY"
            }
        envLookup "TEST_EMBED_KEY" = pure (Just "secret-token")
        envLookup _ = pure Nothing
    res <- embedBatch (HttpEncoder cfg tr Nothing envLookup) ["hello"]
    reqs <- readIORef seen
    length reqs `shouldBe` 1
    let req = head reqs
    hrMethod req `shouldBe` "POST"
    hrUrl req `shouldBe` "https://embed.example/v1/embeddings"
    hrStream req `shouldBe` False
    hrHeaders req `shouldContain` [("Content-Type", "application/json")]
    hrHeaders req `shouldContain` [("Authorization", "Bearer secret-token")]
    hrBody req `shouldBe` Just (PDict [("model", PStr "BAAI/bge-small-en-v1.5"), ("input", PList [PStr "hello"])])
    case res of
      Right (Just [v]) -> approxEqVec v (U.fromList [0.6, 0.8])
      other -> expectationFailure ("unexpected result: " <> show other)

    (trNoAuth, seenNoAuth) <- canned [mkEmbedResp [(0, [0.0, 5.0])]]
    let cfgNoAuth = cfg {ecApiKeyEnv = Nothing}
    resNoAuth <- embedBatch (HttpEncoder cfgNoAuth trNoAuth Nothing (\_ -> pure (Just "ignored"))) ["hi"]
    reqsNoAuth <- readIORef seenNoAuth
    map fst (hrHeaders (head reqsNoAuth)) `shouldNotContain` ["Authorization"]
    case resNoAuth of
      Right (Just [v]) -> approxEqVec v (U.fromList [0.0, 1.0])
      other -> expectationFailure ("unexpected result: " <> show other)

  it "reorders out-of-order index entries" $ do
    (tr, _) <- canned [mkEmbedResp [(1, [0.0, 2.0]), (0, [3.0, 0.0])]]
    let cfg = defaultEmbedConfig {ecUrl = "https://embed.example/v1/embeddings"}
    res <- embedBatch (HttpEncoder cfg tr Nothing (\_ -> pure Nothing)) ["first", "second"]
    case res of
      Right (Just [v0, v1]) -> do
        approxEqVec v0 (U.fromList [1.0, 0.0])
        approxEqVec v1 (U.fromList [0.0, 1.0])
      other -> expectationFailure ("unexpected result: " <> show other)

  it "chunks requests by ecBatchSize and skips HTTP for cached texts" $
    withSystemTempDirectory "fisher-embed-test" $ \tmp ->
      withEmbedCache (embedCachePath tmp) $ \cache -> do
        (tr, seen) <-
          canned
            [ mkEmbedResp [(0, [1.0, 0.0]), (1, [0.0, 1.0])]
            , mkEmbedResp [(0, [1.0, 1.0])]
            , mkEmbedResp [(0, [2.0, 0.0]), (1, [0.0, 3.0])]
            ]
        let cfg =
              defaultEmbedConfig
                { ecUrl = "https://embed.example/v1/embeddings"
                , ecBatchSize = 2
                }
            enc = HttpEncoder cfg tr (Just cache) (\_ -> pure Nothing)

        res1 <- embedBatch enc ["a", "b", "c"]
        reqs1 <- readIORef seen
        length reqs1 `shouldBe` 2
        map hrBody reqs1
          `shouldBe` [ Just (PDict [("model", PStr (ecModel cfg)), ("input", PList [PStr "a", PStr "b"])])
                     , Just (PDict [("model", PStr (ecModel cfg)), ("input", PList [PStr "c"])])
                     ]
        case res1 of
          Right (Just vs) -> length vs `shouldBe` 3
          other -> expectationFailure ("unexpected res1: " <> show other)

        writeIORef seen []
        res2 <- embedBatch enc ["b", "d", "a", "e", "c"]
        reqs2 <- readIORef seen
        length reqs2 `shouldBe` 1
        hrBody (head reqs2)
          `shouldBe` Just (PDict [("model", PStr (ecModel cfg)), ("input", PList [PStr "d", PStr "e"])])
        case res2 of
          Right (Just [vb, vd, va, ve, vc]) -> do
            approxEqVec vb (U.fromList [0.0, 1.0])
            approxEqVec vd (U.fromList [1.0, 0.0])
            approxEqVec va (U.fromList [1.0, 0.0])
            approxEqVec ve (U.fromList [0.0, 1.0])
            approxEqVec vc (U.fromList [sqrt 0.5, sqrt 0.5])
          other -> expectationFailure ("unexpected res2: " <> show other)

  it "does not cache on HTTP or dimension error" $
    withSystemTempDirectory "fisher-embed-test" $ \tmp ->
      withEmbedCache (embedCachePath tmp) $ \cache -> do
        let cfg = defaultEmbedConfig {ecUrl = "https://embed.example/v1/embeddings"}

        (tr500, _) <- canned [HttpResp 500 [] "internal server error"]
        res500 <- embedBatch (HttpEncoder cfg tr500 (Just cache) (\_ -> pure Nothing)) ["x", "y"]
        res500 `shouldSatisfy` isLeft
        cachedAfter500 <- lookupBatch cache (ecModel cfg) ["x", "y"]
        cachedAfter500 `shouldBe` Map.empty

        (trDim, _) <- canned [mkEmbedResp [(0, [1.0, 2.0]), (1, [1.0, 2.0, 3.0])]]
        resDim <- embedBatch (HttpEncoder cfg trDim (Just cache) (\_ -> pure Nothing)) ["x", "y"]
        resDim `shouldSatisfy` isLeft
        cachedAfterDim <- lookupBatch cache (ecModel cfg) ["x", "y"]
        cachedAfterDim `shouldBe` Map.empty

        (trBadJson, _) <- canned [HttpResp 200 [] "{not json"]
        resBadJson <- embedBatch (HttpEncoder cfg trBadJson (Just cache) (\_ -> pure Nothing)) ["x"]
        resBadJson `shouldSatisfy` isLeft

        (trZero, _) <- canned [mkEmbedResp [(0, [0.0, 0.0])]]
        resZero <- embedBatch (HttpEncoder cfg trZero (Just cache) (\_ -> pure Nothing)) ["x"]
        resZero `shouldSatisfy` isLeft

        (trDupIdx, _) <- canned [mkEmbedResp [(0, [1.0, 0.0]), (0, [0.0, 1.0])]]
        resDupIdx <- embedBatch (HttpEncoder cfg trDupIdx (Just cache) (\_ -> pure Nothing)) ["x", "y"]
        resDupIdx `shouldSatisfy` isLeft

        let timeoutTr =
              Transport
                { tRequest = \_ _ -> pure (Left TimeoutError)
                , tStream = \_ _ _ -> pure (Left TimeoutError)
                }
        resTimeout <- embedBatch (HttpEncoder cfg timeoutTr (Just cache) (\_ -> pure Nothing)) ["x"]
        resTimeout `shouldSatisfy` isLeft
        cachedFinal <- lookupBatch cache (ecModel cfg) ["x", "y"]
        cachedFinal `shouldBe` Map.empty

        resEmpty <- embedBatch (HttpEncoder cfg failingTransport (Just cache) (\_ -> pure Nothing)) []
        resEmpty `shouldBe` Right (Just [])

  it "deduplicates repeated misses in a single batch and rejects cross-chunk dimension mismatches" $ do
    (trDup, seenDup) <- canned [mkEmbedResp [(0, [3.0, 4.0]), (1, [0.0, 2.0])]]
    let cfg = defaultEmbedConfig {ecUrl = "https://embed.example/v1/embeddings"}
    resDup <- embedBatch (HttpEncoder cfg trDup Nothing (\_ -> pure Nothing)) ["dup", "other", "dup"]
    reqsDup <- readIORef seenDup
    length reqsDup `shouldBe` 1
    hrBody (head reqsDup) `shouldBe` Just (PDict [("model", PStr (ecModel cfg)), ("input", PList [PStr "dup", PStr "other"])])
    case resDup of
      Right (Just [v0, v1, v2]) -> do
        approxEqVec v0 (U.fromList [0.6, 0.8])
        approxEqVec v1 (U.fromList [0.0, 1.0])
        approxEqVec v2 (U.fromList [0.6, 0.8])
      other -> expectationFailure ("unexpected resDup: " <> show other)

    (trMismatch, _) <- canned [mkEmbedResp [(0, [1.0, 0.0])], mkEmbedResp [(0, [1.0, 0.0, 0.0])]]
    resMismatch <- embedBatch (HttpEncoder (cfg {ecBatchSize = 1}) trMismatch Nothing (\_ -> pure Nothing)) ["p", "q"]
    resMismatch `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft _ = False
