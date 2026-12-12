-- | OpenAI-compatible @\/v1\/embeddings@ HTTP client backed by
-- 'Fisher.LLM.Http.Transport' and 'Fisher.EmbedCache.EmbedCache'.
module Fisher.LLM.Embed
  ( EmbedConfig (..)
  , defaultEmbedConfig
  , parseEmbedConfig
  , modelSlug
  , formatBehaviorInput
  , BehaviorEncoder (..)
  , embedBatch
  ) where

import Control.Monad (forM)
import Data.Aeson (FromJSON (..), Value (..), (.:))
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isDigit)
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Ord (comparing)
import Data.Scientific (toBoundedInteger, toRealFloat)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Vector.Unboxed as U

import Fisher.Config (getPath)
import Fisher.EmbedCache (EmbedCache, lookupBatch, storeBatch)
import Fisher.LLM.Errors (errorText)
import Fisher.LLM.Http (HttpResp (..), Timeouts (..), Transport (..))
import Fisher.LLM.Types (HttpReq (..))
import Fisher.Py.Value (PyVal (..))
import Fisher.Role.Subspace (Vec, normalizeVec)

-- | Configuration for the embedding endpoint under @fisher.drift.embedding@.
data EmbedConfig = EmbedConfig
  { ecUrl :: Text
  , ecModel :: Text
  , ecApiKeyEnv :: Maybe Text
  , ecTimeoutS :: Double
  , ecBatchSize :: Int
  }
  deriving (Eq, Show)

-- | Default embedding configuration (empty URL, BGE-small model, 30s timeout, batch size 32).
defaultEmbedConfig :: EmbedConfig
defaultEmbedConfig =
  EmbedConfig
    { ecUrl = ""
    , ecModel = "BAAI/bge-small-en-v1.5"
    , ecApiKeyEnv = Nothing
    , ecTimeoutS = 30.0
    , ecBatchSize = 32
    }

-- | Read @fisher.drift.embedding@ from a parsed config 'Value', falling back to
-- 'defaultEmbedConfig' for missing or invalid fields.
parseEmbedConfig :: Value -> EmbedConfig
parseEmbedConfig cfg =
  let sub = getPath ["fisher", "drift", "embedding"] cfg
      field k = sub >>= getPath [k]
      url = case field "url" of
        Just (String s) -> T.strip s
        _ -> ecUrl defaultEmbedConfig
      model = case field "model" of
        Just (String s) | let s' = T.strip s, not (T.null s') -> s'
        _ -> ecModel defaultEmbedConfig
      apiKeyEnv = case field "api_key_env" of
        Just (String s) | let s' = T.strip s, not (T.null s') -> Just s'
        _ -> Nothing
      timeoutS = case field "timeout_s" of
        Just (Number n) ->
          let d = toRealFloat n :: Double
           in if d > 0 && not (isNaN d) && not (isInfinite d)
                then d
                else ecTimeoutS defaultEmbedConfig
        _ -> ecTimeoutS defaultEmbedConfig
      batchSize = case field "batch_size" of
        Just (Number n) -> case toBoundedInteger n of
          Just b | b > 0 -> b
          _ -> ecBatchSize defaultEmbedConfig
        _ -> ecBatchSize defaultEmbedConfig
   in EmbedConfig
        { ecUrl = url
        , ecModel = model
        , ecApiKeyEnv = apiKeyEnv
        , ecTimeoutS = timeoutS
        , ecBatchSize = batchSize
        }

-- | Produce a filesystem-safe slug for @$FISHER_HOME\/fisher\/role-bases\/<slug>.json@.
modelSlug :: Text -> Text
modelSlug raw =
  let lowered = T.toLower (T.strip raw)
      mapped = T.map (\c -> if isAsciiLower c || isDigit c || c == '.' || c == '_' || c == '-' then c else '-') lowered
      collapsed = collapseDashes (T.replace ".." "-" mapped)
      trimmed = T.dropWhile isEdge . T.dropWhileEnd isEdge $ collapsed
   in if T.null trimmed then "model" else trimmed
  where
    isEdge c = c == '-' || c == '.'
    collapseDashes = T.intercalate "-" . filter (not . T.null) . T.splitOn "-"

-- | Role-free deterministic turn formatter matching ATC Eq. 1.
-- Omits blank @CONTEXT:@ and @HISTORY:@ sections and caps sections at
-- 400 / 400 / 2000 characters.
formatBehaviorInput :: Text -> Text -> Text -> Text
formatBehaviorInput ctx hist out =
  T.intercalate "\n" $
    ["CONTEXT: " <> T.take 400 ctx' | let ctx' = T.strip ctx, not (T.null ctx')]
      <> ["HISTORY: " <> T.take 400 hist' | let hist' = T.strip hist, not (T.null hist')]
      <> ["OUTPUT: " <> T.take 2000 (T.strip out)]

-- | Encoder used by drift scoring and role-basis construction.
data BehaviorEncoder
  = NoEncoder
  | HttpEncoder EmbedConfig Transport (Maybe EmbedCache) (Text -> IO (Maybe Text))

data EmbedItem = EmbedItem
  { eiIndex :: !Int
  , eiEmbedding :: !(U.Vector Double)
  }

instance FromJSON EmbedItem where
  parseJSON = A.withObject "EmbedItem" $ \o -> do
    idx <- o .: "index"
    emb <- o .: "embedding"
    pure (EmbedItem idx (U.fromList emb))

newtype EmbedResp = EmbedResp [EmbedItem]

instance FromJSON EmbedResp where
  parseJSON = A.withObject "EmbedResp" $ \o ->
    EmbedResp <$> o .: "data"

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs =
  let (a, b) = splitAt n xs
   in a : chunksOf n b

ordNub :: Ord a => [a] -> [a]
ordNub = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | Embed a batch of texts in input order. Returns @Right Nothing@ for
-- 'NoEncoder', @Right (Just vecs)@ with L2-normalized vectors for 'HttpEncoder',
-- or @Left err@ on configuration, HTTP, JSON, count, index, or dimension error.
embedBatch :: BehaviorEncoder -> [Text] -> IO (Either Text (Maybe [Vec]))
embedBatch NoEncoder _ = pure (Right Nothing)
embedBatch (HttpEncoder cfg _ _ _) _
  | T.null (T.strip (ecUrl cfg)) = pure (Left "embedding URL is empty")
  | ecBatchSize cfg <= 0 = pure (Left "embedding batch_size must be positive")
embedBatch (HttpEncoder _ _ _ _) [] = pure (Right (Just []))
embedBatch (HttpEncoder cfg tr mCache lookupEnvFn) texts = do
  cached <- case mCache of
    Nothing -> pure Map.empty
    Just cache -> lookupBatch cache (ecModel cfg) texts
  let misses = ordNub [t | t <- texts, not (Map.member t cached)]
      cachedDim = fmap U.length (listToMaybe (Map.elems cached))
  if null misses
    then pure (assemble cached)
    else do
      mKey <- lookupBearerKey cfg lookupEnvFn
      fetchResult <- fetchChunks cfg tr mCache mKey cached cachedDim (chunksOf (ecBatchSize cfg) misses)
      pure (either Left assemble fetchResult)
  where
    assemble vecMap =
      case forM texts (\t -> maybe (Left ("missing embedding for input text")) Right (Map.lookup t vecMap)) of
        Left err -> Left err
        Right vecs -> Right (Just vecs)

lookupBearerKey :: EmbedConfig -> (Text -> IO (Maybe Text)) -> IO (Maybe Text)
lookupBearerKey cfg lookupEnvFn = case ecApiKeyEnv cfg of
  Just var | let var' = T.strip var, not (T.null var') -> do
    mv <- lookupEnvFn var'
    pure $ case mv of
      Just k | let k' = T.strip k, not (T.null k') -> Just k'
      _ -> Nothing
  _ -> pure Nothing

fetchChunks ::
  EmbedConfig ->
  Transport ->
  Maybe EmbedCache ->
  Maybe Text ->
  Map Text Vec ->
  Maybe Int ->
  [[Text]] ->
  IO (Either Text (Map Text Vec))
fetchChunks _ _ _ _ acc _ [] = pure (Right acc)
fetchChunks cfg tr mCache mKey acc expectedDim (chunk : rest) = do
  let headers =
        [("Content-Type", "application/json")]
          <> [("Authorization", "Bearer " <> k) | Just k <- [mKey]]
      body =
        PDict
          [ ("model", PStr (ecModel cfg))
          , ("input", PList (map PStr chunk))
          ]
      req =
        HttpReq
          { hrMethod = "POST"
          , hrUrl = T.strip (ecUrl cfg)
          , hrHeaders = headers
          , hrBody = Just body
          , hrStream = False
          }
      toS = ecTimeoutS cfg
      timeouts = Timeouts (min 10.0 toS) toS
  respE <- tRequest tr req timeouts
  case respE of
    Left llmErr -> pure (Left (errorText llmErr))
    Right resp
      | rStatus resp < 200 || rStatus resp >= 300 ->
          pure
            ( Left
                ( "embedding HTTP "
                    <> T.pack (show (rStatus resp))
                    <> ": "
                    <> T.take 300 (TE.decodeUtf8With TEE.lenientDecode (rBody resp))
                )
            )
      | otherwise -> case validateChunk expectedDim chunk (rBody resp) of
          Left err -> pure (Left err)
          Right (dim, normVecs) -> do
            let pairs = zip chunk normVecs
            case mCache of
              Just cache -> storeBatch cache (ecModel cfg) pairs
              Nothing -> pure ()
            let acc' = Map.union acc (Map.fromList pairs)
            fetchChunks cfg tr mCache mKey acc' (Just dim) rest

validateChunk :: Maybe Int -> [Text] -> BS.ByteString -> Either Text (Int, [Vec])
validateChunk expectedDim chunk rawBody = do
  EmbedResp items <- case A.eitherDecodeStrict' rawBody of
    Left err -> Left ("embedding JSON parse error: " <> T.pack err)
    Right r -> Right r
  let expectedCount = length chunk
  if length items /= expectedCount
    then
      Left
        ( "embedding count mismatch: expected "
            <> T.pack (show expectedCount)
            <> ", got "
            <> T.pack (show (length items))
        )
    else do
      let sorted = sortBy (comparing eiIndex) items
      if map eiIndex sorted /= [0 .. expectedCount - 1]
        then Left "embedding response indices do not match 0..n-1"
        else do
          let rawVecs = map eiEmbedding sorted
          case rawVecs of
            [] -> Left "embedding response returned no vectors"
            (v0 : _) -> do
              let d0 = U.length v0
              if d0 <= 0
                then Left "embedding vectors must have positive dimension"
                else case expectedDim of
                  Just dExp | dExp /= d0 ->
                    Left
                      ( "embedding dimension mismatch: expected "
                          <> T.pack (show dExp)
                          <> ", got "
                          <> T.pack (show d0)
                      )
                  _ ->
                    if any (\v -> U.length v /= d0) rawVecs
                      then Left "embedding dimension mismatch within batch"
                      else case mapM normalizeVec rawVecs of
                        Nothing -> Left "embedding vector has zero norm or non-finite values"
                        Just normVecs -> Right (d0, normVecs)
