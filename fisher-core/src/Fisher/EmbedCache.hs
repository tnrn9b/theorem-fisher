-- | Content-addressed SQLite cache for behavior embedding vectors,
-- keyed by @(model, sha256(text))@ and stored as packed IEEE-754
-- little-endian @Double@ blobs.
module Fisher.EmbedCache
  ( EmbedCache
  , embedCachePath
  , openEmbedCache
  , closeEmbedCache
  , withEmbedCache
  , lookupBatch
  , storeBatch
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, withMVar)
import Control.Exception (SomeException, bracket, mask, onException, throwIO, try)
import Control.Monad (forM, forM_, void, when)
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as LBS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word64)
import Database.SQLite.Simple
  ( Connection
  , Only (..)
  , Query (..)
  , SQLData (..)
  , close
  , execute
  , execute_
  , open
  , query
  , query_
  )
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))

import Fisher.Role.Subspace (Vec)
import Fisher.Sha256 (sha256Hex)

-- | An open embedding cache: the SQLite connection and a lock that serializes
-- this process's access and tracks whether the connection is still open.
data EmbedCache = EmbedCache Connection (MVar Bool)

-- | @fisherHome/fisher/cache/embed.db@.
embedCachePath :: FilePath -> FilePath
embedCachePath home = home </> "fisher" </> "cache" </> "embed.db"

schemaSql :: Query
schemaSql =
  "CREATE TABLE IF NOT EXISTS embeddings (\
  \ model TEXT NOT NULL,\
  \ text_sha256 TEXT NOT NULL,\
  \ dim INTEGER NOT NULL,\
  \ vec BLOB NOT NULL,\
  \ created_at REAL NOT NULL,\
  \ PRIMARY KEY (model, text_sha256)\
  \)"

-- | Open (creating parent directories and schema) with WAL mode and a 10 s
-- busy timeout.
openEmbedCache :: FilePath -> IO EmbedCache
openEmbedCache path = do
  createDirectoryIfMissing True (takeDirectory path)
  conn <- open path
  ( do
      execute_ conn "PRAGMA busy_timeout = 10000"
      _ <- query_ conn "PRAGMA journal_mode=WAL" :: IO [Only Text]
      execute_ conn schemaSql
      EmbedCache conn <$> newMVar True
    )
    `onException` close conn

-- | Close the connection idempotently; closing twice or ignoring a close error
-- never throws.
closeEmbedCache :: EmbedCache -> IO ()
closeEmbedCache (EmbedCache conn lock) = modifyMVar_ lock $ \isOpen -> do
  when isOpen (void (try (close conn) :: IO (Either SomeException ())))
  pure False

-- | Bracket 'openEmbedCache' and 'closeEmbedCache'.
withEmbedCache :: FilePath -> (EmbedCache -> IO a) -> IO a
withEmbedCache path = bracket (openEmbedCache path) closeEmbedCache

locked :: EmbedCache -> (Connection -> IO a) -> IO a
locked (EmbedCache conn lock) k = withMVar lock $ \isOpen ->
  if isOpen
    then k conn
    else throwIO (userError "the embed cache is closed")

immediately :: Connection -> IO a -> IO a
immediately conn act = mask $ \restore -> do
  execute_ conn "BEGIN IMMEDIATE"
  r <- restore act `onException` rollback
  execute_ conn "COMMIT" `onException` rollback
  pure r
  where
    rollback = void (try (execute_ conn "ROLLBACK") :: IO (Either SomeException ()))

-- | Pack a 'Vec' as little-endian IEEE-754 Float64 bytes (8 bytes per Double).
encodeVec :: Vec -> BS.ByteString
encodeVec v =
  LBS.toStrict . B.toLazyByteString $
    U.foldr (\d acc -> B.word64LE (castDoubleToWord64 d) <> acc) mempty v

-- | Unpack little-endian IEEE-754 Float64 bytes, validating exact byte length.
decodeVec :: Int -> BS.ByteString -> Maybe Vec
decodeVec dim bs
  | dim < 0 = Nothing
  | BS.length bs /= dim * 8 = Nothing
  | otherwise =
      Just $ U.generate dim $ \i ->
        castWord64ToDouble (word64LEAt bs (i * 8))

word64LEAt :: BS.ByteString -> Int -> Word64
word64LEAt bs off =
  fromIntegral (BS.index bs off)
    .|. (fromIntegral (BS.index bs (off + 1)) `shiftL` 8)
    .|. (fromIntegral (BS.index bs (off + 2)) `shiftL` 16)
    .|. (fromIntegral (BS.index bs (off + 3)) `shiftL` 24)
    .|. (fromIntegral (BS.index bs (off + 4)) `shiftL` 32)
    .|. (fromIntegral (BS.index bs (off + 5)) `shiftL` 40)
    .|. (fromIntegral (BS.index bs (off + 6)) `shiftL` 48)
    .|. (fromIntegral (BS.index bs (off + 7)) `shiftL` 56)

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

-- | Look up cached embeddings for @(model, text)@ pairs. Returns a map from
-- matched input 'Text' to its cached 'Vec'; misses are omitted.
lookupBatch :: EmbedCache -> Text -> [Text] -> IO (Map Text Vec)
lookupBatch _ _ [] = pure Map.empty
lookupBatch cache model texts = do
  let textHashes = [(t, sha256Hex (TE.encodeUtf8 t)) | t <- texts]
      uniqueHashes = ordNub (map snd textHashes)
  byHash <- locked cache $ \conn -> do
    chunkMaps <- forM (chunksOf 200 uniqueHashes) $ \hs -> do
      let placeholders = T.intercalate "," (replicate (length hs) "?")
          sql =
            Query
              ( "SELECT text_sha256, dim, vec FROM embeddings WHERE model = ? AND text_sha256 IN ("
                  <> placeholders
                  <> ")"
              )
      rows <- query conn sql (SQLText model : map SQLText hs) :: IO [(Text, Int, BS.ByteString)]
      pure $
        Map.fromList
          [ (h, v)
          | (h, dim, blob) <- rows
          , Just v <- [decodeVec dim blob]
          ]
    pure (Map.unions chunkMaps)
  pure $
    Map.fromList
      [ (t, v)
      | (t, h) <- textHashes
      , Just v <- [Map.lookup h byHash]
      ]

-- | Store a batch of @(text, vec)@ embeddings under @model@ in a single
-- immediate SQLite transaction.
storeBatch :: EmbedCache -> Text -> [(Text, Vec)] -> IO ()
storeBatch _ _ [] = pure ()
storeBatch cache model items = do
  now <- realToFrac <$> getPOSIXTime :: IO Double
  locked cache $ \conn -> immediately conn $
    forM_ items $ \(t, v) -> do
      let h = sha256Hex (TE.encodeUtf8 t)
          dim = U.length v
          blob = encodeVec v
      execute
        conn
        "INSERT OR REPLACE INTO embeddings (model, text_sha256, dim, vec, created_at) VALUES (?, ?, ?, ?, ?)"
        (SQLText model, SQLText h, SQLInteger (fromIntegral dim), SQLBlob blob, SQLFloat now)
