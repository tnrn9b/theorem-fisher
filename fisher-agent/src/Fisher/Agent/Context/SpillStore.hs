-- | Strategy-independent @call_id@ spill store: persists oversized tool
-- results to disk (or memory-only in read-only replay mode), returns a bounded
-- preview with a @stored:<call_id>@ handle, and serves line-range slices and
-- @grep_pattern@ regex searches via 'readSpilled'.
module Fisher.Agent.Context.SpillStore
  ( SpillConfig (..)
  , defaultSpillConfig
  , SpillEntry (..)
  , SpillStore (..)
  , newSpillStore
  , spillToolResult
  , readSpilled
  , grepLines
  , spillReadStoredSchema
  ) where

import Control.Exception (IOException, SomeException, try)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (foldl')
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import Numeric (showHex)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Fisher.Atomic (atomicWriteWith)
import qualified Fisher.Py.Re as Re
import Fisher.Py.Value (PyVal (..), dumpsUnicode, get, loads, obj)

data SpillConfig = SpillConfig
  { scDir :: !FilePath
  , scWriteDisk :: !Bool
  , scThresholdChars :: !Int
  , scPreviewChars :: !Int
  , scMaxReadChars :: !Int
  }
  deriving (Eq, Show)

defaultSpillConfig :: FilePath -> Text -> SpillConfig
defaultSpillConfig fisherHome sessionId =
  SpillConfig
    { scDir = fisherHome </> "fisher" </> "artifacts" </> T.unpack (sanitizeId "session" sessionId)
    , scWriteDisk = True
    , scThresholdChars = 8000
    , scPreviewChars = 1500
    , scMaxReadChars = 12000
    }

data SpillEntry = SpillEntry
  { seCallId :: !Text
  , seToolName :: !Text
  , seCharCount :: !Int
  , seLineCount :: !Int
  , sePath :: !(Maybe FilePath)
  , seContent :: !Text
  }
  deriving (Eq, Show)

data SpillStore = SpillStore
  { spConfig :: !SpillConfig
  , spEntries :: !(IORef (M.Map Text SpillEntry))
  }

newSpillStore :: SpillConfig -> IO SpillStore
newSpillStore cfg = SpillStore cfg <$> newIORef M.empty

-- | Spill oversized tool outputs (above 'scThresholdChars'), skipping
-- @read_stored@ and @recall@ to avoid recursive spill loops.
spillToolResult :: SpillStore -> Text -> Text -> Text -> IO (Text, Maybe SpillEntry)
spillToolResult store callId toolName rawText
  | toolName == "read_stored" || toolName == "recall" = pure (rawText, Nothing)
  | T.length rawText <= scThresholdChars cfg = pure (rawText, Nothing)
  | otherwise = do
      let charCount = T.length rawText
          lineCount = length (T.lines rawText)
          safeId = sanitizeId "call" callId
          path = scDir cfg </> T.unpack safeId <> ".json"
          payload =
            obj
              [ ("call_id", PStr callId)
              , ("tool", PStr toolName)
              , ("char_count", PInt (fromIntegral charCount))
              , ("line_count", PInt (fromIntegral lineCount))
              , ("content", PStr rawText)
              ]
      writtenPath <-
        if scWriteDisk cfg
          then do
            res <-
              try @IOException $
                atomicWriteWith
                  (".spill_" <> T.unpack (T.take 24 safeId) <> "_.tmp")
                  path
                  (\h -> BS.hPut h (TE.encodeUtf8 (dumpsUnicode payload)))
            pure $ case res of
              Right () -> Just path
              Left _ -> Nothing
          else pure Nothing
      let entry =
            SpillEntry
              { seCallId = callId
              , seToolName = toolName
              , seCharCount = charCount
              , seLineCount = lineCount
              , sePath = writtenPath
              , seContent = rawText
              }
      atomicModifyIORef' (spEntries store) (\m -> (M.insert callId entry m, ()))
      let preview = previewChunk (scPreviewChars cfg) rawText
          footer =
            "[stored:stored:"
              <> callId
              <> " ("
              <> T.pack (show charCount)
              <> " chars, "
              <> T.pack (show lineCount)
              <> " lines, tool="
              <> toolName
              <> "); use read_stored(\"stored:"
              <> callId
              <> "\", from_line, to_line, grep_pattern?) to inspect]"
          shown = if T.null preview then footer else preview <> "\n\n" <> footer
      pure (shown, Just entry)
  where
    cfg = spConfig store

-- | Case-insensitive regex filter returning 1-based @(lineNum, lineText)@ pairs.
grepLines :: Text -> [Text] -> Either Text [(Int, Text)]
grepLines pat ls = case Re.compile [Re.IgnoreCase] pat of
  Left err -> Left ("Invalid grep_pattern regex: " <> T.pack err)
  Right rx -> Right [(i, l) | (i, l) <- zip [1 :: Int ..] ls, isJust (Re.search rx l)]

-- | Read a spilled entry by handle (optional @stored:@ prefix), supporting
-- line-range slices and optional @grep_pattern@ filtering.
readSpilled :: SpillStore -> Text -> Int -> Int -> Maybe Text -> IO Text
readSpilled store rawId fromLine toLine mGrep = do
  let stripped = T.strip rawId
      cid = fromMaybe stripped (T.stripPrefix "stored:" stripped)
  mContent <- loadContent store cid
  case mContent of
    Nothing -> pure ("Error: no spilled item " <> rawId <> ".")
    Just content ->
      let ls = T.lines content
          total = length ls
          maxChars = max 1 (scMaxReadChars (spConfig store))
          effGrep = case mGrep of
            Just pat | not (T.null pat) -> Just pat
            _ -> Nothing
       in pure $ case effGrep of
            Nothing -> readSlice cid ls total fromLine toLine maxChars
            Just pat -> readGrep cid ls total fromLine toLine pat maxChars

readSlice :: Text -> [Text] -> Int -> Int -> Int -> Int -> Text
readSlice cid ls total fromLine toLine maxChars
  | fromLine < 1 || toLine < fromLine = "(no lines: from_line must be at least 1 and not after to_line)"
  | total == 0 || fromLine > total = "(no lines: stored:" <> cid <> " has " <> T.pack (show total) <> " lines)"
  | otherwise =
      let to' = min toLine total
          numbered = take (to' - fromLine + 1) (drop (fromLine - 1) (zip [1 :: Int ..] ls))
          formatted = [formatLine n l | (n, l) <- numbered]
       in capLines maxChars "lines" formatted

readGrep :: Text -> [Text] -> Int -> Int -> Int -> Text -> Int -> Text
readGrep cid ls total fromLine toLine pat maxChars
  | toLine > 0 && (fromLine < 1 || fromLine > toLine) =
      "(no lines: from_line must be at least 1 and not after to_line)"
  | otherwise =
      let lo = max 1 fromLine
          hi = if toLine <= 0 then total else min toLine total
          window = if total == 0 || lo > hi then [] else take (hi - lo + 1) (drop (lo - 1) ls)
       in case grepLines pat window of
            Left err -> "Error: " <> err
            Right matches ->
              let adjusted = [(n + lo - 1, l) | (n, l) <- matches]
               in if null adjusted
                    then "(no matches for grep_pattern \"" <> pat <> "\" in stored:" <> cid <> ")"
                    else capLines maxChars "matches" [formatLine n l | (n, l) <- adjusted]

formatLine :: Int -> Text -> Text
formatLine n l = "L" <> T.pack (show n) <> ": " <> l

loadContent :: SpillStore -> Text -> IO (Maybe Text)
loadContent store cid = do
  entries <- readIORef (spEntries store)
  case M.lookup cid entries of
    Just entry -> pure (Just (seContent entry))
    Nothing
      | scWriteDisk cfg -> do
          let diskPath = scDir cfg </> T.unpack (sanitizeId "call" cid) <> ".json"
          exists <- doesFileExist diskPath
          if not exists
            then pure Nothing
            else do
              ebs <- try @SomeException (BS.readFile diskPath)
              pure $ case ebs of
                Left _ -> Nothing
                Right bs -> case loads bs of
                  Right v | Just (PStr content) <- get "content" v -> Just content
                  _ -> Nothing
      | otherwise -> pure Nothing
  where
    cfg = spConfig store

-- | Take up to @limit@ characters, breaking cleanly on a line boundary when possible.
previewChunk :: Int -> Text -> Text
previewChunk limit raw
  | limit <= 0 = ""
  | T.length raw <= limit = raw
  | otherwise =
      let prefix = T.take limit raw
          beforeNl = fst (T.breakOnEnd "\n" prefix)
       in if T.length beforeNl > 1 then T.dropEnd 1 beforeNl else prefix

-- | Fit formatted lines within @maxChars@, appending an omitted count suffix
-- when truncated. Output length is strictly bounded by @maxChars@.
capLines :: Int -> Text -> [Text] -> Text
capLines maxChars label formatted
  | totalLen <= maxChars = T.intercalate "\n" formatted
  | otherwise = go [] 0 0 formatted
  where
    total = length formatted
    totalLen = foldl' (\a l -> a + T.length l) 0 formatted + max 0 (total - 1)
    suffix k = "... (" <> T.pack (show k) <> " more " <> label <> " omitted)"
    go acc _ _ [] = T.intercalate "\n" (reverse acc)
    go acc accLen count (l : rest) =
      let sep = if count == 0 then 0 else 1
          nextLen = accLen + sep + T.length l
          remCount = total - (count + 1)
          need = nextLen + (if remCount > 0 then 1 + T.length (suffix remCount) else 0)
       in if need <= maxChars
            then go (l : acc) nextLen (count + 1) rest
            else
              if count == 0
                then
                  let suf = if remCount > 0 then "\n" <> suffix remCount else "..."
                      avail = maxChars - T.length suf
                   in if avail > 0
                        then T.take avail l <> suf
                        else T.take maxChars (if remCount > 0 then suffix total else l)
                else T.intercalate "\n" (reverse acc) <> "\n" <> suffix (total - count)

-- | Deterministic filesystem-safe identifier restricted to @[A-Za-z0-9_-]@,
-- preventing path traversal while preserving clean names for normal IDs.
sanitizeId :: Text -> Text -> Text
sanitizeId fallback raw
  | not (T.null raw) && T.length raw <= 120 && T.all isSafeChar raw = raw
  | otherwise =
      let cleaned =
            T.take 96
              . T.dropWhile (== '_')
              . T.dropWhileEnd (== '_')
              . T.map (\c -> if isSafeChar c then c else '_')
              $ raw
          hashHex = fnv1aHex (TE.encodeUtf8 raw)
       in if T.null cleaned then fallback <> "_" <> hashHex else cleaned <> "_" <> hashHex

isSafeChar :: Char -> Bool
isSafeChar c =
  (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || c == '_'
    || c == '-'

fnv1aHex :: BS.ByteString -> Text
fnv1aHex bs =
  let h = BS.foldl' (\acc b -> (acc `xor` fromIntegral b) * 1099511628211) (14695981039346656037 :: Word64) bs
   in T.justifyRight 16 '0' (T.pack (showHex h ""))

spillReadStoredSchema :: PyVal
spillReadStoredSchema =
  obj
    [ ("type", PStr "function")
    , ( "function"
      , obj
          [ ("name", PStr "read_stored")
          , ( "description"
            , PStr "Read lines or grep matching lines from a spilled tool output (e.g. stored:<call_id>). Lines are 1-based and inclusive; use grep_pattern to search across the full output." )
          , ( "parameters"
            , obj
                [ ("type", PStr "object")
                , ( "properties"
                  , obj
                      [ ("id", obj [("type", PStr "string"), ("description", PStr "The stored output handle, such as stored:<call_id>.")])
                      , ("from_line", obj [("type", PStr "integer"), ("description", PStr "First line to read, 1-based (default 1).")])
                      , ("to_line", obj [("type", PStr "integer"), ("description", PStr "Last line to read, inclusive (0 or omitted searches all lines when grep_pattern is set).")])
                      , ("grep_pattern", obj [("type", PStr "string"), ("description", PStr "Optional case-insensitive regex to filter matching lines.")]) ] )
                , ("required", PList [PStr "id"]) ] ) ] ) ]
