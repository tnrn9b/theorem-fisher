{-# LANGUAGE MultiWayIf #-}

-- | Proof-forensics HTTP API (@/api/forensics/*@).
--
-- Caches parsed 'ForensicsGraph' instances in memory keyed by canonical
-- path so interactive subgraph slicing, pathfinding, search, and node
-- inspection remain instant even on 40k-line files.
--
-- Routes:
--
--   * @POST /api/forensics/load@ @{path}@: analyze & cache a Lean 4 file or
--     project directory, returning @{summary, overview}@.
--   * @POST /api/forensics/upload@ @{files: [{path, content}], name?}@ (or
--     single-file shorthand @{name, content}@): analyze uploaded Lean 4 file(s)
--     in memory without writing to disk, returning @{summary, overview}@ whose
--     @summary.root@ is a cached @upload:...@ handle accepted by all GET routes.
--   * @POST /api/forensics/upload-doc?name=FILE@: save an uploaded source
--     document (@.pdf@, @.tex@, @.md@, @.txt@, @.rst@; raw request body up to
--     32 MiB) under @$FISHER_HOME/fisher/uploads/<stamp>-<seq>/<safeName>@ so
--     @/autoformalize@, @/formalize@, or @/draft@ runs can read it directly.
--   * @GET /api/forensics/uploads@: list recently uploaded source documents.
--   * @GET /api/forensics/overview?path=...@: namespace-level macro graph.
--   * @GET /api/forensics/subgraph?path=...&focus=...&dir=...&depth=...&edgeKind=...&limit=...@
--   * @GET /api/forensics/path?path=...&from=...&to=...&edgeKind=...&undirected=...@
--   * @GET /api/forensics/node?path=...&id=...@
--   * @GET /api/forensics/search?path=...&q=...&kind=...&flag=...&namespace=...&limit=...@
--   * @GET /api/forensics/export?path=...&focus=...&format=dot|mermaid|json&...@
module Fisher.UI.Api.Forensics
  ( ForensicsEnv (..)
  , newForensicsEnv
  , forensicsApi
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Control.Exception (IOException, try)
import Data.Aeson (object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isControl)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (isPrefixOf, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import qualified Data.Vector as V
import Network.HTTP.Types (badRequest400, internalServerError500, methodNotAllowed405, notFound404, ok200, requestEntityTooLarge413, unprocessableEntity422)
import Network.Wai (Request (..), getRequestBodyChunk)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getFileSize, listDirectory)
import System.FilePath (dropExtension, joinPath, normalise, splitDirectories, takeExtension, takeFileName, (</>))
import Text.Read (readMaybe)

import Fisher.Search.Forensics
  ( EdgeFilter (..)
  , ForensicsGraph (..)
  , SliceDirection (..)
  , SliceQuery (..)
  , analyzeFiles
  , analyzePath
  , defaultSliceQuery
  , findShortestPath
  , flagText
  , namespaceOverview
  , nodeDetail
  , searchNodes
  , sliceSubgraph
  , subgraphToDot
  , subgraphToMermaid
  , summarizeGraph
  )
import Fisher.Search.Index (kindText, moduleOf)
import Fisher.UI.Api.Live (jsonBodyWith, textField)
import Fisher.UI.Response (Api, jsonResponse)

-- | Maximum JSON upload payload size for Lean forensics (16 MiB).
maxUploadBytes :: Int
maxUploadBytes = 16 * 1024 * 1024

-- | Maximum binary/text upload size for autoformalization documents (32 MiB).
maxDocUploadBytes :: Int
maxDocUploadBytes = 32 * 1024 * 1024

-- | Allowed extensions for source documents uploaded for autoformalization.
allowedDocExts :: [String]
allowedDocExts = [".pdf", ".tex", ".md", ".txt", ".rst"]

-- | In-memory cache of analyzed forensic graphs keyed by canonical path or
-- synthetic @upload:<n>/<name>@ key, plus Fisher home for storing uploaded
-- autoformalization source documents.
data ForensicsEnv = ForensicsEnv
  { feHome :: !FilePath
  , feCache :: !(MVar (Map FilePath ForensicsGraph))
  , feUploadSeq :: !(IORef Int)
  }

newForensicsEnv :: FilePath -> IO ForensicsEnv
newForensicsEnv home = ForensicsEnv home <$> newMVar M.empty <*> newIORef 0

cacheGraph :: ForensicsEnv -> FilePath -> ForensicsGraph -> IO ()
cacheGraph env key g =
  modifyMVar (feCache env) $ \mp ->
    let mp' = if M.size mp >= 8 && M.notMember key mp then M.singleton key g else M.insert key g mp
     in pure (mp', ())

loadGraph :: ForensicsEnv -> FilePath -> Bool -> IO (Either Text ForensicsGraph)
loadGraph env rawPath forceReload = do
  let p = T.unpack (T.strip (T.pack rawPath))
  if "upload:" `isPrefixOf` p
    then do
      mp <- readMVar (feCache env)
      pure $ case M.lookup p mp of
        Just g -> Right g
        Nothing -> Left "uploaded file is no longer in cache; please upload it again"
    else do
      isF <- doesFileExist p
      isD <- doesDirectoryExist p
      if not (isF || isD)
        then pure (Left ("path does not exist: " <> T.pack p))
        else do
          canon <- canonicalizePath p
          modifyMVar (feCache env) $ \mp ->
            case (forceReload, M.lookup canon mp) of
              (False, Just g) -> pure (mp, Right g)
              _ -> do
                res <- analyzePath canon
                case res of
                  Left err -> pure (mp, Left err)
                  Right g ->
                    let mp' = if M.size mp >= 8 && M.notMember canon mp then M.singleton canon g else M.insert canon g mp
                     in pure (mp', Right g)

-- | Sanitize an uploaded relative path: strip leading slashes, reject @..@
-- traversal segments, and require a @.lean@ extension.
sanitizeUploadPath :: Text -> Either Text FilePath
sanitizeUploadPath raw =
  let stripped = T.unpack (T.dropWhile (\c -> c == '/' || c == '\\') (T.strip raw))
      normalized = normalise (map (\c -> if c == '\\' then '/' else c) stripped)
      segs = filter (\s -> s /= "." && s /= "/" && not (null s)) (splitDirectories normalized)
   in if
        | null segs -> Left "uploaded file has an empty filename"
        | any (== "..") segs -> Left ("invalid path segment '..' in uploaded filename: " <> raw)
        | takeExtension (last segs) /= ".lean" -> Left ("only .lean files can be uploaded (got: " <> raw <> ")")
        | otherwise -> Right (joinPath segs)

parseUploadedFiles :: A.Object -> Either Text (Text, [(FilePath, Text, Text)])
parseUploadedFiles obj = case KM.lookup "files" obj of
  Just (A.Array xs) -> do
    let items = V.toList xs
    if null items
      then Left "upload must contain at least one .lean file"
      else do
        parsed <- mapM parseOne items
        let label = fromMaybe (defaultLabel parsed) (nonEmptyText (textField "name" obj))
        Right (label, parsed)
  Just _ -> Left "'files' must be an array of {path, content} objects"
  Nothing -> case (textField "name" obj, textField "content" obj) of
    (Just nm, Just body) -> do
      rel <- sanitizeUploadPath nm
      let modNm = T.pack (dropExtension (takeFileName rel))
      Right (T.pack (takeFileName rel), [(rel, modNm, body)])
    _ -> Left "expected {files: [{path, content}]} or {name, content}"
  where
    nonEmptyText = \case
      Just t | not (T.null (T.strip t)) -> Just (T.strip t)
      _ -> Nothing
    parseOne = \case
      A.Object fo -> case (textField "path" fo, textField "content" fo) of
        (Just rawPath, Just body) -> do
          rel <- sanitizeUploadPath rawPath
          let modNm = moduleOf "" rel
          Right (rel, modNm, body)
        _ -> Left "each uploaded file must have string 'path' and 'content' fields"
      _ -> Left "each entry in 'files' must be a JSON object"
    defaultLabel = \case
      [(rel, _, _)] -> T.pack (takeFileName rel)
      xs -> T.pack (show (length xs)) <> "-files"

-- | Sanitize a single uploaded document filename (no directory separators,
-- no @..@, no control chars, allowed document extension).
sanitizeDocName :: Text -> Either Text FilePath
sanitizeDocName raw =
  let trimmed = T.strip raw
      base = T.unpack (T.pack (takeFileName (T.unpack trimmed)))
      ext = map toLowerAscii (takeExtension base)
      hasSlash = T.any (\c -> c == '/' || c == '\\' || isControl c) trimmed
      cleaned = map (\c -> if isAlphaNum c || c `elem` ("._-+" :: String) then c else '_') base
   in if
        | T.null trimmed -> Left "missing document filename"
        | hasSlash || ".." `T.isInfixOf` trimmed -> Left ("invalid document filename: " <> raw)
        | ext `notElem` allowedDocExts ->
            Left ("unsupported document type '" <> T.pack ext <> "' (supported: .pdf, .tex, .md, .txt, .rst)")
        | null cleaned || head cleaned == '.' -> Left ("invalid document filename: " <> raw)
        | otherwise -> Right cleaned
  where
    toLowerAscii c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

readBodyBounded :: Int -> Request -> IO (Either Text B.ByteString)
readBodyBounded limit r = go 0 []
  where
    go n acc = do
      chunk <- getRequestBodyChunk r
      if B.null chunk
        then pure (Right (B.concat (reverse acc)))
        else
          if n + B.length chunk > limit
            then pure (Left ("uploaded document exceeds " <> T.pack (show (limit `div` (1024 * 1024))) <> " MiB limit"))
            else go (n + B.length chunk) (chunk : acc)

docPreview :: String -> B.ByteString -> Maybe Text
docPreview ext bs
  | ext == ".pdf" = Nothing
  | otherwise = case TE.decodeUtf8' (B.take 8192 bs) of
      Left _ -> Nothing
      Right t ->
        let ls = take 40 (T.lines (T.replace "\r\n" "\n" t))
         in Just (T.intercalate "\n" ls)

uploadsRoot :: ForensicsEnv -> FilePath
uploadsRoot env = feHome env </> "fisher" </> "uploads"

forensicsApi :: ForensicsEnv -> Api
forensicsApi env r = case pathInfo r of
  ["api", "forensics", "load"] -> Just <$> handleLoad
  ["api", "forensics", "upload"] -> Just <$> handleUpload
  ["api", "forensics", "upload-doc"] -> Just <$> handleUploadDoc
  ["api", "forensics", "uploads"] -> Just <$> handleListUploads
  ["api", "forensics", "overview"] -> Just <$> withLoadedGraph False (\g -> pure (jsonResponse ok200 (namespaceOverview g)))
  ["api", "forensics", "subgraph"] -> Just <$> withLoadedGraph False handleSubgraph
  ["api", "forensics", "path"] -> Just <$> withLoadedGraph False handlePath
  ["api", "forensics", "node"] -> Just <$> withLoadedGraph False handleNode
  ["api", "forensics", "search"] -> Just <$> withLoadedGraph False handleSearch
  ["api", "forensics", "export"] -> Just <$> withLoadedGraph False handleExport
  _ -> pure Nothing
  where
    qParam k = case lookup k (queryString r) of
      Just (Just v) | not (BC.null v) -> Just (TE.decodeUtf8With TEE.lenientDecode v)
      _ -> Nothing

    handleLoad
      | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errObj "POST required"))
      | otherwise =
          jsonBodyWith 65536 r >>= \case
            Nothing -> pure (jsonResponse badRequest400 (errObj "expected JSON object body"))
            Just obj -> case textField "path" obj of
              Nothing -> pure (jsonResponse badRequest400 (errObj "missing 'path' field"))
              Just rawP -> do
                let reload = qParam "reload" == Just "1" || qParam "reload" == Just "true"
                loadGraph env (T.unpack rawP) reload >>= \case
                  Left e -> pure (jsonResponse unprocessableEntity422 (errObj e))
                  Right g ->
                    pure $
                      jsonResponse
                        ok200
                        ( object
                            [ "summary" .= summarizeGraph g
                            , "overview" .= namespaceOverview g
                            ]
                        )

    handleUpload
      | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errObj "POST required"))
      | otherwise =
          jsonBodyWith maxUploadBytes r >>= \case
            Nothing -> pure (jsonResponse badRequest400 (errObj "expected JSON upload body (max 16 MiB)"))
            Just obj -> case parseUploadedFiles obj of
              Left e -> pure (jsonResponse badRequest400 (errObj e))
              Right (label, files) -> do
                n <- atomicModifyIORef' (feUploadSeq env) (\i -> let j = i + 1 in (j, j))
                let safeLabel = takeFileName (T.unpack label)
                    uploadKey = "upload:" <> show n <> "/" <> (if null safeLabel then "file.lean" else safeLabel)
                case analyzeFiles uploadKey (length files == 1) files of
                  Left e -> pure (jsonResponse unprocessableEntity422 (errObj e))
                  Right g -> do
                    cacheGraph env uploadKey g
                    pure $
                      jsonResponse
                        ok200
                        ( object
                            [ "summary" .= summarizeGraph g
                            , "overview" .= namespaceOverview g
                            ]
                        )

    handleUploadDoc
      | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errObj "POST required"))
      | otherwise = case qParam "name" of
          Nothing -> pure (jsonResponse badRequest400 (errObj "missing 'name' query parameter"))
          Just rawName -> case sanitizeDocName rawName of
            Left e -> pure (jsonResponse badRequest400 (errObj e))
            Right safeName ->
              readBodyBounded maxDocUploadBytes r >>= \case
                Left e -> pure (jsonResponse requestEntityTooLarge413 (errObj e))
                Right body
                  | B.null body -> pure (jsonResponse badRequest400 (errObj "uploaded document is empty"))
                  | otherwise -> do
                      now <- getCurrentTime
                      seqN <- atomicModifyIORef' (feUploadSeq env) (\i -> let j = i + 1 in (j, j))
                      let stamp = formatTime defaultTimeLocale "%Y%m%d-%H%M%S" now <> "-" <> show seqN
                          dir = uploadsRoot env </> stamp
                          dest = dir </> safeName
                          ext = map (\c -> if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c) (takeExtension safeName)
                      wr <- try (createDirectoryIfMissing True dir >> B.writeFile dest body >> canonicalizePath dest) :: IO (Either IOException FilePath)
                      case wr of
                        Left e -> pure (jsonResponse internalServerError500 (errObj ("could not save upload: " <> T.pack (show e))))
                        Right canonDest ->
                          let pathTxt = T.pack canonDest
                              cmd = "/autoformalize " <> pathTxt
                           in pure $
                                jsonResponse
                                  ok200
                                  ( object
                                      [ "name" .= T.pack safeName
                                      , "ext" .= T.pack ext
                                      , "path" .= pathTxt
                                      , "size" .= B.length body
                                      , "preview" .= docPreview ext body
                                      , "suggestedCommand" .= cmd
                                      ]
                                  )

    handleListUploads
      | requestMethod r /= "GET" = pure (jsonResponse methodNotAllowed405 (errObj "GET required"))
      | otherwise = do
          let root = uploadsRoot env
          exists <- doesDirectoryExist root
          if not exists
            then pure (jsonResponse ok200 (object ["uploads" .= ([] :: [A.Value])]))
            else do
              stamps <- either (const []) id <$> (try (listDirectory root) :: IO (Either IOException [FilePath]))
              items <- concat <$> mapM (readStamp root) (take 25 (sortOn Down stamps))
              pure (jsonResponse ok200 (object ["uploads" .= items]))
      where
        readStamp root st = do
          let dir = root </> st
          fs <- either (const []) id <$> (try (listDirectory dir) :: IO (Either IOException [FilePath]))
          fmap concat $
            mapM
              ( \f -> do
                  let p = dir </> f
                  isF <- doesFileExist p
                  if not isF
                    then pure []
                    else do
                      sz <- either (const 0) id <$> (try (getFileSize p) :: IO (Either IOException Integer))
                      canon <- either (const p) id <$> (try (canonicalizePath p) :: IO (Either IOException FilePath))
                      let ext = takeExtension f
                      pure
                        [ object
                            [ "name" .= T.pack f
                            , "ext" .= T.pack ext
                            , "path" .= T.pack canon
                            , "size" .= sz
                            , "suggestedCommand" .= ("/autoformalize " <> T.pack canon)
                            ]
                        ]
              )
              fs

    withLoadedGraph reload f
      | requestMethod r /= "GET" = pure (jsonResponse methodNotAllowed405 (errObj "GET required"))
      | otherwise = case qParam "path" of
          Nothing -> pure (jsonResponse badRequest400 (errObj "missing 'path' query parameter"))
          Just rawP ->
            loadGraph env (T.unpack rawP) reload >>= \case
              Left e -> pure (jsonResponse unprocessableEntity422 (errObj e))
              Right g -> f g

    handleSubgraph g = do
      let focusList = maybe [] (filter (not . T.null) . map T.strip . T.splitOn ",") (qParam "focus")
          dir = parseDir (qParam "dir")
          depth = fromMaybe 2 (qParam "depth" >>= readMaybe . T.unpack)
          ef = parseEdgeFilter (qParam "edgeKind")
          limit = fromMaybe 80 (qParam "limit" >>= readMaybe . T.unpack)
          kinds = maybe [] (mapMaybeKind . map T.strip . T.splitOn ",") (qParam "kinds")
          sq =
            (defaultSliceQuery focusList)
              { sqDir = dir
              , sqDepth = depth
              , sqEdgeFilter = ef
              , sqKinds = kinds
              , sqLimit = limit
              }
      pure (jsonResponse ok200 (sliceSubgraph g sq))

    handlePath g = case (qParam "from", qParam "to") of
      (Just fromQ, Just toQ) ->
        let ef = parseEdgeFilter (qParam "edgeKind")
            undir = qParam "undirected" `elem` [Just "1", Just "true"]
         in pure (jsonResponse ok200 (findShortestPath g fromQ toQ ef undir))
      _ -> pure (jsonResponse badRequest400 (errObj "both 'from' and 'to' query parameters are required"))

    handleNode g = case qParam "id" of
      Nothing -> pure (jsonResponse badRequest400 (errObj "missing 'id' query parameter"))
      Just nid -> case nodeDetail g nid of
        Nothing -> pure (jsonResponse notFound404 (errObj ("declaration not found: " <> nid)))
        Just det -> pure (jsonResponse ok200 det)

    handleSearch g = do
      let mQ = qParam "q"
          mKind = qParam "kind" >>= parseKind
          mFlag = qParam "flag" >>= parseFlag
          mNs = qParam "namespace"
          lim = fromMaybe 40 (qParam "limit" >>= readMaybe . T.unpack)
          hits = searchNodes g mQ mKind mFlag mNs lim
      pure (jsonResponse ok200 (object ["results" .= hits, "count" .= length hits]))

    handleExport g = do
      let focusList = maybe [] (filter (not . T.null) . map T.strip . T.splitOn ",") (qParam "focus")
          dir = parseDir (qParam "dir")
          depth = fromMaybe 2 (qParam "depth" >>= readMaybe . T.unpack)
          ef = parseEdgeFilter (qParam "edgeKind")
          limit = fromMaybe 80 (qParam "limit" >>= readMaybe . T.unpack)
          sub = sliceSubgraph g (defaultSliceQuery focusList) {sqDir = dir, sqDepth = depth, sqEdgeFilter = ef, sqLimit = limit}
          fmt = fromMaybe "mermaid" (qParam "format")
          content = case fmt of
            "dot" -> subgraphToDot sub
            "json" -> TE.decodeUtf8 (BL.toStrict (A.encode sub))
            _ -> subgraphToMermaid sub
      pure (jsonResponse ok200 (object ["format" .= fmt, "content" .= content]))

    parseDir = \case
      Just "forward" -> DirForward
      Just "both" -> DirBoth
      _ -> DirBackward

    parseEdgeFilter = \case
      Just "statement" -> EdgesStatement
      Just "body" -> EdgesBody
      _ -> EdgesAll

    parseKind t = lookup t [(kindText k, k) | k <- [minBound .. maxBound]]
    mapMaybeKind xs = [k | x <- xs, Just k <- [parseKind x]]
    parseFlag t = lookup t [(flagText f, f) | f <- [minBound .. maxBound]]
    errObj :: Text -> A.Value
    errObj msg = object ["error" .= msg]
