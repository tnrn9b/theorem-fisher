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
import Data.Aeson (object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Vector as V
import Network.HTTP.Types (badRequest400, methodNotAllowed405, notFound404, ok200, unprocessableEntity422)
import Network.Wai (Request (..))
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist)
import System.FilePath (dropExtension, joinPath, normalise, splitDirectories, takeExtension, takeFileName)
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

-- | Maximum JSON upload payload size (16 MiB, enough for 50k+ line Lean files).
maxUploadBytes :: Int
maxUploadBytes = 16 * 1024 * 1024

-- | In-memory cache of analyzed forensic graphs keyed by canonical path or
-- synthetic @upload:<n>/<name>@ key. Keeps at most 8 graphs in memory so
-- switching between files is instant without unbounded growth.
data ForensicsEnv = ForensicsEnv
  { feCache :: !(MVar (Map FilePath ForensicsGraph))
  , feUploadSeq :: !(IORef Int)
  }

newForensicsEnv :: IO ForensicsEnv
newForensicsEnv = ForensicsEnv <$> newMVar M.empty <*> newIORef 0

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

forensicsApi :: ForensicsEnv -> Api
forensicsApi env r = case pathInfo r of
  ["api", "forensics", "load"] -> Just <$> handleLoad
  ["api", "forensics", "upload"] -> Just <$> handleUpload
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
