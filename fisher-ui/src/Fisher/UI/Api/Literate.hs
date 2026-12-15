{-# LANGUAGE MultiWayIf #-}

-- | HTTP API (@/api/literate/*@) for the Literate Proof Reader, live
-- background staged-change execution synced to 'TaskStore', and
-- provenance-locked Knowledge Graph saving.
--
-- Routes (all behind 'Fisher.UI.Access.guardRequest'):
--
--   * @POST /api/literate/load@: load an on-disk @.lean@ file/directory or
--     in-memory upload (@{name, content}@ / @{files: [{path, content}]}@).
--   * @GET /api/literate/doc?path=...&file=...@: fresh 'LiterateDoc' with
--     live 'TaskStore' / staged-change overlays and cached verification state.
--   * @POST /api/literate/synthesize@: batched headless synthesis into the
--     hash-locked sidecar cache.
--   * @POST /api/literate/verify@: replayable verification (@static@,
--     @kernel@, or @paranoid@).
--   * @POST /api/literate/interact@: grounded @ask@ or background staged
--     @change@ on a single declaration.
--   * @POST /api/literate/apply@: base-SHA-256-guarded atomic apply of a
--     staged change (@409@ on drift).
--   * @POST /api/literate/discard@: discard a staged change and cancel any
--     running background task.
--   * @POST /api/literate/save-claim@: mint/reuse a @formal_proof@ claim and
--     record a @finding@ claim backed by it in @knowledge.sqlite@.
--   * @POST /api/literate/init-macros@: scaffold zero-dependency
--     @FisherLiterate.lean@ into an existing Lean 4 project directory.
module Fisher.UI.Api.Literate
  ( LiterateEnv (..)
  , StagedRecord (..)
  , newLiterateEnv
  , stopLiterateRuns
  , seedStagedChangeForTest
  , literateApi
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread)
import Control.Concurrent.MVar
  ( MVar
  , modifyMVar
  , modifyMVar_
  , newEmptyMVar
  , newMVar
  , putMVar
  , readMVar
  )
import Control.Exception
  ( AsyncException (ThreadKilled)
  , IOException
  , SomeAsyncException
  , SomeException
  , bracket_
  , catchJust
  , finally
  , fromException
  , mask_
  , throwIO
  , try
  )
import Control.Monad (forM_, void, when)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAlphaNum)
import Data.IORef (IORef, atomicModifyIORef', atomicWriteIORef, newIORef, readIORef)
import Data.List (isPrefixOf, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Time (getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import qualified Data.Vector as V
import Network.HTTP.Types
  ( Status
  , badRequest400
  , conflict409
  , internalServerError500
  , methodNotAllowed405
  , notFound404
  , ok200
  , serviceUnavailable503
  , unprocessableEntity422
  )
import Network.Wai (Request (..), Response)
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , removeDirectoryRecursive
  )
import System.FilePath
  ( isRelative
  , joinPath
  , makeRelative
  , normalise
  , splitDirectories
  , takeDirectory
  , takeExtension
  , takeFileName
  , (</>)
  )
import System.Timeout (timeout)
import Text.Read (readMaybe)

import Fisher.Atomic (atomicWriteFile)
import Fisher.Config (getPath, loadConfigAt)
import Fisher.Knowledge
  ( ClaimId (..)
  , ClaimQuery (..)
  , ClaimRecord (..)
  , ClaimSource (..)
  , FormalProofInput (..)
  , KnowledgeError (..)
  , KnowledgeStore
  , KnowledgeType (..)
  , QueryResult (..)
  , RecallPriority (..)
  , addFinding
  , captureFormalProof
  , defaultClaimQuery
  , defaultKnowledgeDbPath
  , queryClaims
  , withKnowledgeStore
  )
import Fisher.Search.Forensics
  ( FileFlag (..)
  , ForensicsGraph (..)
  , ForensicsNode (..)
  , TrustCone (..)
  , analyzePath
  , computeTrustCone
  , fileFlagKindText
  , resolveNodeId
  )
import Fisher.Search.Literate
  ( BlockStatus (..)
  , LiterateBlock (..)
  , LiterateDoc (..)
  , ProseSource (..)
  , SidecarAbstract (..)
  , SidecarFile (..)
  , StagedChange (..)
  , VerificationTier (..)
  , buildLiterateDoc
  , buildLiterateDocFromFiles
  , buildSidecarEntries
  , docContentHash
  , emptySidecarFile
  , literateAuthoringGuide
  , loadSidecar
  , parseVerificationTier
  , saveSidecar
  , scaffoldLiterateMacros
  , sidecarPathFor
  )
import Fisher.Search.LiterateRun
  ( DiagEntry (..)
  , VerifyResult (..)
  , applyStagedFile
  , buildAskPrompt
  , buildBatchSynthesisPrompt
  , computeUnifiedDiff
  , parseSynthesisResponse
  , runHeadlessPrompt
  , verifyLiterateFile
  )
import Fisher.Sha256 (sha256Hex)
import Fisher.Task.Dag (BatchSpec (..), TargetAssign (..))
import Fisher.Task.Store
  ( addTaskBatchStore
  , cancelTaskStore
  , completeTaskStore
  , defaultTasksDbPath
  , failTaskStore
  , loadTaskDag
  , startTaskStore
  , withTaskStore
  )
import Fisher.Task.Types
  ( TaskDag (..)
  , TaskId (..)
  , TaskKind (..)
  , TaskNode (..)
  , TaskStatus (..)
  )
import Fisher.UI.Api.Live (jsonBodyWith, textField)
import Fisher.UI.Response (Api, jsonResponse)

-- | Maximum JSON upload payload size for Lean literate uploads (16 MiB).
maxUploadBytes :: Int
maxUploadBytes = 16 * 1024 * 1024

-- | Maximum JSON body size for standard API requests (256 KiB).
maxJsonBytes :: Int
maxJsonBytes = 256 * 1024

-- | Maximum number of cached verification results retained in memory.
maxVerifyCacheEntries :: Int
maxVerifyCacheEntries = 64

-- | Internal staged-change tracking record wrapping the public 'StagedChange'.
data StagedRecord = StagedRecord
  { srChange :: !StagedChange
  , srRootPath :: !FilePath
  , srActiveFile :: !FilePath
  , srTargetPath :: !FilePath
  , srStagedPath :: !FilePath
  , srBaseSha256 :: !Text
  , srThreadId :: !(Maybe ThreadId)
  , srDone :: !(Maybe (MVar ()))
  }

-- | Shared mutable state for @/api/literate/*@ handlers and background runners.
data LiterateEnv = LiterateEnv
  { leHome :: !FilePath
  , leUploads :: !(MVar (Map FilePath [(FilePath, Text)]))
  , leVerifyCache :: !(MVar (Map (FilePath, FilePath) (Text, VerifyResult)))
  , leStaged :: !(MVar (Map Text StagedRecord))
  , leClosing :: !(IORef Bool)
  , leSeq :: !(IORef Int)
  }

-- | Initialize a 'LiterateEnv' rooted at @fisherHome@.
newLiterateEnv :: FilePath -> IO LiterateEnv
newLiterateEnv home =
  LiterateEnv home
    <$> newMVar M.empty
    <*> newMVar M.empty
    <*> newMVar M.empty
    <*> newIORef False
    <*> newIORef 0

-- | Cancel any in-flight staged-change worker threads and wait briefly for exit.
stopLiterateRuns :: LiterateEnv -> IO ()
stopLiterateRuns env = do
  atomicWriteIORef (leClosing env) True
  recs <- modifyMVar (leStaged env) $ \mp ->
    pure (M.map (\r -> r {srThreadId = Nothing}) mp, M.elems mp)
  forM_ recs $ \rec ->
    forM_ (srThreadId rec) killThread
  forM_ recs $ \rec ->
    forM_ (srDone rec) $ \done ->
      void (timeout 2000000 (readMVar done))

-- | Deterministic test helper to seed a 'StagedRecord' into 'LiterateEnv'.
seedStagedChangeForTest
  :: LiterateEnv
  -> FilePath
  -> FilePath
  -> FilePath
  -> FilePath
  -> Text
  -> StagedChange
  -> IO ()
seedStagedChangeForTest env rootPath activeFile targetPath stagedPath baseSha sc = do
  canonRoot <- safeCanonicalize rootPath
  canonTarget <- safeCanonicalize targetPath
  modifyMVar_ (leStaged env) $ \mp ->
    pure $
      M.insert
        (scChangeId sc)
        StagedRecord
          { srChange = sc
          , srRootPath = canonRoot
          , srActiveFile = normalise activeFile
          , srTargetPath = canonTarget
          , srStagedPath = stagedPath
          , srBaseSha256 = baseSha
          , srThreadId = Nothing
          , srDone = Nothing
          }
        mp

nextSeq :: LiterateEnv -> IO Int
nextSeq env = atomicModifyIORef' (leSeq env) (\i -> let j = i + 1 in (j, j))

-- Router ----------------------------------------------------------------

-- | WAI 'Api' serving all @/api/literate/*@ routes.
literateApi :: LiterateEnv -> Api
literateApi env r = case pathInfo r of
  ["api", "literate", "load"] -> Just <$> handleLoad env r
  ["api", "literate", "doc"] -> Just <$> handleDoc env r
  ["api", "literate", "synthesize"] -> Just <$> handleSynthesize env r
  ["api", "literate", "verify"] -> Just <$> handleVerify env r
  ["api", "literate", "interact"] -> Just <$> handleInteract env r
  ["api", "literate", "apply"] -> Just <$> handleApply env r
  ["api", "literate", "discard"] -> Just <$> handleDiscard env r
  ["api", "literate", "save-claim"] -> Just <$> handleSaveClaim env r
  ["api", "literate", "init-macros"] -> Just <$> handleInitMacros r
  _ -> pure Nothing

errJson :: Text -> Value
errJson msg = object ["error" .= msg]

qParam :: Request -> BC.ByteString -> Maybe Text
qParam r k = case lookup k (queryString r) of
  Just (Just v) | not (BC.null v) -> Just (TE.decodeUtf8With TEE.lenientDecode v)
  _ -> Nothing

-- POST /api/literate/load -----------------------------------------------

handleLoad :: LiterateEnv -> Request -> IO Response
handleLoad env r
  | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errJson "POST required"))
  | otherwise =
      jsonBodyWith maxUploadBytes r >>= \case
        Nothing -> pure (jsonResponse badRequest400 (errJson "expected JSON object body"))
        Just obj ->
          case textField "path" obj of
            Just rawPath -> do
              let mFile = T.unpack <$> (textField "file" obj >>= nonEmptyText)
              loadOverlaidDoc env (T.unpack (T.strip rawPath)) mFile >>= \case
                Left (st, err) -> pure (jsonResponse st (errJson err))
                Right doc -> pure (jsonResponse ok200 doc)
            Nothing ->
              case parseUploadedFiles obj of
                Left err -> pure (jsonResponse badRequest400 (errJson err))
                Right (label, files) -> do
                  n <- nextSeq env
                  let safeLabel = takeFileName (T.unpack label)
                      uploadKey =
                        "upload:"
                          <> show n
                          <> "/"
                          <> (if null safeLabel then "file.lean" else safeLabel)
                      mFile = T.unpack <$> (textField "file" obj >>= nonEmptyText)
                  buildLiterateDocFromFiles (leHome env) (T.pack uploadKey) files mFile >>= \case
                    Left err -> pure (jsonResponse unprocessableEntity422 (errJson err))
                    Right baseDoc -> do
                      cacheUpload env uploadKey files
                      overlaid <- applyAllOverlays env baseDoc
                      pure (jsonResponse ok200 overlaid)

cacheUpload :: LiterateEnv -> FilePath -> [(FilePath, Text)] -> IO ()
cacheUpload env key files =
  modifyMVar_ (leUploads env) $ \mp ->
    let mp' =
          if M.size mp >= 32 && M.notMember key mp
            then M.insert key files (M.deleteMin mp)
            else M.insert key files mp
     in pure mp'

sanitizeUploadPath :: Text -> Either Text FilePath
sanitizeUploadPath raw =
  let stripped = T.unpack (T.dropWhile (\c -> c == '/' || c == '\\') (T.strip raw))
      normalized = normalise (map (\c -> if c == '\\' then '/' else c) stripped)
      segs = filter (\s -> s /= "." && s /= "/" && not (null s)) (splitDirectories normalized)
   in if
        | T.any (== '\0') raw -> Left "uploaded file path contains NUL byte"
        | null segs -> Left "uploaded file has an empty filename"
        | any (== "..") segs -> Left ("invalid path segment '..' in uploaded filename: " <> raw)
        | takeExtension (last segs) /= ".lean" -> Left ("only .lean files can be uploaded (got: " <> raw <> ")")
        | otherwise -> Right (joinPath segs)

parseUploadedFiles :: A.Object -> Either Text (Text, [(FilePath, Text)])
parseUploadedFiles obj = case KM.lookup "files" obj of
  Just (Array xs) -> do
    let items = V.toList xs
    if null items
      then Left "upload must contain at least one .lean file"
      else do
        parsed <- mapM parseOne items
        let label = fromMaybe (defaultLabel parsed) (textField "name" obj >>= nonEmptyText)
        Right (label, parsed)
  Just _ -> Left "'files' must be an array of {path, content} objects"
  Nothing -> case (textField "name" obj, textField "content" obj) of
    (Just nm, Just body) -> do
      rel <- sanitizeUploadPath nm
      Right (T.pack (takeFileName rel), [(rel, body)])
    _ -> Left "expected {path, file?} or {name, content} or {files: [{path, content}]}"
  where
    parseOne = \case
      Object fo -> case (textField "path" fo, textField "content" fo) of
        (Just rawPath, Just body) -> do
          rel <- sanitizeUploadPath rawPath
          Right (rel, body)
        _ -> Left "each uploaded file must have string 'path' and 'content' fields"
      _ -> Left "each entry in 'files' must be a JSON object"
    defaultLabel = \case
      [(rel, _)] -> T.pack (takeFileName rel)
      xs -> T.pack (show (length xs)) <> "-files"

-- GET /api/literate/doc -------------------------------------------------

handleDoc :: LiterateEnv -> Request -> IO Response
handleDoc env r
  | requestMethod r /= "GET" = pure (jsonResponse methodNotAllowed405 (errJson "GET required"))
  | otherwise = case qParam r "path" of
      Nothing -> pure (jsonResponse badRequest400 (errJson "missing 'path' query parameter"))
      Just rawPath -> do
        let mFile = T.unpack <$> (qParam r "file" >>= nonEmptyText)
        loadOverlaidDoc env (T.unpack (T.strip rawPath)) mFile >>= \case
          Left (st, err) -> pure (jsonResponse st (errJson err))
          Right doc -> pure (jsonResponse ok200 doc)

-- POST /api/literate/synthesize -----------------------------------------

handleSynthesize :: LiterateEnv -> Request -> IO Response
handleSynthesize env r
  | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errJson "POST required"))
  | otherwise =
      jsonBodyWith maxJsonBytes r >>= \case
        Nothing -> pure (jsonResponse badRequest400 (errJson "expected JSON object body"))
        Just obj -> case textField "path" obj >>= nonEmptyText of
          Nothing -> pure (jsonResponse badRequest400 (errJson "missing 'path' field"))
          Just rawPath -> do
            let mFile = T.unpack <$> (textField "file" obj >>= nonEmptyText)
                staleOnly = KM.lookup "stale_only" obj == Just (Bool True)
                mBlockIds = case KM.lookup "block_ids" obj of
                  Just (Array arr) ->
                    let ids = [s | String s <- V.toList arr, not (T.null (T.strip s))]
                     in if null ids then Nothing else Just ids
                  _ -> Nothing
            loadBaseDoc env (T.unpack rawPath) mFile >>= \case
              Left (st, err) -> pure (jsonResponse st (errJson err))
              Right doc -> do
                let needsRefresh src = src `elem` [ProseSidecarStale, ProseFallback]
                    candidateBlocks = case mBlockIds of
                      Nothing -> ldBlocks doc
                      Just ids ->
                        [ b
                        | b <- ldBlocks doc
                        , lbId b `elem` ids || lbShortName b `elem` ids
                        ]
                    targetBlocks
                      | staleOnly = [b | b <- candidateBlocks, needsRefresh (lbProseSource b)]
                      | otherwise = [b | b <- candidateBlocks, lbProseSource b /= ProseInSource]
                    abstractNeedsSynth = case mBlockIds of
                      Just _ -> False
                      Nothing
                        | staleOnly -> needsRefresh (ldAbstractSource doc)
                        | otherwise -> ldAbstractSource doc /= ProseInSource
                if null targetBlocks && not abstractNeedsSynth
                  then jsonResponse ok200 <$> applyAllOverlays env doc
                  else do
                    workDir <- resolveWorkDir env doc
                    let batches =
                          if null targetBlocks
                            then [take 20 (ldBlocks doc)]
                            else chunksOf 20 targetBlocks
                    runSynthBatches (leHome env) workDir (ldActiveFile doc) batches >>= \case
                      Left (st, err) -> pure (jsonResponse st (errJson err))
                      Right (mAbs, parsedBlocks) -> do
                        now <- getCurrentTime
                        (cfg, _) <- loadConfigAt (leHome env)
                        let nowTxt = T.pack (iso8601Show now)
                            modelTxt = resolveSynthesisModel cfg
                            docHash = docContentHash doc
                            newEntries =
                              if null targetBlocks
                                then M.empty
                                else buildSidecarEntries nowTxt modelTxt targetBlocks parsedBlocks
                            newAbs =
                              if abstractNeedsSynth
                                then case mAbs of
                                  Just absTxt ->
                                    Just
                                      SidecarAbstract
                                        { saFilesSha256 = docHash
                                        , saText = absTxt
                                        , saGeneratedAt = nowTxt
                                        , saModel = modelTxt
                                        }
                                  Nothing -> Nothing
                                else Nothing
                        if M.null newEntries && isNothing newAbs
                          then
                            pure
                              ( jsonResponse
                                  unprocessableEntity422
                                  (errJson "Synthesis response did not contain any matching declarations or abstract")
                              )
                          else do
                            sidecarTarget <- sidecarTargetFor env doc
                            existing <- fromMaybe emptySidecarFile <$> loadSidecar sidecarTarget
                            let merged =
                                  SidecarFile
                                    { sfVersion = 1
                                    , sfDocAbstract = newAbs <|> sfDocAbstract existing
                                    , sfBlocks = M.union newEntries (sfBlocks existing)
                                    }
                            saveSidecar sidecarTarget merged
                            loadOverlaidDoc env (T.unpack rawPath) mFile >>= \case
                              Left (st, err) -> pure (jsonResponse st (errJson err))
                              Right updated -> pure (jsonResponse ok200 updated)

runSynthBatches
  :: FilePath
  -> FilePath
  -> FilePath
  -> [[LiterateBlock]]
  -> IO (Either (Status, Text) (Maybe Text, Map Text (Text, Text, Maybe Text)))
runSynthBatches fisherHome workDir activeRel = go Nothing M.empty
  where
    go accAbs accMap [] = pure (Right (accAbs, accMap))
    go accAbs accMap (chunk : rest) = do
      let prompt = buildBatchSynthesisPrompt activeRel chunk
      runHeadlessPrompt fisherHome workDir prompt >>= \case
        Left err -> pure (Left (serviceUnavailable503, err))
        Right rawResp -> case parseSynthesisResponse rawResp of
          Left err -> pure (Left (unprocessableEntity422, err))
          Right (mAbs, blockMap) ->
            go (accAbs <|> mAbs) (M.union accMap blockMap) rest

resolveSynthesisModel :: Value -> Text
resolveSynthesisModel cfg =
  fromMaybe "headless-default" $
    cfgText ["fisher", "agent", "model"]
      <|> cfgText ["fisher", "autoformalize", "model"]
      <|> cfgText ["agent", "model"]
      <|> cfgText ["model", "default"]
      <|> cfgText ["model"]
  where
    cfgText p = case getPath p cfg of
      Just (String t) | not (T.null (T.strip t)) -> Just (T.strip t)
      _ -> Nothing

-- POST /api/literate/verify ---------------------------------------------

handleVerify :: LiterateEnv -> Request -> IO Response
handleVerify env r
  | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errJson "POST required"))
  | otherwise =
      jsonBodyWith maxJsonBytes r >>= \case
        Nothing -> pure (jsonResponse badRequest400 (errJson "expected JSON object body"))
        Just obj -> case textField "path" obj >>= nonEmptyText of
          Nothing -> pure (jsonResponse badRequest400 (errJson "missing 'path' field"))
          Just rawPath -> do
            let eTier = case textField "tier" obj >>= nonEmptyText of
                  Nothing -> Right TierKernel
                  Just rawTier -> parseVerificationTier rawTier
            case eTier of
              Left err -> pure (jsonResponse badRequest400 (errJson err))
              Right tier -> do
                let mFile = T.unpack <$> (textField "file" obj >>= nonEmptyText)
                loadBaseDoc env (T.unpack rawPath) mFile >>= \case
                  Left (st, err) -> pure (jsonResponse st (errJson err))
                  Right doc -> do
                    mFpBefore <- verifyFingerprint env doc
                    mParanoidCmd <-
                      if tier == TierParanoid
                        then readParanoidCmd (leHome env)
                        else pure Nothing
                    eRes <-
                      if ldIsUpload doc && tier == TierKernel
                        then verifyUploadKernel env doc
                        else verifyLiterateFile mParanoidCmd tier doc
                    case eRes of
                      Left err ->
                        let st =
                              if any
                                (`T.isInfixOf` err)
                                [ "Cannot run external"
                                , "Unclosed quote"
                                , "Trailing backslash"
                                , "Empty paranoidCommand"
                                ]
                                then badRequest400
                                else unprocessableEntity422
                         in pure (jsonResponse st (errJson err))
                      Right vr -> do
                        mFpAfter <- verifyFingerprint env doc
                        case (mFpBefore, mFpAfter) of
                          (Just fpBefore, Just fpAfter) | fpBefore == fpAfter -> do
                            let cacheKey = (ldRoot doc, ldActiveFile doc)
                            modifyMVar_ (leVerifyCache env) $ \mp ->
                              let mp' =
                                    if M.size mp >= maxVerifyCacheEntries && M.notMember cacheKey mp
                                      then M.deleteMin mp
                                      else mp
                               in pure (M.insert cacheKey (fpAfter, vr) mp')
                          _ -> pure ()
                        overlaidDoc <- overlayLiveState env (vrDoc vr)
                        pure (jsonResponse ok200 (vr {vrDoc = overlaidDoc}))

verifyUploadKernel :: LiterateEnv -> LiterateDoc -> IO (Either Text VerifyResult)
verifyUploadKernel env doc = do
  uploadMap <- readMVar (leUploads env)
  case M.lookup (ldRoot doc) uploadMap of
    Nothing ->
      pure (Left "uploaded file is no longer in cache; please upload it again")
    Just files -> do
      n <- nextSeq env
      let tmpDir = leHome env </> "literate" </> "tmp-verify" </> ("v-" <> show n)
          cleanup = void (try (removeDirectoryRecursive tmpDir) :: IO (Either IOException ()))
      bracket_ (createDirectoryIfMissing True tmpDir) cleanup $ do
        forM_ files $ \(rel, content) -> do
          let dest = tmpDir </> rel
          createDirectoryIfMissing True (takeDirectory dest)
          BS.writeFile dest (TE.encodeUtf8 content)
        canonTmpDir <- safeCanonicalize tmpDir
        let diskDoc = doc {ldRoot = tmpDir, ldIsUpload = False}
        res <- verifyLiterateFile Nothing TierKernel diskDoc
        pure $ case res of
          Left err -> Left err
          Right vr ->
            let tmpPrefixes = [normalise canonTmpDir, normalise tmpDir]
                stripTmpPrefix df =
                  let dfNorm = normalise df
                   in case [ makeRelative p dfNorm
                           | p <- tmpPrefixes
                           , (p <> "/") `isPrefixOf` dfNorm
                           ] of
                        (relDiag : _) -> relDiag
                        [] -> df
                fixDiag d = d {deFile = stripTmpPrefix (deFile d)}
                fixedDoc = (vrDoc vr) {ldRoot = ldRoot doc, ldIsUpload = True}
             in Right vr {vrDiagnostics = map fixDiag (vrDiagnostics vr), vrDoc = fixedDoc}

readParanoidCmd :: FilePath -> IO (Maybe Text)
readParanoidCmd fisherHome = do
  (cfg, _) <- loadConfigAt fisherHome
  pure $ case getPath ["fisher", "literate", "paranoidCommand"] cfg of
    Just (String t) | not (T.null (T.strip t)) -> Just (T.strip t)
    _ -> Nothing

-- POST /api/literate/interact -------------------------------------------

handleInteract :: LiterateEnv -> Request -> IO Response
handleInteract env r
  | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errJson "POST required"))
  | otherwise =
      jsonBodyWith maxJsonBytes r >>= \case
        Nothing -> pure (jsonResponse badRequest400 (errJson "expected JSON object body"))
        Just obj ->
          case ( textField "path" obj >>= nonEmptyText
               , textField "block_id" obj >>= nonEmptyText
               , textField "action" obj >>= nonEmptyText
               , textField "prompt" obj >>= nonEmptyText
               ) of
            (Nothing, _, _, _) -> pure (jsonResponse badRequest400 (errJson "missing 'path' field"))
            (_, Nothing, _, _) -> pure (jsonResponse badRequest400 (errJson "missing 'block_id' field"))
            (_, _, Nothing, _) -> pure (jsonResponse badRequest400 (errJson "missing 'action' field"))
            (_, _, _, Nothing) -> pure (jsonResponse badRequest400 (errJson "missing 'prompt' field"))
            (Just rawPath, Just blockId, Just rawAction, Just promptTxt) -> do
              let mFile = T.unpack <$> (textField "file" obj >>= nonEmptyText)
                  action = T.toLower rawAction
              case action of
                "ask" -> handleAsk env (T.unpack rawPath) mFile blockId promptTxt
                "change" -> handleChange env (T.unpack rawPath) mFile blockId promptTxt
                other ->
                  pure
                    ( jsonResponse
                        badRequest400
                        (errJson ("Unknown interact action '" <> other <> "' (expected 'ask' or 'change')"))
                    )

handleAsk :: LiterateEnv -> FilePath -> Maybe FilePath -> Text -> Text -> IO Response
handleAsk env rawPath mFile blockId question =
  loadOverlaidDoc env rawPath mFile >>= \case
    Left (st, err) -> pure (jsonResponse st (errJson err))
    Right doc -> case findBlockInDoc blockId doc of
      Nothing -> pure (jsonResponse notFound404 (errJson ("Declaration not found: " <> blockId)))
      Just blk -> do
        workDir <- resolveWorkDir env doc
        let prompt = buildAskPrompt blk question
        runHeadlessPrompt (leHome env) workDir prompt >>= \case
          Left err -> pure (jsonResponse serviceUnavailable503 (errJson err))
          Right answer ->
            pure $
              jsonResponse
                ok200
                ( object
                    [ "answer" .= answer
                    , "block_id" .= lbId blk
                    , "trust_summary" .= lbTrustSummary blk
                    ]
                )

handleChange :: LiterateEnv -> FilePath -> Maybe FilePath -> Text -> Text -> IO Response
handleChange env rawPath mFile blockId userPrompt
  | "upload:" `isPrefixOf` rawPath =
      pure
        ( jsonResponse
            badRequest400
            (errJson "Cannot stage file edits for an in-memory upload; open a file on disk instead")
        )
  | otherwise = do
      closing <- readIORef (leClosing env)
      if closing
        then pure (jsonResponse serviceUnavailable503 (errJson "Server is shutting down"))
        else
          loadBaseDoc env rawPath mFile >>= \case
            Left (st, err) -> pure (jsonResponse st (errJson err))
            Right doc
              | ldIsUpload doc ->
                  pure
                    ( jsonResponse
                        badRequest400
                        (errJson "Cannot stage file edits for an in-memory upload; open a file on disk instead")
                    )
              | otherwise -> case findBlockInDoc blockId doc of
                  Nothing -> pure (jsonResponse notFound404 (errJson ("Declaration not found: " <> blockId)))
                  Just blk -> do
                    targetPath <- activeAbsPath doc
                    canonTarget <- safeCanonicalize targetPath
                    eBytes <- try (BS.readFile canonTarget) :: IO (Either IOException BS.ByteString)
                    case eBytes of
                      Left ioErr ->
                        pure
                          ( jsonResponse
                              unprocessableEntity422
                              (errJson ("Could not read target Lean file: " <> T.pack (show ioErr)))
                          )
                      Right origBytes -> do
                        let baseSha = sha256Hex origBytes
                            origText = TE.decodeUtf8With TEE.lenientDecode origBytes
                        seqN <- nextSeq env
                        let changeId = "chg-" <> T.pack (show seqN)
                            stagedDir = leHome env </> "literate" </> "staged" </> T.unpack changeId
                            stagedPath = stagedDir </> takeFileName canonTarget
                            spec =
                              BatchSpec
                                { bsTempKey = "literate-change"
                                , bsKind = WorkTask
                                , bsTitle = "Edit " <> lbId blk <> " (" <> T.pack (ldActiveFile doc) <> ")"
                                , bsDescription =
                                    "Literate Proof Reader change request on "
                                      <> T.pack canonTarget
                                      <> " ["
                                      <> lbId blk
                                      <> " L"
                                      <> showT (lbStartLine blk)
                                      <> "-"
                                      <> showT (lbEndLine blk)
                                      <> "]: "
                                      <> userPrompt
                                , bsDomain = "literate"
                                , bsGroup = Nothing
                                , bsTarget = AssignSelf
                                , bsBlockedByExisting = []
                                , bsBlockedByBatch = []
                                , bsParentIdea = Nothing
                                , bsComputeKey = Just (T.pack canonTarget <> "#" <> lbId blk)
                                }
                        taskRes <- withTaskStore (defaultTasksDbPath (leHome env)) $ \ts -> do
                          eTids <- addTaskBatchStore ts [spec] [("literate-change", [])]
                          case eTids of
                            Left err -> pure (Left err)
                            Right [tid] -> do
                              eStarted <- startTaskStore ts tid
                              pure (either Left (const (Right tid)) eStarted)
                            Right _ -> pure (Left "Unexpected task batch result")
                        case taskRes of
                          Left err -> pure (jsonResponse unprocessableEntity422 (errJson err))
                          Right tid -> do
                            createDirectoryIfMissing True stagedDir
                            BS.writeFile stagedPath origBytes
                            doneVar <- newEmptyMVar
                            isLake <- isInsideLakeProject (ldRoot doc) canonTarget
                            let initSc =
                                  StagedChange
                                    { scChangeId = changeId
                                    , scBlockId = lbId blk
                                    , scTaskId = unTaskId tid
                                    , scRunId = Nothing
                                    , scState = "running"
                                    , scUnifiedDiff = ""
                                    , scVerifiedTier = Nothing
                                    , scVerifyPassed = Nothing
                                    , scError = Nothing
                                    }
                                initRec =
                                  StagedRecord
                                    { srChange = initSc
                                    , srRootPath = ldRoot doc
                                    , srActiveFile = ldActiveFile doc
                                    , srTargetPath = canonTarget
                                    , srStagedPath = stagedPath
                                    , srBaseSha256 = baseSha
                                    , srThreadId = Nothing
                                    , srDone = Just doneVar
                                    }
                            launched <- modifyMVar (leStaged env) $ \mp -> do
                              closingNow <- readIORef (leClosing env)
                              if closingNow
                                then pure (mp, False)
                                else mask_ $ do
                                  childTid <- forkIOWithUnmask $ \unmask ->
                                    catchJust
                                      (\e -> if e == ThreadKilled then Just () else Nothing)
                                      ( unmask $
                                          runStagedWorker
                                            env
                                            changeId
                                            tid
                                            canonTarget
                                            (ldActiveFile doc)
                                            isLake
                                            stagedDir
                                            stagedPath
                                            origText
                                            blk
                                            userPrompt
                                      )
                                      pure
                                      `finally` putMVar doneVar ()
                                  let rec = initRec {srThreadId = Just childTid}
                                  pure (M.insert changeId rec mp, True)
                            if not launched
                              then do
                                void $
                                  trySync $
                                    withTaskStore (defaultTasksDbPath (leHome env)) $ \ts ->
                                      void (cancelTaskStore ts tid "Server is shutting down")
                                cleanupStagedDir (leHome env) stagedPath
                                pure (jsonResponse serviceUnavailable503 (errJson "Server is shutting down"))
                              else
                                pure $
                                  jsonResponse
                                    ok200
                                    ( object
                                        [ "change_id" .= changeId
                                        , "task_id" .= unTaskId tid
                                        , "status" .= ("running" :: Text)
                                        ]
                                    )

runStagedWorker
  :: LiterateEnv
  -> Text
  -> TaskId
  -> FilePath
  -> FilePath
  -> Bool
  -> FilePath
  -> FilePath
  -> Text
  -> LiterateBlock
  -> Text
  -> IO ()
runStagedWorker env changeId tid canonTarget activeRel isLake stagedDir stagedPath origText blk userPrompt = do
  res <- trySync executeChange
  case res of
    Left ex -> recordFailure (T.pack (show ex))
    Right (Left errMsg) -> recordFailure errMsg
    Right (Right finalSc) -> do
      stillPresent <- M.member changeId <$> readMVar (leStaged env)
      when stillPresent $
        void $
          trySync $
            withTaskStore (defaultTasksDbPath (leHome env)) $ \ts ->
              void (completeTaskStore ts tid (Just ("Staged edit ready for " <> lbId blk)))
      modifyMVar_ (leStaged env) $ \mp ->
        pure (M.adjust (\rec -> rec {srChange = finalSc, srThreadId = Nothing}) changeId mp)
  where
    recordFailure errMsg = do
      stillPresent <- M.member changeId <$> readMVar (leStaged env)
      when stillPresent $
        void $
          trySync $
            withTaskStore (defaultTasksDbPath (leHome env)) $ \ts ->
              void (failTaskStore ts tid errMsg)
      modifyMVar_ (leStaged env) $ \mp ->
        pure $
          M.adjust
            ( \rec ->
                rec
                  { srChange = (srChange rec) {scState = "failed", scError = Just errMsg}
                  , srThreadId = Nothing
                  }
            )
            changeId
            mp

    executeChange = do
      let prompt = buildScopedChangePrompt canonTarget stagedPath blk userPrompt
      runHeadlessPrompt (leHome env) stagedDir prompt >>= \case
        Left err -> pure (Left err)
        Right respTxt -> do
          diskBytes <- BS.readFile stagedPath
          let diskTxt = TE.decodeUtf8With TEE.lenientDecode diskBytes
          mNewTxt <-
            if diskTxt /= origText
              then pure (Just diskTxt)
              else case extractLeanFence respTxt of
                Just fencedTxt | fencedTxt /= origText -> do
                  atomicWriteFile ".literate-staged.tmp" stagedPath (TE.encodeUtf8 fencedTxt)
                  pure (Just fencedTxt)
                _ -> pure Nothing
          case mNewTxt of
            Nothing ->
              pure (Left "Agent completed without modifying the staged Lean file")
            Just finalText -> do
              let diffTxt = computeUnifiedDiff activeRel origText finalText
              (vTier, vPassed) <- verifyStagedCopy env isLake stagedPath
              pure $
                Right
                  StagedChange
                    { scChangeId = changeId
                    , scBlockId = lbId blk
                    , scTaskId = unTaskId tid
                    , scRunId = Nothing
                    , scState = "ready"
                    , scUnifiedDiff = diffTxt
                    , scVerifiedTier = vTier
                    , scVerifyPassed = vPassed
                    , scError = Nothing
                    }

buildScopedChangePrompt :: FilePath -> FilePath -> LiterateBlock -> Text -> Text
buildScopedChangePrompt canonTarget stagedPath blk userPrompt =
  T.unlines
    [ "Mode: EDIT_STAGED_COPY"
    , "You are editing an isolated staged copy of a Lean 4 file in Theorem Fisher."
    , "CRITICAL: Only edit the staged copy `" <> T.pack stagedPath <> "`."
    , "NEVER modify the original repository file `" <> T.pack canonTarget <> "`."
    , "Preserve all unrelated declarations cleanly."
    , ""
    , "Target declaration: " <> lbId blk <> " (" <> lbKind blk <> ")"
    , "Lines: " <> showT (lbStartLine blk) <> "-" <> showT (lbEndLine blk)
    , "Trust summary: " <> lbTrustSummary blk
    , ""
    , "Current declaration Lean source:"
    , "```lean"
    , lbLean blk
    , "```"
    , ""
    , "User change request: " <> userPrompt
    , ""
    , "Either edit `" <> T.pack stagedPath <> "` in place, or output the complete updated file inside a single ```lean ... ``` fenced block."
    ]

extractLeanFence :: Text -> Maybe Text
extractLeanFence raw =
  let ls = T.lines (T.replace "\r\n" "\n" raw)
      fences = collect Nothing [] ls
      leanFences = [txt | (tag, txt) <- fences, "lean" `T.isPrefixOf` T.toLower tag, not (T.null (T.strip txt))]
      anyFences = [txt | (_, txt) <- fences, not (T.null (T.strip txt))]
   in case listToMaybe (reverse leanFences) <|> listToMaybe (reverse anyFences) of
        Nothing -> Nothing
        Just body ->
          let normalized = if "\n" `T.isSuffixOf` body then body else body <> "\n"
           in Just normalized
  where
    collect Nothing acc [] = reverse acc
    collect (Just (tag, buf)) acc [] =
      reverse ((tag, T.unlines (reverse buf)) : acc)
    collect Nothing acc (l : rest) =
      let s = T.stripStart l
       in case T.stripPrefix "```" s of
            Just tag -> collect (Just (T.strip tag, [])) acc rest
            Nothing -> collect Nothing acc rest
    collect (Just (tag, buf)) acc (l : rest)
      | "```" `T.isPrefixOf` T.stripStart l =
          collect Nothing ((tag, T.unlines (reverse buf)) : acc) rest
      | otherwise = collect (Just (tag, l : buf)) acc rest

isInsideLakeProject :: FilePath -> FilePath -> IO Bool
isInsideLakeProject rootPath canonTarget = do
  canonRoot <- safeCanonicalize rootPath
  isRootDir <- doesDirectoryExist canonRoot
  let rootDir = if isRootDir then canonRoot else takeDirectory canonRoot
  rootHasLake <- hasLakefileIn rootDir
  if rootHasLake
    then pure True
    else walkUp (takeDirectory canonTarget)
  where
    hasLakefileIn dir = do
      hasToml <- doesFileExist (dir </> "lakefile.toml")
      hasLean <- doesFileExist (dir </> "lakefile.lean")
      pure (hasToml || hasLean)
    walkUp dir
      | null dir = pure False
      | otherwise = do
          found <- hasLakefileIn dir
          if found
            then pure True
            else
              let parent = takeDirectory dir
               in if parent == dir
                    then pure False
                    else walkUp parent

verifyStagedCopy :: LiterateEnv -> Bool -> FilePath -> IO (Maybe VerificationTier, Maybe Bool)
verifyStagedCopy env isLake stagedPath = do
  eDoc <- buildLiterateDoc (leHome env) stagedPath Nothing
  case eDoc of
    Left _ -> pure (Nothing, Nothing)
    Right stagedDoc
      | isLake -> runStaticVerify stagedDoc
      | otherwise -> do
          mParanoidCmd <- readParanoidCmd (leHome env)
          eExt <- case mParanoidCmd of
            Just cmd -> verifyLiterateFile (Just cmd) TierParanoid stagedDoc
            Nothing -> verifyLiterateFile Nothing TierKernel stagedDoc
          case eExt of
            Right vr -> pure (Just (vrTier vr), Just (vrPassed vr))
            Left _ -> runStaticVerify stagedDoc
  where
    runStaticVerify stagedDoc = do
      eStatic <- verifyLiterateFile Nothing TierStatic stagedDoc
      pure $ case eStatic of
        Right vr -> (Just (vrTier vr), Just (vrPassed vr))
        Left _ -> (Nothing, Nothing)

-- POST /api/literate/apply ----------------------------------------------

handleApply :: LiterateEnv -> Request -> IO Response
handleApply env r
  | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errJson "POST required"))
  | otherwise =
      jsonBodyWith maxJsonBytes r >>= \case
        Nothing -> pure (jsonResponse badRequest400 (errJson "expected JSON object body"))
        Just obj -> case textField "change_id" obj >>= nonEmptyText of
          Nothing -> pure (jsonResponse badRequest400 (errJson "missing 'change_id' field"))
          Just cid -> do
            claimRes <- modifyMVar (leStaged env) $ \mp ->
              case M.lookup cid mp of
                Nothing -> pure (mp, Left (notFound404, "Unknown staged change: " <> cid))
                Just rec -> case scState (srChange rec) of
                  "running" ->
                    pure (mp, Left (conflict409, "Staged change is still running"))
                  "applying" ->
                    pure (mp, Left (conflict409, "Staged change apply already in progress"))
                  "failed" ->
                    pure (mp, Left (conflict409, fromMaybe "Staged change failed" (scError (srChange rec))))
                  prevState ->
                    let rec' = rec {srChange = (srChange rec) {scState = "applying"}}
                     in pure (M.insert cid rec' mp, Right (rec, prevState))
            case claimRes of
              Left (st, msg) -> pure (jsonResponse st (errJson msg))
              Right (rec, prevState) -> do
                let revertState =
                      modifyMVar_ (leStaged env) $ \mp ->
                        pure (M.adjust (\x -> x {srChange = (srChange x) {scState = prevState}}) cid mp)
                eStaged <- try (BS.readFile (srStagedPath rec)) :: IO (Either IOException BS.ByteString)
                case eStaged of
                  Left ioErr -> do
                    revertState
                    pure
                      ( jsonResponse
                          unprocessableEntity422
                          (errJson ("Could not read staged file: " <> T.pack (show ioErr)))
                      )
                  Right stagedBytes -> do
                    let stagedTxt = TE.decodeUtf8With TEE.lenientDecode stagedBytes
                    applyStagedFile (srTargetPath rec) (srBaseSha256 rec) stagedTxt >>= \case
                      Left err -> do
                        revertState
                        pure (jsonResponse conflict409 (errJson err))
                      Right () -> do
                        modifyMVar_ (leStaged env) (pure . M.delete cid)
                        modifyMVar_ (leVerifyCache env) $ \vmp ->
                          pure $
                            M.filterWithKey
                              ( \(rPath, aFile) _ ->
                                  not
                                    ( (rPath == srRootPath rec && normalise aFile == normalise (srActiveFile rec))
                                        || rPath == srTargetPath rec
                                        || normalise (rPath </> aFile) == srTargetPath rec
                                    )
                              )
                              vmp
                        cleanupStagedDir (leHome env) (srStagedPath rec)
                        loadOverlaidDoc env (srRootPath rec) (Just (srActiveFile rec)) >>= \case
                          Left (st, err) -> pure (jsonResponse st (errJson err))
                          Right refreshedDoc ->
                            pure $
                              jsonResponse
                                ok200
                                ( object
                                    [ "applied" .= True
                                    , "doc" .= refreshedDoc
                                    ]
                                )

-- POST /api/literate/discard --------------------------------------------

handleDiscard :: LiterateEnv -> Request -> IO Response
handleDiscard env r
  | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errJson "POST required"))
  | otherwise =
      jsonBodyWith maxJsonBytes r >>= \case
        Nothing -> pure (jsonResponse badRequest400 (errJson "expected JSON object body"))
        Just obj -> case textField "change_id" obj >>= nonEmptyText of
          Nothing -> pure (jsonResponse badRequest400 (errJson "missing 'change_id' field"))
          Just cid -> do
            mRec <- modifyMVar (leStaged env) $ \mp ->
              pure (M.delete cid mp, M.lookup cid mp)
            case mRec of
              Nothing -> pure (jsonResponse notFound404 (errJson ("Unknown staged change: " <> cid)))
              Just rec -> do
                forM_ (srThreadId rec) killThread
                forM_ (srDone rec) $ \done ->
                  void (timeout 2000000 (readMVar done))
                when (scState (srChange rec) == "running") $
                  void $
                    trySync $
                      withTaskStore (defaultTasksDbPath (leHome env)) $ \ts ->
                        void (cancelTaskStore ts (TaskId (scTaskId (srChange rec))) "Discarded by user")
                cleanupStagedDir (leHome env) (srStagedPath rec)
                pure (jsonResponse ok200 (object ["discarded" .= True]))

cleanupStagedDir :: FilePath -> FilePath -> IO ()
cleanupStagedDir fisherHome stagedPath = do
  let stagedRoot = normalise (fisherHome </> "literate" </> "staged")
      parentDir = normalise (takeDirectory stagedPath)
  whenPrefix stagedRoot parentDir $
    void (try (removeDirectoryRecursive parentDir) :: IO (Either IOException ()))
  where
    whenPrefix root dir act
      | (root <> "/") `isPrefixOf` dir = act
      | otherwise = pure ()

-- POST /api/literate/save-claim -----------------------------------------

handleSaveClaim :: LiterateEnv -> Request -> IO Response
handleSaveClaim env r
  | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errJson "POST required"))
  | otherwise =
      jsonBodyWith maxJsonBytes r >>= \case
        Nothing -> pure (jsonResponse badRequest400 (errJson "expected JSON object body"))
        Just obj ->
          case ( textField "path" obj >>= nonEmptyText
               , textField "block_id" obj >>= nonEmptyText
               , textField "answer" obj >>= nonEmptyText
               ) of
            (Nothing, _, _) -> pure (jsonResponse badRequest400 (errJson "missing 'path' field"))
            (_, Nothing, _) -> pure (jsonResponse badRequest400 (errJson "missing 'block_id' field"))
            (_, _, Nothing) -> pure (jsonResponse badRequest400 (errJson "missing 'answer' field"))
            (Just rawPath, Just blockId, Just answerTxt)
              | "upload:" `T.isPrefixOf` rawPath ->
                  pure
                    ( jsonResponse
                        badRequest400
                        (errJson "Cannot save a formal_proof claim for an in-memory upload without a file on disk")
                    )
              | otherwise -> do
                  let mFile = T.unpack <$> (textField "file" obj >>= nonEmptyText)
                      questionTxt = fromMaybe "" (textField "question" obj >>= nonEmptyText)
                  loadBaseDoc env (T.unpack rawPath) mFile >>= \case
                    Left (st, err) -> pure (jsonResponse st (errJson err))
                    Right doc -> case findBlockInDoc blockId doc of
                      Nothing -> pure (jsonResponse notFound404 (errJson ("Declaration not found: " <> blockId)))
                      Just blk ->
                        analyzePath (ldRoot doc) >>= \case
                          Left err -> pure (jsonResponse unprocessableEntity422 (errJson err))
                          Right g -> do
                            let resolvedNid = fromMaybe (lbId blk) (resolveNodeId g (lbId blk))
                            case computeTrustCone g resolvedNid of
                              Nothing ->
                                pure (jsonResponse notFound404 (errJson ("Declaration not found in forensics graph: " <> blockId)))
                              Just tc -> do
                                isDir <- doesDirectoryExist (ldRoot doc)
                                let basePath = ldRoot doc
                                    proofFile =
                                      if not isDir
                                        then basePath
                                        else case M.lookup resolvedNid (fgNodes g) of
                                          Nothing -> basePath </> ldActiveFile doc
                                          Just node ->
                                            let rel = fnFile node
                                             in if isRelative rel then basePath </> rel else rel
                                    workDir = if isDir then basePath else takeDirectory basePath
                                eBytes <- try (BS.readFile proofFile) :: IO (Either IOException BS.ByteString)
                                case eBytes of
                                  Left ioErr ->
                                    pure
                                      ( jsonResponse
                                          unprocessableEntity422
                                          (errJson ("Proof file does not exist: " <> T.pack (show ioErr)))
                                      )
                                  Right bytes -> do
                                    let digest = sha256Hex bytes
                                        flags =
                                          ["unsafe:" <> u | u <- tcUnsafes tc]
                                            <> ["native_decide:" <> n | n <- tcNativeDecides tc]
                                            <> ["classical:" <> c | c <- tcClassicals tc]
                                            <> ["alias_def:" <> k | (k, _) <- tcAliasDefs tc]
                                        fpTitle = T.take 80 ("Lean 4 trust cone: " <> tcTarget tc)
                                        fpSummary =
                                          "Lean 4 forensic trust cone for "
                                            <> tcTarget tc
                                            <> ": "
                                            <> showT (tcReachableCount tc)
                                            <> " reachable decls, "
                                            <> showT (length (tcSorries tc))
                                            <> " sorries, "
                                            <> showT (length (tcAxioms tc))
                                            <> " axioms, "
                                            <> showT (length flags)
                                            <> " flags."
                                        fpInp =
                                          FormalProofInput
                                            { fpiProver = "lean4"
                                            , fpiDeclaration = tcTarget tc
                                            , fpiFilePath = proofFile
                                            , fpiAxioms = tcAxioms tc
                                            , fpiSorryCount = length (tcSorries tc)
                                            , fpiFlags = flags
                                            , fpiSummary = fpSummary
                                            }
                                        findingTitle =
                                          let qClean = T.strip (T.replace "\n" " " questionTxt)
                                              rawTitle =
                                                if T.null qClean
                                                  then "Reader Q&A: " <> tcTarget tc
                                                  else "Q&A (" <> lbShortName blk <> "): " <> qClean
                                           in T.take 80 rawTitle
                                        findingContent =
                                          if T.null questionTxt
                                            then answerTxt
                                            else "Question: " <> questionTxt <> "\n\nAnswer: " <> answerTxt
                                    res <- withKnowledgeStore (defaultKnowledgeDbPath (leHome env)) workDir $ \ks -> do
                                      eFp <- findOrMintFormalProof ks fpTitle fpInp (tcTarget tc) digest
                                      case eFp of
                                        Left (KnowledgeError err) -> pure (Left err)
                                        Right fpRec -> do
                                          eFind <- addFinding ks findingTitle findingContent [crId fpRec] RpMedium Nothing Nothing
                                          pure $ case eFind of
                                            Left (KnowledgeError err) -> Left err
                                            Right findRec -> Right (crId fpRec, crId findRec)
                                    case res of
                                      Left err -> pure (jsonResponse unprocessableEntity422 (errJson err))
                                      Right (ClaimId fpCid, ClaimId findCid) ->
                                        pure $
                                          jsonResponse
                                            ok200
                                            ( object
                                                [ "formal_proof_claim_id" .= fpCid
                                                , "finding_claim_id" .= findCid
                                                ]
                                            )

findOrMintFormalProof
  :: KnowledgeStore
  -> Text
  -> FormalProofInput
  -> Text
  -> Text
  -> IO (Either KnowledgeError ClaimRecord)
findOrMintFormalProof ks fpTitle fpInp declId fileSha = do
  eExisting <- queryClaims ks (defaultClaimQuery {cqKind = Just KtFormalProof, cqContentPattern = Just declId})
  let mMatch = case eExisting of
        Left _ -> Nothing
        Right qr -> listToMaybe [c | c <- qrClaims qr, any (matchesProof declId fileSha) (crSources c)]
  case mMatch of
    Just existing -> pure (Right existing)
    Nothing -> captureFormalProof ks fpTitle fpInp RpHigh Nothing Nothing
  where
    matchesProof d h = \case
      CsFormalProof {csProver = "lean4", csDeclaration = cd, csProofFileSha256 = ch} ->
        cd == d && ch == h
      _ -> False

-- POST /api/literate/init-macros ----------------------------------------

handleInitMacros :: Request -> IO Response
handleInitMacros r
  | requestMethod r /= "POST" = pure (jsonResponse methodNotAllowed405 (errJson "POST required"))
  | otherwise =
      jsonBodyWith maxJsonBytes r >>= \case
        Nothing -> pure (jsonResponse badRequest400 (errJson "expected JSON object body"))
        Just obj -> case textField "dir" obj >>= nonEmptyText of
          Nothing -> pure (jsonResponse badRequest400 (errJson "missing 'dir' field"))
          Just rawDir ->
            scaffoldLiterateMacros (T.unpack rawDir) >>= \case
              Right createdPath ->
                pure $
                  jsonResponse
                    ok200
                    ( object
                        [ "created_path" .= T.pack createdPath
                        , "snippet" .= macroUsageSnippet
                        , "guide_markdown" .= literateAuthoringGuide
                        ]
                    )
              Left err
                | "FisherLiterate.lean already exists" `T.isPrefixOf` err ->
                    pure (jsonResponse conflict409 (errJson err))
                | "Could not write FisherLiterate.lean" `T.isPrefixOf` err ->
                    pure (jsonResponse internalServerError500 (errJson err))
                | otherwise ->
                    pure (jsonResponse badRequest400 (errJson err))

macroUsageSnippet :: Text
macroUsageSnippet =
  T.unlines
    [ "import FisherLiterate"
    , ""
    , "literate_spec"
    , "  english := \"Plain-English summary of what this theorem proves.\""
    , "  spec := \"Structured precondition and postcondition.\""
    , "  req := \"REQ-1\""
    , "  headline"
    , "theorem my_theorem : ... := by ..."
    ]

-- Loading & Overlay Helpers ---------------------------------------------

loadBaseDoc
  :: LiterateEnv
  -> FilePath
  -> Maybe FilePath
  -> IO (Either (Status, Text) LiterateDoc)
loadBaseDoc env rawPath mFile
  | "upload:" `isPrefixOf` rawPath = do
      mp <- readMVar (leUploads env)
      case M.lookup rawPath mp of
        Nothing ->
          pure
            ( Left
                ( notFound404
                , "uploaded file is no longer in cache; please upload it again"
                )
            )
        Just files -> do
          res <- buildLiterateDocFromFiles (leHome env) (T.pack rawPath) files mFile
          pure (either (Left . (unprocessableEntity422,)) Right res)
  | otherwise = do
      res <- buildLiterateDoc (leHome env) rawPath mFile
      pure (either (Left . (unprocessableEntity422,)) Right res)

loadOverlaidDoc
  :: LiterateEnv
  -> FilePath
  -> Maybe FilePath
  -> IO (Either (Status, Text) LiterateDoc)
loadOverlaidDoc env rawPath mFile = do
  eDoc <- loadBaseDoc env rawPath mFile
  case eDoc of
    Left err -> pure (Left err)
    Right baseDoc -> Right <$> applyAllOverlays env baseDoc

applyAllOverlays :: LiterateEnv -> LiterateDoc -> IO LiterateDoc
applyAllOverlays env baseDoc = do
  withVerify <- applyCachedVerify env baseDoc
  overlayLiveState env withVerify

verifyFingerprint :: LiterateEnv -> LiterateDoc -> IO (Maybe Text)
verifyFingerprint env doc = do
  let flagsDigest =
        sha256Hex
          ( TE.encodeUtf8
              ( T.intercalate
                  "\n"
                  [ T.pack (ffFile f)
                      <> ":"
                      <> showT (ffLine f)
                      <> ":"
                      <> fileFlagKindText (ffKind f)
                      <> ":"
                      <> ffText f
                  | f <- ldFileFlags doc
                  ]
              )
          )
      combine digest =
        Just (digest <> ":" <> docContentHash doc <> ":" <> flagsDigest)
  if ldIsUpload doc
    then do
      uploadMap <- readMVar (leUploads env)
      pure $ case M.lookup (ldRoot doc) uploadMap of
        Nothing -> Nothing
        Just files ->
          let payload =
                T.intercalate
                  "\0"
                  [ T.pack (normalise rel) <> "\0" <> content
                  | (rel, content) <- sortOn (normalise . fst) files
                  ]
           in combine (sha256Hex (TE.encodeUtf8 payload))
    else do
      absPath <- activeAbsPath doc
      eBytes <- try (BS.readFile absPath) :: IO (Either IOException BS.ByteString)
      pure $ case eBytes of
        Left _ -> Nothing
        Right bytes -> combine (sha256Hex bytes)

applyCachedVerify :: LiterateEnv -> LiterateDoc -> IO LiterateDoc
applyCachedVerify env doc = do
  mCurFp <- verifyFingerprint env doc
  case mCurFp of
    Nothing -> pure doc
    Just curFp -> do
      let cacheKey = (ldRoot doc, ldActiveFile doc)
      mp <- readMVar (leVerifyCache env)
      case M.lookup cacheKey mp of
        Nothing -> pure doc
        Just (verifiedFp, vr)
          | verifiedFp /= curFp -> pure doc
          | otherwise ->
              let vDoc = vrDoc vr
                  vBlockMap = M.fromList [(lbId vb, vb) | vb <- ldBlocks vDoc]
                  mergeBlock b = case M.lookup (lbId b) vBlockMap of
                    Nothing -> b
                    Just vb ->
                      b
                        { lbStatus = lbStatus vb
                        , lbVerificationTier = lbVerificationTier vb
                        , lbFlags = lbFlags vb
                        }
               in pure
                    doc
                      { ldVerificationTier = ldVerificationTier vDoc
                      , ldCheckerCommand = ldCheckerCommand vDoc
                      , ldBlocks = map mergeBlock (ldBlocks doc)
                      }

overlayLiveState :: LiterateEnv -> LiterateDoc -> IO LiterateDoc
overlayLiveState env doc
  | ldIsUpload doc = pure doc
  | otherwise = do
      activeAbs <- activeAbsPath doc
      canonActive <- safeCanonicalize activeAbs
      stagedMp <- readMVar (leStaged env)
      let matchingStaged =
            [ srChange rec
            | rec <- sortOn (Down . stagedPriority . srChange) (M.elems stagedMp)
            , stagedMatchesDoc doc canonActive rec
            ]
          stagedByBlock = M.fromListWith (\_new old -> old) [(scBlockId sc, sc) | sc <- matchingStaged]
      activeTasks <- loadActiveTasks (leHome env)
      let taskHasDeclMention tn =
            any (\b -> taskMentionsDecl canonActive (ldActiveFile doc) b tn) (ldBlocks doc)
          applyToBlock b =
            let mStaged = M.lookup (lbId b) stagedByBlock
                stagedRunning = fmap scState mStaged == Just "running"
                mTask = findMatchingTask canonActive (ldActiveFile doc) taskHasDeclMention b activeTasks
                isWorking = isJust mTask || stagedRunning
                agentLabel = case mTask of
                  Just tn -> Just (unTaskId (tnId tn) <> ": " <> tnTitle tn)
                  Nothing
                    | stagedRunning, Just sc <- mStaged ->
                        Just (scTaskId sc <> ": Staged edit running")
                    | otherwise -> Nothing
                status' = if isWorking then StatusAgentWorking else lbStatus b
             in b
                  { lbStatus = status'
                  , lbActiveAgent = agentLabel
                  , lbStagedChange = mStaged
                  }
      pure doc {ldBlocks = map applyToBlock (ldBlocks doc)}

stagedPriority :: StagedChange -> (Int, Int, Text)
stagedPriority sc =
  let stateRank = case scState sc of
        "running" -> 2
        "applying" -> 2
        "ready" -> 1
        _ -> 0
      numSeq = fromMaybe 0 (T.stripPrefix "chg-" (scChangeId sc) >>= readMaybe . T.unpack)
   in (stateRank, numSeq, scChangeId sc)

stagedMatchesDoc :: LiterateDoc -> FilePath -> StagedRecord -> Bool
stagedMatchesDoc doc canonActive rec =
  srTargetPath rec == canonActive
    || ( srRootPath rec == ldRoot doc
           && normalise (srActiveFile rec) == normalise (ldActiveFile doc)
       )

loadActiveTasks :: FilePath -> IO [TaskNode]
loadActiveTasks fisherHome = do
  let dbPath = defaultTasksDbPath fisherHome
  exists <- doesFileExist dbPath
  if not exists
    then pure []
    else do
      res <- trySync (withTaskStore dbPath loadTaskDag)
      pure $ case res of
        Left _ -> []
        Right dag ->
          [ tn
          | tn <- M.elems (tdTasks dag)
          , tnStatus tn `elem` [TPending, TInProgress]
          ]

findMatchingTask :: FilePath -> FilePath -> (TaskNode -> Bool) -> LiterateBlock -> [TaskNode] -> Maybe TaskNode
findMatchingTask canonActive activeRel taskHasDeclMention blk =
  listToMaybe . filter matches
  where
    matches tn = case tnComputeKey tn >>= splitHashTag of
      Just (pathPart, bidPart) ->
        (T.null pathPart || pathMatchesFile canonActive activeRel (T.unpack pathPart))
          && bidPart == lbId blk
      Nothing ->
        if taskHasDeclMention tn
          then taskMentionsDecl canonActive activeRel blk tn
          else
            lbStatus blk == StatusUnproved
              && taskMentionsFile canonActive activeRel tn

    splitHashTag ck =
      let (lhs, rhs) = T.breakOn "#" ck
       in if T.null rhs then Nothing else Just (lhs, T.drop 1 rhs)

taskMentionsDecl :: FilePath -> FilePath -> LiterateBlock -> TaskNode -> Bool
taskMentionsDecl canonActive activeRel blk tn =
  let haystack = taskHaystack tn
      fileOk = not (mentionsOtherLeanFile canonActive activeRel haystack)
   in fileOk
        && ( mentionsIdent True (lbId blk) haystack
               || mentionsIdent False (lbShortName blk) haystack
           )

taskMentionsFile :: FilePath -> FilePath -> TaskNode -> Bool
taskMentionsFile canonActive activeRel tn =
  let haystack = taskHaystack tn
      leanTokens = extractLeanTokens haystack
   in any (pathMatchesFile canonActive activeRel . T.unpack) leanTokens

taskHaystack :: TaskNode -> Text
taskHaystack tn =
  tnTitle tn
    <> "\n"
    <> tnDescription tn
    <> "\n"
    <> fromMaybe "" (tnComputeKey tn)

mentionsOtherLeanFile :: FilePath -> FilePath -> Text -> Bool
mentionsOtherLeanFile canonActive activeRel txt =
  let leanTokens = extractLeanTokens txt
   in not (null leanTokens)
        && not (any (pathMatchesFile canonActive activeRel . T.unpack) leanTokens)

extractLeanTokens :: Text -> [Text]
extractLeanTokens txt =
  [ cleaned
  | w <- T.words txt
  , let cleaned = T.dropAround (\c -> c `elem` ("()[]{}<>\"'`,:;" :: String)) w
  , ".lean" `T.isSuffixOf` cleaned
  ]

pathMatchesFile :: FilePath -> FilePath -> FilePath -> Bool
pathMatchesFile canonActive activeRel candidate =
  let candNorm = normalise candidate
      relNorm = normalise activeRel
   in candNorm == canonActive
        || candNorm == relNorm
        || takeFileName candNorm == takeFileName relNorm

mentionsIdent :: Bool -> Text -> Text -> Bool
mentionsIdent allowDotBefore ident txt
  | T.null (T.strip ident) = False
  | otherwise = any isWholeMatch (T.breakOnAll ident txt)
  where
    isWholeMatch (before, after) =
      let okBefore = case T.unsnoc before of
            Nothing -> True
            Just (_, c) -> not (isIdentChar c) && (allowDotBefore || c /= '.')
          afterIdent = T.drop (T.length ident) after
          okAfter = case T.uncons afterIdent of
            Nothing -> True
            Just (c, _) -> not (isIdentChar c) && c /= '.'
       in okBefore && okAfter
    isIdentChar c = isAlphaNum c || c == '_' || c == '\''

findBlockInDoc :: Text -> LiterateDoc -> Maybe LiterateBlock
findBlockInDoc rawId doc =
  let q = T.strip rawId
      blocks = ldBlocks doc
      exact = [b | b <- blocks, lbId b == q]
      suffix = "." <> q
      byShort = [b | b <- blocks, suffix `T.isSuffixOf` lbId b || lbShortName b == q]
   in listToMaybe exact <|> listToMaybe byShort

activeAbsPath :: LiterateDoc -> IO FilePath
activeAbsPath doc
  | ldIsUpload doc = pure (ldRoot doc </> ldActiveFile doc)
  | otherwise = do
      isDir <- doesDirectoryExist (ldRoot doc)
      pure $
        if isDir
          then ldRoot doc </> ldActiveFile doc
          else ldRoot doc

resolveWorkDir :: LiterateEnv -> LiterateDoc -> IO FilePath
resolveWorkDir env doc
  | ldIsUpload doc = pure (leHome env)
  | otherwise = do
      isDir <- doesDirectoryExist (ldRoot doc)
      pure $ if isDir then ldRoot doc else takeDirectory (ldRoot doc)

sidecarTargetFor :: LiterateEnv -> LiterateDoc -> IO FilePath
sidecarTargetFor env doc
  | ldIsUpload doc =
      pure (sidecarPathFor (leHome env) (ldRoot doc </> ldActiveFile doc) False)
  | otherwise = do
      absPath <- activeAbsPath doc
      pure (sidecarPathFor (leHome env) absPath False)

safeCanonicalize :: FilePath -> IO FilePath
safeCanonicalize p =
  either (\(_ :: IOException) -> normalise p) id <$> try (canonicalizePath p)

trySync :: IO a -> IO (Either SomeException a)
trySync act = do
  res <- try act
  case res of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | otherwise -> pure (Left ex)
    Right a -> pure (Right a)

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs
  | n <= 0 = [xs]
  | otherwise =
      let (hd, tl) = splitAt n xs
       in hd : chunksOf n tl

nonEmptyText :: Text -> Maybe Text
nonEmptyText t =
  let s = T.strip t
   in if T.null s then Nothing else Just s

showT :: (Show a) => a -> Text
showT = T.pack . show
