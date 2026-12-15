-- | SQLite-backed provenance-locked Knowledge Graph store.
--
-- Enforces the core research-integrity invariants:
--
-- * @captureFileEvidence@ checks every quote verbatim against the target file
--   within the workspace root and requires a unique match (rejecting fabricated
--   or ambiguous spans), computing exact line ranges automatically.
-- * @captureFigureFile@ hashes the image file and supports in-place revision
--   updates preserving existing @[[figure:C-...]]@ references and revision logs.
-- * @captureFormalProof@ mints verified @formal_proof@ claims from Lean / Rocq /
--   Isabelle forensic or checker outputs.
-- * @addFinding@ requires at least 2 distinct backing claims OR 1 canonical
--   @live_data@ / @formal_proof@ claim.
-- * @updateFinding@ appends new provenance sources without removing existing
--   ones, and tracks non-causal links via @related_ids@.
-- * @queryClaims@ supports either relevance-ranked natural-language @query@ OR
--   exact structural filtering with provenance-graph hop expansion (@degree@).
module Fisher.Knowledge.Store
  ( KnowledgeStore (..)
  , defaultKnowledgeDbPath
  , openKnowledgeStore
  , withKnowledgeStore
  , captureFileEvidence
  , captureFigureFile
  , captureFormalProof
  , captureRuntimeEvidence
  , addFinding
  , updateFinding
  , deleteFinding
  , getClaimById
  , getClaimRevisions
  , queryClaims
  , graphSnapshot
  , verifySpanInText
  ) where

import Control.Exception (bracket)
import Control.Monad (forM, forM_, when)
import Data.Aeson (Value, eitherDecodeStrict, encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum)
import Data.List (foldl', nub, sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Database.SQLite.Simple (Connection, Only (..))
import qualified Database.SQLite.Simple as SQL
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist)
import System.FilePath (isRelative, normalise, splitDirectories, takeDirectory, (</>))

import Fisher.Knowledge.Types
import Fisher.Sha256 (sha256Hex)

data KnowledgeStore = KnowledgeStore
  { ksConn :: !Connection
  , ksDbPath :: !FilePath
  , ksWorkspace :: !FilePath
  }

defaultKnowledgeDbPath :: FilePath -> FilePath
defaultKnowledgeDbPath fisherHome = fisherHome </> "knowledge.sqlite"

openKnowledgeStore :: FilePath -> FilePath -> IO KnowledgeStore
openKnowledgeStore dbPath workspaceRoot = do
  createDirectoryIfMissing True (takeDirectory dbPath)
  canonWs <- canonicalizePath workspaceRoot
  conn <- SQL.open dbPath
  initSchema conn
  pure (KnowledgeStore conn dbPath canonWs)

withKnowledgeStore :: FilePath -> FilePath -> (KnowledgeStore -> IO a) -> IO a
withKnowledgeStore dbPath workspaceRoot =
  bracket (openKnowledgeStore dbPath workspaceRoot) (SQL.close . ksConn)

initSchema :: Connection -> IO ()
initSchema conn = do
  SQL.execute_ conn "PRAGMA journal_mode=WAL"
  SQL.execute_ conn "PRAGMA foreign_keys=ON"
  SQL.execute_ conn "PRAGMA busy_timeout=5000"
  SQL.execute_
    conn
    "CREATE TABLE IF NOT EXISTS claims (\
    \  claim_id TEXT PRIMARY KEY,\
    \  knowledge_type TEXT NOT NULL,\
    \  title TEXT NOT NULL,\
    \  content TEXT NOT NULL,\
    \  recall_priority TEXT NOT NULL,\
    \  task_id TEXT,\
    \  session_id TEXT,\
    \  revision INTEGER NOT NULL DEFAULT 1,\
    \  created_at TEXT NOT NULL,\
    \  updated_at TEXT NOT NULL\
    \)"
  SQL.execute_
    conn
    "CREATE TABLE IF NOT EXISTS claim_sources (\
    \  id INTEGER PRIMARY KEY AUTOINCREMENT,\
    \  claim_id TEXT NOT NULL REFERENCES claims(claim_id) ON DELETE CASCADE,\
    \  source_type TEXT NOT NULL,\
    \  source_claim_id TEXT,\
    \  payload_json TEXT NOT NULL\
    \)"
  SQL.execute_ conn "CREATE INDEX IF NOT EXISTS idx_claim_sources_claim ON claim_sources(claim_id)"
  SQL.execute_ conn "CREATE INDEX IF NOT EXISTS idx_claim_sources_ref ON claim_sources(source_claim_id)"
  SQL.execute_
    conn
    "CREATE TABLE IF NOT EXISTS claim_relations (\
    \  claim_id TEXT NOT NULL REFERENCES claims(claim_id) ON DELETE CASCADE,\
    \  related_claim_id TEXT NOT NULL REFERENCES claims(claim_id) ON DELETE CASCADE,\
    \  PRIMARY KEY (claim_id, related_claim_id)\
    \)"
  SQL.execute_
    conn
    "CREATE TABLE IF NOT EXISTS claim_revisions (\
    \  id INTEGER PRIMARY KEY AUTOINCREMENT,\
    \  claim_id TEXT NOT NULL REFERENCES claims(claim_id) ON DELETE CASCADE,\
    \  revision INTEGER NOT NULL,\
    \  title TEXT NOT NULL,\
    \  content TEXT NOT NULL,\
    \  recall_priority TEXT NOT NULL,\
    \  sources_json TEXT NOT NULL,\
    \  recorded_at TEXT NOT NULL\
    \)"

isoNow :: IO Text
isoNow = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> getCurrentTime

nextClaimId :: Connection -> Text -> Text -> IO ClaimId
nextClaimId conn title content = do
  now <- isoNow
  [Only n] <- SQL.query_ conn "SELECT COUNT(*) FROM claims" :: IO [Only Int]
  let seed = TE.encodeUtf8 (now <> "|" <> T.pack (show n) <> "|" <> title <> "|" <> content)
      go salt = do
        let candidate = ClaimId ("C-" <> T.take 12 (sha256Hex (seed <> TE.encodeUtf8 (T.pack (show (salt :: Int))))))
        rows <- SQL.query conn "SELECT 1 FROM claims WHERE claim_id = ?" (Only (unClaimId candidate)) :: IO [Only Int]
        if null rows then pure candidate else go (salt + 1)
  go 0

validateTitle :: Text -> Either KnowledgeError Text
validateTitle raw =
  let t = T.strip raw
   in if T.null t
        then Left (KnowledgeError "Claim title must not be empty.")
        else
          if T.length t > 80
            then Left (KnowledgeError "Claim title exceeds maximum length of 80 characters.")
            else Right t

-- | Resolve a workspace-relative path safely, preventing traversal outside
-- the workspace root.
resolveWorkspaceFile :: FilePath -> FilePath -> IO (Either KnowledgeError (FilePath, FilePath))
resolveWorkspaceFile wsRoot rel0 = do
  let normRel = normalise rel0
      parts = splitDirectories normRel
  if not (isRelative normRel) || ".." `elem` parts
    then pure (Left (KnowledgeError ("File path must be workspace-relative without '..': " <> T.pack rel0)))
    else do
      let full = wsRoot </> normRel
      exists <- doesFileExist full
      if not exists
        then pure (Left (KnowledgeError ("File does not exist in workspace: " <> T.pack normRel)))
        else do
          canonFull <- canonicalizePath full
          let wsPrefix = T.pack (if last wsRoot == '/' then wsRoot else wsRoot <> "/")
          if canonFull == wsRoot || wsPrefix `T.isPrefixOf` T.pack canonFull
            then pure (Right (normRel, canonFull))
            else pure (Left (KnowledgeError ("Resolved file escapes workspace root: " <> T.pack rel0)))

-- | Verify that @quote@ appears verbatim and exactly once in @haystack@.
-- Returns @(startLine, endLine)@ (1-indexed, inclusive) on success.
verifySpanInText :: Text -> Text -> Either KnowledgeError (Int, Int)
verifySpanInText quote haystack
  | T.null quote = Left (KnowledgeError "Quoted content must not be empty.")
  | otherwise =
      case T.breakOnAll quote haystack of
        [] -> Left (KnowledgeError "Quoted content was not found verbatim in the file.")
        [(before, _)] ->
          let startLine = T.count "\n" before + 1
              endLine = startLine + T.count "\n" quote
           in Right (startLine, endLine)
        matches ->
          Left
            ( KnowledgeError
                ( "Quoted content matched "
                    <> T.pack (show (length matches))
                    <> " times; add surrounding context so it matches uniquely."
                )
            )

encodeSource :: ClaimSource -> Text
encodeSource = TE.decodeUtf8 . BL.toStrict . encode

decodeSource :: Text -> Maybe ClaimSource
decodeSource txt = case eitherDecodeStrict (TE.encodeUtf8 txt) of
  Right s -> Just s
  Left _ -> Nothing

sourceTypeTag :: ClaimSource -> Text
sourceTypeTag = \case
  CsClaim {} -> "claim"
  CsFileSpan {} -> "file_span"
  CsFigureFile {} -> "figure_file"
  CsFormalProof {} -> "formal_proof"
  CsRuntime {} -> "runtime"

sourceClaimRef :: ClaimSource -> Maybe Text
sourceClaimRef = \case
  CsClaim (ClaimId cid) -> Just cid
  _ -> Nothing

insertSources :: Connection -> ClaimId -> [ClaimSource] -> IO ()
insertSources conn (ClaimId cid) srcs =
  forM_ srcs $ \s ->
    SQL.execute
      conn
      "INSERT INTO claim_sources (claim_id, source_type, source_claim_id, payload_json) VALUES (?, ?, ?, ?)"
      (cid, sourceTypeTag s, sourceClaimRef s, encodeSource s)

archiveRevision :: Connection -> ClaimRecord -> IO ()
archiveRevision conn c = do
  now <- isoNow
  let srcsJson = TE.decodeUtf8 . BL.toStrict . encode $ crSources c
  SQL.execute
    conn
    "INSERT INTO claim_revisions (claim_id, revision, title, content, recall_priority, sources_json, recorded_at) VALUES (?, ?, ?, ?, ?, ?, ?)"
    (unClaimId (crId c), crRevision c, crTitle c, crContent c, renderRecallPriority (crPriority c), srcsJson, now)

-- | Capture one or more verbatim file spans as a verified @evidence@ claim.
captureFileEvidence
  :: KnowledgeStore
  -> Text
  -- ^ Short title (1..80 chars)
  -> [FileSpanInput]
  -> RecallPriority
  -> Maybe Text
  -- ^ Optional task ID
  -> Maybe Text
  -- ^ Optional session ID
  -> IO (Either KnowledgeError ClaimRecord)
captureFileEvidence ks title0 inputs prio mTask mSess =
  case validateTitle title0 of
    Left err -> pure (Left err)
    Right title
      | null inputs -> pure (Left (KnowledgeError "capture_file_evidence requires at least one file span source."))
      | otherwise -> do
          verified <- forM inputs $ \inp -> do
            rPath <- resolveWorkspaceFile (ksWorkspace ks) (fsiFilePath inp)
            case rPath of
              Left err -> pure (Left err)
              Right (relPath, fullPath) -> do
                rawBytes <- BS.readFile fullPath
                case TE.decodeUtf8' rawBytes of
                  Left _ ->
                    pure (Left (KnowledgeError ("File is not valid UTF-8 text (use capture_figure_file for images): " <> T.pack relPath)))
                  Right txt ->
                    case verifySpanInText (fsiContent inp) txt of
                      Left (KnowledgeError msg) ->
                        pure (Left (KnowledgeError (T.pack relPath <> ": " <> msg)))
                      Right (sl, el) ->
                        pure (Right (CsFileSpan relPath (fsiContent inp) (Just sl) (Just el) (fsiPage inp)))
          case sequence verified of
            Left err -> pure (Left err)
            Right srcs -> do
              let combinedContent = T.intercalate "\n---\n" [csQuote s | s@CsFileSpan {} <- srcs]
              cid <- nextClaimId (ksConn ks) title combinedContent
              now <- isoNow
              SQL.withTransaction (ksConn ks) $ do
                SQL.execute
                  (ksConn ks)
                  "INSERT INTO claims (claim_id, knowledge_type, title, content, recall_priority, task_id, session_id, revision, created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?, ?, 1, ?, ?)"
                  (unClaimId cid, renderKnowledgeType KtEvidence, title, combinedContent, renderRecallPriority prio, mTask, mSess, now, now)
                insertSources (ksConn ks) cid srcs
              pure
                ( Right
                    ClaimRecord
                      { crId = cid
                      , crKind = KtEvidence
                      , crTitle = title
                      , crContent = combinedContent
                      , crPriority = prio
                      , crTaskId = mTask
                      , crSessionId = mSess
                      , crRevision = 1
                      , crCreatedAt = now
                      , crUpdatedAt = now
                      , crSources = srcs
                      , crRelated = []
                      }
                )

-- | Capture a workspace image/SVG figure file as a @figure@ claim. Passing
-- @Just existingId@ updates the figure in place while archiving its previous
-- revision so existing @[[figure:C-...]]@ embeds stay valid.
captureFigureFile
  :: KnowledgeStore
  -> Text
  -> FilePath
  -> Maybe Text
  -- ^ Optional caption / description
  -> RecallPriority
  -> Maybe ClaimId
  -- ^ Existing figure claim ID to revise in place
  -> Maybe Text
  -> Maybe Text
  -> IO (Either KnowledgeError ClaimRecord)
captureFigureFile ks title0 relPath0 mDesc prio mExisting mTask mSess =
  case validateTitle title0 of
    Left err -> pure (Left err)
    Right title -> do
      rPath <- resolveWorkspaceFile (ksWorkspace ks) relPath0
      case rPath of
        Left err -> pure (Left err)
        Right (relPath, fullPath) -> do
          bytes <- BS.readFile fullPath
          let digest = sha256Hex bytes
              src = CsFigureFile relPath digest
              content = fromMaybe (T.pack relPath) mDesc
          now <- isoNow
          case mExisting of
            Nothing -> do
              cid <- nextClaimId (ksConn ks) title (T.pack relPath <> "|" <> digest)
              SQL.withTransaction (ksConn ks) $ do
                SQL.execute
                  (ksConn ks)
                  "INSERT INTO claims (claim_id, knowledge_type, title, content, recall_priority, task_id, session_id, revision, created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?, ?, 1, ?, ?)"
                  (unClaimId cid, renderKnowledgeType KtFigure, title, content, renderRecallPriority prio, mTask, mSess, now, now)
                insertSources (ksConn ks) cid [src]
              pure
                ( Right
                    ClaimRecord
                      { crId = cid
                      , crKind = KtFigure
                      , crTitle = title
                      , crContent = content
                      , crPriority = prio
                      , crTaskId = mTask
                      , crSessionId = mSess
                      , crRevision = 1
                      , crCreatedAt = now
                      , crUpdatedAt = now
                      , crSources = [src]
                      , crRelated = []
                      }
                )
            Just existingId -> do
              mCur <- getClaimById ks existingId
              case mCur of
                Nothing -> pure (Left (KnowledgeError ("Figure claim not found: " <> unClaimId existingId)))
                Just cur
                  | crKind cur /= KtFigure ->
                      pure (Left (KnowledgeError ("Claim " <> unClaimId existingId <> " is not a figure claim.")))
                  | otherwise -> do
                      let newRev = crRevision cur + 1
                      SQL.withTransaction (ksConn ks) $ do
                        archiveRevision (ksConn ks) cur
                        SQL.execute
                          (ksConn ks)
                          "UPDATE claims SET title = ?, content = ?, recall_priority = ?, revision = ?, updated_at = ? WHERE claim_id = ?"
                          (title, content, renderRecallPriority prio, newRev, now, unClaimId existingId)
                        SQL.execute (ksConn ks) "DELETE FROM claim_sources WHERE claim_id = ?" (Only (unClaimId existingId))
                        insertSources (ksConn ks) existingId [src]
                      pure
                        ( Right
                            cur
                              { crTitle = title
                              , crContent = content
                              , crPriority = prio
                              , crRevision = newRev
                              , crUpdatedAt = now
                              , crSources = [src]
                              }
                        )

-- | Mint a verified @formal_proof@ claim from a theorem prover check or
-- forensic trust-cone audit.
captureFormalProof
  :: KnowledgeStore
  -> Text
  -> FormalProofInput
  -> RecallPriority
  -> Maybe Text
  -> Maybe Text
  -> IO (Either KnowledgeError ClaimRecord)
captureFormalProof ks title0 inp prio mTask mSess =
  case validateTitle title0 of
    Left err -> pure (Left err)
    Right title -> do
      let fp0 = fpiFilePath inp
      -- Allow either workspace-relative or existing absolute file paths for
      -- Lean files audited via `fisher forensics <path>`.
      mBytes <- do
        exDirect <- doesFileExist fp0
        if exDirect
          then Just . (fp0,) <$> BS.readFile fp0
          else do
            let joined = ksWorkspace ks </> fp0
            exJoined <- doesFileExist joined
            if exJoined
              then Just . (fp0,) <$> BS.readFile joined
              else pure Nothing
      case mBytes of
        Nothing -> pure (Left (KnowledgeError ("Proof file does not exist: " <> T.pack fp0)))
        Just (recordedPath, bytes) -> do
          let digest = sha256Hex bytes
              src =
                CsFormalProof
                  { csProver = fpiProver inp
                  , csDeclaration = fpiDeclaration inp
                  , csProofFile = recordedPath
                  , csProofFileSha256 = digest
                  , csAxioms = fpiAxioms inp
                  , csSorryCount = fpiSorryCount inp
                  , csFlags = fpiFlags inp
                  }
              content =
                if T.null (T.strip (fpiSummary inp))
                  then
                    fpiProver inp
                      <> " "
                      <> fpiDeclaration inp
                      <> " ("
                      <> T.pack (show (fpiSorryCount inp))
                      <> " sorries, "
                      <> T.pack (show (length (fpiAxioms inp)))
                      <> " axioms, "
                      <> T.pack (show (length (fpiFlags inp)))
                      <> " flags)"
                  else T.strip (fpiSummary inp)
          cid <- nextClaimId (ksConn ks) title (fpiDeclaration inp <> "|" <> digest)
          now <- isoNow
          SQL.withTransaction (ksConn ks) $ do
            SQL.execute
              (ksConn ks)
              "INSERT INTO claims (claim_id, knowledge_type, title, content, recall_priority, task_id, session_id, revision, created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?, ?, 1, ?, ?)"
              (unClaimId cid, renderKnowledgeType KtFormalProof, title, content, renderRecallPriority prio, mTask, mSess, now, now)
            insertSources (ksConn ks) cid [src]
          pure
            ( Right
                ClaimRecord
                  { crId = cid
                  , crKind = KtFormalProof
                  , crTitle = title
                  , crContent = content
                  , crPriority = prio
                  , crTaskId = mTask
                  , crSessionId = mSess
                  , crRevision = 1
                  , crCreatedAt = now
                  , crUpdatedAt = now
                  , crSources = [src]
                  , crRelated = []
                  }
            )

-- | Record a runtime-captured scalar or canonical table claim (intended for
-- trusted runtime SDK / internal evaluation callers, never raw prose tools).
captureRuntimeEvidence
  :: KnowledgeStore
  -> KnowledgeType
  -- ^ @KtEvidence@ (scalar) or @KtLiveData@ (canonical table)
  -> Text
  -> Text
  -> Text
  -> Value
  -> RecallPriority
  -> Maybe Text
  -> Maybe Text
  -> IO (Either KnowledgeError ClaimRecord)
captureRuntimeEvidence ks kind title0 content label val prio mTask mSess =
  case validateTitle title0 of
    Left err -> pure (Left err)
    Right title
      | kind /= KtEvidence && kind /= KtLiveData ->
          pure (Left (KnowledgeError "captureRuntimeEvidence only accepts evidence or live_data kinds."))
      | otherwise -> do
          let src = CsRuntime (renderKnowledgeType kind) label val
          cid <- nextClaimId (ksConn ks) title (label <> "|" <> content)
          now <- isoNow
          SQL.withTransaction (ksConn ks) $ do
            SQL.execute
              (ksConn ks)
              "INSERT INTO claims (claim_id, knowledge_type, title, content, recall_priority, task_id, session_id, revision, created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?, ?, 1, ?, ?)"
              (unClaimId cid, renderKnowledgeType kind, title, content, renderRecallPriority prio, mTask, mSess, now, now)
            insertSources (ksConn ks) cid [src]
          pure
            ( Right
                ClaimRecord
                  { crId = cid
                  , crKind = kind
                  , crTitle = title
                  , crContent = content
                  , crPriority = prio
                  , crTaskId = mTask
                  , crSessionId = mSess
                  , crRevision = 1
                  , crCreatedAt = now
                  , crUpdatedAt = now
                  , crSources = [src]
                  , crRelated = []
                  }
            )

-- | Create a synthesized @finding@ claim backed by existing claims in the
-- Knowledge Graph. Requires either >= 2 distinct backing claims OR 1 canonical
-- @live_data@ / @formal_proof@ claim.
addFinding
  :: KnowledgeStore
  -> Text
  -> Text
  -> [ClaimId]
  -> RecallPriority
  -> Maybe Text
  -> Maybe Text
  -> IO (Either KnowledgeError ClaimRecord)
addFinding ks title0 content0 sourceIds0 prio mTask mSess =
  case validateTitle title0 of
    Left err -> pure (Left err)
    Right title -> do
      let content = T.strip content0
          distinctIds = nub sourceIds0
      if T.null content
        then pure (Left (KnowledgeError "Finding content must not be empty."))
        else
          if null distinctIds
            then pure (Left (KnowledgeError "Findings require at least 2 distinct claim sources, or 1 canonical live_data/formal_proof source."))
            else do
              resolved <- forM distinctIds $ \sid -> do
                mc <- getClaimById ks sid
                pure (sid, mc)
              let missing = [unClaimId sid | (sid, Nothing) <- resolved]
                  found = [c | (_, Just c) <- resolved]
                  hasSingleCanonical =
                    case found of
                      [c] -> crKind c == KtLiveData || crKind c == KtFormalProof
                      _ -> False
              if not (null missing)
                then pure (Left (KnowledgeError ("Referenced source claim(s) not found: " <> T.intercalate ", " missing)))
                else
                  if length distinctIds < 2 && not hasSingleCanonical
                    then
                      pure
                        ( Left
                            ( KnowledgeError
                                "Findings require at least 2 distinct claim sources (or 1 canonical live_data / formal_proof source)."
                            )
                        )
                    else do
                      let srcs = map CsClaim distinctIds
                      cid <- nextClaimId (ksConn ks) title content
                      now <- isoNow
                      SQL.withTransaction (ksConn ks) $ do
                        SQL.execute
                          (ksConn ks)
                          "INSERT INTO claims (claim_id, knowledge_type, title, content, recall_priority, task_id, session_id, revision, created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?, ?, 1, ?, ?)"
                          (unClaimId cid, renderKnowledgeType KtFinding, title, content, renderRecallPriority prio, mTask, mSess, now, now)
                        insertSources (ksConn ks) cid srcs
                      pure
                        ( Right
                            ClaimRecord
                              { crId = cid
                              , crKind = KtFinding
                              , crTitle = title
                              , crContent = content
                              , crPriority = prio
                              , crTaskId = mTask
                              , crSessionId = mSess
                              , crRevision = 1
                              , crCreatedAt = now
                              , crUpdatedAt = now
                              , crSources = srcs
                              , crRelated = []
                              }
                        )

-- | Update an existing finding's text, title, or priority, append additional
-- provenance sources (existing sources are never removed), and link non-causal
-- related claims.
updateFinding
  :: KnowledgeStore
  -> ClaimId
  -> Maybe Text
  -- ^ Optional new title
  -> Maybe Text
  -- ^ Optional new content
  -> Maybe RecallPriority
  -> [ClaimId]
  -- ^ Additional provenance source claim IDs to append
  -> [ClaimId]
  -- ^ Non-causal related claim IDs to link
  -> IO (Either KnowledgeError ClaimRecord)
updateFinding ks cid mTitle mContent mPrio addSrcs0 addRel0 = do
  mCur <- getClaimById ks cid
  case mCur of
    Nothing -> pure (Left (KnowledgeError ("Finding not found: " <> unClaimId cid)))
    Just cur
      | crKind cur /= KtFinding ->
          pure (Left (KnowledgeError ("Claim " <> unClaimId cid <> " is not a finding.")))
      | otherwise -> do
          let eTitle = maybe (Right (crTitle cur)) validateTitle mTitle
              newContent = maybe (crContent cur) T.strip mContent
              newPrio = fromMaybe (crPriority cur) mPrio
              addSrcs = nub (filter (/= cid) addSrcs0)
              addRel = nub (filter (/= cid) addRel0)
          case eTitle of
            Left err -> pure (Left err)
            Right newTitle
              | T.null newContent -> pure (Left (KnowledgeError "Finding content must not be empty."))
              | otherwise -> do
                  missingSrcs <- filterM' (\s -> isJust <$> getClaimById ks s) addSrcs
                  missingRel <- filterM' (\s -> isJust <$> getClaimById ks s) addRel
                  if not (null missingSrcs)
                    then pure (Left (KnowledgeError ("Additional source claim(s) not found: " <> T.intercalate ", " (map unClaimId missingSrcs))))
                    else
                      if not (null missingRel)
                        then pure (Left (KnowledgeError ("Related claim(s) not found: " <> T.intercalate ", " (map unClaimId missingRel))))
                        else do
                          let existingSrcIds = [s | CsClaim s <- crSources cur]
                              freshSrcIds = filter (`notElem` existingSrcIds) addSrcs
                              freshSrcs = map CsClaim freshSrcIds
                              newRev = crRevision cur + 1
                          now <- isoNow
                          SQL.withTransaction (ksConn ks) $ do
                            archiveRevision (ksConn ks) cur
                            SQL.execute
                              (ksConn ks)
                              "UPDATE claims SET title = ?, content = ?, recall_priority = ?, revision = ?, updated_at = ? WHERE claim_id = ?"
                              (newTitle, newContent, renderRecallPriority newPrio, newRev, now, unClaimId cid)
                            insertSources (ksConn ks) cid freshSrcs
                            forM_ addRel $ \(ClaimId rid) ->
                              SQL.execute
                                (ksConn ks)
                                "INSERT OR IGNORE INTO claim_relations (claim_id, related_claim_id) VALUES (?, ?)"
                                (unClaimId cid, rid)
                          mUpdated <- getClaimById ks cid
                          pure (maybe (Left (KnowledgeError "Failed to reload updated finding.")) Right mUpdated)
  where
    filterM' check xs = do
      pairs <- forM xs $ \x -> (x,) <$> check x
      pure [x | (x, ok) <- pairs, not ok]

-- | Delete a finding claim. Rejects deletion if other findings cite it unless
-- @force@ is @True@.
deleteFinding :: KnowledgeStore -> ClaimId -> Bool -> IO (Either KnowledgeError Bool)
deleteFinding ks cid force = do
  mCur <- getClaimById ks cid
  case mCur of
    Nothing -> pure (Left (KnowledgeError ("Finding not found: " <> unClaimId cid)))
    Just cur
      | crKind cur /= KtFinding ->
          pure (Left (KnowledgeError ("Claim " <> unClaimId cid <> " is not a finding and cannot be deleted via delete_finding.")))
      | otherwise -> do
          dependents <-
            SQL.query
              (ksConn ks)
              "SELECT DISTINCT claim_id FROM claim_sources WHERE source_claim_id = ?"
              (Only (unClaimId cid)) :: IO [Only Text]
          if not (null dependents) && not force
            then
              pure
                ( Left
                    ( KnowledgeError
                        ( "Cannot delete finding "
                            <> unClaimId cid
                            <> ": cited by "
                            <> T.intercalate ", " [d | Only d <- dependents]
                        )
                    )
                )
            else do
              SQL.execute (ksConn ks) "DELETE FROM claims WHERE claim_id = ?" (Only (unClaimId cid))
              pure (Right True)

-- | Load a single claim with all of its sources and related IDs.
getClaimById :: KnowledgeStore -> ClaimId -> IO (Maybe ClaimRecord)
getClaimById ks (ClaimId cid) = do
  rows <-
    SQL.query
      (ksConn ks)
      "SELECT claim_id, knowledge_type, title, content, recall_priority, task_id, session_id, revision, created_at, updated_at FROM claims WHERE claim_id = ?"
      (Only cid)
      :: IO [(Text, Text, Text, Text, Text, Maybe Text, Maybe Text, Int, Text, Text)]
  case rows of
    [r] -> Just <$> hydrateRow (ksConn ks) r
    _ -> pure Nothing

getClaimRevisions :: KnowledgeStore -> ClaimId -> IO [ClaimRevision]
getClaimRevisions ks (ClaimId cid) = do
  rows <-
    SQL.query
      (ksConn ks)
      "SELECT revision, title, content, recall_priority, sources_json, recorded_at FROM claim_revisions WHERE claim_id = ? ORDER BY revision ASC"
      (Only cid)
      :: IO [(Int, Text, Text, Text, Text, Text)]
  pure
    [ ClaimRevision
        { rvRevision = rev
        , rvTitle = title
        , rvContent = content
        , rvPriority = either (const RpLow) id (parseRecallPriority prio)
        , rvSources = case eitherDecodeStrict (TE.encodeUtf8 sjson) of
            Right xs -> xs
            Left _ -> []
        , rvRecordedAt = ts
        }
    | (rev, title, content, prio, sjson, ts) <- rows
    ]

hydrateRow
  :: Connection
  -> (Text, Text, Text, Text, Text, Maybe Text, Maybe Text, Int, Text, Text)
  -> IO ClaimRecord
hydrateRow conn (cid, ktxt, title, content, ptxt, mTask, mSess, rev, createdAt, updatedAt) = do
  srcRows <-
    SQL.query
      conn
      "SELECT payload_json FROM claim_sources WHERE claim_id = ? ORDER BY id ASC"
      (Only cid) :: IO [Only Text]
  relRows <-
    SQL.query
      conn
      "SELECT related_claim_id FROM claim_relations WHERE claim_id = ? UNION SELECT claim_id FROM claim_relations WHERE related_claim_id = ?"
      (cid, cid) :: IO [Only Text]
  pure
    ClaimRecord
      { crId = ClaimId cid
      , crKind = either (const KtEvidence) id (parseKnowledgeType ktxt)
      , crTitle = title
      , crContent = content
      , crPriority = either (const RpLow) id (parseRecallPriority ptxt)
      , crTaskId = mTask
      , crSessionId = mSess
      , crRevision = rev
      , crCreatedAt = createdAt
      , crUpdatedAt = updatedAt
      , crSources = mapMaybe (\(Only j) -> decodeSource j) srcRows
      , crRelated = nub [ClaimId r | Only r <- relRows]
      }

loadAllClaims :: Connection -> IO [ClaimRecord]
loadAllClaims conn = do
  rows <-
    SQL.query_
      conn
      "SELECT claim_id, knowledge_type, title, content, recall_priority, task_id, session_id, revision, created_at, updated_at FROM claims ORDER BY created_at ASC, claim_id ASC"
      :: IO [(Text, Text, Text, Text, Text, Maybe Text, Maybe Text, Int, Text, Text)]
  mapM (hydrateRow conn) rows

-- | Dual-mode query over the Knowledge Graph:
--
-- * Natural-language @cqQuery@ ranks claims by token overlap (with title and
--   @recall_priority@ boosts) and cannot be combined with structural filters.
-- * Structural mode filters by IDs, kind, task, session, content substring,
--   and minimum priority, optionally expanding provenance neighbors via
--   @cqDegree@ (@0@ = none, @1@ = 1-hop, @-1@ = full connected component when
--   @cqClaimIds@ is specified).
queryClaims :: KnowledgeStore -> ClaimQuery -> IO (Either KnowledgeError QueryResult)
queryClaims ks q = do
  let hasStructural =
        isJust (cqClaimIds q)
          || isJust (cqKind q)
          || isJust (cqTaskId q)
          || isJust (cqSessionId q)
          || isJust (cqContentPattern q)
          || isJust (cqMinPriority q)
          || cqDegree q /= 0
  case cqQuery q of
    Just qtxt | not (T.null (T.strip qtxt)) && hasStructural ->
      pure (Left (KnowledgeError "get_claims: `query` cannot be combined with structural filters or `degree`."))
    Just qtxt | not (T.null (T.strip qtxt)) -> do
      allClaims <- loadAllClaims (ksConn ks)
      let terms = tokenize qtxt
          scored =
            sortBy
              (comparing (Down . fst) <> comparing (Down . priorityRank . crPriority . snd))
              [ (sc, c)
              | c <- allClaims
              , let sc = scoreClaim terms c
              , sc > 0
              ]
          matched = map snd scored
      pure (Right (capResults matched))
    _ -> do
      allClaims <- loadAllClaims (ksConn ks)
      let byId = Map.fromList [(crId c, c) | c <- allClaims]
          baseMatches = filter (matchesFilters q) allClaims
          seedIds = Set.fromList (map crId baseMatches)
          effectiveDegree =
            if cqDegree q < 0 && not (isJust (cqClaimIds q))
              then 0
              else cqDegree q
          expandedIds = expandGraph allClaims seedIds effectiveDegree
          finalList =
            [ c
            | c <- allClaims
            , crId c `Set.member` expandedIds
            ]
      _ <- pure byId
      pure (Right (capResults finalList))
  where
    capResults xs =
      let total = length xs
       in if total <= 100
            then QueryResult xs total False Nothing
            else
              QueryResult
                (drop (total - 100) xs)
                total
                True
                (Just ("Matched " <> T.pack (show total) <> " claims; returning the 100 most recent."))

matchesFilters :: ClaimQuery -> ClaimRecord -> Bool
matchesFilters q c =
  maybe True (\ids -> crId c `elem` ids) (cqClaimIds q)
    && maybe True (== crKind c) (cqKind q)
    && maybe True (\tid -> crTaskId c == Just tid) (cqTaskId q)
    && maybe True (\sid -> crSessionId c == Just sid) (cqSessionId q)
    && maybe True (\pat -> T.toLower pat `T.isInfixOf` T.toLower (crTitle c <> "\n" <> crContent c)) (cqContentPattern q)
    && maybe True (\mp -> priorityRank (crPriority c) >= priorityRank mp) (cqMinPriority q)

expandGraph :: [ClaimRecord] -> Set ClaimId -> Int -> Set ClaimId
expandGraph allClaims seeds deg
  | deg == 0 || Set.null seeds = seeds
  | otherwise =
      let adj = buildUndirectedAdj allClaims
          step frontier visited =
            let nexts = Set.unions [Map.findWithDefault Set.empty u adj | u <- Set.toList frontier]
             in Set.difference nexts visited
          go 0 _ visited = visited
          go remaining frontier visited
            | Set.null frontier = visited
            | otherwise =
                let nxt = step frontier visited
                    visited' = Set.union visited nxt
                 in go (if remaining < 0 then -1 else remaining - 1) nxt visited'
       in go deg seeds seeds

buildUndirectedAdj :: [ClaimRecord] -> Map ClaimId (Set ClaimId)
buildUndirectedAdj claims =
  foldl' addClaim Map.empty claims
  where
    addPair a b m =
      Map.insertWith Set.union a (Set.singleton b)
        . Map.insertWith Set.union b (Set.singleton a)
        $ m
    addClaim m c =
      let cid = crId c
          srcIds = [s | CsClaim s <- crSources c]
          m1 = foldl' (\acc s -> addPair cid s acc) m srcIds
       in foldl' (\acc r -> addPair cid r acc) m1 (crRelated c)

tokenize :: Text -> [Text]
tokenize =
  filter (\w -> T.length w >= 2)
    . T.words
    . T.map (\ch -> if isAlphaNum ch then ch else ' ')
    . T.toLower

scoreClaim :: [Text] -> ClaimRecord -> Int
scoreClaim terms c =
  let titleLow = T.toLower (crTitle c)
      bodyLow = T.toLower (crContent c)
      srcLow = T.toLower (T.unwords (map sourceSearchText (crSources c)))
      termScore t =
        (if t `T.isInfixOf` titleLow then 4 else 0)
          + (if t `T.isInfixOf` bodyLow then 2 else 0)
          + (if t `T.isInfixOf` srcLow then 1 else 0)
      base = sum (map termScore terms)
   in if base == 0 then 0 else base * 10 + priorityRank (crPriority c) * 3

sourceSearchText :: ClaimSource -> Text
sourceSearchText = \case
  CsClaim (ClaimId cid) -> cid
  CsFileSpan fp q _ _ _ -> T.pack fp <> " " <> q
  CsFigureFile fp _ -> T.pack fp
  CsFormalProof prv decl fp _ ax _ flg ->
    T.unwords ([prv, decl, T.pack fp] <> ax <> flg)
  CsRuntime rk rl _ -> rk <> " " <> rl

-- | Export the complete Knowledge Graph snapshot (nodes, directed provenance
-- edges, undirected related edges, and summary counts) for UI visualization.
graphSnapshot :: KnowledgeStore -> IO KnowledgeGraphSnapshot
graphSnapshot ks = do
  claims <- loadAllClaims (ksConn ks)
  let provEdges =
        [ KnowledgeEdge srcId (crId c) "supports"
        | c <- claims
        , CsClaim srcId <- crSources c
        ]
      relEdges =
        nub
          [ KnowledgeEdge (min a b) (max a b) "related"
          | c <- claims
          , let a = crId c
          , b <- crRelated c
          , a /= b
          ]
      byKind =
        foldl'
          (\m c -> Map.insertWith (+) (renderKnowledgeType (crKind c)) 1 m)
          Map.empty
          claims
      byPrio =
        foldl'
          (\m c -> Map.insertWith (+) (renderRecallPriority (crPriority c)) 1 m)
          Map.empty
          claims
  when False (pure ())
  pure
    KnowledgeGraphSnapshot
      { kgsClaims = claims
      , kgsEdges = provEdges <> relEdges
      , kgsCountByKind = byKind
      , kgsCountByPriority = byPrio
      }
