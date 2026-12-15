{-# LANGUAGE DataKinds #-}

-- | Persistent SQLite store for Theorem Fisher's Idea Graph and Work DAG,
-- built directly on 'Fisher.Task.Types' and 'Fisher.Task.Dag' with typed
-- required-evidence slots (linked to Phase 1 Knowledge Graph claims) and
-- shared multi-agent task notes.
module Fisher.Task.Store
  ( TaskStore (..)
  , EvidenceSlotType (..)
  , renderEvidenceSlotType
  , parseEvidenceSlotType
  , EvidenceSlotSpec (..)
  , EvidenceSlotStatus (..)
  , EvidenceSlot (..)
  , TaskNote (..)
  , TaskStoreSnapshot (..)
  , defaultTasksDbPath
  , openTaskStore
  , withTaskStore
  , loadTaskDag
  , addTaskBatchStore
  , createWorkAgentStore
  , startTaskStore
  , completeTaskStore
  , failTaskStore
  , cancelTaskStore
  , editPlannedTaskStore
  , fillEvidenceSlotStore
  , skipEvidenceSlotStore
  , addTaskNoteStore
  , createTaskGroupStore
  , snapshotTaskStore
  , renderTaskError
  ) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict, encode, object, withObject, withText, (.:), (.:?), (.=))
import qualified Data.ByteString.Lazy as BL
import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Database.SQLite.Simple (Connection, Only (..))
import qualified Database.SQLite.Simple as SQL
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))

import Fisher.Role (Role (..), roleName)
import Fisher.Task.Dag
import Fisher.Task.Types

data TaskStore = TaskStore
  { tsConn :: !Connection
  , tsDbPath :: !FilePath
  }

defaultTasksDbPath :: FilePath -> FilePath
defaultTasksDbPath fisherHome = fisherHome </> "tasks.sqlite"

-- | Allowed primitive/homogeneous-list types for required evidence slots.
-- Structured JSON blobs are intentionally excluded.
data EvidenceSlotType
  = EstInt
  | EstFloat
  | EstStr
  | EstBool
  | EstListInt
  | EstListFloat
  | EstListStr
  | EstListBool
  deriving (Eq, Ord, Show, Enum, Bounded)

renderEvidenceSlotType :: EvidenceSlotType -> Text
renderEvidenceSlotType = \case
  EstInt -> "int"
  EstFloat -> "float"
  EstStr -> "str"
  EstBool -> "bool"
  EstListInt -> "list[int]"
  EstListFloat -> "list[float]"
  EstListStr -> "list[str]"
  EstListBool -> "list[bool]"

parseEvidenceSlotType :: Text -> Either Text EvidenceSlotType
parseEvidenceSlotType raw = case T.toLower (T.strip raw) of
  "int" -> Right EstInt
  "float" -> Right EstFloat
  "str" -> Right EstStr
  "bool" -> Right EstBool
  "list[int]" -> Right EstListInt
  "list[float]" -> Right EstListFloat
  "list[str]" -> Right EstListStr
  "list[bool]" -> Right EstListBool
  other -> Left ("Invalid required evidence type: " <> other <> " (expected int, float, str, bool, or list[...])")

instance ToJSON EvidenceSlotType where
  toJSON = toJSON . renderEvidenceSlotType

instance FromJSON EvidenceSlotType where
  parseJSON = withText "EvidenceSlotType" $ either (fail . T.unpack) pure . parseEvidenceSlotType

data EvidenceSlotSpec = EvidenceSlotSpec
  { essName :: !Text
  , essType :: !EvidenceSlotType
  , essDescription :: !(Maybe Text)
  }
  deriving (Eq, Show)

instance ToJSON EvidenceSlotSpec where
  toJSON s =
    object
      [ "name" .= essName s
      , "type" .= essType s
      , "description" .= essDescription s
      ]

instance FromJSON EvidenceSlotSpec where
  parseJSON = withObject "EvidenceSlotSpec" $ \o ->
    EvidenceSlotSpec <$> o .: "name" <*> o .: "type" <*> o .:? "description"

data EvidenceSlotStatus
  = SlotPending
  | SlotFilled !Text
  -- ^ Backing Knowledge Graph @ClaimId@ (e.g. @C-...@)
  | SlotSkipped !Text
  -- ^ Explicit non-empty reason
  deriving (Eq, Show)

data EvidenceSlot = EvidenceSlot
  { esTaskId :: !TaskId
  , esName :: !Text
  , esType :: !EvidenceSlotType
  , esDescription :: !(Maybe Text)
  , esStatus :: !EvidenceSlotStatus
  }
  deriving (Eq, Show)

instance ToJSON EvidenceSlot where
  toJSON s =
    let statusFields = case esStatus s of
          SlotPending -> ["status" .= ("pending" :: Text)]
          SlotFilled cid -> ["status" .= ("filled" :: Text), "claim_id" .= cid]
          SlotSkipped reason -> ["status" .= ("skipped" :: Text), "skip_reason" .= reason]
     in object $
          [ "task_id" .= esTaskId s
          , "name" .= esName s
          , "type" .= esType s
          , "description" .= esDescription s
          ]
            <> statusFields

data TaskNote = TaskNote
  { tnoteId :: !Int
  , tnoteTaskId :: !TaskId
  , tnoteAuthor :: !Text
  , tnoteBody :: !Text
  , tnoteCreatedAt :: !Text
  }
  deriving (Eq, Show)

instance ToJSON TaskNote where
  toJSON n =
    object
      [ "id" .= tnoteId n
      , "task_id" .= tnoteTaskId n
      , "author" .= tnoteAuthor n
      , "body" .= tnoteBody n
      , "created_at" .= tnoteCreatedAt n
      ]

data TaskStoreSnapshot = TaskStoreSnapshot
  { tssDag :: !TaskDag
  , tssReadyIds :: ![TaskId]
  , tssEvidence :: !(Map TaskId [EvidenceSlot])
  , tssNotes :: !(Map TaskId [TaskNote])
  , tssCountsByStatus :: !(Map Text Int)
  , tssCountsByKind :: !(Map Text Int)
  }
  deriving (Eq, Show)

instance ToJSON TaskStoreSnapshot where
  toJSON s =
    object
      [ "tasks" .= Map.elems (tdTasks (tssDag s))
      , "agents" .= Map.elems (tdAgents (tssDag s))
      , "groups" .= Map.elems (tdGroups (tssDag s))
      , "ready_ids" .= tssReadyIds s
      , "evidence_slots" .= tssEvidence s
      , "notes" .= tssNotes s
      , "counts_by_status" .= tssCountsByStatus s
      , "counts_by_kind" .= tssCountsByKind s
      ]

openTaskStore :: FilePath -> IO TaskStore
openTaskStore dbPath = do
  createDirectoryIfMissing True (takeDirectory dbPath)
  conn <- SQL.open dbPath
  initSchema conn
  pure (TaskStore conn dbPath)

withTaskStore :: FilePath -> (TaskStore -> IO a) -> IO a
withTaskStore dbPath = bracket (openTaskStore dbPath) (SQL.close . tsConn)

initSchema :: Connection -> IO ()
initSchema conn = do
  SQL.execute_ conn "PRAGMA journal_mode=WAL"
  SQL.execute_ conn "PRAGMA foreign_keys=ON"
  SQL.execute_ conn "PRAGMA busy_timeout=5000"
  SQL.execute_
    conn
    "CREATE TABLE IF NOT EXISTS dag_state (\
    \  id INTEGER PRIMARY KEY CHECK (id = 1),\
    \  dag_json TEXT NOT NULL,\
    \  updated_at REAL NOT NULL\
    \)"
  SQL.execute_
    conn
    "CREATE TABLE IF NOT EXISTS task_evidence_slots (\
    \  task_id TEXT NOT NULL,\
    \  var_name TEXT NOT NULL,\
    \  var_type TEXT NOT NULL,\
    \  description TEXT,\
    \  status TEXT NOT NULL DEFAULT 'pending',\
    \  claim_id TEXT,\
    \  skip_reason TEXT,\
    \  PRIMARY KEY (task_id, var_name)\
    \)"
  SQL.execute_
    conn
    "CREATE TABLE IF NOT EXISTS task_notes (\
    \  id INTEGER PRIMARY KEY AUTOINCREMENT,\
    \  task_id TEXT NOT NULL,\
    \  author TEXT NOT NULL,\
    \  body TEXT NOT NULL,\
    \  created_at TEXT NOT NULL\
    \)"
  SQL.execute_ conn "CREATE INDEX IF NOT EXISTS idx_task_notes_task ON task_notes(task_id)"

nowEpoch :: IO Double
nowEpoch = realToFrac <$> getPOSIXTime

isoNow :: IO Text
isoNow = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> getCurrentTime

coordProxy :: Proxy 'Coordinator
coordProxy = Proxy

loadTaskDag :: TaskStore -> IO TaskDag
loadTaskDag ts = do
  rows <- SQL.query_ (tsConn ts) "SELECT dag_json FROM dag_state WHERE id = 1" :: IO [Only Text]
  case rows of
    [Only txt] ->
      case eitherDecodeStrict (TE.encodeUtf8 txt) of
        Right d -> pure d
        Left _ -> pure emptyDag
    _ -> pure emptyDag

saveTaskDag :: Connection -> Double -> TaskDag -> IO ()
saveTaskDag conn now dag = do
  let raw = TE.decodeUtf8 . BL.toStrict . encode $ dag
  SQL.execute
    conn
    "INSERT INTO dag_state (id, dag_json, updated_at) VALUES (1, ?, ?) ON CONFLICT(id) DO UPDATE SET dag_json = excluded.dag_json, updated_at = excluded.updated_at"
    (raw, now)

renderTaskError :: TaskError -> Text
renderTaskError = \case
  ErrUnknownTask (TaskId t) -> "Unknown task: " <> t
  ErrUnknownAgent (AgentId a) -> "Unknown agent: " <> a
  ErrUnknownGroup (GroupId g) -> "Unknown group: " <> g
  ErrDuplicateTempKey k -> "Duplicate temp_key in batch: " <> k
  ErrUnknownTempKey k -> "Unknown temp_key in blocked_by_batch: " <> k
  ErrInvalidWorkRole r -> "Invalid work agent role: " <> roleName r <> " (expected helper, retriever, or summarizer)"
  ErrInvalidIdeaAssign -> "Idea tasks cannot be manually assigned; omit assigned_to so a dedicated agent is spawned."
  ErrInvalidWorkAssign -> "Work tasks must specify assigned_to ('self' or an existing agent ID)."
  ErrIdeaBlockedByWork (TaskId i) (TaskId w) -> "Idea task " <> i <> " cannot be blocked by work task " <> w <> " (ideas may only depend on ideas)."
  ErrCycleDetected cyc -> "Dependency cycle detected: " <> T.intercalate " -> " (map unTaskId cyc)
  ErrParentNotIdea (TaskId p) -> "Parent task " <> p <> " is not an idea."
  ErrTaskAlreadyTerminal (TaskId t) -> "Task " <> t <> " is already terminal."
  ErrTaskNotRunnable (TaskId t) st -> "Task " <> t <> " is not runnable (current status: " <> statusTag st <> ")."
  ErrCancelWouldUnblockDependents (TaskId t) deps -> "Cannot cancel " <> t <> ": active dependents " <> T.intercalate ", " (map unTaskId deps)
  ErrSummaryMustBeWorkTask (TaskId s) -> "Group summary task " <> s <> " must be a work task."
  ErrReuseRejected rej -> case rej of
    ReuseUnknownAgent (AgentId a) -> "Unknown agent: " <> a
    ReuseIdeaAgent (AgentId a) -> "Idea agent " <> a <> " is single-purpose and cannot take new tasks."
    ReuseAgentBusy (AgentId a) _ ts -> "Agent " <> a <> " is busy with: " <> T.intercalate ", " (map unTaskId ts)
    ReuseDomainMismatch (AgentId a) expected actual -> "Agent " <> a <> " domain mismatch (expected " <> expected <> ", agent domain " <> actual <> ")."

statusTag :: TaskStatus -> Text
statusTag = \case
  THeld -> "held"
  TPending -> "pending"
  TInProgress -> "in_progress"
  TCompleted -> "completed"
  TFailed _ -> "failed"
  TCancelled _ -> "cancelled"

-- | Atomically add a batch of tasks (with optional per-temp-key required
-- evidence slots) and persist to SQLite.
addTaskBatchStore :: TaskStore -> [BatchSpec] -> [(Text, [EvidenceSlotSpec])] -> IO (Either Text [TaskId])
addTaskBatchStore ts specs slotSpecs = do
  now <- nowEpoch
  let slotMap = Map.fromList slotSpecs
  SQL.withTransaction (tsConn ts) $ do
    dag <- loadTaskDag ts
    case createTaskBatch coordProxy now specs dag of
      Left err -> pure (Left (renderTaskError err))
      Right (tids, dag') -> do
        saveTaskDag (tsConn ts) now dag'
        forM_ (zip specs tids) $ \(sp, TaskId tid) ->
          forM_ (Map.findWithDefault [] (bsTempKey sp) slotMap) $ \slot ->
            SQL.execute
              (tsConn ts)
              "INSERT OR REPLACE INTO task_evidence_slots (task_id, var_name, var_type, description, status) VALUES (?, ?, ?, ?, 'pending')"
              (tid, essName slot, renderEvidenceSlotType (essType slot), essDescription slot)
        pure (Right tids)

createWorkAgentStore :: TaskStore -> Role -> Text -> IO (Either Text AgentId)
createWorkAgentStore ts role domain = do
  now <- nowEpoch
  SQL.withTransaction (tsConn ts) $ do
    dag <- loadTaskDag ts
    case createWorkAgent coordProxy role domain dag of
      Left err -> pure (Left (renderTaskError err))
      Right (aid, dag') -> do
        saveTaskDag (tsConn ts) now dag'
        pure (Right aid)

startTaskStore :: TaskStore -> TaskId -> IO (Either Text TaskNode)
startTaskStore ts tid = do
  now <- nowEpoch
  SQL.withTransaction (tsConn ts) $ do
    dag <- loadTaskDag ts
    case startTask coordProxy now tid dag of
      Left err -> pure (Left (renderTaskError err))
      Right dag' -> do
        saveTaskDag (tsConn ts) now dag'
        pure (maybe (Left "Task disappeared after start") Right (Map.lookup tid (tdTasks dag')))

completeTaskStore :: TaskStore -> TaskId -> Maybe Text -> IO (Either Text TaskNode)
completeTaskStore ts tid mSummary = do
  now <- nowEpoch
  SQL.withTransaction (tsConn ts) $ do
    pendingSlots <-
      SQL.query
        (tsConn ts)
        "SELECT var_name FROM task_evidence_slots WHERE task_id = ? AND status = 'pending'"
        (Only (unTaskId tid)) :: IO [Only Text]
    if not (null pendingSlots)
      then
        pure . Left $
          "Cannot complete "
            <> unTaskId tid
            <> ": unfilled required evidence slot(s): "
            <> T.intercalate ", " [v | Only v <- pendingSlots]
            <> " (fill with a claim_id or skip with a reason first)."
      else do
        dag <- loadTaskDag ts
        case completeTask coordProxy now tid mSummary dag of
          Left err -> pure (Left (renderTaskError err))
          Right dag' -> do
            saveTaskDag (tsConn ts) now dag'
            pure (maybe (Left "Task disappeared after complete") Right (Map.lookup tid (tdTasks dag')))

failTaskStore :: TaskStore -> TaskId -> Text -> IO (Either Text TaskNode)
failTaskStore ts tid reason = do
  now <- nowEpoch
  SQL.withTransaction (tsConn ts) $ do
    dag <- loadTaskDag ts
    case failTask coordProxy now tid reason dag of
      Left err -> pure (Left (renderTaskError err))
      Right dag' -> do
        saveTaskDag (tsConn ts) now dag'
        pure (maybe (Left "Task disappeared after fail") Right (Map.lookup tid (tdTasks dag')))

cancelTaskStore :: TaskStore -> TaskId -> Text -> IO (Either Text TaskNode)
cancelTaskStore ts tid reason = do
  now <- nowEpoch
  SQL.withTransaction (tsConn ts) $ do
    dag <- loadTaskDag ts
    case cancelTask coordProxy now tid reason dag of
      Left err -> pure (Left (renderTaskError err))
      Right dag' -> do
        saveTaskDag (tsConn ts) now dag'
        pure (maybe (Left "Task disappeared after cancel") Right (Map.lookup tid (tdTasks dag')))

-- | Edit a planned (@TPending@ / @THeld@) task's title, description,
-- dependencies, and required evidence slots. Enforces idea-only-blocked-by-idea
-- and acyclic dependencies.
editPlannedTaskStore
  :: TaskStore
  -> TaskId
  -> Maybe Text
  -> Maybe Text
  -> [TaskId]
  -- ^ @add_blocked_by@
  -> [TaskId]
  -- ^ @remove_blocked_by@
  -> [EvidenceSlotSpec]
  -- ^ @add_required_evidence@
  -> [Text]
  -- ^ @remove_required_evidence@
  -> IO (Either Text TaskNode)
editPlannedTaskStore ts tid mTitle mDesc addDeps remDeps addSlots remSlots = do
  now <- nowEpoch
  SQL.withTransaction (tsConn ts) $ do
    dag <- loadTaskDag ts
    case Map.lookup tid (tdTasks dag) of
      Nothing -> pure (Left ("Unknown task: " <> unTaskId tid))
      Just tn
        | tnStatus tn /= TPending && tnStatus tn /= THeld ->
            pure (Left ("edit_planned_tasks requires pending/planned status; " <> unTaskId tid <> " is " <> statusTag (tnStatus tn)))
        | otherwise -> do
            let missingDeps = filter (\d -> not (Map.member d (tdTasks dag))) addDeps
                workDepsForIdea =
                  if tnKind tn == IdeaTask
                    then [d | d <- addDeps, fmap tnKind (Map.lookup d (tdTasks dag)) == Just WorkTask]
                    else []
                newBlocked = foldl' (flip Set.delete) (foldl' (flip Set.insert) (tnBlockedBy tn) addDeps) remDeps
                tn' =
                  tn
                    { tnTitle = maybe (tnTitle tn) id mTitle
                    , tnDescription = maybe (tnDescription tn) id mDesc
                    , tnBlockedBy = newBlocked
                    , tnUpdatedAt = now
                    }
                tasks' = Map.insert tid tn' (tdTasks dag)
                dag' = dag {tdTasks = tasks'}
            if not (null missingDeps)
              then pure (Left ("Unknown blocked_by task(s): " <> T.intercalate ", " (map unTaskId missingDeps)))
              else
                if not (null workDepsForIdea)
                  then pure (Left ("Idea task " <> unTaskId tid <> " cannot depend on work task(s): " <> T.intercalate ", " (map unTaskId workDepsForIdea)))
                  else
                    if tid `Set.member` newBlocked || tid `elem` causalLineage dag' tid
                      then pure (Left ("Dependency cycle detected involving " <> unTaskId tid))
                      else do
                        saveTaskDag (tsConn ts) now dag'
                        forM_ addSlots $ \slot ->
                          SQL.execute
                            (tsConn ts)
                            "INSERT OR REPLACE INTO task_evidence_slots (task_id, var_name, var_type, description, status) VALUES (?, ?, ?, ?, 'pending')"
                            (unTaskId tid, essName slot, renderEvidenceSlotType (essType slot), essDescription slot)
                        forM_ remSlots $ \vname ->
                          SQL.execute
                            (tsConn ts)
                            "DELETE FROM task_evidence_slots WHERE task_id = ? AND var_name = ?"
                            (unTaskId tid, vname)
                        pure (Right tn')

fillEvidenceSlotStore :: TaskStore -> TaskId -> Text -> Text -> IO (Either Text EvidenceSlot)
fillEvidenceSlotStore ts tid varName claimId =
  SQL.withTransaction (tsConn ts) $ do
    rows <-
      SQL.query
        (tsConn ts)
        "SELECT var_type, description FROM task_evidence_slots WHERE task_id = ? AND var_name = ?"
        (unTaskId tid, varName) :: IO [(Text, Maybe Text)]
    case rows of
      [] -> pure (Left ("Required evidence slot '" <> varName <> "' not found on task " <> unTaskId tid))
      ((vt, mDesc) : _) -> do
        SQL.execute
          (tsConn ts)
          "UPDATE task_evidence_slots SET status = 'filled', claim_id = ?, skip_reason = NULL WHERE task_id = ? AND var_name = ?"
          (claimId, unTaskId tid, varName)
        let ty = either (const EstStr) id (parseEvidenceSlotType vt)
        pure (Right (EvidenceSlot tid varName ty mDesc (SlotFilled claimId)))

skipEvidenceSlotStore :: TaskStore -> TaskId -> Text -> Text -> IO (Either Text EvidenceSlot)
skipEvidenceSlotStore ts tid varName reason
  | T.null (T.strip reason) = pure (Left "Skip reason must not be empty.")
  | otherwise =
      SQL.withTransaction (tsConn ts) $ do
        rows <-
          SQL.query
            (tsConn ts)
            "SELECT var_type, description FROM task_evidence_slots WHERE task_id = ? AND var_name = ?"
            (unTaskId tid, varName) :: IO [(Text, Maybe Text)]
        case rows of
          [] -> pure (Left ("Required evidence slot '" <> varName <> "' not found on task " <> unTaskId tid))
          ((vt, mDesc) : _) -> do
            SQL.execute
              (tsConn ts)
              "UPDATE task_evidence_slots SET status = 'skipped', skip_reason = ?, claim_id = NULL WHERE task_id = ? AND var_name = ?"
              (T.strip reason, unTaskId tid, varName)
            let ty = either (const EstStr) id (parseEvidenceSlotType vt)
            pure (Right (EvidenceSlot tid varName ty mDesc (SlotSkipped (T.strip reason))))

addTaskNoteStore :: TaskStore -> TaskId -> Text -> Text -> IO (Either Text TaskNote)
addTaskNoteStore ts tid author body
  | T.null (T.strip body) = pure (Left "Note body must not be empty.")
  | otherwise = do
      now <- isoNow
      SQL.withTransaction (tsConn ts) $ do
        dag <- loadTaskDag ts
        if not (Map.member tid (tdTasks dag))
          then pure (Left ("Unknown task: " <> unTaskId tid))
          else do
            SQL.execute
              (tsConn ts)
              "INSERT INTO task_notes (task_id, author, body, created_at) VALUES (?, ?, ?, ?)"
              (unTaskId tid, author, T.strip body, now)
            nid <- fromIntegral <$> SQL.lastInsertRowId (tsConn ts)
            pure (Right (TaskNote nid tid author (T.strip body) now))

createTaskGroupStore :: TaskStore -> Text -> [TaskId] -> Maybe TaskId -> IO (Either Text GroupId)
createTaskGroupStore ts label members mSummary = do
  now <- nowEpoch
  SQL.withTransaction (tsConn ts) $ do
    dag <- loadTaskDag ts
    case createTaskGroup coordProxy label members mSummary dag of
      Left err -> pure (Left (renderTaskError err))
      Right (gid, dag') -> do
        saveTaskDag (tsConn ts) now dag'
        pure (Right gid)

loadAllEvidenceSlots :: Connection -> IO (Map TaskId [EvidenceSlot])
loadAllEvidenceSlots conn = do
  rows <-
    SQL.query_
      conn
      "SELECT task_id, var_name, var_type, description, status, claim_id, skip_reason FROM task_evidence_slots ORDER BY task_id ASC, var_name ASC"
      :: IO [(Text, Text, Text, Maybe Text, Text, Maybe Text, Maybe Text)]
  pure $
    foldl'
      ( \acc (tid, vn, vt, md, st, mCid, mSk) ->
          let slot =
                EvidenceSlot
                  { esTaskId = TaskId tid
                  , esName = vn
                  , esType = either (const EstStr) id (parseEvidenceSlotType vt)
                  , esDescription = md
                  , esStatus = case st of
                      "filled" -> SlotFilled (maybe "" id mCid)
                      "skipped" -> SlotSkipped (maybe "" id mSk)
                      _ -> SlotPending
                  }
           in Map.insertWith (\new old -> old <> new) (TaskId tid) [slot] acc
      )
      Map.empty
      rows

loadAllNotes :: Connection -> IO (Map TaskId [TaskNote])
loadAllNotes conn = do
  rows <-
    SQL.query_
      conn
      "SELECT id, task_id, author, body, created_at FROM task_notes ORDER BY id ASC"
      :: IO [(Int, Text, Text, Text, Text)]
  pure $
    foldl'
      ( \acc (nid, tid, auth, body, ts) ->
          Map.insertWith (\new old -> old <> new) (TaskId tid) [TaskNote nid (TaskId tid) auth body ts] acc
      )
      Map.empty
      rows

snapshotTaskStore :: TaskStore -> IO TaskStoreSnapshot
snapshotTaskStore ts = do
  dag <- loadTaskDag ts
  evMap <- loadAllEvidenceSlots (tsConn ts)
  noteMap <- loadAllNotes (tsConn ts)
  let allNodes = Map.elems (tdTasks dag)
      byStatus =
        foldl'
          (\m tn -> Map.insertWith (+) (statusTag (tnStatus tn)) 1 m)
          Map.empty
          allNodes
      byKind =
        foldl'
          (\m tn -> Map.insertWith (+) (if tnKind tn == IdeaTask then "idea" else "work") 1 m)
          Map.empty
          allNodes
  when False (unless True (pure ()))
  pure
    TaskStoreSnapshot
      { tssDag = dag
      , tssReadyIds = readyTasks dag
      , tssEvidence = evMap
      , tssNotes = noteMap
      , tssCountsByStatus = byStatus
      , tssCountsByKind = byKind
      }
