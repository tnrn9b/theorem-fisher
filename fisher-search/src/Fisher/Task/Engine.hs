{-# LANGUAGE DataKinds #-}

-- | STM-serialized runtime coordinator engine wrapping 'TaskDag',
-- sealed 'ResultTable's, 'BehaviorDials', and lockstep 'WaitHub' notifications.
module Fisher.Task.Engine
  ( TaskSnapshot (..)
  , writeTaskSnapshot
  , readTaskSnapshot
  , TaskEvent (..)
  , EngineTableError (..)
  , TaskEngine
  , newTaskEngine
  , newTaskEngineFromSnapshot
  , teWaitHub
  , teDials
  , teEvents
  , teSnapshot
  , teCreateWorkAgent
  , teCreateBatch
  , teProposeIdea
  , teReplaceActive
  , teCancelTask
  , teStartTask
  , teCompleteTask
  , teFailTask
  , teCreateTaskGroup
  , teDefineTable
  , teRecordRuntimeRow
  , teRecordAgentActivity
  , teCheckExitGuardrails
  , teCheckNudge
  , teWait
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Exception (IOException, displayException, finally, mask, try)
import Control.Monad (replicateM_, void)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, (.:), (.:?), (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as AT
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T

import Fisher.Atomic (atomicWriteWith)
import Fisher.Role (Role (..), parseRoleName, roleName)
import Fisher.Task.Dag
  ( BatchSpec
  , ReplaceSpec (..)
  , TaskError (..)
  , cancelTask
  , completeTask
  , createTaskBatch
  , createTaskGroup
  , createWorkAgent
  , failTask
  , proposeChildIdea
  , replaceActiveTask
  , startTask
  )
import Fisher.Task.Dials (BehaviorDials, DialEffects (..), resolveDials)
import Fisher.Task.Guardrail (GuardrailConfig (..), GuardrailVerdict, SkipReason, evaluateExitGuardrails)
import Fisher.Task.Table
  ( CellVal
  , ResultTable
  , TableError
  , TableSchema (..)
  , defineTable
  , recordRuntimeRow
  )
import Fisher.Task.Table.Internal (RuntimeStamp, mkRuntimeStamp, stampSource)
import Fisher.Task.Types
import Fisher.Task.Wait
  ( NudgeDecision
  , WaitHub
  , WaitTarget
  , WakeReason
  , checkNudge
  , newWaitHub
  , notifyAgentActivity
  , notifyTaskTerminal
  , waitOn
  )

coord :: Proxy 'Coordinator
coord = Proxy

-- | Persistable snapshot of the coordinator's task DAG, result tables, and dials.
data TaskSnapshot = TaskSnapshot
  { tsDag :: TaskDag
  , tsTables :: Map Text ResultTable
  , tsDials :: BehaviorDials
  }
  deriving (Eq, Show)

instance ToJSON TaskSnapshot where
  toJSON snap =
    A.object
      [ "dag" .= tsDag snap
      , "tables" .= tsTables snap
      , "dials" .= tsDials snap
      ]
  toEncoding snap =
    A.pairs
      ( "dag" .= tsDag snap
          <> "tables" .= tsTables snap
          <> "dials" .= tsDials snap
      )

instance FromJSON TaskSnapshot where
  parseJSON = A.withObject "TaskSnapshot" $ \o ->
    TaskSnapshot
      <$> o .: "dag"
      <*> o .: "tables"
      <*> o .: "dials"

-- | Atomically write a 'TaskSnapshot' JSON file via 'Fisher.Atomic.atomicWriteWith'.
writeTaskSnapshot :: FilePath -> TaskSnapshot -> IO ()
writeTaskSnapshot path snap =
  atomicWriteWith ".tasks_.tmp" path (\h -> BL.hPut h (A.encode snap))

-- | Read and decode a 'TaskSnapshot' JSON file from disk.
readTaskSnapshot :: FilePath -> IO (Either Text TaskSnapshot)
readTaskSnapshot path = do
  res <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  case res of
    Left err -> pure (Left (T.pack (displayException err)))
    Right bytes -> pure (either (Left . T.pack) Right (A.eitherDecodeStrict' bytes))

-- | Structured runtime event emitted for every committed coordinator mutation.
data TaskEvent
  = TeWorkAgentCreated AgentId Role Text
  | TeBatchCreated Double [TaskId]
  | TeIdeaProposed Double TaskId TaskId
  | TeTaskReplaced Double TaskId TaskId Text
  | TeTaskCancelled Double TaskId Text
  | TeTaskStarted Double TaskId AgentId
  | TeTaskCompleted Double TaskId (Maybe Text)
  | TeTaskFailed Double TaskId Text
  | TeGroupCreated GroupId Text [TaskId] (Maybe TaskId)
  | TeTableDefined Text
  | TeRuntimeRowRecorded Double Text TaskId Text
  | TeAgentActivity Double AgentId Int
  deriving (Eq, Show)

instance ToJSON TaskEvent where
  toJSON = \case
    TeWorkAgentCreated aid role dom ->
      A.object ["event" .= ("work_agent_created" :: Text), "agent_id" .= aid, "role" .= roleName role, "domain" .= dom]
    TeBatchCreated now tids ->
      A.object ["event" .= ("batch_created" :: Text), "t" .= now, "task_ids" .= tids]
    TeIdeaProposed now pid cid ->
      A.object ["event" .= ("idea_proposed" :: Text), "t" .= now, "parent_id" .= pid, "task_id" .= cid]
    TeTaskReplaced now staleId newId why ->
      A.object ["event" .= ("task_replaced" :: Text), "t" .= now, "stale_id" .= staleId, "new_id" .= newId, "reason" .= why]
    TeTaskCancelled now tid why ->
      A.object ["event" .= ("task_cancelled" :: Text), "t" .= now, "task_id" .= tid, "reason" .= why]
    TeTaskStarted now tid aid ->
      A.object ["event" .= ("task_started" :: Text), "t" .= now, "task_id" .= tid, "agent_id" .= aid]
    TeTaskCompleted now tid mSum ->
      A.object ["event" .= ("task_completed" :: Text), "t" .= now, "task_id" .= tid, "summary" .= mSum]
    TeTaskFailed now tid why ->
      A.object ["event" .= ("task_failed" :: Text), "t" .= now, "task_id" .= tid, "reason" .= why]
    TeGroupCreated gid lbl mems mSum ->
      A.object ["event" .= ("group_created" :: Text), "group_id" .= gid, "label" .= lbl, "members" .= mems, "summary_task" .= mSum]
    TeTableDefined name ->
      A.object ["event" .= ("table_defined" :: Text), "table" .= name]
    TeRuntimeRowRecorded now name tid src ->
      A.object ["event" .= ("runtime_row_recorded" :: Text), "t" .= now, "table" .= name, "row_id" .= tid, "source" .= src]
    TeAgentActivity now aid sq ->
      A.object ["event" .= ("agent_activity" :: Text), "t" .= now, "agent_id" .= aid, "seq" .= sq]

instance FromJSON TaskEvent where
  parseJSON = A.withObject "TaskEvent" $ \o ->
    (o .: "event" :: AT.Parser Text) >>= \case
      "work_agent_created" -> do
        rTxt <- o .: "role"
        role <- maybe (fail ("unknown role " <> T.unpack rTxt)) pure (parseRoleName rTxt)
        TeWorkAgentCreated <$> o .: "agent_id" <*> pure role <*> o .: "domain"
      "batch_created" -> TeBatchCreated <$> o .: "t" <*> o .: "task_ids"
      "idea_proposed" -> TeIdeaProposed <$> o .: "t" <*> o .: "parent_id" <*> o .: "task_id"
      "task_replaced" -> TeTaskReplaced <$> o .: "t" <*> o .: "stale_id" <*> o .: "new_id" <*> o .: "reason"
      "task_cancelled" -> TeTaskCancelled <$> o .: "t" <*> o .: "task_id" <*> o .: "reason"
      "task_started" -> TeTaskStarted <$> o .: "t" <*> o .: "task_id" <*> o .: "agent_id"
      "task_completed" -> TeTaskCompleted <$> o .: "t" <*> o .: "task_id" <*> o .:? "summary"
      "task_failed" -> TeTaskFailed <$> o .: "t" <*> o .: "task_id" <*> o .: "reason"
      "group_created" -> TeGroupCreated <$> o .: "group_id" <*> o .: "label" <*> o .: "members" <*> o .:? "summary_task"
      "table_defined" -> TeTableDefined <$> o .: "table"
      "runtime_row_recorded" -> TeRuntimeRowRecorded <$> o .: "t" <*> o .: "table" <*> o .: "row_id" <*> o .: "source"
      "agent_activity" -> TeAgentActivity <$> o .: "t" <*> o .: "agent_id" <*> o .: "seq"
      other -> fail ("unknown TaskEvent " <> T.unpack other)

-- | Error returned by engine-level table operations.
data EngineTableError
  = EtTableError TableError
  | EtDuplicateTable Text
  | EtUnknownTable Text
  deriving (Eq, Show)

data EngineState = EngineState
  { esDag :: TaskDag
  , esTables :: Map Text ResultTable
  , esEvents :: [TaskEvent]
  }

-- | Live STM-backed coordinator runtime. Holds an unexported 'RuntimeStamp'
-- minted once inside 'newTaskEngine' so external callers cannot forge provenance.
data TaskEngine = TaskEngine
  { teState :: TVar EngineState
  , teLock :: MVar ()
  , teWaitHub :: WaitHub
  , teDials :: BehaviorDials
  , teStamp :: RuntimeStamp
  , teLogEvent :: Text -> Value -> IO ()
  }

-- | Create a new 'TaskEngine', minting its sealed 'RuntimeStamp' once.
newTaskEngine :: BehaviorDials -> Text -> (Text -> Value -> IO ()) -> IO TaskEngine
newTaskEngine dials =
  newTaskEngineFromSnapshot (TaskSnapshot emptyDag Map.empty dials)

-- | Create a 'TaskEngine' preloaded with a 'TaskSnapshot' (for example when
-- resuming persisted state), minting a fresh sealed 'RuntimeStamp' and
-- seeding 'WaitHub' with terminal tasks and agent activity sequences.
newTaskEngineFromSnapshot :: TaskSnapshot -> Text -> (Text -> Value -> IO ()) -> IO TaskEngine
newTaskEngineFromSnapshot snap stampLabel logEv = do
  stVar <- newTVarIO (EngineState (tsDag snap) (tsTables snap) [])
  lock <- newMVar ()
  hub <- newWaitHub
  mapM_ (notifyTaskTerminal hub . tnId) $
    filter (isTerminal . tnStatus) (Map.elems (tdTasks (tsDag snap)))
  mapM_
    (\ag -> replicateM_ (max 0 (agSeq ag)) (void (notifyAgentActivity hub (agId ag))))
    (Map.elems (tdAgents (tsDag snap)))
  let label = if T.null (T.strip stampLabel) then "task-engine" else stampLabel
  pure
    TaskEngine
      { teState = stVar
      , teLock = lock
      , teWaitHub = hub
      , teDials = tsDials snap
      , teStamp = mkRuntimeStamp label
      , teLogEvent = logEv
      }

-- | Return all committed 'TaskEvent's in chronological order.
teEvents :: TaskEngine -> IO [TaskEvent]
teEvents eng = reverse . esEvents <$> readTVarIO (teState eng)

-- | Atomically read a consistent 'TaskSnapshot' of the engine's DAG, tables, and dials.
teSnapshot :: TaskEngine -> IO TaskSnapshot
teSnapshot eng = do
  st <- readTVarIO (teState eng)
  pure
    TaskSnapshot
      { tsDag = esDag st
      , tsTables = esTables st
      , tsDials = teDials eng
      }

runMutation ::
  TaskEngine ->
  (EngineState -> Either err (a, EngineState, TaskEvent, IO ())) ->
  IO (Either err a)
runMutation eng step =
  withMVar (teLock eng) $ \_ -> mask $ \restore -> do
    outcome <- atomically $ do
      st <- readTVar (teState eng)
      case step st of
        Left err -> pure (Left err)
        Right (res, st', ev, notifyHub) -> do
          writeTVar (teState eng) st' {esEvents = ev : esEvents st'}
          pure (Right (res, ev, notifyHub))
    case outcome of
      Left err -> pure (Left err)
      Right (res, ev, notifyHub) -> do
        finally (restore (teLogEvent eng "task_event" (toJSON ev))) notifyHub
        pure (Right res)

runDagMutation ::
  TaskEngine ->
  (TaskDag -> Either TaskError (a, TaskDag, TaskEvent, IO ())) ->
  IO (Either TaskError a)
runDagMutation eng step =
  runMutation eng $ \st -> do
    (res, dag', ev, notifyHub) <- step (esDag st)
    pure (res, st {esDag = dag'}, ev, notifyHub)

lookupTaskOwner :: TaskId -> TaskDag -> Either TaskError AgentId
lookupTaskOwner tid dag =
  maybe (Left (ErrUnknownTask tid)) (Right . tnOwner) (Map.lookup tid (tdTasks dag))

notifyTerminalAndOwner :: TaskEngine -> TaskId -> AgentId -> IO ()
notifyTerminalAndOwner eng tid owner = do
  _ <- notifyAgentActivity (teWaitHub eng) owner
  notifyTaskTerminal (teWaitHub eng) tid

-- | Create a reusable specialist agent ('Helper', 'Retriever', or 'Summarizer').
teCreateWorkAgent :: TaskEngine -> Role -> Text -> IO (Either TaskError AgentId)
teCreateWorkAgent eng role domain =
  runDagMutation eng $ \dag -> do
    (aid, dag') <- createWorkAgent coord role domain dag
    pure (aid, dag', TeWorkAgentCreated aid role domain, pure ())

-- | Atomically allocate, wire, validate, and delegate a batch of tasks.
teCreateBatch :: TaskEngine -> Double -> [BatchSpec] -> IO (Either TaskError [TaskId])
teCreateBatch eng now specs =
  runDagMutation eng $ \dag -> do
    (tids, dag') <- createTaskBatch coord now specs dag
    pure (tids, dag', TeBatchCreated now tids, pure ())

-- | Propose a follow-up child 'IdeaTask' attached to an existing 'IdeaTask'.
teProposeIdea :: TaskEngine -> Double -> TaskId -> Text -> Text -> IO (Either TaskError TaskId)
teProposeIdea eng now parentId title desc =
  runDagMutation eng $ \dag -> do
    (cid, dag') <- proposeChildIdea coord now parentId title desc dag
    pure (cid, dag', TeIdeaProposed now parentId cid, pure ())

-- | Race-free task replacement: wires replacement before cancelling stale task
-- and notifies 'WaitHub' for the stale task and its owner in lockstep.
teReplaceActive :: TaskEngine -> Double -> TaskId -> ReplaceSpec -> IO (Either TaskError TaskId)
teReplaceActive eng now staleId spec =
  runDagMutation eng $ \dag -> do
    staleOwner <- lookupTaskOwner staleId dag
    (newId, dag') <- replaceActiveTask coord now staleId spec dag
    pure
      ( newId
      , dag'
      , TeTaskReplaced now staleId newId (rsReason spec)
      , notifyTerminalAndOwner eng staleId staleOwner
      )

-- | Cancel a non-terminal task without live dependents, notifying 'WaitHub' in lockstep.
teCancelTask :: TaskEngine -> Double -> TaskId -> Text -> IO (Either TaskError ())
teCancelTask eng now tid reason =
  runDagMutation eng $ \dag -> do
    owner <- lookupTaskOwner tid dag
    dag' <- cancelTask coord now tid reason dag
    pure ((), dag', TeTaskCancelled now tid reason, notifyTerminalAndOwner eng tid owner)

-- | Transition an unblocked 'TPending' task to 'TInProgress' and record agent activity.
teStartTask :: TaskEngine -> Double -> TaskId -> IO (Either TaskError ())
teStartTask eng now tid =
  runDagMutation eng $ \dag -> do
    owner <- lookupTaskOwner tid dag
    dag' <- startTask coord now tid dag
    pure ((), dag', TeTaskStarted now tid owner, void (notifyAgentActivity (teWaitHub eng) owner))

-- | Mark a task 'TCompleted' and notify 'WaitHub' of terminal completion and agent activity.
teCompleteTask :: TaskEngine -> Double -> TaskId -> Maybe Text -> IO (Either TaskError ())
teCompleteTask eng now tid mSummary =
  runDagMutation eng $ \dag -> do
    owner <- lookupTaskOwner tid dag
    dag' <- completeTask coord now tid mSummary dag
    pure ((), dag', TeTaskCompleted now tid mSummary, notifyTerminalAndOwner eng tid owner)

-- | Mark a task 'TFailed' and notify 'WaitHub' of terminal completion and agent activity.
teFailTask :: TaskEngine -> Double -> TaskId -> Text -> IO (Either TaskError ())
teFailTask eng now tid reason =
  runDagMutation eng $ \dag -> do
    owner <- lookupTaskOwner tid dag
    dag' <- failTask coord now tid reason dag
    pure ((), dag', TeTaskFailed now tid reason, notifyTerminalAndOwner eng tid owner)

-- | Create a visual 'TaskGroup' without affecting execution dependencies.
teCreateTaskGroup :: TaskEngine -> Text -> [TaskId] -> Maybe TaskId -> IO (Either TaskError GroupId)
teCreateTaskGroup eng label members mSummary =
  runDagMutation eng $ \dag -> do
    (gid, dag') <- createTaskGroup coord label members mSummary dag
    pure (gid, dag', TeGroupCreated gid label members mSummary, pure ())

-- | Define a new structured 'ResultTable' upfront.
teDefineTable :: TaskEngine -> TableSchema -> IO (Either EngineTableError ResultTable)
teDefineTable eng schema =
  runMutation eng $ \st ->
    let name = tsName schema
     in if Map.member name (esTables st)
          then Left (EtDuplicateTable name)
          else case defineTable coord schema of
            Left err -> Left (EtTableError err)
            Right tbl ->
              let tables' = Map.insert name tbl (esTables st)
               in Right (tbl, st {esTables = tables'}, TeTableDefined name, pure ())

-- | Record or upsert a runtime-provenance row in an existing 'ResultTable'
-- using the engine's sealed 'RuntimeStamp'.
teRecordRuntimeRow ::
  TaskEngine ->
  Double ->
  Text ->
  TaskId ->
  Map Text CellVal ->
  IO (Either EngineTableError ResultTable)
teRecordRuntimeRow eng now tableName tid cells =
  runMutation eng $ \st ->
    case Map.lookup tableName (esTables st) of
      Nothing -> Left (EtUnknownTable tableName)
      Just tbl -> case recordRuntimeRow (teStamp eng) now tid cells tbl of
        Left err -> Left (EtTableError err)
        Right tbl' ->
          let tables' = Map.insert tableName tbl' (esTables st)
              ev = TeRuntimeRowRecorded now tableName tid (stampSource (teStamp eng))
           in Right (tbl', st {esTables = tables'}, ev, pure ())

-- | Record agent activity, advancing both 'AgentRecord.agSeq' and 'WaitHub' in lockstep.
teRecordAgentActivity :: TaskEngine -> Double -> AgentId -> IO (Either TaskError Int)
teRecordAgentActivity eng now aid =
  runDagMutation eng $ \dag ->
    case Map.lookup aid (tdAgents dag) of
      Nothing -> Left (ErrUnknownAgent aid)
      Just ag ->
        let nextSeq = agSeq ag + 1
            nextState = if agState ag == AgIdleWithoutReply then AgIdle else agState ag
            ag' = ag {agSeq = nextSeq, agFollowUpSent = 0, agState = nextState}
            dag' = dag {tdAgents = Map.insert aid ag' (tdAgents dag)}
         in Right (nextSeq, dag', TeAgentActivity now aid nextSeq, void (notifyAgentActivity (teWaitHub eng) aid))

-- | Evaluate turn-exit guardrails with 'gcStrict' wired from the engine's 'BehaviorDials'.
teCheckExitGuardrails ::
  TaskEngine ->
  GuardrailConfig ->
  AgentId ->
  Maybe SkipReason ->
  IO GuardrailVerdict
teCheckExitGuardrails eng cfg aid mSkip = do
  st <- readTVarIO (teState eng)
  let strict = deGuardrailStrict (resolveDials (teDials eng))
      cfg' = cfg {gcStrict = strict}
  pure (evaluateExitGuardrails cfg' aid (esDag st) (Map.elems (esTables st)) mSkip)

-- | Check anti-nudging policy for an agent currently registered in the DAG.
teCheckNudge :: TaskEngine -> AgentId -> IO (Either TaskError NudgeDecision)
teCheckNudge eng aid = do
  st <- readTVarIO (teState eng)
  pure $ case Map.lookup aid (tdAgents (esDag st)) of
    Nothing -> Left (ErrUnknownAgent aid)
    Just ag -> Right (checkNudge ag)

-- | Event-driven interruptible wait via the engine's 'WaitHub'.
teWait :: TaskEngine -> Double -> WaitTarget -> IO WakeReason
teWait eng = waitOn (teWaitHub eng)
