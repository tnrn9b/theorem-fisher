{-# LANGUAGE DataKinds #-}

-- | Role-gated, race-free primitives for Idea/Work task DAGs.
module Fisher.Task.Dag
  ( ReuseRejection (..)
  , TaskError (..)
  , TargetAssign (..)
  , BatchSpec (..)
  , ReplaceSpec (..)
  , createWorkAgent
  , checkWorkerReuse
  , createTaskBatch
  , proposeChildIdea
  , replaceActiveTask
  , cancelTask
  , isUnblocked
  , readyTasks
  , startTask
  , completeTask
  , failTask
  , createTaskGroup
  , causalLineage
  , sharedComputeTasks
  ) where

import Control.Monad (foldM, forM, forM_, when)
import Data.Foldable (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Fisher.Role (CanProposeIdea, CanTask, Role (..), roleName)
import Fisher.Task.Types

data ReuseRejection
  = ReuseUnknownAgent AgentId
  | ReuseIdeaAgent AgentId -- Idea agents are ephemeral 1:1; Q&A only once terminal
  | ReuseAgentBusy AgentId AgentState [TaskId]
  | ReuseDomainMismatch AgentId Text Text -- expected domain, agent/history domain
  deriving (Eq, Show)

data TaskError
  = ErrUnknownTask TaskId
  | ErrUnknownAgent AgentId
  | ErrUnknownGroup GroupId
  | ErrDuplicateTempKey Text
  | ErrUnknownTempKey Text
  | ErrInvalidWorkRole Role -- createWorkAgent only accepts Helper | Retriever | Summarizer
  | ErrInvalidIdeaAssign -- IdeaTask requires AssignAutoIdea
  | ErrInvalidWorkAssign -- WorkTask cannot use AssignAutoIdea
  | ErrIdeaBlockedByWork TaskId TaskId -- IdeaTask may depend only on other IdeaTasks
  | ErrCycleDetected [TaskId]
  | ErrParentNotIdea TaskId
  | ErrTaskAlreadyTerminal TaskId
  | ErrTaskNotRunnable TaskId TaskStatus
  | ErrCancelWouldUnblockDependents TaskId [TaskId]
  | ErrSummaryMustBeWorkTask TaskId
  | ErrReuseRejected ReuseRejection
  deriving (Eq, Show)

data TargetAssign
  = AssignAutoIdea
  | AssignAgent AgentId
  | AssignSelf
  deriving (Eq, Show)

data BatchSpec = BatchSpec
  { bsTempKey :: Text
  , bsKind :: TaskKind
  , bsTitle :: Text
  , bsDescription :: Text
  , bsDomain :: Text
  , bsGroup :: Maybe GroupId
  , bsTarget :: TargetAssign
  , bsBlockedByExisting :: [TaskId]
  , bsBlockedByBatch :: [Text]
  , bsParentIdea :: Maybe TaskId
  , bsComputeKey :: Maybe Text
  }
  deriving (Eq, Show)

data ReplaceSpec = ReplaceSpec
  { rsTitle :: Maybe Text
  , rsDescription :: Maybe Text
  , rsTarget :: TargetAssign
  , rsReason :: Text
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------- internal helpers

lookupTask :: TaskId -> TaskDag -> Either TaskError TaskNode
lookupTask tid dag = maybe (Left (ErrUnknownTask tid)) Right (Map.lookup tid (tdTasks dag))

lookupAgent :: AgentId -> TaskDag -> Either TaskError AgentRecord
lookupAgent aid dag = maybe (Left (ErrUnknownAgent aid)) Right (Map.lookup aid (tdAgents dag))

nextTaskId :: TaskDag -> (TaskId, TaskDag)
nextTaskId dag =
  let n = tdNextTask dag
   in (TaskId ("T-" <> T.pack (show n)), dag {tdNextTask = n + 1})

nextGroupId :: TaskDag -> (GroupId, TaskDag)
nextGroupId dag =
  let n = tdNextGroup dag
   in (GroupId ("G-" <> T.pack (show n)), dag {tdNextGroup = n + 1})

ideaWorkerId :: TaskId -> AgentId
ideaWorkerId tid = AgentId ("worker-" <> unTaskId tid)

mkIdeaWorkerRecord :: TaskId -> Text -> AgentRecord
mkIdeaWorkerRecord tid domain =
  AgentRecord
    { agId = ideaWorkerId tid
    , agRole = Worker
    , agLifecycle = IdeaTask
    , agDomain = domain
    , agState = AgIdle
    , agAssigned = [tid]
    , agHistory = []
    , agSeq = 0
    , agFollowUpSent = 0
    }

finishAgentTask :: Map TaskId TaskNode -> TaskKind -> TaskId -> AgentRecord -> AgentRecord
finishAgentTask tasks kind tid ag =
  let remaining = filter (/= tid) (agAssigned ag)
      hasRunningRemaining =
        any (\rtid -> fmap tnStatus (Map.lookup rtid tasks) == Just TInProgress) remaining
      nextState
        | kind == IdeaTask || agLifecycle ag == IdeaTask = AgTerminal
        | null remaining = AgIdle
        | agState ag == AgRunning && not hasRunningRemaining = AgIdle
        | otherwise = agState ag
   in ag
        { agAssigned = remaining
        , agHistory = tid : agHistory ag
        , agState = nextState
        , agSeq = agSeq ag + 1
        , agFollowUpSent = 0
        }

appendGroupMember :: Maybe GroupId -> TaskId -> Map GroupId TaskGroup -> Map GroupId TaskGroup
appendGroupMember Nothing _ groups = groups
appendGroupMember (Just gid) tid groups =
  Map.adjust
    (\g -> if tid `elem` tgMembers g then g else g {tgMembers = tgMembers g <> [tid]})
    gid
    groups

data VisitState = Visiting | Visited deriving (Eq)

-- | 3-color DFS over 'tnBlockedBy' edges starting from @roots@.
detectCycle :: Map TaskId TaskNode -> [TaskId] -> Maybe [TaskId]
detectCycle tasks = go Map.empty
  where
    go :: Map TaskId VisitState -> [TaskId] -> Maybe [TaskId]
    go _ [] = Nothing
    go states (nid : rest)
      | Map.lookup nid states == Just Visited = go states rest
      | otherwise = case dfs [] states nid of
          Left cyc -> Just cyc
          Right states' -> go states' rest

    dfs :: [TaskId] -> Map TaskId VisitState -> TaskId -> Either [TaskId] (Map TaskId VisitState)
    dfs path states nid =
      case Map.lookup nid states of
        Just Visited -> Right states
        Just Visiting ->
          let cycPrefix = takeWhile (/= nid) path
           in Left (reverse (nid : cycPrefix))
        Nothing -> do
          let states1 = Map.insert nid Visiting states
              deps = maybe [] (Set.toAscList . tnBlockedBy) (Map.lookup nid tasks)
              path1 = nid : path
          states2 <- foldM (dfs path1) states1 deps
          Right (Map.insert nid Visited states2)

-- ---------------------------------------------------------------- public primitives

-- | Create a reusable specialist agent ('Helper', 'Retriever', or 'Summarizer').
createWorkAgent :: CanTask r => Proxy r -> Role -> Text -> TaskDag -> Either TaskError (AgentId, TaskDag)
createWorkAgent _ role domain dag
  | role `notElem` [Helper, Retriever, Summarizer] = Left (ErrInvalidWorkRole role)
  | otherwise =
      let n = tdNextAgent dag
          aid = AgentId (roleName role <> "-" <> T.pack (show n))
          rec =
            AgentRecord
              { agId = aid
              , agRole = role
              , agLifecycle = WorkTask
              , agDomain = domain
              , agState = AgIdle
              , agAssigned = []
              , agHistory = []
              , agSeq = 0
              , agFollowUpSent = 0
              }
          dag' =
            dag
              { tdAgents = Map.insert aid rec (tdAgents dag)
              , tdNextAgent = n + 1
              }
       in Right (aid, dag')

-- | Verify whether an agent may be reused for a new 'WorkTask' in @domain@ (@max_hops=0@).
checkWorkerReuse :: TaskDag -> AgentId -> Text -> Either ReuseRejection ()
checkWorkerReuse dag aid domain =
  case Map.lookup aid (tdAgents dag) of
    Nothing -> Left (ReuseUnknownAgent aid)
    Just ag
      | agLifecycle ag == IdeaTask || agState ag == AgTerminal ->
          Left (ReuseIdeaAgent aid)
      | agState ag `elem` [AgRunning, AgPausedByUser, AgPendingConfirmation]
          || not (null (agAssigned ag)) ->
          Left (ReuseAgentBusy aid (agState ag) (agAssigned ag))
      | agDomain ag /= domain ->
          Left (ReuseDomainMismatch aid domain (agDomain ag))
      | Just lastTid <- headMay (agHistory ag)
      , Just lastTask <- Map.lookup lastTid (tdTasks dag)
      , tnDomain lastTask /= domain ->
          Left (ReuseDomainMismatch aid domain (tnDomain lastTask))
      | otherwise -> Right ()
  where
    headMay = \case
      x : _ -> Just x
      [] -> Nothing

-- | Atomically allocate, wire, validate, and delegate a batch of tasks.
createTaskBatch :: CanTask r => Proxy r -> Double -> [BatchSpec] -> TaskDag -> Either TaskError ([TaskId], TaskDag)
createTaskBatch _ _ [] dag = Right ([], dag)
createTaskBatch _ now specs dag = do
  (allocated, tempMap, nextT) <- allocateSpecs specs (tdNextTask dag) Map.empty []
  let heldTasks =
        foldl'
          (\m (tid, spec) -> Map.insert tid (mkHeldNode tid spec) m)
          (tdTasks dag)
          allocated
  wiredNodes <- forM allocated $ \(tid, spec) -> do
    validateTarget spec
    validateParent (bsParentIdea spec) heldTasks
    existingBlockers <- forM (bsBlockedByExisting spec) $ \bid -> do
      bn <- maybe (Left (ErrUnknownTask bid)) Right (Map.lookup bid (tdTasks dag))
      when (bsKind spec == IdeaTask && tnKind bn /= IdeaTask) $
        Left (ErrIdeaBlockedByWork tid bid)
      pure bid
    batchBlockers <- forM (bsBlockedByBatch spec) $ \bkey -> do
      btid <- maybe (Left (ErrUnknownTempKey bkey)) Right (Map.lookup bkey tempMap)
      bn <- maybe (Left (ErrUnknownTask btid)) Right (Map.lookup btid heldTasks)
      when (bsKind spec == IdeaTask && tnKind bn /= IdeaTask) $
        Left (ErrIdeaBlockedByWork tid btid)
      pure btid
    pure (tid, spec, Set.fromList (existingBlockers <> batchBlockers))
  let wiredTasks =
        foldl'
          (\m (tid, _, blockers) -> Map.adjust (\n -> n {tnBlockedBy = blockers}) tid m)
          heldTasks
          wiredNodes
  case detectCycle wiredTasks (map (\(tid, _, _) -> tid) wiredNodes) of
    Just cyc -> Left (ErrCycleDetected cyc)
    Nothing -> do
      let dagStage2 = dag {tdTasks = wiredTasks, tdNextTask = nextT}
      dagStage3 <- foldM delegateOne dagStage2 wiredNodes
      pure (map (\(tid, _, _) -> tid) wiredNodes, dagStage3)
  where
    allocateSpecs [] n tmap acc = Right (reverse acc, tmap, n)
    allocateSpecs (s : ss) n tmap acc = do
      let key = bsTempKey s
      when (T.null (T.strip key)) (Left (ErrUnknownTempKey key))
      when (Map.member key tmap) (Left (ErrDuplicateTempKey key))
      case bsGroup s of
        Nothing -> pure ()
        Just gid -> when (not (Map.member gid (tdGroups dag))) (Left (ErrUnknownGroup gid))
      let tid = TaskId ("T-" <> T.pack (show n))
      allocateSpecs ss (n + 1) (Map.insert key tid tmap) ((tid, s) : acc)

    mkHeldNode tid s =
      TaskNode
        { tnId = tid
        , tnKind = bsKind s
        , tnTitle = bsTitle s
        , tnDescription = bsDescription s
        , tnDomain = bsDomain s
        , tnGroup = bsGroup s
        , tnOwner = coordinatorAgentId
        , tnRole = Coordinator
        , tnStatus = THeld
        , tnBlockedBy = Set.empty
        , tnParentIdea = bsParentIdea s
        , tnReplacedBy = Nothing
        , tnCreatedAt = now
        , tnUpdatedAt = now
        , tnSummary = Nothing
        , tnComputeKey = bsComputeKey s
        }

    validateTarget s = case (bsKind s, bsTarget s) of
      (IdeaTask, AssignAutoIdea) -> Right ()
      (IdeaTask, _) -> Left ErrInvalidIdeaAssign
      (WorkTask, AssignAutoIdea) -> Left ErrInvalidWorkAssign
      (WorkTask, _) -> Right ()

    validateParent Nothing _ = Right ()
    validateParent (Just pid) tasks = do
      pn <- maybe (Left (ErrUnknownTask pid)) Right (Map.lookup pid tasks)
      when (tnKind pn /= IdeaTask) (Left (ErrParentNotIdea pid))

    delegateOne curDag (tid, spec, _) = do
      tn <- lookupTask tid curDag
      case (bsKind spec, bsTarget spec) of
        (IdeaTask, AssignAutoIdea) ->
          let workerAid = ideaWorkerId tid
              workerRec = mkIdeaWorkerRecord tid (bsDomain spec)
              tn' = tn {tnOwner = workerAid, tnRole = Worker, tnStatus = TPending}
           in Right
                curDag
                  { tdTasks = Map.insert tid tn' (tdTasks curDag)
                  , tdAgents = Map.insert workerAid workerRec (tdAgents curDag)
                  , tdGroups = appendGroupMember (bsGroup spec) tid (tdGroups curDag)
                  }
        (WorkTask, AssignAgent aid) -> do
          either (Left . ErrReuseRejected) Right (checkWorkerReuse curDag aid (bsDomain spec))
          ag <- lookupAgent aid curDag
          let tn' = tn {tnOwner = aid, tnRole = agRole ag, tnStatus = TPending}
              ag' = ag {agAssigned = agAssigned ag <> [tid]}
          Right
            curDag
              { tdTasks = Map.insert tid tn' (tdTasks curDag)
              , tdAgents = Map.insert aid ag' (tdAgents curDag)
              , tdGroups = appendGroupMember (bsGroup spec) tid (tdGroups curDag)
              }
        (WorkTask, AssignSelf) -> do
          selfAg <- lookupAgent coordinatorAgentId curDag
          let tn' = tn {tnOwner = coordinatorAgentId, tnRole = agRole selfAg, tnStatus = TPending}
              selfAg' = selfAg {agAssigned = agAssigned selfAg <> [tid]}
          Right
            curDag
              { tdTasks = Map.insert tid tn' (tdTasks curDag)
              , tdAgents = Map.insert coordinatorAgentId selfAg' (tdAgents curDag)
              , tdGroups = appendGroupMember (bsGroup spec) tid (tdGroups curDag)
              }
        (IdeaTask, _) -> Left ErrInvalidIdeaAssign
        (WorkTask, AssignAutoIdea) -> Left ErrInvalidWorkAssign

-- | Propose a follow-up child 'IdeaTask' attached to an existing 'IdeaTask' parent.
proposeChildIdea :: CanProposeIdea r => Proxy r -> Double -> TaskId -> Text -> Text -> TaskDag -> Either TaskError (TaskId, TaskDag)
proposeChildIdea _ now parentId title desc dag = do
  parentNode <- lookupTask parentId dag
  when (tnKind parentNode /= IdeaTask) (Left (ErrParentNotIdea parentId))
  let (tid, dag1) = nextTaskId dag
      workerAid = ideaWorkerId tid
      domain = tnDomain parentNode
      workerRec = mkIdeaWorkerRecord tid domain
      node =
        TaskNode
          { tnId = tid
          , tnKind = IdeaTask
          , tnTitle = title
          , tnDescription = desc
          , tnDomain = domain
          , tnGroup = Nothing
          , tnOwner = workerAid
          , tnRole = Worker
          , tnStatus = TPending
          , tnBlockedBy = Set.empty
          , tnParentIdea = Just parentId
          , tnReplacedBy = Nothing
          , tnCreatedAt = now
          , tnUpdatedAt = now
          , tnSummary = Nothing
          , tnComputeKey = Nothing
          }
      dag2 =
        dag1
          { tdTasks = Map.insert tid node (tdTasks dag1)
          , tdAgents = Map.insert workerAid workerRec (tdAgents dag1)
          }
  Right (tid, dag2)

-- | Replace a non-terminal task race-free: wire the replacement into all non-terminal
-- dependents before removing and cancelling the stale task.
replaceActiveTask :: CanTask r => Proxy r -> Double -> TaskId -> ReplaceSpec -> TaskDag -> Either TaskError (TaskId, TaskDag)
replaceActiveTask _ now staleId spec dag = do
  staleNode <- lookupTask staleId dag
  when (isTerminal (tnStatus staleNode)) (Left (ErrTaskAlreadyTerminal staleId))
  _ <- lookupAgent (tnOwner staleNode) dag
  let (newId, dag1) = nextTaskId dag
      kind = tnKind staleNode
      domain = tnDomain staleNode
  (newOwnerId, newOwnerRole, agentsWithNew) <- case (kind, rsTarget spec) of
    (IdeaTask, AssignAutoIdea) ->
      let wid = ideaWorkerId newId
          wRec = mkIdeaWorkerRecord newId domain
       in Right (wid, Worker, Map.insert wid wRec (tdAgents dag1))
    (IdeaTask, _) -> Left ErrInvalidIdeaAssign
    (WorkTask, AssignAutoIdea) -> Left ErrInvalidWorkAssign
    (WorkTask, AssignAgent aid) -> do
      either (Left . ErrReuseRejected) Right (checkWorkerReuse dag1 aid domain)
      ag <- lookupAgent aid dag1
      let ag' = ag {agAssigned = agAssigned ag <> [newId]}
      Right (aid, agRole ag, Map.insert aid ag' (tdAgents dag1))
    (WorkTask, AssignSelf) -> do
      selfAg <- lookupAgent coordinatorAgentId dag1
      let selfAg' = selfAg {agAssigned = agAssigned selfAg <> [newId]}
      Right (coordinatorAgentId, agRole selfAg, Map.insert coordinatorAgentId selfAg' (tdAgents dag1))
  let newNode =
        TaskNode
          { tnId = newId
          , tnKind = kind
          , tnTitle = fromMaybe (tnTitle staleNode) (rsTitle spec)
          , tnDescription = fromMaybe (tnDescription staleNode) (rsDescription spec)
          , tnDomain = domain
          , tnGroup = tnGroup staleNode
          , tnOwner = newOwnerId
          , tnRole = newOwnerRole
          , tnStatus = TPending
          , tnBlockedBy = tnBlockedBy staleNode
          , tnParentIdea = tnParentIdea staleNode
          , tnReplacedBy = Nothing
          , tnCreatedAt = now
          , tnUpdatedAt = now
          , tnSummary = Nothing
          , tnComputeKey = tnComputeKey staleNode
          }
      isLiveDependent n = not (isTerminal (tnStatus n)) && Set.member staleId (tnBlockedBy n)
      -- Step 1: wire newId into every non-terminal downstream dependent first
      tasksWithNew = Map.insert newId newNode (tdTasks dag1)
      tasksWired =
        Map.map
          (\n -> if isLiveDependent n then n {tnBlockedBy = Set.insert newId (tnBlockedBy n), tnUpdatedAt = now} else n)
          tasksWithNew
      -- Step 2: remove staleId from active tnBlockedBy and mark staleId replaced/cancelled
      tasksUnwiredStale =
        Map.map
          (\n -> if isLiveDependent n then n {tnBlockedBy = Set.delete staleId (tnBlockedBy n)} else n)
          tasksWired
      staleNode' =
        staleNode
          { tnStatus = TCancelled ("replaced by " <> unTaskId newId)
          , tnReplacedBy = Just newId
          , tnUpdatedAt = now
          }
      finalTasks = Map.insert staleId staleNode' tasksUnwiredStale
      finalAgents = Map.adjust (finishAgentTask finalTasks kind staleId) (tnOwner staleNode) agentsWithNew
      groupsWithNew = appendGroupMember (tnGroup staleNode) newId (tdGroups dag1)
      finalGroups =
        Map.map
          (\g -> if tgSummaryTask g == Just staleId then g {tgSummaryTask = Just newId} else g)
          groupsWithNew
  Right
    ( newId
    , dag1
        { tdTasks = finalTasks
        , tdAgents = finalAgents
        , tdGroups = finalGroups
        }
    )

-- | Cancel a non-terminal task, refusing if any non-terminal downstream task depends on it.
cancelTask :: CanTask r => Proxy r -> Double -> TaskId -> Text -> TaskDag -> Either TaskError TaskDag
cancelTask _ now tid reason dag = do
  tn <- lookupTask tid dag
  when (isTerminal (tnStatus tn)) (Left (ErrTaskAlreadyTerminal tid))
  let liveDeps =
        [ tnId d
        | d <- Map.elems (tdTasks dag)
        , not (isTerminal (tnStatus d))
        , Set.member tid (tnBlockedBy d)
        ]
  when (not (null liveDeps)) $
    Left (ErrCancelWouldUnblockDependents tid liveDeps)
  ownerAg <- lookupAgent (tnOwner tn) dag
  let tn' = tn {tnStatus = TCancelled reason, tnUpdatedAt = now}
      tasks' = Map.insert tid tn' (tdTasks dag)
      ownerAg' = finishAgentTask tasks' (tnKind tn) tid ownerAg
  Right
    dag
      { tdTasks = tasks'
      , tdAgents = Map.insert (tnOwner tn) ownerAg' (tdAgents dag)
      }

-- | Whether a task is 'TPending' and every task in its 'tnBlockedBy' set is 'TCompleted'.
isUnblocked :: TaskDag -> TaskId -> Bool
isUnblocked dag tid =
  case Map.lookup tid (tdTasks dag) of
    Nothing -> False
    Just tn ->
      tnStatus tn == TPending
        && all (\bid -> maybe False (\b -> tnStatus b == TCompleted) (Map.lookup bid (tdTasks dag))) (Set.toList (tnBlockedBy tn))

-- | All currently unblocked 'TaskId's, sorted ascending by 'TaskId'.
readyTasks :: TaskDag -> [TaskId]
readyTasks dag = [tid | tid <- Map.keys (tdTasks dag), isUnblocked dag tid]

-- | Transition an unblocked 'TPending' task to 'TInProgress' and mark its owner 'AgRunning'.
startTask :: CanTask r => Proxy r -> Double -> TaskId -> TaskDag -> Either TaskError TaskDag
startTask _ now tid dag = do
  tn <- lookupTask tid dag
  when (isTerminal (tnStatus tn)) (Left (ErrTaskAlreadyTerminal tid))
  when (not (isUnblocked dag tid)) (Left (ErrTaskNotRunnable tid (tnStatus tn)))
  ownerAg <- lookupAgent (tnOwner tn) dag
  let tn' = tn {tnStatus = TInProgress, tnUpdatedAt = now}
      ownerAg' = ownerAg {agState = AgRunning, agSeq = agSeq ownerAg + 1}
  Right
    dag
      { tdTasks = Map.insert tid tn' (tdTasks dag)
      , tdAgents = Map.insert (tnOwner tn) ownerAg' (tdAgents dag)
      }

finishTaskWith :: Double -> TaskId -> TaskStatus -> Maybe Text -> TaskDag -> Either TaskError TaskDag
finishTaskWith now tid newStatus mSummary dag = do
  tn <- lookupTask tid dag
  when (isTerminal (tnStatus tn)) (Left (ErrTaskAlreadyTerminal tid))
  when (tnStatus tn == THeld) (Left (ErrTaskNotRunnable tid THeld))
  ownerAg <- lookupAgent (tnOwner tn) dag
  let tn' =
        tn
          { tnStatus = newStatus
          , tnUpdatedAt = now
          , tnSummary = case mSummary of
              Just _ -> mSummary
              Nothing -> tnSummary tn
          }
      tasks' = Map.insert tid tn' (tdTasks dag)
      ownerAg' = finishAgentTask tasks' (tnKind tn) tid ownerAg
  Right
    dag
      { tdTasks = tasks'
      , tdAgents = Map.insert (tnOwner tn) ownerAg' (tdAgents dag)
      }

-- | Mark a task 'TCompleted' with an optional summary and clean up its owner's lifecycle.
completeTask :: CanTask r => Proxy r -> Double -> TaskId -> Maybe Text -> TaskDag -> Either TaskError TaskDag
completeTask _ now tid mSummary dag = finishTaskWith now tid TCompleted mSummary dag

-- | Mark a task 'TFailed' with a failure reason and clean up its owner's lifecycle.
failTask :: CanTask r => Proxy r -> Double -> TaskId -> Text -> TaskDag -> Either TaskError TaskDag
failTask _ now tid reason dag = finishTaskWith now tid (TFailed reason) Nothing dag

-- | Create a visual 'TaskGroup' without altering execution dependencies.
createTaskGroup :: CanTask r => Proxy r -> Text -> [TaskId] -> Maybe TaskId -> TaskDag -> Either TaskError (GroupId, TaskDag)
createTaskGroup _ label members mSummary dag = do
  forM_ members (`lookupTask` dag)
  case mSummary of
    Nothing -> pure ()
    Just sid -> do
      sn <- lookupTask sid dag
      when (tnKind sn /= WorkTask) (Left (ErrSummaryMustBeWorkTask sid))
  let (gid, dag1) = nextGroupId dag
      grp =
        TaskGroup
          { tgId = gid
          , tgLabel = label
          , tgMembers = members
          , tgSummaryTask = mSummary
          }
      tasks' = foldl' (\m tid -> Map.adjust (\n -> n {tnGroup = Just gid}) tid m) (tdTasks dag1) members
  Right
    ( gid
    , dag1
        { tdTasks = tasks'
        , tdGroups = Map.insert gid grp (tdGroups dag1)
        }
    )

-- | Deterministic BFS upstream through 'tnBlockedBy' and replaced-by predecessors,
-- including already-completed tasks, returning unique ancestor IDs closest-first.
causalLineage :: TaskDag -> TaskId -> [TaskId]
causalLineage dag startId
  | not (Map.member startId (tdTasks dag)) = []
  | otherwise = bfs Seq.empty (Set.singleton startId) [] (directUpstream startId)
  where
    replacedFrom :: Map TaskId (Set TaskId)
    replacedFrom =
      Map.fromListWith
        Set.union
        [ (rep, Set.singleton (tnId n))
        | n <- Map.elems (tdTasks dag)
        , Just rep <- [tnReplacedBy n]
        ]

    directUpstream :: TaskId -> [TaskId]
    directUpstream tid =
      let blockers = maybe [] (Set.toAscList . tnBlockedBy) (Map.lookup tid (tdTasks dag))
          predecessors = maybe [] Set.toAscList (Map.lookup tid replacedFrom)
       in blockers <> predecessors

    bfs :: Seq TaskId -> Set TaskId -> [TaskId] -> [TaskId] -> [TaskId]
    bfs queue visited acc (n : ns)
      | Set.member n visited || not (Map.member n (tdTasks dag)) = bfs queue visited acc ns
      | otherwise = bfs (queue Seq.|> n) (Set.insert n visited) (n : acc) ns
    bfs queue visited acc [] =
      case Seq.viewl queue of
        Seq.EmptyL -> reverse acc
        x Seq.:< rest -> bfs rest visited acc (directUpstream x)

-- | Sorted non-terminal 'TaskId's sharing the given @compute_key@.
sharedComputeTasks :: TaskDag -> Text -> [TaskId]
sharedComputeTasks dag key =
  [ tid
  | (tid, tn) <- Map.toAscList (tdTasks dag)
  , not (isTerminal (tnStatus tn))
  , tnComputeKey tn == Just key
  ]
