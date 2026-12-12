-- | Event-driven interruptible wait hub, deterministic virtual-time
-- simulator, monotonic sequence tracking, and anti-nudging state machine.
module Fisher.Task.Wait
  ( ReturnWhen (..)
  , WaitTarget (..)
  , IncomingMsg (..)
  , WakeReason (..)
  , NudgeDecision (..)
  , checkNudge
  , WaitHub
  , newWaitHub
  , notifyExecDone
  , notifyTaskTerminal
  , notifyAgentActivity
  , latestAgentSeq
  , pushIncomingMsg
  , waitOn
  , waitNextAgent
  , SimEvent (..)
  , simWait
  ) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.STM
  ( STM
  , TQueue
  , TVar
  , atomically
  , modifyTVar'
  , newTQueueIO
  , newTVarIO
  , readTVar
  , readTVarIO
  , registerDelay
  , retry
  , tryReadTQueue
  , writeTQueue
  , writeTVar
  )
import Control.Exception (bracket)
import Data.Foldable (foldl')
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)

import Fisher.Task.Types (AgentId, AgentRecord (..), AgentState (..), TaskId)

-- | Completion policy when waiting on a list of tasks.
data ReturnWhen
  = WaitAny
  | WaitAll
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Condition a coordinator or agent waits on via 'waitOn' or 'simWait'.
data WaitTarget
  = WaitExec Text
  | WaitTasks [TaskId] ReturnWhen
  | WaitAgent AgentId Int
  deriving (Eq, Show)

-- | Message delivered to interrupt or wake a waiting agent.
data IncomingMsg = IncomingMsg
  { imFrom :: Text
  , imBody :: Text
  , imSeq :: Int
  }
  deriving (Eq, Show)

-- | Reason a 'waitOn', 'waitNextAgent', or 'simWait' call woke up.
data WakeReason
  = WakeExecDone Text
  | WakeTasksReady [TaskId]
  | WakeAgentActivity AgentId Int
  | WakeMessage IncomingMsg
  | WakeTimeout
  | WakeRejected Text
  deriving (Eq, Show)

-- | Anti-nudging decision derived from an agent's current 'AgentRecord'.
data NudgeDecision
  = AllowFollowUp
  | BlockNudgeRunning
  | EscalateToUser AgentState
  | BlockNudgeLimitReached
  deriving (Eq, Show)

-- | Enforce anti-nudging invariants: never interrupt actively running agents,
-- escalate user-paused/confirmation states, allow at most one un-replied nudge
-- for 'AgIdleWithoutReply', and block terminal agents.
checkNudge :: AgentRecord -> NudgeDecision
checkNudge ag = case agState ag of
  AgRunning -> BlockNudgeRunning
  AgPausedByUser -> EscalateToUser AgPausedByUser
  AgPendingConfirmation -> EscalateToUser AgPendingConfirmation
  AgIdleWithoutReply ->
    if agFollowUpSent ag == 0
      then AllowFollowUp
      else BlockNudgeLimitReached
  AgIdle -> AllowFollowUp
  AgTerminal -> BlockNudgeLimitReached

-- | Shared STM hub coordinating interruptible waits and monotonic sequence IDs.
data WaitHub = WaitHub
  { whExecDone :: TVar (Set Text)
  , whTerminalTasks :: TVar (Set TaskId)
  , whAgentSeqs :: TVar (Map AgentId Int)
  , whMsgSeq :: TVar Int
  , whMessages :: TQueue IncomingMsg
  }

-- | Create a fresh empty 'WaitHub'.
newWaitHub :: IO WaitHub
newWaitHub =
  WaitHub
    <$> newTVarIO Set.empty
    <*> newTVarIO Set.empty
    <*> newTVarIO Map.empty
    <*> newTVarIO 0
    <*> newTQueueIO

-- | Record that an execution ID has finished and wake matching 'WaitExec' waiters.
notifyExecDone :: WaitHub -> Text -> IO ()
notifyExecDone hub execId =
  atomically $ modifyTVar' (whExecDone hub) (Set.insert execId)

-- | Record that a task entered a terminal status and wake matching 'WaitTasks' waiters.
notifyTaskTerminal :: WaitHub -> TaskId -> IO ()
notifyTaskTerminal hub tid =
  atomically $ modifyTVar' (whTerminalTasks hub) (Set.insert tid)

-- | Increment an agent's monotonic @latest_seq@ counter and return the new value.
notifyAgentActivity :: WaitHub -> AgentId -> IO Int
notifyAgentActivity hub aid = atomically $ do
  seqs <- readTVar (whAgentSeqs hub)
  let nextSeq = Map.findWithDefault 0 aid seqs + 1
  writeTVar (whAgentSeqs hub) (Map.insert aid nextSeq seqs)
  pure nextSeq

-- | Read the latest recorded activity sequence number for an agent (0 if none).
latestAgentSeq :: WaitHub -> AgentId -> IO Int
latestAgentSeq hub aid =
  Map.findWithDefault 0 aid <$> readTVarIO (whAgentSeqs hub)

-- | Enqueue an incoming user or peer message, immediately waking active waiters.
pushIncomingMsg :: WaitHub -> Text -> Text -> IO IncomingMsg
pushIncomingMsg hub sender body = atomically $ do
  nextSeq <- (+ 1) <$> readTVar (whMsgSeq hub)
  writeTVar (whMsgSeq hub) nextSeq
  let msg = IncomingMsg {imFrom = sender, imBody = body, imSeq = nextSeq}
  writeTQueue (whMessages hub) msg
  pure msg

-- | Atomically wait on @target@ up to @timeoutSecs@, checking incoming messages
-- first, then target satisfaction, then timeout.
waitOn :: WaitHub -> Double -> WaitTarget -> IO WakeReason
waitOn hub timeoutSecs target
  | Just err <- validateTarget target = pure (WakeRejected err)
  | isNaN timeoutSecs = pure (WakeRejected "waitOn timeout must not be NaN")
  | timeoutSecs <= 0 =
      atomically $ fromMaybe WakeTimeout <$> tryCheckTarget hub target
  | isInfinite timeoutSecs =
      atomically $ tryCheckTarget hub target >>= maybe retry pure
  | otherwise = do
      mImmediate <- atomically (tryCheckTarget hub target)
      case mImmediate of
        Just reason -> pure reason
        Nothing -> waitWithDeadline hub timeoutSecs target

waitWithDeadline :: WaitHub -> Double -> WaitTarget -> IO WakeReason
waitWithDeadline hub timeoutSecs target =
  let totalMicros :: Integer
      totalMicros = ceiling (toRational timeoutSecs * 1000000)
      maxIntMicros :: Integer
      maxIntMicros = toInteger (maxBound :: Int)
   in if totalMicros <= maxIntMicros
        then do
          timedOutVar <- registerDelay (fromInteger totalMicros)
          awaitOrTimeout timedOutVar
        else do
          timedOutVar <- newTVarIO False
          bracket
            (forkIO (sleepChunks totalMicros maxIntMicros timedOutVar))
            killThread
            (\_ -> awaitOrTimeout timedOutVar)
  where
    awaitOrTimeout :: TVar Bool -> IO WakeReason
    awaitOrTimeout timedOutVar = atomically $ do
      mWake <- tryCheckTarget hub target
      case mWake of
        Just reason -> pure reason
        Nothing -> do
          timedOut <- readTVar timedOutVar
          if timedOut then pure WakeTimeout else retry

    sleepChunks :: Integer -> Integer -> TVar Bool -> IO ()
    sleepChunks remaining maxChunk timedOutVar
      | remaining <= 0 = atomically (writeTVar timedOutVar True)
      | otherwise = do
          let chunk = min remaining maxChunk
          chunkVar <- registerDelay (fromInteger chunk)
          atomically $ do
            done <- readTVar chunkVar
            if done then pure () else retry
          sleepChunks (remaining - chunk) maxChunk timedOutVar

-- | Wait for the next activity from @aid@ using a caller-owned cursor map,
-- updating the cursor only when 'WakeAgentActivity' is delivered.
waitNextAgent :: WaitHub -> TVar (Map AgentId Int) -> AgentId -> Double -> IO WakeReason
waitNextAgent hub cursorVar aid timeoutSecs = do
  sinceSeq <- Map.findWithDefault 0 aid <$> readTVarIO cursorVar
  reason <- waitOn hub timeoutSecs (WaitAgent aid sinceSeq)
  case reason of
    WakeAgentActivity wakeAid newSeq ->
      atomically $ modifyTVar' cursorVar (Map.insertWith max wakeAid newSeq)
    _ -> pure ()
  pure reason

tryCheckTarget :: WaitHub -> WaitTarget -> STM (Maybe WakeReason)
tryCheckTarget hub target = do
  mMsg <- tryReadTQueue (whMessages hub)
  case mMsg of
    Just msg -> pure (Just (WakeMessage msg))
    Nothing -> case target of
      WaitExec _ -> do
        execDone <- readTVar (whExecDone hub)
        pure (checkTarget execDone Set.empty Map.empty target)
      WaitTasks _ _ -> do
        termTasks <- readTVar (whTerminalTasks hub)
        pure (checkTarget Set.empty termTasks Map.empty target)
      WaitAgent _ _ -> do
        agentSeqs <- readTVar (whAgentSeqs hub)
        pure (checkTarget Set.empty Set.empty agentSeqs target)

-- | Event in the deterministic virtual-time wait simulator.
data SimEvent
  = SimExecDone Double Text
  | SimTaskTerminal Double TaskId
  | SimAgentActivity Double AgentId
  | SimMessage Double Text Text
  deriving (Eq, Show)

simEventTime :: SimEvent -> Double
simEventTime = \case
  SimExecDone t _ -> t
  SimTaskTerminal t _ -> t
  SimAgentActivity t _ -> t
  SimMessage t _ _ -> t

data SimState = SimState
  { ssExecDone :: Set Text
  , ssTerminalTasks :: Set TaskId
  , ssAgentSeqs :: Map AgentId Int
  }

emptySimState :: SimState
emptySimState = SimState Set.empty Set.empty Map.empty

applySimNonMsg :: SimEvent -> SimState -> SimState
applySimNonMsg ev st = case ev of
  SimExecDone _ eid ->
    st {ssExecDone = Set.insert eid (ssExecDone st)}
  SimTaskTerminal _ tid ->
    st {ssTerminalTasks = Set.insert tid (ssTerminalTasks st)}
  SimAgentActivity _ aid ->
    st {ssAgentSeqs = Map.insertWith (+) aid 1 (ssAgentSeqs st)}
  SimMessage {} -> st

-- | Deterministic virtual-time interpreter matching 'WaitHub' priority order
-- (@WakeMessage@ > target satisfied > @WakeTimeout@) without sleeps.
-- Like 'WaitHub' (where @whExecDone@, @whTerminalTasks@, and @whAgentSeqs@
-- persist across @waitOn@ calls while only @whMessages@ pops delivered
-- messages), non-message events are retained in the returned event list so
-- sequential @simWait@ calls compose identically to @WaitHub@.
simWait :: Double -> [SimEvent] -> Double -> WaitTarget -> (Double, WakeReason, [SimEvent])
simWait now events timeoutSecs target
  | Just err <- validateTarget target = (now, WakeRejected err, events)
  | isNaN now || isNaN timeoutSecs =
      (now, WakeRejected "simWait time and timeout must not be NaN", events)
  | otherwise =
      let deadline =
            if isInfinite timeoutSecs && timeoutSecs > 0
              then timeoutSecs
              else now + max 0 timeoutSecs
          sorted = sortOn simEventTime events
          (pastOrNow, afterNow) = span (\e -> simEventTime e <= now) sorted
       in case extractFirstMessage pastOrNow of
            Just (msg, restPast) ->
              (now, WakeMessage msg, restPast <> afterNow)
            Nothing ->
              let st0 = foldl' (flip applySimNonMsg) emptySimState pastOrNow
               in case checkTarget (ssExecDone st0) (ssTerminalTasks st0) (ssAgentSeqs st0) target of
                    Just reason -> (now, reason, sorted)
                    Nothing -> stepFuture deadline sorted (reverse pastOrNow) st0 afterNow target

stepFuture ::
  Double ->
  [SimEvent] ->
  [SimEvent] ->
  SimState ->
  [SimEvent] ->
  WaitTarget ->
  (Double, WakeReason, [SimEvent])
stepFuture deadline sortedEvents seenRev0 st0 evs0 target = go seenRev0 st0 evs0
  where
    go _ _ [] = (deadline, WakeTimeout, sortedEvents)
    go seenRev curSt evs@(e : _)
      | simEventTime e > deadline = (deadline, WakeTimeout, sortedEvents)
      | otherwise =
          let t = simEventTime e
              (atT, later) = span (\x -> simEventTime x == t) evs
           in case extractFirstMessage atT of
                Just (msg, restAtT) ->
                  (t, WakeMessage msg, reverse seenRev <> restAtT <> later)
                Nothing -> goAtT t seenRev curSt atT atT later

    goAtT _ seenRev curSt fullAtT [] later =
      go (reverse fullAtT <> seenRev) curSt later
    goAtT t seenRev curSt fullAtT (x : xs) later =
      let nextSt = applySimNonMsg x curSt
       in case checkTarget (ssExecDone nextSt) (ssTerminalTasks nextSt) (ssAgentSeqs nextSt) target of
            Just reason -> (t, reason, sortedEvents)
            Nothing -> goAtT t seenRev nextSt fullAtT xs later

extractFirstMessage :: [SimEvent] -> Maybe (IncomingMsg, [SimEvent])
extractFirstMessage = go []
  where
    go _ [] = Nothing
    go acc (ev : rest) = case ev of
      SimMessage _ sender body ->
        Just (IncomingMsg {imFrom = sender, imBody = body, imSeq = 1}, reverse acc <> rest)
      _ -> go (ev : acc) rest

validateTarget :: WaitTarget -> Maybe Text
validateTarget = \case
  WaitExec _ -> Nothing
  WaitTasks tids _
    | null tids -> Just "WaitTasks requires a non-empty task list"
    | otherwise -> Nothing
  WaitAgent _ sinceSeq
    | sinceSeq < 0 -> Just "WaitAgent requires non-negative since_seq"
    | otherwise -> Nothing

checkTarget :: Set Text -> Set TaskId -> Map AgentId Int -> WaitTarget -> Maybe WakeReason
checkTarget execDone termTasks agentSeqs = \case
  WaitExec eid
    | Set.member eid execDone -> Just (WakeExecDone eid)
    | otherwise -> Nothing
  WaitTasks tids returnWhen ->
    let uniqTids = dedupPreservingOrder tids
        ready = filter (`Set.member` termTasks) uniqTids
     in case returnWhen of
          WaitAny
            | not (null ready) -> Just (WakeTasksReady ready)
            | otherwise -> Nothing
          WaitAll
            | length ready == length uniqTids -> Just (WakeTasksReady ready)
            | otherwise -> Nothing
  WaitAgent aid sinceSeq ->
    let curSeq = Map.findWithDefault 0 aid agentSeqs
     in if curSeq > sinceSeq
          then Just (WakeAgentActivity aid curSeq)
          else Nothing

dedupPreservingOrder :: Ord a => [a] -> [a]
dedupPreservingOrder = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs
