module Fisher.Task.WaitSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (newTVarIO, readTVarIO)
import qualified Data.Map.Strict as Map
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Test.Hspec

import Fisher.Role (Role (..))
import Fisher.Task.Types
import Fisher.Task.Wait

mkAgent :: AgentId -> AgentState -> Int -> AgentRecord
mkAgent aid st followUps =
  AgentRecord
    { agId = aid
    , agRole = Helper
    , agLifecycle = WorkTask
    , agDomain = "lean"
    , agState = st
    , agAssigned = []
    , agHistory = []
    , agSeq = 0
    , agFollowUpSent = followUps
    }

isWakeRejected :: WakeReason -> Bool
isWakeRejected = \case
  WakeRejected _ -> True
  _ -> False

spec :: Spec
spec = describe "Fisher.Task.Wait" $ do
  it "checkNudge blocks AgRunning, escalates AgPausedByUser/AgPendingConfirmation, allows at most 1 follow-up for AgIdleWithoutReply, blocks AgTerminal" $ do
    let aid = AgentId "helper-1"
    checkNudge (mkAgent aid AgIdle 0) `shouldBe` AllowFollowUp
    checkNudge (mkAgent aid AgRunning 0) `shouldBe` BlockNudgeRunning
    checkNudge (mkAgent aid AgPausedByUser 0) `shouldBe` EscalateToUser AgPausedByUser
    checkNudge (mkAgent aid AgPendingConfirmation 0) `shouldBe` EscalateToUser AgPendingConfirmation
    checkNudge (mkAgent aid AgIdleWithoutReply 0) `shouldBe` AllowFollowUp
    checkNudge (mkAgent aid AgIdleWithoutReply 1) `shouldBe` BlockNudgeLimitReached
    checkNudge (mkAgent aid AgIdleWithoutReply 2) `shouldBe` BlockNudgeLimitReached
    checkNudge (mkAgent aid AgTerminal 0) `shouldBe` BlockNudgeLimitReached

  it "simWait handles WaitAny, WaitAll, WaitExec, monotonic WaitAgent since_seq/latest_seq, early WakeMessage interrupt, WakeTimeout, and WakeRejected on negative since_seq or empty task list" $ do
    let t1 = TaskId "T-1"
        t2 = TaskId "T-2"
        t3 = TaskId "T-3"
        a1 = AgentId "helper-1"
        a2 = AgentId "helper-2"

    -- Validation rejections do not advance clock or consume events
    let sampleEvents = [SimExecDone 1.0 "e-1", SimTaskTerminal 2.0 t1]
    let (clkBadTasks, rBadTasks, remBadTasks) = simWait 5.0 sampleEvents 10.0 (WaitTasks [] WaitAny)
    clkBadTasks `shouldBe` 5.0
    rBadTasks `shouldSatisfy` isWakeRejected
    remBadTasks `shouldBe` sampleEvents

    let (clkBadAll, rBadAll, remBadAll) = simWait 5.0 sampleEvents 10.0 (WaitTasks [] WaitAll)
    clkBadAll `shouldBe` 5.0
    rBadAll `shouldSatisfy` isWakeRejected
    remBadAll `shouldBe` sampleEvents

    let (clkBadSeq, rBadSeq, remBadSeq) = simWait 5.0 sampleEvents 10.0 (WaitAgent a1 (-1))
    clkBadSeq `shouldBe` 5.0
    rBadSeq `shouldSatisfy` isWakeRejected
    remBadSeq `shouldBe` sampleEvents

    let (clkNan, rNan, remNan) = simWait 5.0 sampleEvents (0 / 0) (WaitExec "e-1")
    clkNan `shouldBe` 5.0
    rNan `shouldSatisfy` isWakeRejected
    remNan `shouldBe` sampleEvents

    -- WaitExec skips non-matching execs, wakes on matching exec, and times out when absent
    simWait 0.0 [SimExecDone 1.0 "other", SimExecDone 2.5 "target", SimExecDone 4.0 "later"] 10.0 (WaitExec "target")
      `shouldBe` (2.5, WakeExecDone "target", [SimExecDone 4.0 "later"])
    simWait 0.0 [SimExecDone 1.0 "other", SimExecDone 5.0 "target"] 3.0 (WaitExec "target")
      `shouldBe` (3.0, WakeTimeout, [SimExecDone 5.0 "target"])

    -- WaitAny wakes on first terminal task and preserves later events
    simWait 0.0 [SimTaskTerminal 1.5 t2, SimTaskTerminal 3.0 t1] 10.0 (WaitTasks [t1, t2, t3] WaitAny)
      `shouldBe` (1.5, WakeTasksReady [t2], [SimTaskTerminal 3.0 t1])

    -- WaitAll waits until all requested tasks are terminal, deduplicating requested IDs
    simWait 0.0 [SimTaskTerminal 1.0 t2, SimTaskTerminal 2.0 t3, SimTaskTerminal 3.5 t1, SimExecDone 4.0 "e"] 10.0 (WaitTasks [t1, t2, t1] WaitAll)
      `shouldBe` (3.5, WakeTasksReady [t1, t2], [SimExecDone 4.0 "e"])

    -- WaitAll times out if one task only finishes after deadline
    simWait 0.0 [SimTaskTerminal 1.0 t1, SimTaskTerminal 6.0 t2] 5.0 (WaitTasks [t1, t2] WaitAll)
      `shouldBe` (5.0, WakeTimeout, [SimTaskTerminal 6.0 t2])

    -- Monotonic WaitAgent since_seq/latest_seq tracking across events (ignoring other agents)
    let agentEvents =
          [ SimAgentActivity 1.0 a2
          , SimAgentActivity 2.0 a1
          , SimAgentActivity 3.0 a2
          , SimAgentActivity 4.0 a1
          , SimAgentActivity 5.0 a1
          ]
    simWait 0.0 agentEvents 10.0 (WaitAgent a1 0)
      `shouldBe` (2.0, WakeAgentActivity a1 1, [SimAgentActivity 3.0 a2, SimAgentActivity 4.0 a1, SimAgentActivity 5.0 a1])
    simWait 0.0 agentEvents 10.0 (WaitAgent a1 1)
      `shouldBe` (4.0, WakeAgentActivity a1 2, [SimAgentActivity 5.0 a1])
    simWait 0.0 agentEvents 10.0 (WaitAgent a1 2)
      `shouldBe` (5.0, WakeAgentActivity a1 3, [])
    simWait 0.0 agentEvents 10.0 (WaitAgent a1 3)
      `shouldBe` (10.0, WakeTimeout, [])

    -- Early WakeMessage interrupt before target completion (even if event list is unsorted)
    simWait 0.0 [SimTaskTerminal 3.0 t1, SimMessage 0.5 "user" "halt"] 10.0 (WaitTasks [t1] WaitAny)
      `shouldBe` (0.5, WakeMessage (IncomingMsg "user" "halt" 1), [SimTaskTerminal 3.0 t1])

    -- Priority order: WakeMessage beats simultaneously satisfied target at the exact same timestamp
    simWait 0.0 [SimTaskTerminal 1.0 t1, SimMessage 1.0 "peer" "check this"] 10.0 (WaitTasks [t1] WaitAny)
      `shouldBe` (1.0, WakeMessage (IncomingMsg "peer" "check this" 1), [SimTaskTerminal 1.0 t1])

    -- Negative and zero timeouts never move clock backwards and behave as immediate non-blocking check
    simWait 10.0 [SimTaskTerminal 12.0 t1] 0.0 (WaitTasks [t1] WaitAny)
      `shouldBe` (10.0, WakeTimeout, [SimTaskTerminal 12.0 t1])
    simWait 10.0 [SimTaskTerminal 12.0 t1] (-5.0) (WaitTasks [t1] WaitAny)
      `shouldBe` (10.0, WakeTimeout, [SimTaskTerminal 12.0 t1])
    simWait 10.0 [SimTaskTerminal 8.0 t1, SimMessage 9.0 "user" "now"] (-5.0) (WaitTasks [t1] WaitAny)
      `shouldBe` (10.0, WakeMessage (IncomingMsg "user" "now" 1), [SimTaskTerminal 8.0 t1])

  it "real WaitHub wakes early (< 0.2s) on pushIncomingMsg during a 30s wait" $ do
    hub <- newWaitHub
    let t1 = TaskId "T-1"
    start <- getCurrentTime
    reason <- withAsync (threadDelay 20000 >> pushIncomingMsg hub "user" "interrupt") $ \_ ->
      waitOn hub 30.0 (WaitTasks [t1] WaitAll)
    end <- getCurrentTime
    let elapsed = realToFrac (diffUTCTime end start) :: Double
    reason `shouldBe` WakeMessage (IncomingMsg {imFrom = "user", imBody = "interrupt", imSeq = 1})
    elapsed `shouldSatisfy` (< 0.2)

    -- Very large duration (> maxBound Int microseconds) never overflows and also wakes early
    startBig <- getCurrentTime
    reasonBig <- withAsync (threadDelay 15000 >> pushIncomingMsg hub "user" "wake-big") $ \_ ->
      waitOn hub 1.0e20 (WaitExec "never-done")
    endBig <- getCurrentTime
    let elapsedBig = realToFrac (diffUTCTime endBig startBig) :: Double
    reasonBig `shouldBe` WakeMessage (IncomingMsg {imFrom = "user", imBody = "wake-big", imSeq = 2})
    elapsedBig `shouldSatisfy` (< 0.2)

    -- Also verify immediate validation rejections & non-positive timeout on real WaitHub
    waitOn hub 1.0 (WaitTasks [] WaitAny) >>= (`shouldSatisfy` isWakeRejected)
    waitOn hub 1.0 (WaitAgent (AgentId "a") (-1)) >>= (`shouldSatisfy` isWakeRejected)
    waitOn hub (0 / 0) (WaitExec "never-done") >>= (`shouldSatisfy` isWakeRejected)
    waitOn hub (-1.0) (WaitExec "never-done") >>= (`shouldBe` WakeTimeout)
    waitOn hub 0.0 (WaitExec "never-done") >>= (`shouldBe` WakeTimeout)

  it "real WaitHub matches simWait on WaitAny, WaitAll, and waitNextAgent cursor tracking" $ do
    let t1 = TaskId "T-1"
        t2 = TaskId "T-2"
        a1 = AgentId "helper-1"

    -- 1. WaitExec concurrent wakeup
    hubExec <- newWaitHub
    rRealExec <- withAsync (threadDelay 10000 >> notifyExecDone hubExec "exec-42") $ \_ ->
      waitOn hubExec 2.0 (WaitExec "exec-42")
    let (_, rSimExec, _) = simWait 0.0 [SimExecDone 0.01 "exec-42"] 2.0 (WaitExec "exec-42")
    rRealExec `shouldBe` rSimExec
    rRealExec `shouldBe` WakeExecDone "exec-42"

    -- 2. WaitAny parity (single terminal task finishes during wait)
    hubAny <- newWaitHub
    rRealAny <- withAsync (threadDelay 10000 >> notifyTaskTerminal hubAny t2) $ \_ ->
      waitOn hubAny 2.0 (WaitTasks [t1, t2] WaitAny)
    let (_, rSimAny, _) = simWait 0.0 [SimTaskTerminal 0.01 t2, SimTaskTerminal 0.05 t1] 2.0 (WaitTasks [t1, t2] WaitAny)
    rRealAny `shouldBe` rSimAny
    rRealAny `shouldBe` WakeTasksReady [t2]

    -- Priority order on real WaitHub: incoming message preempts already-satisfied target
    hubPrio <- newWaitHub
    notifyTaskTerminal hubPrio t1
    pushed <- pushIncomingMsg hubPrio "user" "priority"
    rPrio <- waitOn hubPrio 1.0 (WaitTasks [t1] WaitAny)
    rPrio `shouldBe` WakeMessage pushed
    -- Subsequent wait immediately sees t1 is still terminal
    waitOn hubPrio 0.0 (WaitTasks [t1] WaitAny) >>= (`shouldBe` WakeTasksReady [t1])

    -- 3. WaitAll parity
    hubAll <- newWaitHub
    rRealAll <- withAsync (threadDelay 10000 >> notifyTaskTerminal hubAll t2 >> threadDelay 10000 >> notifyTaskTerminal hubAll t1) $ \_ ->
      waitOn hubAll 2.0 (WaitTasks [t1, t2] WaitAll)
    let (_, rSimAll, _) = simWait 0.0 [SimTaskTerminal 0.01 t2, SimTaskTerminal 0.02 t1] 2.0 (WaitTasks [t1, t2] WaitAll)
    rRealAll `shouldBe` rSimAll
    rRealAll `shouldBe` WakeTasksReady [t1, t2]

    -- 4. waitNextAgent cursor tracking parity with simWait
    hubAg <- newWaitHub
    cursorVar <- newTVarIO Map.empty
    latestAgentSeq hubAg a1 >>= (`shouldBe` 0)

    seq1 <- notifyAgentActivity hubAg a1
    seq1 `shouldBe` 1
    latestAgentSeq hubAg a1 >>= (`shouldBe` 1)

    -- First waitNextAgent sees seq 1 and advances cursor to 1
    rAg1 <- waitNextAgent hubAg cursorVar a1 1.0
    let (_, rSimAg1, _) = simWait 0.0 [SimAgentActivity 0.5 a1] 1.0 (WaitAgent a1 0)
    rAg1 `shouldBe` rSimAg1
    rAg1 `shouldBe` WakeAgentActivity a1 1
    (Map.lookup a1 <$> readTVarIO cursorVar) >>= (`shouldBe` Just 1)

    -- No new activity -> subsequent waitNextAgent times out (matches simWait with since_seq=1)
    rAgTimeout <- waitNextAgent hubAg cursorVar a1 0.02
    let (_, rSimAgTimeout, _) = simWait 0.0 [SimAgentActivity 0.005 a1] 0.02 (WaitAgent a1 1)
    rAgTimeout `shouldBe` rSimAgTimeout
    rAgTimeout `shouldBe` WakeTimeout

    -- New activity -> increments to 2; if interrupted by WakeMessage first, cursor stays at 1 until activity delivered
    seq2 <- notifyAgentActivity hubAg a1
    seq2 `shouldBe` 2
    msg2 <- pushIncomingMsg hubAg "user" "hold on"
    rAgInterrupt <- waitNextAgent hubAg cursorVar a1 1.0
    rAgInterrupt `shouldBe` WakeMessage msg2
    (Map.lookup a1 <$> readTVarIO cursorVar) >>= (`shouldBe` Just 1)

    -- Now waitNextAgent delivers WakeAgentActivity a1 2 and updates cursor to 2
    rAg2 <- waitNextAgent hubAg cursorVar a1 1.0
    let (_, rSimAg2, _) = simWait 0.0 [SimAgentActivity 0.1 a1, SimAgentActivity 0.2 a1] 1.0 (WaitAgent a1 1)
    rAg2 `shouldBe` rSimAg2
    rAg2 `shouldBe` WakeAgentActivity a1 2
    (Map.lookup a1 <$> readTVarIO cursorVar) >>= (`shouldBe` Just 2)

    -- Concurrent notifyAgentActivity during waitNextAgent wakes with seq 3
    rAg3 <- withAsync (threadDelay 10000 >> notifyAgentActivity hubAg a1) $ \_ ->
      waitNextAgent hubAg cursorVar a1 2.0
    rAg3 `shouldBe` WakeAgentActivity a1 3
    (Map.lookup a1 <$> readTVarIO cursorVar) >>= (`shouldBe` Just 3)
