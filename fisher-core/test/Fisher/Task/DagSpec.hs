{-# LANGUAGE DataKinds #-}

module Fisher.Task.DagSpec (spec) where

import Data.Aeson (Value (..), eitherDecode, encode, fromJSON, toJSON, Result (..))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Fisher.Role (Role (..))
import Fisher.Task.Dag
import Fisher.Task.Types

mkBatchSpec :: Text -> TaskKind -> TargetAssign -> BatchSpec
mkBatchSpec key kind target =
  BatchSpec
    { bsTempKey = key
    , bsKind = kind
    , bsTitle = "title-" <> key
    , bsDescription = "desc-" <> key
    , bsDomain = "lean"
    , bsGroup = Nothing
    , bsTarget = target
    , bsBlockedByExisting = []
    , bsBlockedByBatch = []
    , bsParentIdea = Nothing
    , bsComputeKey = Nothing
    }

coord :: Proxy 'Coordinator
coord = Proxy

spec :: Spec
spec = do
  describe "Fisher.Task.Dag" $ do
    it "IdeaTask auto-spawns 1:1 Worker, transitions to AgTerminal on completion, and refuses reuse" $ do
      let spec1 = mkBatchSpec "idea1" IdeaTask AssignAutoIdea
      case createTaskBatch coord 1.0 [spec1] emptyDag of
        Left err -> expectationFailure ("unexpected error: " <> show err)
        Right ([tid], dag1) -> do
          let workerId = AgentId ("worker-" <> unTaskId tid)
          case Map.lookup tid (tdTasks dag1) of
            Nothing -> expectationFailure "missing created task"
            Just tn -> do
              tnKind tn `shouldBe` IdeaTask
              tnRole tn `shouldBe` Worker
              tnOwner tn `shouldBe` workerId
              tnStatus tn `shouldBe` TPending
          case Map.lookup workerId (tdAgents dag1) of
            Nothing -> expectationFailure "missing auto-spawned worker"
            Just ag -> do
              agRole ag `shouldBe` Worker
              agLifecycle ag `shouldBe` IdeaTask
              agDomain ag `shouldBe` "lean"
              agState ag `shouldBe` AgIdle
              agAssigned ag `shouldBe` [tid]
              agHistory ag `shouldBe` []
          isUnblocked dag1 tid `shouldBe` True
          readyTasks dag1 `shouldBe` [tid]
          checkWorkerReuse dag1 workerId "lean" `shouldBe` Left (ReuseIdeaAgent workerId)

          dag2 <- either (fail . show) pure (startTask coord 2.0 tid dag1)
          fmap tnStatus (Map.lookup tid (tdTasks dag2)) `shouldBe` Just TInProgress
          fmap agState (Map.lookup workerId (tdAgents dag2)) `shouldBe` Just AgRunning
          fmap agSeq (Map.lookup workerId (tdAgents dag2)) `shouldBe` Just 1
          readyTasks dag2 `shouldBe` []

          dag3 <- either (fail . show) pure (completeTask coord 3.0 tid (Just "proved") dag2)
          fmap tnStatus (Map.lookup tid (tdTasks dag3)) `shouldBe` Just TCompleted
          fmap tnSummary (Map.lookup tid (tdTasks dag3)) `shouldBe` Just (Just "proved")
          case Map.lookup workerId (tdAgents dag3) of
            Nothing -> expectationFailure "worker missing after completion"
            Just ag -> do
              agState ag `shouldBe` AgTerminal
              agAssigned ag `shouldBe` []
              agHistory ag `shouldBe` [tid]
              agSeq ag `shouldBe` 2
              agFollowUpSent ag `shouldBe` 0
          checkWorkerReuse dag3 workerId "lean" `shouldBe` Left (ReuseIdeaAgent workerId)
          createTaskBatch coord 4.0 [mkBatchSpec "w" WorkTask (AssignAgent workerId)] dag3
            `shouldBe` Left (ErrReuseRejected (ReuseIdeaAgent workerId))
          createTaskBatch coord 4.0 [mkBatchSpec "bad-idea" IdeaTask AssignSelf] dag3
            `shouldBe` Left ErrInvalidIdeaAssign
          createTaskBatch coord 4.0 [mkBatchSpec "bad-work" WorkTask AssignAutoIdea] dag3
            `shouldBe` Left ErrInvalidWorkAssign
        Right (other, _) -> expectationFailure ("expected 1 task, got: " <> show other)

    it "IdeaTask blocked by WorkTask is rejected with ErrIdeaBlockedByWork" $ do
      (workId, dag1) <- case createTaskBatch coord 1.0 [mkBatchSpec "w1" WorkTask AssignSelf] emptyDag of
        Right ([wid], d) -> pure (wid, d)
        other -> fail ("setup failed: " <> show other)
      let badExisting = (mkBatchSpec "i1" IdeaTask AssignAutoIdea) {bsBlockedByExisting = [workId]}
      case createTaskBatch coord 2.0 [badExisting] dag1 of
        Left (ErrIdeaBlockedByWork _ blocker) -> blocker `shouldBe` workId
        other -> expectationFailure ("expected ErrIdeaBlockedByWork, got: " <> show other)

      let wSpec = mkBatchSpec "bw" WorkTask AssignSelf
          iSpec = (mkBatchSpec "bi" IdeaTask AssignAutoIdea) {bsBlockedByBatch = ["bw"]}
      case createTaskBatch coord 2.0 [wSpec, iSpec] dag1 of
        Left (ErrIdeaBlockedByWork _ _) -> pure ()
        other -> expectationFailure ("expected in-batch ErrIdeaBlockedByWork, got: " <> show other)

    it "proposeChildIdea works for Coordinator, Planner, and Worker and rejects non-Idea parent" $ do
      ([rootIdea, workId], dag1) <-
        either (fail . show) pure $
          createTaskBatch
            coord
            1.0
            [ (mkBatchSpec "root" IdeaTask AssignAutoIdea) {bsDomain = "nat"}
            , mkBatchSpec "work" WorkTask AssignSelf
            ]
            emptyDag
      (cWorker, dag2) <-
        either (fail . show) pure $
          proposeChildIdea (Proxy :: Proxy 'Worker) 2.0 rootIdea "worker follow-up" "try induction" dag1
      (cPlanner, dag3) <-
        either (fail . show) pure $
          proposeChildIdea (Proxy :: Proxy 'Planner) 3.0 cWorker "planner follow-up" "split cases" dag2
      (cCoord, dag4) <-
        either (fail . show) pure $
          proposeChildIdea coord 4.0 rootIdea "coord follow-up" "check lemma" dag3

      case Map.lookup cWorker (tdTasks dag4) of
        Nothing -> expectationFailure "missing worker child idea"
        Just tn -> do
          tnKind tn `shouldBe` IdeaTask
          tnParentIdea tn `shouldBe` Just rootIdea
          tnBlockedBy tn `shouldBe` Set.empty
          tnDomain tn `shouldBe` "nat"
          tnOwner tn `shouldBe` AgentId ("worker-" <> unTaskId cWorker)
      fmap tnParentIdea (Map.lookup cPlanner (tdTasks dag4)) `shouldBe` Just (Just cWorker)
      fmap tnParentIdea (Map.lookup cCoord (tdTasks dag4)) `shouldBe` Just (Just rootIdea)

      proposeChildIdea (Proxy :: Proxy 'Worker) 5.0 workId "bad" "not idea" dag4
        `shouldBe` Left (ErrParentNotIdea workId)
      proposeChildIdea (Proxy :: Proxy 'Planner) 5.0 (TaskId "T-999") "bad" "missing" dag4
        `shouldBe` Left (ErrUnknownTask (TaskId "T-999"))

    it "checkWorkerReuse rejects busy/running/paused/domain-mismatched agents and allows idle domain-matched Helper/Retriever/Summarizer" $ do
      createWorkAgent coord Worker "lean" emptyDag `shouldBe` Left (ErrInvalidWorkRole Worker)
      createWorkAgent coord Planner "lean" emptyDag `shouldBe` Left (ErrInvalidWorkRole Planner)
      createWorkAgent coord Verifier "lean" emptyDag `shouldBe` Left (ErrInvalidWorkRole Verifier)
      createWorkAgent coord Judge "lean" emptyDag `shouldBe` Left (ErrInvalidWorkRole Judge)
      createWorkAgent coord Coordinator "lean" emptyDag `shouldBe` Left (ErrInvalidWorkRole Coordinator)

      (helperId, d1) <- either (fail . show) pure (createWorkAgent coord Helper "lean" emptyDag)
      (retId, d2) <- either (fail . show) pure (createWorkAgent coord Retriever "lean" d1)
      (sumId, d3) <- either (fail . show) pure (createWorkAgent coord Summarizer "lean" d2)

      checkWorkerReuse d3 (AgentId "missing") "lean" `shouldBe` Left (ReuseUnknownAgent (AgentId "missing"))
      checkWorkerReuse d3 helperId "lean" `shouldBe` Right ()
      checkWorkerReuse d3 retId "lean" `shouldBe` Right ()
      checkWorkerReuse d3 sumId "lean" `shouldBe` Right ()
      checkWorkerReuse d3 helperId "math" `shouldBe` Left (ReuseDomainMismatch helperId "math" "lean")

      ([t1], d4) <- either (fail . show) pure (createTaskBatch coord 1.0 [mkBatchSpec "h1" WorkTask (AssignAgent helperId)] d3)
      checkWorkerReuse d4 helperId "lean" `shouldBe` Left (ReuseAgentBusy helperId AgIdle [t1])

      d5 <- either (fail . show) pure (startTask coord 2.0 t1 d4)
      checkWorkerReuse d5 helperId "lean" `shouldBe` Left (ReuseAgentBusy helperId AgRunning [t1])

      let dPaused = d5 {tdAgents = Map.adjust (\a -> a {agState = AgPausedByUser}) helperId (tdAgents d5)}
      checkWorkerReuse dPaused helperId "lean" `shouldBe` Left (ReuseAgentBusy helperId AgPausedByUser [t1])

      let dConfirm = d5 {tdAgents = Map.adjust (\a -> a {agState = AgPendingConfirmation}) helperId (tdAgents d5)}
      checkWorkerReuse dConfirm helperId "lean" `shouldBe` Left (ReuseAgentBusy helperId AgPendingConfirmation [t1])

      d6 <- either (fail . show) pure (completeTask coord 3.0 t1 (Just "done") d5)
      checkWorkerReuse d6 helperId "lean" `shouldBe` Right ()
      checkWorkerReuse d6 helperId "math" `shouldBe` Left (ReuseDomainMismatch helperId "math" "lean")

      let dIdleNoReply = d6 {tdAgents = Map.adjust (\a -> a {agState = AgIdleWithoutReply}) helperId (tdAgents d6)}
      checkWorkerReuse dIdleNoReply helperId "lean" `shouldBe` Right ()

      let dHistMismatch =
            d6
              { tdTasks = Map.adjust (\t -> t {tnDomain = "other"}) t1 (tdTasks d6)
              }
      checkWorkerReuse dHistMismatch helperId "lean" `shouldBe` Left (ReuseDomainMismatch helperId "lean" "other")

    it "createTaskBatch wires blocked_by atomically, allows already-completed blockers, detects cycles, and rolls back on reuse failure or duplicate agent in same batch" $ do
      ([tDone], d1) <- either (fail . show) pure (createTaskBatch coord 1.0 [mkBatchSpec "done" IdeaTask AssignAutoIdea] emptyDag)
      d2 <- either (fail . show) pure (startTask coord 2.0 tDone d1)
      d3 <- either (fail . show) pure (completeTask coord 3.0 tDone (Just "ok") d2)

      let sA = (mkBatchSpec "a" IdeaTask AssignAutoIdea) {bsBlockedByExisting = [tDone]}
          sB = (mkBatchSpec "b" IdeaTask AssignAutoIdea) {bsBlockedByBatch = ["a"]}
      ([tA, tB], d4) <- either (fail . show) pure (createTaskBatch coord 4.0 [sA, sB] d3)
      isUnblocked d4 tA `shouldBe` True
      isUnblocked d4 tB `shouldBe` False
      readyTasks d4 `shouldBe` [tA]
      fmap tnBlockedBy (Map.lookup tA (tdTasks d4)) `shouldBe` Just (Set.singleton tDone)
      fmap tnBlockedBy (Map.lookup tB (tdTasks d4)) `shouldBe` Just (Set.singleton tA)

      -- Self-loop and multi-node cycle rejected atomically
      let selfLoop = (mkBatchSpec "loop" IdeaTask AssignAutoIdea) {bsBlockedByBatch = ["loop"]}
      case createTaskBatch coord 5.0 [selfLoop] d4 of
        Left (ErrCycleDetected cyc) -> cyc `shouldSatisfy` (not . null)
        other -> expectationFailure ("expected ErrCycleDetected for self-loop, got: " <> show other)

      let cyc1 = (mkBatchSpec "c1" IdeaTask AssignAutoIdea) {bsBlockedByBatch = ["c2"]}
          cyc2 = (mkBatchSpec "c2" IdeaTask AssignAutoIdea) {bsBlockedByBatch = ["c1"]}
      case createTaskBatch coord 5.0 [cyc1, cyc2] d4 of
        Left (ErrCycleDetected cyc) -> length cyc `shouldSatisfy` (>= 2)
        other -> expectationFailure ("expected ErrCycleDetected for 2-cycle, got: " <> show other)

      -- Duplicate and unknown temp keys
      createTaskBatch coord 5.0 [mkBatchSpec "dup" IdeaTask AssignAutoIdea, mkBatchSpec "dup" IdeaTask AssignAutoIdea] d4
        `shouldBe` Left (ErrDuplicateTempKey "dup")
      createTaskBatch coord 5.0 [(mkBatchSpec "x" IdeaTask AssignAutoIdea) {bsBlockedByBatch = ["missing"]}] d4
        `shouldBe` Left (ErrUnknownTempKey "missing")

      -- Atomic rollback on reuse failure on task 2 in a 3-task batch
      (h1, d5) <- either (fail . show) pure (createWorkAgent coord Helper "lean" d4)
      (h2, d6) <- either (fail . show) pure (createWorkAgent coord Helper "math" d5)
      let batchFailReuse =
            [ mkBatchSpec "ok-work" WorkTask (AssignAgent h1)
            , mkBatchSpec "bad-domain" WorkTask (AssignAgent h2) -- h2 is "math", spec is "lean"
            , mkBatchSpec "ok-idea" IdeaTask AssignAutoIdea
            ]
      case createTaskBatch coord 6.0 batchFailReuse d6 of
        Left (ErrReuseRejected (ReuseDomainMismatch aid _ _)) -> aid `shouldBe` h2
        other -> expectationFailure ("expected ReuseDomainMismatch rollback, got: " <> show other)
      -- Zero partial mutation:
      checkWorkerReuse d6 h1 "lean" `shouldBe` Right ()
      fmap agAssigned (Map.lookup h1 (tdAgents d6)) `shouldBe` Just []
      ([tAfterFail], dAfterFail) <-
        either (fail . show) pure (createTaskBatch coord 6.5 [mkBatchSpec "after-fail" IdeaTask AssignAutoIdea] d6)
      unTaskId tAfterFail `shouldBe` "T-" <> T.pack (show (tdNextTask d6))
      Map.size (tdTasks dAfterFail) `shouldBe` Map.size (tdTasks d6) + 1

      -- Atomic rollback on duplicate agent in same batch
      let dupAgentBatch =
            [ mkBatchSpec "idea-prefix" IdeaTask AssignAutoIdea
            , mkBatchSpec "w1" WorkTask (AssignAgent h1)
            , mkBatchSpec "w2" WorkTask (AssignAgent h1)
            ]
      case createTaskBatch coord 7.0 dupAgentBatch d6 of
        Left (ErrReuseRejected (ReuseAgentBusy aid _ _)) -> aid `shouldBe` h1
        other -> expectationFailure ("expected ReuseAgentBusy on duplicate agent in batch, got: " <> show other)

    it "replaceActiveTask wires blocking_to before cancelling stale task, preserves causalLineage, and cancelTask refuses active tasks with live dependents" $ do
      ([t0], d1) <- either (fail . show) pure (createTaskBatch coord 1.0 [mkBatchSpec "t0" IdeaTask AssignAutoIdea] emptyDag)
      d2 <- either (fail . show) pure (startTask coord 2.0 t0 d1)
      d3 <- either (fail . show) pure (completeTask coord 3.0 t0 (Just "base") d2)

      let s1 = (mkBatchSpec "t1" IdeaTask AssignAutoIdea) {bsBlockedByExisting = [t0]}
          s2 = (mkBatchSpec "t2" IdeaTask AssignAutoIdea) {bsBlockedByBatch = ["t1"]}
          s3 = (mkBatchSpec "t3" IdeaTask AssignAutoIdea) {bsBlockedByBatch = ["t1"]}
      ([t1, t2, t3], d4) <- either (fail . show) pure (createTaskBatch coord 4.0 [s1, s2, s3] d3)
      d5 <- either (fail . show) pure (startTask coord 5.0 t1 d4)

      -- cancelTask refuses active tasks with non-terminal dependents
      cancelTask coord 6.0 t1 "abort" d5 `shouldBe` Left (ErrCancelWouldUnblockDependents t1 [t2, t3])

      -- replaceActiveTask wires newId into t2 & t3 before cancelling t1
      (tRep, d6) <-
        either (fail . show) pure $
          replaceActiveTask
            coord
            7.0
            t1
            (ReplaceSpec (Just "t1-retry") Nothing AssignAutoIdea "stale worker")
            d5

      case Map.lookup t1 (tdTasks d6) of
        Nothing -> expectationFailure "missing stale task"
        Just stale -> do
          tnStatus stale `shouldBe` TCancelled ("replaced by " <> unTaskId tRep)
          tnReplacedBy stale `shouldBe` Just tRep
      fmap agState (Map.lookup (AgentId ("worker-" <> unTaskId t1)) (tdAgents d6)) `shouldBe` Just AgTerminal
      fmap agAssigned (Map.lookup (AgentId ("worker-" <> unTaskId t1)) (tdAgents d6)) `shouldBe` Just []
      fmap agHistory (Map.lookup (AgentId ("worker-" <> unTaskId t1)) (tdAgents d6)) `shouldBe` Just [t1]

      case Map.lookup tRep (tdTasks d6) of
        Nothing -> expectationFailure "missing replacement task"
        Just rep -> do
          tnTitle rep `shouldBe` "t1-retry"
          tnStatus rep `shouldBe` TPending
          tnBlockedBy rep `shouldBe` Set.singleton t0

      -- Dependents remain blocked by tRep (and not stale t1)
      fmap tnBlockedBy (Map.lookup t2 (tdTasks d6)) `shouldBe` Just (Set.singleton tRep)
      fmap tnBlockedBy (Map.lookup t3 (tdTasks d6)) `shouldBe` Just (Set.singleton tRep)
      isUnblocked d6 t2 `shouldBe` False
      isUnblocked d6 t3 `shouldBe` False
      isUnblocked d6 tRep `shouldBe` True

      -- causalLineage preserves tRep, replaced t1, and already-completed t0
      let lin2 = causalLineage d6 t2
      lin2 `shouldSatisfy` elem tRep
      lin2 `shouldSatisfy` elem t1
      lin2 `shouldSatisfy` elem t0
      lin2 `shouldNotSatisfy` elem t2

      -- Completing tRep unblocks t2 and t3
      d7 <- either (fail . show) pure (startTask coord 8.0 tRep d6)
      d8 <- either (fail . show) pure (completeTask coord 9.0 tRep (Just "fixed") d7)
      readyTasks d8 `shouldBe` [t2, t3]

      -- Leaf cancellation works when no live dependents exist
      d9 <- either (fail . show) pure (cancelTask coord 10.0 t3 "no longer needed" d8)
      fmap tnStatus (Map.lookup t3 (tdTasks d9)) `shouldBe` Just (TCancelled "no longer needed")
      fmap agState (Map.lookup (AgentId ("worker-" <> unTaskId t3)) (tdAgents d9)) `shouldBe` Just AgTerminal

      -- Replacing already-terminal task fails
      replaceActiveTask coord 11.0 t1 (ReplaceSpec Nothing Nothing AssignAutoIdea "retry") d9
        `shouldBe` Left (ErrTaskAlreadyTerminal t1)

      -- Chained replacement keeps every superseded ancestor in causalLineage
      ([tA], dc1) <- either (fail . show) pure (createTaskBatch coord 1.0 [mkBatchSpec "a" IdeaTask AssignAutoIdea] emptyDag)
      ([tB], dc2) <- either (fail . show) pure (createTaskBatch coord 2.0 [(mkBatchSpec "b" IdeaTask AssignAutoIdea) {bsBlockedByExisting = [tA]}] dc1)
      (tA2, dc3) <- either (fail . show) pure (replaceActiveTask coord 3.0 tA (ReplaceSpec Nothing Nothing AssignAutoIdea "r1") dc2)
      (tA3, dc4) <- either (fail . show) pure (replaceActiveTask coord 4.0 tA2 (ReplaceSpec Nothing Nothing AssignAutoIdea "r2") dc3)
      causalLineage dc4 tB `shouldBe` [tA3, tA2, tA]

      -- WorkTask replacement: replacing onto busy owner fails atomically, replacing onto idle helper or AssignSelf works
      (hw1, dw1) <- either (fail . show) pure (createWorkAgent coord Helper "lean" emptyDag)
      (hw2, dw2) <- either (fail . show) pure (createWorkAgent coord Helper "lean" dw1)
      ([tw1, twSelf], dw3) <-
        either (fail . show) pure $
          createTaskBatch
            coord
            1.0
            [ mkBatchSpec "hw1" WorkTask (AssignAgent hw1)
            , mkBatchSpec "self1" WorkTask AssignSelf
            ]
            dw2
      dw4 <- either (fail . show) pure (startTask coord 2.0 tw1 dw3)
      case replaceActiveTask coord 3.0 tw1 (ReplaceSpec Nothing Nothing (AssignAgent hw1) "same busy") dw4 of
        Left (ErrReuseRejected (ReuseAgentBusy aid _ _)) -> aid `shouldBe` hw1
        other -> expectationFailure ("expected ReuseAgentBusy, got: " <> show other)
      (tw2, dw5) <-
        either (fail . show) pure $
          replaceActiveTask coord 4.0 tw1 (ReplaceSpec Nothing Nothing (AssignAgent hw2) "move to hw2") dw4
      fmap agState (Map.lookup hw1 (tdAgents dw5)) `shouldBe` Just AgIdle
      fmap agAssigned (Map.lookup hw1 (tdAgents dw5)) `shouldBe` Just []
      fmap agAssigned (Map.lookup hw2 (tdAgents dw5)) `shouldBe` Just [tw2]

      (twSelf2, dw6) <-
        either (fail . show) pure $
          replaceActiveTask coord 5.0 twSelf (ReplaceSpec Nothing Nothing AssignSelf "re-self") dw5
      fmap agAssigned (Map.lookup coordinatorAgentId (tdAgents dw6)) `shouldBe` Just [twSelf2]

      -- startTask refuses blocked, running, and terminal tasks
      ([tb1, tb2], db1) <-
        either (fail . show) pure $
          createTaskBatch
            coord
            1.0
            [ mkBatchSpec "b1" IdeaTask AssignAutoIdea
            , (mkBatchSpec "b2" IdeaTask AssignAutoIdea) {bsBlockedByBatch = ["b1"]}
            ]
            emptyDag
      startTask coord 2.0 tb2 db1 `shouldBe` Left (ErrTaskNotRunnable tb2 TPending)
      db2 <- either (fail . show) pure (startTask coord 2.0 tb1 db1)
      startTask coord 3.0 tb1 db2 `shouldBe` Left (ErrTaskNotRunnable tb1 TInProgress)
      db3 <- either (fail . show) pure (completeTask coord 4.0 tb1 Nothing db2)
      startTask coord 5.0 tb1 db3 `shouldBe` Left (ErrTaskAlreadyTerminal tb1)

    it "createTaskGroup keeps visual grouping separate from execution order and requires WorkTask summary" $ do
      (sumAid, d1) <- either (fail . show) pure (createWorkAgent coord Summarizer "lean" emptyDag)
      ([t1, t2, tSum], d2) <-
        either (fail . show) pure $
          createTaskBatch
            coord
            1.0
            [ mkBatchSpec "g1" IdeaTask AssignAutoIdea
            , mkBatchSpec "g2" IdeaTask AssignAutoIdea
            , mkBatchSpec "sum" WorkTask (AssignAgent sumAid)
            ]
            d1
      createTaskGroup coord "Bad" [t1, t2] (Just t1) d2 `shouldBe` Left (ErrSummaryMustBeWorkTask t1)
      createTaskGroup coord "BadMissing" [TaskId "T-999"] Nothing d2 `shouldBe` Left (ErrUnknownTask (TaskId "T-999"))

      (gid, d3) <- either (fail . show) pure (createTaskGroup coord "Stage 1" [t1, t2] (Just tSum) d2)
      case Map.lookup gid (tdGroups d3) of
        Nothing -> expectationFailure "missing created group"
        Just grp -> do
          tgLabel grp `shouldBe` "Stage 1"
          tgMembers grp `shouldBe` [t1, t2]
          tgSummaryTask grp `shouldBe` Just tSum
      fmap tnGroup (Map.lookup t1 (tdTasks d3)) `shouldBe` Just (Just gid)
      fmap tnGroup (Map.lookup t2 (tdTasks d3)) `shouldBe` Just (Just gid)
      -- Visual grouping never adds blocked_by edges or blocks members
      readyTasks d3 `shouldBe` [t1, t2, tSum]

      -- Replacing a group's summary WorkTask (whose tnGroup is Nothing) updates tgSummaryTask
      fmap tnGroup (Map.lookup tSum (tdTasks d3)) `shouldBe` Just Nothing
      (sumAid2, d4) <- either (fail . show) pure (createWorkAgent coord Summarizer "lean" d3)
      (tSumRep, d5) <-
        either (fail . show) pure $
          replaceActiveTask
            coord
            2.0
            tSum
            (ReplaceSpec (Just "sum-retry") Nothing (AssignAgent sumAid2) "stale summarizer")
            d4
      case Map.lookup gid (tdGroups d5) of
        Nothing -> expectationFailure "missing group after summary replacement"
        Just grp -> do
          tgSummaryTask grp `shouldBe` Just tSumRep
          tgMembers grp `shouldBe` [t1, t2]

    it "AssignSelf transitions to AgIdle when its TInProgress task finishes while a blocked TPending task remains, and preserves AgRunning/AgPausedByUser otherwise" $ do
      (helperAid, d0) <- either (fail . show) pure (createWorkAgent coord Helper "lean" emptyDag)
      ([tBlocker, tBlockedSelf, tRun1, tRun2], d1) <-
        either (fail . show) pure $
          createTaskBatch
            coord
            1.0
            [ mkBatchSpec "blocker" WorkTask (AssignAgent helperAid)
            , (mkBatchSpec "self-blocked" WorkTask AssignSelf) {bsBlockedByBatch = ["blocker"]}
            , mkBatchSpec "self-run-1" WorkTask AssignSelf
            , mkBatchSpec "self-run-2" WorkTask AssignSelf
            ]
            d0
      d2 <- either (fail . show) pure (startTask coord 2.0 tBlocker d1)
      d3 <- either (fail . show) pure (failTask coord 3.0 tBlocker "boom" d2)
      d4 <- either (fail . show) pure (startTask coord 4.0 tRun1 d3)
      d5 <- either (fail . show) pure (startTask coord 5.0 tRun2 d4)
      fmap agState (Map.lookup coordinatorAgentId (tdAgents d5)) `shouldBe` Just AgRunning

      -- Finishing one TInProgress self-task while another TInProgress self-task remains keeps AgRunning
      d6 <- either (fail . show) pure (completeTask coord 6.0 tRun1 (Just "done 1") d5)
      fmap agState (Map.lookup coordinatorAgentId (tdAgents d6)) `shouldBe` Just AgRunning

      -- Finishing the last TInProgress self-task while blocked TPending self-task remains transitions to AgIdle
      d7 <- either (fail . show) pure (completeTask coord 7.0 tRun2 (Just "done 2") d6)
      fmap agState (Map.lookup coordinatorAgentId (tdAgents d7)) `shouldBe` Just AgIdle
      fmap agAssigned (Map.lookup coordinatorAgentId (tdAgents d7)) `shouldBe` Just [tBlockedSelf]

      -- Same transition via failTask, cancelTask, and replaceActiveTask
      ([tFailSelf, tCancelSelf, tRepSelf], d8) <-
        either (fail . show) pure $
          createTaskBatch
            coord
            8.0
            [ mkBatchSpec "self-fail" WorkTask AssignSelf
            , mkBatchSpec "self-cancel" WorkTask AssignSelf
            , mkBatchSpec "self-rep" WorkTask AssignSelf
            ]
            d7
      d9 <- either (fail . show) pure (startTask coord 9.0 tFailSelf d8)
      d10 <- either (fail . show) pure (failTask coord 10.0 tFailSelf "err" d9)
      fmap agState (Map.lookup coordinatorAgentId (tdAgents d10)) `shouldBe` Just AgIdle

      d11 <- either (fail . show) pure (startTask coord 11.0 tCancelSelf d10)
      d12 <- either (fail . show) pure (cancelTask coord 12.0 tCancelSelf "cancelled" d11)
      fmap agState (Map.lookup coordinatorAgentId (tdAgents d12)) `shouldBe` Just AgIdle

      d13 <- either (fail . show) pure (startTask coord 13.0 tRepSelf d12)
      (_, d14) <-
        either (fail . show) pure $
          replaceActiveTask coord 14.0 tRepSelf (ReplaceSpec Nothing Nothing AssignSelf "re-queue") d13
      fmap agState (Map.lookup coordinatorAgentId (tdAgents d14)) `shouldBe` Just AgIdle

      -- Non-AgRunning state (AgPausedByUser) is preserved when remaining tasks exist
      let dPaused =
            d14
              { tdAgents = Map.adjust (\a -> a {agState = AgPausedByUser}) coordinatorAgentId (tdAgents d14)
              }
      dPausedAfter <- either (fail . show) pure (cancelTask coord 15.0 tBlockedSelf "drop blocked" dPaused)
      fmap agState (Map.lookup coordinatorAgentId (tdAgents dPausedAfter)) `shouldBe` Just AgPausedByUser

    it "TaskDag JSON round-trip" $ do
      (h1, d1) <- either (fail . show) pure (createWorkAgent coord Helper "lean" emptyDag)
      (s1, d2) <- either (fail . show) pure (createWorkAgent coord Summarizer "lean" d1)
      ([t1, t2, t3, tSum], d3) <-
        either (fail . show) pure $
          createTaskBatch
            coord
            1.0
            [ mkBatchSpec "t1" IdeaTask AssignAutoIdea
            , (mkBatchSpec "t2" IdeaTask AssignAutoIdea) {bsBlockedByBatch = ["t1"]}
            , mkBatchSpec "t3" WorkTask (AssignAgent h1)
            , mkBatchSpec "ts" WorkTask (AssignAgent s1)
            ]
            d2
      (c1, d4) <- either (fail . show) pure (proposeChildIdea (Proxy :: Proxy 'Worker) 2.0 t1 "child" "desc" d3)
      d5 <- either (fail . show) pure (startTask coord 3.0 t1 d4)
      d6 <- either (fail . show) pure (completeTask coord 4.0 t1 (Just "done") d5)
      d7 <- either (fail . show) pure (startTask coord 5.0 t3 d6)
      d8 <- either (fail . show) pure (failTask coord 6.0 t3 "timeout" d7)
      (_, d9) <- either (fail . show) pure (createTaskGroup coord "Group A" [t1, t2, c1] (Just tSum) d8)
      (_, d10) <-
        either (fail . show) pure $
          replaceActiveTask coord 7.0 t2 (ReplaceSpec (Just "t2-rep") Nothing AssignAutoIdea "stale") d9

      eitherDecode (encode d10) `shouldBe` Right d10
      fromJSON (toJSON d10) `shouldBe` Success d10

      -- Verify all TaskStatus and AgentState constructors round-trip cleanly
      let statuses = [THeld, TPending, TInProgress, TCompleted, TFailed "boom", TCancelled "replaced"]
          states = [AgIdle, AgRunning, AgPausedByUser, AgPendingConfirmation, AgIdleWithoutReply, AgTerminal]
      mapM_ (\st -> eitherDecode (encode st) `shouldBe` Right st) statuses
      mapM_ (\as -> eitherDecode (encode as) `shouldBe` Right as) states

    it "tnComputeKey/bsComputeKey round-trip, omit compute_key when Nothing (Phase 1 JSON compatible), and sharedComputeTasks returns active/pending tasks sharing a key" $ do
      -- Phase 1 JSON without "compute_key" decodes with tnComputeKey == Nothing
      let legacyNode =
            TaskNode
              { tnId = TaskId "T-1"
              , tnKind = IdeaTask
              , tnTitle = "legacy"
              , tnDescription = "legacy desc"
              , tnDomain = "lean"
              , tnGroup = Nothing
              , tnOwner = AgentId "worker-T-1"
              , tnRole = Worker
              , tnStatus = TPending
              , tnBlockedBy = Set.empty
              , tnParentIdea = Nothing
              , tnReplacedBy = Nothing
              , tnCreatedAt = 1.0
              , tnUpdatedAt = 1.0
              , tnSummary = Nothing
              , tnComputeKey = Nothing
              }
      case toJSON legacyNode of
        Object obj -> do
          KM.member "compute_key" obj `shouldBe` False
          let withoutKey = Object (KM.delete "compute_key" obj)
          eitherDecode (encode withoutKey) `shouldBe` Right legacyNode
        other -> expectationFailure ("expected Object, got: " <> show other)

      -- Propagate bsComputeKey, preserve across replaceActiveTask, set Nothing in proposeChildIdea, and share across active/pending tasks
      let s1 = (mkBatchSpec "k1" IdeaTask AssignAutoIdea) {bsComputeKey = Just "lake:Kernel.lean"}
          s2 = (mkBatchSpec "k2" IdeaTask AssignAutoIdea) {bsComputeKey = Just "lake:Kernel.lean"}
          s3 = (mkBatchSpec "k3" IdeaTask AssignAutoIdea) {bsComputeKey = Just "lake:Other.lean"}
          s4 = mkBatchSpec "k4" WorkTask AssignSelf
      ([t1, t2, t3, t4], d1) <- either (fail . show) pure (createTaskBatch coord 1.0 [s1, s2, s3, s4] emptyDag)
      fmap tnComputeKey (Map.lookup t1 (tdTasks d1)) `shouldBe` Just (Just "lake:Kernel.lean")
      fmap tnComputeKey (Map.lookup t4 (tdTasks d1)) `shouldBe` Just Nothing

      -- JSON round-trip when Just
      case toJSON <$> Map.lookup t1 (tdTasks d1) of
        Just (Object obj) -> KM.lookup "compute_key" obj `shouldBe` Just (String "lake:Kernel.lean")
        other -> expectationFailure ("expected compute_key in JSON, got: " <> show other)
      eitherDecode (encode d1) `shouldBe` Right d1

      -- sharedComputeTasks returns sorted non-terminal TaskIds matching key
      sharedComputeTasks d1 "lake:Kernel.lean" `shouldBe` [t1, t2]
      sharedComputeTasks d1 "lake:Other.lean" `shouldBe` [t3]
      sharedComputeTasks d1 "missing" `shouldBe` []

      -- Child idea does not inherit compute_key automatically
      (tChild, d2) <- either (fail . show) pure (proposeChildIdea (Proxy :: Proxy 'Worker) 2.0 t1 "child" "desc" d1)
      fmap tnComputeKey (Map.lookup tChild (tdTasks d2)) `shouldBe` Just Nothing

      -- Completing t1 removes it from sharedComputeTasks; starting t2 keeps it in sharedComputeTasks
      d3 <- either (fail . show) pure (startTask coord 3.0 t1 d2)
      sharedComputeTasks d3 "lake:Kernel.lean" `shouldBe` [t1, t2]
      d4 <- either (fail . show) pure (completeTask coord 4.0 t1 (Just "done") d3)
      sharedComputeTasks d4 "lake:Kernel.lean" `shouldBe` [t2]

      -- replaceActiveTask preserves tnComputeKey on replacement and excludes cancelled stale task
      (t2Rep, d5) <-
        either (fail . show) pure $
          replaceActiveTask coord 5.0 t2 (ReplaceSpec Nothing Nothing AssignAutoIdea "retry") d4
      fmap tnComputeKey (Map.lookup t2Rep (tdTasks d5)) `shouldBe` Just (Just "lake:Kernel.lean")
      sharedComputeTasks d5 "lake:Kernel.lean" `shouldBe` [t2Rep]
