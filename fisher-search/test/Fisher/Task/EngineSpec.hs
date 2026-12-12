module Fisher.Task.EngineSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel, wait, withAsync)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (newTVarIO)
import Control.Exception (IOException, throwIO, try)
import Data.Aeson (Value (..), eitherDecode, encode)
import qualified Data.Aeson.KeyMap as KM
import Data.Either (isLeft)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Role (Role (..))
import Fisher.Task.Dag (BatchSpec (..), ReplaceSpec (..), TargetAssign (..), TaskError (..))
import Fisher.Task.Dials (BehaviorDials (..), DialLevel (..), defaultDials)
import Fisher.Task.Engine
import Fisher.Task.Guardrail
  ( GuardrailCheck (..)
  , GuardrailConfig (..)
  , GuardrailVerdict (..)
  , defaultGuardrailConfig
  , mkSkipReason
  )
import Fisher.Task.Table
  ( CellVal (..)
  , ColType (..)
  , ResultTable (..)
  , TableError (..)
  , TableRow (..)
  , TableSchema (..)
  )
import Fisher.Task.Types
import Fisher.Task.Wait
  ( NudgeDecision (..)
  , ReturnWhen (..)
  , WaitTarget (..)
  , WakeReason (..)
  , latestAgentSeq
  , waitNextAgent
  )

mkIdeaSpec :: Text -> [Text] -> BatchSpec
mkIdeaSpec key batchDeps =
  BatchSpec
    { bsTempKey = key
    , bsKind = IdeaTask
    , bsTitle = "title-" <> key
    , bsDescription = "desc-" <> key
    , bsDomain = "lean"
    , bsGroup = Nothing
    , bsTarget = AssignAutoIdea
    , bsBlockedByExisting = []
    , bsBlockedByBatch = batchDeps
    , bsParentIdea = Nothing
    , bsComputeKey = Nothing
    }

mkWorkSpec :: Text -> TargetAssign -> BatchSpec
mkWorkSpec key target =
  BatchSpec
    { bsTempKey = key
    , bsKind = WorkTask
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

spec :: Spec
spec = describe "Fisher.Task.Engine" $ do
  it "teCompleteTask wakes concurrent WaitTasks WaitAll waiter in lockstep and emits task_event" $ do
    evRef <- newIORef ([] :: [(Text, Value)])
    let emit evName payload = atomicModifyIORef' evRef (\xs -> ((evName, payload) : xs, ()))
    eng <- newTaskEngine defaultDials "engine-test" emit

    tids <- either (fail . show) pure =<< teCreateBatch eng 1.0 [mkIdeaSpec "a" [], mkIdeaSpec "b" []]
    (t1, t2) <- case tids of
      [x, y] -> pure (x, y)
      other -> fail ("expected 2 tasks, got: " <> show other)

    either (fail . show) pure =<< teStartTask eng 2.0 t1
    either (fail . show) pure =<< teStartTask eng 2.0 t2

    let w1 = AgentId ("worker-" <> unTaskId t1)
    latestAgentSeq (teWaitHub eng) w1 >>= (`shouldBe` 1)
    teCheckNudge eng w1 >>= (`shouldBe` Right BlockNudgeRunning)

    cursorVar <- newTVarIO Map.empty
    startTime <- getCurrentTime
    reason <-
      withAsync
        ( do
            threadDelay 15000
            either (fail . show) pure =<< teCompleteTask eng 3.0 t1 (Just "proved a")
            threadDelay 15000
            either (fail . show) pure =<< teCompleteTask eng 4.0 t2 (Just "proved b")
        )
        $ \_ -> teWait eng 30.0 (WaitTasks [t1, t2] WaitAll)
    endTime <- getCurrentTime
    let elapsed = realToFrac (diffUTCTime endTime startTime) :: Double

    reason `shouldBe` WakeTasksReady [t1, t2]
    elapsed `shouldSatisfy` (< 0.5)

    -- Lockstep snapshot reflects TCompleted and AgTerminal immediately on wakeup
    snap <- teSnapshot eng
    fmap tnStatus (Map.lookup t1 (tdTasks (tsDag snap))) `shouldBe` Just TCompleted
    fmap tnStatus (Map.lookup t2 (tdTasks (tsDag snap))) `shouldBe` Just TCompleted
    fmap agState (Map.lookup w1 (tdAgents (tsDag snap))) `shouldBe` Just AgTerminal
    latestAgentSeq (teWaitHub eng) w1 >>= (`shouldBe` 2)
    teCheckNudge eng w1 >>= (`shouldBe` Right BlockNudgeLimitReached)

    -- WaitNextAgent immediately sees the lockstep agent activity sequence
    waitNextAgent (teWaitHub eng) cursorVar w1 0.1 >>= (`shouldBe` WakeAgentActivity w1 2)

    -- Structured JSON "task_event" payloads emitted in lockstep order
    emitted <- reverse <$> readIORef evRef
    map fst emitted `shouldBe` replicate 5 "task_event"
    let eventTags =
          [ tag
          | (_, Object o) <- emitted
          , Just (String tag) <- [KM.lookup "event" o]
          ]
    eventTags `shouldBe` ["batch_created", "task_started", "task_started", "task_completed", "task_completed"]

    -- Also verify teReplaceActive, teCancelTask, and teFailTask lockstep terminal wakeups
    moreTids <-
      either (fail . show) pure
        =<< teCreateBatch eng 5.0 [mkIdeaSpec "c" [], (mkIdeaSpec "d" ["c"])]
    (tC, tD) <- case moreTids of
      [x, y] -> pure (x, y)
      other -> fail ("expected 2 tasks, got: " <> show other)
    teCancelTask eng 6.0 tC "cannot drop blocker" >>= (`shouldBe` Left (ErrCancelWouldUnblockDependents tC [tD]))
    tCRep <-
      either (fail . show) pure
        =<< teReplaceActive eng 7.0 tC (ReplaceSpec (Just "c-rep") Nothing AssignAutoIdea "stale")
    teWait eng 0.0 (WaitTasks [tC] WaitAny) `shouldReturn` WakeTasksReady [tC]
    snapRep <- teSnapshot eng
    fmap tnBlockedBy (Map.lookup tD (tdTasks (tsDag snapRep))) `shouldBe` Just (Set.singleton tCRep)

    either (fail . show) pure =<< teStartTask eng 8.0 tCRep
    either (fail . show) pure =<< teFailTask eng 9.0 tCRep "timed out"
    teWait eng 0.0 (WaitTasks [tCRep] WaitAny) `shouldReturn` WakeTasksReady [tCRep]
    either (fail . show) pure =<< teCancelTask eng 10.0 tD "upstream failed"
    teWait eng 0.0 (WaitTasks [tD] WaitAny) `shouldReturn` WakeTasksReady [tD]

  it "teRecordRuntimeRow writes runtime-stamped cells and TaskSnapshot write/read round-trips atomically" $ do
    evRef <- newIORef ([] :: [(Text, Value)])
    eng <- newTaskEngine defaultDials "engine-runtime" (\k v -> atomicModifyIORef' evRef (\xs -> ((k, v) : xs, ())))

    helperId <- either (fail . show) pure =<< teCreateWorkAgent eng Helper "lean"
    sumId <- either (fail . show) pure =<< teCreateWorkAgent eng Summarizer "lean"
    tids <-
      either (fail . show) pure
        =<< teCreateBatch
          eng
          1.0
          [ mkIdeaSpec "root" []
          , mkWorkSpec "help" (AssignAgent helperId)
          , mkWorkSpec "sum" (AssignAgent sumId)
          ]
    (tRoot, tHelp, tSum) <- case tids of
      [x, y, z] -> pure (x, y, z)
      other -> fail ("expected 3 tasks, got: " <> show other)

    childId <- either (fail . show) pure =<< teProposeIdea eng 1.5 tRoot "child-idea" "follow up"
    gid <- either (fail . show) pure =<< teCreateTaskGroup eng "Root group" [tRoot, childId] (Just tSum)

    let schema =
          TableSchema
            { tsName = "proof_results"
            , tsColumns = [("goal", ColText), ("attempts", ColInt), ("dollars", ColDouble)]
            , tsProtocol = "Kernel-verified Lean 4 lemma graph results"
            }
    _ <- either (fail . show) pure =<< teDefineTable eng schema
    teDefineTable eng schema >>= (`shouldBe` Left (EtDuplicateTable "proof_results"))
    teRecordRuntimeRow eng 2.0 "missing_tbl" tRoot Map.empty
      >>= (`shouldBe` Left (EtUnknownTable "missing_tbl"))
    teRecordRuntimeRow eng 2.0 "proof_results" tRoot (Map.singleton "dollars" (VDouble (0 / 0)))
      >>= \case
        Left (EtTableError (ErrNonFiniteDouble col _)) -> col `shouldBe` "dollars"
        other -> fail ("expected ErrNonFiniteDouble, got: " <> show other)

    let rowCells = Map.fromList [("goal", VText "thm_main"), ("attempts", VInt 2), ("dollars", VDouble 0.25)]
    tbl <- either (fail . show) pure =<< teRecordRuntimeRow eng 3.0 "proof_results" tRoot rowCells
    case Map.lookup tRoot (rtRows tbl) of
      Nothing -> expectationFailure "expected recorded row"
      Just r -> do
        trSource r `shouldBe` "engine-runtime"
        trUpdatedAt r `shouldBe` 3.0
        trCells r `shouldBe` rowCells

    either (fail . show) pure =<< teStartTask eng 4.0 tHelp
    either (fail . show) pure =<< teCompleteTask eng 5.0 tHelp (Just "done")

    snap <- teSnapshot eng
    Map.member gid (tdGroups (tsDag snap)) `shouldBe` True

    withSystemTempDirectory "task-snap" $ \dir -> do
      let snapPath = dir </> "tasks.json"
      writeTaskSnapshot snapPath snap
      readTaskSnapshot snapPath >>= (`shouldBe` Right snap)
      readTaskSnapshot (dir </> "does-not-exist.json") >>= \case
        Left err -> err `shouldSatisfy` (not . T.null)
        Right _ -> expectationFailure "expected Left for missing tasks.json"

  it "teCheckExitGuardrails respects gcStrict from BehaviorDials" $ do
    let strictDials = defaultDials {bdIndependence = DialLow}
        relaxedDials = defaultDials {bdIndependence = DialHigh}
        schema =
          TableSchema
            { tsName = "proof_results"
            , tsColumns = [("goal", ColText), ("status", ColText)]
            , tsProtocol = "test"
            }
        gCfg =
          defaultGuardrailConfig
            { gcRequiredCols = Map.singleton "proof_results" ["goal", "status"]
            , gcGoalMet = False
            , gcStrict = True -- Should be overridden by engine's BehaviorDials!
            }
        setupEngine d = do
          eng <- newTaskEngine d "engine-guardrail" (\_ _ -> pure ())
          [t1] <- either (fail . show) pure =<< teCreateBatch eng 1.0 [mkIdeaSpec "g1" []]
          either (fail . show) pure =<< teStartTask eng 2.0 t1
          either (fail . show) pure =<< teCompleteTask eng 3.0 t1 (Just "done")
          _ <- either (fail . show) pure =<< teDefineTable eng schema
          _ <-
            either (fail . show) pure
              =<< teRecordRuntimeRow eng 4.0 "proof_results" t1 (Map.fromList [("goal", VText "")])
          pure (eng, t1)

    (engStrict, tStrict) <- setupEngine strictDials
    teCheckExitGuardrails engStrict gCfg coordinatorAgentId Nothing
      `shouldReturn` GuardrailBlocked
        { gvBlocking =
            [ GrEmptyOrErroredCells "proof_results" [(tStrict, "goal"), (tStrict, "status")]
            , GrNoLiveWorkForUnmetGoal
            ]
        , gvNonSkippable = []
        }

    (engRelaxed, _) <- setupEngine relaxedDials
    -- Relaxed dials (DialHigh -> gcStrict=False) pass soft checks when no assigned tasks remain
    teCheckExitGuardrails engRelaxed gCfg coordinatorAgentId Nothing `shouldReturn` GuardrailPass

    -- Non-skippable GrKernelGoalUnverified still blocks even under relaxed dials + SkipReason
    skip <- either (fail . T.unpack) pure (mkSkipReason "relaxed bypass attempt")
    let unverifiedCfg =
          gCfg
            { gcGoalMet = True
            , gcTargetGoals = Set.singleton "thm_main"
            , gcKernelVerifiedGoals = Set.empty
            }
    teCheckExitGuardrails engRelaxed unverifiedCfg coordinatorAgentId (Just skip)
      `shouldReturn` GuardrailBlocked
        { gvBlocking = []
        , gvNonSkippable = [GrKernelGoalUnverified ["thm_main"]]
        }

  it "notifies WaitHub in lockstep even when teLogEvent throws or is async-cancelled" $ do
    -- 1. Synchronous exception from teLogEvent still notifies WaitHub and wakes waiters
    let throwOnComplete _ payload = case payload of
          Object o | KM.lookup "event" o == Just (String "task_completed") ->
            throwIO (userError "log sink failed")
          _ -> pure ()
    engSync <- newTaskEngine defaultDials "engine-sync-ex" throwOnComplete
    [t1] <- either (fail . show) pure =<< teCreateBatch engSync 1.0 [mkIdeaSpec "sync-ex" []]
    either (fail . show) pure =<< teStartTask engSync 2.0 t1
    let w1 = AgentId ("worker-" <> unTaskId t1)

    (syncRes, syncReason) <- withAsync (teWait engSync 5.0 (WaitTasks [t1] WaitAll)) $ \waiter -> do
      threadDelay 15000
      res <- try (teCompleteTask engSync 3.0 t1 (Just "done")) :: IO (Either IOException (Either TaskError ()))
      reason <- wait waiter
      pure (res, reason)
    case syncRes of
      Left _ -> pure ()
      Right other -> expectationFailure ("expected IOException from teLogEvent, got: " <> show other)
    syncReason `shouldBe` WakeTasksReady [t1]
    latestAgentSeq (teWaitHub engSync) w1 >>= (`shouldBe` 2)
    snapSync <- teSnapshot engSync
    fmap tnStatus (Map.lookup t1 (tdTasks (tsDag snapSync))) `shouldBe` Just TCompleted

    -- 2. Async exception interrupting teLogEvent still runs notifyHub and releases teLock
    enteredLog <- newEmptyMVar
    blockLog <- newEmptyMVar :: IO (MVar ())
    let blockOnComplete _ payload = case payload of
          Object o | KM.lookup "event" o == Just (String "task_completed") -> do
            putMVar enteredLog ()
            takeMVar blockLog
          _ -> pure ()
    engAsync <- newTaskEngine defaultDials "engine-async-ex" blockOnComplete
    [t2] <- either (fail . show) pure =<< teCreateBatch engAsync 1.0 [mkIdeaSpec "async-ex" []]
    either (fail . show) pure =<< teStartTask engAsync 2.0 t2
    let w2 = AgentId ("worker-" <> unTaskId t2)

    asyncReason <- withAsync (teWait engAsync 5.0 (WaitTasks [t2] WaitAll)) $ \waiter -> do
      mutator <- async (teCompleteTask engAsync 3.0 t2 (Just "done"))
      takeMVar enteredLog
      cancel mutator
      wait waiter
    asyncReason `shouldBe` WakeTasksReady [t2]
    latestAgentSeq (teWaitHub engAsync) w2 >>= (`shouldBe` 2)
    snapAsync <- teSnapshot engAsync
    fmap tnStatus (Map.lookup t2 (tdTasks (tsDag snapAsync))) `shouldBe` Just TCompleted
    fmap agState (Map.lookup w2 (tdAgents (tsDag snapAsync))) `shouldBe` Just AgTerminal

    -- Engine lock was released cleanly so subsequent mutations succeed
    teRecordAgentActivity engAsync 4.0 w2 >>= (`shouldBe` Right 3)

  it "round-trips all 12 TaskEvent JSON constructors, records chronological teEvents, and handles teRecordAgentActivity recovery and errors" $ do
    let allEvents =
          [ TeWorkAgentCreated (AgentId "helper-1") Helper "lean"
          , TeBatchCreated 1.0 [TaskId "T-1", TaskId "T-2"]
          , TeIdeaProposed 2.0 (TaskId "T-1") (TaskId "T-3")
          , TeTaskReplaced 3.0 (TaskId "T-1") (TaskId "T-4") "stale worker"
          , TeTaskCancelled 4.0 (TaskId "T-2") "no longer needed"
          , TeTaskStarted 5.0 (TaskId "T-3") (AgentId "worker-T-3")
          , TeTaskCompleted 6.0 (TaskId "T-3") (Just "proved")
          , TeTaskCompleted 6.5 (TaskId "T-4") Nothing
          , TeTaskFailed 7.0 (TaskId "T-4") "timeout"
          , TeGroupCreated (GroupId "G-1") "Stage 1" [TaskId "T-1", TaskId "T-2"] (Just (TaskId "T-5"))
          , TeGroupCreated (GroupId "G-2") "Stage 2" [TaskId "T-3"] Nothing
          , TeTableDefined "proof_results"
          , TeRuntimeRowRecorded 8.0 "proof_results" (TaskId "T-3") "engine-test"
          , TeAgentActivity 9.0 (AgentId "helper-1") 4
          ]
    mapM_ (\ev -> eitherDecode (encode ev) `shouldBe` Right ev) allEvents
    (eitherDecode "{\"event\":\"unknown_event\"}" :: Either String TaskEvent) `shouldSatisfy` isLeft
    (eitherDecode "{\"event\":\"work_agent_created\",\"agent_id\":\"h-1\",\"role\":\"bogus\",\"domain\":\"lean\"}" :: Either String TaskEvent)
      `shouldSatisfy` isLeft

    -- teEvents returns committed events in chronological order
    eng <- newTaskEngine defaultDials "events-test" (\_ _ -> pure ())
    helperId <- either (fail . show) pure =<< teCreateWorkAgent eng Helper "lean"
    [t1] <- either (fail . show) pure =<< teCreateBatch eng 1.0 [mkWorkSpec "w1" (AssignAgent helperId)]
    either (fail . show) pure =<< teStartTask eng 2.0 t1
    either (fail . show) pure =<< teCompleteTask eng 3.0 t1 (Just "done")
    teEvents eng
      `shouldReturn` [ TeWorkAgentCreated helperId Helper "lean"
                     , TeBatchCreated 1.0 [t1]
                     , TeTaskStarted 2.0 t1 helperId
                     , TeTaskCompleted 3.0 t1 (Just "done")
                     ]

    -- Unknown agent returns ErrUnknownAgent without appending an event
    let missingAid = AgentId "does-not-exist"
    teRecordAgentActivity eng 4.0 missingAid `shouldReturn` Left (ErrUnknownAgent missingAid)
    length <$> teEvents eng `shouldReturn` 4

    -- AgIdleWithoutReply -> AgIdle recovery via teRecordAgentActivity
    snap0 <- teSnapshot eng
    let dagIdleNoReply =
          (tsDag snap0)
            { tdAgents =
                Map.adjust
                  (\ag -> ag {agState = AgIdleWithoutReply, agFollowUpSent = 1})
                  helperId
                  (tdAgents (tsDag snap0))
            }
        snapIdleNoReply = snap0 {tsDag = dagIdleNoReply}
    engRecovered <- newTaskEngineFromSnapshot snapIdleNoReply "recover-test" (\_ _ -> pure ())
    teCheckNudge engRecovered helperId `shouldReturn` Right BlockNudgeLimitReached

    teRecordAgentActivity engRecovered 5.0 helperId `shouldReturn` Right 3
    latestAgentSeq (teWaitHub engRecovered) helperId `shouldReturn` 3
    teCheckNudge engRecovered helperId `shouldReturn` Right AllowFollowUp
    snapAfter <- teSnapshot engRecovered
    case Map.lookup helperId (tdAgents (tsDag snapAfter)) of
      Nothing -> expectationFailure "missing helper after recovery"
      Just ag -> do
        agState ag `shouldBe` AgIdle
        agFollowUpSent ag `shouldBe` 0
        agSeq ag `shouldBe` 3
    teEvents engRecovered `shouldReturn` [TeAgentActivity 5.0 helperId 3]
