{-# LANGUAGE DataKinds #-}

module Fisher.Task.GuardrailSpec (spec) where

import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Fisher.Role (Role (..))
import Fisher.Task.Dag
import Fisher.Task.Guardrail
import Fisher.Task.Table
import Fisher.Task.Table.Internal (mkRuntimeStamp)
import Fisher.Task.Types

coord :: Proxy 'Coordinator
coord = Proxy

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

mkResultsTable :: [(TaskId, Map.Map Text CellVal)] -> Either TableError ResultTable
mkResultsTable rows = do
  let schema =
        TableSchema
          { tsName = "proof_results"
          , tsColumns = [("goal", ColText), ("status", ColText), ("note", ColText)]
          , tsProtocol = "test protocol"
          }
      stamp = mkRuntimeStamp "test-runtime"
  tbl0 <- defineTable coord schema
  foldl
    (\acc (tid, cells) -> acc >>= recordRuntimeRow stamp 1.0 tid cells)
    (Right tbl0)
    rows

spec :: Spec
spec = do
  describe "Fisher.Task.Guardrail" $ do
    it "mkSkipReason rejects blank or < 8 char reasons and accepts valid trimmed reasons" $ do
      mkSkipReason "" `shouldSatisfy` isLeft
      mkSkipReason "        " `shouldSatisfy` isLeft
      mkSkipReason "\t\n  " `shouldSatisfy` isLeft
      mkSkipReason "too sh" `shouldSatisfy` isLeft
      case mkSkipReason "  1234567  " of
        Left err -> err `shouldBe` "skip reason must be at least 8 characters (excluding leading/trailing whitespace)"
        Right r -> expectationFailure ("expected Left for 7-char trimmed reason, got: " <> show r)
      case mkSkipReason "  user aborted early  " of
        Left err -> expectationFailure ("expected valid SkipReason, got: " <> show err)
        Right r -> srText r `shouldBe` "user aborted early"
      case mkSkipReason "12345678" of
        Left err -> expectationFailure ("expected 8-char SkipReason to pass, got: " <> show err)
        Right r -> srText r `shouldBe` "12345678"

    it "blocks unfinished assigned tasks, missing/null/empty/error: required cells on TCompleted rows, and deadlocked unmet goal when gcStrict=True" $ do
      (helper2, dagA0) <- either (fail . show) pure (createWorkAgent coord Helper "lean" emptyDag)
      (helperDone, dagA) <- either (fail . show) pure (createWorkAgent coord Helper "lean" dagA0)
      ([tFail, tBlockedSelf, tDoneSelf], dagB) <-
        either (fail . show) pure $
          createTaskBatch
            coord
            1.0
            [ mkWorkSpec "fail-blocker" (AssignAgent helper2)
            , (mkWorkSpec "self-blocked" AssignSelf) {bsBlockedByBatch = ["fail-blocker"]}
            , mkWorkSpec "helper-done" (AssignAgent helperDone)
            ]
            dagA
      dagC <- either (fail . show) pure (startTask coord 2.0 tFail dagB)
      dagD <- either (fail . show) pure (failTask coord 3.0 tFail "boom" dagC)
      dagE <- either (fail . show) pure (startTask coord 4.0 tDoneSelf dagD)
      dagF <- either (fail . show) pure (completeTask coord 5.0 tDoneSelf (Just "done") dagE)

      tbl <-
        either (fail . show) pure $
          mkResultsTable
            [ ( tDoneSelf
              , Map.fromList
                  [ ("goal", VText "")
                  , ("status", VText "ERROR: timeout")
                  ] -- "note" is missing!
              )
            , ( tBlockedSelf
              , Map.fromList [("goal", VNull)] -- not TCompleted, so ignored!
              )
            ]
      -- Also test VNull on a second completed row
      ([tDoneNull], dagG) <-
        either (fail . show) pure $
          createTaskBatch coord 6.0 [mkWorkSpec "helper-done-null" (AssignAgent helperDone)] dagF
      dagH <- either (fail . show) pure (startTask coord 7.0 tDoneNull dagG)
      dagI <- either (fail . show) pure (completeTask coord 8.0 tDoneNull (Just "ok") dagH)
      let stamp = mkRuntimeStamp "test-runtime"
      tbl2 <-
        either (fail . show) pure $
          recordRuntimeRow
            stamp
            9.0
            tDoneNull
            (Map.fromList [("goal", VNull), ("status", VText "ok"), ("note", VText "fine")])
            tbl

      let cfg =
            defaultGuardrailConfig
              { gcRequiredCols = Map.singleton "proof_results" ["goal", "status", "note"]
              , gcGoalMet = False
              , gcStrict = True
              }
          verdict = evaluateExitGuardrails cfg coordinatorAgentId dagI [tbl2] Nothing
      verdict
        `shouldBe` GuardrailBlocked
          { gvBlocking =
              [ GrUnfinishedAssigned [tBlockedSelf]
              , GrEmptyOrErroredCells
                  "proof_results"
                  [ (tDoneSelf, "goal")
                  , (tDoneSelf, "status")
                  , (tDoneSelf, "note")
                  , (tDoneNull, "goal")
                  ]
              , GrNoLiveWorkForUnmetGoal
              ]
          , gvNonSkippable = []
          }

      -- Adding an unblocked task for helper2 provides live work so GrNoLiveWorkForUnmetGoal clears
      ([tLive], dagWithLive) <-
        either (fail . show) pure $
          createTaskBatch coord 10.0 [mkWorkSpec "live-work" (AssignAgent helper2)] dagI
      evaluateExitGuardrails cfg helper2 dagWithLive [tbl2] Nothing
        `shouldBe` GuardrailBlocked
          { gvBlocking =
              [ GrUnfinishedAssigned [tLive]
              , GrEmptyOrErroredCells
                  "proof_results"
                  [ (tDoneSelf, "goal")
                  , (tDoneSelf, "status")
                  , (tDoneSelf, "note")
                  , (tDoneNull, "goal")
                  ]
              ]
          , gvNonSkippable = []
          }

    it "reports GrNoLiveWorkForUnmetGoal after AssignSelf finishes its active task while a blocked TPending self-task remains" $ do
      (helperAid, dag0) <- either (fail . show) pure (createWorkAgent coord Helper "lean" emptyDag)
      ([tFail, tBlockedSelf, tActiveSelf], dag1) <-
        either (fail . show) pure $
          createTaskBatch
            coord
            1.0
            [ mkWorkSpec "fail-blocker" (AssignAgent helperAid)
            , (mkWorkSpec "self-blocked" AssignSelf) {bsBlockedByBatch = ["fail-blocker"]}
            , mkWorkSpec "self-active" AssignSelf
            ]
            dag0
      dag2 <- either (fail . show) pure (startTask coord 2.0 tFail dag1)
      dag3 <- either (fail . show) pure (failTask coord 3.0 tFail "boom" dag2)
      dag4 <- either (fail . show) pure (startTask coord 4.0 tActiveSelf dag3)
      dag5 <- either (fail . show) pure (completeTask coord 5.0 tActiveSelf (Just "done") dag4)

      fmap agState (Map.lookup coordinatorAgentId (tdAgents dag5)) `shouldBe` Just AgIdle
      let cfg = defaultGuardrailConfig {gcGoalMet = False, gcStrict = True}
      evaluateExitGuardrails cfg coordinatorAgentId dag5 [] Nothing
        `shouldBe` GuardrailBlocked
          { gvBlocking =
              [ GrUnfinishedAssigned [tBlockedSelf]
              , GrNoLiveWorkForUnmetGoal
              ]
          , gvNonSkippable = []
          }

    it "skips all 3 skippable checks with Just SkipReason returning GuardrailSkipped" $ do
      (helperAid, dag00) <- either (fail . show) pure (createWorkAgent coord Helper "lean" emptyDag)
      (helperDone, dag0) <- either (fail . show) pure (createWorkAgent coord Helper "lean" dag00)
      ([tFail, tBlockedSelf, tDoneSelf], dag1) <-
        either (fail . show) pure $
          createTaskBatch
            coord
            1.0
            [ mkWorkSpec "fail-blocker" (AssignAgent helperAid)
            , (mkWorkSpec "self-blocked" AssignSelf) {bsBlockedByBatch = ["fail-blocker"]}
            , mkWorkSpec "helper-done" (AssignAgent helperDone)
            ]
            dag0
      dag2 <- either (fail . show) pure (startTask coord 2.0 tFail dag1)
      dag3 <- either (fail . show) pure (failTask coord 3.0 tFail "boom" dag2)
      dag4 <- either (fail . show) pure (startTask coord 4.0 tDoneSelf dag3)
      dag5 <- either (fail . show) pure (completeTask coord 5.0 tDoneSelf (Just "done") dag4)
      tbl <-
        either (fail . show) pure $
          mkResultsTable [(tDoneSelf, Map.fromList [("goal", VText "error: failed")])]
      reason <- either (fail . T.unpack) pure (mkSkipReason "budget exhausted before completion")

      let cfg =
            defaultGuardrailConfig
              { gcRequiredCols = Map.singleton "proof_results" ["goal"]
              , gcGoalMet = False
              , gcStrict = True
              }
      evaluateExitGuardrails cfg coordinatorAgentId dag5 [tbl] (Just reason)
        `shouldBe` GuardrailSkipped
          { gvSkipped =
              [ GrUnfinishedAssigned [tBlockedSelf]
              , GrEmptyOrErroredCells "proof_results" [(tDoneSelf, "goal")]
              , GrNoLiveWorkForUnmetGoal
              ]
          , gvReason = reason
          }

    it "never skips GrKernelGoalUnverified even with Just SkipReason and gcStrict=False" $ do
      reason <- either (fail . T.unpack) pure (mkSkipReason "explicitly waiving soft checks")
      let cfg =
            defaultGuardrailConfig
              { gcGoalMet = True
              , gcTargetGoals = Set.fromList ["thm_a", "thm_b", "thm_c"]
              , gcKernelVerifiedGoals = Set.fromList ["thm_b"]
              , gcStrict = False
              }
      evaluateExitGuardrails cfg coordinatorAgentId emptyDag [] (Just reason)
        `shouldBe` GuardrailBlocked
          { gvBlocking = []
          , gvNonSkippable = [GrKernelGoalUnverified ["thm_a", "thm_c"]]
          }

      -- Passing when all target goals are kernel-verified
      let cfgVerified =
            cfg
              { gcKernelVerifiedGoals = Set.fromList ["thm_a", "thm_b", "thm_c", "extra"]
              }
      evaluateExitGuardrails cfgVerified coordinatorAgentId emptyDag [] Nothing
        `shouldBe` GuardrailPass

    it "gcStrict=False relaxes GrEmptyOrErroredCells and GrNoLiveWorkForUnmetGoal while still blocking GrUnfinishedAssigned and GrKernelGoalUnverified" $ do
      (helperAid, dag00) <- either (fail . show) pure (createWorkAgent coord Helper "lean" emptyDag)
      (helperDone, dag0) <- either (fail . show) pure (createWorkAgent coord Helper "lean" dag00)
      ([tFail, tBlockedSelf, tDoneSelf], dag1) <-
        either (fail . show) pure $
          createTaskBatch
            coord
            1.0
            [ mkWorkSpec "fail-blocker" (AssignAgent helperAid)
            , (mkWorkSpec "self-blocked" AssignSelf) {bsBlockedByBatch = ["fail-blocker"]}
            , mkWorkSpec "helper-done" (AssignAgent helperDone)
            ]
            dag0
      dag2 <- either (fail . show) pure (startTask coord 2.0 tFail dag1)
      dag3 <- either (fail . show) pure (failTask coord 3.0 tFail "boom" dag2)
      dag4 <- either (fail . show) pure (startTask coord 4.0 tDoneSelf dag3)
      dag5 <- either (fail . show) pure (completeTask coord 5.0 tDoneSelf (Just "done") dag4)
      tbl <-
        either (fail . show) pure $
          mkResultsTable [(tDoneSelf, Map.fromList [("goal", VText "")])]

      let relaxedCfg =
            defaultGuardrailConfig
              { gcRequiredCols = Map.singleton "proof_results" ["goal"]
              , gcGoalMet = False
              , gcStrict = False
              }
      -- With unfinished assigned task: still blocks on GrUnfinishedAssigned only
      evaluateExitGuardrails relaxedCfg coordinatorAgentId dag5 [tbl] Nothing
        `shouldBe` GuardrailBlocked
          { gvBlocking = [GrUnfinishedAssigned [tBlockedSelf]]
          , gvNonSkippable = []
          }

      -- For helperAid (no unfinished assigned tasks): soft checks do not block -> GuardrailPass
      evaluateExitGuardrails relaxedCfg helperAid dag5 [tbl] Nothing
        `shouldBe` GuardrailPass

      -- With gcGoalMet=True and unverified target goal: still blocks on GrKernelGoalUnverified
      let unverifiedCfg =
            relaxedCfg
              { gcGoalMet = True
              , gcTargetGoals = Set.singleton "thm_main"
              , gcKernelVerifiedGoals = Set.empty
              }
      evaluateExitGuardrails unverifiedCfg helperAid dag5 [tbl] Nothing
        `shouldBe` GuardrailBlocked
          { gvBlocking = []
          , gvNonSkippable = [GrKernelGoalUnverified ["thm_main"]]
          }
