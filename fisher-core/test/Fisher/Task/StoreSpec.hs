module Fisher.Task.StoreSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Role (Role (..))
import Fisher.Task.Dag (BatchSpec (..), TargetAssign (..))
import Fisher.Task.Store
import Fisher.Task.Types

spec :: Spec
spec = describe "Fisher.Task.Store" $ do
  it "persists Idea/Work DAGs, enforces required evidence before completion, edits planned tasks, and supports groups & notes" $
    withSystemTempDirectory "fisher-task-store-test" $ \dir -> do
      let db = dir </> "tasks.sqlite"
      withTaskStore db $ \ts -> do
        -- Create a specialist work agent
        helperId <- either (fail . T.unpack) pure =<< createWorkAgentStore ts Helper "lean4"

        -- Atomically add an Idea (auto-spawns worker) and a Work task with required evidence
        let ideaSpec =
              BatchSpec
                { bsTempKey = "idea1"
                , bsKind = IdeaTask
                , bsTitle = "Try induction proof"
                , bsDescription = "Attempt strong induction on n for main_thm."
                , bsDomain = "lean4"
                , bsGroup = Nothing
                , bsTarget = AssignAutoIdea
                , bsBlockedByExisting = []
                , bsBlockedByBatch = []
                , bsParentIdea = Nothing
                , bsComputeKey = Nothing
                }
            workSpec =
              BatchSpec
                { bsTempKey = "work1"
                , bsKind = WorkTask
                , bsTitle = "Audit trust cone"
                , bsDescription = "Run fisher forensics on Main.lean."
                , bsDomain = "lean4"
                , bsGroup = Nothing
                , bsTarget = AssignAgent helperId
                , bsBlockedByExisting = []
                , bsBlockedByBatch = ["idea1"]
                , bsParentIdea = Nothing
                , bsComputeKey = Nothing
                }
            slots =
              [ ("idea1", [EvidenceSlotSpec "proof_claim" EstStr (Just "formal_proof claim ID")])
              ]
        tids <- either (fail . T.unpack) pure =<< addTaskBatchStore ts [ideaSpec, workSpec] slots
        let [tIdea, tWork] = tids

        -- Only idea1 is ready; work1 is blocked by idea1
        snap0 <- snapshotTaskStore ts
        tssReadyIds snap0 `shouldBe` [tIdea]
        Map.lookup "idea" (tssCountsByKind snap0) `shouldBe` Just 1
        Map.lookup "work" (tssCountsByKind snap0) `shouldBe` Just 1

        -- Start idea1
        n1 <- either (fail . T.unpack) pure =<< startTaskStore ts tIdea
        tnStatus n1 `shouldBe` TInProgress

        -- Completing idea1 before filling required evidence slot is rejected
        rEarly <- completeTaskStore ts tIdea (Just "Proved")
        case rEarly of
          Left msg -> msg `shouldSatisfy` T.isInfixOf "unfilled required evidence"
          Right _ -> expectationFailure "expected completion to block on unfilled required evidence"

        -- Fill required evidence with a Knowledge Graph claim ID, then complete
        slot' <- either (fail . T.unpack) pure =<< fillEvidenceSlotStore ts tIdea "proof_claim" "C-0123456789ab"
        esStatus slot' `shouldBe` SlotFilled "C-0123456789ab"

        nDone <- either (fail . T.unpack) pure =<< completeTaskStore ts tIdea (Just "Proved with 0 sorries")
        tnStatus nDone `shouldBe` TCompleted

        -- Now work1 is unblocked and editable while planned
        snap1 <- snapshotTaskStore ts
        tssReadyIds snap1 `shouldBe` [tWork]

        nEdited <-
          either (fail . T.unpack) pure
            =<< editPlannedTaskStore ts tWork (Just "Audit cone & axioms") Nothing [] [] [EvidenceSlotSpec "axiom_count" EstInt Nothing] []
        tnTitle nEdited `shouldBe` "Audit cone & axioms"

        -- Add a shared note and a visual group
        note <- either (fail . T.unpack) pure =<< addTaskNoteStore ts tWork "self" "Verify zero custom axioms."
        tnoteBody note `shouldBe` "Verify zero custom axioms."

        gid <- either (fail . T.unpack) pure =<< createTaskGroupStore ts "Main theorem campaign" [tIdea, tWork] (Just tWork)
        unGroupId gid `shouldBe` "G-1"

        -- Re-open the same SQLite DB from disk to verify full persistence
        snap2 <- withTaskStore db snapshotTaskStore
        Map.lookup "completed" (tssCountsByStatus snap2) `shouldBe` Just 1
        Map.lookup "pending" (tssCountsByStatus snap2) `shouldBe` Just 1
        length (Map.findWithDefault [] tWork (tssNotes snap2)) `shouldBe` 1
        length (Map.findWithDefault [] tWork (tssEvidence snap2)) `shouldBe` 1
