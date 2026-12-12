module Fisher.Task.GraphBridgeSpec (spec) where

import Data.Aeson (eitherDecode, encode)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Test.Hspec

import Fisher.Role (Role (..), partText)
import Fisher.Search.Graph
import Fisher.Search.Scheduler (AttemptRecord (..), plainRecord)
import Fisher.Task.Dag (causalLineage, isUnblocked)
import Fisher.Task.Dials (BehaviorDials (..), DialLevel (..), defaultDials)
import Fisher.Task.Engine (TaskSnapshot (..))
import Fisher.Task.GraphBridge
import Fisher.Task.Guardrail
  ( GuardrailConfig (..)
  , GuardrailVerdict (..)
  , defaultGuardrailConfig
  , evaluateExitGuardrails
  )
import Fisher.Task.Table
  ( CellVal (..)
  , ColType (..)
  , ResultTable (..)
  , TableRow (..)
  , TableSchema (..)
  , renderTablePrompt
  )
import Fisher.Task.Types

mustAccept :: Graph -> SplitId -> [(T.Text, T.Text)] -> Graph
mustAccept g sid lemmas = case acceptSplit (const True) sid lemmas g of
  Left err -> error (T.unpack err)
  Right (g', _) -> g'

spec :: Spec
spec = describe "Fisher.Task.GraphBridge" $ do
  it "projectGraphTasks maps Node 1:1 to IdeaTask, wires SAccepted/SDone blocked_by past completion, preserves SFailed splits as (failed) TaskGroup without blocking a later-proved parent, and stamps proof_results table" $ do
    -- Build multi-level graph with:
    --   Root 1 ("r1", NProved):
    --     Split 1 (SFailed): lemma 2 ("l_bad", NFailed "timeout")
    --     Split 2 (SDone):   lemmas 3 ("l1", NProved), 4 ("l2", NProved)
    --       Split 3 (SDone, under 4): lemma 5 ("l2_sub", NProved)
    --   Root 6 ("r2", NOpen):
    --     Split 4 (SAccepted): shares 3 ("l1", NProved), new lemma 7 ("l3", NOpen)
    --     Split 5 (SRejected "too vague")
    --     Split 6 (SProposed)
    let (r1, g1) = addRoot "r1" "k-r1" emptyGraph
        (s1, g2) = proposeSplit r1 g1
        g3 = mustAccept g2 s1 [("l_bad", "k-bad")]
        g4 = attemptDone r1 (attemptDone 2 (markFailed 2 "timeout" g3))
        (s2, g5) = proposeSplit r1 g4
        g6 = mustAccept g5 s2 [("l1", "k-l1"), ("l2", "k-l2")]
        (s3, g7) = proposeSplit 4 g6
        g8 = mustAccept g7 s3 [("l2_sub", "k-l2-sub")]
        g9 = closeSplit s3 (markProved 5 (markProved 4 (markProved 3 g8)))
        g10 = closeSplit s2 (markProved r1 g9)
        (r2, g11) = addRoot "r2" "k-r2" g10
        (s4, g12) = proposeSplit r2 g11
        g13 = mustAccept g12 s4 [("l1", "k-l1"), ("l3", "k-l3")]
        (s5, g14) = proposeSplit r2 g13
        g15 = rejectSplit s5 "too vague" g14
        (_, g16) = proposeSplit r2 g15
        gFinal = attemptDone r2 g16

        attempts =
          [ (plainRecord 1 "r1" "fisher" "rejected: bad" 0.0 1.5 Nothing) {arCost = Just 0.10}
          , (plainRecord 2 "l_bad" "fisher" "rejected: timeout" 1.5 4.0 Nothing) {arCost = Just 0.25}
          , (plainRecord 3 "l1" "fisher" "closed" 4.0 5.5 Nothing) {arCost = Just 0.15}
          , (plainRecord 4 "l2" "fisher" "closed" 5.5 7.0 Nothing) {arCost = Just 0.20}
          , (plainRecord 5 "l2_sub" "fisher" "closed" 4.5 5.0 Nothing) {arCost = Just 0.05}
          , (plainRecord 6 "r2" "fisher" "rejected: open" 7.0 9.0 Nothing) {arCost = Just 0.30}
          ]
        dollars = Map.fromList [(Worker, 1.05), (Planner, 0.40), (Verifier, 0.10)]
        dials = defaultDials {bdCuriosity = DialHigh}
        snap = projectGraphTasks dials gFinal attempts dollars
        dag = tsDag snap
        tasks = tdTasks dag
        groups = Map.elems (tdGroups dag)

    tsDials snap `shouldBe` dials

    -- Strict 1:1 Node <-> IdeaTask mapping
    let ideaTasks = [tn | tn <- Map.elems tasks, tnKind tn == IdeaTask]
    length ideaTasks `shouldBe` 7
    fmap tnStatus (Map.lookup (TaskId "N-1") tasks) `shouldBe` Just TCompleted
    fmap tnStatus (Map.lookup (TaskId "N-2") tasks) `shouldBe` Just (TFailed "timeout")
    fmap tnStatus (Map.lookup (TaskId "N-3") tasks) `shouldBe` Just TCompleted
    fmap tnStatus (Map.lookup (TaskId "N-4") tasks) `shouldBe` Just TCompleted
    fmap tnStatus (Map.lookup (TaskId "N-5") tasks) `shouldBe` Just TCompleted
    fmap tnStatus (Map.lookup (TaskId "N-6") tasks) `shouldBe` Just TPending
    fmap tnStatus (Map.lookup (TaskId "N-7") tasks) `shouldBe` Just TPending

    -- 1:1 Worker agent lifecycle state
    fmap agState (Map.lookup (AgentId "worker-N-1") (tdAgents dag)) `shouldBe` Just AgTerminal
    fmap agState (Map.lookup (AgentId "worker-N-2") (tdAgents dag)) `shouldBe` Just AgTerminal
    fmap agState (Map.lookup (AgentId "worker-N-6") (tdAgents dag)) `shouldBe` Just AgIdle
    fmap agAssigned (Map.lookup (AgentId "worker-N-6") (tdAgents dag)) `shouldBe` Just [TaskId "N-6"]

    -- Review Focus #5: N-1's tnBlockedBy includes ONLY SAccepted/SDone lemmas (N-3, N-4),
    -- NEVER failed lemma N-2, and preserves N-3/N-4 past completion for causal lineage
    fmap tnBlockedBy (Map.lookup (TaskId "N-1") tasks)
      `shouldBe` Just (Set.fromList [TaskId "N-3", TaskId "N-4"])
    fmap tnBlockedBy (Map.lookup (TaskId "N-4") tasks)
      `shouldBe` Just (Set.singleton (TaskId "N-5"))
    fmap tnBlockedBy (Map.lookup (TaskId "N-6") tasks)
      `shouldBe` Just (Set.fromList [TaskId "N-3", TaskId "N-7"])

    let linR1 = causalLineage dag (TaskId "N-1")
    linR1 `shouldSatisfy` elem (TaskId "N-3")
    linR1 `shouldSatisfy` elem (TaskId "N-4")
    linR1 `shouldSatisfy` elem (TaskId "N-5")
    linR1 `shouldNotSatisfy` elem (TaskId "N-2")

    -- N-7 is runnable, while N-6 stays blocked by N-7
    isUnblocked dag (TaskId "N-7") `shouldBe` True
    isUnblocked dag (TaskId "N-6") `shouldBe` False

    -- TaskGroups: SFailed split gets "(failed)" group without summary task;
    -- SAccepted/SDone splits get normal label + Summarizer WorkTask;
    -- SRejected and SProposed get no TaskGroup
    length groups `shouldBe` 4
    let findGroup lbl = [g | g <- groups, tgLabel g == lbl]

    case findGroup "split-1-r1 (failed)" of
      [grp] -> do
        tgMembers grp `shouldBe` [TaskId "N-2"]
        tgSummaryTask grp `shouldBe` Nothing
      other -> expectationFailure ("expected 1 failed group for split-1-r1, got: " <> show other)

    case findGroup "split-2-r1" of
      [grp] -> do
        tgMembers grp `shouldBe` [TaskId "N-3", TaskId "N-4"]
        case tgSummaryTask grp >>= (`Map.lookup` tasks) of
          Nothing -> expectationFailure "missing summary WorkTask for split-2-r1"
          Just st -> do
            tnKind st `shouldBe` WorkTask
            tnRole st `shouldBe` Summarizer
            tnStatus st `shouldBe` TCompleted
      other -> expectationFailure ("expected 1 group for split-2-r1, got: " <> show other)

    case findGroup "split-3-l2" of
      [grp] -> do
        tgMembers grp `shouldBe` [TaskId "N-5"]
        fmap tnStatus (tgSummaryTask grp >>= (`Map.lookup` tasks)) `shouldBe` Just TCompleted
      other -> expectationFailure ("expected 1 group for split-3-l2, got: " <> show other)

    case findGroup "split-4-r2" of
      [grp] -> do
        tgMembers grp `shouldBe` [TaskId "N-3", TaskId "N-7"]
        case tgSummaryTask grp >>= (`Map.lookup` tasks) of
          Nothing -> expectationFailure "missing summary WorkTask for split-4-r2"
          Just st -> do
            tnKind st `shouldBe` WorkTask
            tnRole st `shouldBe` Summarizer
            tnStatus st `shouldBe` TPending
            tnBlockedBy st `shouldBe` Set.fromList [TaskId "N-3", TaskId "N-7"]
      other -> expectationFailure ("expected 1 group for split-4-r2, got: " <> show other)

    -- proof_results ResultTable stamped by "graph-runtime"
    proofResultsTableName `shouldBe` "proof_results"
    tbl <- case Map.lookup proofResultsTableName (tsTables snap) of
      Nothing -> fail "missing proof_results table in TaskSnapshot"
      Just t -> pure t
    tsName (rtSchema tbl) `shouldBe` "proof_results"
    tsProtocol (rtSchema tbl) `shouldBe` "Kernel-verified Lean 4 lemma graph results"
    tsColumns (rtSchema tbl)
      `shouldBe` [ ("goal", ColText)
                 , ("kind", ColText)
                 , ("status", ColText)
                 , ("attempts", ColInt)
                 , ("dollars", ColDouble)
                 , ("blocked_by", ColText)
                 , ("note", ColText)
                 ]
    Map.size (rtRows tbl) `shouldBe` 7
    case Map.lookup (TaskId "N-1") (rtRows tbl) of
      Nothing -> expectationFailure "missing N-1 row"
      Just row -> do
        trSource row `shouldBe` "graph-runtime"
        Map.lookup "goal" (trCells row) `shouldBe` Just (VText "r1")
        Map.lookup "kind" (trCells row) `shouldBe` Just (VText "root")
        Map.lookup "status" (trCells row) `shouldBe` Just (VText "proved")
        Map.lookup "attempts" (trCells row) `shouldBe` Just (VInt 1)
        Map.lookup "dollars" (trCells row) `shouldBe` Just (VDouble 0.10)
        Map.lookup "blocked_by" (trCells row) `shouldBe` Just (VText "N-3, N-4")
        Map.lookup "note" (trCells row) `shouldBe` Just (VText "")

    case Map.lookup (TaskId "N-2") (rtRows tbl) of
      Nothing -> expectationFailure "missing N-2 row"
      Just row -> do
        trSource row `shouldBe` "graph-runtime"
        Map.lookup "kind" (trCells row) `shouldBe` Just (VText "lemma")
        Map.lookup "status" (trCells row) `shouldBe` Just (VText "failed")
        Map.lookup "attempts" (trCells row) `shouldBe` Just (VInt 1)
        Map.lookup "dollars" (trCells row) `shouldBe` Just (VDouble 0.25)
        Map.lookup "note" (trCells row) `shouldBe` Just (VText "timeout")

    case Map.lookup (TaskId "N-3") (rtRows tbl) of
      Nothing -> expectationFailure "missing N-3 row"
      Just row -> do
        Map.lookup "attempts" (trCells row) `shouldBe` Just (VInt 1)
        Map.lookup "status" (trCells row) `shouldBe` Just (VText "proved")

    -- Guardrail check passes on proved nodes' required columns (no required empty cells)
    let gCfg =
          defaultGuardrailConfig
            { gcRequiredCols = Map.singleton "proof_results" ["goal", "kind", "status"]
            , gcGoalMet = False
            , gcStrict = True
            }
    -- N-7 is unblocked live work so GrNoLiveWorkForUnmetGoal also clears
    evaluateExitGuardrails gCfg (AgentId "worker-N-1") dag [tbl] Nothing `shouldBe` GuardrailPass

    -- Snapshot JSON round-trip
    eitherDecode (encode snap) `shouldBe` Right snap

  it "projectGraphTable handles empty graphs, SFailed splits with no lemmas, and renderTablePrompt formatting" $ do
    let emptyTbl = projectGraphTable emptyGraph [] Map.empty
    Map.null (rtRows emptyTbl) `shouldBe` True
    partText (renderTablePrompt 2000 emptyTbl)
      `shouldBe` "# Table: proof_results\n| row_id | goal | kind | status | attempts | dollars | blocked_by | note |\n| --- | --- | --- | --- | --- | --- | --- | --- |"

    let (r1, g1) = addRoot "r1" "k-r1" emptyGraph
        (s1, g2) = proposeSplit r1 g1
        g3 = failSplit s1 "sketch failed" g2
        snap = projectGraphTasks defaultDials g3 [] Map.empty
    case Map.elems (tdGroups (tsDag snap)) of
      [grp] -> do
        tgLabel grp `shouldBe` "split-1-r1 (failed)"
        tgMembers grp `shouldBe` []
        tgSummaryTask grp `shouldBe` Nothing
      other -> expectationFailure ("expected 1 failed empty split group, got: " <> show other)
    let promptTxt = partText (renderTablePrompt 2000 (projectGraphTable g3 [] Map.empty))
    promptTxt `shouldSatisfy` T.isInfixOf "| N-1 | r1 | root | open | 0 | 0.0 |  |  |"
