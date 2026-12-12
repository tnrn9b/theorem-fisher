# Phase 1: Typed Tasking Scope Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Build Fisher's pure typed Tasking core (`IdeaTask`/`WorkTask` DAG, sealed runtime-only `ResultTable`, turn-exit guardrails, orthogonal behavior dials) in `fisher-core`, add event-driven interruptible waits (`WaitHub`/`SimWait`), `TaskEngine`, and a non-breaking `GraphRun` projection bridge in `fisher-search`, and expose dial flags, `--structured-board`, `tasks.json`, and `fisher runs show ID --tasks` in `fisher-cli`.

**Architecture:** `fisher-core` owns pure tasking invariants (`Fisher.Task.Types`, `Fisher.Task.Dag`, `Fisher.Task.Table.Internal`, `Fisher.Task.Table`, `Fisher.Task.Guardrail`, `Fisher.Task.Dials`) gated by Phase 0's sealed `CanTask`/`CanProposeIdea` and a new sealed `RuntimeStamp`. `fisher-search` adds STM + virtual-time event-driven waiting (`Fisher.Task.Wait`), STM-serialized coordinator runtime (`Fisher.Task.Engine`), and a 1:1 `Node <-> IdeaTask` projection bridge (`Fisher.Task.GraphBridge`) wired opt-in to `GraphConfig.gcStructuredBoard`. `fisher-cli` adds dial/board flags to `fisher search`, persists `tasks.json` + `"task_snapshot"` on `--graph` runs, and renders snapshots via `fisher runs show ID --tasks`.

**Tech Stack:** Haskell (Stack LTS 22.44, GHC 9.6.7, `-Wall -Wcompat`, `hspec`, `QuickCheck`), `containers`, `aeson`, `text`, `stm`, `async`, `Fisher.Role`, `Fisher.Atomic`, `Fisher.Runlog`.

**Spec:** `docs/superpowers/specs/2026-12-12-typed-tasking-design.md`

## Global Constraints

- GHC 9.6.7 / Stack LTS 22.44, `-Wall -Wcompat` clean (zero new warnings).
- Zero new external Hackage dependencies (`stm` is already in LTS 22.44 and used by `fisher-llm`/`fisher-swarm`; adding `stm` to `fisher-search/package.yaml` is permitted; `fisher-core/package.yaml` and `fisher-cli/package.yaml` add zero new dependencies).
- `Fisher.Task.Table.Internal` MUST NOT be re-exported with `RuntimeStamp(..)` or `mkRuntimeStamp`; negative compile check `ForgedRuntimeStamp.hs` MUST prove external modules cannot forge `RuntimeStamp`.
- `WorkerCreateBatch.hs` MUST prove `CanTask 'Worker` fails to compile on `createTaskBatch`.
- Default `fisher search --graph` `Whiteboard`, `GraphEvent`, `report.json`, `graph.json`, `Tape`, and all `fisher-swarm` A2/A3 parity goldens MUST remain byte-for-byte identical when `--structured-board` and dial flags are omitted.
- `GrKernelGoalUnverified` MUST NEVER be skippable even when `Just SkipReason` is supplied or `gcStrict == False`.
- All tests MUST run 100% offline; simulator specs MUST NOT use real `threadDelay` sleeps.
- Do not commit `stack.yaml.lock`.

## Review Focus

1. **Atomicity of `createTaskBatch` on partial failure:** If task 2 in a 3-task batch fails `checkWorkerReuse` or creates a cycle, or targets the same reusable `WorkTask` agent as task 1 in the same batch, `createTaskBatch` must return `Left` with zero partial mutation to `tdTasks`, `tdAgents`, or `tdGroups` (pinned in Task 1 tests).
2. **`replaceActiveTask` with multiple downstream dependents and `causalLineage`:** Replacing an `TInProgress` task must wire `newId` into every non-terminal downstream task's `tnBlockedBy` *before* cancelling `staleId`, keep `staleId`'s `tnReplacedBy = Just newId`, transition an `IdeaTask`'s stale worker to `AgTerminal`, and preserve `staleId` in `causalLineage` for downstream tasks (pinned in Task 1 tests).
3. **`ResultTable` runtime-only provenance and non-finite `Double` rejection:** `recordRuntimeRow` must reject `NaN`/`Infinity` in `VDouble`, type mismatches, and unknown columns without mutating existing rows, and `renderTablePrompt` must respect `maxChars` without dropping the table header (pinned in Task 2 tests).
4. **Non-skippable kernel verification under `gcStrict == False` + `Just SkipReason`:** Even with `--independence high` (`gcStrict = False`) and a valid `SkipReason`, `evaluateExitGuardrails` must return `GuardrailBlocked` whenever `gcGoalMet == True` and `gcTargetGoals \\ gcKernelVerifiedGoals` is non-empty (pinned in Task 3 tests).
5. **Failed re-splits in `GraphBridge.projectGraphTasks` and CLI flag precedence:** A `Graph.Node` whose first split `SFailed` and second split `SDone` must NOT have the `SFailed` lemmas in its `tnBlockedBy` (so it is never blocked by `TFailed`), while the failed split remains visible in its own `"(failed)"` `TaskGroup` and `"proof_results"`; and `--parallelism low` on `--graph` must set `gcSlots = 1` without triggering the explicit `--one-per-goal` refusal (pinned in Tasks 5 and 6 tests).

---

## File Map

- **Create (`fisher-core`):** `fisher-core/src/Fisher/Task/Types.hs`, `fisher-core/src/Fisher/Task/Dag.hs`, `fisher-core/src/Fisher/Task/Table/Internal.hs`, `fisher-core/src/Fisher/Task/Table.hs`, `fisher-core/src/Fisher/Task/Guardrail.hs`, `fisher-core/src/Fisher/Task/Dials.hs`
- **Create (negative compile fixtures):** `tools/test/negative/WorkerCreateBatch.hs`, `tools/test/negative/ForgedRuntimeStamp.hs`
- **Modify:** `tools/test/typecheck-negative.sh`
- **Modify (`fisher-search`):** `fisher-search/package.yaml` (add `stm`), `fisher-search/src/Fisher/Search/GraphRun.hs` (`gcStructuredBoard`)
- **Create (`fisher-search`):** `fisher-search/src/Fisher/Task/Wait.hs`, `fisher-search/src/Fisher/Task/Engine.hs`, `fisher-search/src/Fisher/Task/GraphBridge.hs`
- **Modify (`fisher-cli`):** `fisher-cli/src/Fisher/Cli/Search.hs`, `fisher-cli/src/Fisher/Cli/Runs.hs`
- **Tests:** `fisher-core/test/Fisher/Task/DagSpec.hs`, `fisher-core/test/Fisher/Task/TableSpec.hs`, `fisher-core/test/Fisher/Task/GuardrailSpec.hs`, `fisher-core/test/Fisher/Task/DialsSpec.hs`, `fisher-search/test/Fisher/Task/WaitSpec.hs`, `fisher-search/test/Fisher/Task/EngineSpec.hs`, `fisher-search/test/Fisher/Task/GraphBridgeSpec.hs`, `fisher-search/test/Fisher/Search/GraphRunSpec.hs`, `fisher-cli/test/Fisher/Cli/SearchSpec.hs`, `fisher-cli/test/Fisher/Cli/RunsSpec.hs`

---

### Task 1: Pure Typed Tasking Core and Race-Free DAG Primitives (`Fisher.Task.Types`, `Fisher.Task.Dag`)

**Files:**
- Create: `fisher-core/src/Fisher/Task/Types.hs`
- Create: `fisher-core/src/Fisher/Task/Dag.hs`
- Create: `tools/test/negative/WorkerCreateBatch.hs`
- Modify: `tools/test/typecheck-negative.sh`
- Test: `fisher-core/test/Fisher/Task/DagSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Role` (`Role (..)`, `roleName`, `parseRoleName`, `CanTask`, `CanProposeIdea`).
- Produces in `Fisher.Task.Types`:
  - `TaskId (..)`, `AgentId (..)`, `GroupId (..)`, `coordinatorAgentId` (`AgentId "self"`), `TaskKind (IdeaTask | WorkTask)`, `TaskStatus (THeld | TPending | TInProgress | TCompleted | TFailed Text | TCancelled Text)`, `isTerminal`, `AgentState (AgIdle | AgRunning | AgPausedByUser | AgPendingConfirmation | AgIdleWithoutReply | AgTerminal)`, `AgentRecord (..)`, `TaskNode (..)`, `TaskGroup (..)`, `TaskDag (..)`, `emptyDag`, plus `ToJSON`/`FromJSON` instances (using `roleName`/`parseRoleName`, zero orphan `Role` instances).
- Produces in `Fisher.Task.Dag`:
  - `ReuseRejection (..)`, `TaskError (..)`, `TargetAssign (AssignAutoIdea | AssignAgent AgentId | AssignSelf)`, `BatchSpec (..)`, `ReplaceSpec (..)`
  - `createWorkAgent :: CanTask r => Proxy r -> Role -> Text -> TaskDag -> Either TaskError (AgentId, TaskDag)`
  - `checkWorkerReuse :: TaskDag -> AgentId -> Text -> Either ReuseRejection ()`
  - `createTaskBatch :: CanTask r => Proxy r -> Double -> [BatchSpec] -> TaskDag -> Either TaskError ([TaskId], TaskDag)`
  - `proposeChildIdea :: CanProposeIdea r => Proxy r -> Double -> TaskId -> Text -> Text -> TaskDag -> Either TaskError (TaskId, TaskDag)`
  - `replaceActiveTask :: CanTask r => Proxy r -> Double -> TaskId -> ReplaceSpec -> TaskDag -> Either TaskError (TaskId, TaskDag)`
  - `cancelTask :: CanTask r => Proxy r -> Double -> TaskId -> Text -> TaskDag -> Either TaskError TaskDag`
  - `isUnblocked :: TaskDag -> TaskId -> Bool`, `readyTasks :: TaskDag -> [TaskId]`
  - `startTask :: CanTask r => Proxy r -> Double -> TaskId -> TaskDag -> Either TaskError TaskDag`
  - `completeTask :: CanTask r => Proxy r -> Double -> TaskId -> Maybe Text -> TaskDag -> Either TaskError TaskDag`
  - `failTask :: CanTask r => Proxy r -> Double -> TaskId -> Text -> TaskDag -> Either TaskError TaskDag`
  - `createTaskGroup :: CanTask r => Proxy r -> Text -> [TaskId] -> Maybe TaskId -> TaskDag -> Either TaskError (GroupId, TaskDag)`
  - `causalLineage :: TaskDag -> TaskId -> [TaskId]` (traverses `tnBlockedBy` and replaced-by predecessors, including already-`TCompleted` tasks).

- [ ] **Step 1: Write failing tests in `fisher-core/test/Fisher/Task/DagSpec.hs`**

Cover:
- `"IdeaTask auto-spawns 1:1 Worker, transitions to AgTerminal on completion, and refuses reuse"`.
- `"IdeaTask blocked by WorkTask is rejected with ErrIdeaBlockedByWork"`.
- `"proposeChildIdea works for Coordinator, Planner, and Worker and rejects non-Idea parent"`.
- `"checkWorkerReuse rejects busy/running/paused/domain-mismatched agents and allows idle domain-matched Helper/Retriever/Summarizer"`.
- `"createTaskBatch wires blocked_by atomically, allows already-completed blockers, detects cycles, and rolls back on reuse failure or duplicate agent in same batch"`.
- `"replaceActiveTask wires blocking_to before cancelling stale task, preserves causalLineage, and cancelTask refuses active tasks with live dependents"`.
- `"createTaskGroup keeps visual grouping separate from execution order and requires WorkTask summary"`.
- `"TaskDag JSON round-trip"`.

- [ ] **Step 2: Run test to verify failure**

Run: `stack test fisher-core --ta '-m "Fisher.Task.Dag"'`
Expected: FAIL to compile (`Fisher.Task.Types` / `Fisher.Task.Dag` not found).

- [ ] **Step 3: Implement `Fisher.Task.Types` and `Fisher.Task.Dag`**

Implement all types, JSON instances, and atomic DAG primitives per spec §5.1.

- [ ] **Step 4: Add `tools/test/negative/WorkerCreateBatch.hs` and register it in `tools/test/typecheck-negative.sh`**

Snippet attempts to call `createTaskBatch (Proxy @'Worker) ...` and must fail with `No instance for CanTask Worker`.

- [ ] **Step 5: Verify tests and negative checks pass**

Run: `stack test fisher-core --ta '-m "Fisher.Task.Dag"' && zsh tools/test/typecheck-negative.sh`
Expected: PASS, 0 warnings, 9/9 negative compile checks rejected.

- [ ] **Step 6: Commit**

```bash
git add fisher-core/src/Fisher/Task/Types.hs fisher-core/src/Fisher/Task/Dag.hs fisher-core/test/Fisher/Task/DagSpec.hs tools/test/negative/WorkerCreateBatch.hs tools/test/typecheck-negative.sh
git commit -m "Task.Dag: typed Idea/Work DAG, reuse checks, and race-free batch/replace primitives"
```

---

### Task 2: Shared Structured Result Tables with Sealed `RuntimeStamp` (`Fisher.Task.Table.Internal`, `Fisher.Task.Table`)

**Files:**
- Create: `fisher-core/src/Fisher/Task/Table/Internal.hs`
- Create: `fisher-core/src/Fisher/Task/Table.hs`
- Create: `tools/test/negative/ForgedRuntimeStamp.hs`
- Modify: `tools/test/typecheck-negative.sh`
- Test: `fisher-core/test/Fisher/Task/TableSpec.hs`

**Interfaces:**
- Consumes: Task 1 (`TaskId (..)`), `Fisher.Role` (`CanTask`, `PromptPart`, `static`, `tool`, `partText`).
- Produces in `Fisher.Task.Table.Internal` (explicit importer list in header comment: `Fisher.Task.Table`, `Fisher.Task.Engine`, `Fisher.Task.GraphBridge`, tests):
  - `newtype RuntimeStamp = RuntimeStamp { stampSource :: Text } deriving (Eq, Show)`
  - `mkRuntimeStamp :: Text -> RuntimeStamp`
- Produces in `Fisher.Task.Table` (exports `RuntimeStamp` **type only**, NOT constructor or `mkRuntimeStamp`):
  - `stampSource :: RuntimeStamp -> Text`
  - `ColType (ColText | ColInt | ColDouble | ColBool | ColJson)`, `CellVal (VText Text | VInt Int | VDouble Double | VBool Bool | VJson Value | VNull)`, `TableSchema (..)`, `TableRow (..)`, `ResultTable (..)`, `TableError (..)`
  - `defineTable :: CanTask r => Proxy r -> TableSchema -> Either TableError ResultTable`
  - `recordRuntimeRow :: RuntimeStamp -> Double -> TaskId -> Map Text CellVal -> ResultTable -> Either TableError ResultTable`
  - `citeRow :: Text -> TaskId -> Text` (`"table:" <> name <> "#" <> unTaskId tid`)
  - `renderTablePrompt :: Int -> ResultTable -> PromptPart` (compact markdown table capped at `maxChars`, always preserving header + newest/errored rows and appending `... (N rows omitted)` when truncated)
  - `ToJSON`/`FromJSON` for `ColType`, `CellVal`, `TableSchema`, `TableRow`, `ResultTable`.

- [ ] **Step 1: Write failing tests in `fisher-core/test/Fisher/Task/TableSpec.hs`**

Cover:
- `"defineTable rejects empty name, empty column, and duplicate column names"`.
- `"recordRuntimeRow validates column types, rejects unknown columns and NaN/Infinity doubles without mutating table, and upserts by TaskId"`.
- `"citeRow formats table:<name>#<task_id>"`.
- `"renderTablePrompt renders structured PromptPart and truncates cleanly within maxChars keeping header"`.
- `"ResultTable JSON round-trip preserves all CellVal constructors"`.

- [ ] **Step 2: Run test to verify failure**

Run: `stack test fisher-core --ta '-m "Fisher.Task.Table"'`
Expected: FAIL to compile (`Fisher.Task.Table` not found).

- [ ] **Step 3: Implement `Fisher.Task.Table.Internal` and `Fisher.Task.Table`**

Implement sealed `RuntimeStamp`, table schema/row validation, compact `renderTablePrompt`, and JSON instances per spec §5.2.

- [ ] **Step 4: Add `tools/test/negative/ForgedRuntimeStamp.hs` and register in `tools/test/typecheck-negative.sh`**

Snippet imports `Fisher.Task.Table` and attempts to construct `RuntimeStamp "llm"` (must fail with `Data constructor not in scope: RuntimeStamp`; add a `expect_pattern` helper or extend `typecheck-negative.sh` cleanly while keeping all 9 existing `expect` checks intact!).

- [ ] **Step 5: Verify tests and negative checks pass**

Run: `stack test fisher-core --ta '-m "Fisher.Task.Table"' && zsh tools/test/typecheck-negative.sh`
Expected: PASS, 0 warnings, 10/10 negative compile checks rejected.

- [ ] **Step 6: Commit**

```bash
git add fisher-core/src/Fisher/Task/Table/Internal.hs fisher-core/src/Fisher/Task/Table.hs fisher-core/test/Fisher/Task/TableSpec.hs tools/test/negative/ForgedRuntimeStamp.hs tools/test/typecheck-negative.sh
git commit -m "Task.Table: structured result tables with sealed RuntimeStamp provenance"
```

---

### Task 3: Turn-Exit Guardrails and Orthogonal Behavior Dials (`Fisher.Task.Guardrail`, `Fisher.Task.Dials`)

**Files:**
- Create: `fisher-core/src/Fisher/Task/Guardrail.hs`
- Create: `fisher-core/src/Fisher/Task/Dials.hs`
- Test: `fisher-core/test/Fisher/Task/GuardrailSpec.hs`
- Test: `fisher-core/test/Fisher/Task/DialsSpec.hs`

**Interfaces:**
- Consumes: Task 1 (`TaskDag`, `TaskNode`, `TaskId`, `AgentId`, `TaskStatus`, `AgentState`, `isTerminal`, `isUnblocked`), Task 2 (`ResultTable`, `TableRow`, `CellVal`).
- Produces in `Fisher.Task.Guardrail`:
  - `GuardrailCheck (GrUnfinishedAssigned [TaskId] | GrEmptyOrErroredCells Text [(TaskId, Text)] | GrNoLiveWorkForUnmetGoal | GrKernelGoalUnverified [Text])`
  - `GuardrailConfig (..)` (including `gcStrict :: Bool`), `defaultGuardrailConfig :: GuardrailConfig`
  - `SkipReason` (constructor hidden or exported with smart constructor `mkSkipReason :: Text -> Either Text SkipReason`, `srText :: SkipReason -> Text`, requiring trimmed length `>= 8`)
  - `GuardrailVerdict (GuardrailPass | GuardrailSkipped { gvSkipped :: [GuardrailCheck], gvReason :: SkipReason } | GuardrailBlocked { gvBlocking :: [GuardrailCheck], gvNonSkippable :: [GuardrailCheck] })`
  - `evaluateExitGuardrails :: GuardrailConfig -> AgentId -> TaskDag -> [ResultTable] -> Maybe SkipReason -> GuardrailVerdict`
- Produces in `Fisher.Task.Dials`:
  - `DialLevel (DialLow | DialMedium | DialHigh)`, `renderDial :: DialLevel -> Text`, `parseDial :: Text -> Either Text DialLevel`
  - `BehaviorDials (..)`, `defaultDials :: BehaviorDials`
  - `DialEffects (..)`, `resolveDials :: BehaviorDials -> DialEffects`
  - `ToJSON`/`FromJSON` for `DialLevel`, `BehaviorDials`.

- [ ] **Step 1: Write failing tests in `GuardrailSpec.hs` and `DialsSpec.hs`**

In `GuardrailSpec.hs`:
- `"mkSkipReason rejects blank or < 8 char reasons and accepts valid trimmed reasons"`.
- `"blocks unfinished assigned tasks, missing/null/empty/error: required cells on TCompleted rows, and deadlocked unmet goal when gcStrict=True"`.
- `"skips all 3 skippable checks with Just SkipReason returning GuardrailSkipped"`.
- `"never skips GrKernelGoalUnverified even with Just SkipReason and gcStrict=False"`.
- `"gcStrict=False relaxes GrEmptyOrErroredCells and GrNoLiveWorkForUnmetGoal while still blocking GrUnfinishedAssigned and GrKernelGoalUnverified"`.

In `DialsSpec.hs`:
- `"renderDial/parseDial round-trip low, medium, high and reject invalid text"`.
- `"defaultDials resolves to depth=3, splits=2, slots=4, parallelPerGoal=True, strict=True, tau=Just 0.35, escalateAfter=2"`.
- `"resolveDials maps all Low/Medium/High combinations independently"`.
- `"BehaviorDials JSON round-trip"`.

- [ ] **Step 2: Run tests to verify failure**

Run: `stack test fisher-core --ta '-m "Fisher.Task.(Guardrail|Dials)"'`
Expected: FAIL to compile (modules not found).

- [ ] **Step 3: Implement `Fisher.Task.Guardrail` and `Fisher.Task.Dials`**

Implement exact rules from spec §5.3.

- [ ] **Step 4: Run full `fisher-core` tests**

Run: `stack test fisher-core`
Expected: PASS, 0 failures, 0 new warnings.

- [ ] **Step 5: Commit**

```bash
git add fisher-core/src/Fisher/Task/Guardrail.hs fisher-core/src/Fisher/Task/Dials.hs fisher-core/test/Fisher/Task/GuardrailSpec.hs fisher-core/test/Fisher/Task/DialsSpec.hs
git commit -m "Task: add turn-exit guardrails and orthogonal behavior dials"
```

---

### Task 4: Event-Driven Interruptible Waiting, Sequence Tracking, and Anti-Nudging (`Fisher.Task.Wait`)

**Files:**
- Modify: `fisher-search/package.yaml` (add `stm` to `dependencies`)
- Create: `fisher-search/src/Fisher/Task/Wait.hs`
- Test: `fisher-search/test/Fisher/Task/WaitSpec.hs`

**Interfaces:**
- Consumes: Task 1 (`TaskId`, `AgentId`, `AgentRecord`, `AgentState`).
- Produces in `Fisher.Task.Wait`:
  - `ReturnWhen (WaitAny | WaitAll)`, `WaitTarget (WaitExec Text | WaitTasks [TaskId] ReturnWhen | WaitAgent AgentId Int)`, `IncomingMsg (..)`, `WakeReason (..)`, `NudgeDecision (..)`
  - `checkNudge :: AgentRecord -> NudgeDecision`
  - `WaitHub`, `newWaitHub :: IO WaitHub`, `notifyExecDone :: WaitHub -> Text -> IO ()`, `notifyTaskTerminal :: WaitHub -> TaskId -> IO ()`, `notifyAgentActivity :: WaitHub -> AgentId -> IO Int`, `latestAgentSeq :: WaitHub -> AgentId -> IO Int`, `pushIncomingMsg :: WaitHub -> Text -> Text -> IO IncomingMsg`
  - `waitOn :: WaitHub -> Double -> WaitTarget -> IO WakeReason`
  - `waitNextAgent :: WaitHub -> TVar (Map AgentId Int) -> AgentId -> Double -> IO WakeReason`
  - `SimEvent (SimExecDone Double Text | SimTaskTerminal Double TaskId | SimAgentActivity Double AgentId | SimMessage Double Text Text)`
  - `simWait :: Double -> [SimEvent] -> Double -> WaitTarget -> (Double, WakeReason, [SimEvent])` (pure virtual-time interpreter matching `WaitHub` priority order: incoming message > target satisfied > timeout).

- [ ] **Step 1: Add `stm` to `fisher-search/package.yaml` and write failing tests in `fisher-search/test/Fisher/Task/WaitSpec.hs`**

Cover:
- `"checkNudge blocks AgRunning, escalates AgPausedByUser/AgPendingConfirmation, allows at most 1 follow-up for AgIdleWithoutReply, blocks AgTerminal"`.
- `"simWait handles WaitAny, WaitAll, WaitExec, monotonic WaitAgent since_seq/latest_seq, early WakeMessage interrupt, WakeTimeout, and WakeRejected on negative since_seq or empty task list"`.
- `"real WaitHub wakes early (< 0.2s) on pushIncomingMsg during a 30s wait"` (proving interruptible long waits without polling!).
- `"real WaitHub matches simWait on WaitAny, WaitAll, and waitNextAgent cursor tracking"` (verifying subsequent `waitNextAgent` wakes only on new `notifyAgentActivity`).

- [ ] **Step 2: Run test to verify failure**

Run: `stack test fisher-search --ta '-m "Fisher.Task.Wait"'`
Expected: FAIL to compile (`Fisher.Task.Wait` not found).

- [ ] **Step 3: Implement `fisher-search/src/Fisher/Task/Wait.hs`**

Use `Control.Concurrent.STM` + `registerDelay` (clamped cleanly to `Int` microseconds, handling large durations safely via `timeout` or bounded `registerDelay`) so `waitOn` runs as one atomic STM transaction checking `TQueue IncomingMsg` first, then target condition, then timeout.

- [ ] **Step 4: Run test to verify pass**

Run: `stack test fisher-search --ta '-m "Fisher.Task.Wait"'`
Expected: PASS, 0 failures, 0 warnings.

- [ ] **Step 5: Commit**

```bash
git add fisher-search/package.yaml fisher-search/fisher-search.cabal fisher-search/src/Fisher/Task/Wait.hs fisher-search/test/Fisher/Task/WaitSpec.hs
git commit -m "Task.Wait: interruptible STM wait hub, virtual-time simulator, and anti-nudging"
```

---

### Task 5: Runtime `TaskEngine`, Non-Breaking `GraphBridge`, and `--structured-board` in `GraphRun`

**Files:**
- Create: `fisher-search/src/Fisher/Task/Engine.hs`
- Create: `fisher-search/src/Fisher/Task/GraphBridge.hs`
- Modify: `fisher-search/src/Fisher/Search/GraphRun.hs` (`gcStructuredBoard :: Bool`, default `False`)
- Test: `fisher-search/test/Fisher/Task/EngineSpec.hs`, `fisher-search/test/Fisher/Task/GraphBridgeSpec.hs`, `fisher-search/test/Fisher/Search/GraphRunSpec.hs`

**Interfaces:**
- Consumes: Tasks 1–4 (`Fisher.Task.*`, `Fisher.Task.Table.Internal.mkRuntimeStamp`, `Fisher.Task.Wait`), `Fisher.Atomic`, `Fisher.Search.Graph`, `Fisher.Search.Scheduler` (`AttemptRecord`), `Fisher.Role`.
- Produces in `Fisher.Task.Engine`:
  - `TaskSnapshot (TaskSnapshot { tsDag :: TaskDag, tsTables :: Map Text ResultTable, tsDials :: BehaviorDials })` (`ToJSON`/`FromJSON`), `writeTaskSnapshot :: FilePath -> TaskSnapshot -> IO ()`, `readTaskSnapshot :: FilePath -> IO (Either Text TaskSnapshot)`
  - `TaskEngine`, `newTaskEngine :: BehaviorDials -> Text -> (Text -> Value -> IO ()) -> IO TaskEngine`
  - `teWaitHub :: TaskEngine -> WaitHub`, `teCreateWorkAgent`, `teCreateBatch`, `teProposeIdea`, `teReplaceActive`, `teCancelTask`, `teStartTask`, `teCompleteTask`, `teFailTask`, `teDefineTable`, `teRecordRuntimeRow`, `teCheckExitGuardrails`, `teCheckNudge`, `teWait`, `teSnapshot :: TaskEngine -> IO TaskSnapshot` (each terminal/activity transition notifies `WaitHub` in lockstep and emits structured JSON via the event callback).
- Produces in `Fisher.Task.GraphBridge`:
  - `proofResultsTableName :: Text` (`"proof_results"`)
  - `projectGraphTable :: Graph -> [AttemptRecord] -> Map Role Double -> ResultTable`
  - `projectGraphTasks :: BehaviorDials -> Graph -> [AttemptRecord] -> Map Role Double -> TaskSnapshot` (1:1 `Node <-> IdeaTask` as `TaskId ("N-" <> tshow nid)`, `SAccepted`/`SDone` split lemmas in parent `tnBlockedBy`, `SFailed` splits preserved as `TFailed` nodes + `"(failed)"` `TaskGroup` without blocking parent, summary `WorkTask` per accepted/done split, runtime-stamped `"proof_results"` table).
- Updates `Fisher.Search.GraphRun`:
  - Adds `gcStructuredBoard :: Bool` (default `False` in `defaultGraphConfig`); when `True`, appends `renderTablePrompt 2000 (projectGraphTable ...)` to worker and planner briefs; when `False`, all existing briefs, `GraphEvent`, `GraphReport`, and goldens remain byte-identical.

- [ ] **Step 1: Write failing tests in `EngineSpec.hs`, `GraphBridgeSpec.hs`, and `GraphRunSpec.hs`**

- In `EngineSpec.hs`: `"teCompleteTask wakes concurrent WaitTasks WaitAll waiter in lockstep and emits task_event"`, `"teRecordRuntimeRow writes runtime-stamped cells and TaskSnapshot write/read round-trips atomically"`, `"teCheckExitGuardrails respects gcStrict from BehaviorDials"`.
- In `GraphBridgeSpec.hs`: `"projectGraphTasks maps Node 1:1 to IdeaTask, wires SAccepted/SDone blocked_by past completion, preserves SFailed splits as (failed) TaskGroup without blocking a later-proved parent, and stamps proof_results table"`.
- In `GraphRunSpec.hs`: `"gcStructuredBoard=True appends runtime-stamped proof_results table to worker/planner briefs while gcStructuredBoard=False keeps briefs unchanged"`.

- [ ] **Step 2: Run tests to verify failure**

Run: `stack test fisher-search --ta '-m "Fisher.Task.(Engine|GraphBridge)"'`
Expected: FAIL to compile (`Fisher.Task.Engine` / `Fisher.Task.GraphBridge` not found).

- [ ] **Step 3: Implement `Engine.hs`, `GraphBridge.hs`, and `gcStructuredBoard` in `GraphRun.hs`**

- Update `Fisher.Task.Table.Internal` header comment to match exact importers (`Fisher.Task.Table`, `Fisher.Task.Engine`, `Fisher.Task.GraphBridge`).
- Keep `GraphRun` changes minimal and strictly gated on `gcStructuredBoard cfg`.

- [ ] **Step 4: Run offline `fisher-search` tests**

Run: `stack test fisher-search --ta '--skip "GraphLive" --skip "kills the whole process group"'`
Expected: PASS, 0 failures, 0 new warnings, all existing `GraphRunSpec`/`GraphIdentitySpec`/`WhiteboardSpec`/`ReportSpec` goldens unchanged.

- [ ] **Step 5: Commit**

```bash
git add fisher-core/src/Fisher/Task/Table/Internal.hs fisher-search/src/Fisher/Task/Engine.hs fisher-search/src/Fisher/Task/GraphBridge.hs fisher-search/src/Fisher/Search/GraphRun.hs fisher-search/test/Fisher/Task/EngineSpec.hs fisher-search/test/Fisher/Task/GraphBridgeSpec.hs fisher-search/test/Fisher/Search/GraphRunSpec.hs
git commit -m "Task.Engine/GraphBridge: STM coordinator engine, 1:1 Graph projection, and opt-in structured board"
```

---

### Task 6: CLI Integration (`--curiosity`, `--parallelism`, `--independence`, `--structured-board`, `tasks.json`, `runs show --tasks`) and Full Regression Gate

**Files:**
- Modify: `fisher-cli/src/Fisher/Cli/Search.hs`
- Modify: `fisher-cli/src/Fisher/Cli/Runs.hs`
- Test: `fisher-cli/test/Fisher/Cli/SearchSpec.hs`, `fisher-cli/test/Fisher/Cli/RunsSpec.hs`

**Interfaces:**
- Consumes: Tasks 1–5 (`BehaviorDials`, `defaultDials`, `parseDial`, `renderDial`, `resolveDials`, `DialEffects (..)`, `TaskSnapshot (..)`, `writeTaskSnapshot`, `readTaskSnapshot`, `projectGraphTasks`, `TaskDag`, `TaskNode`, `TaskGroup`, `ResultTable`, `gcStructuredBoard`).
- Produces CLI surface:
  - `fisher search`: `--curiosity low|medium|high`, `--parallelism low|medium|high`, `--independence low|medium|high`, `--structured-board` (with explicit-flag precedence: `--max-depth`, `--max-splits`, `--parallel`, `--one-per-goal` override dial defaults; `--graph` accepts `--parallelism low` setting `gcSlots = 1` and refuses only explicit `--one-per-goal`; flat search refuses `--structured-board` with `"--structured-board needs --graph"` and `--curiosity` with `"--curiosity needs --graph"`).
  - Real `fisher search --graph` runs write `tasks.json` in the run directory and emit one `"task_snapshot"` event to `runs.db` (outside `Orchestrate`/`Tape`; `--replay` writes nothing).
  - `fisher runs show ID --tasks`: loads `TaskSnapshot` from the run's `"task_snapshot"` event (falling back to `raw_dir/tasks.json`) and renders dials, visual `TaskGroup`s, `TaskDag` nodes (with `blocked_by` lineage), and `ResultTable` rows.

- [ ] **Step 1: Write failing CLI tests in `SearchSpec.hs` and `RunsSpec.hs`**

- In `SearchSpec.hs`:
  - `"parses --curiosity, --parallelism, --independence, --structured-board and applies explicit overrides"`.
  - `"accepts --parallelism low on --graph (gcSlots=1), refuses explicit --one-per-goal on --graph, refuses --structured-board and --curiosity on flat search without breaking existing --max-depth error text"`.
  - `"real --graph search writes tasks.json and logs task_snapshot to runs.db while leaving default report.json unchanged"`.
- In `RunsSpec.hs`:
  - `"parses runs show ID --tasks and renders TaskSnapshot from runs.db task_snapshot event"`.
  - `"runs show ID --tasks falls back to raw_dir/tasks.json when no task_snapshot event exists, and prints clean notice when neither exists"`.

- [ ] **Step 2: Run CLI tests to verify failure**

Run: `stack test fisher-cli --ta '-m "Search|Runs"'`
Expected: FAIL to compile / FAIL assertions.

- [ ] **Step 3: Implement CLI flags, persistence, and `runs show --tasks`**

- In `Fisher.Cli.Search`: add dial & structured-board fields + explicit-flag booleans (`raOnePerGoalGiven`, `raMaxDepthGiven`, `raMaxSplitsGiven`, `raSlotsGiven`) to `RunArgs`; wire `resolveDials` into `GraphConfig` and `SearchConfig`; write `tasks.json` via `writeTaskSnapshot` and emit `"task_snapshot"` via `searchLogged` on real `--graph` runs.
- In `Fisher.Cli.Runs`: extend `RShow Text Bool Bool Bool` (`id`, `--drift`, `--no-embed`, `--tasks`), load `TaskSnapshot` from `"task_snapshot"` event or `raw_dir/tasks.json`, and format clean summary lines. Update any existing `RShow` constructors in `fisher-cli/test`.

- [ ] **Step 4: Run full offline regression gate**

Run:
- `stack test fisher-core fisher-llm fisher-swarm fisher-cli`
- `stack test fisher-search --ta '--skip "GraphLive" --skip "kills the whole process group"'`
- `zsh tools/test/typecheck-negative.sh`
Expected: 0 failures across all suites, 10/10 negative compile checks rejected, 0 new `-Wall -Wcompat` warnings, zero golden regressions.

- [ ] **Step 5: Commit**

```bash
git add fisher-cli/src/Fisher/Cli/Search.hs fisher-cli/src/Fisher/Cli/Runs.hs fisher-cli/test/Fisher/Cli/SearchSpec.hs fisher-cli/test/Fisher/Cli/RunsSpec.hs
git commit -m "CLI: add search behavior dials, --structured-board, tasks.json persistence, and runs show --tasks"
```
