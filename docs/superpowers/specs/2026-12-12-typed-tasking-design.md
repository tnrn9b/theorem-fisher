# Phase 1: Typed Tasking Scope (Idea/Work DAGs, Runtime-Only Result Tables, Event-Driven Waits, Guardrails, and Behavior Dials)

Date: 12 Dec 2026. Status: draft (for Tom's review). Size: Project (full design).

This spec covers **Phase 1** of the Fisher improvement roadmap: building a typed, race-free, role-enforced **Tasking** substrate (`Fisher.Task.*`) on top of Phase 0's 8-role compile-time taxonomy (`CanTask`, `CanProposeIdea`) and ATC drift contracts, and bridging `fisher search --graph` and `fisher runs` onto it without breaking any existing `GraphRun`, `Tape`, `Whiteboard`, `report.json`, or `fisher-swarm` goldens.

---

## 1. Intent and Why

Multi-agent orchestration fails in predictable structural ways when coordination relies on prose prompts and ad-hoc mutable state (Agent Harness Design Lessons §1.1–1.5):
1. **Context pollution & scope drift** when ephemeral single-hypothesis agents (`Worker`) are reused for unrelated tasks instead of being cleanly separated from reusable domain specialists (`Helper`, `Retriever`, `Summarizer`).
2. **DAG wiring and cancellation race conditions** when downstream tasks are delegated before `blocked_by` edges exist, or when cancelling an `in_progress` task transiently unblocks dependents before its replacement is wired.
3. **Transcription errors & hallucinated numbers** when agents pass measurements through prose messages or truncated 2,000-character whiteboards instead of reading runtime-populated structured result tables.
4. **Polling loops & counter-productive nudging** when coordinators poll on fixed sleeps, guess sequence IDs, or send follow-up messages to actively generating agents.
5. **Premature exits & prompt forks** when agents yield with unfinished tasks or unverified goals, or when behavior tuning requires editing system prompts instead of flipping orthogonal runtime dials.

Phase 0 established the 8-role taxonomy (`Worker`, `Planner`, `Verifier`, `Judge`, `Coordinator`, `Helper`, `Retriever`, `Summarizer`), sealed `CanTask` / `CanProposeIdea`, and the 4-term ATC drift metric. Phase 1 turns those role boundaries into an executable, verifiable Tasking subsystem in `fisher-core` and `fisher-search`.

---

## 2. Goals, Non-Goals, and Anti-Goals

### Goals
- Implement pure typed Task DAG invariants in `fisher-core` (`Fisher.Task.Types`, `Fisher.Task.Dag`):
  - Separate `IdeaTask` (1:1 auto-spawned ephemeral `Worker`; may only depend on other `IdeaTask`s; terminal agents refuse new tasks and allow Q&A only; follow-ups spawn as child `IdeaTask`s) from `WorkTask` (explicitly created reusable `Helper`/`Retriever`/`Summarizer`; arbitrary DAG dependencies; `max_hops=0` history + queue check before reuse).
  - Race-free `createTaskBatch` (hold downstream tasks to coordinator `"self"` -> assign IDs -> wire `blocked_by` atomically -> delegate), race-free `replaceActiveTask` (wire replacement `blocking_to` pointers to all downstream dependents *before* cancelling stale task), refusal of raw `cancelTask` on active tasks with live dependents, and preservation of `blocked_by` edges past completion for causal replay lineage.
  - Visual `TaskGroup` metadata strictly decoupled from `blocked_by` execution order, with an optional summary `WorkTask` per group.
  - Compile-time gating via Phase 0's sealed `CanTask` (`'Coordinator`) and `CanProposeIdea` (`'Coordinator`, `'Planner`, `'Worker`).
- Implement shared structured result tables with **runtime-only provenance** (`Fisher.Task.Table.Internal`, `Fisher.Task.Table`): upfront `TableSchema` (`row_id = task_id`), sealed `RuntimeStamp` constructor so LLM tool args cannot forge measured values, typed cell validation, and compact `PromptPart` table rendering.
- Implement deterministic **turn-exit guardrails** (`Fisher.Task.Guardrail`) with a mandatory-reason turn-scoped escape hatch (`SkipReason`) while keeping top-level kernel goal verification strictly non-skippable, plus **orthogonal behavior dials** (`Fisher.Task.Dials`: `curiosity`, `parallelism`, `independence` at `low | medium | high`).
- Implement **event-driven interruptible waiting** (`Fisher.Task.Wait` in `fisher-search`): `WaitExec` / `WaitTasks` (`WaitAny` | `WaitAll`) / `WaitAgent` (`since_seq` / `latest_seq` monotonic sequence tracking), immediate wakeup on incoming user/peer messages, anti-nudging state machine (`Running` vs. `PausedByUser`/`PendingConfirmation` vs. `IdleWithoutReply`), and both real STM and deterministic virtual-time simulator interpreters.
- Build a runtime `TaskEngine` (`Fisher.Task.Engine`) and non-breaking `GraphRun` bridge (`Fisher.Task.GraphBridge`) so `fisher search --graph` populates a live `TaskDag` + `"proof_results"` `ResultTable` (saved to `tasks.json` and logged to `runs.db`), exposes `--curiosity`/`--parallelism`/`--independence` and opt-in `--structured-board`, and supports `fisher runs show ID --tasks`.

### Non-Goals (Explicitly Deferred)
- Rewriting `GraphRun.hs`'s inner proof-search loop from scratch (Phase 1 bridges `GraphRun` onto `TaskDag`/`ResultTable` cleanly without breaking existing `GraphRunSpec` / `GraphIdentitySpec`).
- Migrating `fisher-swarm`'s interactive PTY shell manager (`Swarm.hs`, pinned by A2/A3 parity goldens).
- Online gated ATC regeneration inside `AgentM` and live `Loop.hs` repeat-call circuit breaker (Phase 2).
- Deferred MCP tool discovery, strategy-independent `call_id` spill store, and dual-mode retrieval (Phase 3).
- Two-stage grammar-constrained tool calling for small/local models (Phase 4).
- `fisher-ui` Goal Board frontend changes (`ui/src/`).

### Anti-Goals
- Breaking any upstream parity golden (`fisher-agent`, `fisher-tools`, `fisher-mcp`, `fisher-llm`, `fisher-swarm`, `fisher-cli`) or existing `GraphRunSpec` / `WhiteboardSpec` / `ReportSpec` / `TapeSpec` goldens.
- Adding external Hackage packages (`fisher-core` and `fisher-search` already have `containers`, `aeson`, `text`, `stm`, `async`, `vector`).
- Allowing LLM tool arguments to write directly to `ResultTable` without a sealed `RuntimeStamp`.
- Allowing `cancelTask` to transiently unblock downstream dependents of an active task.
- Letting `SkipReason` bypass top-level kernel goal verification.

---

## 3. Constraints

- GHC 9.6.7 / Stack LTS 22.44, `-Wall -Wcompat` clean (zero warnings).
- Zero new external Hackage dependencies (`stm` is already in LTS 22.44 and used by `fisher-llm`/`fisher-swarm`; if `fisher-search/package.yaml` does not yet list `stm`, adding snapshot-included `stm` is permitted).
- `Fisher.Task.Table.Internal` follows the exact sealed-module pattern of `Fisher.Role.Internal` (explicit importer list in module header + negative compile test in `tools/test/typecheck-negative.sh`).
- Default `fisher search --graph` `report.json`, `graph.json`, `Whiteboard`, `GraphEvent`, and `Tape` outputs remain byte-for-byte identical unless opt-in flags (`--structured-board`, dials) are supplied.
- All tests run 100% offline with zero real `threadDelay` sleeps for simulator specs.

---

## 4. Approaches Considered

| Approach | Summary | Trade-offs | Decision |
| :--- | :--- | :--- | :--- |
| **1. Pure Tasking Core (`fisher-core`) + Runtime Engine & Non-Breaking `GraphRun` Bridge (`fisher-search`)** | Pure `TaskDag`, sealed `ResultTable`, `Guardrail`, `Dials` in `fisher-core`; STM + simulator `Wait`, `TaskEngine`, and `GraphBridge` in `fisher-search`; dials + `--structured-board` + `runs show --tasks` in `fisher-cli`. | Zero new Stack packages or Hackage deps; reusable by `fisher-agent` in Phase 2; zero A2/A3/`GraphRun` golden churn. Leaves `GraphRun`'s inner loop intact behind a bridge. | **Picked by Tom** |
| **2. Rewrite `Fisher.Search.Graph` and `GraphRun` Directly** | Replace `Graph.hs`, `GraphRun.hs`, and `Whiteboard.hs` internals with `TaskDag` + `ResultTable` in `fisher-search`. | Single unified graph representation; high blast radius across 1,259 lines of `GraphRun`, `GraphHarness`, `Report`, and `fisher-ui`, and traps `Fisher.Task` inside `fisher-search`. | Rejected |
| **3. New 13th Package (`fisher-task`) + Migrate `fisher-swarm` & `fisher-search`** | Add `fisher-task` to `stack.yaml` and migrate both interactive PTY `Swarm` and `GraphRun`. | Unified interactive + batch DAG; adds release/build ceremony and puts A2/A3 `fisher-swarm`/`fisher-cli` goldens directly at risk. | Rejected |

---

## 5. Detailed Design

### 5.1 Pure Typed Tasking Core (`fisher-core/src/Fisher/Task/Types.hs` & `Fisher/Task/Dag.hs`)

#### Core Data Types (`Fisher.Task.Types`)
```haskell
newtype TaskId  = TaskId  { unTaskId  :: Text } deriving (Eq, Ord, Show)
newtype AgentId = AgentId { unAgentId :: Text } deriving (Eq, Ord, Show)
newtype GroupId = GroupId { unGroupId :: Text } deriving (Eq, Ord, Show)

coordinatorAgentId :: AgentId
coordinatorAgentId = AgentId "self"

data TaskKind = IdeaTask | WorkTask
  deriving (Eq, Ord, Show, Enum, Bounded)

data TaskStatus
  = THeld               -- Created inside batch before blocked_by edges are wired; never runnable
  | TPending            -- Wired and delegated; runnable once all blocked_by are TCompleted
  | TInProgress
  | TCompleted
  | TFailed Text
  | TCancelled Text
  deriving (Eq, Show)

isTerminal :: TaskStatus -> Bool
isTerminal = \case
  TCompleted   -> True
  TFailed _    -> True
  TCancelled _ -> True
  _            -> False

data AgentState
  = AgIdle
  | AgRunning
  | AgPausedByUser
  | AgPendingConfirmation
  | AgIdleWithoutReply
  | AgTerminal          -- Idea agent after its 1:1 IdeaTask ends: Q&A only, refuses new tasks
  deriving (Eq, Show)

data AgentRecord = AgentRecord
  { agId           :: AgentId
  , agRole         :: Role
  , agLifecycle    :: TaskKind    -- IdeaTask (ephemeral 1:1 Worker) | WorkTask (reusable Helper/Retriever/Summarizer)
  , agDomain       :: Text        -- Domain tag checked by max_hops=0 reuse rule
  , agState        :: AgentState
  , agAssigned     :: [TaskId]    -- Currently assigned non-terminal tasks
  , agHistory      :: [TaskId]    -- Completed/failed/cancelled task IDs, newest first
  , agSeq          :: Int         -- Monotonic activity sequence ID (latest_seq), starts at 0
  , agFollowUpSent :: Int         -- Follow-up nudges sent since last reply (reset to 0 on reply/activity)
  } deriving (Eq, Show)

data TaskNode = TaskNode
  { tnId          :: TaskId
  , tnKind        :: TaskKind
  , tnTitle       :: Text
  , tnDescription :: Text
  , tnDomain      :: Text
  , tnGroup       :: Maybe GroupId
  , tnOwner       :: AgentId
  , tnRole        :: Role
  , tnStatus      :: TaskStatus
  , tnBlockedBy   :: Set TaskId   -- Preserved past completion for causal lineage
  , tnParentIdea  :: Maybe TaskId -- For child IdeaTasks proposed as follow-ups
  , tnReplacedBy  :: Maybe TaskId -- Set when replaced via replaceActiveTask
  , tnCreatedAt   :: Double
  , tnUpdatedAt   :: Double
  , tnSummary     :: Maybe Text   -- Compact runtime-recorded outcome summary
  } deriving (Eq, Show)

data TaskGroup = TaskGroup
  { tgId          :: GroupId
  , tgLabel       :: Text         -- Visual grouping label only; never affects execution order
  , tgMembers     :: [TaskId]
  , tgSummaryTask :: Maybe TaskId -- Optional WorkTask summarizing the group for downstream stages
  } deriving (Eq, Show)

data TaskDag = TaskDag
  { tdTasks     :: Map TaskId TaskNode
  , tdAgents    :: Map AgentId AgentRecord
  , tdGroups    :: Map GroupId TaskGroup
  , tdNextTask  :: Int            -- starts at 1 ("T-1", "T-2", ...)
  , tdNextAgent :: Int            -- starts at 1
  , tdNextGroup :: Int            -- starts at 1 ("G-1", ...)
  } deriving (Eq, Show)
```

- `emptyDag :: TaskDag` initializes with `coordinatorAgentId` (`AgentRecord (AgentId "self") Coordinator WorkTask "coordination" AgIdle [] [] 0 0`).
- All types derive or implement `ToJSON`/`FromJSON` (using `roleName`/`parseRoleName` inline — zero orphan `Role` instances).

#### Typed Errors & Reuse Checks (`Fisher.Task.Dag`)
```haskell
data ReuseRejection
  = ReuseUnknownAgent AgentId
  | ReuseIdeaAgent AgentId             -- Idea agents are ephemeral 1:1; Q&A only once terminal
  | ReuseAgentBusy AgentId AgentState [TaskId]
  | ReuseDomainMismatch AgentId Text Text  -- expected domain, agent/history domain
  deriving (Eq, Show)

data TaskError
  = ErrUnknownTask TaskId
  | ErrUnknownAgent AgentId
  | ErrUnknownGroup GroupId
  | ErrDuplicateTempKey Text
  | ErrUnknownTempKey Text
  | ErrInvalidWorkRole Role            -- createWorkAgent only accepts Helper | Retriever | Summarizer
  | ErrInvalidIdeaAssign               -- IdeaTask requires AssignAutoIdea
  | ErrInvalidWorkAssign               -- WorkTask cannot use AssignAutoIdea
  | ErrIdeaBlockedByWork TaskId TaskId -- IdeaTask may depend only on other IdeaTasks
  | ErrCycleDetected [TaskId]
  | ErrParentNotIdea TaskId
  | ErrTaskAlreadyTerminal TaskId
  | ErrTaskNotRunnable TaskId TaskStatus
  | ErrCancelWouldUnblockDependents TaskId [TaskId]
  | ErrSummaryMustBeWorkTask TaskId
  | ErrReuseRejected ReuseRejection
  deriving (Eq, Show)
```

#### Role-Gated DAG Primitives (`Fisher.Task.Dag`)
All mutators are pure (`TaskDag -> Either TaskError ...`) and enforce Phase 0's sealed role capabilities at compile time:

1. **`createWorkAgent :: CanTask r => Proxy r -> Role -> Text -> TaskDag -> Either TaskError (AgentId, TaskDag)`**
   - Accepts only `Helper`, `Retriever`, or `Summarizer` (else `ErrInvalidWorkRole`); assigns `"<roleName>-<n>"`, sets `agLifecycle = WorkTask`, `agDomain = domain`, `agState = AgIdle`.
2. **`checkWorkerReuse :: TaskDag -> AgentId -> Text -> Either ReuseRejection ()`**
   - Implements PDF 1 §1.1's `max_hops=0` reuse rule:
     - Rejects unknown agents (`ReuseUnknownAgent`) and any `agLifecycle == IdeaTask` or `agState == AgTerminal` (`ReuseIdeaAgent`).
     - Rejects if `agState` is `AgRunning`, `AgPausedByUser`, or `AgPendingConfirmation`, or if `not (null (agAssigned ag))` (`ReuseAgentBusy`).
     - Checks immediate recent task history (`max_hops=0`: direct `agHistory` tasks): rejects if `agDomain ag /= domain` or (when `agHistory ag` is non-empty) the most recent historical task has `tnDomain /= domain` (`ReuseDomainMismatch`).
3. **`createTaskBatch :: CanTask r => Proxy r -> Double -> [BatchSpec] -> TaskDag -> Either TaskError ([TaskId], TaskDag)`**
   - `data TargetAssign = AssignAutoIdea | AssignAgent AgentId | AssignSelf`
   - `data BatchSpec = BatchSpec { bsTempKey :: Text, bsKind :: TaskKind, bsTitle :: Text, bsDescription :: Text, bsDomain :: Text, bsGroup :: Maybe GroupId, bsTarget :: TargetAssign, bsBlockedByExisting :: [TaskId], bsBlockedByBatch :: [Text], bsParentIdea :: Maybe TaskId }`
   - **Atomic 3-stage construction (PDF 1 §1.3 #1):**
     - *Stage 1 (Validate & allocate held):* Verify unique non-empty `bsTempKey`s, valid `bsGroup`s, valid existing `bsBlockedByExisting` IDs (explicitly **allowing** already-`TCompleted` tasks to preserve causal lineage!), valid `bsBlockedByBatch` keys, `IdeaTask` uses `AssignAutoIdea` and depends only on `IdeaTask`s, `WorkTask` uses `AssignAgent` or `AssignSelf`, and no cycles exist across the combined edge set (`ErrCycleDetected`). Materialize all new tasks initially as `THeld` owned by `coordinatorAgentId` (`"self"`).
     - *Stage 2 (Wire edges):* Populate `tnBlockedBy` for every new task atomically while still `THeld`.
     - *Stage 3 (Delegate & release):* For each `IdeaTask`, auto-spawn a fresh 1:1 `Worker` (`"worker-" <> unTaskId tid`, `agLifecycle = IdeaTask`); for each `WorkTask` targeting `AssignAgent aid`, validate `checkWorkerReuse` (rejecting the entire batch atomically if reuse fails, with zero partial mutation; two tasks in the same batch targeting the same reusable agent fail because the first puts it in `agAssigned`!); move all tasks from `THeld` to `TPending` and attach to target agents' `agAssigned` (and optional `TaskGroup.tgMembers`).
4. **`proposeChildIdea :: CanProposeIdea r => Proxy r -> Double -> TaskId -> Text -> Text -> TaskDag -> Either TaskError (TaskId, TaskDag)`**
   - Allows `Coordinator`, `Planner`, or `Worker` to propose a follow-up hypothesis as a child `IdeaTask` (auto-spawning a fresh 1:1 `Worker` with `tnParentIdea = Just parentId`, `tnBlockedBy = Set.empty`, inheriting `parent`'s `tnDomain`). Rejects if `parentId` does not exist or is not an `IdeaTask` (`ErrParentNotIdea`).
5. **`replaceActiveTask :: CanTask r => Proxy r -> Double -> TaskId -> ReplaceSpec -> TaskDag -> Either TaskError (TaskId, TaskDag)`**
   - `data ReplaceSpec = ReplaceSpec { rsTitle :: Maybe Text, rsDescription :: Maybe Text, rsTarget :: TargetAssign, rsReason :: Text }`
   - **Race-free replacement (PDF 1 §1.3 #2):**
     - Rejects if `staleId` is terminal (`ErrTaskAlreadyTerminal`).
     - Finds all non-terminal downstream tasks $D = \{d \mid \text{staleId} \in \text{tnBlockedBy } d\}$.
     - Creates replacement task `newId` (same `tnKind`, same `tnDomain`, inheriting `staleId`'s `tnBlockedBy` and `tnGroup`; auto-spawning a fresh 1:1 `Worker` for `IdeaTask` or checking `checkWorkerReuse` for `WorkTask`).
     - **First** adds `newId` into `tnBlockedBy` of every $d \in D$ (`blocking_to` wired before cancellation!), **then** removes `staleId` from active `tnBlockedBy` of $d \in D$, sets `staleId` to `TCancelled ("replaced by " <> unTaskId newId)` with `tnReplacedBy = Just newId`, transitions an `IdeaTask`'s stale `Worker` to `AgTerminal`, and removes `staleId` from its owner's `agAssigned` (pushing onto `agHistory`). At no intermediate point is any dependent $d \in D$ unblocked.
6. **`cancelTask :: CanTask r => Proxy r -> Double -> TaskId -> Text -> TaskDag -> Either TaskError TaskDag`**
   - If `tnStatus` is `TInProgress` or `TPending` and any non-terminal task $d$ has `tid `Set.member` tnBlockedBy d`, refuses with `ErrCancelWouldUnblockDependents tid deps` (enforcing use of `replaceActiveTask`!). Otherwise marks `TCancelled reason`, transitions 1:1 `IdeaTask` worker to `AgTerminal`, updates `agAssigned`/`agHistory`.
7. **Lifecycle transitions & queries:**
   - `isUnblocked :: TaskDag -> TaskId -> Bool` (`tnStatus == TPending && all (\b -> tnStatus b == TCompleted) (tnBlockedBy t)`).
   - `readyTasks :: TaskDag -> [TaskId]` (sorted by `TaskId` for determinism).
   - `startTask :: CanTask r => Proxy r -> Double -> TaskId -> TaskDag -> Either TaskError TaskDag` (requires `isUnblocked`, sets `TInProgress`, sets owner `agState = AgRunning`, increments `agSeq`).
   - `completeTask :: CanTask r => Proxy r -> Double -> TaskId -> Maybe Text -> TaskDag -> Either TaskError TaskDag` (sets `TCompleted`, `tnSummary`, removes from `agAssigned`, prepends to `agHistory`, sets 1:1 `IdeaTask` worker to `AgTerminal` and `WorkTask` agent to `AgIdle` if queue empty, increments `agSeq`, resets `agFollowUpSent = 0`).
   - `failTask :: CanTask r => Proxy r -> Double -> TaskId -> Text -> TaskDag -> Either TaskError TaskDag` (same lifecycle cleanup, sets `TFailed reason`).
   - `createTaskGroup :: CanTask r => Proxy r -> Text -> [TaskId] -> Maybe TaskId -> TaskDag -> Either TaskError (GroupId, TaskDag)` (validates members exist and optional summary task has `tnKind == WorkTask`).
   - `causalLineage :: TaskDag -> TaskId -> [TaskId]` (deterministic BFS upstream through `tnBlockedBy` and any `tnReplacedBy` predecessor links, including already-`TCompleted` tasks, returning unique ancestor IDs closest-first).

---

### 5.2 Shared Structured Result Tables with Runtime-Only Provenance (`Fisher.Task.Table.Internal` & `Fisher.Task.Table`)

#### Sealed Provenance (`fisher-core/src/Fisher/Task/Table/Internal.hs`)
Mirrors `Fisher.Role.Internal`:
- Defines `newtype RuntimeStamp = RuntimeStamp { stampSource :: Text } deriving (Eq, Show)` and `mkRuntimeStamp :: Text -> RuntimeStamp`.
- Module header lists every permitted importer (`Fisher.Task.Table`, `Fisher.Task.Engine`, `Fisher.Task.GraphBridge`, and tests). Nothing re-exports `RuntimeStamp(..)` or `mkRuntimeStamp`.
- Negative compile check (`tools/test/negative/ForgedRuntimeStamp.hs`) proves code importing `Fisher.Task.Table` cannot construct `RuntimeStamp`.

#### Table Operations (`fisher-core/src/Fisher/Task/Table.hs`)
```haskell
data ColType = ColText | ColInt | ColDouble | ColBool | ColJson
  deriving (Eq, Ord, Show, Enum, Bounded)

data CellVal
  = VText Text
  | VInt Int
  | VDouble Double
  | VBool Bool
  | VJson Value
  | VNull
  deriving (Eq, Show)

data TableSchema = TableSchema
  { tsName     :: Text
  , tsColumns  :: [(Text, ColType)]  -- ordered column definitions
  , tsProtocol :: Text               -- evaluation/reporting protocol description
  } deriving (Eq, Show)

data TableRow = TableRow
  { trRowId     :: TaskId            -- row_id == task_id (collision-free)
  , trCells     :: Map Text CellVal
  , trUpdatedAt :: Double
  , trSource    :: Text              -- copied from RuntimeStamp
  } deriving (Eq, Show)

data ResultTable = ResultTable
  { rtSchema :: TableSchema
  , rtRows   :: Map TaskId TableRow
  } deriving (Eq, Show)

data TableError
  = ErrEmptyTableName
  | ErrDuplicateColumn Text
  | ErrEmptyColumnName
  | ErrUnknownColumn Text
  | ErrTypeMismatch Text ColType CellVal
  | ErrNonFiniteDouble Text Double
  deriving (Eq, Show)
```

- `defineTable :: CanTask r => Proxy r -> TableSchema -> Either TableError ResultTable`
- `recordRuntimeRow :: RuntimeStamp -> Double -> TaskId -> Map Text CellVal -> ResultTable -> Either TableError ResultTable`:
  - Validates every key in `cells` exists in `tsColumns`, matches its `ColType` (`VNull` allowed for any column; `VDouble` rejects `isNaN`/`isInfinite`), merges/upserts row keyed by `TaskId`, stamps `trSource = stampSource stamp`.
- `citeRow :: Text -> TaskId -> Text` (`"table:" <> name <> "#" <> unTaskId tid`).
- `renderTablePrompt :: Int -> ResultTable -> PromptPart`:
  - Renders a compact markdown table (`# Table: <name>\n| row_id | col1 | ... |`) wrapped in `Fisher.Role.static` (headers/framing) and `Fisher.Role.tool` (runtime cell values), capped at `maxChars` by keeping the header + newest/errored rows first and appending `... (N rows omitted)` when over budget.
- `ToJSON`/`FromJSON` instances for `ColType`, `CellVal`, `TableSchema`, `TableRow`, `ResultTable`.

---

### 5.3 Turn-Exit Guardrails and Orthogonal Behavior Dials (`Fisher.Task.Guardrail` & `Fisher.Task.Dials`)

#### Turn-Exit Guardrails (`fisher-core/src/Fisher/Task/Guardrail.hs`)
```haskell
data GuardrailCheck
  = GrUnfinishedAssigned [TaskId]
  | GrEmptyOrErroredCells Text [(TaskId, Text)]   -- table name, (row_id, column)
  | GrNoLiveWorkForUnmetGoal
  | GrKernelGoalUnverified [Text]                 -- non-skippable!
  deriving (Eq, Show)

data GuardrailConfig = GuardrailConfig
  { gcRequiredCols        :: Map Text [Text]      -- table name -> required non-null, non-error columns for TCompleted rows
  , gcGoalMet             :: Bool
  , gcTargetGoals         :: Set Text
  , gcKernelVerifiedGoals :: Set Text
  , gcStrict              :: Bool                 -- wired from DialEffects.deGuardrailStrict (default True)
  } deriving (Eq, Show)

newtype SkipReason = SkipReason { srText :: Text } deriving (Eq, Show)
mkSkipReason :: Text -> Either Text SkipReason    -- requires T.length (T.strip t) >= 8

data GuardrailVerdict
  = GuardrailPass
  | GuardrailSkipped { gvSkipped :: [GuardrailCheck], gvReason :: SkipReason }
  | GuardrailBlocked { gvBlocking :: [GuardrailCheck], gvNonSkippable :: [GuardrailCheck] }
  deriving (Eq, Show)
```

- `evaluateExitGuardrails :: GuardrailConfig -> AgentId -> TaskDag -> [ResultTable] -> Maybe SkipReason -> GuardrailVerdict`:
  - **Skippable checks:**
    1. `GrUnfinishedAssigned`: non-terminal tasks in `tdTasks` whose `tnOwner == agentId`.
    2. `GrEmptyOrErroredCells`: for each table matching `gcRequiredCols`, any row whose `trRowId` is `TCompleted` in `tdTasks` where a required column is missing, `VNull`, `VText ""`, or starts with `"error:"` (case-insensitive).
    3. `GrNoLiveWorkForUnmetGoal`: when `not gcGoalMet`, no task in `tdTasks` is `TInProgress` or `isUnblocked`, and no agent in `tdAgents` has `agState == AgRunning`.
  - **Non-skippable check:**
    4. `GrKernelGoalUnverified`: when `gcGoalMet` is `True` and `Set.difference gcTargetGoals gcKernelVerifiedGoals` is non-empty, returns `GuardrailBlocked` with `gvNonSkippable = [GrKernelGoalUnverified missing]` **even when `Just SkipReason` is supplied** (and regardless of `gcStrict`).
  - **Strictness (`gcStrict`):** *(design call)* When `gvNonSkippable` is empty and `skippable` is non-empty:
    - If `Just r` is given -> `GuardrailSkipped skippable r`.
    - Else if `gcStrict` is `True` (`--independence low | medium`) -> `GuardrailBlocked skippable []`.
    - Else (`gcStrict == False`, `--independence high`) -> only `GrUnfinishedAssigned` still blocks; soft checks (`GrEmptyOrErroredCells`, `GrNoLiveWorkForUnmetGoal`) do not block yield (`GuardrailPass` if no `GrUnfinishedAssigned`).

#### Orthogonal Behavior Dials (`fisher-core/src/Fisher/Task/Dials.hs`)
```haskell
data DialLevel = DialLow | DialMedium | DialHigh
  deriving (Eq, Ord, Show, Enum, Bounded)

renderDial :: DialLevel -> Text        -- "low" | "medium" | "high"
parseDial  :: Text -> Either Text DialLevel

data BehaviorDials = BehaviorDials
  { bdCuriosity    :: DialLevel
  , bdParallelism  :: DialLevel
  , bdIndependence :: DialLevel
  } deriving (Eq, Show)

defaultDials :: BehaviorDials
defaultDials = BehaviorDials DialMedium DialMedium DialMedium

data DialEffects = DialEffects
  { deMaxDepth              :: Int
  , deMaxSplits             :: Int
  , deSlots                 :: Int
  , deParallelPerGoal       :: Bool
  , deGuardrailStrict       :: Bool          -- wired into GuardrailConfig.gcStrict in Phase 1
  , deAtcGateTau            :: Maybe Double  -- 0.20 | 0.35 | 0.50 (Phase 2 ATC gate metadata)
  , deEscalateAfterFailures :: Int           -- 1 | 2 | 3 (Phase 2 Coordinator escalation metadata; does not alter GraphRun's existing tier loop in Phase 1)
  } deriving (Eq, Show)
```

Exact mapping (`resolveDials :: BehaviorDials -> DialEffects`):
- `curiosity`: `Low -> (depth=1, splits=1)`, `Medium -> (depth=3, splits=2)`, `High -> (depth=5, splits=4)`.
- `parallelism`: `Low -> (slots=1, parallelPerGoal=False)`, `Medium -> (slots=4, parallelPerGoal=True)`, `High -> (slots=8, parallelPerGoal=True)`.
- `independence`: `Low -> (strict=True, tau=Just 0.20, escalateAfter=1)`, `Medium -> (strict=True, tau=Just 0.35, escalateAfter=2)`, `High -> (strict=False, tau=Just 0.50, escalateAfter=3)`.

Notice `defaultDials` (`Medium`, `Medium`, `Medium`) resolves to `depth=3, splits=2, slots=4` — matching `defaultGraphConfig` verbatim! *(Design call)* `deGuardrailStrict` wires into `GuardrailConfig.gcStrict` in Phase 1, while `deAtcGateTau` and `deEscalateAfterFailures` are persisted in `TaskSnapshot.tsDials` for Phase 2 without altering `GraphRun`/`Controller`'s existing tier-escalation loops in Phase 1. Explicit CLI overrides (`--max-depth`, `--max-splits`, `--parallel`, `--one-per-goal`) always take precedence over dial-derived defaults.

---

### 5.4 Event-Driven Waiting, Sequence Tracking, and Anti-Nudging (`fisher-search/src/Fisher/Task/Wait.hs`)

```haskell
data ReturnWhen = WaitAny | WaitAll deriving (Eq, Show)

data WaitTarget
  = WaitExec Text                  -- execution_id
  | WaitTasks [TaskId] ReturnWhen  -- any or all terminal
  | WaitAgent AgentId Int          -- peer agent + since_seq
  deriving (Eq, Show)

data IncomingMsg = IncomingMsg
  { imFrom :: Text
  , imBody :: Text
  , imSeq  :: Int
  } deriving (Eq, Show)

data WakeReason
  = WakeExecDone Text
  | WakeTasksReady [TaskId]        -- terminal task IDs satisfying WaitAny / WaitAll
  | WakeAgentActivity AgentId Int  -- returns latest_seq so caller never guesses next since_seq
  | WakeMessage IncomingMsg        -- interruptible early wakeup on user/peer message
  | WakeTimeout
  | WakeRejected Text              -- e.g., negative since_seq or empty task list
  deriving (Eq, Show)

data NudgeDecision
  = AllowFollowUp
  | BlockNudgeRunning
  | EscalateToUser AgentState      -- AgPausedByUser | AgPendingConfirmation
  | BlockNudgeLimitReached         -- AgIdleWithoutReply with agFollowUpSent >= 1, or AgTerminal
  deriving (Eq, Show)
```

- **Anti-nudging (`checkNudge :: AgentRecord -> NudgeDecision`):**
  - `AgRunning` -> `BlockNudgeRunning`
  - `AgPausedByUser` / `AgPendingConfirmation` -> `EscalateToUser st`
  - `AgIdleWithoutReply` -> `AllowFollowUp` iff `agFollowUpSent ag == 0`, else `BlockNudgeLimitReached`
  - `AgIdle` -> `AllowFollowUp`
  - `AgTerminal` -> `BlockNudgeLimitReached`
- **Real STM WaitHub (`WaitHub`, using `Control.Concurrent.STM` + `registerDelay`):**
  - `newWaitHub :: IO WaitHub`
  - `notifyExecDone :: WaitHub -> Text -> IO ()`
  - `notifyTaskTerminal :: WaitHub -> TaskId -> IO ()`
  - `notifyAgentActivity :: WaitHub -> AgentId -> IO Int` (increments monotonic `latest_seq` and returns it)
  - `pushIncomingMsg :: WaitHub -> Text -> Text -> IO IncomingMsg` (enqueues message; wakes any active `waitOn` immediately!)
  - `waitOn :: WaitHub -> Double -> WaitTarget -> IO WakeReason`:
    - Validates `sinceSeq >= 0` for `WaitAgent` and non-empty `tids` for `WaitTasks` (returning `WakeRejected` immediately on invalid input).
    - Single atomic STM transaction checking in priority order: (1) any queued `IncomingMsg` -> `WakeMessage` (interruptible!); (2) target satisfied (`WaitExec` done, `WaitTasks` satisfies `WaitAny`/`WaitAll`, `WaitAgent` has `latest_seq > since_seq` returning `WakeAgentActivity aid latest_seq`); (3) timeout `TVar Bool` from `registerDelay` -> `WakeTimeout`; else `retry`.
  - `waitNextAgent :: WaitHub -> TVar (Map AgentId Int) -> AgentId -> Double -> IO WakeReason`: convenience wrapper tracking the caller's `latest_seq` cursor automatically so callers never guess `since_seq`.
- **Deterministic Virtual-Time Simulator (`SimWait`):**
  - `data SimEvent = SimExecDone Double Text | SimTaskTerminal Double TaskId | SimAgentActivity Double AgentId | SimMessage Double Text Text`
  - `simWait :: Double -> [SimEvent] -> Double -> WaitTarget -> (Double, WakeReason, [SimEvent])` (pure virtual-time step from `now` up to `now + timeoutSecs`, matching `WaitHub` priority order and returning new virtual clock, `WakeReason`, and remaining unconsumed events — zero sleeps, 100% deterministic!).

---

### 5.5 Runtime Engine, Non-Breaking `GraphRun` Bridge, and CLI Surface

#### Runtime Engine (`fisher-search/src/Fisher/Task/Engine.hs`)
- `TaskEngine` wraps `TVar (TaskDag, Map Text ResultTable, [TaskEvent])`, `WaitHub`, `BehaviorDials`, and a `RuntimeStamp` minted once inside `newTaskEngine` (plus an optional `teLogEvent :: Text -> Value -> IO ()` callback for `runs.db`).
- Exposes atomic STM-serialized coordinator operations (`teCreateWorkAgent`, `teCreateBatch`, `teProposeIdea`, `teReplaceActive`, `teCancelTask`, `teStartTask`, `teCompleteTask`, `teFailTask`, `teDefineTable`, `teRecordRuntimeRow`, `teCheckExitGuardrails`, `teCheckNudge`, `teWait`, `teSnapshot`) that update `TaskDag`/`ResultTable` AND fire the corresponding `WaitHub` notifications (`notifyTaskTerminal`, `notifyAgentActivity`) in lockstep so waiters never miss a transition.
- `TaskSnapshot { tsDag :: TaskDag, tsTables :: Map Text ResultTable, tsDials :: BehaviorDials }` with `ToJSON`/`FromJSON`, saved atomically via `Fisher.Atomic` as `tasks.json`.

#### Non-Breaking `GraphRun` Bridge (`fisher-search/src/Fisher/Task/GraphBridge.hs`)
- **Integration boundary** *(design call — zero churn to `GraphEnv`/`GraphReport`/`GraphHarness`)*:
  - `TaskEngine` (`Fisher.Task.Engine`) is built and fully unit/concurrency tested as the standalone coordinator runtime for Phase 1+ / Phase 2.
  - Inside `GraphRun`, we add **only** `gcStructuredBoard :: Bool` (default `False`) to `GraphConfig`, leaving `GraphEnv`, `GraphReport`, `GraphHarness`, `GraphLiveSpec`, and `runs.db`'s live event stream completely untouched (no noisy per-tick `"task_event"` rows displacing `fisher runs show`'s first-20-events view).
  - When `gcStructuredBoard = True`, `GraphRun` projects the current `Graph` into the `"proof_results"` `ResultTable` via `projectGraphTable` and appends `renderTablePrompt 2000 tbl` to worker/planner briefs alongside the whiteboard. When `False` (default), `Whiteboard`, `GraphEvent`, `report.json`, `graph.json`, and `Tape` are 100% byte-for-byte unchanged.
  - At the end of a real `fisher search --graph` run (not `--replay`), `Fisher.Cli.Search.graphMain` calls `projectGraphTasks` on the finished `GraphReport` to write `tasks.json` in the run directory and emit one `"task_snapshot"` event to `runs.db`.
- **Pure projection & split/re-split semantics (`projectGraphTasks`, `projectGraphTable`)** *(design call — strict 1:1 `Node <-> IdeaTask`)*:
  - `projectGraphTasks :: BehaviorDials -> Graph -> [AttemptRecord] -> Map Role Double -> TaskSnapshot`:
    - Defines the `"proof_results"` `ResultTable` upfront (`goal: text`, `kind: text`, `status: text`, `attempts: int`, `dollars: double`, `blocked_by: text`, `note: text`, `protocol: "Kernel-verified Lean 4 lemma graph results"`).
    - Maps each `Graph.Node` **1:1** to an `IdeaTask` (so `row_id = task_id` stays strictly 1:1 with `NodeId`, e.g., `TaskId ("N-" <> tshow nid)`), preserving node status (`NOpen -> TPending`, `NProved -> TCompleted`, `NFailed why -> TFailed why`).
    - **Splits & failed re-splits:** A parent `Node`'s `tnBlockedBy` contains ONLY the lemma `IdeaTask`s of its active or succeeded split (`SAccepted` or `SDone`, preserved past completion for causal lineage). Failed splits (`SFailed`) are **not** left in the parent's `tnBlockedBy` (preventing a later-proved parent from appearing blocked by a `TFailed` task!), while their failed lemmas still remain in `tdTasks` (`TFailed`) and get their own visual `TaskGroup` (`"split-" <> show sid <> "-" <> parentName <> " (failed)"`). Accepted/done splits each get a `TaskGroup` (`"split-" <> show sid <> "-" <> parentName`) with a summary `WorkTask` (`Summarizer`).
    - Records every node's kernel-checked status, attempt count, spend, and failure note via a `RuntimeStamp` (`"graph-runtime"`) minted inside `GraphBridge` into `"proof_results"`.
- **CLI flags, validation & precedence (`fisher-cli/src/Fisher/Cli/Search.hs`, `Runs.hs`)** *(design call)*:
  - `fisher search` gains `--curiosity low|medium|high`, `--parallelism low|medium|high`, `--independence low|medium|high`, and `--structured-board`.
  - Track explicit override booleans on `RunArgs` (`raOnePerGoalGiven`, `raMaxDepthGiven`, `raMaxSplitsGiven`, `raSlotsGiven`, `raCuriosity`, `raParallelism`, `raIndependence`, `raStructuredBoard`):
    - `--graph` accepts `--parallelism low` (setting `gcSlots = 1` and ignoring `deParallelPerGoal`; `checkGraph` refuses only an *explicit* `--one-per-goal` flag!).
    - In flat search (without `--graph`), `--structured-board` fails with `"--structured-board needs --graph"` and `--curiosity` fails with `"--curiosity needs --graph"` (preserving `SearchSpec.hs:266`'s exact `"--max-depth, --max-splits and --cap-usd need --graph"` assertion!).
    - In flat search, explicit `--one-per-goal` overrides `--parallelism medium|high`, and explicit `--parallel N` overrides `deSlots`.
    - In `--graph`, explicit `--max-depth`, `--max-splits`, and `--parallel` override dial-derived defaults.
  - `fisher runs show ID --tasks`: loads `TaskSnapshot` from the run's `"task_snapshot"` event in `runs.db` (falling back to `raw_dir/tasks.json` if present) and prints a compact view of `BehaviorDials`, `TaskGroup`s, `TaskDag` nodes (`id`, `kind`, `role`, `status`, `blocked_by`, `title`), and `ResultTable` rows.

---

## 6. Testing Strategy

1. **`fisher-core` (`Task.DagSpec`, `Task.TableSpec`, `Task.GuardrailSpec`, `Task.DialsSpec`):**
   - `IdeaTask` cannot depend on `WorkTask`; terminal `IdeaTask` worker transitions to `AgTerminal` and refuses reassignment; `proposeChildIdea` spawns a fresh child `IdeaTask` + `Worker`.
   - `checkWorkerReuse`: rejects busy/running/paused/domain-mismatched agents; allows idle domain-matched `Helper`/`Retriever`/`Summarizer`.
   - `createTaskBatch`: atomic rollback on reuse failure or cycle; downstream tasks never runnable before `blocked_by` edges exist; `blocked_by` targeting already-`TCompleted` tasks succeeds and persists in `causalLineage`.
   - `replaceActiveTask`: downstream dependent remains blocked across replacement; `cancelTask` on active task with live dependents fails with `ErrCancelWouldUnblockDependents`.
   - `ResultTable`: schema validation, type mismatch & `NaN` rejection, `row_id = task_id` upsert, compact `renderTablePrompt` truncation, JSON round-trip.
   - `Guardrail`: all 3 skippable checks pass/block/skip with valid `SkipReason` (`>= 8` chars); `GrKernelGoalUnverified` NEVER skips even with `Just SkipReason`.
   - `Dials`: `defaultDials` matches `defaultGraphConfig` (`depth=3, splits=2, slots=4`); `parseDial`/`renderDial` round-trip.
2. **Negative compile checks (`tools/test/typecheck-negative.sh`):**
   - Add `tools/test/negative/ForgedRuntimeStamp.hs` (cannot construct `RuntimeStamp` from `Fisher.Task.Table`) and `tools/test/negative/WorkerCreateBatch.hs` (`CanTask 'Worker` rejected on `createTaskBatch`), bringing negative compile checks from 8 to 10.
3. **`fisher-search` (`Task.WaitSpec`, `Task.EngineSpec`, `Task.GraphBridgeSpec`, `GraphRunSpec`):**
   - `SimWait` & real STM `WaitHub` parity tests: `WaitAny` vs `WaitAll`, immediate early wakeup on `pushIncomingMsg` during a 60s timeout (completes in `< 50 ms`), monotonic `latest_seq` / `since_seq` waking strictly on new activity, `WakeRejected` on negative `since_seq`, and `checkNudge` across all `AgentState`s.
   - `TaskEngine` concurrency/lockstep test verifying `teCompleteTask` wakes `WaitTasks` immediately and logs `"task_event"`.
   - `GraphBridge` test projecting a multi-level split graph into `IdeaTask`s, `TaskGroup`s, `blocked_by` lineage past completion, and runtime-stamped `"proof_results"` table; `--structured-board` appends table to briefs while default `False` leaves existing `GraphRunSpec`/`WhiteboardSpec`/`ReportSpec` goldens byte-identical.
4. **`fisher-cli` (`SearchSpec`, `RunsSpec`):**
   - CLI parsing & override precedence for `--curiosity`, `--parallelism`, `--independence`, `--structured-board` alongside explicit `--max-depth`/`--max-splits`/`--parallel`.
   - `fisher runs show ID --tasks` rendering from `runs.db` `"task_snapshot"` and `raw_dir/tasks.json`.
5. **Regression gate:** `fisher-core`, `fisher-llm`, `fisher-search` (offline), `fisher-cli`, `fisher-swarm`, and `zsh tools/test/typecheck-negative.sh` (10/10) pass with 0 failures and 0 new `-Wall -Wcompat` warnings.

---

## 7. What's Left to the Builder

- Exact ASCII column formatting for `fisher runs show ID --tasks` and `renderTablePrompt`.
- Exact internal graph cycle-detection algorithm (Kahn's topological sort vs. 3-color DFS) in `Fisher.Task.Dag`.
- Exact JSON key naming inside `"task_event"` / `"task_snapshot"` beyond preserving round-trip `ToJSON`/`FromJSON` for `TaskSnapshot`.
- Internal helper decomposition and test fixture builders.
