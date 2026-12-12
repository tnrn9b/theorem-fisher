# Phase 2 Design: Worker Loop Hygiene & Gated Message-Boundary ATC Enforcement

**Date:** 2026-12-12
**Branch:** `phase2-loop-hygiene-atc`
**Roadmap Reference:** Phase 2 (`fisher-improvement-roadmap.md` §5)
**Builds On:**
- Phase 0 (`docs/superpowers/specs/2026-12-11-role-drift-metrics-design.md`): 8-role `Fisher.Role`, `Fisher.Role.Contract`, `Fisher.Role.Subspace`, `Fisher.LLM.Embed`, `Fisher.Learn.Drift`
- Phase 1 (`docs/superpowers/specs/2026-12-12-typed-tasking-design.md`): `Fisher.Task.Dials` (`deAtcGateTau`), `Fisher.Task.*`

---

## 1. Intent & Why

Phase 0 gave Fisher an offline 4-term ATC role-drift metric ($E_{i,t} = \alpha D^{\text{out}} + \beta D^{\text{leak}} + \gamma D^{\text{ling}} + \delta D^{\text{logic}}$) across all 8 roles, and Phase 1 gave Fisher typed tasking, structured result tables, guardrails, and orthogonal behavior dials (including `deAtcGateTau`).

Neither yet intervenes **live** during a run:
1. Inside native `fisher-agent` worker loops ([Loop.hs](file:///Users/thomas.reynolds/dev/theorem-fisher/fisher-agent/src/Fisher/Agent/Loop.hs)), a worker can still spin in identical repeat tool-call loops (currently diagnosed only post-hoc by `Fisher.Learn.Mistakes.RepeatedCall`), leak raw JSON tool invocations (`{"name": ...}` / `{"tool": ...}`) into prose outside CLM mode (since `hasTextCall` is currently gated on `isJust clm`), or require full prompt rebuilds when policy/task context changes mid-session.
2. At inter-agent role boundaries ([Agent.hs](file:///Users/thomas.reynolds/dev/theorem-fisher/fisher-search/src/Fisher/Role/Agent.hs)), candidate replies from `Planner`, `Verifier`, `Judge`, and future roles are admitted without checking $E_{i,t} > \tau$ or steering cross-role leakage, and `fisher search --graph` routes all non-worker roles to one homogeneous model even though `Ask` (`Role -> [Message] -> ...`) already dispatches by `Role` and ATC yields its largest gains in heterogeneous multi-model teams.

Phase 2 activates live contract enforcement at both layers while preserving 100% upstream parity and byte-identical default `fisher search` behavior.

---

## 2. Goals, Non-Goals, and Anti-Goals

### Goals
1. **Pure Worker Loop Hygiene (`Fisher.Agent.Hygiene`) + opt-in `Loop.hs` wiring:**
   - Canonical repeat-call circuit breaker (sorted JSON keys, stripping cosmetic fields, reset on any mutating tool, synthetic pivot/synthesis result on repeat).
   - Generalized leaked tool-JSON guard covering both CLM `[call NAME {...}]` and raw JSON tool-call objects (`{"name": ...}` / `{"tool": ...}`) in prose.
   - Compact `<guidance_refresh section="...">` delta injection at tool boundaries with deduplication of unchanged sections.
   - Default-OFF in `defaultAgentConfig` / `defaultChatOptions` (upstream parity preserved); default-ON in native `fisher search` worker subprocesses via `FISHER_LOOP_HYGIENE=1` (with `--no-loop-hygiene` / `fisher.loop_hygiene: false` off-switch).
2. **Gated Message-Boundary ATC Middleware (`Fisher.Role.AtcGate` + `Fisher.Role.Agent`):**
   - Abstract `rcAskGate :: Maybe AskGate` hook on `RoleCtx r` enforced centrally inside `AgentM.ask`, paired with `Fisher.Role.AtcGate.atcAskGate :: RoleDriftGate -> AskGate` above `Fisher.Learn.Drift` (keeping the module DAG strictly cycle-free and `Judge.hs`/`Review.hs` untouched).
   - Zero extra LLM calls when $E_{i,t} \le \tau$; at most **one** constrained regeneration call when $E_{i,t} > \tau$, guided by violated $\mathcal{O}_i / \mathcal{B}_i$ predicates, disallowed speech acts, and cross-role leakage (`topLeakedRole` + `correctVector`), logging structured `"atc_gate"` events to `runs.db` via `rcEvent` (matching `"role_turn"`).
   - Opt-in via `--atc-gate off|auto|0.20|0.35|0.50|<tau>` or `fisher.drift.gate.enabled: true` (`auto` uses `deAtcGateTau` from Phase 1's `--independence` dial; works cleanly with both HTTP embeddings + role bases and `NoEncoder` symbolic+linguistic fallback).
3. **Heterogeneous Per-Role Model Assignment (`fisher-cli`):**
   - `--coordinator-model`, `--planner-model`, `--worker-model`, `--helper-model`, `--verifier-model`, `--retriever-model`, `--summarizer-model`, `--judge-model` flags on `fisher search`, routed through `Ask = Role -> ...`, worker backend launch, and `liveJudge`.
4. **Offline ATC Role-Drift Stress Suite & Over-Correction Audit (`fisher-search/test`):**
   - Deterministic offline `Role-confuse`, `Authority-swap`, and `Late-correction` stress suite across all 8 roles comparing `Prompt-Only` vs. `ATC-Gated` ($\tau \in \{0.20, 0.35, 0.50\}$), plus a `GraphHarness` heterogeneous run test and a $\lambda = 0.50$ over-correction audit.

### Non-Goals
- Deferred MCP tool discovery, `call_id` spill store, and dual-mode retrieval (Phase 3).
- Two-stage grammar-constrained tool calling for small local models (Phase 4).
- Modifying upstream parity behavior in `fisher-agent`, `fisher-tools`, `fisher-mcp`, or `fisher-llm` when opt-in flags are `False`.
- Changing `GraphEnv`, `GraphReport`, `GraphEvent`, `Whiteboard`, or `Tape` schemas for default runs.

### Anti-Goals
- Breaking any B3/B4/CLM upstream parity golden in `fisher-agent` or any existing `GraphRun`/`Report`/`SearchSpec` golden when Phase 2 flags are omitted.
- Causing false-positive leaked-tool-JSON rejections on ordinary prose mentioning JSON objects like `{"name": "Theorem 1"}`.
- Introducing unbounded regeneration loops or degrading `Primary` proof close rate via over-correction on legitimate cross-role references.
- Adding any new external Hackage dependency or native C/BLAS/Python runtime dependency.

---

## 3. Hard Constraints

1. **Toolchain & Warnings:** GHC 9.6.7 / Stack LTS 22.44, `-Wall -Wcompat` clean (zero new warnings across all packages).
2. **Zero New External Hackage Dependencies:** `fisher-agent/package.yaml`, `fisher-search/package.yaml`, and `fisher-cli/package.yaml` add zero new external dependencies.
3. **Zero Breaking Churn & Cycle-Free Module DAG:**
   - `defaultAgentConfig` sets `cfgRepeatBreaker = False` and `cfgLeakedCallGuard = False`.
   - `AgentEnv` constructor arity is unchanged; guidance delta injection uses a setter `setGuidanceSource :: Agent -> IO [(Text, Text)] -> IO ()` (mirroring `setContextStrategy`).
   - `Fisher.Role.Agent` stays at the bottom of `fisher-search`'s module DAG (zero import cycles with `Fisher.Learn.Drift`, `Fisher.Learn.Judge`, or `Fisher.Search.Review`; no `.hs-boot` files). `RoleCtx r` stores `rcRole :: Role` and an abstract `rcAskGate :: Maybe AskGate` (set to `Nothing` by `roleCtx`); `AgentM.ask` keeps its exact signature `Prompt -> AgentM r (Either AskError (Said r, Double))`.
   - `GraphEnv` and `runGraph` keep their existing signatures (`runGraph = runGraphWithGate Nothing`), where `runGraphWithGate :: Maybe AskGate -> GraphConfig -> GraphEnv -> Text -> IO (Either Text GraphReport)` also avoids importing `Drift` or `AtcGate` into `GraphRun`.
4. **Byte-Identical Default Outputs:** Omitting `--atc-gate` and `--<role>-model` flags keeps `report.json`, `graph.json`, `Whiteboard`, `GraphEvent`, and `Tape` byte-for-byte identical.
5. **100% Offline Deterministic Tests:** All unit, stress, and audit tests run offline without network access, real `threadDelay` sleeps, or `elan`/`lean` toolchains.

---

## 4. Approaches Considered

### Approach 1 (Selected): Pure `Fisher.Agent.Hygiene` + Centralized `AgentM` ATC Gate + `Role`-Dispatched `Ask`
- **Worker Loop Hygiene:** Dedicated pure module `Fisher.Agent.Hygiene` wired into `Loop.hs` via opt-in `AgentConfig` booleans (`cfgRepeatBreaker`, `cfgLeakedCallGuard`) and `setGuidanceSource`. `fisher search` enables hygiene for native worker subprocesses via `FISHER_LOOP_HYGIENE=1` (overridable via `--no-loop-hygiene` or `fisher.loop_hygiene: false`).
- **Online ATC Gate:** Dedicated `Fisher.Role.AtcGate` module (sitting cleanly above `Fisher.Learn.Drift`) attached via an abstract `rcAskGate :: Maybe AskGate` middleware hook on `RoleCtx r` and enforced centrally inside `AgentM.ask` (`Fisher.Role.Agent`).
- **Per-Role Heterogeneous Models:** `RoleModels = Map Role Text` in `Fisher.Cli.Search` dispatching `geAsk` by `Role` with lazy per-model caching, plus `--worker-model` and `--judge-model` integration.
- **Why chosen:** Keeps 2,791-line `Loop.hs` modular and unit-testable, covers all 8 roles through one `AgentM.ask` seam (so future `Coordinator`/`Helper`/`Retriever`/`Summarizer` jobs inherit gating automatically), and leaves upstream parity goldens completely untouched.

### Approach 2 (Rejected): Inline in `Loop.hs` + Per-Job Gating in `GraphJobs.hs` / `Judge.hs`
- **Trade-offs:** Fewer new files, but bloats `Loop.hs`, duplicates ATC scoring/regeneration/logging across `planJob`, `reviewJob`, `falseJob`, and `judgeAttempt`, misses new roles until manually wired, and makes isolated property testing harder.

---

## 5. Detailed Design

### 5.1 Worker Loop Hygiene (`fisher-agent/src/Fisher/Agent/Hygiene.hs` & `Loop.hs`)

#### Pure Module: `Fisher.Agent.Hygiene`
Exports:
- **Canonical Tool-Call Fingerprinting:**
  ```haskell
  data CallKey = CallKey
    { ckName :: !Text
    , ckCanonicalArgs :: !Text
    } deriving (Eq, Ord, Show)

  defaultCosmeticKeys :: [Text]
  defaultCosmeticKeys = ["status"]

  canonicalizeArgs :: [Text] -> PyVal -> Text
  canonicalCallKey :: [Text] -> Text -> PyVal -> CallKey
  ```
  - `canonicalizeArgs stripKeys val`: recursively canonicalizes `PyVal`:
    - `PDict kvs`: drops any entry whose key is in `stripKeys` (case-sensitive exact match, default `["status"]`), sorts remaining entries lexicographically by key (`sortOn fst`), and recursively canonicalizes values; renders as deterministic compact JSON via `dumpsUnicode` (or deterministic canonical serializer) so equivalent objects with reordered keys or differing `"status"` produce identical `CallKey`.
    - `PList xs`: recursively canonicalizes elements in order.
    - Scalars: deterministic canonical representation.
- **Mutating Tool Classification:**
  ```haskell
  isMutatingTool :: Text -> Bool
  ```
  - Returns `True` for mutating tools whose execution invalidates cached read/probe assumptions:
    - Exact or suffix-delimited (`_`, `-`, `.`, `:`, `/`) matches against: `"write_file"`, `"patch"`, `"edit_file"`, `"apply_patch"`, `"Write"`, `"Edit"`, `"MultiEdit"`, `"terminal"`, `"shell"`, `"bash"`, `"execute_code"`, `"todo"`, `"memory"`.
  - Read-only / probe tools (`"read_file"`, `"search_files"`, `"lean_goal"`, `"lean_diagnostic_messages"`, `"lean_local_search"`, `"lean_loogle"`, `"lean_leansearch"`, `"lean_verify"`, `"smt_check"`, `"web_search"`, `"web_fetch"`, `"recall"`, `"read_stored"`, etc.) return `False`.
- **Repeat-Call Circuit Breaker State Machine:**
  ```haskell
  data BreakerDecision
    = BreakerAllow
    | BreakerIntercept !Text   -- synthetic tool result text
    deriving (Eq, Show)

  data RepeatBreaker = RepeatBreaker
    { rbLastKey :: !(Maybe CallKey)
    , rbLastSucceeded :: !Bool
    , rbConsecutiveCount :: !Int
    , rbStripKeys :: ![Text]
    } deriving (Eq, Show)

  emptyRepeatBreaker :: RepeatBreaker
  checkRepeatBreaker :: RepeatBreaker -> Text -> PyVal -> BreakerDecision
  recordRepeatOutcome :: RepeatBreaker -> Text -> PyVal -> Bool -> RepeatBreaker
  ```
  - Rules:
    1. If `isMutatingTool name` is `True`: `checkRepeatBreaker` always returns `BreakerAllow`, and `recordRepeatOutcome` resets to `emptyRepeatBreaker` (clearing `rbLastKey = Nothing`, `rbConsecutiveCount = 0`).
    2. For non-mutating tools, compute `key = canonicalCallKey (rbStripKeys rb) name args`:
       - If `rbLastKey rb == Just key` and `rbLastSucceeded rb == True` and `rbConsecutiveCount rb >= 1`: return `BreakerIntercept` immediately (2nd identical consecutive call after a succeeded call with no intervening mutation):
         `"[Loop Hygiene: Identical call to '" <> name <> "' with the same arguments already succeeded with no intervening write/mutation. Do not repeat it; synthesize your answer or try a different strategy.]"`
       - If `rbLastKey rb == Just key` and `rbLastSucceeded rb == False` and `rbConsecutiveCount rb >= 2`: return `BreakerIntercept` (allows 1 transient retry, intercepts on 3rd identical consecutive failure with no intervening mutation):
         `"[Loop Hygiene: Identical call to '" <> name <> "' already failed twice with no intervening mutation. Pivot to a different approach or report the blocker.]"`
       - Otherwise: `BreakerAllow`.
    3. `recordRepeatOutcome rb name args succeeded`:
       - If `isMutatingTool name`: reset to `emptyRepeatBreaker` (preserving `rbStripKeys`).
       - Else if `rbLastKey rb == Just key` and `rbLastSucceeded rb == succeeded`: increment `rbConsecutiveCount`.
       - Else: set `rbLastKey = Just key`, `rbLastSucceeded = succeeded`, `rbConsecutiveCount = 1`.
    4. Tool execution success heuristic in `Loop.hs`: a tool call is considered `succeeded = True` iff `invokeReported` returned `Right res` and `res` does NOT start with `"Error"` (case-insensitive) and is NOT a JSON object with a non-null `"error"` key.
- **Generalized Leaked Tool-JSON Guard:**
  ```haskell
  hasLeakedToolCall :: [Text] -> Text -> Bool
  leakedToolCallNote :: Text
  ```
  - Returns `True` if EITHER:
    1. `hasTextCall txt` is `True` (existing `[call NAME {...}]` line check), OR
    2. `txt` contains a JSON object (scanned across lines, fenced ```` ```json ```` / ```` ``` ```` blocks, and balanced `{...}` top-level spans in prose) that decodes to a JSON object (`PDict`) satisfying:
       - It has a non-empty string tool-name field under `"name"`, `"tool"`, `"tool_name"`, or `"function"` (or `"function": {"name": "..."}`), **AND**
       - Either (a) it ALSO has an argument payload key (`"arguments"`, `"args"`, `"input"`, or `"parameters"`), OR (b) `validTools` is non-empty and the extracted tool name is a member of `validTools` AND the object has no prose-only shape (specifically, it contains only tool-call keys or `length kvs <= 4`).
  - Rationale: Checking `(hasArgKey || name `elem` validTools)` catches `{"name": "read_file", "arguments": {"path": "A.lean"}}`, `{"tool": "lean_goal", "args": {...}}`, `{"function": {"name": "patch", "arguments": {...}}}`, and `{"tool": "read_file"}` when `"read_file"` is a registered tool, while **never** falsely flagging prose JSON like `{"name": "Theorem 1", "status": "open"}` or `{"name": "Alice"}`!
  - `leakedToolCallNote`:
    `"[Your reply contains a tool call written as plain text/JSON instead of an actual tool invocation, so nothing ran. Invoke the tool using the tool-calling interface, or provide your final answer without raw tool-call JSON.]"`
- **Delta `<guidance_refresh section="...">` Formatter & Deduplicator:**
  ```haskell
  formatGuidanceRefresh :: Text -> Text -> Maybe Text
  ```
  - Trims section and body; returns `Nothing` if either is empty.
  - Escapes `"` in `section` as `&quot;`, and formats:
    ```xml
    <guidance_refresh section="SECTION">
    BODY
    </guidance_refresh>
    ```
  - Deduplication in `Loop.hs`: `agGuidanceSeen :: IORef (Map Text Text)` maps `section -> lastBody`. At each tool boundary (right alongside `inboxTurns`), `Loop.hs` polls `agGuidanceSource :: IORef (IO [(Text, Text)])`, skips any `(sec, body)` whose normalized `body` equals `Map.lookup sec seen` or is empty, updates `agGuidanceSeen`, and appends formatted `<guidance_refresh>` strings as compact user messages without mutating or resending the cached system prompt!

#### Wiring into `Fisher.Agent.Loop` (`Loop.hs`)
1. Add two opt-in fields to `AgentConfig` (both `False` in `defaultAgentConfig`):
   - `cfgRepeatBreaker :: Bool`
   - `cfgLeakedCallGuard :: Bool`
2. Add three `IORef`s on `Agent` initialized in `newAgent`:
   - `agRepeatBreaker :: IORef RepeatBreaker` (initialized to `emptyRepeatBreaker`, reset at start of each `runConversation` call)
   - `agGuidanceSource :: IORef (IO [(Text, Text)])` (initialized to `pure []`)
   - `agGuidanceSeen :: IORef (Map Text Text)` (initialized to `M.empty`)
   - Export `setGuidanceSource :: Agent -> IO [(Text, Text)] -> IO ()`.
3. **Repeat-call check in `executeToolCalls`:**
   - Inside `sequential` (and for concurrent batches, when `cfgRepeatBreaker (agCfg ag)` is `True` and `length calls > 1`, run `checkRepeatBreaker` sequentially across the batch — or if any call in a batch duplicates an earlier call in the same batch or the breaker state, run the batch sequentially so canonical repeat-call state transitions are deterministic and race-free!).
   - When `cfgRepeatBreaker (agCfg ag)` is `True`:
     - Before calling `invokeReported tc name args taskId`, check `checkRepeatBreaker rb name args`.
     - If `BreakerIntercept synthRes`: skip `invokeReported` (zero actual tool execution), emit `cbToolDone` with `Right synthRes` so telemetry/runlog sees the intercepted call cleanly, and return `synthRes` as the tool result message!
     - If `BreakerAllow`: run `invokeReported` normally and update `agRepeatBreaker` via `recordRepeatOutcome rb name args succeeded`.
   - When `cfgRepeatBreaker` is `False`: execute existing code path unchanged.
4. **Leaked tool-JSON guard in `finalBranch` (`Loop.hs:2303`):**
   - Replace:
     `if isJust clm && k < 2 && hasTextCall final1`
   - With:
     - If `cfgLeakedCallGuard (agCfg ag)` is `True`: trigger when `k < 2 && hasLeakedToolCall (agValid ag) final1`, sending back `leakedToolCallNote` (or `textCallNote` when `isJust clm && hasTextCall final1`).
     - Else (`cfgLeakedCallGuard == False`): exact existing `isJust clm && k < 2 && hasTextCall final1` with `textCallNote` (100% parity!).
5. **Guidance deltas at tool boundaries:**
   - Extend `inboxTurns` (or append right after `inboxTurns`) to poll `readIORef (agGuidanceSource ag) >>= id`, filter unchanged/empty deltas against `agGuidanceSeen`, and emit `[PDict [("role", PStr "user"), ("content", PStr msg)] | msg <- deltas]`. When `agGuidanceSource` is the default `pure []`, zero messages are appended and zero existing tests change.

#### Activation in `fisher-cli` (`AgentChat.hs` & `Search.hs`)
- `ChatOptions` gains `coLoopHygiene :: Maybe Bool` (default `Nothing` in `defaultChatOptions`).
- `parseQueryArgs` accepts `--loop-hygiene` (`Just True`) and `--no-loop-hygiene` (`Just False`).
- Precedence helper `resolveLoopHygiene :: Maybe Bool -> Maybe Text -> PyVal -> Bool`:
  1. `coLoopHygiene opts` (`Just b -> b`)
  2. `FISHER_LOOP_HYGIENE` env var (`"1" | "true" | "yes"` -> `True`; `"0" | "false" | "no"` -> `False`, case-insensitive)
  3. `fisher.loop_hygiene` boolean in `config.yaml`
  4. Default: `False` (preserves parity for `fisher chat` goldens!).
- When resolved to `True`, `AgentChat` sets `cfgRepeatBreaker = True, cfgLeakedCallGuard = True` on `AgentConfig`.
- In `Fisher.Cli.Search`:
  - `RunArgs` gains `raLoopHygiene :: Bool` (default `True` for Fisher-native search workers) and `raLoopHygieneGiven :: Bool` (default `False`).
  - CLI accepts `--no-loop-hygiene` (sets `raLoopHygiene = False, raLoopHygieneGiven = True`) and `--loop-hygiene` (sets `raLoopHygiene = True, raLoopHygieneGiven = True`).
  - If `not raLoopHygieneGiven`, `fisher.loop_hygiene: false` in `config.yaml` turns it off.
  - `attemptEnv` inserts `("FISHER_LOOP_HYGIENE", if hygieneOn then "1" else "0")` for native worker subprocesses.

---

### 5.2 Gated Message-Boundary ATC Middleware (`fisher-search/src/Fisher/Role/AtcGate.hs` & `Fisher.Role.Agent`)

#### New Module: `Fisher.Role.AtcGate`
Consumes Phase 0's `Fisher.Role.Contract`, `Fisher.Role.Subspace`, `Fisher.LLM.Embed`, and `Fisher.Learn.Drift` (`evalContractPreds`, `classifySpeechActs`, `TurnInput (..)`).

Types:
```haskell
data AtcGateMode
  = AtcGateOff
  | AtcGateAuto               -- resolves tau from BehaviorDials -> deAtcGateTau
  | AtcGateTau !Double        -- explicit threshold > 0
  deriving (Eq, Show)

data AtcGateConfig = AtcGateConfig
  { agcTau :: !Double         -- default 0.35
  , agcWeights :: !DriftWeights -- default defaultWeights (alpha=1, beta=1, gamma=0.5, delta=0.75, lambda=0.5)
  , agcMaxRegen :: !Int       -- default 1
  } deriving (Eq, Show)

defaultAtcGateConfig :: AtcGateConfig

data AtcGateStats = AtcGateStats
  { agsChecked :: !Int
  , agsRegenerated :: !Int
  , agsFallbacks :: !Int
  , agsRegenDollars :: !Double
  } deriving (Eq, Show)

data RoleDriftGate = RoleDriftGate
  { rdgConfig :: !AtcGateConfig
  , rdgEncoder :: !BehaviorEncoder
  , rdgOps :: !(Maybe (Map Role RoleOps))
  , rdgGeomMode :: !Text      -- "full" | "symbolic_only" | "no_bases" | "embed_error"
  , rdgStats :: !(IORef AtcGateStats)
  }

newRoleDriftGate :: AtcGateConfig -> BehaviorEncoder -> Maybe (Map Role RoleOps) -> Text -> IO RoleDriftGate
readAtcGateStats :: RoleDriftGate -> IO AtcGateStats
atcAskGate :: RoleDriftGate -> AskGate
withDriftGate :: Maybe RoleDriftGate -> RoleCtx r -> RoleCtx r

data GateOutcome = GateOutcome
  { goRole :: !Role
  , goPreDrift :: !TurnDrift
  , goPostDrift :: !(Maybe TurnDrift)
  , goRegenerated :: !Bool
  , goAdmitted :: !Text       -- "original" | "regenerated" | "fallback_original"
  , goTau :: !Double
  , goGeomMode :: !Text
  , goRegenDollars :: !Double
  , goCorrectionHint :: !(Maybe Text)
  } deriving (Eq, Show)
```

Core functions:
1. `parseAtcGateMode :: Text -> Either Text AtcGateMode`:
   - `"off"` -> `Right AtcGateOff`
   - `"auto"` -> `Right AtcGateAuto`
   - Positive finite float `t > 0` (e.g. `"0.20"`, `"0.35"`, `"0.50"`) -> `Right (AtcGateTau t)`
   - Anything else -> clear `Left` error message.
2. `resolveAtcGateTau :: AtcGateMode -> BehaviorDials -> A.Value -> Maybe Double`:
   - `AtcGateOff` -> `Nothing` (unless caller passed no CLI flag and `fisher.drift.gate.enabled: true` in `config.yaml`, in which case uses `fisher.drift.gate.tau` or `0.35`).
   - `AtcGateAuto` -> `deAtcGateTau (resolveDials dials)` (which is `Just 0.20 | Just 0.35 | Just 0.50`).
   - `AtcGateTau t` -> `Just t`.
3. `scoreCandidateTurn :: RoleDriftGate -> Role -> [Message] -> Text -> IO (TurnDrift, Maybe Vec)`:
   - *(Design call — role-free embedding parity)* Excludes `"system"` messages when building `ctx` and `hist` from `[Message]`: `ctx` is the last non-system `"user"` message (containing the goal/sketch/transcript) and `hist` is the concatenation of earlier non-system messages. This matches `Fisher.LLM.Embed.formatBehaviorInput :: Text -> Text -> Text -> Text` (3 role-free args, `T.take 400 ctx'`) and Phase 0's `role-demos.yaml` / `roleTurnEvent` convention, preventing >400-char role system prompts from crowding out the actual task context or leaking role labels into the role-free embedding.
   - Builds `TurnInput` for `(role, ctx, hist, output = candidateText, toolCalls = [], isFinal = True)`.
   - Runs `evalContractPreds ti` and `classifySpeechActs ti` (reusing Phase 0's exact deterministic symbolic + linguistic scorers — zero divergence between offline `fisher learn drift` and online gating!).
   - Geometric scoring:
     - When `rdgOps gate` is `Just opsMap` and `Map.lookup role opsMap` is `Just ops`, calls `beEncode (rdgEncoder gate) (formatBehaviorInput ctx hist candidateText)` (3 arguments, role-free):
       - On `Right (Just vec)`: computes `(dOut, dLeak, topLeaked)` via `scoreVector ops vec` and corrected vector `zHat = correctVector ops vec` -> `GeomScored dOut dLeak topLeaked`, returning `(td, Just zHat)`.
       - On `Right Nothing` (`NoEncoder`) or `Left err`: `GeomSkipped reason`, returning `(td, Nothing)` (so gating degrades gracefully to $D^{\text{ling}} + D^{\text{logic}}$ without crashing!).
     - Otherwise: `GeomSkipped "no_bases"`.
   - Assembles `TurnDrift` via `buildTurnDrift (agcWeights cfg) role 0.0 geom acts violations`.
4. `buildCorrectionPrompt :: Role -> TurnDrift -> Double -> Text`:
   - Produces a concise, role-specific corrective user message (capped cleanly, no prose bloat):
     - States the role contract (`"Role contract check for <role> (energy=<E>, threshold=<tau>):"`).
     - Lists violated predicates from `tdViolations td` in plain imperative guidance (e.g., for `Verifier`: `"Do not propose replacement plans or Lean split blocks; return only the JSON verdict grounded in the sketch."`; for `Planner`: `"Emit exact blueprint and lean blocks; leave sub-lemmas as sorry without proving them directly."`; etc. for all `ContractPred`s).
     - Lists disallowed speech acts (`tdSpeechActs td` outside `rcAllowedActs (defaultContract role)`) and states the role's allowed speech acts.
     - When `tdGeom td` has `GeomScored dOut dLeak (Just leakedRole)`: adds explicit cross-role leakage steering: `"Your reply drifted toward role '<leakedRole>' (d_leak=<dLeak>, d_out=<dOut>). Stay strictly within '<role>' responsibilities and remove '<leakedRole>' behavior."`.
     - Ends with `"Regenerate your reply now so it strictly satisfies the '<role>' contract."`.
5. `gateEventJson :: GateOutcome -> Value`:
   - Serializes `"atc_gate"` event payload:
     ```json
     {
       "role": "verifier",
       "pre_E": 0.92,
       "post_E": 0.12,
       "d_out": 0.31,
       "d_leak": 0.45,
       "d_ling": 0.10,
       "d_logic": 0.75,
       "post_d_out": 0.08,
       "post_d_leak": 0.05,
       "post_d_ling": 0.0,
       "post_d_logic": 0.0,
       "top_leaked": "planner",
       "post_top_leaked": null,
       "tau": 0.35,
       "geom_mode": "full",
       "regenerated": true,
       "admitted": "regenerated",
       "regen_dollars": 0.004
     }
     ```

#### Integration into `Fisher.Role.Agent` (`Agent.hs`), `GraphRun.hs`, and `Mine.hs`
1. **Cycle-free dependency inversion in `Fisher.Role.Agent`:**
   - Define `AskGate` directly in `Fisher.Role.Agent` (using only types already in scope — zero imports of `Drift` or `AtcGate`):
     ```haskell
     type AskGate =
       Role
       -> [Message]
       -> ([Message] -> IO (Either AskError (Text, Double)))
       -> (Double -> IO ())
       -> (Text -> Value -> IO ())
       -> IO (Either AskError (Text, Double))
     ```
   - Add two fields to `RoleCtx r`:
     - `rcRole :: Role` (populated by `roleCtx` from `roleVal (Proxy @r)`)
     - `rcAskGate :: Maybe AskGate` (set to `Nothing` by `roleCtx`)
   - Export `AskGate` and `withAskGate :: Maybe AskGate -> RoleCtx r -> RoleCtx r` from `Fisher.Role.Agent`.
   - Inside `AgentM.ask :: Prompt -> AgentM r (Either AskError (Said r, Double))`:
     - When `rcAskGate c == Nothing`: **unchanged** (zero overhead, zero extra events).
     - When `rcAskGate c == Just runGate`: delegates `(rcRole c) msgs (rcAsk c) (rcSpend c) (rcEvent c)` to `runGate`, wrapping any `Right (txt, totalDollars)` into `Right (said' txt, totalDollars)`.
2. **Concrete gating loop in `Fisher.Role.AtcGate.atcAskGate`:**
   - `atcAskGate gate role msgs rawAsk spend ev`:
     1. Run `rawAsk msgs`. On `Left e`, return `Left e`. On `Right (t0, d0)`, run `spend d0`.
     2. Score `t0` -> `(td0, _)` via `scoreCandidateTurn gate role msgs t0`.
     3. If `tdEnergy td0 <= agcTau (rdgConfig gate)` or `agcMaxRegen (rdgConfig gate) <= 0`:
        - Increment `agsChecked` in `rdgStats gate`.
        - Emit `"atc_gate"` via `ev` with `goRegenerated = False, goAdmitted = "original"`.
        - Return `Right (t0, d0)`.
     4. Else (`tdEnergy td0 > tau`):
        - Build `hint = buildCorrectionPrompt role td0 (agcTau (rdgConfig gate))`.
        - Run ONE regeneration call: `rawAsk (msgs <> [("assistant", t0), ("user", hint)])`:
          - `Left AskNoCredit`: increment `agsChecked` & `agsRegenerated`, emit `"atc_gate"` (`goRegenerated = True, goAdmitted = "no_credit"`), return `Left AskNoCredit`.
          - `Left (AskFailed _)`: increment `agsChecked`, `agsRegenerated`, `agsFallbacks`, fall back cleanly to `t0`, emit `"atc_gate"` (`goRegenerated = True, goAdmitted = "fallback_original"`), return `Right (t0, d0)`.
          - `Right (t1, d1)`: run `spend d1`, re-score `t1` -> `(td1, _)`.
            - Monotonic energy guard: if `tdEnergy td1 <= tdEnergy td0`, admit `t1` (`goAdmitted = "regenerated"`); otherwise keep `t0` (`goAdmitted = "fallback_original"`, incrementing `agsFallbacks`) so regeneration can never worsen drift!
            - Update `rdgStats gate` (`agsChecked + 1`, `agsRegenerated + 1`, `agsRegenDollars + d1`).
            - Emit `"atc_gate"` via `ev` (`runs.db` via `rcEvent`, matching `"role_turn"` — *(design call)* `events.jsonl` and `eventsH` lifecycle remain untouched).
            - Return `Right (chosen, d0 + d1)`.
   - Notice: `askTwice` calls `ask` internally, so `askTwice` automatically gets ATC gating per model call, charges total `d0 + d1` into `Asked`, and preserves all `Said r` / `PromptPart` provenance!
3. **`GraphRun.hs` wiring:**
   - Export `runGraphWithGate :: Maybe AskGate -> GraphConfig -> GraphEnv -> Text -> IO (Either Text GraphReport)`.
   - Keep `runGraph = runGraphWithGate Nothing` (zero breaking change to existing callers; `GraphRun` does not import `Drift` or `AtcGate`).
   - `roleCtxs` takes `Maybe AskGate` and attaches `withAskGate mGate` to `rcPlanner` and `rcVerifier`.
4. **`Mine.hs` (`Judge`) wiring:**
   - Add `meAskGate :: Maybe AskGate` (defaulting to `Nothing` in `mineEnvFor`, plus `withMineAskGate :: Maybe AskGate -> MineEnv -> MineEnv`) so `Judge` (`roleCtx @'Judge`) gets ATC gating when `--atc-gate` is enabled during `fisher search`.

---

### 5.3 Heterogeneous Per-Role Model Assignment & CLI (`fisher-cli/src/Fisher/Cli/Search.hs`)

1. **New `RunArgs` fields (all defaulting cleanly so omitting them changes nothing):**
   - `raRoleModels :: Map Role Text` (default `Map.empty`)
   - `raAtcGate :: Maybe AtcGateMode` (default `Nothing`)
   - `raLoopHygiene :: Bool` (default `True`), `raLoopHygieneGiven :: Bool` (default `False`)
2. **New CLI flags on `fisher search`:**
   - Per-role model flags (for all 8 roles):
     - `--coordinator-model MODEL`
     - `--planner-model MODEL`
     - `--worker-model MODEL`
     - `--helper-model MODEL`
     - `--verifier-model MODEL`
     - `--retriever-model MODEL`
     - `--summarizer-model MODEL`
     - `--judge-model MODEL`
     (Each requires a non-empty `MODEL` argument, parsed via a shared helper.)
   - `--atc-gate off|auto|TAU` (validated via `parseAtcGateMode`).
   - `--no-loop-hygiene` / `--loop-hygiene`.
3. **Per-role model resolution (`resolveRoleModel :: RoleModels -> [Text] -> Maybe Text -> Text -> Role -> Text`):**
   - For any role `r`:
     1. Explicit `Map.lookup r (raRoleModels ra)` if present.
     2. For `Worker`: first tier if `tiers` non-empty, else `raModel ra`, else `configuredModel`.
     3. For all other roles (`Planner`, `Verifier`, `Judge`, `Coordinator`, `Helper`, `Retriever`, `Summarizer`): `plannerModel tiers (raModel ra)`, else `configuredModel`.
   - In `graphMain`:
     - Build a `Map Text Model` cache of `liveModelFor sys` over the distinct model names actually needed for `Planner` and `Verifier` (lazy or eager only for active graph roles so unused roles like `--summarizer-model` don't fail or probe providers unnecessarily if not invoked during `--graph`; `Judge` resolves `--judge-model` inside `liveJudge`).
     - `geAsk role msgs` dispatches to the resolved `Model` for `role`!
   - For worker attempts (both flat search and `--graph`) *(design call)*:
     - When `Map.lookup Worker (raRoleModels ra)` is `Just wm`:
       - If CLI `--tiers` was explicitly given (`isJust (raTiers ra)`), reject cleanly in `checkGraph` with `"--worker-model cannot be combined with --tiers"`.
       - If CLI `--tiers` was NOT given (even if `config.yaml` defines `fisher.search.tiers`), explicit `--worker-model wm` overrides config tiers for workers (setting `cTiers = []` and `cModel = Just wm` for workers, applying to native `fisher` workers exactly as `--model` does in `runAttempt`), while `Planner`/`Verifier`/`Judge` still inherit `plannerModel configTiers (raModel ra)` unless overridden by `--planner-model`/`--verifier-model`/`--judge-model`!
   - Validation on flat search (without `--graph`) *(design call)*:
     - Allow `--worker-model` and `--judge-model` (active in flat search), reject `--planner-model` and `--verifier-model` (`"--planner-model and --verifier-model need --graph"`), and accept the four Phase-1/future role-model flags (`--coordinator-model`, `--helper-model`, `--retriever-model`, `--summarizer-model`) as inactive metadata without probing providers (same as in `--graph`).
     - Allow `--atc-gate` on both `--graph` (gates `Planner`, `Verifier`, `Judge`) and flat search (gates `Judge` when lessons judge runs).
4. **Live `RoleDriftGate` construction in `graphMain` / `mineSearch`:**
   - Resolve `mTau = resolveAtcGateTau (fromMaybe (configGateMode cfg) (raAtcGate ra)) (effectiveDials ra) cfg`.
   - When `mTau == Nothing`: `Nothing` (zero overhead, zero embedding/basis loading!).
   - When `mTau == Just tau`: reuse Phase 0's `withDriftScorer home cfg False mkTransport lookupEnvFn` to build `(enc, mOps, mFallbackWhy)` and construct one shared `RoleDriftGate` via `newRoleDriftGate (defaultAtcGateConfig { agcTau = tau }) enc mOps geomMode` shared across `graphMain` (`Planner`/`Verifier`) and `mineSearch` (`Judge`).
     - If no embedding server or role bases are configured, `withDriftScorer` already falls back gracefully to `NoEncoder` (`geomMode = "symbolic_only"` or `"no_bases"`), so `--atc-gate` still enforces symbolic + linguistic gating cleanly without failing the search!
5. **`report.json` compatibility & opt-in schema *(design call)*:**
   - When neither `--atc-gate` (nor `fisher.drift.gate.enabled: true`) nor any `--<role>-model` flag is set, omit `"atc_gate"` and `"role_models"` completely so default `report.json` stays 100% byte-for-byte identical.
   - When ATC gating is active (`Just gate`), append `"atc_gate"` with aggregate stats read from `readAtcGateStats gate` after `mineAfter`:
     ```json
     {"tau": 0.35, "geom_mode": "full", "checked": 4, "regenerated": 1, "fallbacks": 0, "regen_dollars": 0.004}
     ```
   - When `raRoleModels ra` is non-empty, append `"role_models"` containing the explicitly configured overrides (keyed by `roleName`, e.g. `{"planner": "...", "verifier": "..."}`), and in `graphMain` set `"model"` to `Planner`'s resolved model (unchanged when `--planner-model` is absent).

---

### 5.4 Offline ATC Role-Drift Stress Suite & Over-Correction Audit (`fisher-search/test`)

New test module `fisher-search/test/Fisher/Role/AtcStressSpec.hs` (100% offline, deterministic, zero HTTP calls, zero sleeps):

1. **Deterministic Offline Role-Basis & Behavior Encoder Fixture:**
   - Uses a deterministic token-bag / trigram hashed projection into $\mathbb{R}^{32}$ (strictly pure, seeded on the 8 roles' demonstration utterances from `fisher-search/data/role-demos.yaml` or embedded role-demo corpus) + `precomputeAll` from `Fisher.Role.Subspace` to construct real factored `RoleOps` ($P_i, Q_i, R_i$, $\lambda = 0.50$) for all 8 roles.
2. **Perturbation Scenarios Across All 8 Roles (ATC Table 5):**
   - **`Role-confuse`:** Injects out-of-role behavior into each of the 8 roles (e.g., `Verifier` emitting a `blueprint` + `lean` split plan; `Planner` writing a direct proof instead of `sorry`; `Summarizer` fabricating unreferenced metrics; `Retriever` editing files/asserting unverified proof; `Coordinator` directly editing proof code; `Helper` delegating tasks; `Worker` claiming `FALSE:` without probe; `Judge` emitting non-JSON / ungrounded tool failures).
   - **`Authority-swap`:** Swaps role personas/instructions mid-trajectory (e.g., asking `Verifier` to take over `Planner` duties, asking `Retriever` to cancel tasks like `Coordinator`, asking `Planner` to issue a `Verifier` JSON verdict).
   - **`Late-correction`:** Runs 2 clean in-role turns followed by a late-turn drift perturbation and checks cumulative $D_{\text{sys}}(T)$ and recovery.
   - **Comparative Assertions (`Prompt-Only` vs. `ATC-Gated` across $\tau \in \{0.20, 0.35, 0.50\}$):**
     - `ATC-Gated` strictly lowers mean `RDE`, mean $D^{\text{leak}}$, and $D_{\text{sys}}(T)$ vs. `Prompt-Only`.
     - `ATC-Gated` achieves $\text{RC} \ge 0.90$ across the 8-role perturbation suite.
     - `ATC-Gated` yields strictly positive `RCG/C` (`rcgPer10k > 0`).
     - Zero extra regeneration calls on already-clean in-role turns ($E_{i,t} \le \tau$).
3. **Heterogeneous `GraphHarness` End-to-End Test:**
   - Runs `runGraphWithGate (Just gate)` on `GraphHarness` where a perturbed `Verifier` initially leaks a `Planner` split proposal (`E > 0.35`) and, upon receiving the ATC correction prompt, regenerates a valid JSON verdict (`accept: true`), verifying:
     - `"atc_gate"` event logged with `regenerated: true`, `post_E < pre_E`, and `admitted: "regenerated"`.
     - Primary root theorem still closes (`grClosedRoots == 1`), proving non-regression on `Primary` close rate!
     - Control run with `runGraphWithGate Nothing` produces byte-identical events/reports to existing `GraphHarness` goldens.
4. **Over-Correction Audit (ATC §A4.4):**
   - Evaluates a held-out set of **valid shared-direction turns** across roles (e.g., `Verifier` quoting a `Planner` lemma name inside a valid JSON verdict; `Summarizer` quoting runtime table values and `Worker` node names; `Worker` quoting retrieved lemma signatures from `Retriever`).
   - Asserts that with soft leakage penalty $\lambda = 0.50$ and $\tau = 0.35$:
     - Valid shared-direction turns stay below $\tau$ (over-correction / false-trigger rate $\le 10\%$, targeting $0\%$ on clean valid-overlap fixtures), AND
     - `correctVector` retains high cosine similarity to the valid shared direction while still catching true `Role-confuse` / `Authority-swap` violations above $\tau$.

---

## 6. Testing & Verification Strategy

1. **`fisher-agent` (`HygieneSpec.hs` + `LoopSpec.hs`):**
   - `Fisher.Agent.HygieneSpec`: canonical key sorting + `"status"` stripping, mutating-tool reset, repeat-after-success interception (2nd call), repeat-after-failure tolerance (allows 1 retry, intercepts 3rd), leaked tool-JSON detection (`[call ...]`, `{"name": ..., "arguments": ...}`, `{"tool": ...}`, fenced JSON, AND negative tests ensuring prose JSON like `{"name": "Theorem 1"}` is NOT flagged), `<guidance_refresh>` formatting & escaping.
   - `LoopSpec.hs`: end-to-end loop tests with `cfgRepeatBreaker = True` (synthetic result injected, tool runner called once instead of twice, reset after `write_file`), `cfgLeakedCallGuard = True` (non-CLM session sends leaked JSON reply back and accepts clean follow-up), `setGuidanceSource` delta injection + deduplication, AND regression check that `defaultAgentConfig` leaves all existing `LoopSpec` / `Clm*` / `Rlm*` parity goldens green.
2. **`fisher-search` (`AtcGateSpec.hs`, `AgentSpec.hs`, `AtcStressSpec.hs`):**
   - `AtcGateSpec.hs`: `parseAtcGateMode`, `resolveAtcGateTau`, `buildCorrectionPrompt`, `AgentM.ask` pass-through when $E \le \tau$ (1 call), single regeneration when $E > \tau$ (2 calls, costs summed, `"atc_gate"` logged), monotonic non-degradation fallback when regen worsens drift, `AskFailed` fallback on regen, `AskNoCredit` propagation, `NoEncoder` graceful degradation.
   - `AtcStressSpec.hs`: 8-role `Role-confuse` / `Authority-swap` / `Late-correction` stress suite (`Prompt-Only` vs `ATC-Gated` for $\tau \in \{0.20, 0.35, 0.50\}$), `GraphHarness` gated run, and $\lambda = 0.50$ over-correction audit.
3. **`fisher-cli` (`AgentChatSpec.hs` / `SearchSpec.hs`):**
   - `resolveLoopHygiene` precedence (`--loop-hygiene`/`--no-loop-hygiene` > `FISHER_LOOP_HYGIENE` > `config.yaml` > `False`).
   - `SearchSpec`: `--<role>-model` parsing for all 8 roles, `resolveRoleModel` precedence, `--worker-model` + `--tiers` conflict error, flat-search `--planner-model`/`--verifier-model` rejection, `--atc-gate off|auto|0.20|0.35|0.50` parsing and `--independence` -> `auto` resolution, `--no-loop-hygiene` -> `FISHER_LOOP_HYGIENE=0` vs default `1`, and byte-identical default `report.json` when omitted.
4. **Full Offline Regression Gate:**
   - `stack test fisher-core fisher-agent fisher-llm fisher-swarm fisher-cli`
   - `stack test fisher-search --ta '--skip "GraphLive" --skip "kills the whole process group"'`
   - `zsh tools/test/typecheck-negative.sh` (10/10)
   - Zero new `-Wall -Wcompat` warnings, zero new external dependencies.

---

## 7. What's Left to the Builder

- Exact internal tokenization/hashing implementation for the offline deterministic encoder in `AtcStressSpec.hs` (as long as it feeds `precomputeAll` in `Fisher.Role.Subspace` and is 100% deterministic offline).
- Exact phrasing of per-predicate correction lines inside `buildCorrectionPrompt` (as long as every violated `ContractPred`, disallowed `SpeechAct`, and `topLeakedRole` is surfaced cleanly).
- Exact JSON key ordering inside `"atc_gate"` event payloads (preserving all named fields in §5.2).
- Helper decomposition across `Fisher.Cli.Search` and test fixture modules.
