# Phase 2: Worker Loop Hygiene & Gated Message-Boundary ATC Enforcement Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Add pure worker loop hygiene (canonical repeat-call circuit breaker, generalized leaked tool-JSON guard, deduplicated `<guidance_refresh>` deltas) in `fisher-agent`, centralized gated ATC trajectory control (`AskGate` / `RoleDriftGate`) and an offline 8-role stress & over-correction audit suite in `fisher-search`, and heterogeneous 8-role model flags, `--atc-gate`, and `--no-loop-hygiene` in `fisher-cli`.

**Architecture:** `Fisher.Agent.Hygiene` owns pure canonicalization, repeat-call detection, leaked-JSON detection, and `<guidance_refresh>` formatting, wired opt-in into `Fisher.Agent.Loop` (`False` by default for upstream parity; enabled for native `fisher search` workers via `FISHER_LOOP_HYGIENE=1`). `Fisher.Role.Agent` stays low in `fisher-search`'s module DAG with an abstract `AskGate` callback on `RoleCtx r` (with cycle-free `runGraphWithGate` and `mineRunWithGate`), while `Fisher.Role.AtcGate` sits above `Fisher.Learn.Drift` to run single-turn 4-term scoring, single constrained regeneration with monotonic energy guard, and `"atc_gate"` `runs.db` telemetry. `Fisher.Cli.Search` and `Fisher.Cli.AgentChat` wire all flags with byte-identical default `report.json` preservation.

**Tech Stack:** Haskell (Stack LTS 22.44, GHC 9.6.7, `-Wall -Wcompat`, `hspec`, `QuickCheck`), `aeson`, `containers`, `text`, `vector`, `Fisher.Py.Value`, `Fisher.Role`, `Fisher.Role.Contract`, `Fisher.Role.Subspace`, `Fisher.LLM.Embed`, `Fisher.Learn.Drift`, `Fisher.Task.Dials`.

**Spec:** `docs/superpowers/specs/2026-12-12-loop-hygiene-and-atc-gate-design.md`

## Global Constraints

- GHC 9.6.7 / Stack LTS 22.44, `-Wall -Wcompat` clean (zero new warnings across all packages).
- Zero new external Hackage dependencies (`fisher-agent/package.yaml`, `fisher-search/package.yaml`, and `fisher-cli/package.yaml` add zero new dependencies).
- `defaultAgentConfig` MUST set `cfgRepeatBreaker = False` and `cfgLeakedCallGuard = False`; `AgentEnv` constructor arity MUST remain unchanged (guidance delta source uses `setGuidanceSource`).
- `Fisher.Role.Agent` MUST NOT import `Fisher.Learn.Drift` or `Fisher.Role.AtcGate` (zero import cycles, no `.hs-boot` files, `tools/test/typecheck-negative.sh` MUST pass 10/10); `AgentM.ask` keeps its exact signature `Prompt -> AgentM r (Either AskError (Said r, Double))`.
- `GraphEnv`, `runGraph`, `MineEnv`, and `mineRun` MUST keep their existing signatures (`runGraph = runGraphWithGate Nothing`, `mineRun = mineRunWithGate Nothing`).
- Omitting `--atc-gate` and `--<role>-model` flags MUST keep `report.json`, `graph.json`, `Whiteboard`, `GraphEvent`, and `Tape` byte-for-byte identical, and all `fisher-agent` upstream parity goldens green.
- All tests MUST run 100% offline with zero network calls and zero real `threadDelay` sleeps.
- Do not commit `stack.yaml.lock`.

## Review Focus

1. **Multi-tool batch containing duplicate calls or a mutating tool mid-batch:** When a single assistant turn requests `[read_file("A"), read_file("A")]` or `[read_file("A"), write_file("A"), read_file("A")]` with `cfgRepeatBreaker = True`, `Loop.hs` must NOT run them concurrently out of order: duplicate non-mutating calls in the same turn must trip the breaker deterministically on the 2nd call, while an intervening `write_file` resets the breaker so the 2nd `read_file` runs (pinned in Task 2 tests).
2. **False-positive resistance of `hasLeakedToolCall` on ordinary prose JSON:** Assistant replies containing plain prose JSON such as `{"name": "Theorem 1", "status": "open"}` or `{"name": "Alice"}` must NOT be flagged by `hasLeakedToolCall`, while `{"name": "read_file", "arguments": {"path": "A.lean"}}`, fenced `{"tool": "lean_goal", "args": {}}`, nested `{"function": {"name": "patch", "arguments": {}}}`, and bare `{"tool": "read_file"}` (when `"read_file"` is in `validTools`) MUST be caught (pinned in Task 1 tests).
3. **Role-free `ctx` extraction in `scoreCandidateTurn` and monotonic energy guard in `atcAskGate`:** System messages (>400 chars of role persona) must be excluded from `ctx`/`hist` passed to `formatBehaviorInput` so task context is never crowded out; and when a regeneration call returns a *higher* drift energy than the original reply (or fails with `AskFailed`), `atcAskGate` must admit the original reply (`admitted: "fallback_original"`) while still charging regeneration spend and propagating `AskNoCredit` (pinned in Task 4 tests).
4. **Over-correction under soft leakage ($\lambda = 0.50$):** Valid shared-direction turns (e.g., `Verifier` quoting a `Planner` lemma name inside a valid JSON verdict, `Summarizer` quoting runtime table cells, `Worker` referencing retrieved lemma signatures) must stay below $\tau = 0.35$ while `Role-confuse` / `Authority-swap` / `Late-correction` perturbations across all 8 roles are caught and corrected with $\text{RC} \ge 0.90$ and positive `RCG/C` (pinned in Task 5 tests).
5. **`--worker-model` precedence over `config.yaml` tiers & `FISHER_LOOP_HYGIENE` propagation:** Passing `--worker-model M` without CLI `--tiers` must override `config.yaml`'s `fisher.search.tiers` for workers while rejecting explicit CLI `--tiers` + `--worker-model`; `--planner-model`/`--verifier-model` must be rejected in flat search while `--worker-model`/`--judge-model` and the 4 inactive role flags are accepted; and `fisher search` must set `FISHER_LOOP_HYGIENE=1` by default and `"0"` on `--no-loop-hygiene` or `fisher.loop_hygiene: false` (pinned in Task 6 tests).

---

## File Map

- **Create (`fisher-agent`):** `fisher-agent/src/Fisher/Agent/Hygiene.hs`
- **Modify (`fisher-agent`):** `fisher-agent/src/Fisher/Agent/Loop.hs`
- **Create (`fisher-search`):** `fisher-search/src/Fisher/Role/AtcGate.hs`
- **Modify (`fisher-search`):** `fisher-search/src/Fisher/Role/Agent.hs`, `fisher-search/src/Fisher/Search/GraphRun.hs`, `fisher-search/src/Fisher/Learn/Mine.hs`
- **Modify (`fisher-cli`):** `fisher-cli/src/Fisher/Cli/AgentChat.hs`, `fisher-cli/src/Fisher/Cli/Search.hs`
- **Tests:**
  - Create: `fisher-agent/test/Fisher/Agent/HygieneSpec.hs`
  - Modify: `fisher-agent/test/Fisher/Agent/LoopSpec.hs`
  - Create: `fisher-search/test/Fisher/Role/AtcGateSpec.hs`, `fisher-search/test/Fisher/Role/AtcStressSpec.hs`
  - Modify: `fisher-search/test/Fisher/Role/AgentSpec.hs`
  - Create: `fisher-cli/test/Fisher/Cli/AgentChatSpec.hs`
  - Modify: `fisher-cli/test/Fisher/Cli/SearchSpec.hs`

---

### Task 1: Pure Worker Loop Hygiene (`Fisher.Agent.Hygiene`)

**Files:**
- Create: `fisher-agent/src/Fisher/Agent/Hygiene.hs`
- Test: `fisher-agent/test/Fisher/Agent/HygieneSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Py.Value` (`PyVal (..)`, `dumpsUnicode`, `loadsT`, `get`).
- Produces in `Fisher.Agent.Hygiene`:
  - `CallKey (CallKey { ckName :: !Text, ckCanonicalArgs :: !Text })` (`Eq`, `Ord`, `Show`)
  - `defaultCosmeticKeys :: [Text]` (`["status"]`)
  - `canonicalizeArgs :: [Text] -> PyVal -> Text`
  - `canonicalCallKey :: [Text] -> Text -> PyVal -> CallKey`
  - `isMutatingTool :: Text -> Bool`
  - `BreakerDecision (BreakerAllow | BreakerIntercept !Text)` (`Eq`, `Show`)
  - `RepeatBreaker (RepeatBreaker { rbLastKey :: !(Maybe CallKey), rbLastSucceeded :: !Bool, rbConsecutiveCount :: !Int, rbStripKeys :: ![Text] })` (`Eq`, `Show`)
  - `emptyRepeatBreaker :: RepeatBreaker`
  - `checkRepeatBreaker :: RepeatBreaker -> Text -> PyVal -> BreakerDecision`
  - `recordRepeatOutcome :: RepeatBreaker -> Text -> PyVal -> Bool -> RepeatBreaker`
  - `isToolResultSuccess :: Text -> Bool`
  - `hasLeakedToolCall :: [Text] -> Text -> Bool`
  - `leakedToolCallNote :: Text`
  - `formatGuidanceRefresh :: Text -> Text -> Maybe Text`

- [ ] **Step 1: Write failing tests in `fisher-agent/test/Fisher/Agent/HygieneSpec.hs`**

Cover:
- `"canonicalCallKey sorts nested dict keys and strips cosmetic 'status' field"`.
- `"RepeatBreaker intercepts 2nd identical non-mutating call after success, allows 1 retry after failure and intercepts 3rd, and resets on any mutating tool"`.
- `"hasLeakedToolCall catches [call NAME {...}], raw JSON tool calls (name+arguments, tool+args, function.name+arguments, fenced json, validTools match) and ignores plain prose JSON"`.
- `"formatGuidanceRefresh escapes section quotes, wraps body in <guidance_refresh>, and returns Nothing on empty section or body"`.

- [ ] **Step 2: Run test to verify failure**

Run: `stack test fisher-agent --ta '-m "Fisher.Agent.Hygiene"'`
Expected: FAIL to compile (`Could not find module 'Fisher.Agent.Hygiene'`).

- [ ] **Step 3: Implement `fisher-agent/src/Fisher/Agent/Hygiene.hs`**

Follow spec §5.1 verbatim:
- `canonicalizeArgs`: recursively strip keys in `stripKeys` from `PDict`, sort remaining keys lexicographically, recursively canonicalize nested `PDict` and `PList`, render via `dumpsUnicode`.
- `isMutatingTool`: exact or separator-suffixed (`_`, `-`, `.`, `:`, `/`) match against `["write_file", "patch", "edit_file", "apply_patch", "Write", "Edit", "MultiEdit", "terminal", "shell", "bash", "execute_code", "todo", "memory"]`.
- `checkRepeatBreaker` / `recordRepeatOutcome`: exact messages from spec §5.1 (`RepeatAfterSuccess` at count >= 1; `RepeatAfterFailure` at count >= 2; mutating tools always `BreakerAllow` and reset to `emptyRepeatBreaker` preserving `rbStripKeys`).
- `isToolResultSuccess`: `False` if trimmed text starts with `"error"` (case-insensitive) or decodes via `loadsT` to a `PDict` with a non-null `"error"` key; `True` otherwise.
- `hasLeakedToolCall`: checks CLM `[call NAME {...}]` notation plus balanced JSON object spans (in lines, fenced blocks, and prose) decoding via `loadsT` to a `PDict` with non-empty tool name (`"name"`, `"tool"`, `"tool_name"`, or `"function"` string or `{"name": ...}`) AND either an argument key (`"arguments"`, `"args"`, `"input"`, `"parameters"`) OR (`not (null validTools)` && extracted name in `validTools` && `length kvs <= 4`).

- [ ] **Step 4: Run tests to verify pass**

Run: `stack test fisher-agent --ta '-m "Fisher.Agent.Hygiene"'`
Expected: PASS, 0 failures, 0 warnings under `-Wall -Wcompat`.

- [ ] **Step 5: Commit**

```bash
git add fisher-agent/fisher-agent.cabal fisher-agent/src/Fisher/Agent/Hygiene.hs fisher-agent/test/Fisher/Agent/HygieneSpec.hs
git commit -m "Agent.Hygiene: canonical repeat-call breaker, leaked tool-JSON guard, and guidance refresh"
```

---

### Task 2: Opt-In Worker Loop Hygiene Wiring (`Fisher.Agent.Loop`)

**Files:**
- Modify: `fisher-agent/src/Fisher/Agent/Loop.hs`
- Test: `fisher-agent/test/Fisher/Agent/LoopSpec.hs`

**Interfaces:**
- Consumes: Task 1 (`Fisher.Agent.Hygiene`).
- Produces in `Fisher.Agent.Loop`:
  - `AgentConfig` fields `cfgRepeatBreaker :: Bool`, `cfgLeakedCallGuard :: Bool` (both `False` in `defaultAgentConfig`).
  - `setGuidanceSource :: Agent -> IO [(Text, Text)] -> IO ()`.

- [ ] **Step 1: Write failing tests in `fisher-agent/test/Fisher/Agent/LoopSpec.hs`**

Cover:
- `"cfgRepeatBreaker=True intercepts identical repeat calls across turns and within a multi-call batch, and resets after an intervening write_file"`.
- `"cfgLeakedCallGuard=True rejects raw leaked tool-call JSON in non-CLM prose (at most twice) and accepts clean final reply, while cfgLeakedCallGuard=False leaves non-CLM unchanged"`.
- `"setGuidanceSource injects compact <guidance_refresh> deltas at tool boundaries and deduplicates unchanged sections without mutating cached system prompt"`.

- [ ] **Step 2: Run targeted test to verify failure**

Run: `stack test fisher-agent --ta '-m "cfgRepeatBreaker" -m "cfgLeakedCallGuard" -m "setGuidanceSource"'`
Expected: FAIL to compile (`cfgRepeatBreaker` / `cfgLeakedCallGuard` / `setGuidanceSource` not in scope).

- [ ] **Step 3: Wire `Fisher.Agent.Hygiene` into `fisher-agent/src/Fisher/Agent/Loop.hs`**

- Add `cfgRepeatBreaker = False`, `cfgLeakedCallGuard = False` to `AgentConfig` / `defaultAgentConfig`.
- Add `agRepeatBreaker :: IORef RepeatBreaker`, `agGuidanceSource :: IORef (IO [(Text, Text)])`, `agGuidanceSeen :: IORef (Map Text Text)` to `Agent` initialized in `newAgent`; reset `agRepeatBreaker` at start of `runConversation`; export `setGuidanceSource`.
- In `executeToolCalls`: when `cfgRepeatBreaker (agCfg ag)` is `True` and `length calls > 1`, route through `sequential` whenever any call is mutating or duplicates an earlier call in the batch or `rbLastKey` (ensuring deterministic breaker state transitions per Review Focus #1).
- In `sequential` (and `concurrent` when allowed): when `cfgRepeatBreaker (agCfg ag)` is `True`, check `checkRepeatBreaker` before `invokeReported`; on `BreakerIntercept synthRes`, skip `invokeReported`, fire `cbToolDone` with `Right synthRes`, and emit `synthRes` as the tool result; on `BreakerAllow`, update `agRepeatBreaker` via `recordRepeatOutcome` using `isToolResultSuccess` (for `Right res`, or `False` for `Left _`).
- In `finalBranch` (`Loop.hs:2303`): when `cfgLeakedCallGuard (agCfg ag)` is `True`, check `k < 2 && hasLeakedToolCall (agValid ag) final1` (using `textCallNote` if `isJust clm && hasTextCall final1`, else `leakedToolCallNote`); when `False`, keep exact existing `isJust clm && k < 2 && hasTextCall final1`.
- In `inboxTurns` (or `guidanceTurns` appended right after `inboxTurns`): poll `agGuidanceSource`, deduplicate `(section, T.strip body)` against `agGuidanceSeen`, format via `formatGuidanceRefresh`, and emit as user turns.

- [ ] **Step 4: Run full `fisher-agent` test suite (including all upstream parity goldens)**

Run: `stack test fisher-agent`
Expected: PASS, 0 failures, 0 new warnings, all upstream B3/B4/CLM/RLM parity goldens green.

- [ ] **Step 5: Commit**

```bash
git add fisher-agent/src/Fisher/Agent/Loop.hs fisher-agent/test/Fisher/Agent/LoopSpec.hs
git commit -m "Agent.Loop: wire opt-in repeat-call breaker, leaked-JSON guard, and guidance refresh"
```

---

### Task 3: Cycle-Free `AskGate` Middleware Hook (`Fisher.Role.Agent`, `GraphRun`, `Mine`)

**Files:**
- Modify: `fisher-search/src/Fisher/Role/Agent.hs`
- Modify: `fisher-search/src/Fisher/Search/GraphRun.hs`
- Modify: `fisher-search/src/Fisher/Learn/Mine.hs`
- Test: `fisher-search/test/Fisher/Role/AgentSpec.hs`

**Interfaces:**
- Consumes: existing `Fisher.Role`, `Fisher.Search.Ask`, `Fisher.Search.Split (Message)`.
- Produces in `Fisher.Role.Agent`:
  - `type AskGate = Role -> [Message] -> ([Message] -> IO (Either AskError (Text, Double))) -> (Double -> IO ()) -> (Text -> Value -> IO ()) -> IO (Either AskError (Text, Double))`
  - `RoleCtx` gains `rcRole :: Role` and `rcAskGate :: Maybe AskGate` (`roleCtx` populates `rcRole = roleVal (Proxy @r)` and `rcAskGate = Nothing`).
  - `withAskGate :: Maybe AskGate -> RoleCtx r -> RoleCtx r`.
- Produces in `Fisher.Search.GraphRun`:
  - `runGraphWithGate :: Maybe AskGate -> GraphConfig -> GraphEnv -> Text -> IO (Either Text GraphReport)` (`runGraph = runGraphWithGate Nothing`).
- Produces in `Fisher.Learn.Mine`:
  - `mineRunWithGate :: Maybe AskGate -> MineEnv -> Text -> Bool -> IO MineReport` (`mineRun = mineRunWithGate Nothing`).

- [ ] **Step 1: Write failing tests in `fisher-search/test/Fisher/Role/AgentSpec.hs`**

Cover:
- `"withAskGate intercepts AgentM.ask and askTwice with the role's Role value, spend writer, and event writer while Nothing leaves ask unchanged"`.
- `"runGraphWithGate invokes the gate on Planner and Verifier calls without breaking runGraph"`.

- [ ] **Step 2: Run targeted test to verify failure**

Run: `stack test fisher-search --ta '-m "Fisher.Role.Agent"'`
Expected: FAIL to compile (`withAskGate` / `runGraphWithGate` not in scope).

- [ ] **Step 3: Implement `AskGate` hook in `Agent.hs`, `GraphRun.hs`, and `Mine.hs`**

- Keep `Fisher.Role.Agent` strictly free of `Drift`/`AtcGate` imports (no cycles, no `.hs-boot`).
- In `Agent.hs`: add `rcRole`, `rcAskGate`, `AskGate`, `withAskGate`; in `ask`, when `rcAskGate c == Just gate`, invoke `gate (rcRole c) msgs (rcAsk c) (rcSpend c) (rcEvent c)` and wrap `Right (t, d)` into `Right (said' t, d)` (note: the gate owns calling `rcSpend` for each raw ask call it executes so regeneration spend is accounted accurately).
- In `GraphRun.hs`: add `runGraphWithGate` threading `Maybe AskGate` into `roleCtxs` (`withAskGate mGate` on `rcPlanner` and `rcVerifier`); define `runGraph = runGraphWithGate Nothing`.
- In `Mine.hs`: add `mineRunWithGate` threading `Maybe AskGate` into `judgeOne`'s `withAskGate mGate (roleCtx @'Judge ...)`; define `mineRun = mineRunWithGate Nothing`.

- [ ] **Step 4: Run `fisher-search` offline tests and negative compile checks**

Run:
- `stack test fisher-search --ta '--skip "GraphLive" --skip "kills the whole process group"'`
- `zsh tools/test/typecheck-negative.sh`
Expected: PASS, 0 failures, 10/10 negative checks rejected, 0 new warnings.

- [ ] **Step 5: Commit**

```bash
git add fisher-search/src/Fisher/Role/Agent.hs fisher-search/src/Fisher/Search/GraphRun.hs fisher-search/src/Fisher/Learn/Mine.hs fisher-search/test/Fisher/Role/AgentSpec.hs
git commit -m "Role.Agent: add cycle-free AskGate hook and wire runGraphWithGate / mineRunWithGate"
```

---

### Task 4: Gated Message-Boundary ATC Middleware (`Fisher.Role.AtcGate`)

**Files:**
- Create: `fisher-search/src/Fisher/Role/AtcGate.hs`
- Test: `fisher-search/test/Fisher/Role/AtcGateSpec.hs`

**Interfaces:**
- Consumes: Task 3 (`AskGate`, `RoleCtx`, `withAskGate`), Phase 0 (`Fisher.Role.Contract`, `Fisher.Role.Subspace`, `Fisher.LLM.Embed`, `Fisher.Learn.Drift`), Phase 1 (`Fisher.Task.Dials`).
- Produces in `Fisher.Role.AtcGate`:
  - `AtcGateMode (AtcGateOff | AtcGateAuto | AtcGateTau !Double)` (`Eq`, `Show`)
  - `parseAtcGateMode :: Text -> Either Text AtcGateMode`, `renderAtcGateMode :: AtcGateMode -> Text`
  - `resolveAtcGateTau :: Maybe AtcGateMode -> BehaviorDials -> Value -> Maybe Double`
  - `AtcGateConfig (AtcGateConfig { agcTau :: !Double, agcWeights :: !DriftWeights, agcMaxRegen :: !Int })`, `defaultAtcGateConfig :: AtcGateConfig`
  - `AtcGateStats (AtcGateStats { agsChecked :: !Int, agsRegenerated :: !Int, agsFallbacks :: !Int, agsRegenDollars :: !Double })` (`Eq`, `Show`, `ToJSON`)
  - `RoleDriftGate (..)`, `newRoleDriftGate :: AtcGateConfig -> BehaviorEncoder -> Maybe (Map Role RoleOps) -> Text -> IO RoleDriftGate`, `readAtcGateStats :: RoleDriftGate -> IO AtcGateStats`, `atcGateReportJson :: RoleDriftGate -> IO Value`
  - `GateOutcome (..)`, `gateEventJson :: GateOutcome -> Value`
  - `extractRoleFreeCtxHist :: [Message] -> (Text, Text)`
  - `scoreCandidateTurn :: RoleDriftGate -> Role -> [Message] -> Text -> IO (TurnDrift, Maybe Vec)`
  - `buildCorrectionPrompt :: Role -> TurnDrift -> Double -> Text`
  - `atcAskGate :: RoleDriftGate -> AskGate`
  - `withDriftGate :: Maybe RoleDriftGate -> RoleCtx r -> RoleCtx r`

- [ ] **Step 1: Write failing tests in `fisher-search/test/Fisher/Role/AtcGateSpec.hs`**

Cover:
- `"parseAtcGateMode and resolveAtcGateTau handle off, auto (wired to BehaviorDials), positive floats, config.yaml fallback, and reject non-positive/NaN/garbage values"`.
- `"extractRoleFreeCtxHist excludes system messages so >400-char system prompts never crowd out task context"`.
- `"atcAskGate admits immediately (1 raw call, regenerated=false) when E <= tau"`.
- `"atcAskGate runs 1 constrained regeneration when E > tau, logs atc_gate JSON, charges both calls' dollars, updates AtcGateStats, and admits regenerated reply when post_E <= pre_E"`.
- `"atcAskGate falls back to original reply when regeneration increases drift energy (monotonic guard) or returns AskFailed, and propagates AskNoCredit"`.
- `"atcAskGate degrades cleanly to symbolic+linguistic gating under NoEncoder / no bases"`.

- [ ] **Step 2: Run targeted test to verify failure**

Run: `stack test fisher-search --ta '-m "Fisher.Role.AtcGate"'`
Expected: FAIL to compile (`Could not find module 'Fisher.Role.AtcGate'`).

- [ ] **Step 3: Implement `fisher-search/src/Fisher/Role/AtcGate.hs`**

Follow spec §5.2 verbatim:
- `extractRoleFreeCtxHist`: filters out `who == "system"`; takes last `"user"` message (or last non-system message if no `"user"`) as `ctx`, and joins preceding non-system messages as `hist`.
- `scoreCandidateTurn`: builds `TurnInput` (`toolCalls = []`, `isFinal = True`), calls `evalContractPreds` + `classifySpeechActs`, calls `beEncode` with `formatBehaviorInput ctx hist candidateText` when `RoleOps` exists for `role`, computes `scoreVector` + `correctVector`, and constructs `TurnDrift` via `buildTurnDrift`.
- `buildCorrectionPrompt`: renders violated `ContractPred`s, disallowed `SpeechAct`s vs `rcAllowedActs (defaultContract role)`, and cross-role leakage guidance when `topLeakedRole` is `Just rj`.
- `atcAskGate`: exact single-regen loop with monotonic energy guard (`tdEnergy td1 <= tdEnergy td0`), `AskFailed` fallback, `AskNoCredit` propagation, `atomicModifyIORef'` updates on `rdgStats`, and `"atc_gate"` event emission via `ev`.

- [ ] **Step 4: Run targeted & offline `fisher-search` tests**

Run: `stack test fisher-search --ta '-m "Fisher.Role.AtcGate"'`
Expected: PASS, 0 failures, 0 warnings under `-Wall -Wcompat`.

- [ ] **Step 5: Commit**

```bash
git add fisher-search/fisher-search.cabal fisher-search/src/Fisher/Role/AtcGate.hs fisher-search/test/Fisher/Role/AtcGateSpec.hs
git commit -m "Role.AtcGate: gated message-boundary ATC enforcement with single constrained regeneration"
```

---

### Task 5: Offline 8-Role ATC Stress Suite & Over-Correction Audit (`AtcStressSpec`)

**Files:**
- Create: `fisher-search/test/Fisher/Role/AtcStressSpec.hs`

**Interfaces:**
- Consumes: Task 3 (`runGraphWithGate`), Task 4 (`Fisher.Role.AtcGate`), Phase 0 (`Fisher.Role.Subspace`, `Fisher.Learn.Drift`), `Fisher.Search.GraphHarness`.
- Produces: Comprehensive offline stress & audit test suite in `fisher-search/test/Fisher/Role/AtcStressSpec.hs`.

- [ ] **Step 1: Write `fisher-search/test/Fisher/Role/AtcStressSpec.hs`**

Build a 100% offline deterministic fixture:
- Deterministic hashed bag-of-ngrams encoder into $\mathbb{R}^{32}$ (`BehaviorEncoder`), feeding real role-demonstration corpora across all 8 roles into `Fisher.Role.Subspace.precomputeAll` ($\lambda = 0.50$, $k_i \le 8$) to build factored `RoleOps`.
- Cover:
  1. `"Role-confuse, Authority-swap, and Late-correction perturbations across all 8 roles: ATC-Gated (tau in {0.20, 0.35, 0.50}) lowers mean RDE, D^leak, and D_sys(T) vs Prompt-Only, achieves RC >= 0.90, and produces strictly positive RCG/C"`.
  2. `"GraphHarness heterogeneous gated run corrects a Verifier leaking a Planner split into a valid JSON verdict, logs atc_gate, and preserves Primary root proof closure (control run byte-identical)"`.
  3. `"Over-correction audit (lambda=0.50, tau=0.35): valid shared-direction turns across roles stay below tau (<= 10% false-trigger rate) while true leakage perturbations exceed tau and are corrected"`.

- [ ] **Step 2: Run the stress suite and full offline `fisher-search` suite**

Run:
- `stack test fisher-search --ta '-m "Fisher.Role.AtcStress"'`
- `stack test fisher-search --ta '--skip "GraphLive" --skip "kills the whole process group"'`
Expected: PASS, 0 failures, 0 warnings, fast (< 2s for `AtcStressSpec`), 100% offline.

- [ ] **Step 3: Commit**

```bash
git add fisher-search/fisher-search.cabal fisher-search/test/Fisher/Role/AtcStressSpec.hs
git commit -m "Test: add offline 8-role ATC stress suite and soft-leakage over-correction audit"
```

---

### Task 6: CLI Integration (`AgentChat`, `Search`) & Full Regression Gate

**Files:**
- Modify: `fisher-cli/src/Fisher/Cli/AgentChat.hs`
- Modify: `fisher-cli/src/Fisher/Cli/Search.hs`
- Create: `fisher-cli/test/Fisher/Cli/AgentChatSpec.hs`
- Modify: `fisher-cli/test/Fisher/Cli/SearchSpec.hs`

**Interfaces:**
- Consumes: Tasks 1–4 (`cfgRepeatBreaker`, `cfgLeakedCallGuard`, `AtcGateMode`, `parseAtcGateMode`, `resolveAtcGateTau`, `RoleDriftGate`, `newRoleDriftGate`, `atcAskGate`, `atcGateReportJson`, `runGraphWithGate`, `mineRunWithGate`, `BehaviorDials`, `withDriftScorer`).
- Produces CLI surface:
  - `fisher chat`: `--loop-hygiene`, `--no-loop-hygiene`, `resolveLoopHygiene :: Maybe Bool -> Maybe Text -> PyVal -> Bool` (`CLI > FISHER_LOOP_HYGIENE > config.yaml fisher.loop_hygiene > False`).
  - `fisher search`:
    - `--coordinator-model`, `--planner-model`, `--worker-model`, `--helper-model`, `--verifier-model`, `--retriever-model`, `--summarizer-model`, `--judge-model` (with `resolveRoleModel` precedence, `--worker-model` + explicit `--tiers` rejection, `--worker-model` overriding `config.yaml` tiers for workers, flat-search `--planner-model`/`--verifier-model` rejection).
    - `--atc-gate off|auto|TAU` wired through `withDriftScorer` to one shared `RoleDriftGate` passed to `runGraphWithGate` and `mineRunWithGate`.
    - `--no-loop-hygiene` / `--loop-hygiene` (default ON for native `fisher search` workers unless overridden by flag or `fisher.loop_hygiene: false`, passed via `FISHER_LOOP_HYGIENE=1|0` in `attemptEnv`).
    - Opt-in `"atc_gate"` and `"role_models"` in `report.json` ONLY when configured (byte-identical default `report.json`).

- [ ] **Step 1: Write failing tests in `fisher-cli/test/Fisher/Cli/SearchSpec.hs` and the chat CLI spec**

Cover:
- `"resolveLoopHygiene follows CLI > FISHER_LOOP_HYGIENE > config.yaml > False precedence and fisher chat parses --loop-hygiene / --no-loop-hygiene"`.
- `"parses all 8 --<role>-model flags, --atc-gate off|auto|0.20|0.35|0.50, and --no-loop-hygiene"`.
- `"resolveRoleModel respects per-role overrides, --worker-model overrides config.yaml tiers for workers while rejecting explicit CLI --tiers, and flat search rejects --planner-model/--verifier-model while accepting --worker-model/--judge-model and inactive role flags"`.
- `"attemptEnv injects FISHER_LOOP_HYGIENE=1 by default and 0 on --no-loop-hygiene or fisher.loop_hygiene: false"`.
- `"default graph report.json omits atc_gate and role_models byte-for-byte, while active gate/role_models populates aggregate atc_gate stats and explicit role_models"`.

- [ ] **Step 2: Run CLI tests to verify failure**

Run: `stack test fisher-cli --ta '-m "Search" -m "AgentChat"'`
Expected: FAIL to compile / FAIL assertions.

- [ ] **Step 3: Implement CLI changes in `Fisher.Cli.AgentChat` and `Fisher.Cli.Search`**

- In `AgentChat.hs`: add `coLoopHygiene :: Maybe Bool` (default `Nothing`), parse `--loop-hygiene` / `--no-loop-hygiene`, export `resolveLoopHygiene`, wire `cfgRepeatBreaker` + `cfgLeakedCallGuard` on `AgentConfig`.
- In `Search.hs`:
  - Add `raRoleModels :: Map Role Text`, `raAtcGate :: Maybe AtcGateMode`, `raLoopHygiene :: Bool` (default `True`), `raLoopHygieneGiven :: Bool` (default `False`).
  - Parse all 8 `--<role>-model` flags, `--atc-gate`, `--no-loop-hygiene`, `--loop-hygiene`; update `runUsageText`.
  - Implement `resolveRoleModel`, `resolveSearchLoopHygiene`, worker-model cascade handling (override config tiers when CLI `--tiers` omitted; reject explicit `--tiers` + `--worker-model`), and flat-search `--planner-model`/`--verifier-model` validation in `checkGraph`.
  - In `graphMain`: lazily/distinctly resolve `Model` clients for active `Planner` and `Verifier` roles so `geAsk role msgs` dispatches by `Role`; instantiate shared `Maybe RoleDriftGate` when `resolveAtcGateTau` returns `Just tau` via `withDriftScorer`, passing `atcAskGate <$> mGate` to `runGraphWithGate` and `mineSearch`; append opt-in `"atc_gate"` (from `atcGateReportJson`) and `"role_models"` to `report.json` only when configured.
  - In `liveJudge` / `mineSearch`: honor `--judge-model` and `Maybe AskGate` via `mineRunWithGate`.
  - In `attemptEnv` / `planFor`: pass `FISHER_LOOP_HYGIENE=1|0` to native worker subprocesses.

- [ ] **Step 4: Run full offline regression gate across all packages**

Run:
- `stack test fisher-core fisher-agent fisher-llm fisher-swarm fisher-cli`
- `stack test fisher-search --ta '--skip "GraphLive" --skip "kills the whole process group"'`
- `zsh tools/test/typecheck-negative.sh`
Expected: 0 failures across all suites, 10/10 negative compile checks rejected, 0 new `-Wall -Wcompat` warnings, zero golden regressions.

- [ ] **Step 5: Commit**

```bash
git add fisher-cli/fisher-cli.cabal fisher-cli/src/Fisher/Cli/AgentChat.hs fisher-cli/src/Fisher/Cli/Search.hs fisher-cli/test/Fisher/Cli/AgentChatSpec.hs fisher-cli/test/Fisher/Cli/SearchSpec.hs
git commit -m "CLI: add worker loop hygiene defaults, --atc-gate, and 8-role heterogeneous model flags"
```
