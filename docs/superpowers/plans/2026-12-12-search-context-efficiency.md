# Phase 3: Search, Deferred Tool Discovery & Context/Compute Efficiency Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Cut input-token burn and keep prompt-cache prefixes constant by adding opt-in deferred tool discovery (`search_tools` + `call_tool`), strategy-independent `call_id` spill storage + `read_stored(grep_pattern)` + persistent process logs, dual-mode hop-bounded retrieval with asymmetric verbosity, TTL-cached prompt-guided `web_fetch`, compact task metadata budgets + `computeKey`, and bounded RLM inspection.

**Architecture:** Four focused new modules (`Fisher.Tools.Deferred`, `Fisher.Agent.Context.SpillStore`, `Fisher.Search.DualRetrieval`, `Fisher.Task.Budget`) plus surgical opt-in hooks in `ClmStore.hs`, `Process.hs`, `Loop.hs`, `Replay.hs`, `Web.hs`, `Task.Types`/`Dag`, `rlm_repl.py`, `AgentChat.hs`, and `Search.hs`. All upstream parity defaults remain `False` in `fisher-tools`/`fisher-mcp`/`fisher-agent`/`fisher-rlm`/`fisher chat`, while native `fisher search` workers turn `FISHER_SPILL_STORE=1` ON by default (off-switch `--no-spill-store`) and keep `--deferred-tools` opt-in.

**Tech Stack:** Haskell (Stack LTS 22.44, GHC 9.6.7, `-Wall -Wcompat`, `hspec`, `QuickCheck`), Python 3.9+ stdlib (`fisher-rlm`), `aeson`, `containers`, `text`, `time`, `Fisher.Py.Value`, `Fisher.Py.Re`, `Fisher.Atomic`, `Fisher.Tools.Registry`, `Fisher.Search.Index`, `Fisher.Search.Bm25`.

**Spec:** `docs/superpowers/specs/2026-12-12-search-context-efficiency-design.md`

## Global Constraints

- GHC 9.6.7 / Stack LTS 22.44, `-Wall -Wcompat` clean (zero new warnings across all packages).
- Zero new external Hackage dependencies across all `package.yaml` files.
- `defaultAgentConfig` MUST set `cfgSpillStore = False` and `cfgSpillThreshold = 8000`; `AgentEnv`, `ProcessEnv`, and `WebEnv` constructor arities MUST remain unchanged.
- `ClmStore.readStored` MUST keep its exact 5-argument signature; `readStoredSchema` keeps `"required": ["id", "from_line", "to_line"]`; CLM-with-store MUST strip upfront `spillReadStoredSchema` and deduplicate `"read_stored"` by tool name so CLM replay goldens stay byte-identical.
- `SpillStore` MUST honor `scWriteDisk = envWriteFiles env` (zero disk writes during `fisher replay` while serving spilled items from in-memory `seContent`).
- Deferred mode MUST keep the top-level `tools` JSON array constant across turns (`dcatEagerDefs`), strictly enforce `tcEnabledTools` in `dispatchDeferredCall`, and compute `stream-json` `mcp_servers` `"connected"` status against pre-deferral `defs0`.
- `Native.hs` (`fisher acp` / `fisher cron`) MUST remain untouched in Phase 3.
- Default `report.json`, `graph.json`, `Whiteboard`, `GraphEvent`, `Facts.factsFor`, `Tape`, `TaskNode`/`BatchSpec` JSON (when `computeKey == Nothing`), and all upstream parity goldens MUST remain byte-for-byte identical when Phase 3 opt-in flags are omitted.
- All tests MUST run 100% offline with zero real network calls and zero `threadDelay` sleeps.
- Do not commit `stack.yaml.lock`.

## Review Focus

1. **Constant `tools` array & strict `tcEnabledTools` enforcement under `call_tool`:** Calling `search_tools(select=[...])` or `search_tools(query=...)` must NEVER mutate `dcatEagerDefs`; `dispatchDeferredCall` must reject recursive `"call_tool"`/`"search_tools"`, non-object `arguments`, tools outside `dcatDeferred`, and any tool excluded by `tcEnabledTools = Just subset` (pinned in Task 1 tests).
2. **Read-only Replay (`scWriteDisk = False`) & CLM-with-store `read_stored` collision prevention:** When `cfgSpillStore = True` and `envWriteFiles = False`, spilling a large tool result must perform zero disk writes while `read_stored("stored:<id>", grep_pattern=...)` still succeeds from memory; and activating CLM-with-store on a `cfgSpillStore = True` agent must produce at most one `"read_stored"` tool in the API request (pinned in Tasks 2 & 3 tests).
3. **`webFetch` TTL expiry, `weAux` fallback, and non-caching of HTTP errors:** With an injected clock (zero sleeps), a second `webFetch` within 900s must hit cache with 0 transport/aux calls, a call at `t + 901s` must re-fetch, `AuxNoProvider`/`AuxFailed` must fall back to cleaned raw text capped at `maxChars` (`"extracted": false`), and HTTP 500/transport errors must NEVER be cached (pinned in Task 3 tests).
4. **Dual-Mode Retrieval mutual exclusivity, cycle-safe unlimited hops, and separated static priors:** Passing both `"query"` and any exact filter key in JSON must return `Left`; `max_hops = -1` on cyclic `eUses` must terminate without duplicating hits and render direct hits with full signatures vs. neighbors as compact 1-line summaries; and a high-relevance `PriorLow` entry must outrank a low-relevance `PriorHigh` entry in semantic mode (pinned in Task 4 tests).
5. **Backward-compatible `compute_key` JSON & CLI flag/env precedence:** Phase 1 `TaskNode` JSON without `"compute_key"` must decode with `tnComputeKey = Nothing`, and encoding `tnComputeKey = Nothing` must omit `"compute_key"`; `FISHER_SPILL_STORE=1` must be injected by default in `fisher search` (overridable via `--no-spill-store` or `fisher.spill_store: false`) while `FISHER_DEFERRED_TOOLS` defaults to `"0"` unless `--deferred-tools` or `fisher.tools.deferred: true` is set (pinned in Tasks 5 & 6 tests).

---

## File Map

- **Create (`fisher-tools`):** `fisher-tools/src/Fisher/Tools/Deferred.hs`, `fisher-tools/test/Fisher/Tools/DeferredSpec.hs`
- **Create (`fisher-agent`):** `fisher-agent/src/Fisher/Agent/Context/SpillStore.hs`, `fisher-agent/test/Fisher/Agent/Context/SpillStoreSpec.hs`
- **Modify (`fisher-agent`):** `fisher-agent/src/Fisher/Agent/Context/ClmStore.hs`, `fisher-agent/src/Fisher/Agent/Tools/Process.hs`, `fisher-agent/src/Fisher/Agent/Loop.hs`, `fisher-agent/src/Fisher/Agent/Replay.hs`, `fisher-agent/src/Fisher/Agent/Tools/Web.hs`
- **Modify (`fisher-agent/test`):** `fisher-agent/test/Fisher/Agent/ClmStoreSpec.hs`, `fisher-agent/test/Fisher/Agent/ProcessSpec.hs`, `fisher-agent/test/Fisher/Agent/LoopSpec.hs`, `fisher-agent/test/Fisher/Agent/WebSpec.hs`
- **Create (`fisher-search`):** `fisher-search/src/Fisher/Search/DualRetrieval.hs`, `fisher-search/test/Fisher/Search/DualRetrievalSpec.hs`
- **Create (`fisher-core`):** `fisher-core/src/Fisher/Task/Budget.hs`, `fisher-core/test/Fisher/Task/BudgetSpec.hs`
- **Modify (`fisher-core`):** `fisher-core/src/Fisher/Task/Types.hs`, `fisher-core/src/Fisher/Task/Dag.hs`, `fisher-core/test/Fisher/Task/DagSpec.hs`
- **Modify (`fisher-rlm`):** `fisher-rlm/data/rlm_repl.py`, `fisher-rlm/src/Fisher/RLM/Prompt.hs`, `fisher-rlm/test/Fisher/RLM/ReplSpec.hs`
- **Modify (`fisher-cli`):** `fisher-cli/src/Fisher/Cli/AgentChat.hs`, `fisher-cli/src/Fisher/Cli/Search.hs`, `fisher-cli/test/Fisher/Cli/AgentChatSpec.hs`, `fisher-cli/test/Fisher/Cli/SearchSpec.hs`

---

### Task 1: Deferred Tool Discovery & Cache-Friendly `call_tool` Proxy (`Fisher.Tools.Deferred`)

**Files:**
- Create: `fisher-tools/src/Fisher/Tools/Deferred.hs`
- Create: `fisher-tools/test/Fisher/Tools/DeferredSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Tools.Registry` (`Registry`, `ToolCtx (..)`, `handleFunctionCall`, `toolsetForTool`), `Fisher.Py.Value` (`PyVal (..)`, `dumpsAscii`, `dumpsUnicode`, `get`, `pyStrOf`).
- Produces in `Fisher.Tools.Deferred`:
  - `DeferredConfig (DeferredConfig { dcEagerTools :: !(S.Set Text), dcSearchLimit :: !Int, dcMaxCatalogLine :: !Int })`, `defaultDeferredConfig :: DeferredConfig`
  - `DeferredEntry (DeferredEntry { deName :: !Text, deToolset :: !Text, deOneLine :: !Text, deSchema :: !PyVal })`
  - `DeferredCatalog (DeferredCatalog { dcatEagerDefs :: ![PyVal], dcatDeferred :: !(M.Map Text DeferredEntry), dcatGroups :: ![(Text, [Text])] })`
  - `buildDeferredCatalog :: DeferredConfig -> Registry -> [PyVal] -> IO DeferredCatalog`
  - `searchToolsSchema :: PyVal`, `callToolSchema :: PyVal`
  - `renderCatalogSummary :: DeferredCatalog -> Text`
  - `searchDeferredTools :: DeferredConfig -> DeferredCatalog -> PyVal -> Text`
  - `dispatchDeferredCall :: Registry -> DeferredCatalog -> ToolCtx -> PyVal -> IO Text`

- [ ] **Step 1: Write failing tests in `fisher-tools/test/Fisher/Tools/DeferredSpec.hs`**

Cover:
- `"buildDeferredCatalog partitions eager vs deferred tools, omits proxies when nothing is deferred, caps 1-line catalog entries at 125 chars, and keeps dcatEagerDefs constant across search_tools calls"`.
- `"searchDeferredTools supports grouped catalog overview, batch select=[...] with unknown reporting, and name-first ranked query with limit=8 clamping"`.
- `"dispatchDeferredCall dispatches allowed deferred tools via handleFunctionCall, rejects recursive call_tool/search_tools, rejects non-object arguments, and strictly enforces tcEnabledTools allow-lists"`.

- [ ] **Step 2: Run targeted test to verify failure**

Run: `stack test fisher-tools --ta '-m "Fisher.Tools.Deferred"'`
Expected: FAIL to compile (`Could not find module 'Fisher.Tools.Deferred'`).

- [ ] **Step 3: Implement `fisher-tools/src/Fisher/Tools/Deferred.hs`**

Follow spec §5.1 verbatim:
- `defaultDeferredConfig`: eager set `["read_file", "write_file", "patch", "search_files", "terminal", "todo", "memory", "read_stored", "recall"]`, `dcSearchLimit = 8`, `dcMaxCatalogLine = 125`.
- `buildDeferredCatalog`: leaves `dcatEagerDefs = fullDefs` when zero tools are deferred; otherwise `eagerDefs <> [searchToolsSchema, callToolSchema]`; groups deferred entries by toolset (`toolsetForTool`, fallback `"mcp_" <> server` or `"other"`) with sorted names.
- `searchDeferredTools`: exact 3 modes (batch `select`, name-first ranked `query` clamped to `[1 .. dcSearchLimit]`, grouped catalog overview).
- `dispatchDeferredCall`: rejects missing/empty `name`, rejects `"call_tool"`/`"search_tools"`, rejects non-`PDict` `arguments` (defaulting missing/`PNull` to `PDict []`), verifies `M.member targetName (dcatDeferred cat)` AND `maybe True (targetName `elem`) (tcEnabledTools ctx)`, then calls `handleFunctionCall reg ctx targetName targetArgs`.

- [ ] **Step 4: Run `fisher-tools` full test suite**

Run: `stack test fisher-tools`
Expected: PASS, 0 failures, 0 new warnings under `-Wall -Wcompat`.

- [ ] **Step 5: Commit**

```bash
git add fisher-tools/fisher-tools.cabal fisher-tools/src/Fisher/Tools/Deferred.hs fisher-tools/test/Fisher/Tools/DeferredSpec.hs
git commit -m "Tools.Deferred: add deferred tool catalog, search_tools, and cache-friendly call_tool proxy"
```

---

### Task 2: Strategy-Independent `SpillStore`, `ClmStore` `grep_pattern`, & Persistent Process Logs

**Files:**
- Create: `fisher-agent/src/Fisher/Agent/Context/SpillStore.hs`
- Modify: `fisher-agent/src/Fisher/Agent/Context/ClmStore.hs`
- Modify: `fisher-agent/src/Fisher/Agent/Tools/Process.hs`
- Create: `fisher-agent/test/Fisher/Agent/Context/SpillStoreSpec.hs`
- Modify: `fisher-agent/test/Fisher/Agent/ClmStoreSpec.hs`, `fisher-agent/test/Fisher/Agent/ProcessSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Py.Value`, `Fisher.Py.Re`, `Fisher.Atomic`.
- Produces in `Fisher.Agent.Context.SpillStore`:
  - `SpillConfig (SpillConfig { scDir :: !FilePath, scWriteDisk :: !Bool, scThresholdChars :: !Int, scPreviewChars :: !Int, scMaxReadChars :: !Int })`, `defaultSpillConfig :: FilePath -> Text -> SpillConfig`
  - `SpillEntry (SpillEntry { seCallId :: !Text, seToolName :: !Text, seCharCount :: !Int, seLineCount :: !Int, sePath :: !FilePath, seContent :: !Text })`
  - `SpillStore`, `newSpillStore :: SpillConfig -> IO SpillStore`
  - `spillToolResult :: SpillStore -> Text -> Text -> Text -> IO (Text, Maybe SpillEntry)`
  - `readSpilled :: SpillStore -> Text -> Int -> Int -> Maybe Text -> IO Text`
  - `grepLines :: Text -> [Text] -> Either Text [(Int, Text)]`
  - `spillReadStoredSchema :: PyVal`
- Produces in `Fisher.Agent.Context.ClmStore`:
  - `readStoredGrep :: Integer -> Store -> Text -> Int -> Int -> Maybe Text -> Text` (with `readStored l s i f t = readStoredGrep l s i f t Nothing`)
  - `readStoredSchema` updated with optional `"grep_pattern"` property (`"required"` unchanged).
- Produces in `Fisher.Agent.Tools.Process`:
  - `setProcessLogDir :: ProcessRegistry -> Maybe FilePath -> IO ()` (keeping `ProcessEnv` unchanged).

- [ ] **Step 1: Write failing tests in `SpillStoreSpec.hs`, `ClmStoreSpec.hs`, and `ProcessSpec.hs`**

Cover:
- In `SpillStoreSpec.hs`:
  - `"spillToolResult spills oversized payloads atomically to disk, skips small payloads and read_stored/recall, and reloads from disk on fresh SpillStore"`.
  - `"spillToolResult with scWriteDisk=False performs zero disk writes while readSpilled serves line slices and grep_pattern matches from memory"`.
  - `"readSpilled grep_pattern searches past preview cutoff, reports invalid regex errors cleanly, and caps output at scMaxReadChars"`.
- In `ClmStoreSpec.hs`:
  - `"readStoredGrep filters matching lines with 1-based line numbers while Nothing stays identical to readStored"`.
- In `ProcessSpec.hs`:
  - `"setProcessLogDir auto-tees full stdout/stderr to <dir>/<session_id>.log and exposes log_path in poll/log while Nothing keeps output unchanged"`.

- [ ] **Step 2: Run targeted tests to verify failure**

Run: `stack test fisher-agent --ta '-m "SpillStore" -m "readStoredGrep" -m "setProcessLogDir"'`
Expected: FAIL to compile (`SpillStore` / `readStoredGrep` / `setProcessLogDir` not in scope).

- [ ] **Step 3: Implement `SpillStore.hs`, `ClmStore.hs` `readStoredGrep`, and `Process.hs` `setProcessLogDir`**

- In `SpillStore.hs`: follow spec §5.2 verbatim (`atomicWriteWith` when `scWriteDisk == True`, in-memory `seContent` always populated, `Re.compile [Re.IgnoreCase]` in `grepLines`, `readSpilled` stripping optional `"stored:"` prefix and supporting `toLine <= 0` as full-file search when `mGrep` is `Just`).
- In `ClmStore.hs`: add `readStoredGrep`, keep `readStored` calling `readStoredGrep ... Nothing`, add optional `"grep_pattern"` to `readStoredSchema`. Check if any existing `ClmStore*Spec` asserts exact JSON equality on `readStoredSchema` — if so, verify and keep CLM replay tests green!
- In `Process.hs`: add `prLogDir :: IORef (Maybe FilePath)` (initialized `Nothing`), `sLogPath :: Maybe FilePath`, export `setProcessLogDir`, append chunks to `sLogPath` in `spawnLocal`'s `reader` (creating parent dir once cleanly with `try @SomeException`), and append `("log_path", PStr (T.pack lp))` in `poll` and `readLog` ONLY when `Just lp <- sLogPath s`.

- [ ] **Step 4: Run targeted & `ClmStore`/`Process` tests**

Run: `stack test fisher-agent --ta '-m "SpillStore" -m "ClmStore" -m "Process"'`
Expected: PASS, 0 failures, 0 new warnings.

- [ ] **Step 5: Commit**

```bash
git add fisher-agent/fisher-agent.cabal fisher-agent/src/Fisher/Agent/Context/SpillStore.hs fisher-agent/src/Fisher/Agent/Context/ClmStore.hs fisher-agent/src/Fisher/Agent/Tools/Process.hs fisher-agent/test/Fisher/Agent/Context/SpillStoreSpec.hs fisher-agent/test/Fisher/Agent/ClmStoreSpec.hs fisher-agent/test/Fisher/Agent/ProcessSpec.hs
git commit -m "Agent: add strategy-independent SpillStore, ClmStore grep_pattern, and persistent process logs"
```

---

### Task 3: Opt-In `SpillStore` Wiring (`Loop.hs`/`Replay.hs`) & Cached Prompt-Guided `web_fetch` (`Web.hs`)

**Files:**
- Modify: `fisher-agent/src/Fisher/Agent/Loop.hs`
- Modify: `fisher-agent/src/Fisher/Agent/Replay.hs`
- Modify: `fisher-agent/src/Fisher/Agent/Tools/Web.hs`
- Modify: `fisher-agent/test/Fisher/Agent/LoopSpec.hs`, `fisher-agent/test/Fisher/Agent/WebSpec.hs`

**Interfaces:**
- Consumes: Task 2 (`SpillStore`, `ClmStore.readStoredGrep`).
- Produces in `Fisher.Agent.Loop`:
  - `AgentConfig` fields `cfgSpillStore :: Bool` (`False`), `cfgSpillThreshold :: Int` (`8000`).
- Produces in `Fisher.Agent.Tools.Web`:
  - `webFetchTtlSeconds :: Double` (`900.0`), `webFetchDefaultMaxChars :: Int` (`12000`)
  - `setWebClock :: WebEnv -> IO Double -> IO ()`
  - `preferDocUrl :: Text -> [Text]`
  - `webFetch :: WebEnv -> Text -> Text -> Maybe Int -> IO Text`
  - `registerWebFetchTool :: Registry -> WebEnv -> IO ()`

- [ ] **Step 1: Write failing tests in `LoopSpec.hs` and `WebSpec.hs`**

Cover:
- In `LoopSpec.hs`:
  - `"cfgSpillStore=True spills oversized tool outputs in default compressor mode, serves read_stored with grep_pattern, performs zero disk writes when envWriteFiles=False, and avoids duplicate read_stored schemas when CLM-with-store is active"`.
- In `WebSpec.hs`:
  - `"webFetch caches successful prompt-guided extractions for 900s, re-fetches after TTL expiry, prefers .md/llms.txt candidates, falls back to cleaned raw text on AuxNoProvider/AuxFailed, never caches HTTP errors, and registers without FIRECRAWL_API_KEY"`.

- [ ] **Step 2: Run targeted tests to verify failure**

Run: `stack test fisher-agent --ta '-m "cfgSpillStore" -m "webFetch"'`
Expected: FAIL to compile (`cfgSpillStore` / `webFetch` not in scope).

- [ ] **Step 3: Wire `SpillStore` into `Loop.hs`/`Replay.hs` and implement `webFetch` in `Web.hs`**

- In `Loop.hs`:
  - Add `cfgSpillStore = False`, `cfgSpillThreshold = 8000` to `AgentConfig`/`defaultAgentConfig`, and `agSpillStore :: Maybe SpillStore` on `Agent` (`scWriteDisk = envWriteFiles env`).
  - Append `spillReadStoredSchema` to initial `agTools` when `cfgSpillStore == True` and no tool named `"read_stored"` is present; update `syncRecallTool` to deduplicate `"read_stored"` by tool name, and in `setContextStrategy ag (UseClm setup)` strip `spillReadStoredSchema` when CLM store is active (Review Focus #2).
  - In `sequential` / `concurrent` tool result formatting: when `Just ss <- agSpillStore ag` and NOT in CLM-with-store mode, run `spillToolResult ss (pyStrOf (tcId tc)) name result` before `truncateResult`.
  - In `invoke`: pass optional `"grep_pattern"` in CLM `read_stored`, and route `read_stored` for `"stored:..."` or non-CLM sessions to `readSpilled ss`.
- In `Replay.hs`: initialize `cfgSpillStore` / `cfgSpillThreshold` in `configFromPy` and emit `"spill_store"` / `"spill_threshold"` in `configToPy` only when non-default (keeping default Replay JSON byte-identical).
- In `Web.hs`: keep `WebEnv` arity unchanged via internal `weFetchCache :: IORef (M.Map (Text, Text) (Double, Text))` and `weClock :: IORef (IO Double)` initialized in `newWebEnv`; export `setWebClock`, `preferDocUrl`, `webFetch`, `registerWebFetchTool` (own `"web_fetch"` toolset via `appendToToolsets`, `tdCheck = Nothing, tdRequiresEnv = []`, `weAux` input cap `max (maxChars * 4) 48000`, final content cap `maxChars`, fallback to cleaned raw text on `AuxNoProvider`/`AuxFailed`, never caching HTTP errors).

- [ ] **Step 4: Run full `fisher-agent` test suite (all upstream parity goldens)**

Run: `stack test fisher-agent`
Expected: PASS, 0 failures, 0 new warnings, all B3/B4/CLM/RLM/Web/Process parity goldens green.

- [ ] **Step 5: Commit**

```bash
git add fisher-agent/src/Fisher/Agent/Loop.hs fisher-agent/src/Fisher/Agent/Replay.hs fisher-agent/src/Fisher/Agent/Tools/Web.hs fisher-agent/test/Fisher/Agent/LoopSpec.hs fisher-agent/test/Fisher/Agent/WebSpec.hs
git commit -m "Agent: wire opt-in SpillStore into Loop/Replay and add TTL-cached prompt-guided web_fetch"
```

---

### Task 4: Dual-Mode Retrieval & Hop-Bounded Asymmetric Verbosity (`Fisher.Search.DualRetrieval`)

**Files:**
- Create: `fisher-search/src/Fisher/Search/DualRetrieval.hs`
- Create: `fisher-search/test/Fisher/Search/DualRetrievalSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Search.Index` (`Index (..)`, `Entry (..)`, `Kind (..)`, `kindText`, `importClosure`, `entryKey`, `privateKey`), `Fisher.Search.Bm25` (`corpus`, `rank`, `tokens`), `Fisher.Py.Re` (`compile`, `search`).
- Produces in `Fisher.Search.DualRetrieval`:
  - `ImportancePrior (PriorHigh | PriorMedium | PriorLow)` (`Eq`, `Ord`, `Show`, `Enum`, `Bounded`)
  - `HopLimit (HopsZero | HopsOne | HopsUnlimited)` (`Eq`, `Show`)
  - `ExactSpec (..)`, `defaultExactSpec :: ExactSpec`, `SemanticSpec (..)`, `defaultSemanticSpec :: Text -> SemanticSpec`
  - `RetrievalQuery (QueryExact !ExactSpec | QuerySemantic !SemanticSpec)` (`Eq`, `Show`)
  - `MatchVerbosity (FullDirect | CompactNeighbor !Int)` (`Eq`, `Show`)
  - `RetrievalHit (..)`, `RetrievalResponse (..)` (`Eq`, `Show`, `ToJSON`)
  - `parseRetrievalQuery :: Value -> Either Text RetrievalQuery`
  - `classifyPrior :: Entry -> ImportancePrior`
  - `runDualRetrieval :: Index -> FilePath -> Int -> RetrievalQuery -> Either Text RetrievalResponse`
  - `renderDualRetrieval :: Int -> RetrievalResponse -> Text`

- [ ] **Step 1: Write failing tests in `fisher-search/test/Fisher/Search/DualRetrievalSpec.hs`**

Cover:
- `"parseRetrievalQuery enforces strict mutual exclusivity between query and exact filters, validates max_hops in {0, 1, -1}, and rejects empty requests"`.
- `"runDualRetrieval exact mode applies ids/regex/kind/module/owner filters with file visibility and expands eUses via cycle-safe BFS for max_hops 0, 1, and -1 with asymmetric verbosity"`.
- `"runDualRetrieval semantic mode labels results non-exhaustive and separates static ImportancePrior so a high-relevance PriorLow entry outranks a low-relevance PriorHigh entry"`.

- [ ] **Step 2: Run targeted test to verify failure**

Run: `stack test fisher-search --ta '-m "Fisher.Search.DualRetrieval"'`
Expected: FAIL to compile (`Could not find module 'Fisher.Search.DualRetrieval'`).

- [ ] **Step 3: Implement `fisher-search/src/Fisher/Search/DualRetrieval.hs`**

Follow spec §5.3 verbatim:
- Strict mutual exclusivity error message in `parseRetrievalQuery`.
- Visibility rule identical to `Facts.hs` (same file above `line`, or module in `importClosure`; private entries visible only in own file).
- Cycle-safe BFS over `eUses` respecting `HopsZero` / `HopsOne` / `HopsUnlimited`, preserving direct hits as `FullDirect` and neighbors as `CompactNeighbor hop`.
- Semantic BM25 ranking sorting strictly by `Down rhRelevance` first and `rhPrior` only as tie-breaker within `1e-9`; `rrExhaustive = False` with non-exhaustive notice.
- `renderDualRetrieval maxChars resp`: full signature for `FullDirect`, compact 1-line summary (`<= 120` chars) for `CompactNeighbor hop`, prepending `rrNotice` when present, capping cleanly at `maxChars`.

- [ ] **Step 4: Run targeted & offline `fisher-search` tests**

Run: `stack test fisher-search --ta '-m "Fisher.Search.DualRetrieval" -m "Fisher.Search.Facts"'`
Expected: PASS, 0 failures, 0 new warnings, all `FactsSpec` goldens unchanged.

- [ ] **Step 5: Commit**

```bash
git add fisher-search/fisher-search.cabal fisher-search/src/Fisher/Search/DualRetrieval.hs fisher-search/test/Fisher/Search/DualRetrievalSpec.hs
git commit -m "Search.DualRetrieval: dual-mode exact/semantic retrieval, hop-bounded BFS, and asymmetric verbosity"
```

---

### Task 5: Compact Task Metadata Budgets (`Fisher.Task.Budget`), `computeKey`, & Bounded RLM Inspection

**Files:**
- Create: `fisher-core/src/Fisher/Task/Budget.hs`
- Modify: `fisher-core/src/Fisher/Task/Types.hs`, `fisher-core/src/Fisher/Task/Dag.hs`
- Create: `fisher-core/test/Fisher/Task/BudgetSpec.hs`
- Modify: `fisher-core/test/Fisher/Task/DagSpec.hs`
- Modify: `fisher-rlm/data/rlm_repl.py`, `fisher-rlm/src/Fisher/RLM/Prompt.hs`, `fisher-rlm/test/Fisher/RLM/ReplSpec.hs`

**Interfaces:**
- Produces in `Fisher.Task.Budget`:
  - `maxTitleChars :: Int` (`24`), `maxShortDescChars :: Int` (`56`), `maxStatusWords :: Int` (`9`)
  - `compactTitle :: Text -> Text`, `compactShortDesc :: Text -> Text`, `compactToolStatus :: Text -> Text`
  - `MetadataViolation (TitleTooLong !Int | ShortDescTooLong !Int | StatusTooManyWords !Int)` (`Eq`, `Show`)
  - `validateTaskMetadata :: Text -> Maybe Text -> Maybe Text -> [MetadataViolation]`
- Updates in `Fisher.Task.Types` & `Fisher.Task.Dag`:
  - `tnComputeKey :: Maybe Text` on `TaskNode` (JSON omits `"compute_key"` when `Nothing`; `FromJSON` uses `.:? "compute_key"`).
  - `bsComputeKey :: Maybe Text` on `BatchSpec` (defaulting cleanly in helper/specs; check all `TaskNode` / `BatchSpec` construction sites across `fisher-core` and `fisher-search`, e.g., `GraphBridge.hs`, `DagSpec.hs`, `GuardrailSpec.hs`, `EngineSpec.hs`, so zero `-Wmissing-fields` warnings!).
  - `sharedComputeTasks :: TaskDag -> Text -> [TaskId]` in `Fisher.Task.Dag`.
- Updates in `fisher-rlm`:
  - `safe_inspect(obj, max_chars=500)` helper in `fisher-rlm/data/rlm_repl.py` (exposed in `_SAFE_BUILTINS`, NOT added to `RESERVED_TOOL_NAMES` so `SHOW_VARS()` / `vars` lists remain byte-identical).
  - `rlmInspectNote :: Text` exported from `Fisher.RLM.Prompt`.

- [ ] **Step 1: Write failing tests in `BudgetSpec.hs`, `DagSpec.hs`, and `ReplSpec.hs`**

Cover:
- In `BudgetSpec.hs`: `"compactTitle (<=24), compactShortDesc (<=56), compactToolStatus (<10 words), and validateTaskMetadata enforce all compact UI budgets"`.
- In `DagSpec.hs`: `"tnComputeKey/bsComputeKey round-trip, omit compute_key when Nothing (Phase 1 JSON compatible), and sharedComputeTasks returns active/pending tasks sharing a key"`.
- In `ReplSpec.hs`: `"safe_inspect returns bounded type, attrs, repr (<= 500), and truncated flag without altering SHOW_VARS"`.

- [ ] **Step 2: Run targeted tests to verify failure**

Run:
- `stack test fisher-core --ta '-m "Fisher.Task.Budget" -m "computeKey"'`
- `stack test fisher-rlm --ta '-m "safe_inspect"'`
Expected: FAIL to compile / FAIL assertions.

- [ ] **Step 3: Implement `Budget.hs`, `computeKey`/`sharedComputeTasks`, and `safe_inspect`**

- Implement `Fisher.Task.Budget` per spec §5.4.2.
- Add `tnComputeKey :: Maybe Text` to `TaskNode` and `bsComputeKey :: Maybe Text` to `BatchSpec`, updating all record construction sites in `fisher-core` and `fisher-search` (`GraphBridge.hs`, `Dag.hs`, specs) so `-Wall -Wcompat` has zero warnings; implement `sharedComputeTasks` returning non-terminal `TaskId`s matching a `compute_key` in sorted order.
- Add `safe_inspect(obj, max_chars=500)` to `_SAFE_BUILTINS` in `fisher-rlm/data/rlm_repl.py` and `rlmInspectNote` in `Fisher.RLM.Prompt`.

- [ ] **Step 4: Run `fisher-core`, `fisher-rlm`, and `fisher-search` Task tests**

Run:
- `stack test fisher-core fisher-rlm`
- `stack test fisher-search --ta '-m "Fisher.Task"'`
Expected: PASS, 0 failures, 0 new warnings.

- [ ] **Step 5: Commit**

```bash
git add fisher-core/fisher-core.cabal fisher-core/src/Fisher/Task/Budget.hs fisher-core/src/Fisher/Task/Types.hs fisher-core/src/Fisher/Task/Dag.hs fisher-core/test/Fisher/Task/BudgetSpec.hs fisher-core/test/Fisher/Task/DagSpec.hs fisher-search/src/Fisher/Task/GraphBridge.hs fisher-search/test/Fisher/Task/ fisher-rlm/data/rlm_repl.py fisher-rlm/src/Fisher/RLM/Prompt.hs fisher-rlm/test/Fisher/RLM/ReplSpec.hs
git commit -m "Task.Budget/RLM: add compact metadata budgets, compute_key sharing, and bounded safe_inspect"
```

---

### Task 6: CLI Integration (`AgentChat`, `Search`) & Full Regression Gate

**Files:**
- Modify: `fisher-cli/src/Fisher/Cli/AgentChat.hs`
- Modify: `fisher-cli/src/Fisher/Cli/Search.hs`
- Modify: `fisher-cli/test/Fisher/Cli/AgentChatSpec.hs`
- Modify: `fisher-cli/test/Fisher/Cli/SearchSpec.hs`

**Interfaces:**
- Consumes: Tasks 1–3 (`Fisher.Tools.Deferred`, `cfgSpillStore`, `setProcessLogDir`).
- Produces CLI surface:
  - `fisher chat` (`AgentChat.hs`):
    - `coDeferredTools :: Maybe Bool`, `coSpillStore :: Maybe Bool` (both `Nothing` in `defaultChatOptions`).
    - `--deferred-tools` / `--no-deferred-tools`, `--spill-store` / `--no-spill-store`.
    - `resolveDeferredTools :: Maybe Bool -> Maybe Text -> PyVal -> Bool` (`CLI > FISHER_DEFERRED_TOOLS > fisher.tools.deferred > False`).
    - `resolveSpillStore :: Maybe Bool -> Maybe Text -> PyVal -> Bool` (`CLI > FISHER_SPILL_STORE > fisher.spill_store > False`).
    - Deferred wiring: builds `DeferredCatalog` once from `defs0`, hands `dcatEagerDefs` to `ToolRunner`, routes `"search_tools"` and `"call_tool"` (passing `tcEnabledTools = Just preDeferralNames` to `dispatchDeferredCall`), and computes `stream-json` `mcp_servers` `"connected"` status against pre-deferral `defs0`.
    - Spill + Process log wiring: sets `cfgSpillStore = True` on `AgentConfig` and calls `setProcessLogDir (ntProcesses net) (Just (sysFisherHome sys0 </> "fisher" </> "logs" </> T.unpack sid))` when `resolveSpillStore` is `True`.
  - `fisher search` (`Search.hs`):
    - `raDeferredTools :: Bool` (`False`), `raDeferredToolsGiven :: Bool` (`False`), `raSpillStore :: Bool` (`True`), `raSpillStoreGiven :: Bool` (`False`).
    - `--deferred-tools` / `--no-deferred-tools`, `--spill-store` / `--no-spill-store`; updated `runUsageText`.
    - `resolveSearchDeferredTools :: RunArgs -> Value -> Bool` (default `False`), `resolveSearchSpillStore :: RunArgs -> Value -> Bool` (default `True` for native search workers per Option A!).
    - Injects `FISHER_SPILL_STORE=1|0` and `FISHER_DEFERRED_TOOLS=1|0` into native worker subprocess environments alongside `FISHER_LOOP_HYGIENE`.
    - Keeps default `report.json`, `graph.json`, `Whiteboard`, `GraphEvent`, and `Tape` 100% byte-for-byte identical when omitted!

- [ ] **Step 1: Write failing tests in `AgentChatSpec.hs` and `SearchSpec.hs`**

Cover:
- In `AgentChatSpec.hs`:
  - `"resolveDeferredTools and resolveSpillStore follow CLI > env > config.yaml > False precedence and fisher chat parses --deferred-tools/--no-deferred-tools/--spill-store/--no-spill-store"`.
- In `SearchSpec.hs`:
  - `"parses --deferred-tools/--no-deferred-tools/--spill-store/--no-spill-store, resolves FISHER_SPILL_STORE=1 and FISHER_DEFERRED_TOOLS=0 by default, respects CLI and config.yaml overrides, and keeps default report.json byte-identical"`.

- [ ] **Step 2: Run targeted CLI tests to verify failure**

Run: `stack test fisher-cli --ta '-m "AgentChat" -m "Search"'`
Expected: FAIL to compile (`coDeferredTools` / `resolveDeferredTools` / `raSpillStore` not in scope).

- [ ] **Step 3: Implement CLI wiring in `AgentChat.hs` and `Search.hs`**

- Leave `Native.hs` untouched per design call.
- Check `NetTools.hs` to confirm `ntProcesses` accessor (add export if needed, keeping `NetTools` clean and warning-free).
- Keep existing `attemptEnv` / `attemptEnvWithHygiene` backward-compatible or cleanly add `workerEfficiencyEnv` helper so zero existing `SearchSpec` tests break.

- [ ] **Step 4: Run full offline regression gate across all packages**

Run:
- `stack test fisher-core fisher-tools fisher-rlm fisher-agent fisher-llm fisher-swarm fisher-cli`
- `stack test fisher-search --ta '--skip "GraphLive" --skip "kills the whole process group"'`
- `zsh tools/test/typecheck-negative.sh`
Expected: 0 failures across all suites, 10/10 negative compile checks rejected, 0 new `-Wall -Wcompat` warnings, zero golden regressions.

- [ ] **Step 5: Commit**

```bash
git add fisher-cli/src/Fisher/Cli/AgentChat.hs fisher-cli/src/Fisher/Cli/Search.hs fisher-cli/src/Fisher/Cli/NetTools.hs fisher-cli/test/Fisher/Cli/AgentChatSpec.hs fisher-cli/test/Fisher/Cli/SearchSpec.hs
git commit -m "CLI: wire --deferred-tools, --spill-store, persistent process logs, and search worker defaults"
```
