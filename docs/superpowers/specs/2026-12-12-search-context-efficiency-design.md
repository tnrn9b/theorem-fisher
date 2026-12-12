# Phase 3 Design: Search, Deferred Tool Discovery & Context/Compute Efficiency

**Date:** 2026-12-12
**Branch:** `phase3-search-context-efficiency`
**Roadmap Reference:** Phase 3 (`fisher-improvement-roadmap.md` §6)
**Builds On:**
- Phase 0: 8-role `Fisher.Role`, `Fisher.Learn.Drift`
- Phase 1: `Fisher.Task.Types`, `Fisher.Task.Dag`, `Fisher.Task.Table`, `Fisher.Task.Engine`
- Phase 2: `Fisher.Agent.Hygiene`, `Fisher.Agent.Loop` opt-in flags, `Fisher.Cli.AgentChat` / `Fisher.Cli.Search` worker env propagation

---

## 1. Intent & Why

Multi-step proof searches on large files (like `Kernel.lean`) burn millions of input tokens for four concrete reasons:
1. **Mutating / bloated tool schemas:** Registering dozens of long-tail MCP tools (Lean/Rocq/Isabelle + external MCP servers) directly into the top-level `tools` array inflates every turn's prompt and busts KV/prompt-cache prefixes whenever the tool list shifts.
2. **Oversized tool & process outputs in context:** Today `ClmStore` only spills large tool results inside CLM mode, `read_stored` only supports line-range slices (no `grep_pattern`), and `Process.hs` only keeps an in-memory rolling buffer (`200 KB`) rather than auto-teeing full output to a persistent session log file.
3. **Conflated retrieval modes & noisy expansion:** `Facts.hs` blends exact constant lookups, fixed 1-hop expansion, and BM25 keyword search into one monolithic pass without explicit mutual exclusivity between exact structured filters and non-exhaustive semantic recall, without configurable hop bounds (`max_hops = 0 | 1 | -1`), without asymmetric neighbor verbosity, and without separated static importance priors.
4. **Uncached web fetches & unbounded metadata/inspection:** `Web.hs` lacks a TTL-cached prompt-guided `web_fetch(url, prompt)` with `llms.txt` preference; `TaskNode`/`BatchSpec` have no compute-sharing key for shared Lake/prover workspaces; and metadata/RLM inspection caps aren't codified as pure helpers.

Phase 3 eliminates these bottlenecks while keeping all ~12,200+ upstream parity goldens (`fisher-tools`, `fisher-mcp`, `fisher-agent`, `fisher-rlm`, `fisher-search`) 100% green.

---

## 2. Goals, Non-Goals, and Anti-Goals

### Goals
1. **Deferred Tool Discovery + Cache-Friendly `call_tool` Proxy (`fisher-tools` -> `Fisher.Tools.Deferred`):**
   - Partition registered tools into **eager core tools** vs. **deferred long-tail/MCP tools** (`mcp_*` and non-core toolsets).
   - Expose two static proxy tools — `search_tools` (1-line grouped catalog, `select=[...]` batch schema load, name-first ranked `query` fallback with `limit=8`) and `call_tool(name, arguments)` (validating tool membership and dispatching through `handleFunctionCall`) — so the top-level `tools` schema array **never mutates across turns**.
   - Strictly opt-in via `--deferred-tools` or `fisher.tools.deferred: true` (default `False` everywhere so upstream parity and default model contracts are unchanged).
2. **Strategy-Independent `call_id` Spill Store + `grep_pattern` + Persistent Process Logs (`fisher-agent`):**
   - New `Fisher.Agent.Context.SpillStore`: persists oversized tool/MCP payloads to `$FISHER_HOME/fisher/artifacts/<session>/<call_id>.json` across **all** context strategies (compressor, CLM, RLM), returning a bounded preview + `stored:<call_id>` handle readable via `read_stored(id, from_line, to_line, grep_pattern)`.
   - Backward-compatible optional `grep_pattern` parameter added directly to `ClmStore.readStored` / `readStoredSchema` (using `Fisher.Py.Re` regex with case-insensitive substring fallback).
   - Opt-in persistent process log auto-tee in `Fisher.Agent.Tools.Process` (`setProcessLogDir :: ProcessRegistry -> Maybe FilePath -> IO ()`, keeping `ProcessEnv` arity unchanged): tees stdout/stderr to `<logDir>/<session_id>.log` and includes `"log_path"` in `poll`/`log` results only when enabled.
   - Parity defaults `False` in `defaultAgentConfig` / `fisher chat`; **ON by default** in native `fisher search` workers via `FISHER_SPILL_STORE=1` (off-switch `--no-spill-store` / `fisher.spill_store: false`).
3. **Dual-Mode Retrieval & Hop-Bounded Asymmetric Verbosity (`fisher-search` -> `Fisher.Search.DualRetrieval`):**
   - Mutually exclusive `RetrievalQuery` (`ExactFilter` vs. `SemanticQuery`) rejecting mixed `query` + exact filter JSON payloads with a clear error.
   - Semantic/BM25 results explicitly labeled as non-exhaustive leads; exact structured filters support `ids`, `regex`, `kind`, `module`, `owner` (file/namespace), and `max_hops = 0 | 1 | -1`.
   - Asymmetric verbosity: direct matches render full signatures + location metadata; expanded neighbors (`hop >= 1`) render compact 1-line summaries.
   - Static `ImportancePrior` (`PriorHigh | PriorMedium | PriorLow`) strictly separated from query relevance (never outranking a more relevant match).
   - Existing `Facts.factsFor` / `factsBrief` / `Retrieval` goldens remain 100% byte-identical.
4. **Cached Prompt-Guided `web_fetch` + Compute/Metadata/RLM Hygiene (`fisher-agent`, `fisher-core`, `fisher-rlm`, `fisher-cli`):**
   - Opt-in `web_fetch(url, prompt)` in `Web.hs` with 15-minute TTL cache (keyed on `(canonicalUrl, prompt)`), explicit truncation caps (`max_chars`, default `12000`), and `llms.txt` / raw `.md` preference helper.
   - `Fisher.Task.Budget` in `fisher-core`: compact metadata validators/formatters (`title <= 24`, `short_description <= 56`, tool `status < 10 words`) plus additive optional `tnComputeKey :: Maybe Text` / `bsComputeKey :: Maybe Text` on `TaskNode`/`BatchSpec` (defaulting to `Nothing` in JSON decoding so Phase 1 snapshots remain backward-compatible!).
   - Bounded RLM inspection helper (`safe_inspect(obj, max_chars=500)` returning `type`, `dir` summary, and `repr[:max_chars]`) in `fisher-rlm` without altering `SHOW_VARS` or existing RLM parity goldens.

### Non-Goals
- Two-stage grammar-constrained tool calling for small local models (Phase 4).
- Enabling deferred tools by default in `fisher search` or `fisher chat` (remains opt-in via `--deferred-tools` / `fisher.tools.deferred: true`).
- Modifying upstream `web_search` or `web_extract` payload formats, `Registry.getToolDefinitions`, `ClmStore` CLM replay goldens, or `Facts.factsFor` default brief output.
- Replacing SQLite `runs.db` or `ClmStore`'s in-memory `S<n>` handles (both `S<n>` and `stored:<call_id>` are supported cleanly).

### Anti-Goals
- Mutating the top-level `tools` schema array mid-session when deferred mode is enabled (must remain constant across every turn!).
- Breaking any upstream parity golden in `fisher-tools`, `fisher-mcp`, `fisher-agent`, `fisher-rlm`, `fisher-search`, or `fisher-cli`.
- Adding any new external Hackage dependency.

---

## 3. Hard Constraints

1. **Toolchain & Warnings:** GHC 9.6.7 / Stack LTS 22.44, `-Wall -Wcompat` clean (zero new warnings across all packages).
2. **Zero New External Hackage Dependencies:** `package.yaml` files add zero new external dependencies.
3. **Zero Breaking Churn on Upstream Parity Types & Goldens:**
   - `defaultAgentConfig` sets `cfgSpillStore = False` and `cfgSpillThreshold = 8000` (chars).
   - `ProcessEnv` constructor arity is unchanged (`setProcessLogDir :: ProcessRegistry -> Maybe FilePath -> IO ()` mutates an `IORef` on `ProcessRegistry` initialized to `Nothing`).
   - `WebEnv` constructor arity is unchanged (`weFetchCache` initialized inside `newWebEnv`, and `web_fetch` registered via a separate `registerWebFetchTool :: Registry -> WebEnv -> IO ()` so existing `registerWebTools` goldens stay byte-identical).
   - `ClmStore.readStored` keeps its exact 5-argument signature; add `readStoredGrep :: Integer -> Store -> Text -> Int -> Int -> Maybe Text -> Text` (with `readStored l s i f t = readStoredGrep l s i f t Nothing`) and keep `readStoredSchema` backward-compatible (optional `"grep_pattern"` property, `"required"` unchanged as `["id", "from_line", "to_line"]`).
   - `TaskNode` / `BatchSpec` JSON decoders default missing `"compute_key"` to `Nothing` and omit `"compute_key"` when `Nothing` (keeping Phase 1 JSON snapshots backward-compatible).
   - `defaultGraphConfig`, `report.json`, `graph.json`, `Whiteboard`, `GraphEvent`, `Facts.factsFor`, and `Tape` remain byte-identical when Phase 3 opt-in flags are omitted.
4. **100% Offline Deterministic Tests:** Zero real network calls, zero `threadDelay` sleeps, zero `elan`/`lean` dependency.

---

## 4. Approaches Considered

### Approach 1 (Selected): Focused Composable Modules with Zero Parity Churn
- Dedicated modules `Fisher.Tools.Deferred`, `Fisher.Agent.Context.SpillStore`, `Fisher.Search.DualRetrieval`, and `Fisher.Task.Budget`, plus strictly opt-in hooks in `Loop.hs`, `Process.hs`, `Web.hs`, `AgentChat.hs`, `Search.hs`, and `fisher-rlm`.
- **Why chosen:** Isolates all new logic into small, pure, independently testable modules; leaves all upstream parity goldens (`RegistrySpec`, `ClmStoreReplaySpec`, `ProcessSpec`, `WebSpec`, `FactsSpec`, `Rlm*Spec`) untouched; avoids bloating `Loop.hs`.

### Approach 2 (Rejected): In-Place Extensions to `Registry.hs`, `ClmStore.hs`, `Loop.hs`, and `Facts.hs`
- **Trade-offs:** Fewer new files, but high risk of breaking upstream parity goldens and pushing `Loop.hs` past 3,500 lines.

---

## 5. Detailed Design

### 5.1 Deferred Tool Discovery + Cache-Friendly `call_tool` Proxy (`fisher-tools/src/Fisher/Tools/Deferred.hs`)

Exports:
```haskell
data DeferredConfig = DeferredConfig
  { dcEagerTools :: !(S.Set Text)
  , dcSearchLimit :: !Int          -- default 8
  , dcMaxCatalogLine :: !Int       -- default 125 chars per 1-line tool entry
  } deriving (Eq, Show)

defaultDeferredConfig :: DeferredConfig
-- dcEagerTools = S.fromList
--   [ "read_file", "write_file", "patch", "search_files", "terminal"
--   , "todo", "memory", "read_stored", "recall" ]
-- dcSearchLimit = 8, dcMaxCatalogLine = 125

data DeferredEntry = DeferredEntry
  { deName :: !Text
  , deToolset :: !Text             -- server/group name (e.g. "mcp_lean", "web", "browser")
  , deOneLine :: !Text             -- <= dcMaxCatalogLine chars: "<name>: <compact description>"
  , deSchema :: !PyVal             -- full {"name", "description", "parameters"} schema
  } deriving (Eq, Show)

data DeferredCatalog = DeferredCatalog
  { dcatEagerDefs :: ![PyVal]      -- static eager schemas + search_tools + call_tool
  , dcatDeferred :: !(M.Map Text DeferredEntry)
  , dcatGroups :: ![(Text, [Text])] -- ordered (group, sorted tool names)
  } deriving (Eq, Show)

buildDeferredCatalog :: DeferredConfig -> Registry -> [PyVal] -> IO DeferredCatalog
searchToolsSchema :: PyVal
callToolSchema :: PyVal
renderCatalogSummary :: DeferredCatalog -> Text
searchDeferredTools :: DeferredConfig -> DeferredCatalog -> PyVal -> Text
dispatchDeferredCall :: Registry -> DeferredCatalog -> ToolCtx -> PyVal -> IO Text
```

Exact semantics:
1. **`buildDeferredCatalog cfg reg fullDefs`:**
   - Partition `fullDefs` (the definitions returned by `getToolDefinitions reg enabled disabled`) into eager vs. deferred: a tool is eager iff its name is in `dcEagerTools cfg`.
   - If zero tools are deferred, `dcatEagerDefs = fullDefs` (no unnecessary `search_tools`/`call_tool` proxies added when nothing is deferred!).
   - Otherwise, `dcatEagerDefs = eagerDefs <> [searchToolsSchema, callToolSchema]` — **constant for the entire session** (never mutated even after `search_tools(select=[...])` is called!).
   - Each deferred tool's `deToolset` is looked up from `toolsetForTool reg name` (falling back to `"mcp_" <> server` prefix or `"other"`), and `deOneLine` is compacted to `<= dcMaxCatalogLine` (125 chars) with single-line whitespace normalization.
2. **`searchDeferredTools cfg cat args` (handler for `search_tools`):**
   - Accepts optional `select :: [Text]`, optional `query :: Text`, optional `limit :: Int` (clamped to `[1 .. dcSearchLimit cfg]`, default `dcSearchLimit cfg = 8`).
   - Mode A — **Batch select (`select=[...]` non-empty):** returns JSON `{"selected": [<full schemas>], "unknown": [<names not in catalog>]}` so the model fetches exact parameter schemas for multiple deferred tools in one round-trip without mutating the top-level `tools` array.
   - Mode B — **Name-first ranked `query` (non-empty string):** ranks deferred entries by: (1) exact name match (score 100), (2) name prefix match (score 80), (3) substring match in name (score 60), (4) all query tokens present in name+toolset (score 45), (5) token match in one-line description (score 20 + token overlap); ties broken alphabetically by name. Returns top `limit` entries with full schemas + `total_matches` + `truncated` boolean.
   - Mode C — **Catalog overview (neither `select` nor `query`):** returns grouped 1-line catalog (`{"groups": [{"group": g, "tools": [oneLine...]}], "total_deferred": N}`).
3. **`dispatchDeferredCall reg cat ctx args` (handler for `call_tool`):**
   - Extracts `"name"` (non-empty string) and `"arguments"` (JSON object `PDict`, defaulting to `PDict []` when omitted or null; rejecting non-object arguments cleanly).
   - Verifies `"name"` is present in `dcatDeferred cat` (or an allowed tool in `tcEnabledTools ctx`, never allowing recursive `"call_tool"` or `"search_tools"`, and never bypassing `tcEnabledTools` allow-lists!).
   - Dispatches via `handleFunctionCall reg ctx' targetName targetArgs` where `ctx'` explicitly permits `targetName` (since `targetName` was validated against `dcatDeferred cat`, which was itself built from the session's enabled toolsets!).
   - **Integration in `AgentChat.hs` (`fisher chat` / native `fisher search` workers):**
     - *(Design call — allow-list & `stream-json` parity)* `dispatchDeferredCall` strictly enforces `tcEnabledTools ctx` whenever `Just allowed` is passed (rejecting anything not in `allowed`, and always blocking recursive `"call_tool"`/`"search_tools"`). In `AgentChat.hs`, when deferred mode is enabled, `AgentChat` builds `DeferredCatalog` once from `defs0` (capturing `preDeferralNames` from `defs0`), hands `dcatEagerDefs cat` as `trDefinitions` to `ToolRunner` (so `agTools` is constant across every turn!), routes `"search_tools"` to `searchDeferredTools`, and routes `"call_tool"` to `dispatchDeferredCall reg cat (ctx { tcEnabledTools = Just preDeferralNames })` (preserving strict allow-list enforcement while allowing authorized deferred tools to execute even though `Loop.hs`'s `agValid` holds only eager + proxy names!).
     - In `--output-format stream-json` `system/init`, `mcp_servers` `"connected"`/`"failed"` status is computed against pre-deferral `defs0` (so deferred MCP servers still report `"connected"`), while `tools` reports the session's active `dcatEagerDefs`.
     - *(Design call)* `Native.hs` (`fisher acp` / `fisher cron`, which shares one process-wide `ProcessRegistry` across concurrent sessions) is left untouched in Phase 3; native `fisher search` workers run via `AgentChat.hs` (`fisher chat -q`).
     - Zero changes needed to `Mcp/Client.hs` transports or `Registry.hs` core dispatch!

---

### 5.2 Strategy-Independent `call_id` Spill Store + `grep_pattern` + Persistent Process Logs (`fisher-agent`)

#### New Module: `Fisher.Agent.Context.SpillStore` (`fisher-agent/src/Fisher/Agent/Context/SpillStore.hs`)
Consumes `Fisher.Py.Value`, `Fisher.Py.Re`, `Fisher.Atomic`.

```haskell
data SpillConfig = SpillConfig
  { scDir :: !FilePath          -- <fisherHome>/fisher/artifacts/<sessionId>
  , scWriteDisk :: !Bool        -- True in live runs; False in replay (envWriteFiles = False)
  , scThresholdChars :: !Int    -- default 8000 chars
  , scPreviewChars :: !Int      -- default 1500 chars
  , scMaxReadChars :: !Int      -- default 12000 chars per read_stored slice/grep
  } deriving (Eq, Show)

defaultSpillConfig :: FilePath -> Text -> SpillConfig
-- scDir = fisherHome </> "fisher" </> "artifacts" </> sanitizeSessionId sessionId
-- scWriteDisk = True

data SpillEntry = SpillEntry
  { seCallId :: !Text
  , seToolName :: !Text
  , seCharCount :: !Int
  , seLineCount :: !Int
  , sePath :: !FilePath
  , seContent :: !Text          -- kept in memory so read-only replay (scWriteDisk = False) works with zero disk mutation
  } deriving (Eq, Show)

data SpillStore = SpillStore
  { spConfig :: !SpillConfig
  , spEntries :: !(IORef (M.Map Text SpillEntry))
  }

newSpillStore :: SpillConfig -> IO SpillStore
spillToolResult :: SpillStore -> Text -> Text -> Text -> IO (Text, Maybe SpillEntry)
readSpilled :: SpillStore -> Text -> Int -> Int -> Maybe Text -> IO Text
grepLines :: Text -> [Text] -> Either Text [(Int, Text)]
spillReadStoredSchema :: PyVal
```

Exact semantics:
1. **`spillToolResult store callId toolName rawText`:**
   - Never spills results of `"read_stored"` or `"recall"` (prevents recursive spill loops!).
   - If `T.length rawText <= scThresholdChars (spConfig store)`: returns `(rawText, Nothing)` with zero disk I/O.
   - Otherwise:
     - Sanitizes `callId` for filesystem safety (`[A-Za-z0-9_-]`, fallback hash/counter if empty).
     - When `scWriteDisk (spConfig store) == True`: creates `scDir` if missing and writes `{"call_id": ..., "tool": ..., "char_count": ..., "line_count": ..., "content": rawText}` atomically via `Fisher.Atomic.atomicWriteWith` to `<scDir>/<safeCallId>.json`. When `scWriteDisk == False` (read-only replay), skips all filesystem writes cleanly.
     - Records `SpillEntry` (including `seContent = rawText`) in `spEntries` via `atomicModifyIORef'`.
     - Returns a bounded preview (first `scPreviewChars` chars broken cleanly on a line boundary when possible) followed by a compact handle footer:
       ```text
       <preview>

       [stored:stored:<callId> (<charCount> chars, <lineCount> lines, tool=<toolName>); use read_stored("stored:<callId>", from_line, to_line, grep_pattern?) to inspect]
       ```
2. **`grepLines pattern ls`:**
   - Compiles `pattern` with `Fisher.Py.Re.compile [Re.IgnoreCase] pattern`; on regex compile error, returns `Left errMsg` (or cleanly falls back? Returning a clear `Left ("Invalid grep_pattern regex: " <> err)` lets callers report exact feedback; plain literal substrings like `"theorem"` or `"error"` are valid regexes and match case-insensitively!).
   - Returns 1-based `(lineNum, lineText)` pairs for matching lines.
3. **`readSpilled store rawId fromLine toLine mGrep`:**
   - Strips optional `"stored:"` prefix from `rawId`, looks up `SpillEntry` in `spEntries` (reading `seContent` directly from memory; falling back to loading `<scDir>/<safeId>.json` from disk if not in memory and `scWriteDisk` is `True` so resumed sessions still work!).
   - Validates `fromLine >= 1`, `toLine >= fromLine` (when `mGrep == Nothing`; when `mGrep == Just pat`, searches across `[fromLine .. toLine]` if given or the full file `[1 .. totalLines]` when `fromLine == 1 && toLine == 0` / omitted!).
   - Formats matched lines with 1-based line numbers (`"L<n>: <line>"`) capped at `scMaxReadChars`, appending `"... (<K> more matches/lines omitted)"` when over budget.
4. **Backward-compatible `grep_pattern` on `ClmStore` (`Fisher.Agent.Context.ClmStore`):**
   - Export `readStoredGrep :: Integer -> Store -> Text -> Int -> Int -> Maybe Text -> Text`, keeping `readStored limit st ident from to = readStoredGrep limit st ident from to Nothing` with 100% identical behavior when `mGrep == Nothing`!
   - When `mGrep == Just pat` (non-empty): filters lines within `[from .. to]` (clamped to `[1 .. n]`) matching `pat` (case-insensitive regex via `Fisher.Py.Re.compile`), prefixes matched lines with `"<lineNo>: "`, and fits them within `fitLines (limit `div` 4)`.
   - Add optional `"grep_pattern"` property to `readStoredSchema` (keeping `"required": ["id", "from_line", "to_line"]` unchanged so existing CLM prompts/callers stay compatible!).
5. **Wiring into `Fisher.Agent.Loop` (`Loop.hs`):**
   - Add `cfgSpillStore :: Bool` (default `False` in `defaultAgentConfig`) and `cfgSpillThreshold :: Int` (default `8000` in `defaultAgentConfig`) to `AgentConfig` (and update `Replay.hs` `configFromPy`/`configToPy` emitting `"spill_store"`/`"spill_threshold"` only when non-default, preserving byte-identical default Replay JSON!).
   - Add `agSpillStore :: Maybe SpillStore` on `Agent` (`Just <$> newSpillStore (defaultSpillConfig (sysFisherHome (envSys env)) sid) { scWriteDisk = envWriteFiles env, scThresholdChars = cfgSpillThreshold cfg }` when `cfgSpillStore cfg == True`, else `Nothing`).
   - *(Design call — CLM-with-store & `read_stored` deduplication)* When `cfgSpillStore cfg == True` and `agTools` does not already include a tool named `"read_stored"`, include `spillReadStoredSchema` in the session's initial tool definitions. In `syncRecallTool`, deduplicate `"read_stored"` by **tool name** (not value equality against `readStoredSchema`), AND when `setContextStrategy ag (UseClm setup)` activates CLM-with-store, strip `spillReadStoredSchema` from `agTools` (preserving CLM's lazy `ClmStore.readStoredSchema` offer and keeping all `ClmStoreReplaySpec` goldens 100% byte-identical!).
   - In `sequential` and `concurrent` tool result formatting: when `Just ss <- agSpillStore ag` (and NOT in CLM-with-store mode where `ClmStore` already spills), run `spillToolResult ss (pyStrOf (tcId tc)) name result` before truncating!
   - In `invoke` (`Loop.hs:2381`):
     - Under `ClmRunning run` with `Just ref <- crStore run` and `name == "read_stored"`: pass optional `grep_pattern` (`get "grep_pattern" args`) to `readStoredGrep`! And if `id` starts with `"stored:"` and `Just ss <- agSpillStore ag`, delegate to `readSpilled ss`!
     - Under any other strategy (`CompressRun`, `RlmRunning`, etc.) when `name == "read_stored"` and `Just ss <- agSpillStore ag`: dispatch directly to `readSpilled ss` (allowing optional `from_line` defaulting to `1`, optional `to_line` defaulting to `maxBound` when `grep_pattern` is given!).
6. **Persistent Process Logs (`Fisher.Agent.Tools.Process`):**
   - Keep `ProcessEnv` unchanged; add `prLogDir :: IORef (Maybe FilePath)` (initialized to `Nothing` in `newProcessRegistry`) and export `setProcessLogDir :: ProcessRegistry -> Maybe FilePath -> IO ()`.
   - Add `sLogPath :: Maybe FilePath` on `Session` (set to `Just (dir </> T.unpack sid <> ".log")` when `prLogDir` is `Just dir`, else `Nothing`).
   - In `spawnLocal`: when `Just lp <- sLogPath s`, create parent dir and append every decoded chunk to `lp` (auto-teeing stdout/stderr persistently even past the 200 KB in-memory rolling cap!).
   - In `poll` and `readLog`: append `("log_path", PStr (T.pack lp))` ONLY when `Just lp <- sLogPath s` (keeping existing `ProcessSpec` JSON shapes 100% byte-identical when `prLogDir == Nothing`!).
   - In `AgentChat.hs`: when spill store / search efficiency is enabled (`resolveSpillStore`), call `setProcessLogDir` on the session's `ProcessRegistry` pointing to `<fisherHome>/fisher/logs/<sessionId>`!

---

### 5.3 Dual-Mode Retrieval & Hop-Bounded Asymmetric Verbosity (`fisher-search/src/Fisher/Search/DualRetrieval.hs`)

*(Design call — standalone library module in Phase 3)* Pure module over `Fisher.Search.Index` and `Fisher.Search.Bm25` (no `fisher-tools` dependency in `fisher-search`), leaving `Fisher.Search.Facts` untouched so all `FactsSpec` goldens remain byte-identical, ready to back Phase 4 / Retriever agents cleanly.

```haskell
data ImportancePrior = PriorHigh | PriorMedium | PriorLow
  deriving (Eq, Ord, Show, Enum, Bounded)

data HopLimit
  = HopsZero          -- max_hops = 0: direct matches only
  | HopsOne           -- max_hops = 1: direct matches + 1-hop neighbors
  | HopsUnlimited     -- max_hops = -1: full transitive closure (cycle-safe)
  deriving (Eq, Show)

data ExactSpec = ExactSpec
  { esIds :: ![Text]            -- exact entry names
  , esRegex :: !(Maybe Text)    -- regex matched against name or statement
  , esKinds :: ![Kind]          -- filter by declaration Kind
  , esModule :: !(Maybe Text)   -- exact or prefix module match
  , esOwner :: !(Maybe Text)    -- file path or namespace prefix
  , esMaxHops :: !HopLimit      -- default HopsZero
  , esLimit :: !Int             -- default 20
  } deriving (Eq, Show)

data SemanticSpec = SemanticSpec
  { ssQuery :: !Text            -- non-empty natural-language/BM25 query
  , ssLimit :: !Int             -- default 10
  , ssMinRatio :: !Double       -- default 0.35 of best score
  } deriving (Eq, Show)

data RetrievalQuery
  = QueryExact !ExactSpec
  | QuerySemantic !SemanticSpec
  deriving (Eq, Show)

data MatchVerbosity = FullDirect | CompactNeighbor !Int  -- hop distance >= 1
  deriving (Eq, Show)

data RetrievalHit = RetrievalHit
  { rhEntry :: !Entry
  , rhVerbosity :: !MatchVerbosity
  , rhRelevance :: !Double      -- 1.0 for exact matches, BM25 score for semantic
  , rhPrior :: !ImportancePrior -- static prior (strictly separate from rhRelevance!)
  } deriving (Eq, Show)

data RetrievalResponse = RetrievalResponse
  { rrMode :: !Text             -- "exact" | "semantic"
  , rrExhaustive :: !Bool       -- True for exact, False for semantic
  , rrNotice :: !(Maybe Text)   -- non-exhaustive warning for semantic mode
  , rrHits :: ![RetrievalHit]
  } deriving (Eq, Show)
```

Exports & exact semantics:
1. `parseRetrievalQuery :: A.Value -> Either Text RetrievalQuery`:
   - **Strict Mutual Exclusivity:** If the JSON object supplies BOTH `"query"` (non-empty) AND any exact structured filter key (`"ids"`, `"regex"`, `"kind"`, `"module"`, `"owner"`, `"max_hops"`), returns `Left "Mutual exclusivity error: 'query' (semantic recall) cannot be combined with exact filters (ids, regex, kind, module, owner, max_hops). Issue separate calls."`!
   - Parses `"max_hops"` (`0 -> HopsZero`, `1 -> HopsOne`, `-1 -> HopsUnlimited`; any other integer rejected with clear error).
   - Rejects empty requests (neither `"query"` nor any exact filter).
2. `classifyPrior :: Entry -> ImportancePrior`:
   - Static structural prior independent of query: `KTheorem | KLemma -> PriorHigh`, `KDef | KAbbrev | KStructure | KClass | KInductive -> PriorMedium`, `KInstance | KAxiom | KOpaque -> PriorLow`.
3. `runDualRetrieval :: Index -> FilePath -> Int -> RetrievalQuery -> Either Text RetrievalResponse`:
   - Enforces file visibility identical to `Facts.hs` (same file above `line`, or module in `importClosure`, private entries visible only in their own file).
   - **Exact mode (`QueryExact es`):**
     - Applies all specified filters (`ids`, `regex` via `Fisher.Py.Re`, `kinds`, `module`, `owner`) over visible entries to obtain direct hits (`FullDirect`, `rhRelevance = 1.0`).
     - Performs cycle-safe BFS expansion over `eUses` up to `esMaxHops` (`HopsZero` = 0 hops, `HopsOne` = 1 hop, `HopsUnlimited` = full reachable closure), tagging expanded entries `CompactNeighbor hop` (`hop >= 1`) without duplicating direct hits.
     - Orders direct hits before neighbors (and by `rhPrior` only as a tie-breaker among equal-relevance, equal-hop hits), capped at `esLimit`.
     - Returns `rrMode = "exact"`, `rrExhaustive = True`, `rrNotice = Nothing`.
   - **Semantic mode (`QuerySemantic ss`):**
     - Ranks visible entries via `Fisher.Search.Bm25` over `(eName <> " " <> eStatement)` with `ssQuery`.
     - **Separated Static Priors Invariant:** Sorts strictly by `Down rhRelevance` FIRST; `rhPrior` is ONLY a tie-breaker when relevance scores are equal (within `1e-9`) — an irrelevant `PriorHigh` theorem can **never** outrank a more relevant `PriorLow` or `PriorMedium` definition!
     - Filters to `score >= best * ssMinRatio`, caps at `ssLimit`.
     - Returns `rrMode = "semantic"`, `rrExhaustive = False`, `rrNotice = Just "Semantic recall results are non-exhaustive leads; use exact filters (ids/regex/module/kind) for complete verification."`.
4. `renderDualRetrieval :: Int -> RetrievalResponse -> Text`:
   - **Asymmetric verbosity:**
     - `FullDirect`: renders full `eName`, `kindText`, `eFile:eLine`, `prior`, and full `eStatement`.
     - `CompactNeighbor hop`: renders a compact 1-line summary (`"[hop " <> show hop <> "] " <> kindText <> " " <> eName <> " (" <> eModule <> ")"`, capped at 120 chars, omitting full statement body!).
   - Prepends `rrNotice` banner when `rrExhaustive == False`.

---

### 5.4 Cached Prompt-Guided `web_fetch` + Compute/Metadata/RLM Hygiene

#### 1. Cached Prompt-Guided `web_fetch` (`fisher-agent/src/Fisher/Agent/Tools/Web.hs`)
- Keep `WebEnv` constructor arity unchanged: add internal `weFetchCache :: IORef (M.Map (Text, Text) (Double, Text))` initialized inside `newWebEnv` (plus `weNow :: IO Double` defaulting to `realToFrac <$> getPOSIXTime` in `newWebEnv`, and `setWebClock :: WebEnv -> IO Double -> IO ()` for deterministic zero-sleep TTL tests!).
- Export:
  - `webFetchTtlSeconds :: Double` (`900.0` — 15 minutes)
  - `webFetchDefaultMaxChars :: Int` (`12000`)
  - `preferDocUrl :: Text -> [Text]` (given a docs URL like `https://docs.example.com/guide`, returns candidate URLs preferring `llms.txt` / raw `.md` when applicable, e.g., `[rawMdCandidate, originalUrl]`, without mangling already-`.md` / `llms.txt` URLs).
  - `webFetch :: WebEnv -> Text -> Text -> Maybe Int -> IO Text`:
    - Validates non-empty `url` and `prompt`.
    - Checks `weFetchCache` for `(url, prompt)` where `now - cachedAt <= webFetchTtlSeconds`; on cache hit, returns cached JSON immediately with `"cached": true` and **zero HTTP or aux-LLM calls**!
    - *(Design call — extraction budget, fallback, & caching policy)* On cache miss:
      1. Fetches page content via `weTransport` (GET with `Accept: text/markdown, text/plain;q=0.9, text/html;q=0.5`, trying `preferDocUrl` raw `.md` / `llms.txt` candidates first and falling back to `url`). HTTP transport/status errors return `{"error": ...}` and are **never** cached.
      2. Strips HTML/base64 bloat, caps raw input passed to `weAux` at `max (maxChars * 4) 48000` chars (so large docs aren't chopped to `maxChars` before prompt-guided extraction), and calls `weAux` on every cache miss since `prompt` is supplied.
      3. If `weAux` succeeds, uses the extracted text (`"extracted": true`); if `weAux` returns `Left (AuxNoProvider _)` or `Left (AuxFailed _)`, falls back cleanly to cleaned raw text (`"extracted": false`).
      4. Strictly caps returned `"content"` at `maxChars` (default `12000`), setting `"truncated": true` iff truncated, stores the successful response in `weFetchCache`, and returns JSON `{"url", "prompt", "content", "extracted", "truncated", "cached": false}`.
  - `registerWebFetchTool :: Registry -> WebEnv -> IO ()` *(design call)*: registers `"web_fetch"` in its own opt-in toolset `"web_fetch"` (via `appendToToolsets`, NOT mutating `builtinToolsets`'s `"web"` entry!) with `tdCheck = Nothing, tdRequiresEnv = []` (direct HTTP GET needs no `FIRECRAWL_API_KEY`) and schema `{url, prompt, max_chars?}`. Kept separate from `registerWebTools` so existing `WebSpec` / `RegistrySpec` goldens stay 100% untouched.

#### 2. Compact UI Metadata Budgets & Compute Sharing Keys (`fisher-core`)
- *(Design call — standalone library API in Phase 3)* New pure module `Fisher.Task.Budget` (`fisher-core/src/Fisher/Task/Budget.hs`):
  - `maxTitleChars = 24`, `maxShortDescChars = 56`, `maxStatusWords = 9` (`< 10 words`).
  - `compactTitle :: Text -> Text`, `compactShortDesc :: Text -> Text`, `compactToolStatus :: Text -> Text` (deterministic trimming + `"..."` ellipsis / word capping).
  - `MetadataViolation (TitleTooLong Int | ShortDescTooLong Int | StatusTooManyWords Int)` and `validateTaskMetadata :: Text -> Maybe Text -> Maybe Text -> [MetadataViolation]`.
- Additive optional `computeKey :: Maybe Text` on `TaskNode` (`tnComputeKey :: Maybe Text`) and `BatchSpec` (`bsComputeKey :: Maybe Text`) in `Fisher.Task.Types` & `Fisher.Task.Dag`:
  - JSON `FromJSON` uses `.:? "compute_key"` (defaulting to `Nothing` for all Phase 1 snapshots).
  - JSON `ToJSON` omits `"compute_key"` when `Nothing` (keeping existing Phase 1 JSON snapshots byte-identical!).
  - Export `sharedComputeTasks :: TaskDag -> Text -> [TaskId]` returning active/pending tasks sharing a `compute_key` (for shared Lake/prover workspace reuse).

#### 3. Bounded RLM Inspection Helper (`fisher-rlm`)
- In `fisher-rlm/data/rlm_repl.py`: add a clean helper function `safe_inspect(obj, max_chars=500)` returning a bounded dict `{"type": type(obj).__name__, "attrs": [a for a in dir(obj) if not a.startswith("__")][:30], "repr": repr(obj)[:max_chars], "truncated": len(repr(obj)) > max_chars}` (kept out of `RESERVED_TOOL_NAMES` or exposed as a safe builtin so `SHOW_VARS()` / `vars` lists in existing `fisher-rlm` goldens remain 100% byte-identical!).
- Add a Haskell-side constant/helper `rlmInspectNote :: Text` in `Fisher.RLM.Prompt` (or pure bounded preview helper) and verify all existing `fisher-rlm` tests pass untouched.

#### 4. CLI Flags & Wiring (`fisher-cli`: `AgentChat.hs`, `Search.hs`)
- **`Fisher.Cli.AgentChat`:**
  - `ChatOptions` gains `coDeferredTools :: Maybe Bool` (default `Nothing`) and `coSpillStore :: Maybe Bool` (default `Nothing`).
  - `parseQueryArgs` parses `--deferred-tools`, `--no-deferred-tools`, `--spill-store`, `--no-spill-store`.
  - Precedence helpers:
    - `resolveDeferredTools :: Maybe Bool -> Maybe Text -> PyVal -> Bool` (`CLI > FISHER_DEFERRED_TOOLS > config.yaml fisher.tools.deferred > False`).
    - `resolveSpillStore :: Maybe Bool -> Maybe Text -> PyVal -> Bool` (`CLI > FISHER_SPILL_STORE > config.yaml fisher.spill_store > False`).
  - When `resolveDeferredTools` is `True`: wrap `defs` + `trCall` with `buildDeferredCatalog defaultDeferredConfig reg defs` so `agTools` stays constant (`dcatEagerDefs`) and `search_tools`/`call_tool` dispatch through `Deferred`.
  - When `resolveSpillStore` is `True`: set `cfgSpillStore = True` on `AgentConfig` and call `setProcessLogDir` on the session's `ProcessRegistry` (`<fisherHome>/fisher/logs/<sid>`).
- **`Fisher.Cli.Search`:**
  - `RunArgs` gains `raDeferredTools :: Bool` (`False`), `raDeferredToolsGiven :: Bool` (`False`), `raSpillStore :: Bool` (`True` — default ON for native `fisher search` workers per Option A!), `raSpillStoreGiven :: Bool` (`False`).
  - Parses `--deferred-tools`, `--no-deferred-tools`, `--spill-store`, `--no-spill-store`; updates `runUsageText`.
  - Resolves against `config.yaml` (`fisher.tools.deferred` default `False`, `fisher.spill_store` default `True` for search workers) and injects `FISHER_DEFERRED_TOOLS=1|0` and `FISHER_SPILL_STORE=1|0` into native worker subprocesses via `attemptEnvWithHygiene` (or `workerSearchEnv`).
  - Default `report.json`, `graph.json`, `Whiteboard`, `GraphEvent`, and `Tape` remain 100% byte-identical when Phase 3 flags are omitted!

---

## 6. Testing & Verification Strategy

1. **`fisher-tools` (`DeferredSpec.hs`):**
   - Constant top-level `tools` array across turns even after `search_tools(select=[...])` and `search_tools(query=...)`.
   - Grouped 1-line catalog (`<= 125` chars), name-first ranking with `limit=8`, `select=[...]` batch schema loading, unknown-tool reporting.
   - `call_tool` dispatches valid deferred tools via `handleFunctionCall`, blocks recursive `call_tool`/`search_tools`, rejects non-object `arguments`, and respects `tcEnabledTools` allow-lists.
2. **`fisher-agent` (`SpillStoreSpec.hs`, `ClmStoreSpec.hs`, `ProcessSpec.hs`, `WebSpec.hs`, `LoopSpec.hs`):**
   - `SpillStoreSpec`: spills `> threshold` outputs atomically to `<dir>/<call_id>.json`, skips small outputs and `read_stored`/`recall` results, `readSpilled` line ranges + `grep_pattern` regex matching past truncation cutoff, disk reload across fresh `SpillStore` instances.
   - `ClmStoreSpec`: `readStoredGrep` matches lines with 1-based line numbers while `Nothing` stays byte-identical to `readStored`.
   - `ProcessSpec`: `setProcessLogDir (Just dir)` auto-tees full stdout/stderr to `<dir>/<sid>.log` and adds `"log_path"` to `poll`/`log`, while `Nothing` keeps existing `ProcessSpec` goldens untouched.
   - `WebSpec`: `webFetch` 15-min TTL cache hit (0 extra transport/aux calls) vs expiry after 901s (via injected clock, 0 sleeps!), truncation caps, and `llms.txt`/`.md` URL preference.
   - `LoopSpec`: `cfgSpillStore = True` spills large tool outputs in default-compressor mode and answers `read_stored("stored:<id>", grep_pattern=...)` without breaking any upstream B3/B4/CLM/RLM parity goldens.
3. **`fisher-search` (`DualRetrievalSpec.hs`):**
   - Mutual exclusivity rejects mixed `query` + exact filters.
   - `max_hops = 0 | 1 | -1` BFS expansion (cycle-safe!) with asymmetric verbosity (full direct signature vs compact 1-line neighbor).
   - Separated static importance priors: high-relevance `PriorLow`/`PriorMedium` entry outranks low-relevance `PriorHigh` entry.
   - Semantic recall carries `rrExhaustive = False` and explicit non-exhaustive notice.
4. **`fisher-core` (`BudgetSpec.hs`, `DagSpec.hs`) & `fisher-rlm` (`ReplSpec.hs`):**
   - `BudgetSpec`: `title <= 24`, `short_description <= 56`, `status < 10 words` compaction and validation; `computeKey` optional JSON backward compatibility and `sharedComputeTasks`.
   - `ReplSpec`: `safe_inspect(big_obj, max_chars=500)` returns bounded `type`, `attrs`, `repr` (`<= 500`), `truncated=True`, without altering `SHOW_VARS` or existing RLM specs.
5. **`fisher-cli` (`AgentChatSpec.hs`, `SearchSpec.hs`) + Full Regression Gate:**
   - Precedence tests for `resolveDeferredTools` and `resolveSpillStore`, `--deferred-tools` / `--no-spill-store` parsing, `FISHER_SPILL_STORE=1|0` and `FISHER_DEFERRED_TOOLS=1|0` propagation, and full offline regression gate across `fisher-core`, `fisher-tools`, `fisher-mcp`, `fisher-rlm`, `fisher-agent`, `fisher-llm`, `fisher-swarm`, `fisher-cli`, offline `fisher-search`, and `zsh tools/test/typecheck-negative.sh` (10/10).

---

## 7. What's Left to the Builder

- Exact regex error wording in `grepLines` and exact truncation suffix wording in `webFetch`.
- Exact helper decomposition inside `Deferred.hs`, `SpillStore.hs`, and `DualRetrieval.hs`.
- Exact internal `TaskNode`/`BatchSpec` JSON field order (keeping `"compute_key"` omitted when `Nothing`).
