# Phase 4 Design: Two-Stage Grammar-Constrained Tool Calling & Tier-0 Escalation

**Date:** 2026-12-12  
**Branch / Worktree:** `phase4-two-stage-tool-calling` (forked from `main` at `00d3c14`)  
**Roadmap Reference:** `fisher-improvement-roadmap.md` §7 (Phase 4)  
**Scope:** Option A (Core two-stage adapter, shared JSON schema validator, CLI/config opt-in, and Tier-0 `Controller`/RDE drift escalation — 100% offline-testable; no live miniF2F benchmark script in this phase).

---

## 1. Intent & Why

Small and local Tier-0 models (1B–8B via Ollama, vLLM, llama.cpp, or LM Studio) frequently fail under monolithic OpenAI function-calling payloads when offered 10–30 tool schemas simultaneously: they emit malformed JSON, hallucinate undeclared argument keys, leak raw JSON tool calls into prose, or loop on identical read/probe calls.

Phase 4 adds an opt-in **Two-Stage Grammar-Constrained Tool Calling** adapter (`tool_calling: two_stage`) over OpenAI-compatible `ChatCompletions` endpoints, paired with **RDE-guided stall escalation** in `fisher search`'s compute controller (`--tiers`) so cheap local Tier-0 models can handle routine proof/retrieval turns and automatically escalate to Tier-1 frontier models when they stall or drift.

---

## 2. Goals, Non-Goals, Anti-Goals & Constraints

### Goals
1. **Shared pure JSON Schema validation (`Fisher.JsonSchema`):** Relocate pure `validateSchema` / `pformat` from `fisher-mcp` to `fisher-core` (re-exported by `Fisher.Mcp.Schema`) so `fisher-llm` can validate Stage 2b tool arguments without duplicating logic or introducing package cycles.
2. **Two-stage structured adapter (`Fisher.LLM.TwoStage`):** Decompose each tool-enabled `ChatCompletions` turn into:
   - **Stage 1 (Action Routing):** Compact 1-line tool catalog ($\le 125$ chars/tool) + distilled routing rubric + trimmed sliding window, constrained via `response_format: json_schema` (`{"next": "reply" | "<tool_1>" | ...}`) at `temperature: 0`.
   - **Stage 2a (Assistant Reply):** Full conversation guidance + prose reply, checked for leaked tool-JSON with a single corrective retry.
   - **Stage 2b (Single-Tool Arguments):** Full conversation guidance + **only** `<tool_k>`'s JSON Schema via `response_format: json_schema` at `temperature: 0` -> independent `validateSchema` check (1 repair retry) -> canonical repeat-call interception -> standard normalized `CallOk Outcome PyVal` with combined `Usage`.
3. **Flexible per-profile / per-tier opt-in:** Support `tool_calling: monolithic | two_stage` via CLI flag, env var, per-model config map (`fisher.tool_calling_models.<model>`), named `custom_providers` entry, and `model.tool_calling` so mixed `--tiers` runs (e.g., Tier-0 `ollama/qwen3:8b` in `two_stage`, Tier-1 frontier model in `monolithic`) work seamlessly.
4. **RDE-guided Tier-0 escalation (`Controller.hs`, `Watch.hs`, `Search.hs`):** Extend `Fisher.Search.Controller` with `StallDrift` (`--stall-rde` / `fisher.search.stall_rde`), reading live drift/RDE rows from `state.db` ledger or `stream.jsonl`, stopping drifting Tier-0 attempts and letting `Scheduler`/`GraphRun` escalate to Tier 1.

### Non-Goals
- No live Ollama/vLLM/miniF2F benchmark runner script in Phase 4 (Option A scope).
- No two-stage rewriting for `AnthropicMessages` or `CodexResponses` wire formats (those remain on native monolithic tool calling).
- No changes to default behavior for existing `fisher chat`, `fisher search`, `fisher acp`, `fisher cron`, or upstream parity goldens (`Monolithic` and `srMaxRde = Nothing` remain defaults everywhere).
- No new C/Python/FFI runtime dependencies.

### Anti-Goals
- Never mutate `Chat.buildBody` wire output when `sTemperature == Nothing`, `sResponseFormat == Nothing`, and `sToolCalling == Monolithic` (upstream golden parity must remain byte-identical).
- Never emit an unvalidated or schema-invalid `tool_calls` object from Stage 2b; degrade safely to Stage 2a forced reply if retries exhaust.
- Never allow Stage 1's sliding window to orphan a `role: "tool"` message without its preceding `assistant` `tool_calls` turn.

---

## 3. Approaches Considered

1. **Approach 1 (Selected): Transparent `Fisher.LLM.TwoStage` Adapter in `callModel` + Pure `Controller` Drift Stall**
   - Put Stage 1 / Stage 2a / Stage 2b in `fisher-llm/src/Fisher/LLM/TwoStage.hs`, dispatched inside `Fisher.LLM.Client.callModel` when `sToolCalling == TwoStage` on `ChatCompletions` with non-empty `sTools`.
   - *Pros:* Keeps `Loop.hs` (~3,000 lines) minimal and parity-safe; works uniformly across `AgentChat`, `ToolsCheck`, `LlmCheck`, and offline `fisher-llm` golden tests; clean combined `Usage` and normalized `CallResult`.
   - *Trade-offs:* Repeat-call detection inside `TwoStage` inspects the trailing tool calls/results in `msgs` (matching `Hygiene.hs` canonicalization) so `fisher-llm` stays independent of `fisher-agent`.
2. **Approach 2 (Rejected): Agent-Loop Two-Stage Driver in `fisher-agent`**
   - Orchestrate Stage 1 / Stage 2 directly inside `Fisher.Agent.Loop`.
   - *Why rejected:* Bloats `Loop.hs`, complicates `Replay.hs` and error retries, and prevents `fisher-llm` from hosting self-contained two-stage golden tests.
3. **Approach 3 (Rejected): HTTP Transport Middleware Wrapper**
   - Rewrite serialized `/chat/completions` JSON bytes inside `Transport`.
   - *Why rejected:* Fragile raw JSON rewriting, awkward `Usage` summing and error propagation, poor fit with typed `Settings`.

---

## 4. Detailed Architecture & Module Specifications

### 4.1 Component 1: Shared JSON Schema Validator (`fisher-core` & `fisher-mcp`)

- **New module:** `fisher-core/src/Fisher/JsonSchema.hs`
  - Move the complete pure implementation of `validateSchema :: PyVal -> PyVal -> Maybe Text` and `pformat :: PyVal -> Text` from `fisher-mcp/src/Fisher/Mcp/Schema.hs` verbatim into `fisher-core/src/Fisher/JsonSchema.hs`.
  - Expose `Fisher.JsonSchema` in `fisher-core/fisher-core.cabal`.
- **Update module:** `fisher-mcp/src/Fisher/Mcp/Schema.hs`
  - Re-export `(validateSchema, pformat)` from `Fisher.JsonSchema`. Zero API or behavioral change for `fisher-mcp`.

### 4.2 Component 2: `Settings` & `ChatCompletions` Structured Output (`fisher-llm`)

- **Module:** `fisher-llm/src/Fisher/LLM/Types.hs`
  - Add:
    ```haskell
    data ToolCallingMode = Monolithic | TwoStage
      deriving (Eq, Show)

    toolCallingModeName :: ToolCallingMode -> Text
    -- "monolithic" | "two_stage"

    parseToolCallingMode :: Text -> Maybe ToolCallingMode
    -- case-insensitive trimmed: "monolithic" | "default" | "native" -> Monolithic
    --                           "two_stage" | "two-stage" | "twostage" -> TwoStage

    data TwoStageConfig = TwoStageConfig
      { tscWindowMessages :: !Int
      , tscMaxCatalogLine :: !Int
      , tscRoutingRubricMaxChars :: !Int
      , tscValidationRetries :: !Int
      , tscLeakedReplyRetries :: !Int
      }
      deriving (Eq, Show)

    defaultTwoStageConfig :: TwoStageConfig
    defaultTwoStageConfig = TwoStageConfig
      { tscWindowMessages = 8
      , tscMaxCatalogLine = 125
      , tscRoutingRubricMaxChars = 1200
      , tscValidationRetries = 1
      , tscLeakedReplyRetries = 1
      }
    ```
  - Extend `Settings` with four new fields at the end (keeping `defaultSettings` defaults backward-compatible):
    - `sTemperature :: Maybe Double` (default `Nothing`)
    - `sResponseFormat :: Maybe PyVal` (default `Nothing`)
    - `sToolCalling :: ToolCallingMode` (default `Monolithic`)
    - `sTwoStage :: TwoStageConfig` (default `defaultTwoStageConfig`)
  - Update all positional `Settings` constructors across the repo (prefer record syntax or `defaultSettings { ... }` where touched; update existing literals cleanly so `-Wall -Wcompat` has zero warnings).

- **Module:** `fisher-llm/src/Fisher/LLM/Chat.hs`
  - Update `buildBody`:
    - When `sResponseFormat s == Nothing`: emit `"tools"` and `"reasoning"` **byte-for-byte identically** to current `buildBody` (preserving all existing `fisher-llm` golden tests).
    - When `sResponseFormat s == Just rf`:
      - Omit `"tools"` when `sTools s` is `Nothing` or `Just []` (many local OpenAI-compatible servers such as Ollama/llama.cpp reject `"tools": null` combined with `response_format`).
      - Omit `"reasoning"` (preventing `supportsReasoningExtraBody` from injecting default OpenRouter `{"enabled": true, "effort": "medium"}` on structured JSON-schema calls — settled builder-check call).
      - Include `("response_format", rf)` in the body.
    - When `sTemperature s == Just t`: include `("temperature", PFloat t)` in the body.

### 4.3 Component 3: Two-Stage Structured Adapter (`fisher-llm/src/Fisher/LLM/TwoStage.hs` & `Client.hs`)

- **Wiring in `Fisher.LLM.Client.callModel`:**
  - When `sToolCalling s == TwoStage && sMode s == ChatCompletions` and `sTools s` contains at least one tool definition: delegate to `TwoStage.callModelTwoStage rt tr env s msgs`.
  - Otherwise (including `Monolithic`, empty/`Nothing` `sTools`, `AnthropicMessages`, `CodexResponses`): run existing monolithic `callModel` unchanged. (Builder's call settled here: non-`ChatCompletions` modes cleanly fall back to monolithic rather than failing, so switching providers mid-config never crashes.)

- **New module:** `fisher-llm/src/Fisher/LLM/TwoStage.hs`
  - **Public API:**
    - `ToolEntry (..)` (`teName`, `teDescription`, `teOneLine`, `teParameters`)
    - `extractToolEntries :: Int -> [PyVal] -> [ToolEntry]`
    - `renderStage1Catalog :: [ToolEntry] -> Text`
    - `stage1Schema :: [Text] -> PyVal`
    - `normalizeToolParamSchema :: PyVal -> PyVal`
    - `trimSlidingWindow :: Int -> [PyVal] -> [PyVal]`
    - `distillRoutingRubric :: Int -> [PyVal] -> Text`
    - `detectRepeatFromMessages :: Text -> PyVal -> [PyVal] -> Maybe Text`
    - `hasLeakedToolJson :: [Text] -> Text -> Bool`
    - `combineUsage :: Maybe Usage -> Maybe Usage -> Maybe Usage`
    - `callModelTwoStage :: Runtime -> Transport -> Env -> Settings -> [PyVal] -> IO (Either LLMError CallResult)`

  - **Stage 1 (Action Routing):**
    1. Extract `ToolEntry` list from `sTools s` (preserving order, deduplicating by tool name). Each `teOneLine` is `"- " <> name <> ": " <> summary` capped at `max 24 (tscMaxCatalogLine cfg)` chars (whitespace/newlines collapsed, `"..."` suffix if truncated).
    2. Build `stage1Msgs`:
       - System message combining:
         - Distilled routing rubric: concatenate `role == "system"` message texts from `msgs`, normalize blank runs, and cap to `tscRoutingRubricMaxChars` (default 1200 chars; retains high-level role/policy directives without overflowing small-model context).
         - Compact 1-line tool catalog.
         - Explicit routing instruction: choose `"reply"` if you can answer the user directly or have no tool to run; otherwise choose the single best tool name from the enum.
       - Trimmed sliding window of non-system messages (`trimSlidingWindow (tscWindowMessages cfg) nonSystemMsgs`):
         - Take the last `N` non-system messages (default 8).
         - Boundary sanitization: if the first message in the window has `role == "tool"`, expand backward to include its matching `assistant` message (or if unavailable/beyond limit, drop leading orphaned `role == "tool"` messages) so every local chat template sees valid role alternation.
         - Summarize oversized tool outputs in the Stage 1 window to 500 chars each so Stage 1 stays fast and within small-model context windows (original full `msgs` remain intact for Stage 2!).
    3. Issue single `ChatCompletions` call via internal `sendSingleChat` with:
       - `sToolCalling = Monolithic` (prevents recursion)
       - `sTools = Nothing`
       - `sTemperature = Just 0.0`
       - `sResponseFormat = Just (jsonSchemaResponseFormat True "next_action" (stage1Schema toolNames))` (note: `"strict": true` because Stage 1's tiny fixed schema is 100% OpenAI strict-compliant)
       - (`Chat.buildBody` automatically omits `"reasoning"` whenever `sResponseFormat` is `Just _`.)
       where:
       ```json
       {
         "type": "json_schema",
         "json_schema": {
           "name": "next_action",
           "strict": true,
           "schema": {
             "type": "object",
             "properties": {
               "next": { "type": "string", "enum": ["reply", "<tool_1>", "..."] }
             },
             "required": ["next"],
             "additionalProperties": false
           }
         }
       }
       ```
    4. Extract assistant text from Stage 1 response -> parse JSON object (stripping optional markdown code fences as defensive fallback if a server ignores strict mode) -> validate with `Fisher.JsonSchema.validateSchema (stage1Schema toolNames)`.
    5. If Stage 1 JSON is invalid or `"next"` is not `"reply"` or a known tool: retry Stage 1 once with a concise corrective user turn listing the allowed `"next"` values. If still invalid, degrade safely to Stage 2a (`"reply"`).

  - **Stage 2a (Assistant Reply):**
    1. Uses full original `msgs` (plus any optional forced-reply nudge message when redirected from Stage 2b validation failure or repeat interception).
    2. Calls `sendSingleChat` with `sToolCalling = Monolithic`, `sTools = Nothing`, `sResponseFormat = Nothing` (preserving caller's `sTemperature` if set, else `Nothing`).
    3. Check returned assistant text with `hasLeakedToolJson toolNames txt` (matches `[call NAME ...]` lines or raw/fenced JSON dicts whose `"name"`/`"tool"` matches a tool in `toolNames` and has a dict `"arguments"`/`"args"`/`"params"`/`"input"`, mirroring `Fisher.Agent.Hygiene.hasLeakedToolCall`).
    4. If leaked and `retries < tscLeakedReplyRetries cfg`: append assistant message + corrective user nudge ("Do not write tool calls as JSON or `[call ...]` in your reply. Answer the user directly in plain text.") and retry Stage 2a.
    5. Return `CallOk (o { oUsage = totalUsage }) rawResp` (preserving `oMessage` with no `tool_calls`).

  - **Stage 2b (Single-Tool Arguments):**
    1. Look up `entry :: ToolEntry` for chosen `<tool_k>`.
    2. Normalize `paramSchema = normalizeToolParamSchema (teParameters entry)`:
       - Ensure top-level is a `PDict` with `"type": "object"` and `"properties"` (default `PDict []` if missing).
       - If `"additionalProperties"` is absent, leave as-is for validation compatibility, or pass through tool's own schema cleanly; do not strip existing constraints (`required`, `enum`, `minimum`, `maximum`, etc.).
    3. Build `stage2bMsgs`: full original `msgs` + concise final user directive: `"Now produce the JSON arguments object for tool '" <> teName entry <> "' (" <> teDescription entry <> "). Match the required schema exactly."`
    4. Call `sendSingleChat` with `sToolCalling = Monolithic`, `sTools = Nothing`, `sTemperature = Just 0.0`, `sResponseFormat = Just (jsonSchemaResponseFormat False ("tool_args_" <> sanitizeSchemaName (teName entry)) paramSchema)` (`"strict": false` on Stage 2b so real Fisher tool schemas with optional parameters, `minimum`/`maximum`, and `default` work on both local servers and OpenAI/OpenRouter without HTTP 400 strict-subset rejections, while `Fisher.JsonSchema.validateSchema` enforces full schema compliance after decoding — settled builder-check call; `Chat.buildBody` suppresses `"reasoning"` automatically).
    5. Parse assistant text as JSON (with defensive fence-strip fallback) and run `validateSchema paramSchema parsedArgs`:
       - On parse or validation failure: if retries remain (`tscValidationRetries cfg`, default 1), append assistant reply + corrective user turn containing the exact schema error (`"Invalid arguments for '" <> teName entry <> "': " <> err <> "\nReturn a corrected JSON object matching the schema."`) and retry Stage 2b.
       - If still invalid after retries: fall back to **Stage 2a** with a brief nudge (`"Tool call to '" <> teName entry <> "' failed argument validation (" <> err <> "). Respond directly to the user or explain what is missing without emitting raw tool JSON."`) so no malformed `tool_calls` ever reach the agent loop.
    6. **Canonical Repeat-Call Interception (`detectRepeatFromMessages`):**
       - Canonicalize `parsedArgs` (recursively sort dict keys, strip cosmetic `"status"`, serialize via `dumpsUnicode`).
       - Skip interception if `<tool_k>` is a mutating tool (same prefix set as `Fisher.Agent.Hygiene.isMutatingTool`: `write_file`, `patch`, `edit_file`, `apply_patch`, `Write`, `Edit`, `MultiEdit`, `terminal`, `shell`, `bash`, `execute_code`, `todo`, `memory`).
       - Walk trailing messages in `msgs` backward until hitting a mutating tool call or user turn (Wait: walk across the current turn's recent tool exchanges — stop at a mutating tool call, NOT necessarily at a non-mutating user reminder, or walk all recent assistant+tool pairs since the last mutating tool call!). Collect consecutive identical `(toolName, canonicalArgs)` calls and their corresponding `role == "tool"` success/error outcomes (matching by `tool_call_id`).
       - If the immediately preceding tool call has the same `(teName entry, canonicalArgs)` and **succeeded** (count >= 1), OR has the same key and **failed** twice consecutively (count >= 2) with no intervening mutating tool call:
         - Intercept! Route to **Stage 2a** with forced-reply nudge (`"[Two-Stage Guard: Identical call to '" <> teName entry <> "' was already executed with no intervening mutation. Do not repeat it; synthesize your answer directly.]"`).
    7. **Emit Normalized `function_call`:**
       - Synthesize a normalized assistant message via `buildAssistantMessage (eUuidHex env)`:
         - `aContent = PNull` (empty content)
         - `aToolCalls = [obj [("id", PNull), ("type", str "function"), ("function", obj [("name", str (teName entry)), ("arguments", str (dumpsUnicode parsedArgs))])]]`
         - `finish = str "tool_calls"`
       - Return `CallOk (Outcome (str "tool_calls") (str "tool_calls") totalUsage msg) rawResp`.

  - **Usage Accounting (`combineUsage`):**
    - Sum `uPrompt`, `uCompletion`, `uTotal`, and `Maybe`-add `uCacheRead`, `uCacheWrite`, `uCost` across Stage 1, any retries, and Stage 2 so ledger/cost tracking accurately reflects total token consumption of the two-stage turn.

  - **Failure Propagation:**
    - Any `Left LLMError` or `Right (CallInvalid v)` from Stage 1 or Stage 2 propagates immediately to the caller (preserving `Loop.hs` retry/fallback/rate-limit handling).

### 4.4 Component 4: Agent Loop & CLI Configuration (`fisher-agent`, `fisher-cli`)

- **`fisher-agent/src/Fisher/Agent/Loop.hs` & `UiHooks.hs`:**
  - Add `cfgToolCalling :: ToolCallingMode` (default `Monolithic` in `defaultAgentConfig`) to `AgentConfig`.
  - Pass `sToolCalling = cfgToolCalling cfg` when building initial `Settings` in `newAgent`.
  - **1-Turn-per-logical-turn ledger pacing (`UiHooks.hs`, settled builder-check call):** In `uiTransport`, detect Stage 1 routing sub-calls by inspecting `hrBody hr` (`response_format.json_schema.name == "next_action"`). Emit `"cost"` with an extra `"substage": true` field for those sub-calls (leaving non-two-stage `"cost"` rows byte-identical). `Controller.ledgerSignals` still counts `Spent dollars` from `"substage": true` rows (exact dollar accounting), but skips emitting `Turn`, so one logical two-stage turn consumes 1 `Turn` of `--stall-turns` instead of 2+.
- **`fisher-cli/src/Fisher/Cli/AgentChat.hs`:**
  - Add `coToolCalling :: Maybe ToolCallingMode` (default `Nothing`) to `ChatOptions`.
  - Parse `--tool-calling <mode>` (accepting `monolithic` / `two_stage`; error on unknown value) in `parseQueryArgs` and chat flag parser.
  - Export `resolveToolCalling :: Maybe ToolCallingMode -> Maybe Text -> Text -> Text -> PyVal -> ToolCallingMode` taking `(mCli, mEnv, resolvedModel, runtimeSource, cfg)`:
    1. `Just mode` from CLI (`--tool-calling`)
    2. `FISHER_TOOL_CALLING` env var (parsed via `parseToolCallingMode`)
    3. Per-model map in `config.yaml`: `fisher.tool_calling_models.<resolvedModel>` (exact key match; lets `--tiers ollama/qwen3:8b,anthropic/claude-sonnet-4` automatically run Tier 0 in `two_stage` and Tier 1 in `monolithic`)
    4. Named `custom_providers` entry matching `runtimeSource` (`"custom_provider:<name>"` -> look up entry's `"tool_calling"` field in `config.yaml`'s `custom_providers` list)
    5. `model.tool_calling` or `fisher.tool_calling` in `config.yaml`
    6. Default `Monolithic`.
  - Wire `cfgToolCalling = resolveToolCalling (coToolCalling opts) envToolCalling model rtSource cfg` into `AgentConfig`.

### 4.5 Component 5: Tier-0 Local Worker & RDE-Guided Escalation (`fisher-search`, `fisher-cli`)

- **`fisher-search/src/Fisher/Search/Controller.hs`:**
  - Extend `StopReason`:
    ```haskell
    data StopReason = StallTurns | StallDollars | StallDrift
      deriving (Eq, Show, Generic)

    stopReasonText :: StopReason -> Text
    stopReasonText = \case
      StallTurns -> "turns"
      StallDollars -> "dollars"
      StallDrift -> "drift"
    ```
  - Extend `StallRule`:
    ```haskell
    data StallRule = StallRule
      { srTurns :: Int
      , srDollars :: Maybe Double
      , srMaxRde :: Maybe Double
      }
      deriving (Eq, Show)

    defaultStallRule :: StallRule
    defaultStallRule = StallRule 8 (Just 1.50) Nothing
    ```
  - Extend `Signal` & `Progress`:
    - `data Signal = Turn | Spent Double | Changed | Drift Double deriving (Eq, Show)`
    - Add `pgMaxRde :: Double` and `pgDriftSamples :: Int` to `Progress` (`emptyProgress` sets both to `0`).
    - `feed p (Drift e) = p { pgMaxRde = max (pgMaxRde p) e, pgDriftSamples = pgDriftSamples p + 1 }`
    - `feed p Changed = p { pgTurns = 0, pgDollars = 0, pgMaxRde = 0, pgDriftSamples = 0, pgChanged = True }` (making real target-file progress clears prior drift pressure).
  - Update `stallVerdict`:
    ```haskell
    stallVerdict (StallRule t0 md mr) p
      | pgTurns p >= t = Just (Stop StallTurns (pgTurns p) (pgDollars p))
      | Just d <- md, pgDollars p >= d = Just (Stop StallDollars (pgTurns p) (pgDollars p))
      | Just r <- mr, pgDriftSamples p > 0, pgMaxRde p >= r = Just (Stop StallDrift (pgTurns p) (pgDollars p))
      | otherwise = Nothing
    ```
  - Update `ledgerSignals`:
    - For `"cost"` rows: emit `Turn` ONLY when `field "substage" v /= Just (Bool True)`; always emit `Spent (toRealFloat n)` when numeric `"dollars"` is present (keeps 1 logical turn per two-stage call while preserving exact spend).
    - For `kind `elem` ["drift", "atc_gate"]`: extract the first numeric value among `"rde"`, `"post_E"` (ignoring `Null` when unregenerated), `"pre_E"`, `"post_e"`, `"energy"` from `data` -> `[Drift (toRealFloat n)]`.
- **`fisher-search/src/Fisher/Learn/Drift.hs`:**
  - Export pure `scoreLiveWorkerTurn :: Text -> [ToolCall] -> Double` (computing `tdEnergy` via `evalContractPreds` + `classifySpeechActs` + `buildTurnDrift defaultWeights (defaultContract Worker) 0 GeomSkipped`, offline `NoEncoder` mode — zero extra LLM or HTTP calls).
- **`fisher-cli/src/Fisher/Cli/Watch.hs`:**
  - Update `streamSignals` for native backend (`_`): in addition to `"assistant"` -> `Turn`, recognize `type == "drift"` or `type == "atc_gate"` JSON lines carrying numeric `"rde"` / `"post_E"` / `"pre_E"` / `"post_e"` / `"energy"` -> `Drift (toRealFloat n)`.
  - **Live symbolic+linguistic worker RDE scoring (per user decision):** When `isJust (srMaxRde rule)` during `poll`:
    - Track accumulated worker tool calls (`tool_start` ledger rows or native stream `tool_use` blocks) and assistant text (`message` ledger rows with `role == "assistant"` or native stream `assistant` text).
    - Whenever a new worker turn arrives (assistant message or completed batch of tool calls), compute `e = scoreLiveWorkerTurn assistantText recentToolCalls` and feed `Drift e` into `sProgress`! (Clear accumulated per-turn tool buffer when `Changed` arrives or on each new turn, while keeping recent call window for repeated-call detection.)
    - Explicit `"drift"` / `"atc_gate"` ledger/stream rows continue to feed `Drift e` as well (so both live `NoEncoder` scoring and any future full-embedding emitter work seamlessly).
    - When `srMaxRde rule == Nothing`, zero drift scoring runs (zero overhead on default search runs).
- **`fisher-cli/src/Fisher/Cli/Search.hs`:**
  - Add `raStallRde :: Maybe Double` (default `Nothing`) and `raToolCalling :: Maybe ToolCallingMode` (default `Nothing`) to `RunArgs`.
  - Parse `--stall-rde FLOAT` (positive float) and `--tool-calling monolithic|two_stage` in `parseRun`.
  - Add an unconditional `searchStallRdeConfig :: A.Value -> Maybe Double` helper reading `fisher.search.stall_rde` (matching `searchTiersConfig`, NOT gated by `nativeSearchDefaults`'s `nativeProviderName == "custom"` check — settled builder-check call), and resolve effective `stallRde = raStallRde ra <|> searchStallRdeConfig cfg`.
  - Pass effective `stallRde` as the 3rd field of `StallRule` in `Search.hs` when calling `watchChild`.
  - When `raToolCalling ra == Just mode`, inject `FISHER_TOOL_CALLING=<mode>` into native worker environment; when `Nothing`, leave `FISHER_TOOL_CALLING` unset so each tier worker resolves its own `tool_calling` mode from `fisher.tool_calling_models.<model>` / `custom_providers`!
  - Update `Search.hs` replay stop-reason parser to map `"drift"` -> `StallDrift`.
  - Update existing `StallRule` literals in `ControllerSpec.hs` and `WatchSpec.hs` to pass `Nothing` as the 3rd argument.
  - Because `Scheduler.hs` and `GraphRun.hs` already treat any `Just Stop` from `Watch.hs` as a stalled attempt (logging `AttemptStopped`/`NodeStopped`, adding `stallNote`, and climbing to the next tier via `tierFor`), `StallDrift` automatically escalates drifting Tier-0 local workers to Tier 1!

---

## 5. Verification Plan

All verification runs 100% offline inside the sandbox:
1. **`fisher-core` (`JsonSchemaSpec`):** Verify `Fisher.JsonSchema.validateSchema` and `Fisher.Mcp.Schema` re-export parity.
2. **`fisher-llm` (`TwoStageSpec` + existing `GoldenSpec`):**
   - Existing `GoldenSpec` passes byte-identical (zero regressions when `Monolithic` / `Nothing`).
   - Stage 1 routing to `"reply"` -> Stage 2a prose reply with summed `Usage`.
   - Stage 1 routing to `<tool_k>` -> Stage 2b single-tool schema at `temperature: 0` -> valid normalized `function_call` (`finish_reason = "tool_calls"`, `arguments` JSON string, summed `Usage`).
   - Stage 1 sliding window never starts with an orphaned `role: "tool"` message; compact 1-line catalog enforces $\le 125$-char cap.
   - Stage 2a leaked tool-JSON detection triggers corrective retry.
   - Stage 2b invalid JSON / schema validation failure triggers 1 repair retry -> succeeds if repaired, or falls back cleanly to Stage 2a forced reply if retries exhaust.
   - Stage 2b canonical repeat-call interception (identical non-mutating call after success, stripping cosmetic `"status"`, vs. mutating tool allowed through) forces Stage 2a reply.
   - Non-`ChatCompletions` mode (`AnthropicMessages`/`CodexResponses`) cleanly falls back to monolithic.
3. **`fisher-agent` (`LoopSpec`):**
   - `AgentConfig` default `cfgToolCalling == Monolithic` keeps all parity goldens green.
   - Opt-in `cfgToolCalling == TwoStage` runs a full multi-turn tool call + final answer through `Loop.hs` using scripted mock HTTP transport.
4. **`fisher-search` (`ControllerSpec`, `GraphRunSpec`):**
   - `StallDrift` triggers when `Drift e >= srMaxRde`, clears after `Changed`, stays disabled when `srMaxRde == Nothing`, parses `"drift"` and `"atc_gate"` ledger rows, and escalates Tier 0 -> Tier 1 in `GraphRun` / `Scheduler`.
5. **`fisher-cli` (`AgentChatSpec`, `WatchSpec`, `SearchSpec`):**
   - `resolveToolCalling` precedence (CLI > env > `fisher.tool_calling_models.<model>` > `custom_providers` > `model.tool_calling` > `Monolithic`).
   - `Watch.hs` stops a child on `StallDrift` from both `FromLedger` (`"drift"`/`"atc_gate"` rows) and `FromStream`.
   - `Search.hs` `--stall-rde` and `--tool-calling` flag parsing, `nativeSearchDefaults`, and `"drift"` stop replay.
6. **Full Offline Regression Gate:** All 8 packages (`fisher-core`, `fisher-tools`, `fisher-rlm`, `fisher-agent`, `fisher-llm`, `fisher-swarm`, `fisher-cli`, `fisher-search`) + `tools/test/typecheck-negative.sh` (10/10).

---

## 6. Left to the Builder

- Exact prompt wording for Stage 1 routing rubric wrapper, Stage 2b directive, and corrective retry notes (as long as they are concise, deterministic, and tested).
- Exact helper decomposition inside `TwoStage.hs` and whether `canonicalizeArgs` / `isMutatingTool` lives as a tiny internal helper in `TwoStage.hs` or a shared module in `fisher-core` (sharing in `fisher-core` is welcome if it keeps `Hygiene.hs` and `TwoStage.hs` in lockstep with zero churn).
- Exact test fixture construction in `TwoStageSpec.hs` and `LoopSpec.hs`.
