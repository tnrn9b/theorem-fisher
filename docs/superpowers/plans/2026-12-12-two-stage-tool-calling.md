# Phase 4: Two-Stage Grammar-Constrained Tool Calling & Tier-0 Escalation Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Add an opt-in two-stage grammar-constrained tool-calling adapter (`Fisher.LLM.TwoStage`) for small/local OpenAI-compatible `ChatCompletions` models and pair it with live RDE-guided `StallDrift` Tier-0 -> Tier-1 escalation in `fisher search`.

**Architecture:** Move pure `validateSchema`/`pformat` from `fisher-mcp` down to `fisher-core` (`Fisher.JsonSchema`), implement Stage 1 routing + Stage 2a/2b single-schema execution transparently inside `Fisher.LLM.Client.callModel` when `sToolCalling == TwoStage`, preserve 1-turn ledger pacing via `"substage": true` tagging in `UiHooks.hs`, and extend `Controller.hs` + `Drift.hs` + `Watch.hs` + `Search.hs` with `StallDrift` and live offline symbolic+linguistic worker RDE scoring.

**Tech Stack:** Haskell (GHC 9.6.7, Stack LTS 22.44, `-Wall -Wcompat`), `aeson`, `text`, `containers`, `sqlite-simple`, `hspec`. All builds and tests run 100% offline.

**Spec:** `docs/superpowers/specs/2026-12-12-two-stage-tool-calling-design.md`

## Global Constraints

- **Upstream parity defaults:** `ToolCallingMode` defaults to `Monolithic` everywhere; `srMaxRde` defaults to `Nothing`; `Chat.buildBody` must remain **byte-for-byte identical** when `sTemperature == Nothing && sResponseFormat == Nothing`.
- **Self-contained pure Haskell:** Zero new C/BLAS/Python/FFI dependencies and zero package cycles (`fisher-llm` depends only on `fisher-core`, never `fisher-mcp` or `fisher-agent`).
- **Compiler hygiene:** Every touched package must compile cleanly with `-Wall -Wcompat` (zero new warnings).
- **Never commit `stack.yaml.lock`:** Leave `stack.yaml.lock` untracked during task work.
- **Offline `fisher-search` test invocation:** Run `stack test fisher-search --ta '--skip "GraphLive" --skip "kills the whole process group"'`.

## Review Focus

1. **Orphaned leading `role: "tool"` message in Stage 1 sliding window:** `trimSlidingWindow` must never start a Stage 1 window on a `role: "tool"` message; it expands backward to include its paired `assistant` `tool_calls` message or drops orphaned leading tool entries (pinned in Task 2 `TwoStageSpec`).
2. **Markdown-fenced JSON or schema-violating Stage 2b output from local servers:** Defensive code-fence stripping + `validateSchema` must catch violations, run 1 repair retry with the exact validation error, and degrade cleanly to Stage 2a forced reply instead of emitting invalid `tool_calls` (pinned in Task 2 `TwoStageSpec`).
3. **OpenRouter auto-reasoning conflict on structured JSON calls:** `Chat.buildBody` must omit `"reasoning"` whenever `sResponseFormat == Just _` so OpenRouter URLs (`qwen/qwen3`, `deepseek/`, etc.) do not inject `{"enabled": true, "effort": "medium"}` into Stage 1 or Stage 2b (pinned in Task 2 `TwoStageSpec`).
4. **Two-stage sub-calls burning 2x `--stall-turns`:** `uiTransport` must tag Stage 1 `"next_action"` `"cost"` rows with `"substage": true`, and `Controller.ledgerSignals` must record `Spent` without emitting `Turn` for substage rows (pinned in Tasks 3, 4, and 5).
5. **`AtcGate` `"post_E": null` fallback & `Changed` drift reset:** `ledgerSignals` and `streamSignals` must skip `Null` `"post_E"` and fall back to `"pre_E"`, and `feed p Changed` must reset `pgMaxRde` and `pgDriftSamples` so a worker making real target progress is not stopped on stale drift (pinned in Tasks 4 and 5).

---

### Task 1: Relocate Pure JSON Schema Validator to `fisher-core` (`Fisher.JsonSchema`)

**Files:**
- Create: `fisher-core/src/Fisher/JsonSchema.hs`
- Modify: `fisher-core/fisher-core.cabal` (expose `Fisher.JsonSchema`, add `Fisher.JsonSchemaSpec` to test `other-modules`)
- Modify: `fisher-mcp/src/Fisher/Mcp/Schema.hs` (re-export `validateSchema`, `pformat` from `Fisher.JsonSchema`)
- Test: `fisher-core/test/Fisher/JsonSchemaSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Py.Value (PyVal (..), pyRepr)`
- Produces: `Fisher.JsonSchema (validateSchema :: PyVal -> PyVal -> Maybe Text, pformat :: PyVal -> Text)` and backward-compatible re-export from `Fisher.Mcp.Schema`.

- [ ] **Step 1: Write the failing test `fisher-core/test/Fisher/JsonSchemaSpec.hs`**

```haskell
module Fisher.JsonSchemaSpec (spec) where

import qualified Data.Text as T
import Test.Hspec

import Fisher.JsonSchema (pformat, validateSchema)
import Fisher.Py.Value (PyVal (..), obj, str)

spec :: Spec
spec = describe "Fisher.JsonSchema" $ do
  it "accepts valid objects and rejects missing required properties or wrong types" $ do
    let schema =
          obj
            [ ("type", str "object")
            , ("properties", obj [("path", obj [("type", str "string"), ("minLength", PInt 1)]), ("limit", obj [("type", str "integer"), ("minimum", PInt 1)])])
            , ("required", PList [str "path"])
            , ("additionalProperties", PBool False)
            ]
    validateSchema schema (obj [("path", str "Foo.lean"), ("limit", PInt 10)]) `shouldBe` Nothing
    validateSchema schema (obj [("limit", PInt 10)]) `shouldSatisfy` maybe False ("'path' is a required property" `T.isInfixOf`)
    validateSchema schema (obj [("path", str "Foo.lean"), ("extra", PInt 1)]) `shouldSatisfy` maybe False ("Additional properties are not allowed" `T.isInfixOf`)
    validateSchema schema (obj [("path", str ""), ("limit", PInt 0)]) `shouldSatisfy` (/= Nothing)

  it "validates enum and formats wide nested structures via pformat" $ do
    let schema = obj [("type", str "object"), ("properties", obj [("next", obj [("type", str "string"), ("enum", PList [str "reply", str "read_file"])])]), ("required", PList [str "next"])]
    validateSchema schema (obj [("next", str "read_file")]) `shouldBe` Nothing
    validateSchema schema (obj [("next", str "unknown")]) `shouldSatisfy` maybe False ("is not one of" `T.isInfixOf`)
    pformat (obj [("a", PInt 1)]) `shouldBe` "{'a': 1}"
```

- [ ] **Step 2: Run test to verify it fails**

Run: `stack test fisher-core --ta '-m "JsonSchema"'`
Expected: FAIL (module `Fisher.JsonSchema` does not exist yet).

- [ ] **Step 3: Move `Fisher.Mcp.Schema` implementation into `fisher-core/src/Fisher/JsonSchema.hs` and re-export**

Copy the full pure implementation of `validateSchema` and `pformat` verbatim from `fisher-mcp/src/Fisher/Mcp/Schema.hs` into `fisher-core/src/Fisher/JsonSchema.hs` (`module Fisher.JsonSchema (validateSchema, pformat)`), expose `Fisher.JsonSchema` in `fisher-core/fisher-core.cabal` (and add `Fisher.JsonSchemaSpec` to `other-modules`), and replace `fisher-mcp/src/Fisher/Mcp/Schema.hs` with a clean re-export of `Fisher.JsonSchema (validateSchema, pformat)`.

- [ ] **Step 4: Run tests to verify pass**

Run: `stack test fisher-core --ta '-m "JsonSchema"' && stack test fisher-mcp`
Expected: PASS (all `JsonSchemaSpec` and all existing `fisher-mcp` tests green, zero warnings).

- [ ] **Step 5: Commit**

```bash
git add fisher-core/src/Fisher/JsonSchema.hs fisher-core/fisher-core.cabal fisher-core/test/Fisher/JsonSchemaSpec.hs fisher-mcp/src/Fisher/Mcp/Schema.hs
git commit -m "Core/MCP: relocate pure Fisher.JsonSchema validator to fisher-core"
```

---

### Task 2: `Settings`, `Chat.buildBody` Structured Output, and `Fisher.LLM.TwoStage` Adapter (`fisher-llm`)

**Files:**
- Modify: `fisher-llm/src/Fisher/LLM/Types.hs`
- Modify: `fisher-llm/src/Fisher/LLM/Chat.hs`
- Create: `fisher-llm/src/Fisher/LLM/TwoStage.hs`
- Modify: `fisher-llm/src/Fisher/LLM/Client.hs`
- Modify: `fisher-llm/fisher-llm.cabal` (expose `Fisher.LLM.TwoStage`, add `Fisher.LLM.TwoStageSpec`)
- Modify: `fisher-llm/test/Fisher/LLM/GoldenSpec.hs:56` (update positional `Settings` constructor with default fields)
- Test: `fisher-llm/test/Fisher/LLM/TwoStageSpec.hs`

**Interfaces:**
- Consumes: `Fisher.JsonSchema (validateSchema)`, `Fisher.LLM.Normalize (Assistant (..), Outcome (..), Usage (..), buildAssistantMessage, outcomeOf, responseInvalid)`, `Fisher.LLM.Chat (chatRequest, buildBody)`, `Fisher.LLM.Http (Runtime, Transport, HttpResp (..), sdkSend)`.
- Produces:
  - In `Fisher.LLM.Types`:
    - `data ToolCallingMode = Monolithic | TwoStage deriving (Eq, Show)`
    - `toolCallingModeName :: ToolCallingMode -> Text` (`"monolithic"` | `"two_stage"`)
    - `parseToolCallingMode :: Text -> Maybe ToolCallingMode`
    - `data TwoStageConfig = TwoStageConfig { tscWindowMessages :: !Int, tscMaxCatalogLine :: !Int, tscRoutingRubricMaxChars :: !Int, tscValidationRetries :: !Int, tscLeakedReplyRetries :: !Int } deriving (Eq, Show)`
    - `defaultTwoStageConfig :: TwoStageConfig` (`8, 125, 1200, 1, 1`)
    - `Settings` extended with `sTemperature :: Maybe Double`, `sResponseFormat :: Maybe PyVal`, `sToolCalling :: ToolCallingMode`, `sTwoStage :: TwoStageConfig` (defaults `Nothing`, `Nothing`, `Monolithic`, `defaultTwoStageConfig`).
  - In `Fisher.LLM.TwoStage`:
    - `ToolEntry (..)`, `extractToolEntries :: Int -> [PyVal] -> [ToolEntry]`, `renderStage1Catalog :: [ToolEntry] -> Text`, `stage1Schema :: [Text] -> PyVal`, `normalizeToolParamSchema :: PyVal -> PyVal`, `trimSlidingWindow :: Int -> [PyVal] -> [PyVal]`, `distillRoutingRubric :: Int -> [PyVal] -> Text`, `detectRepeatFromMessages :: Text -> PyVal -> [PyVal] -> Maybe Text`, `hasLeakedToolJson :: [Text] -> Text -> Bool`, `combineUsage :: Maybe Usage -> Maybe Usage -> Maybe Usage`, `isStage1RequestBody :: Maybe PyVal -> Bool`, `callModelTwoStage :: Runtime -> Transport -> Env -> Settings -> [PyVal] -> IO (Either LLMError CallResult)`.

- [ ] **Step 1: Write the failing test `fisher-llm/test/Fisher/LLM/TwoStageSpec.hs`**

Pin every core behavior and Review Focus items 1–3:
1. `parseToolCallingMode` / `toolCallingModeName` round-trips (`monolithic`, `two_stage`, `two-stage`, invalid -> `Nothing`).
2. `Chat.buildBody` parity & structured output:
   - `sTemperature = Nothing, sResponseFormat = Nothing` keeps `"tools"` and OpenRouter auto-`"reasoning"` intact.
   - `sResponseFormat = Just rf, sTools = Nothing, sTemperature = Just 0.0` on an OpenRouter `qwen/qwen3` URL emits `"response_format"` and `"temperature": 0.0`, omits `"tools"`, and omits `"reasoning"` (Review Focus #3).
3. `extractToolEntries` + `renderStage1Catalog` enforces `<= 125`-char line cap and collapses newlines; `trimSlidingWindow` never starts on an orphaned `role: "tool"` message (expands to include matching `assistant` `tool_calls` turn or drops orphan — Review Focus #1).
4. Scripted mock `Transport` end-to-end tests through `callModel` with `sToolCalling = TwoStage`:
   - **Stage 1 -> `"reply"` -> Stage 2a:** verifies Stage 1 uses `temperature: 0`, `"strict": true`, `"name": "next_action"`, Stage 2a sends full `msgs` with no `response_format`, and returns combined `Usage` (`uPrompt`, `uCompletion`, `uTotal`, `uCost`).
   - **Stage 1 -> `"read_file"` -> Stage 2b:** verifies Stage 2b sends `"strict": false`, `"name": "tool_args_read_file"`, `temperature: 0`, validates against `read_file`'s schema, and returns normalized `CallOk` with `oFinish == str "tool_calls"`, `tool_calls[0].function.name == "read_file"`, JSON arguments string, and combined `Usage`.
   - **Stage 2a leaked-tool-JSON guard:** when Stage 2a emits `{"name": "read_file", "arguments": {"path": "A.lean"}}` or `[call read_file {"path": "A.lean"}]`, triggers 1 corrective retry and returns clean prose.
   - **Stage 2b fenced JSON & validation retry + fallback (Review Focus #2):** (a) accepts markdown-fenced valid JSON; (b) invalid schema triggers 1 repair retry that succeeds when corrected; (c) repeated invalid schema degrades to Stage 2a forced reply instead of emitting invalid `tool_calls`.
   - **Stage 2b canonical repeat-call interception:** identical non-mutating `read_file` call after prior succeeded call (ignoring cosmetic `"status"` key order/differences) intercepts and forces Stage 2a reply; mutating `edit_file` call passes through.
   - **Non-`ChatCompletions` fallback:** `sMode = AnthropicMessages` with `sToolCalling = TwoStage` runs monolithic without error.

- [ ] **Step 2: Run test to verify it fails**

Run: `stack test fisher-llm --ta '-m "TwoStage"'`
Expected: FAIL (missing types and `Fisher.LLM.TwoStage`).

- [ ] **Step 3: Implement `Types.hs`, `Chat.hs`, `TwoStage.hs`, and `Client.hs` wiring**

1. Update `Fisher.LLM.Types` with `ToolCallingMode`, `TwoStageConfig`, `defaultTwoStageConfig`, and the 4 new `Settings` fields; update `GoldenSpec.hs:56` to populate the 4 defaults (`Nothing Nothing Monolithic defaultTwoStageConfig`).
2. Update `Fisher.LLM.Chat.buildBody`:
   - When `sResponseFormat s == Nothing`: emit `"tools"` and `"reasoning"` identically to today (plus optional `"temperature"` when `Just t`).
   - When `sResponseFormat s == Just rf`: omit `"tools"` when `sTools s` is `Nothing` or `Just []`, omit `"reasoning"`, include `("response_format", rf)`, and include `("temperature", PFloat t)` when `Just t`.
3. Implement `Fisher.LLM.TwoStage`:
   - Expose `isStage1RequestBody :: Maybe PyVal -> Bool` checking `response_format.json_schema.name == "next_action"` (used by Task 3 `UiHooks.hs`).
   - Implement Stage 1 (distilled rubric <= 1200 chars, compact <= 125-char catalog, boundary-safe sliding window <= 8 messages with tool output capped at 500 chars for Stage 1 only, `"strict": true` enum schema, 1 retry on invalid JSON/enum, fallback to Stage 2a).
   - Implement Stage 2a (full `msgs`, `hasLeakedToolJson` check with `tscLeakedReplyRetries` corrective retries).
   - Implement Stage 2b (full `msgs` + concise tool directive, `normalizeToolParamSchema` ensuring `type: "object"` + `properties`, `"strict": false` `response_format`, `temperature: 0`, defensive code-fence stripping, `Fisher.JsonSchema.validateSchema` with `tscValidationRetries` repair retries, fallback to Stage 2a on exhaustion, `detectRepeatFromMessages` canonical repeat interception -> forced Stage 2a reply, and `buildAssistantMessage` producing standard normalized `tool_calls` with `combineUsage` across all sub-calls).
   - Propagate `Left LLMError` and `CallInvalid` directly.
4. Wire `Fisher.LLM.Client.callModel`: when `sToolCalling s == TwoStage && sMode s == ChatCompletions` and `Just (_:_) <- sTools s`, call `TwoStage.callModelTwoStage`; otherwise run existing monolithic path unchanged.

- [ ] **Step 4: Run `fisher-llm` test suite**

Run: `stack test fisher-llm`
Expected: PASS (all existing `GoldenSpec`, `AuthResolveSpec`, `EmbedSpec`, plus all new `TwoStageSpec` examples green, zero warnings).

- [ ] **Step 5: Commit**

```bash
git add fisher-llm/fisher-llm.cabal fisher-llm/src/Fisher/LLM/Types.hs fisher-llm/src/Fisher/LLM/Chat.hs fisher-llm/src/Fisher/LLM/TwoStage.hs fisher-llm/src/Fisher/LLM/Client.hs fisher-llm/test/Fisher/LLM/GoldenSpec.hs fisher-llm/test/Fisher/LLM/TwoStageSpec.hs
git commit -m "LLM: add TwoStage grammar-constrained tool-calling adapter and Chat structured output"
```

---

### Task 3: Wire `cfgToolCalling` in `Loop.hs`/`Replay.hs` and 1-Turn Substage Tagging in `UiHooks.hs` (`fisher-agent`)

**Files:**
- Modify: `fisher-agent/src/Fisher/Agent/Loop.hs` (`AgentConfig`, `defaultAgentConfig`, initial `Settings` in `newAgent`)
- Modify: `fisher-agent/src/Fisher/Agent/Replay.hs` (`configToPy`, `configFromPy`)
- Modify: `fisher-agent/src/Fisher/Agent/UiHooks.hs` (`uiTransport` `"substage": true` tagging on Stage 1 `"next_action"` calls)
- Test: `fisher-agent/test/Fisher/Agent/LoopSpec.hs`

**Interfaces:**
- Consumes: `Fisher.LLM.Types (ToolCallingMode (..), parseToolCallingMode, toolCallingModeName, sToolCalling)`, `Fisher.LLM.TwoStage (isStage1RequestBody)`.
- Produces: `AgentConfig.cfgToolCalling :: ToolCallingMode` (default `Monolithic`), backward-compatible `Replay.configToPy`/`configFromPy`, and `uiTransport` emitting `"substage": true` on Stage 1 `"cost"` ledger rows while leaving normal `"cost"` rows unchanged.

- [ ] **Step 1: Write failing tests in `fisher-agent/test/Fisher/Agent/LoopSpec.hs`**

Add tests pinning:
1. `cfgToolCalling defaultAgentConfig == Monolithic`, `configToPy defaultAgentConfig` omits `"tool_calling"` (backward parity), and `configFromPy` round-trips `cfgToolCalling = TwoStage` via `"tool_calling": "two_stage"`.
2. Opt-in `cfgToolCalling = TwoStage` runs a full tool-call turn (Stage 1 -> `"read_file"`, Stage 2b -> args, tool executes, Stage 1 -> `"reply"`, Stage 2a -> prose) through `Loop.hs` with a scripted mock `Transport`.
3. `uiTransport` tags `"cost"` ledger rows emitted from Stage 1 (`response_format.json_schema.name == "next_action"`) with `"substage": true` and omits `"substage"` on Stage 2 / monolithic `"cost"` rows (Review Focus #4).

- [ ] **Step 2: Run test to verify it fails**

Run: `stack test fisher-agent --ta '-m "Loop"'`
Expected: FAIL (`cfgToolCalling` not defined).

- [ ] **Step 3: Implement `Loop.hs`, `Replay.hs`, and `UiHooks.hs` updates**

1. Add `cfgToolCalling :: ToolCallingMode` (default `Monolithic`) to `AgentConfig` in `Loop.hs`; set `sToolCalling = cfgToolCalling cfg` in `newAgent`'s `Settings`.
2. In `Replay.hs`: emit `("tool_calling", str (toolCallingModeName (cfgToolCalling c)))` in `configToPy` ONLY when `cfgToolCalling c /= Monolithic`; in `configFromPy`, parse `get "tool_calling" v >>= asText >>= parseToolCallingMode` defaulting to `Monolithic`.
3. In `UiHooks.hs` `uiTransport`: check `substage = isStage1RequestBody (hrBody hr)` inside `tRequest`; when `substage` is `True`, append `("substage", A.Bool True)` to the emitted `"cost"` ledger event (still updating `uhUsage` dollars/tokens accurately); when `False`, emit the exact existing 3-field `"cost"` payload unchanged.

- [ ] **Step 4: Run `fisher-agent` test suite**

Run: `stack test fisher-agent --ta '-m "Loop|Replay|UiHooks"'`
Expected: PASS (zero regressions, zero warnings).

- [ ] **Step 5: Commit**

```bash
git add fisher-agent/src/Fisher/Agent/Loop.hs fisher-agent/src/Fisher/Agent/Replay.hs fisher-agent/src/Fisher/Agent/UiHooks.hs fisher-agent/test/Fisher/Agent/LoopSpec.hs
git commit -m "Agent: wire cfgToolCalling into Loop/Replay and tag two-stage Stage 1 cost rows"
```

---

### Task 4: `Controller.hs` `StallDrift`, Substage Pacing, and `Drift.hs` Live Worker Scorer (`fisher-search`)

**Files:**
- Modify: `fisher-search/src/Fisher/Search/Controller.hs`
- Modify: `fisher-search/src/Fisher/Learn/Drift.hs`
- Test: `fisher-search/test/Fisher/Search/ControllerSpec.hs`
- Test: `fisher-search/test/Fisher/Search/GraphRunSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Role.Contract (defaultContract, defaultWeights, GeomScore (GeomSkipped), buildTurnDrift, tdEnergy)`, `Fisher.Learn.Mistakes (ToolCall (..))`.
- Produces:
  - In `Fisher.Search.Controller`:
    - `StopReason = StallTurns | StallDollars | StallDrift` (`stopReasonText StallDrift = "drift"`)
    - `StallRule { srTurns :: Int, srDollars :: Maybe Double, srMaxRde :: Maybe Double }` (`defaultStallRule = StallRule 8 (Just 1.50) Nothing`)
    - `Signal = Turn | Spent Double | Changed | Drift Double`
    - `Progress` with `pgMaxRde :: Double`, `pgDriftSamples :: Int`
    - `extractDriftEnergy :: Value -> Maybe Double` (reads first numeric among `"rde"`, `"post_E"`, `"pre_E"`, `"post_e"`, `"energy"`, skipping `Null` values)
  - In `Fisher.Learn.Drift`:
    - `scoreLiveWorkerTurn :: Text -> [ToolCall] -> Double` (pure `NoEncoder`/`GeomSkipped` symbolic+linguistic energy for a live `Worker` turn).

- [ ] **Step 1: Write failing tests in `ControllerSpec.hs` and `GraphRunSpec.hs`**

1. In `ControllerSpec.hs`:
   - `StallDrift` fires when `srMaxRde = Just 0.5` and `Drift 0.6` arrives (`stopReasonText StallDrift == "drift"`), does not fire when `srMaxRde == Nothing`, and clears after `Changed` so a later turn with no new drift is not stopped (Review Focus #5).
   - `ledgerSignals` emits `Spent` without `Turn` when a `"cost"` row has `"substage": true` (Review Focus #4).
   - `ledgerSignals` parses `"drift"` (`{"rde": 0.7}`) and `"atc_gate"` (`{"post_E": null, "pre_E": 0.65}` -> falls back to `0.65`, and `{"post_E": 0.4, "pre_E": 0.9}` -> uses `0.4` — Review Focus #5).
   - `scoreLiveWorkerTurn` returns `0.0` for clean worker text/tools and `> 0.0` for contract-violating worker turns (e.g., repeated identical tool calls 3x or prohibited prose/sorry behavior).
2. In `GraphRunSpec.hs`:
   - Verify a `Stop StallDrift` outcome on Tier 0 escalates the goal to Tier 1 on the next attempt via `tierFor`.

- [ ] **Step 2: Run test to verify it fails**

Run: `stack test fisher-search --ta '-m "Controller"'`
Expected: FAIL (`StallDrift`, `Drift`, `srMaxRde` not defined).

- [ ] **Step 3: Implement `Controller.hs` and `Drift.hs` updates**

1. Update `Controller.hs`:
   - Add `StallDrift` to `StopReason` (`stopReasonText StallDrift = "drift"`).
   - Add `srMaxRde :: Maybe Double` to `StallRule` (`defaultStallRule = StallRule 8 (Just 1.50) Nothing`).
   - Add `Drift Double` to `Signal`; add `pgMaxRde :: Double` and `pgDriftSamples :: Int` to `Progress` (`emptyProgress` initializes both to `0`).
   - In `feed`: `Drift e` updates `pgMaxRde = max (pgMaxRde p) e, pgDriftSamples = pgDriftSamples p + 1`; `Changed` resets `pgTurns = 0, pgDollars = 0, pgMaxRde = 0, pgDriftSamples = 0, pgChanged = True`.
   - In `stallVerdict`: check `StallTurns`, `StallDollars`, then `Just r <- mr, pgDriftSamples p > 0, pgMaxRde p >= r -> Just (Stop StallDrift (pgTurns p) (pgDollars p))`.
   - Export `extractDriftEnergy :: Value -> Maybe Double` checking `"rde"`, `"post_E"`, `"pre_E"`, `"post_e"`, `"energy"` in order, taking only `Number n` (ignoring `Null` and non-numbers).
   - In `ledgerSignals`: on `"cost"`, emit `Turn` only when `field "substage" v /= Just (Bool True)`, always emit `Spent`; on `"drift"` or `"atc_gate"`, emit `[Drift e | Just e <- [extractDriftEnergy v]]`.
2. Export `scoreLiveWorkerTurn :: Text -> [ToolCall] -> Double` in `Fisher.Learn.Drift` constructing a lightweight `TurnInput` for `Worker` (with `tiOutput = txt`, `tiToolCalls = calls`, `tiAttemptToolCalls = Just calls`, `tiIsFinal = False`), evaluating `evalContractPreds` + `classifySpeechActs`, and returning `tdEnergy (buildTurnDrift defaultWeights (defaultContract Worker) 0 GeomSkipped acts preds)`.
3. Update existing `StallRule` literals in `ControllerSpec.hs`.

- [ ] **Step 4: Run `fisher-search` tests**

Run: `stack test fisher-search --ta '--skip "GraphLive" --skip "kills the whole process group"'`
Expected: PASS (zero failures, zero warnings).

- [ ] **Step 5: Commit**

```bash
git add fisher-search/src/Fisher/Search/Controller.hs fisher-search/src/Fisher/Learn/Drift.hs fisher-search/test/Fisher/Search/ControllerSpec.hs fisher-search/test/Fisher/Search/GraphRunSpec.hs
git commit -m "Search: add StallDrift, substage turn pacing, and live worker RDE scorer"
```

---

### Task 5: CLI Wiring (`AgentChat.hs`, `Watch.hs`, `Search.hs`) & Integration Tests (`fisher-cli`)

**Files:**
- Modify: `fisher-cli/src/Fisher/Cli/AgentChat.hs`
- Modify: `fisher-cli/src/Fisher/Cli/Watch.hs`
- Modify: `fisher-cli/src/Fisher/Cli/Search.hs`
- Test: `fisher-cli/test/Fisher/Cli/AgentChatSpec.hs`
- Test: `fisher-cli/test/Fisher/Cli/WatchSpec.hs`
- Test: `fisher-cli/test/Fisher/Cli/SearchSpec.hs`

**Interfaces:**
- Consumes: `Fisher.LLM.Types (ToolCallingMode (..), parseToolCallingMode, toolCallingModeName)`, `Fisher.Agent.Loop (cfgToolCalling)`, `Fisher.Search.Controller (StallRule (..), Stop (..), StopReason (..), Signal (..), extractDriftEnergy)`, `Fisher.Learn.Drift (scoreLiveWorkerTurn)`, `Fisher.Learn.Mistakes (ToolCall (..))`.
- Produces:
  - `AgentChat.hs`: `coToolCalling :: Maybe ToolCallingMode`, `--tool-calling monolithic|two_stage`, `resolveToolCalling :: Maybe ToolCallingMode -> Maybe Text -> Text -> Text -> PyVal -> ToolCallingMode`.
  - `Watch.hs`: live symbolic+linguistic worker drift scoring when `isJust (srMaxRde rule)`, plus explicit `"drift"`/`"atc_gate"` parsing in `streamSignals`.
  - `Search.hs`: `raStallRde :: Maybe Double`, `raToolCalling :: Maybe ToolCallingMode`, `--stall-rde FLOAT`, `--tool-calling monolithic|two_stage`, unconditional `searchStallRdeConfig :: A.Value -> Maybe Double`, conditional `FISHER_TOOL_CALLING` worker env injection, and `"drift"` -> `StallDrift` stop replay.

- [ ] **Step 1: Write failing tests in `AgentChatSpec.hs`, `WatchSpec.hs`, and `SearchSpec.hs`**

1. `AgentChatSpec.hs`:
   - `parseQueryArgs` parses `--tool-calling two_stage` and `--tool-calling monolithic`, rejecting invalid values.
   - `resolveToolCalling` honors exact precedence: CLI > `FISHER_TOOL_CALLING` > `fisher.tool_calling_models.<model>` > matching `custom_providers` entry (via `"custom_provider:<name>"`) > `model.tool_calling` / `fisher.tool_calling` > `Monolithic`.
2. `WatchSpec.hs`:
   - `watchChildWith` stops a child with `StopReason == StallDrift` when:
     (a) `FromLedger` receives an explicit `"atc_gate"` row with `{"post_E": null, "pre_E": 0.8}` >= `srMaxRde = Just 0.5`;
     (b) `FromLedger` receives real worker tool/message rows that trigger live `scoreLiveWorkerTurn` >= `srMaxRde` (e.g., 3x repeated identical `tool_start` calls) with zero explicit `"drift"` rows;
     (c) `FromStream` receives a native `"drift"` event >= `srMaxRde`.
   - `watchChildWith` with `srMaxRde = Nothing` ignores drift rows; `"cost"` rows with `"substage": true` do NOT count toward `StallTurns` while still pricing `wDollars` (Review Focus #4 & #5).
3. `SearchSpec.hs`:
   - `parseRun` parses `--stall-rde 0.55` and `--tool-calling two_stage`, defaults to `Nothing`.
   - `searchStallRdeConfig` reads `fisher.search.stall_rde` unconditionally (even when `native_provider` is not `"custom"`).
   - Native worker env helper injects `FISHER_TOOL_CALLING=two_stage` when `raToolCalling == Just TwoStage`, and leaves `FISHER_TOOL_CALLING` unset when `raToolCalling == Nothing` so per-tier `fisher.tool_calling_models` controls Tier 0 vs Tier 1.

- [ ] **Step 2: Run tests to verify they fail**

Run: `stack test fisher-cli --ta '-m "AgentChat|Watch|Search"'`
Expected: FAIL (missing `coToolCalling`, `resolveToolCalling`, `raStallRde`, `searchStallRdeConfig`, and 3-arg `StallRule`).

- [ ] **Step 3: Implement `AgentChat.hs`, `Watch.hs`, and `Search.hs` updates**

1. `AgentChat.hs`:
   - Add `coToolCalling :: Maybe ToolCallingMode` (default `Nothing`) to `ChatOptions`, parse `--tool-calling <mode>` in `parseQueryArgs` and chat flag parser.
   - Export `resolveToolCalling :: Maybe ToolCallingMode -> Maybe Text -> Text -> Text -> PyVal -> ToolCallingMode` implementing the exact 6-level precedence chain.
   - Pass resolved `cfgToolCalling` into `AgentConfig` inside `newChatSession` / `ensureAgent`.
2. `Watch.hs`:
   - Update `streamSignals` for native backend (`_`) to also parse `"drift"` and `"atc_gate"` JSON lines via `extractDriftEnergy` -> `Drift e`.
   - Track recent worker `ToolCall`s in `St` (`sToolCalls :: [ToolCall]`, cleared on `Changed` or capped to a recent window) and when `isJust (srMaxRde rule)` during `poll`, score newly observed worker turns (new `message` with `role == "assistant"` or newly accumulated `tool_start` calls in ledger/stream) via `scoreLiveWorkerTurn` and feed `Drift e` into `sProgress`.
   - When `srMaxRde rule == Nothing`, skip live drift scoring completely.
3. `Search.hs`:
   - Add `raStallRde :: Maybe Double` and `raToolCalling :: Maybe ToolCallingMode` to `RunArgs` (`defaultRunArgs` sets both `Nothing`).
   - Parse `--stall-rde FLOAT` (`x > 0`) and `--tool-calling <mode>` in `parseRun`; document in `runUsageText`.
   - Export `searchStallRdeConfig :: A.Value -> Maybe Double` reading `fisher.search.stall_rde` (positive float) unconditionally.
   - Wire `StallRule (raStallTurns ra) (if native then Just (raStallDollars ra) else Nothing) (raStallRde ra <|> searchStallRdeConfig cfg)`.
   - Only set `FISHER_TOOL_CALLING` in native worker env when `Just mode <- [raToolCalling ra]` (never clobbering per-model tier config when `Nothing`).
   - Update replay stop-reason parser (`"drift"` -> `StallDrift`, `"dollars"` -> `StallDollars`, else `StallTurns`).
   - Update existing positional `StallRule` literals in `WatchSpec.hs` to pass `Nothing` as the 3rd field.

- [ ] **Step 4: Run `fisher-cli` tests**

Run: `stack test fisher-cli --ta '-m "AgentChat|Watch|Search"'`
Expected: PASS (zero failures, zero warnings).

- [ ] **Step 5: Commit**

```bash
git add fisher-cli/src/Fisher/Cli/AgentChat.hs fisher-cli/src/Fisher/Cli/Watch.hs fisher-cli/src/Fisher/Cli/Search.hs fisher-cli/test/Fisher/Cli/AgentChatSpec.hs fisher-cli/test/Fisher/Cli/WatchSpec.hs fisher-cli/test/Fisher/Cli/SearchSpec.hs
git commit -m "CLI: wire --tool-calling, --stall-rde, live Watch worker RDE, and per-tier defaults"
```

---

## Final Offline Regression Gate

After all 5 tasks pass individual reviews and the whole-branch final review (+ any fix wave):
1. `stack test fisher-core fisher-tools fisher-rlm fisher-agent fisher-llm fisher-swarm fisher-cli`
2. `stack test fisher-search --ta '--skip "GraphLive" --skip "kills the whole process group"'`
3. `zsh tools/test/typecheck-negative.sh` (must reject 10/10)
