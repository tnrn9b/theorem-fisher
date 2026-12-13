# `fisher config auto` Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Add a safe, schema-validated `fisher config auto [GOAL...]` subcommand that lets the configured LLM inspect a strictly redacted environment snapshot and recommend persistent `config.yaml` updates from a typed 16-key allow-list, showing a before -> after diff and applying approved changes atomically.

**Architecture:** Extend `Fisher.Config.Set` in `fisher-core` with a single-write atomic batch patcher (`applyConfigPatchesAt`), build the pure allow-list, redactor, prompt builder, and strict validator in `Fisher.Config.Auto` (`fisher-core`), and wire the `fisher config auto` CLI flow (with 1 repair retry, all-or-nothing refusal on unrecovered rejections, and clean `--dry-run`/`--yes`/`--json`/interactive modes) in `Fisher.Cli.ConfigAuto` + `Main.hs`.

**Tech Stack:** Haskell (GHC 9.6.7, Stack LTS 22.44, `-Wall -Wcompat`), `aeson`, `yaml`, `text`, `optparse-applicative`, `hspec`. All tests run 100% offline.

**Spec:** `docs/superpowers/specs/2026-12-12-config-auto-design.md`

## Global Constraints

- **Zero secret exposure:** Never include `.env` values, `sApiKey`, `api_key` fields from `custom_providers` or `auxiliary.*`, or unredacted `config.yaml` dumps in `AutoSnapshot` or outgoing LLM prompts.
- **No partial writes:** If *any* proposed entry fails allow-list, type, or bounds validation after the single repair retry, refuse to apply *any* change (even under `--yes`) and exit `1`.
- **Atomic batch write:** Approved updates are written in a single `atomicWriteFile` rename preserving user key order, symlinks, and `0600`/existing file mode.
- **Compiler hygiene:** Every touched package must compile cleanly with `-Wall -Wcompat` (zero new warnings).
- **Never commit `stack.yaml.lock`:** Leave `stack.yaml.lock` untracked during task work.

## Review Focus

1. **Duplicate keys in a model's `changes` array where one entry is invalid and one is valid:** Checking all entries first and collecting every invalid entry into `apRejected` (rather than letting a later valid duplicate mask an earlier invalid entry) guarantees all-or-nothing rejection triggers repair retry (pinned in Task 2 `ConfigAutoSpec`).
2. **Non-integer floats proposed for `AkInt` keys (`agent.max_turns: 45.5`) or non-finite numbers (`NaN`/`Infinity`) for `AkDouble`:** `parseAndValidateProposal` must reject fractional numbers on `AkInt` and non-finite numbers on `AkDouble` cleanly into `apRejected` (pinned in Task 2 `ConfigAutoSpec`).
3. **Conflicting runtime defaults (`fisher.loop_hygiene`, `fisher.spill_store`) and unset-by-default (`fisher.search.stall_rde`) no-op filtering:** Keys with `csDefault == Nothing` must NOT be dropped as no-ops when unset in `config.yaml`, while single-default keys (`fisher.smt.enabled: true`, `fisher.context: "compress"`) ARE dropped as no-ops when unset in `config.yaml` (pinned in Task 2 `ConfigAutoSpec`).
4. **`--json` on an interactive TTY without `--yes`:** Must never call `aeConfirm` or print prose/prompt text to `stdout`; emits pure JSON with `"applied": false` and exits `0`, and on errors/rejections emits `{"ok": false, "error": ..., "applied": false, "rejected": [...]}` and exits `1` (pinned in Task 3 `ConfigAutoSpec`).
5. **Secret redaction in live HTTP prompt body (`api_key`, `custom_providers` credentials, `.env` keys):** Outgoing HTTP request body captured by mock `Transport` must contain zero configured secrets and zero raw `base_url` credentials/query strings (pinned in Task 3 `ConfigAutoSpec`).

---

### Task 1: Atomic Batch Config Patcher (`Fisher.Config.Set.applyConfigPatchesAt`)

**Files:**
- Modify: `fisher-core/src/Fisher/Config/Set.hs`
- Test: `fisher-core/test/Fisher/ConfigSetSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Config.Set` internals (`setTarget`, `setPath`, `configPathIn`, `ensureFisherHomeAt`, `atomicWriteFile`, `secureFile`, `keyOrderOfFile`, `encodeOrdered`).
- Produces: `applyConfigPatchesAt :: FilePath -> [([Text], Value)] -> IO (Either Text FilePath)` exported from `Fisher.Config.Set`.

- [ ] **Step 1: Write failing tests in `fisher-core/test/Fisher/ConfigSetSpec.hs`**

Add tests pinning:
1. `applyConfigPatchesAt` atomically writes multiple nested paths (`["fisher", "tool_calling"]`, `["agent", "max_turns"]`, `["fisher", "drift", "gate", "tau"]`) into a new or existing `config.yaml`, preserving existing unrelated user keys and `0600` permissions on newly created files.
2. `applyConfigPatchesAt` refuses empty paths (`[]`), empty segments, or any `.env`/credential target (`["OPENAI_API_KEY"]`, `["my_api_key"]`, `["auth_token"]`) and leaves existing `config.yaml` untouched.
3. `applyConfigPatchesAt` refuses a non-mapping `config.yaml` (e.g. a YAML list) and leaves the file untouched.
4. `applyConfigPatchesAt` with an empty patch list `[]` succeeds cleanly without corrupting an existing `config.yaml`.

- [ ] **Step 2: Run test to verify it fails**

Run: `stack test fisher-core --ta '-m "ConfigSet"'`
Expected: FAIL (`applyConfigPatchesAt` not in scope).

- [ ] **Step 3: Implement `applyConfigPatchesAt` in `fisher-core/src/Fisher/Config/Set.hs`**

Validate every `(path, _)` upfront (reject `null path`, any `T.null` segment, or `setTarget (T.intercalate "." path) /= ToConfig path`) before touching disk. Read existing `config.yaml` (returning `Left` if non-mapping, `Right KM.empty` if absent/empty/unparseable matching `setConfigValueAt`), fold `setPath` across all patches in order (`foldl' (\acc (p, v) -> setPath p v acc) o patches`), preserve `keyOrderOfFile`, follow symlinks (`canonicalizePath`), preserve existing file mode (or `secureFile` on new file), write once via `atomicWriteFile ".config_.tmp"`, and return `Right cfgPath`.

- [ ] **Step 4: Run `ConfigSetSpec`**

Run: `stack test fisher-core --ta '-m "ConfigSet"'`
Expected: PASS (0 failures, 0 new warnings).

- [ ] **Step 5: Commit**

```bash
git add fisher-core/src/Fisher/Config/Set.hs fisher-core/test/Fisher/ConfigSetSpec.hs
git commit -m "Core: add atomic batch applyConfigPatchesAt to Fisher.Config.Set"
```

---

### Task 2: Pure Allow-List, Redacted Snapshot, Prompt Builder & Validator (`Fisher.Config.Auto`)

**Files:**
- Create: `fisher-core/src/Fisher/Config/Auto.hs`
- Modify: `fisher-core/fisher-core.cabal` (expose `Fisher.Config.Auto`, register `Fisher.ConfigAutoSpec`)
- Test: `fisher-core/test/Fisher/ConfigAutoSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Config (getPath)`, `Fisher.Py.Value (PyVal (..), fromAeson, toAeson, loads, obj, str)`, `Fisher.JsonSchema (validateSchema)`.
- Produces (exported from `Fisher.Config.Auto`):
  - `AllowedKind (..)`, `ConfigSpec (..)`, `CustomProviderInfo (..)`, `AutoSnapshot (..)`, `ProposedChange (..)`, `AutoProposal (..)`
  - `allowedConfigSpecs :: [ConfigSpec]` (exact 16 keys + types/bounds + `csDefault` + `csDefaultNote` from spec §4.1)
  - `autoConfigResponseSchema :: PyVal`
  - `isLocalBaseUrl :: Text -> Bool`
  - `buildAutoSnapshot :: Text -> Text -> Text -> Text -> [Text] -> Maybe Text -> Value -> Maybe Text -> AutoSnapshot`
  - `buildAutoPrompt :: AutoSnapshot -> (Text, Text)`
  - `parseAndValidateProposal :: Value -> Text -> Either Text AutoProposal`
  - `renderProposalLines :: AutoProposal -> [Text]`
  - `proposalToJson :: Bool -> AutoProposal -> Value`
  - `errorToJson :: Text -> [(Text, Text)] -> Value`

- [ ] **Step 1: Write failing tests in `fisher-core/test/Fisher/ConfigAutoSpec.hs`**

Pin every pure requirement and Review Focus items #1–#3:
1. `allowedConfigSpecs` has all 16 expected keys, unique keys, and matches `autoConfigResponseSchema` enum.
2. `buildAutoSnapshot` classifies `http://127.0.0.1:11434/v1` / `http://localhost:8000/v1` / `http://[::1]:8080/v1` as local and `https://openrouter.ai/api/v1` as remote; extracts `custom_providers` names + `is_local` while NEVER capturing `api_key` or `base_url` secrets; includes ONLY allow-listed keys from `cfg` (prompt text contains zero secrets from `custom_providers` / `auxiliary`).
3. `parseAndValidateProposal`:
   - Parses raw JSON, markdown-fenced JSON (` ```json ... ``` `), and `<think>...</think>`-prefixed JSON.
   - Enforces exact types, bounds, and enums across all 4 `AllowedKind` variants (rejects `agent.max_turns: 45.5` fractional float, `agent.max_turns: 9999`, `compression.threshold: 1.5`, `fisher.context: "bogus"`, `fisher.loop_hygiene: "yes"` string — Review Focus #2).
   - Quarantines unknown/secret keys (`OPENAI_API_KEY`, `terminal.backend`, `bogus.key`) into `apRejected` and never puts them in `apChanges`.
   - Duplicate keys where an earlier entry is invalid still record the failure in `apRejected` (Review Focus #1).
   - No-op filtering (Review Focus #3): drops `fisher.smt.enabled: true` and `fisher.context: "compress"` when unset in `config.yaml` (matches `csDefault`), keeps `fisher.loop_hygiene: true`, `fisher.spill_store: false`, and `fisher.search.stall_rde: 0.45` when unset in `config.yaml` (`csDefault == Nothing`), and drops them when already explicitly set to the same value in `config.yaml`.
   - Returns `Left` on malformed JSON or missing/empty `summary` or non-array `changes`.
4. `renderProposalLines`, `proposalToJson`, and `errorToJson` format diffs, `(default: ...)` notes, and JSON shapes cleanly.

- [ ] **Step 2: Run test to verify it fails**

Run: `stack test fisher-core --ta '-m "ConfigAuto"'`
Expected: FAIL (`Could not find module 'Fisher.Config.Auto'`).

- [ ] **Step 3: Implement `fisher-core/src/Fisher/Config/Auto.hs` and register in `fisher-core.cabal`**

Implement all types and pure functions cleanly using strict `foldl'`, `Network.URI` (already in `fisher-core.cabal` `build-depends`) for `isLocalBaseUrl` host parsing, and exact spec §4.1 validation rules. Zero new `-Wall -Wcompat` warnings.

- [ ] **Step 4: Run `fisher-core` config tests**

Run: `stack test fisher-core --ta '-m "Config"'`
Expected: PASS (all `ConfigSpec`, `ConfigSetSpec`, and `ConfigAutoSpec` tests green, zero warnings).

- [ ] **Step 5: Commit**

```bash
git add fisher-core/fisher-core.cabal fisher-core/src/Fisher/Config/Auto.hs fisher-core/test/Fisher/ConfigAutoSpec.hs
git commit -m "Core: add Fisher.Config.Auto allow-list, redactor, prompt builder, and validator"
```

---

### Task 3: `fisher config auto` CLI Command & `Main.hs` Integration (`fisher-cli`)

**Files:**
- Create: `fisher-cli/src/Fisher/Cli/ConfigAuto.hs`
- Modify: `fisher-cli/fisher-cli.cabal` (expose `Fisher.Cli.ConfigAuto`, register `Fisher.Cli.ConfigAutoSpec`)
- Modify: `fisher-cli/app/Main.hs` (add `ConfigAuto AutoOpts` under `command "config"` subparser and dispatch)
- Test: `fisher-cli/test/Fisher/Cli/ConfigAutoSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Config.Auto`, `Fisher.Config.Set (applyConfigPatchesAt)`, `Fisher.Config (loadConfigAt)`, `Fisher.LLM.Client (CallResult (..), callModel)`, `Fisher.LLM.Auth.Resolve (resolveRuntimeProvider, defaultRuntimeRequest, RuntimeRequest (..))`, `Fisher.LLM.Auth.Env (loadDotenvIntoSys)`, `Fisher.LLM.TwoStage (jsonSchemaResponseFormat)` (or build the 3-key `response_format` `PyVal` directly — check whether `jsonSchemaResponseFormat` is exported; if not, build the 3-key `obj [("type", str "json_schema"), ("json_schema", obj [("name", str "fisher_config_auto"), ("strict", PBool False), ("schema", autoConfigResponseSchema)])]` cleanly!).
- Produces (exported from `Fisher.Cli.ConfigAuto`):
  - `AutoOpts (..)`, `defaultAutoOpts`, `autoOptsParser :: Parser AutoOpts`, `parseAutoArgs :: [Text] -> Either Text AutoOpts`
  - `AutoEnv (..)`, `runConfigAuto :: AutoEnv -> AutoOpts -> IO Int`, `configAutoCli :: AutoOpts -> IO ()`

- [ ] **Step 1: Write failing tests in `fisher-cli/test/Fisher/Cli/ConfigAutoSpec.hs`**

Pin every CLI path and Review Focus items #4–#5:
1. `parseAutoArgs` / `autoOptsParser`: parses goal words, `--dry-run`, `--yes`, `--json`, `--model M`, `--provider P` in any order, rejects unknown flags.
2. `runConfigAuto` with scripted mock `Transport` (no live HTTP):
   - `--dry-run`: prints proposal diff, returns `0`, writes nothing to `config.yaml`.
   - `--yes`: atomically writes approved settings to `config.yaml`, returns `0`, persisted YAML decodes to exact expected values.
   - Interactive confirm `y` writes and returns `0`; confirm `n` writes nothing and returns `0`; non-interactive without `--yes`/`--dry-run` writes nothing and returns `0` with hint.
   - `--json` without `--yes` (even when `aeInteractive == pure True`!): NEVER calls `aeConfirm`, emits pure valid JSON with `"ok": true, "applied": false` to `aeOut`, returns `0` (Review Focus #4).
   - `--json --yes`: writes atomically and emits `"ok": true, "applied": true` (exit `0`).
   - Repair retry on malformed JSON -> succeeds on valid second reply.
   - Repair retry on rejected key (`OPENAI_API_KEY`) -> (a) succeeds if model fixes it on retry; (b) if rejection persists after retry, refuses to write ANYTHING (even under `--yes`!), returns `1`, and under `--json` emits `{"ok": false, "error": ..., "applied": false, "rejected": [...]}` (all-or-nothing Anti-Goal #2 + Review Focus #4).
   - Secret redaction check: inspects the captured HTTP request body sent to mock `Transport` and asserts zero occurrences of the test `api_key`, `.env` secret, or `custom_providers` `api_key` (Review Focus #5).
   - `AnthropicMessages` wire mode succeeds cleanly without `response_format` and persists approved changes.
   - No-op recommendation (empty effective changes, zero rejections) returns `0` without creating/modifying `config.yaml`.

- [ ] **Step 2: Run test to verify it fails**

Run: `stack test fisher-cli --ta '-m "ConfigAuto"'`
Expected: FAIL (`Could not find module 'Fisher.Cli.ConfigAuto'`).

- [ ] **Step 3: Implement `fisher-cli/src/Fisher/Cli/ConfigAuto.hs` and wire `Main.hs`**

1. Implement `ConfigAuto.hs` with `autoOptsParser` (using `optparse-applicative`: `switch (long "dry-run")`, `switch (long "yes" <> short 'y')`, `switch (long "json")`, `optional (strOption (long "model" <> short 'm'))`, `optional (strOption (long "provider" <> short 'p'))`, `many (strArgument (metavar "GOAL..."))`), `parseAutoArgs`, `AutoEnv`, `runConfigAuto` (exact 8-step state machine from spec §4.2), and `configAutoCli` (wired to live `SysIO`, `tlsTransport`, `findExecutable` prover detection, `activeProjectSummary`, `hIsTerminalDevice stdin`, and `y/N` confirmation).
2. Wire `ConfigAuto AutoOpts` under `command "config"` in `fisher-cli/app/Main.hs` and register `Fisher.Cli.ConfigAuto` / `Fisher.Cli.ConfigAutoSpec` in `fisher-cli/fisher-cli.cabal`.
3. Note on `sTools` / `Chat.buildBody`: remember `TwoStage` Phase 4's finding — on `ChatCompletions` with `sResponseFormat == Just _`, `Chat.buildBody` already omits `"tools"` and `"reasoning"`, so no `"tools": null` is sent! On `AnthropicMessages`/`CodexResponses`, `sTools = Nothing` is already omitted cleanly by `Anthropic.hs`/`Codex.hs`.

- [ ] **Step 4: Run `fisher-cli` tests**

Run: `stack test fisher-cli --ta '-m "ConfigAuto"'` and `stack test fisher-cli --ta '-m "Config"'`
Expected: PASS (0 failures, 0 new warnings).

- [ ] **Step 5: Commit**

```bash
git add fisher-cli/fisher-cli.cabal fisher-cli/app/Main.hs fisher-cli/src/Fisher/Cli/ConfigAuto.hs fisher-cli/test/Fisher/Cli/ConfigAutoSpec.hs
git commit -m "CLI: add fisher config auto model-driven configuration picker"
```

---

## Final Offline Regression Gate

After all 3 tasks pass individual reviews and the whole-branch final review (+ any fix wave):
1. `stack test fisher-core fisher-cli`
2. `zsh tools/test/typecheck-negative.sh` (must reject 10/10)
