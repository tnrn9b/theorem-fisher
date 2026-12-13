# Design: `fisher config auto` — Model-Driven Configuration Picker

**Date:** 2026-12-12  
**Branch / Worktree:** `config-auto` (forked from `main` at `42f3eb1`)  
**Scope:** Approach 1 — Safe, schema-validated persistent `config.yaml` recommendation command (`fisher config auto`).

---

## 1. Intent & Why

Across Phases 0–4, Fisher gained over a dozen high-leverage configuration knobs (`fisher.context`, `fisher.loop_hygiene`, `fisher.tools.deferred`, `fisher.spill_store`, `fisher.tool_calling`, `fisher.drift.enabled`, `fisher.drift.gate.enabled`, `fisher.drift.gate.tau`, `fisher.search.stall_rde`, `fisher.smt.*`, `compression.*`, `agent.max_turns`, etc.). New and returning users often know *what they are trying to do* (e.g., "local 8B Ollama model on a laptop", "long multi-lemma Lean proofs on Claude Opus", "tight token budget") without knowing which combination of YAML keys to toggle.

`fisher config auto [GOAL]` lets the user's configured model inspect a strictly redacted environment snapshot + optional goal description, propose a concrete set of safe `config.yaml` updates with per-key rationales, display a clear before -> after diff, and apply approved changes atomically.

---

## 2. Goals, Non-Goals, Anti-Goals & Constraints

### Goals
1. **Strictly redacted environment snapshot (`buildAutoSnapshot`):** Summarize only non-secret context for the model: active provider, resolved model, wire mode, named `custom_providers` (name + local-vs-remote classification, **never** API keys, auth tokens, or raw `.env` values), detected provers/active project, current values of the allow-listed keys in `config.yaml`, and the user's optional goal text.
2. **Typed, explicit allow-list (`ConfigAutoSpec` / `allowedKeys`):** Define a single authoritative table of safe `config.yaml` keys with their exact dotted path, JSON Schema type/enum/bounds, description, and default value. Generate both the prompt catalog and the strict JSON Schema directly from this table so they can never drift out of sync.
3. **Cross-provider compatibility + defense-in-depth validation:**
   - Send `sResponseFormat = Just (jsonSchema ...)` and `sTemperature = Just 0.0` on `ChatCompletions`, and clear JSON-only schema instructions in the prompt so `AnthropicMessages` and `CodexResponses` work identically.
   - Strip optional markdown fences / `<think>` blocks, parse JSON, validate top-level shape, AND independently validate every proposed `(key, value)` entry against the typed Haskell allow-list (bounds, finite numbers, enums, types).
   - **Strict all-or-nothing validation (settled builder-check call):** If *any* proposed entry fails validation (unknown key, credential key, wrong type, out-of-range value), feed the exact rejection reasons into the single repair retry. If rejected entries remain after the retry, refuse to apply *any* changes (even under `--yes`), report the rejected entries, and exit `1`—strictly preserving "no partial writes."
4. **Atomic batch apply (`applyConfigPatchesAt`):** Add a batch atomic config-writer in `fisher-core` (`Fisher.Config.Set`) that writes all approved key updates to `config.yaml` in a **single atomic write** (`atomicWriteFile`), preserving user key order, symlinks, and `0600`/existing file mode, and refusing non-mapping `config.yaml` files.
5. **Safe CLI UX:**
   - `fisher config auto [GOAL...] [--dry-run] [--yes] [--json] [--model M] [--provider P]`
   - Default interactive mode: prints summary + before -> after diff table with rationales, prompts `Apply these changes to <path>? [y/N]`, writes only on explicit `y`/`yes` (if stdin is not a terminal and neither `--yes` nor `--dry-run` is set, refuses to write and exits `0` with a hint to pass `--yes` or `--dry-run`).
   - `--dry-run`: prints proposal and exits `0` without writing.
   - `--yes`: applies without prompting (unless validation rejected entries, which exits `1` without writing).
   - `--json` (settled builder-check call): strictly machine-readable on `stdout` and **never prompts interactively**. Without `--yes`, behaves as dry-run (`"applied": false`, exit `0`); with `--yes`, applies and emits `"applied": true` (exit `0`). On fatal errors or unrecovered validation rejections under `--json`, emits `{"ok": false, "error": ..., "applied": false, "rejected": [...]}` to `stdout` and exits `1`.
   - No-op case (zero rejected entries AND all proposed values match current effective values): reports "Current configuration already matches the recommendation; nothing to change." (or JSON with `"changes": [], "applied": false`) and exits `0` without touching disk.

### Non-Goals
- No per-run `fisher search --auto-config` flag (may be layered later if desired).
- Never modifies `.env`, credentials, `api_key`, `base_url`, `custom_providers`, `mcp_servers`, `terminal.backend` / shell commands, or `model` / `provider` authentication.
- No automatic execution without user opt-in (`fisher config auto` is always explicitly invoked).

### Anti-Goals
- **Zero secret leakage:** Never include `.env` contents, `sApiKey`, `api_key` fields from `custom_providers` or `auxiliary.*`, or raw unredacted `config.yaml` dumps in the LLM prompt.
- **No partial writes:** Never write half of a recommendation if one entry fails validation or file I/O fails.
- **No silent unknown-key acceptance:** If the model hallucinates a key outside the allow-list (e.g., `terminal.backend`, `OPENAI_API_KEY`, or a misspelled key), reject or explicitly report it—never write unapproved keys to `config.yaml`.

---

## 3. Approaches Considered

1. **Approach 1 (Selected): `fisher config auto` — Schema-Validated Persistent Config Picker**
   - Dedicated subcommand under `fisher config`, backed by a pure allow-list + validator + atomic batch writer (`Fisher.Config.Auto` in `fisher-core` + `Fisher.Cli.ConfigAuto` in `fisher-cli`).
   - *Pros:* Solves configuration complexity across both `chat` and `search`, inspectable before/after diff, zero secret exposure, 100% offline-testable.
2. **Approach 2 (Rejected): `fisher search --auto-config` only**
   - Ephemeral per-file search strategy picker.
   - *Why rejected:* Leaves `fisher chat`, local-model setup, and persistent `config.yaml` tuning unaddressed.
3. **Approach 3 (Rejected): Unified persistent + per-run engine**
   - Both `fisher config auto` and `fisher search --auto-config`.
   - *Why rejected:* Larger initial scope and tape/replay coupling; can still be layered cleanly on top of Approach 1's pure allow-list core later.

---

## 4. Detailed Architecture & Module Specifications

### 4.1 Pure Allow-List, Snapshot & Validation Core (`fisher-core`: `Fisher.Config.Auto` + `Fisher.Config.Set`)

- **Modify `fisher-core/src/Fisher/Config/Set.hs`:**
  - Export `applyConfigPatchesAt :: FilePath -> [([Text], Value)] -> IO (Either Text FilePath)`
    - Refuses any key path whose dotted form targets `.env` (`setTarget (T.intercalate "." path) /= ToConfig path`) or is empty.
    - Reads existing user `config.yaml` (if present; refuses non-mapping `config.yaml` with the same clear error as `setConfigValueAt`), folds `setPath` across all patches in order, preserves `keyOrderOfFile`, follows symlinks (`canonicalizePath`), preserves existing file mode (or `secureFile` `0600` for new files), and writes **once** atomically via `atomicWriteFile ".config_.tmp"`.
    - Returns `Right cfgPath`.
    - *(Note: none of the allow-listed keys are in `configToEnv`, which only contains `terminal.*` keys.)*

- **New module `fisher-core/src/Fisher/Config/Auto.hs`** (pure; exposed in `fisher-core/fisher-core.cabal`):
  - **Authoritative Allow-List (`ConfigSpec` / `allowedConfigSpecs`):**
    16 safe, verified `config.yaml` keys (with explicit effective defaults — settled builder-check call):
    | Dotted Key | Type / Allowed Values | `csDefault` (Effective Default) | Purpose |
    | :--- | :--- | :--- | :--- |
    | `agent.max_turns` | `Int` (`10..500`) | `Just 90` | Max tool-calling turns per conversation |
    | `compression.enabled` | `Bool` | `Just true` | Enable automatic context compression |
    | `compression.threshold` | `Double` (`0.30..0.95`) | `Just 0.5` | Fraction of context window triggering compression |
    | `fisher.context` | Enum: `"compress" \| "clm" \| "rlm"` | `Just "compress"` | Context management strategy |
    | `fisher.loop_hygiene` | `Bool` | `Nothing` (`"chat: false, search: true"`) | Canonical repeat-call circuit breaker & leaked tool-JSON guard |
    | `fisher.tools.deferred` | `Bool` | `Just false` | Deferred tool discovery + cache-friendly `call_tool` proxy |
    | `fisher.spill_store` | `Bool` | `Nothing` (`"chat: false, search: true"`) | Strategy-independent oversized output spill store + persistent process logs |
    | `fisher.tool_calling` | Enum: `"monolithic" \| "two_stage"` | `Just "monolithic"` | Two-stage grammar-constrained tool calling for small/local models |
    | `fisher.drift.enabled` | `Bool` | `Just false` | Attach ATC role-drift summary to search reports |
    | `fisher.drift.gate.enabled` | `Bool` | `Just false` | Live message-boundary ATC drift gate |
    | `fisher.drift.gate.tau` | `Double` (`0.05..2.00`) | `Just 0.35` | ATC gate regeneration threshold |
    | `fisher.search.stall_rde` | `Double` (`0.05..2.00`) | `Nothing` (`"unset (disabled)"`) | Live worker RDE stall threshold for Tier-0 -> Tier-1 escalation |
    | `fisher.smt.enabled` | `Bool` | `Just true` | Enable SMT solver tools (`z3`/`cvc5`) |
    | `fisher.smt.solver` | Enum: `"auto" \| "z3" \| "cvc5"` | `Just "auto"` | Preferred SMT solver |
    | `fisher.learn.enabled` | `Bool` | `Just true` | Enable learned search policy from `runs.db` |
    | `fisher.lessons.enabled` | `Bool` | `Just true` | Enable lesson mining and prompt injection |

  - **Types:**
    - `data AllowedKind = AkBool | AkInt !Integer !Integer | AkDouble !Double !Double | AkEnum ![Text]`
    - `data ConfigSpec = ConfigSpec { csKey :: !Text, csPath :: ![Text], csKind :: !AllowedKind, csDefault :: !(Maybe Value), csDefaultNote :: !Text, csDescription :: !Text }`
    - `data CustomProviderInfo = CustomProviderInfo { cpiName :: !Text, cpiIsLocal :: !Bool }` (derived from `base_url` host: `localhost`/`127.0.0.1`/`::1`/`0.0.0.0` -> `True`, else `False`; raw URL/key never sent!)
    - `data AutoSnapshot = AutoSnapshot { asProvider :: !Text, asModel :: !Text, asApiMode :: !Text, asIsLocalEndpoint :: !Bool, asCustomProviders :: ![CustomProviderInfo], asProvers :: ![Text], asActiveProject :: !(Maybe Text), asCurrentValues :: ![(Text, Maybe Value)], asGoal :: !(Maybe Text) }`
    - `data ProposedChange = ProposedChange { pcKey :: !Text, pcPath :: ![Text], pcOld :: !(Maybe Value), pcDefaultNote :: !Text, pcNew :: !Value, pcReason :: !Text }`
    - `data AutoProposal = AutoProposal { apSummary :: !Text, apChanges :: ![ProposedChange], apRejected :: ![(Text, Text)] }`

  - **Pure Functions:**
    - `allowedConfigSpecs :: [ConfigSpec]`
    - `autoConfigResponseSchema :: PyVal` (JSON Schema `{"type":"object","properties":{"summary":{"type":"string","minLength":1},"changes":{"type":"array","items":{"type":"object","properties":{"key":{"type":"string","enum":[...]},"value":{},"reason":{"type":"string","minLength":1}},"required":["key","value","reason"],"additionalProperties":false}}},"required":["summary","changes"],"additionalProperties":false}`)
    - `buildAutoSnapshot :: Text -> Text -> Text -> Text -> [Text] -> Maybe Text -> Value -> Maybe Text -> AutoSnapshot` (computes `asIsLocalEndpoint` from `base_url` without storing raw `base_url` credentials/query strings; extracts `asCustomProviders` safely from `cfg`; reads ONLY `allowedConfigSpecs` paths from merged `cfg` so zero secret keys can ever enter `AutoSnapshot`!)
    - `buildAutoPrompt :: AutoSnapshot -> (Text, Text)` -> `(systemPrompt, userPrompt)` containing the allow-list table (keys, types/bounds, defaults, descriptions), concise tuning guidance, and the redacted snapshot JSON (showing explicit configured value or `default: <csDefaultNote>` for each key).
    - `parseAndValidateProposal :: Value -> Text -> Either Text AutoProposal`:
      - Strips optional `<think>...</think>` blocks and markdown code fences (```` ```json ... ``` ````).
      - Parses JSON (`loads`) and validates top-level structure (`"summary"` non-empty string, `"changes"` array of objects with `"key"`, `"value"`, `"reason"`). If malformed or missing required top-level fields, returns `Left err`.
      - For each item: validates `key` against `allowedConfigSpecs`, validates `value` against `csKind` (exact type, finite number, within `[lo, hi]` or in `enum`), and checks duplicate keys (last valid wins after checking all items, or any invalid entry is appended to `apRejected`).
      - Computes `effectiveOld = getPath (csPath spec) cfg <|> csDefault spec` and filters out no-op changes where `effectiveOld == Just newVal` (note: split-default keys `fisher.loop_hygiene` and `fisher.spill_store` plus unset-by-default `fisher.search.stall_rde` have `csDefault = Nothing`, so explicitly proposing `true`/`false`/threshold for them is never dropped as a no-op unless already explicitly set to the same value in `config.yaml`).
      - Any unknown key (e.g., `OPENAI_API_KEY`, `terminal.backend`) or out-of-bounds/wrong-type value is recorded in `apRejected` and NEVER included in `apChanges`.
    - `renderProposalLines :: AutoProposal -> [Text]` (clean human-readable summary, before -> after diff table rendering `pcOld` or `(default: <pcDefaultNote>)` with reasons, and any rejected entries).
    - `proposalToJson :: Bool -> AutoProposal -> Value` (for `--json` success output: `{"ok": true, "summary": ..., "changes": [...], "rejected": [...], "applied": bool}`).
    - `errorToJson :: Text -> [(Text, Text)] -> Value` (for `--json` error/rejection output: `{"ok": false, "error": ..., "applied": false, "rejected": [...]}`).

### 4.2 CLI Integration (`fisher-cli`: `Fisher.Cli.ConfigAuto` + `Main.hs`)

- **New module `fisher-cli/src/Fisher/Cli/ConfigAuto.hs`** (exposed in `fisher-cli/fisher-cli.cabal`):
  - `data AutoOpts = AutoOpts { aoGoal :: Maybe Text, aoDryRun :: Bool, aoYes :: Bool, aoJson :: Bool, aoModel :: Maybe Text, aoProvider :: Maybe Text }`
  - `data AutoEnv = AutoEnv { aeSys :: Sys, aeRuntime :: Runtime, aeTransport :: IO Transport, aeHome :: FilePath, aeProvers :: IO [Text], aeProject :: IO (Maybe Text), aeInteractive :: IO Bool, aeConfirm :: Text -> IO Bool, aeOut :: Text -> IO (), aeErr :: Text -> IO () }` (clean dependency injection so `ConfigAutoSpec` tests every interactive/non-interactive/dry-run/yes/json/error/retry flow 100% offline with zero live HTTP!).
  - `parseAutoArgs :: [Text] -> Either Text AutoOpts`
  - `runConfigAuto :: AutoEnv -> AutoOpts -> IO Int`:
    1. Load `.env` into `Sys` and resolve runtime provider via `resolveRuntimeProvider` (same path as `LlmCheck.hs`).
    2. Load merged `config.yaml` via `loadConfigAt (aeHome env)`.
    3. Build redacted `AutoSnapshot` (`buildAutoSnapshot`) using provider/model/apiMode/baseUrl/provers/activeProject/mergedConfig/aoGoal.
    4. Build `(sysPrompt, userPrompt) = buildAutoPrompt snap`.
    5. Construct `Settings` with `sMaxTokens = Just 1024`, `sSessionId = "fisher-config-auto"`, `sTemperature = Just 0.0`, and when `mode == ChatCompletions`, `sResponseFormat = Just (jsonSchemaFormat "fisher_config_auto" autoConfigResponseSchema)` (with `"strict": false` since `value` is polymorphic across bool/int/number/string, while Haskell `parseAndValidateProposal` enforces exact per-key typing!).
    6. Call `callModel`; on JSON/parse error (`Left err`) OR any rejected entries (`not (null (apRejected prop))`), perform **at most 1** repair retry supplying the exact parse error or rejection list.
    7. If still invalid (`Left err`) or `not (null (apRejected prop))` after retry:
       - Refuse to apply any changes (never partially write, even under `--yes`).
       - If `aoJson opts`: print `errorToJson msg rejected` to `aeOut` and return `1`.
       - Else: print the error and rejected entries to `aeErr` and return `1`.
    8. Decide apply (only reached when `apRejected == []`):
       - If `null (apChanges prop)`:
         - If `aoJson opts`: print `proposalToJson False prop` to `aeOut` and return `0`.
         - Else: print summary + `"Current configuration already matches the recommendation; nothing to change."` to `aeOut` and return `0`.
       - If `aoDryRun opts` OR (`aoJson opts` && `not (aoYes opts)`):
         - Print `proposalToJson False prop` (if `--json`) or `renderProposalLines prop` (otherwise) without writing, return `0`.
       - If `aoYes opts`:
         - Apply atomically via `applyConfigPatchesAt (aeHome env) [(pcPath c, pcNew c) | c <- apChanges prop]`.
         - On `Left writeErr`: emit `errorToJson writeErr []` (if `--json`) or `aeErr writeErr`, return `1`.
         - On `Right path`: emit `proposalToJson True prop` (if `--json`) or `renderProposalLines prop` + `"✓ Applied N setting(s) to " <> path`, return `0`.
       - Else (human mode, neither `--yes` nor `--dry-run`):
         - Print `renderProposalLines prop`.
         - Check `aeInteractive env`:
           - If `False`: print hint (`"Non-interactive mode: no changes written. Re-run with --yes to apply or --dry-run to preview."`) to `aeOut`, return `0`.
           - If `True`: call `aeConfirm env ("Apply these changes to " <> T.pack (configPathIn (aeHome env)) <> "? [y/N] ")`; if confirmed, apply via `applyConfigPatchesAt` and print confirmation (or error + return `1`); else print `"Cancelled; no changes written."` and return `0`.
  - `configAutoCli :: [String] -> IO ()` wired to live `SysIO`, `tlsTransport`, `detectProvers` (checking `findExecutable` for `lean`/`lake`, `coqc`/`rocq`, `isabelle`), `activeProjectSummary`, `hIsTerminalDevice stdin`, and `prompter`.

- **Modify `fisher-cli/app/Main.hs`:**
  - Add `ConfigAuto [String]` to `data Command`.
  - Under `command "config"` subparser, add:
    ```haskell
    <> command "auto"
         (info (ConfigAuto <$> many (strArgument (metavar "ARGS...")))
               (progDesc "Let the model recommend safe config.yaml settings for your setup" <> forwardOptions <> noIntersperse))
    ```
  - Dispatch `ConfigAuto args -> configAutoCli args`.

---

## 5. Verification Plan (100% Offline)

1. **`fisher-core` (`ConfigAutoSpec` + `ConfigSetSpec`):**
   - `applyConfigPatchesAt`: atomically writes multiple nested paths, preserves existing keys & order & `0600` mode, refuses `.env`/credential keys (`OPENAI_API_KEY`, `custom_token`), refuses non-mapping `config.yaml`.
   - `buildAutoSnapshot`: redacts API keys/secrets (even when `custom_providers` and `auxiliary.*` contain secret `api_key` values!), classifies local vs remote `base_url`, includes only allow-listed keys.
   - `parseAndValidateProposal`: accepts valid JSON (raw, markdown-fenced, with `<think>` prefix), enforces type/bounds/enum for all 16 keys, quarantines unknown keys (`OPENAI_API_KEY`, `terminal.backend`, `bogus.key`) and out-of-range values into `apRejected`, filters out no-ops where new == old, and rejects malformed JSON.
2. **`fisher-cli` (`ConfigAutoSpec`):**
   - `parseAutoArgs`: goal words, `--dry-run`, `--yes`, `--json`, `--model`, `--provider`, unknown flags.
   - `runConfigAuto` with scripted mock `Transport`:
     - `--dry-run`: verifies zero disk writes and clean diff output.
     - `--yes`: verifies atomic write to `config.yaml` and exact persisted YAML values.
     - Interactive confirm `y` vs `n`, and non-interactive default (no `--yes`) refuses write cleanly.
     - `--json`: verifies structured JSON payload (`summary`, `changes`, `rejected`, `applied`).
     - Malformed first response triggers 1 repair retry and succeeds on valid second response.
     - Prompt redaction check: verifies the outgoing HTTP request body sent to mock `Transport` never contains the configured `api_key` or `.env` secrets!
     - `AnthropicMessages` wire mode works cleanly without `response_format`.
3. **Full Offline Regression Gate:** `fisher-core`, `fisher-cli`, and negative typecheck check.

---

## 6. Left to the Builder

- Exact prose wording of the system/user prompts in `buildAutoPrompt` and the CLI diff table column alignment.
- Whether `fisher-cli/src/Fisher/Cli/Subcommands.hs` or `ConfigAuto.hs` directly exports `configAutoCli`.
- Exact helper decomposition for `<think>` / code-fence stripping in `Fisher.Config.Auto`.
