# Literate Proof Reader & Agent-Steered Canvas Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Build a zero-chrome, two-slider (`Granularity` × `Prosaicness`) literate proof reader and agent-steering workspace (`/read`) over Lean 4, backed by a reusable declaration-anchored IR, hash-locked sidecar prose cache, replayable verification (`lake env lean` / `comparator --paranoid`), staged-diff agent edits, and an opt-in Approach 2 Lean 4 macro scaffold.

**Architecture:** `Fisher.Search.Literate` builds a declaration-anchored `LiterateDoc` over `ForensicsGraph`, merging in-source doc-specs (and `FisherLiterate.lean` macros) with a SHA-256 hash-locked sidecar cache. `Fisher.Search.LiterateRun` executes replayable top-to-bottom verification, safe argv-tokenized paranoid checkers, batched headless LLM synthesis/Q&A, and staged-copy diffing/atomic apply. `Fisher.Cli.Literate` exposes `fisher literate`, `Fisher.UI.Api.Literate` exposes `/api/literate/*` integrated with `TaskStore` and `KnowledgeStore`, and `ui/src/views/Reader.tsx` renders a serene single-column reading canvas with Cmd/Ctrl-click floating agent popovers.

**Tech Stack:** Haskell (`GHC2021`, `fisher-search`, `fisher-ui`, `fisher-cli`, `hspec`, `wai-extra`), Lean 4 (zero-dependency `FisherLiterate.lean` macro template), TypeScript + React 18 + Vite (`ui/`).

**Spec:** `docs/superpowers/specs/2026-12-15-literate-proof-reader-design.md`

## Global Constraints

- Zero-friction on existing Lean 4 repos: open any `.lean` file, Lake directory, or drag-and-drop upload without requiring `lakefile.toml` edits or external Lean packages.
- Offline graceful degradation: without an LLM configured, `/read` and `fisher literate inspect` render docstrings, signatures, and raw Lean cleanly with zero errors.
- No out-of-order proof REPL state: verification is always whole-file top-to-bottom; agent change requests edit a staged copy under `$FISHER_HOME/literate/staged/<changeId>/` and require explicit Apply after verifying base-file SHA-256.
- Honest verification labeling: static trust-cone checks (`TierStatic`) or `lake env lean` (`TierKernel`) MUST NOT report `StatusParanoidClean` / `TierParanoid`.
- Security: all `/api/literate/*` routes run behind Fisher's existing `guardRequest` (`127.0.0.1` cookie + `Host` + `Origin`); external checkers run via direct `readProcessWithExitCode` argv (never `/bin/sh`); `init-macros` writes only into an existing directory containing `.lean` or `lakefile.*` and refuses to overwrite an existing `FisherLiterate.lean`.
- Anti-slop UI: `/read` has a single centered reading column (`max-width: 72ch`), no permanent right sidebar, no tab strip, no always-open graph dock, no colored topic rails, no dotted glossary underlines, and no new heavy frontend dependencies.
- Never commit `stack.yaml.lock`.

## Review Focus

- **Unbalanced quotes or shell metacharacters in `fisher.literate.paranoidCommand`:** `tokenizeArgv` must reject unclosed quotes with a clear `Left` error and pass shell characters (`;`, `&&`, `$()`) literally as argv tokens without invoking a shell (pinned in Task 2).
- **Base file modified on disk while a staged change awaits Apply:** `applyStagedFile` and `POST /api/literate/apply` must detect the SHA-256 mismatch and return an error / `409 Conflict` instead of overwriting concurrent edits (pinned in Tasks 2 & 4).
- **Declaration edited after sidecar prose was synthesized:** changing even one character in a Lean theorem body or statement must flip `lbProseSource` from `ProseSidecarFresh` to `ProseSidecarStale` while keeping the prior prose readable (pinned in Task 1).
- **Missing paranoid checker binary (`comparator` / `lean4checker`) when `TierParanoid` is requested:** `verifyLiterateFile` must report clearly that no paranoid checker is installed/configured and MUST NOT silently return `StatusParanoidClean` (pinned in Task 2).
- **Invalid disk-write targets (`upload:...` on `change`, non-Lean dir or existing `FisherLiterate.lean` on `init-macros`):** must fail cleanly with `400`/`409` without creating or clobbering files (pinned in Tasks 1 & 4).

---

## File Structure

- **Create:** `fisher-search/src/Fisher/Search/Literate.hs` — `LiterateDoc` IR, doc-spec & macro parser, hash-locked sidecar store, two-axis terminal/text projection, `FisherLiterate.lean` scaffold & authoring guide.
- **Create:** `fisher-search/test/Fisher/Search/LiterateSpec.hs` — unit tests for doc-spec parsing, macro recognition, staleness hash invalidation, two-axis projection, and `scaffoldLiterateMacros` guards.
- **Create:** `fisher-search/src/Fisher/Search/LiterateRun.hs` — argv tokenizer, template expander, Lean diagnostic parser, top-to-bottom verifier (`TierStatic`/`TierKernel`/`TierParanoid`), unified diff, atomic base-SHA-guarded apply, headless LLM prompt builders/parsers.
- **Create:** `fisher-search/test/Fisher/Search/LiterateRunSpec.hs` — unit tests for argv safety, diagnostic line mapping, missing-paranoid honesty, base-SHA apply guard, and batch synthesis JSON parsing.
- **Create:** `fisher-cli/src/Fisher/Cli/Literate.hs` — `fisher literate` CLI (`inspect`, `synthesize`, `verify`, `init-macros`, `guide`).
- **Create:** `fisher-cli/test/Fisher/Cli/LiterateSpec.hs` — CLI argument parser and offline inspection/guide tests.
- **Modify:** `fisher-cli/app/Main.hs` — register `literate` subcommand.
- **Modify:** `fisher-ui/src/Fisher/UI/Api/Settings.hs` — expose `literateParanoidCommand` (`fisher.literate.paranoidCommand`).
- **Create:** `fisher-ui/src/Fisher/UI/Api/Literate.hs` — `LiterateEnv`, staged-change background runner synced to `TaskStore`, and all 9 `/api/literate/*` endpoints including provenance-locked `save-claim`.
- **Create:** `fisher-ui/test/Fisher/UI/LiterateSpec.hs` — WAI integration tests for `/api/literate/*`, upload guards, `409` stale-apply conflict, `save-claim` provenance, and `init-macros` safety.
- **Modify:** `fisher-ui/src/Fisher/UI/Server.hs` — bracket `newLiterateEnv` / `stopLiterateRuns` and mount `literateApi`.
- **Create:** `ui/src/views/Reader.tsx` and `ui/src/views/reader.module.css` — serene `/read` single-column canvas with Granularity/Prosaicness sliders, 3px left margin status bars, Cmd/Ctrl-click floating popover, inline staged-diff Apply/Discard, and Approach 2 modal.
- **Modify:** `ui/src/App.tsx`, `ui/src/api.ts`, `ui/src/views/Settings.tsx` — add `/read` route & nav link, add `literateParanoidCommand` setting input, rebuild `ui/dist`.

---

### Task 1: Core Literate IR, Doc-Spec Parser, Hash-Locked Sidecar & Macro Scaffold

**Files:**
- Create: `fisher-search/src/Fisher/Search/Literate.hs`
- Test: `fisher-search/test/Fisher/Search/LiterateSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Search.Forensics` (`analyzePath`, `analyzeFiles`, `computeTrustCone`, `ForensicsGraph (..)`, `ForensicsNode (..)`, `TrustCone (..)`, `FileFlag (..)`, `flagText`), `Fisher.Sha256` (`sha256Hex`), `Fisher.Search.Index` (`kindText`).
- Produces (`Fisher.Search.Literate`):
  - Types (all with `ToJSON`, `Eq`, `Show`; `SidecarEntry`/`SidecarFile`/`BlockStatus`/`VerificationTier`/`ProseSource`/`BlockRole` also `FromJSON`):
    - `BlockStatus` (`StatusParanoidClean | StatusChecked | StatusAgentWorking | StatusFlagged | StatusUnproved`)
    - `VerificationTier` (`TierStatic | TierKernel | TierParanoid`)
    - `ProseSource` (`ProseInSource | ProseSidecarFresh | ProseSidecarStale | ProseFallback`)
    - `BlockRole` (`RoleHeadline | RoleDetail`)
    - `StagedChange (..)`
    - `LiterateBlock (..)`
    - `LiterateDoc (..)`
    - `ParsedDocSpec (..)` (`pdsAbstract`, `pdsEnglish`, `pdsSpec`, `pdsProof`, `pdsReqs`, `pdsHeadline`, `pdsPlainBody`)
    - `SidecarEntry (..)`, `SidecarFile (..)`
  - Functions:
    - `parseDocSpec :: Text -> ParsedDocSpec`
    - `buildLiterateDoc :: FilePath -> FilePath -> Maybe FilePath -> IO (Either Text LiterateDoc)` (args: `fisherHome`, `rootPath`, `maybeActiveFile`)
    - `buildLiterateDocFromFiles :: FilePath -> Text -> [(FilePath, Text)] -> Maybe FilePath -> IO (Either Text LiterateDoc)` (for `upload:...` handles)
    - `sidecarPathFor :: FilePath -> FilePath -> Bool -> FilePath` (`fisherHome`, `canonicalFile`, `inRepo`)
    - `loadSidecar :: FilePath -> IO (Maybe SidecarFile)`
    - `saveSidecar :: FilePath -> SidecarFile -> IO ()`
    - `applySidecar :: SidecarFile -> LiterateDoc -> LiterateDoc`
    - `projectLiterateText :: Int -> Int -> LiterateDoc -> Text` (`granularity 0..2`, `prosaicness 0..2`)
    - `fisherLiterateMacroSource :: Text`
    - `literateAuthoringGuide :: Text`
    - `scaffoldLiterateMacros :: FilePath -> IO (Either Text FilePath)`

- [ ] **Step 1: Write the failing tests in `fisher-search/test/Fisher/Search/LiterateSpec.hs`**

Write `spec :: Spec` covering:
1. `parseDocSpec` extracts `@english:`, `@spec:`, `@req:` (multiple comma/space-separated IDs), `@proof:`, `@abstract:`, and `@headline` from `/-- ... -/` comments, and falls back to `pdsPlainBody` when no `@` markers exist.
2. `buildLiterateDoc` on a temp Lake directory with two `.lean` files (one with `/-! ... -/` abstract, `/-- @english: ... @spec: ... @req: FIPS-1 -/`, a clean theorem, a `private lemma`, and a `sorry` theorem; plus a second file using `literate_spec`):
   - `ldProjectFiles` lists both `.lean` files; `ldActiveFile` selects the requested file.
   - Clean theorem gets `RoleHeadline`, `StatusChecked`, `TierStatic`, `ProseInSource`, `lbRequirementIds == ["FIPS-1"]`.
   - `private lemma` gets `RoleDetail`; `sorry` theorem gets `StatusUnproved`.
   - `literate_spec` declaration sets `ldHasMacroSupport == True` and `ProseInSource`.
3. **Review Focus (staleness):** Save a `SidecarFile` with matching `lbContentHash` → `applySidecar` sets `ProseSidecarFresh`; mutate one character in the Lean file and rebuild → `lbProseSource` becomes `ProseSidecarStale` while keeping the prior English text readable.
4. `projectLiterateText` at `(0, 0)` shows only `ldAbstract`; at `(1, 0)` includes headline theorems and omits `RoleDetail` private lemmas; at `(2, 2)` includes raw Lean for both headline and detail blocks.
5. **Review Focus (`init-macros` safety):** `scaffoldLiterateMacros` refuses an empty directory with no `.lean`/`lakefile.*` (`Left`), succeeds once in a directory with a `.lean` file creating `FisherLiterate.lean` containing `macro_rules`, and refuses a second call when `FisherLiterate.lean` already exists (`Left`).

- [ ] **Step 2: Run test to verify it fails**

Run: `cd /Users/thomas.reynolds/dev/theorem-fisher && stack test fisher-search --test-arguments="--match Literate"`
Expected: FAIL because `Fisher.Search.Literate` does not exist yet.

- [ ] **Step 3: Implement `fisher-search/src/Fisher/Search/Literate.hs`**

- Build `LiterateDoc` by calling `analyzePath` (or `analyzeFiles` for uploads), sorting files deterministically, choosing `activeFile` (requested relative/canonical file or first `.lean` file), extracting preceding `/-- ... -/` or `/-! ... -/` comments above each `ForensicsNode` using `fnStartLine`/`fnEndLine`, hashing exact source lines with `sha256Hex`, and computing `TrustCone` via `computeTrustCone` for `lbTrustSummary` and status derivation (`FlagSorry`/`FlagAxiom` → `StatusUnproved`; `FlagUnsafe`/`FlagNativeDecide`/`FlagAliasDef` → `StatusFlagged`; else `StatusChecked`).
- Recognize `literate_spec` / `import FisherLiterate` in source files so Approach 2 macros parse cleanly as `ProseInSource` + `RoleHeadline`.
- Implement `applySidecar` with exact precedence: `ProseInSource` > `ProseSidecarFresh` (hash match) > `ProseSidecarStale` (hash mismatch) > `ProseFallback`.
- Provide zero-dependency Lean 4 `fisherLiterateMacroSource` defining `literate_spec` syntax elaborating to doc-commented declarations, plus the 4-step `literateAuthoringGuide` (English requirements → iterative verification & anti-cheating audit → readable spec combinators/macros in code → inspect & steer in `/read`).
- Enforce in `scaffoldLiterateMacros` that target dir exists, contains at least one `.lean` file or `lakefile.toml`/`lakefile.lean`, and does not already contain `FisherLiterate.lean`.

- [ ] **Step 4: Run test to verify it passes**

Run: `cd /Users/thomas.reynolds/dev/theorem-fisher && stack test fisher-search --test-arguments="--match Literate"`
Expected: PASS (all examples, 0 failures, 0 warnings).

- [ ] **Step 5: Commit**

```bash
cd /Users/thomas.reynolds/dev/theorem-fisher && rm -f stack.yaml.lock && git add fisher-search/src/Fisher/Search/Literate.hs fisher-search/test/Fisher/Search/LiterateSpec.hs && git commit -m "feat(literate): add declaration-anchored LiterateDoc IR, sidecar cache, and macro scaffold"
```

---

### Task 2: Replayable Verification Runner, Argv Tokenizer & Headless Synthesis/Ask/Stage Engine

**Files:**
- Create: `fisher-search/src/Fisher/Search/LiterateRun.hs`
- Test: `fisher-search/test/Fisher/Search/LiterateRunSpec.hs`

**Interfaces:**
- Consumes: `Fisher.Search.Literate` (`LiterateDoc (..)`, `LiterateBlock (..)`, `BlockStatus (..)`, `VerificationTier (..)`, `SidecarEntry (..)`, `SidecarFile (..)`, `applySidecar`, `saveSidecar`), `Fisher.Search.Headless` (`headlessArgv`), `Fisher.Sha256` (`sha256Hex`).
- Produces (`Fisher.Search.LiterateRun`):
  - `DiagEntry (..)` (`deFile`, `deLine`, `deCol`, `deSeverity`, `deMessage`)
  - `VerifyResult (..)` (`vrTier`, `vrCheckerCommand`, `vrPassed`, `vrDiagnostics`, `vrRawOutput`, `vrDoc`)
  - `tokenizeArgv :: Text -> Either Text [String]`
  - `expandTemplate :: FilePath -> FilePath -> Text -> [String] -> [String]` (`root`, `file`, `moduleName`, `tokens`)
  - `parseLeanDiagnostics :: Text -> [DiagEntry]`
  - `verifyLiterateFile :: Maybe Text -> VerificationTier -> LiterateDoc -> IO (Either Text VerifyResult)` (`maybeParanoidCmd`, `tier`, `doc`)
  - `computeUnifiedDiff :: FilePath -> Text -> Text -> Text` (`relPath`, `oldText`, `newText`)
  - `applyStagedFile :: FilePath -> Text -> Text -> IO (Either Text ())` (`targetPath`, `expectedBaseSha`, `newContent`)
  - `buildAskPrompt :: LiterateBlock -> Text -> Text`
  - `buildBatchSynthesisPrompt :: FilePath -> [LiterateBlock] -> Text`
  - `parseSynthesisResponse :: Text -> Either Text (Maybe Text, Map Text (Text, Text, Maybe Text))` (abstract + per-block `(english, spec, proofSummary)`)
  - `runHeadlessPrompt :: FilePath -> FilePath -> Text -> IO (Either Text Text)` (`fisherHome`, `workDir`, `prompt` — invokes configured headless backend via `readProcessWithExitCode`)

- [ ] **Step 1: Write the failing tests in `fisher-search/test/Fisher/Search/LiterateRunSpec.hs`**

Write `spec :: Spec` covering:
1. **Review Focus (argv safety):** `tokenizeArgv` handles single/double quotes cleanly (`comparator --paranoid "my file.lean"` → `Right ["comparator","--paranoid","my file.lean"]`), rejects unclosed quotes (`Left`), and keeps shell metacharacters (`comparator --paranoid; rm -rf /`) as literal argv tokens.
2. `expandTemplate` substitutes `{file}`, `{module}`, and `{root}` inside tokens without re-splitting expanded paths containing spaces.
3. `parseLeanDiagnostics` extracts `file:line:col: error: ...` and `warning:` lines into `DiagEntry` values.
4. **Review Focus (honest paranoid checker):** `verifyLiterateFile (Just "nonexistent-paranoid-checker-xyz {file}") TierParanoid doc` returns `Left` mentioning the missing binary and NEVER produces `StatusParanoidClean`; with a real passing script (`Just "true {file}"`), upgrades clean blocks to `StatusParanoidClean` (`TierParanoid`) while leaving `sorry` blocks `StatusUnproved`.
5. **Review Focus (base-SHA drift guard):** `applyStagedFile` succeeds and writes atomically when file SHA-256 matches `expectedBaseSha`; mutating the file on disk first causes `applyStagedFile` to return `Left` containing `"modified"` and leave disk contents untouched.
6. `computeUnifiedDiff` emits `---`/`+++` hunk headers and `-`/`+` changed lines; `parseSynthesisResponse` extracts JSON even when wrapped in markdown code fences.

- [ ] **Step 2: Run test to verify it fails**

Run: `cd /Users/thomas.reynolds/dev/theorem-fisher && stack test fisher-search --test-arguments="--match LiterateRun"`
Expected: FAIL because `Fisher.Search.LiterateRun` does not exist yet.

- [ ] **Step 3: Implement `fisher-search/src/Fisher/Search/LiterateRun.hs`**

- Implement quote-aware `tokenizeArgv` (handling `'...'`, `"..."`, and `\` escapes; returning `Left "Unclosed quote in paranoidCommand"` on unterminated quotes).
- Implement `verifyLiterateFile`:
  - `TierStatic`: returns `Right` immediately from `LiterateDoc` static forensics (`vrPassed` = no `StatusUnproved` and no critical file flags).
  - `TierKernel`: finds `lake` (when `lakefile.toml`/`lakefile.lean` exists in `ldRoot`) or `lean` via `findExecutable`; runs `readProcessWithExitCode` with direct argv; maps `DiagEntry` lines to overlapping `LiterateBlock`s (`lbStartLine..lbEndLine`).
  - `TierParanoid`: resolves `maybeParanoidCmd` (else auto-detects `comparator` then `lean4checker` via `findExecutable`); if absent, returns `Left "No paranoid checker configured or found on PATH (install comparator/lean4checker or set fisher.literate.paranoidCommand)"`. Never falls back silently to `TierParanoid` pass.
- Implement `applyStagedFile` reading current bytes, verifying `sha256Hex == expectedBaseSha`, writing to sibling `.fisher-apply.tmp`, and atomically renaming.
- Implement `runHeadlessPrompt` resolving configured backend (`fisher.workflow.backend` / `fisher.agent.model` via `loadConfigAt`), building argv via `headlessArgv`, running with `readProcessWithExitCode`, and extracting final assistant text from `stream-json` / plain output.

- [ ] **Step 4: Run test to verify it passes**

Run: `cd /Users/thomas.reynolds/dev/theorem-fisher && stack test fisher-search --test-arguments="--match LiterateRun"`
Expected: PASS (all examples, 0 failures, 0 warnings).

- [ ] **Step 5: Commit**

```bash
cd /Users/thomas.reynolds/dev/theorem-fisher && rm -f stack.yaml.lock && git add fisher-search/src/Fisher/Search/LiterateRun.hs fisher-search/test/Fisher/Search/LiterateRunSpec.hs && git commit -m "feat(literate): add replayable verification runner, argv parser, and staged-apply helpers"
```

---

### Task 3: CLI Subcommand `fisher literate` & `paranoidCommand` Setting

**Files:**
- Create: `fisher-cli/src/Fisher/Cli/Literate.hs`
- Create: `fisher-cli/test/Fisher/Cli/LiterateSpec.hs`
- Modify: `fisher-cli/app/Main.hs` (register `literate` command alongside `forensics`/`claims`/`tasks`)
- Modify: `fisher-ui/src/Fisher/UI/Api/Settings.hs` (read & persist `literateParanoidCommand` ↔ `fisher.literate.paranoidCommand`)

**Interfaces:**
- Consumes: `Fisher.Search.Literate` (`buildLiterateDoc`, `projectLiterateText`, `scaffoldLiterateMacros`, `literateAuthoringGuide`, `sidecarPathFor`, `saveSidecar`), `Fisher.Search.LiterateRun` (`verifyLiterateFile`, `buildBatchSynthesisPrompt`, `parseSynthesisResponse`, `runHeadlessPrompt`).
- Produces:
  - `Fisher.Cli.Literate`: `LiterateOpts (..)`, `LiterateCmd (..)`, `literateOptsParser :: Parser LiterateOpts`, `literateMain :: LiterateOpts -> IO ()`.
  - `Settings` JSON key: `literateParanoidCommand :: Text` (mapped to `fisher.literate.paranoidCommand` in `config.yaml`).

- [ ] **Step 1: Write the failing tests in `fisher-cli/test/Fisher/Cli/LiterateSpec.hs`**

Write `spec :: Spec` covering:
1. `literateOptsParser` parses all 5 subcommands cleanly:
   - `inspect Foo.lean --granularity 1 --prosaicness 0 --json`
   - `synthesize Foo.lean --stale-only --in-repo`
   - `verify Foo.lean --paranoid`
   - `init-macros ./my-project`
   - `guide`
2. Offline `buildLiterateDoc` + `projectLiterateText` smoke test produces readable output with zero network/LLM dependency.

- [ ] **Step 2: Run test to verify it fails**

Run: `cd /Users/thomas.reynolds/dev/theorem-fisher && stack test fisher-cli --test-arguments="--match Literate"`
Expected: FAIL because `Fisher.Cli.Literate` does not exist yet.

- [ ] **Step 3: Implement `Fisher.Cli.Literate`, wire `Main.hs`, and expose `literateParanoidCommand` in `Settings.hs`**

- In `Fisher.Cli.Literate`, wire `inspect` (JSON or `projectLiterateText`), `synthesize` (batched headless call writing hash-locked sidecar), `verify` (reads `fisher.literate.paranoidCommand` from config when `--paranoid` is passed), `init-macros` (calls `scaffoldLiterateMacros` and prints usage instructions), and `guide` (prints `literateAuthoringGuide`).
- Register `command "literate"` in `fisher-cli/app/Main.hs`.
- In `fisher-ui/src/Fisher/UI/Api/Settings.hs`, include `"literateParanoidCommand"` in `settingsView` (read from `["fisher", "literate", "paranoidCommand"]`) and persist it in `POST /api/settings` via `setConfigValueAt` when provided.

- [ ] **Step 4: Run tests to verify they pass**

Run: `cd /Users/thomas.reynolds/dev/theorem-fisher && stack test fisher-cli --test-arguments="--match Literate" && stack test fisher-ui --test-arguments="--match Settings"`
Expected: PASS (0 failures, 0 warnings).

- [ ] **Step 5: Commit**

```bash
cd /Users/thomas.reynolds/dev/theorem-fisher && rm -f stack.yaml.lock && git add fisher-cli/src/Fisher/Cli/Literate.hs fisher-cli/test/Fisher/Cli/LiterateSpec.hs fisher-cli/app/Main.hs fisher-ui/src/Fisher/UI/Api/Settings.hs && git commit -m "feat(literate): add fisher literate CLI subcommand and paranoidCommand setting"
```

---

### Task 4: HTTP API `/api/literate/*`, Live Staged-Change Runner & Provenance Save

**Files:**
- Create: `fisher-ui/src/Fisher/UI/Api/Literate.hs`
- Create: `fisher-ui/test/Fisher/UI/LiterateSpec.hs`
- Modify: `fisher-ui/src/Fisher/UI/Server.hs` (bracket `newLiterateEnv`/`stopLiterateRuns` and mount `literateApi` in `serve`)

**Interfaces:**
- Consumes: `Fisher.Search.Literate`, `Fisher.Search.LiterateRun`, `Fisher.Task.Store` (`withTaskStore`, `defaultTasksDbPath`, `loadTaskDag`, `addTaskBatchStore`, `startTaskStore`, `completeTaskStore`, `failTaskStore`), `Fisher.Knowledge` (`withKnowledgeStore`, `defaultKnowledgeDbPath`, `captureFormalProof`, `addFinding`), `Fisher.Search.Forensics` (`analyzePath`, `resolveNodeId`, `computeTrustCone`), `Fisher.UI.Api.Live` (`jsonBodyWith`, `textField`), `Fisher.UI.Response` (`Api`, `jsonResponse`).
- Produces (`Fisher.UI.Api.Literate`):
  - `LiterateEnv`
  - `newLiterateEnv :: FilePath -> IO LiterateEnv`
  - `stopLiterateRuns :: LiterateEnv -> IO ()`
  - `literateApi :: LiterateEnv -> Api`
  - Mounted routes (all behind `guardRequest`):
    - `POST /api/literate/load`
    - `GET /api/literate/doc?path=...&file=...`
    - `POST /api/literate/synthesize`
    - `POST /api/literate/verify`
    - `POST /api/literate/interact`
    - `POST /api/literate/apply`
    - `POST /api/literate/discard`
    - `POST /api/literate/save-claim`
    - `POST /api/literate/init-macros`

- [ ] **Step 1: Write the failing tests in `fisher-ui/test/Fisher/UI/LiterateSpec.hs`**

Write `spec :: Spec` using `wai-extra` (`runSession` / `srequest`) covering:
1. `POST /api/literate/load` with a temp Lean file returns `200` with `ldBlocks`, `ldAbstract`, and `ldProjectFiles`; `GET /api/literate/doc` overlays `StatusAgentWorking` when an `in_progress` task in `tasks.sqlite` mentions the declaration.
2. `POST /api/literate/load` with an in-memory upload `{name, content}` returns `upload:...` root and `ldIsUpload == True`; **Review Focus:** `POST /api/literate/interact` with `action: "change"` on that upload returns `400` without touching disk.
3. **Review Focus (`409` drift guard):** Seed a `StagedChange` in `LiterateEnv`, mutate the target `.lean` file on disk, then call `POST /api/literate/apply` → returns `409 Conflict` and preserves disk contents; when unmutated, `POST /api/literate/apply` writes the staged file atomically and returns `200` with refreshed `doc`, and `POST /api/literate/discard` removes a staged entry cleanly.
4. `POST /api/literate/save-claim` on a real temp Lean declaration returns `200` with both `formal_proof_claim_id` (`C-...`) and `finding_claim_id` (`C-...`), both persisted in `knowledge.sqlite` with the finding citing the formal proof claim.
5. **Review Focus (`init-macros` safety):** `POST /api/literate/init-macros` on a directory with a `.lean` file returns `200` and creates `FisherLiterate.lean`; a second call returns `409`; calling on a non-Lean empty directory returns `400`.

- [ ] **Step 2: Run test to verify it fails**

Run: `cd /Users/thomas.reynolds/dev/theorem-fisher && stack test fisher-ui --test-arguments="--match Literate"`
Expected: FAIL because `Fisher.UI.Api.Literate` does not exist yet.

- [ ] **Step 3: Implement `Fisher.UI.Api.Literate` and mount in `Fisher.UI.Server`**

- `LiterateEnv` holds `MVar` caches for in-memory uploads, last per-file verification results, and active/ready `StagedChange` records (plus background `ThreadId` handles from `Control.Concurrent.forkIO`, cancelled cleanly via `killThread` in `stopLiterateRuns` with zero new package dependencies).
- For `POST /api/literate/interact`:
  - `action == "ask"`: calls `runHeadlessPrompt` with `buildAskPrompt`; if headless backend is unavailable, returns a structured `503` error with actionable message.
  - `action == "change"`: rejects uploads with `400`; creates a `WorkTask` in `TaskStore` (`addTaskBatchStore` + `startTaskStore` immediately so `TInProgress` matches right away); copies the active `.lean` file to `$FISHER_HOME/literate/staged/<changeId>/`; spawns a `forkIO` background runner that runs the scoped headless edit prompt against the staged copy, computes `computeUnifiedDiff`, verifies the staged file via `verifyLiterateFile`, updates the `StagedChange` to `"ready"` or `"failed"`, and marks the `TaskStore` task completed/failed.
- Mount `literateApi literate` in `Fisher.UI.Server.runUi` inside `bracket (newLiterateEnv (ucHome c)) stopLiterateRuns`.

- [ ] **Step 4: Run tests to verify they pass**

Run: `cd /Users/thomas.reynolds/dev/theorem-fisher && stack test fisher-ui --test-arguments="--match Literate" && stack test fisher-ui --test-arguments="--match Access"`
Expected: PASS (0 failures, 0 warnings).

- [ ] **Step 5: Commit**

```bash
cd /Users/thomas.reynolds/dev/theorem-fisher && rm -f stack.yaml.lock && git add fisher-ui/src/Fisher/UI/Api/Literate.hs fisher-ui/test/Fisher/UI/LiterateSpec.hs fisher-ui/src/Fisher/UI/Server.hs && git commit -m "feat(literate): add /api/literate HTTP API with staged changes and provenance save"
```

---

### Task 5: Zero-Slop `/read` Literate Proof Canvas UI & End-to-End Verification

**Files:**
- Create: `ui/src/views/Reader.tsx`
- Create: `ui/src/views/reader.module.css`
- Modify: `ui/src/App.tsx` (add `Read` nav link and `/read` route)
- Modify: `ui/src/api.ts` and `ui/src/views/Settings.tsx` (add `literateParanoidCommand` field)
- Rebuild: `ui/dist/`

**Interfaces:**
- Consumes: all 9 `/api/literate/*` routes from Task 4 and `literateParanoidCommand` from `/api/settings` (Task 3).
- Produces: `/read` React route adhering strictly to the spec's anti-slop rules.

- [ ] **Step 1: Implement `ui/src/views/reader.module.css` and `ui/src/views/Reader.tsx`**

- Layout (`reader.module.css`):
  - Single centered reading column (`max-width: 72ch`, generous editorial line-height `1.65`, Georgia/serif stack for `English` mode, clean monospace for `Spec`/`Lean`).
  - Quiet sticky micro-bar at top: path input + file drop target + project file dropdown (only shown when `ldProjectFiles.length > 1`), **Granularity** 3-stop slider (`Abstract` · `Outline` · `Full`), **Prosaicness** 3-stop slider (`English` · `Spec` · `Lean`), compact `Verify` trigger (`Kernel` / `--paranoid`), and quiet `⋯` overflow menu (`Synthesize prose`, `Code-first macros guide`, `Open in Forensics`).
  - Zero permanent right sidebar, zero tab strip, zero graph dock, zero topic rails, zero dotted glossary underlines.
  - Per-block 3px left margin bar conveying `BlockStatus` (`unproved` muted gray, `agent_working` pulsing amber + subtle whisper caption, `checked` calm green, `paranoid_clean` crisp emerald double-bar, `flagged` subtle red tick) plus dashed amber overlay when `prose_source === "sidecar_stale"`.
- Interactions (`Reader.tsx`):
  - Keyboard shortcuts: `[` / `]` step Granularity, `-` / `=` step Prosaicness, `Esc` closes active popover/modal (ignored while typing in an input/textarea).
  - **Cmd/Ctrl-click** on any block (or clicking its subtle hover-only margin anchor) opens a compact floating popover right beside that block:
    - Prompt input + **Ask** and **Request change** buttons (Request change disabled with tooltip on in-memory uploads).
    - Inline Q&A reply with one-click **Save as Knowledge claim** (`POST /api/literate/save-claim`).
    - When a block has a `staged_change` (`running` / `ready` / `failed`), polls `/api/literate/doc` cleanly every 2s until settled, shows the unified diff + verification verdict, and renders **Apply** / **Discard** buttons.
    - Quiet footer links: *Toggle Lean/English for this block*, *Trust cone summary*, and *Refresh stale prose* (only shown when stale).
  - Overflow menu **"Upgrade to code-first spec macros…"** opens a concise dismissible modal showing the 4-step Approach 2 guide and a button calling `POST /api/literate/init-macros`.

- [ ] **Step 2: Wire `/read` route in `ui/src/App.tsx` and `literateParanoidCommand` in `ui/src/api.ts` & `ui/src/views/Settings.tsx`**

- Add `<NavLink to="/read">Read</NavLink>` and `<Route path="/read" element={<Reader />} />` in `ui/src/App.tsx`.
- Add `literateParanoidCommand?: string` to `SettingsData` in `ui/src/api.ts` and a single labeled input ("Paranoid checker command", placeholder `comparator --paranoid {file}`) in `ui/src/views/Settings.tsx`.

- [ ] **Step 3: Build UI and run full verification suites**

Run:
```bash
cd /Users/thomas.reynolds/dev/theorem-fisher/ui && npm run build
cd /Users/thomas.reynolds/dev/theorem-fisher && stack test fisher-search --test-arguments="--match Literate" && stack test fisher-ui --test-arguments="--match Literate" && stack test fisher-ui --test-arguments="--match Access" && stack test fisher-cli --test-arguments="--match Literate"
```
Expected: `tsc -b && vite build` succeeds cleanly, `ui/dist is fresh` passes in `AccessSpec` (32/32), and all Literate tests pass across `fisher-search`, `fisher-ui`, and `fisher-cli`.

- [ ] **Step 4: Commit**

```bash
cd /Users/thomas.reynolds/dev/theorem-fisher && rm -f stack.yaml.lock && git add ui/src/views/Reader.tsx ui/src/views/reader.module.css ui/src/App.tsx ui/src/api.ts ui/src/views/Settings.tsx ui/dist && git commit -m "feat(ui): add zero-chrome /read literate proof reader and settings wiring"
```
