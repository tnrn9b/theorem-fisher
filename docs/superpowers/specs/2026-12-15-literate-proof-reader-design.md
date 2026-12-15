# Literate Proof Reader & Agent-Steered Canvas Design

Date: 2026-12-15
Status: Ready for user approval (builder-reviewed)
Repo: `theorem-fisher`

---

## 1. Intent & Why

Theorem Fisher can already search for proofs, audit Lean 4 trust cones statically (`Fisher.Search.Forensics`), kernel-check spliced attempts (`Fisher.Search.Verify`), track tasks/agents (`Fisher.Task.Store`), and store provenance-locked claims (`Fisher.Knowledge.Store`). What is missing is a calm, human-legible surface for **reading, understanding, and steering proofs in natural language**—without drowning the reader in dashboard chrome ("visual slop").

Examining `frontier-essay-reader` highlighted both what works and what breaks down:
- **Keep:** clean editorial serif typography, sentence/block-level addressing, and progressive disclosure.
- **Delete:** permanent multi-tab sidebars, always-open graph docks, colored topic rails, right-margin pills, dense dotted glossary underlines, and competing chrome bars.
- **Add what an essay reader lacks:** two continuous/stepped projection axes (**Granularity** and **Prosaicness**), honest per-block verification state (including strict external checkers like `comparator --paranoid`), live visibility into where agents are currently working, and a single lightweight primitive (Cmd/Ctrl-click on any passage) to ask questions or request agent changes.

Two core engineering insights shape the architecture:
1. **No out-of-order proof REPL state:** Editing and sending snippets to a proof REPL in arbitrary order creates fragile, non-replayable proof states. Instead, v1 is a **read + agent-steered literate canvas** backed by replayable top-to-bottom declaration verification (`lake env lean` / `comparator --paranoid` / `Verify.splice`). Human intent enters via scoped agent requests; Lean files remain the single source of truth.
2. **Legible specs in code before UI:** Raw machine-checked theorem statements (especially in systems/crypto verification such as Verus/Rust or dense Lean) are often illegible. Making statements readable *in the source code itself*—first via lightweight doc-spec conventions, and optionally via a guided code-first macro scaffold—keeps proofs comprehensible in any plain editor before layering UI on top.

---

## 2. Goals, Non-Goals, and Anti-Goals

### Goals
- Provide a **two-slider literate proof canvas** (`/read`) over Lean 4 files and Lake projects:
  - **Granularity (`0..2`):** `Abstract` (module summary & headline claim) → `Outline` (sections & theorem/definition statements, helper lemmas collapsed) → `Full` (all declarations, proof steps, helper lemmas, and trust-cone/axiom footnotes unfolded).
  - **Prosaicness (`0..2`):** `English` (natural-language narrative) → `Readable Spec` (structured, proptest-like preconditions/postconditions/invariants) → `Lean` (exact formal Lean 4 code).
- Keep prose **honest and replayable**: bind every block to its Lean declaration's content SHA-256 so drifted prose is immediately flagged **stale** whenever the formal code changes.
- Surface **quiet, trustworthy verification & agent state** per block: unproved (`sorry`/`axiom`), flagged (`unsafe`/`native_decide`/thin alias), agent actively working here, kernel-checked, or strict external checker clean (`comparator --paranoid` when available).
- Offer **one primary interaction primitive**: Cmd/Ctrl-click (or clicking a subtle margin anchor) on any passage opens a compact floating popover right beside that block to **Ask a question** or **Request an agent change**.
- Provide an **opt-in guided path to code-first literate macros** (Approach 2): `fisher literate init-macros` scaffolds a zero-dependency Lean 4 macro module (`FisherLiterate.lean`) and an authoring guide for teams who want structured readable specs checked by Lean's own elaborator.

### Non-Goals (v1)
- Direct inline Lean code editing or an interactive tactic/proof REPL inside `/read`.
- Full Verus/Rust AST parsing in v1 (though the `LiterateDoc` IR and code-first spec guide are prover-agnostic so Verus/Rocq/Isabelle analyzers can plug in cleanly later).
- Automatic silent rewriting of `.lean` files during background prose synthesis (synthesis writes only to the hash-locked sidecar unless the user explicitly asks an agent to annotate/edit source).

### Anti-Goals (Explicit Visual Deletion Rules)
A `/read` implementation fails even if technically working if it reintroduces visual slop:
- **No** permanent right-hand inspector sidebar, tab strip, or always-open dependency graph dock on `/read`.
- **No** colored topic rails, glossary dotted underlines, or stacked KPI badge strips above the prose.
- **No** misleading verification badges: static trust-cone checks or `lake env lean` MUST NOT masquerade as `comparator --paranoid`; each verification level is labeled truthfully.

---

## 3. Constraints

- **Zero-friction on existing Lean 4 repos:** Must open any `.lean` file or Lake directory (or drag-and-dropped file) immediately without requiring `lakefile.toml` edits or external Lean packages.
- **Offline graceful degradation:** Without an LLM configured, `/read` still renders in-source docstrings, structured declaration summaries, and raw Lean across both sliders without errors.
- **Security & isolation:** Reuses Fisher's existing `127.0.0.1`-only UI auth cookie, `Host`/`Origin` guards, and workspace path checks. External checker execution (`comparator --paranoid` / `lake env lean`) runs via direct argv (`readProcessWithExitCode`), never through a shell string.
- **No new heavy frontend dependencies:** Built in the existing React 18 + Vite + TypeScript UI (`ui/`).

---

## 4. Approaches Considered & Selection

| Approach | Summary | Tradeoff |
| --- | --- | --- |
| **1. Declaration-Anchored Literate IR + Zero-Chrome Reader** | Parse `.lean` via `ForensicsGraph`, read standard docstrings + optional `@abstract`/`@english`/`@spec` tags, merge with SHA-256 hash-locked sidecar synthesis, serve `/read` with 2 sliders + Cmd/Ctrl-click agent popover. | Works immediately on any existing Lean 4 repo with zero `lakefile` changes; separates reusable IR/CLI from a serene UI. |
| **2. Lean 4 Elaborator / Macro Package First** | Ship `FisherLiterate.lean` macros so readable specs live inside Lean's syntax tree, then render elaborated blocks. | Strongest code-side spec rigor, but blocks adoption on existing repos until `lakefile.toml` is edited. |
| **3. Fold Sliders into `Forensics` or `Writeups`** | Add Granularity/Prosaicness sliders to existing views. | Reuses routes, but inherits Forensics' graph panels and chrome—directly violating the anti-slop goal. |

**Selected approach (user decision):** **Approach 1 as the default experience, paired with a guided opt-in to Approach 2** (`fisher literate init-macros` + authoring guide + parser support for `FisherLiterate.lean` macros). Every Lean repo works immediately out of the box, and users who want code-first elaborated specs get a clean, zero-dependency Lean 4 macro scaffold and step-by-step guidance.

---

## 5. Architecture & Data Model

### 5.1 Core IR (`Fisher.Search.Literate` in `fisher-search`)

Built directly on top of `Fisher.Search.Forensics.analyzePath` / `analyzeFiles`:

- **Multi-file Lake projects (builder-review call):** Opening a Lake directory loads the full project into `ForensicsGraph` so cross-file trust cones stay exact, while `/read` renders **one active `.lean` file at a time** (selectable from a quiet file switcher in the top bar—no permanent file-tree sidebar). `ldProjectFiles` lists all `.lean` files in the loaded root; `ldActiveFile` identifies the rendered file; `verify` and `synthesize` scope to the active file so latency and LLM cost stay bounded.
- **In-memory uploads (`upload:...` handles) (builder-review call):** Support `static` verification, `ask`, and `synthesize` (cached by content SHA-256), plus `kernel` verification via a temporary file when `lean` is on `PATH`. Disable `change`, `apply`, and `init-macros` cleanly when there is no writable on-disk project path.

```haskell
data BlockStatus
  = StatusParanoidClean  -- ^ Passed strict external checker (e.g. comparator --paranoid)
  | StatusChecked        -- ^ Kernel-checked (lake env lean) or static 0-sorry/0-flag clean
  | StatusAgentWorking   -- ^ Active TaskStore task or live run targeting this declaration
  | StatusFlagged        -- ^ Contains unsafe / native_decide / alias_def / file anomaly
  | StatusUnproved       -- ^ Contains sorry, custom axiom, or failed verification
  deriving (Eq, Ord, Show)

data VerificationTier
  = TierStatic      -- ^ Offline ForensicsGraph trust-cone audit only
  | TierKernel      -- ^ `lake env lean` / `lean` compiled cleanly
  | TierParanoid    -- ^ External strict checker (e.g. `comparator --paranoid`) passed
  deriving (Eq, Ord, Show)

data ProseSource
  = ProseInSource       -- ^ Extracted from Lean doc-comments or FisherLiterate macro
  | ProseSidecarFresh   -- ^ Synthesized sidecar matching declaration SHA-256
  | ProseSidecarStale   -- ^ Synthesized sidecar whose source SHA-256 no longer matches
  | ProseFallback       -- ^ Deterministic offline fallback from signature/docstring
  deriving (Eq, Ord, Show)

data StagedChange = StagedChange
  { scChangeId        :: !Text
  , scBlockId         :: !Text
  , scTaskId          :: !Text
  , scRunId           :: !(Maybe Text)
  , scState           :: !Text          -- ^ "running" | "ready" | "applied" | "failed" | "discarded"
  , scUnifiedDiff     :: !Text
  , scVerifiedTier    :: !(Maybe VerificationTier)
  , scVerifyPassed    :: !(Maybe Bool)
  , scError           :: !(Maybe Text)
  }

data LiterateBlock = LiterateBlock
  { lbId              :: !Text          -- ^ ForensicsNode fnId (fully qualified decl name)
  , lbShortName       :: !Text
  , lbNamespace       :: !Text
  , lbKind            :: !Text          -- ^ theorem | lemma | def | structure | inductive | axiom | ...
  , lbFile            :: !FilePath
  , lbStartLine       :: !Int
  , lbEndLine         :: !Int
  , lbRole            :: !BlockRole     -- ^ RoleHeadline | RoleSection | RoleDetail (drives Granularity)
  , lbContentHash     :: !Text          -- ^ SHA-256 hex of exact Lean source lines [start..end]
  , lbRequirementIds  :: ![Text]        -- ^ Optional @req: tags linking English requirements to properties
  , lbEnglish         :: !Text          -- ^ Prosaicness 0 (natural language)
  , lbSpec            :: !Text          -- ^ Prosaicness 1 (structured readable spec)
  , lbLean            :: !Text          -- ^ Prosaicness 2 (exact Lean source)
  , lbProofSummary    :: !(Maybe Text)  -- ^ Shown at Granularity 2 when Prosaicness < 2
  , lbProseSource     :: !ProseSource
  , lbStatus          :: !BlockStatus
  , lbVerificationTier :: !VerificationTier
  , lbActiveAgent     :: !(Maybe Text)  -- ^ Agent ID / task title when StatusAgentWorking
  , lbStagedChange    :: !(Maybe StagedChange)
  , lbFlags           :: ![Text]        -- ^ Forensics NodeFlag names
  , lbTrustSummary    :: !Text          -- ^ Compact trust-cone footnote (reachable decls, sorries, axioms)
  }

data LiterateDoc = LiterateDoc
  { ldRoot             :: !FilePath
  , ldActiveFile       :: !FilePath
  , ldProjectFiles     :: ![FilePath]
  , ldTitle            :: !Text
  , ldAbstract         :: !Text          -- ^ Shown at Granularity 0
  , ldAbstractSource   :: !ProseSource
  , ldBlocks           :: ![LiterateBlock]
  , ldFileFlags        :: ![FileFlag]
  , ldHasMacroSupport  :: !Bool          -- ^ True if file/project imports FisherLiterate
  , ldVerificationTier :: !VerificationTier
  , ldCheckerCommand   :: !(Maybe Text)  -- ^ Exact checker command last run
  , ldIsUpload         :: !Bool          -- ^ True for in-memory upload handles
  }
```

#### Granularity Classification (`BlockRole`)
- `RoleHeadline`: `theorem` / `axiom` declarations not marked `private` (and any declaration tagged `@headline` or declared via `literate_spec` macro). Shown at **Granularity 1 (Outline)** and **2 (Full)**.
- `RoleDetail`: `private` lemmas, helper `def`/`instance`/`abbrev` declarations, and proof bodies. Hidden at **Granularity 0** and **1**, unfolded at **Granularity 2 (Full)** alongside trust-cone footnotes.
- **Granularity 0 (Abstract):** Shows only the module `ldAbstract` plus a quiet one-line verification summary (`N/M theorems checked`, active agent count if > 0).

### 5.2 In-Source Doc-Spec Convention (Works in Any Editor, Zero Dependencies)

1. **Module abstract:** Parsed from the top `/-! ... -/` module docstring (or an `@abstract:` block inside it).
2. **Per-declaration docstrings:** Parsed from the `/-- ... -/` comment immediately preceding a declaration:
   - Optional lightweight line markers inside `/-- ... -/`:
     - `@english:` — natural-language explanation (Prosaicness 0)
     - `@spec:` — structured readable specification / precondition-postcondition view (Prosaicness 1)
     - `@req:` — requirement identifier(s), e.g., `@req: FIPS-197-5.1` (connects English requirements to formal properties)
     - `@proof:` — concise English proof-idea summary (unfolded at Granularity 2)
   - If no `@...` markers are present, the plain `/-- ... -/` body serves directly as `lbEnglish` and a normalized, indentation-cleaned signature serves as `lbSpec`.
3. **Approach 2 macro recognition:** If a declaration uses `literate_spec` from `FisherLiterate.lean`, the parser extracts its English summary, requirement tags, and structured spec directly with `ProseInSource`.

### 5.3 Hash-Locked Sidecar Cache & Precedence

- **Location:** `$FISHER_HOME/literate/<sha256(canonicalPath)>.json` (default, keeping target repos untouched), with an optional `--in-repo` CLI flag writing `.fisher/literate.json` for teams that want to commit synthesized prose alongside code.
- **Schema:** Maps `block_id -> { source_sha256, english, spec, proof_summary, generated_at, model }` plus `doc_abstract -> { files_sha256, text, generated_at, model }`.
- **Merge precedence per block:**
  1. In-source structured doc-spec (`ProseInSource`) — always authoritative.
  2. Sidecar entry where `entry.source_sha256 == lbContentHash` (`ProseSidecarFresh`).
  3. Sidecar entry where `entry.source_sha256 /= lbContentHash` (`ProseSidecarStale`) — still shown so text doesn't vanish mid-iteration, but marked with a quiet dashed amber staleness indicator and a one-click refresh action in the popover.
  4. Deterministic offline fallback (`ProseFallback`) — plain docstring or humanized declaration header + clean statement signature.

### 5.4 Strict Verification & Replayable Checking

Checking is always **whole-file / top-to-bottom replayable** (no partial out-of-order REPL state):
- **Static tier (`TierStatic`, always instant):** `ForensicsGraph` trust-cone audit (`sorry`, `axiom`, `native_decide`, `unsafe`, `alias_def`, file anomalies).
- **Kernel tier (`TierKernel`):** Runs `lake env lean <activeFile>` (when a `lakefile.toml`/`lakefile.lean` is present in the project root) or `lean <activeFile>` via direct process argv, recording pass/fail and line-anchored `file:line:col:` diagnostics back onto blocks.
- **Paranoid / external checker tier (`TierParanoid`) (builder-review call):**
  - Configured via a **scalar string setting** `fisher.literate.paranoidCommand` (fitting `Fisher.Config.Set` and `Fisher.UI.Api.Settings` without list-config plumbing) supporting template placeholders `{file}`, `{module}`, and `{root}` (e.g., `comparator --paranoid {file}` or `lake env lean4checker {module}`).
  - Parsed via a lightweight quote-aware argv tokenizer and invoked directly via `readProcessWithExitCode` (never `/bin/sh`).
  - Default auto-discovery checks `PATH` for `comparator` (invoking `comparator --paranoid {file}`), then `lean4checker` (invoking `lake env lean4checker {module}`). If neither is installed and no `fisher.literate.paranoidCommand` is configured, the API reports clearly that no paranoid checker is configured/installed and offers `TierKernel` without falsely claiming `TierParanoid`.
  - Verdict semantics: exit code `0` plus zero critical static trust-cone flags upgrades clean declarations in the active file to `StatusParanoidClean` (`TierParanoid`); non-zero exit code attaches parsed `file:line:col:` diagnostics to matching blocks (or surfaces the checker output at file level when no line numbers are emitted).

### 5.5 Live Agent Visibility, LLM Backend & Staged Change Execution

- **LLM backend (`ask` and `synthesize`) (builder-review call):** Routes through `Fisher.Search.Headless` using Fisher's existing workflow backend/model configuration (`fisher.workflow.backend` / `fisher.agent.model`), so Claude Code OAuth (`ClaudeAuth`), Codex, OpenCode, and `fisher chat` all work without requiring separate API keys. To keep `synthesize` fast and economical, declarations in the active file are batched into a single structured JSON synthesis request (capped per batch) rather than spawning one subprocess per declaration.
- **Agent status overlay:** When loading `LiterateDoc`, the API inspects both `TaskStore` (`tasks.sqlite`, matching `TPending` or `TInProgress` tasks tagged with this file/declaration) and active staged-change runs in `LiterateEnv`, marking matching blocks `StatusAgentWorking` with `lbActiveAgent`.
- **Cmd/Ctrl-click (or margin dot click) popover** supports two scoped actions via `POST /api/literate/interact`:
  1. **`ask`:** Sends the user's question + the block's Lean source, docstring, and `TrustCone` summary to `Fisher.Search.Headless` and returns a concise grounded answer right inside the floating popover.
     - **Save as Knowledge claim (builder-review call):** Optional one-click button calls `POST /api/literate/save-claim`, which first mints (or reuses) a verified `KtFormalProof` claim via `captureFormalProof` for that declaration, then records the Q&A synthesis as a `KtFinding` backed by that `KtFormalProof` claim—strictly preserving `KnowledgeStore`'s provenance invariants.
  2. **`change` (user decision — live background agent + staged diff + one-click Apply):**
     - Creates a scoped `WorkTask` in `TaskStore` (`TInProgress` immediately via `addTaskBatchStore` + `startTaskStore`) tagged with `(file, block_id, line_range, user_instruction)` so the block's margin immediately pulses `agent working`.
     - Copies the active `.lean` file to a staged temp file under `$FISHER_HOME/literate/staged/<changeId>/` and spawns a scoped headless Fisher agent run (`LiveEnv.spawnRun` / `Fisher.Search.Headless` background thread tracked in `LiterateEnv`) instructed to fulfill the user's request on the staged copy only—never modifying the repo `.lean` file directly.
     - When the agent finishes, Fisher computes a unified diff against the original file (verifying the original file's SHA-256 has not drifted), runs top-to-bottom replayable verification (`TierKernel` or `TierParanoid` if configured) on the staged copy, updates `StagedChange` to `"ready"` (or `"failed"`), and transitions the `TaskStore` task accordingly.
     - Inside the block's popover, the user sees the unified diff + verification verdict and clicks **Apply** (`POST /api/literate/apply {change_id}`)—which re-checks the original file SHA-256 (refusing if the file changed underneath), writes the staged file atomically to disk, refreshes `LiterateDoc` (marking changed prose blocks `stale` until refreshed), and clears the staged entry—or **Discard** (`POST /api/literate/discard {change_id}`).

### 5.6 Guided Opt-In to Approach 2 (`FisherLiterate.lean` + CLI) & Path Safety

For users who want code-first legible specs checked by Lean's elaborator (mirroring the Verus/cryptography readable-spec workflow):
- **CLI subcommand `fisher literate`:**
  - `fisher literate inspect <path> [--file <rel>] [--granularity 0..2] [--prosaicness 0..2] [--json]` — prints the projected literate view in the terminal (usable with zero UI).
  - `fisher literate synthesize <path> [--file <rel>] [--stale-only] [--in-repo]` — generates/refreshes missing or stale English/spec layers into the hash-locked sidecar.
  - `fisher literate verify <path> [--file <rel>] [--paranoid]` — runs replayable top-to-bottom verification and prints per-declaration status.
  - `fisher literate init-macros [dir]` — scaffolds a self-contained, zero-dependency `FisherLiterate.lean` module defining lightweight `literate_spec` syntax/macros that expand directly into standard Lean `theorem`/`def` declarations with structured doc-comments (zero kernel trust footprint, 100% compatible with `comparator --paranoid`).
  - `fisher literate guide` — prints a concise 4-step workflow for writing legible, requirement-linked specs in code before using the UI (requirements in English → iterative verification & anti-cheating audit → refactor formal statements into readable combinators/macros in code → inspect & steer in `/read`).
- **Path safety for disk writes & checker execution (builder-review call):**
  - Follows Fisher's `127.0.0.1`-only auth cookie + `Host`/`Origin` guard model (matching `Forensics` so local projects anywhere on disk can be opened immediately).
  - `POST /api/literate/init-macros {dir}` additionally enforces that `{dir}` already exists and contains at least one `.lean` file or `lakefile.toml`/`lakefile.lean`, and refuses to overwrite an existing `FisherLiterate.lean`.
  - `POST /api/literate/apply` refuses to apply if the target `.lean` file's current SHA-256 differs from the base hash recorded when the change was staged.
- **In-UI guidance (non-intrusive):** Inside `/read`'s quiet `⋯` overflow menu (never a banner or popup), a single item **"Upgrade to code-first spec macros…"** opens a concise modal showing the 4-step guide and a button to scaffold `FisherLiterate.lean` into the current project directory.

---

## 6. HTTP API (`Fisher.UI.Api.Literate` at `/api/literate/*`)

All endpoints sit behind Fisher's existing `guardRequest` (cookie + `Host` + `Origin` checks):

| Method & Route | Request | Response |
| --- | --- | --- |
| `POST /api/literate/load` | `{path, file?}` or `{name, content}` (in-memory upload) | `LiterateDoc` JSON (cached by canonical path / upload handle) |
| `GET /api/literate/doc?path=...&file=...` | query `path`, optional `file` | Fresh `LiterateDoc` with live `TaskStore`/staged-change overlays & latest verification state |
| `POST /api/literate/synthesize` | `{path, file?, block_ids?, stale_only?}` | Updated `LiterateDoc` with newly cached hash-locked prose entries |
| `POST /api/literate/verify` | `{path, file?, tier: "static" \| "kernel" \| "paranoid"}` | `{tier, checker_command, passed, diagnostics, doc}` |
| `POST /api/literate/interact` | `{path, file?, block_id, action: "ask" \| "change", prompt}` | For `ask`: `{answer, block_id, trust_summary}`; for `change`: `{change_id, task_id, status: "running"}` |
| `POST /api/literate/apply` | `{change_id}` | `{applied: true, doc}` (atomic write after base-SHA check) |
| `POST /api/literate/discard` | `{change_id}` | `{discarded: true}` |
| `POST /api/literate/save-claim` | `{path, file?, block_id, question, answer}` | `{formal_proof_claim_id, finding_claim_id}` |
| `POST /api/literate/init-macros` | `{dir}` | `{created_path, snippet, guide_markdown}` |

---

## 7. Zero-Slop Frontend (`/read`, `ui/src/views/Reader.tsx`)

### Visual Layout
- **Single centered column** (`max-width: 72ch`, generous vertical rhythm, warm editorial serif for `English` prose, clean monospace for `Readable Spec` and `Lean`).
- **One quiet sticky control bar** at top of `/read`:
  - File path selector / drag-and-drop trigger
  - **Granularity** 3-stop slider (`Abstract` · `Outline` · `Full`)
  - **Prosaicness** 3-stop slider (`English` · `Spec` · `Lean`)
  - Single compact `Verify` control (shows current tier; dropdown choice for `Kernel` vs `--paranoid`)
  - Quiet `⋯` menu (`Synthesize prose`, `Code-first macros guide`, `Open in Forensics`)
- **Per-block quiet left margin bar (3px):**
  - Muted gray: unproved (`sorry` / `axiom`)
  - Pulsing amber: agent actively working on this block (subtle inline whisper caption: `agent working…`)
  - Calm green: checked (`TierStatic` clean / `TierKernel` passed)
  - Crisp emerald double-bar: `comparator --paranoid` clean (`TierParanoid`)
  - Subtle red tick: integrity flag (`unsafe` / `native_decide` / thin alias)
  - Dashed amber overlay when `proseSource == ProseSidecarStale`
- **Single interaction primitive:**
  - **Cmd/Ctrl-click** anywhere on a block (or click its subtle hover-only margin dot) opens a small floating popover anchored next to that block:
    - Text input with two buttons: **Ask** and **Request change**
    - Inline reply area (for `Ask`) or live task link (for `Request change`)
    - Tiny footer row: *Toggle Lean/English for just this block* · *Trust cone (N decls, 0 sorries)* · *Refresh stale prose* (only shown if stale)
  - `Esc` or clicking outside dismisses the popover immediately, restoring a completely calm reading surface.
- **Keyboard ergonomics:** `[` / `]` step Granularity, `-` / `=` step Prosaicness, `Esc` closes popover.

---

## 8. What's Left to the Builder

The builder has full freedom over:
- Exact CSS tokens, typography stack, light/dark colors, and subtle pulse animation timings (within the anti-slop rules above).
- Exact LLM prompt templates for prose synthesis (`synthesize`) and scoped block Q&A (`ask`), provided they ground strictly in the block's Lean code and trust cone and never fabricate proofs.
- Exact `FisherLiterate.lean` Lean 4 macro elaboration details, provided it has zero external dependencies, compiles on stock Lean 4, and elaborates to standard kernel-checked declarations + docstrings.
- Module internal decomposition and unit/integration test organization across `fisher-search`, `fisher-ui`, `fisher-cli`, and `ui/`.
