# Quickstart: The Fisher Web App (`fisher ui`)

`fisher ui` is a local-only web workbench for reading proofs in plain English, auditing dependency trust cones, tracking provenance-locked research claims, steering parallel proof-search swarms, and configuring Fisher. It shares the exact same `~/.fisher` (or `$FISHER_HOME`) home and SQLite databases as the terminal CLI.

<p align="center">
  <img src="./assets/ui-tour.gif" alt="Theorem Fisher web UI walkthrough across Read, Forensics, Knowledge, Ideas, and Writeups" width="880" />
</p>

---

## 1. Start the Server

```bash
fisher ui                  # listens on 127.0.0.1:8732 and opens your browser
fisher ui --port 0         # pick any free port
fisher ui --no-open        # print the authenticated URL without launching a browser
```

To try the UI immediately on pre-populated demo data (zero API keys needed):

```bash
python3 examples/research-workflow/run_demo.py
FISHER_HOME=/tmp/fisher-research-demo/.fisher fisher ui
```

Fisher prints a one-time authenticated URL such as `http://127.0.0.1:8732/?t=<token>`. Open that exact URL—the token is regenerated on every start and stored in a port-scoped cookie. The server binds strictly to `127.0.0.1` and enforces `Host`/`Origin` checks. Press `Ctrl-C` to stop the server and any runs it launched.

---

## 2. Read & Steer Proofs in Natural Language (`/read`)

Click **Read** in the top navigation bar, then open any `.lean` file, Lake project directory (for example `examples/literate-proof/SafetyMonitor.lean`), or drag and drop a file onto the page.

<p align="center">
  <img src="./assets/reader-sliders.gif" alt="Granularity and Prosaicness sliders in /read" width="860" />
</p>

- **Granularity slider (`[` / `]`):** Zoom from `Abstract` (module summary + checked count) → `Outline` (headline theorems) → `Full` (all lemmas, helper definitions, and proof summaries).
- **Prosaicness slider (`-` / `=`):** Morph smoothly between `English` (editorial serif prose) → `Spec` (structured preconditions/postconditions) → `Lean` (exact formal source).
- **Quiet 3px left margin bar:** Distinguishes `checked` (green), `paranoid_clean` (emerald double-bar), `agent_working` (pulsing amber), `unproved` (`sorry`, muted gray), `flagged` (`unsafe`/`alias_def`, red tick), and `sidecar_stale` (dashed amber overlay whenever Lean code changed after prose synthesis).
- **Cmd/Ctrl-click any block** (or click its subtle hover margin dot) to open the floating interaction popover:
  - **Ask:** Get a grounded explanation scoped to that declaration and its trust cone, with one-click **Save as Knowledge claim**.
  - **Request change:** Dispatches a scoped background agent on an isolated staged copy, verifies it top-to-bottom, and shows the unified diff with **Apply** (base-SHA guarded) or **Discard**.
- **Overflow menu (`⋯`):** Synthesize missing/stale prose, jump straight to **Forensics**, or open **Upgrade to code-first spec macros…** to scaffold `FisherLiterate.lean` (Approach 2).

---

## 3. Audit Proof Integrity Offline (`/forensics`)

Click **Forensics** and load any `.lean` file or Lake directory (such as `examples/proof-forensics/AuditDemo.lean`), or drag and drop a file.

<p align="center">
  <img src="./assets/forensics-graph.png" alt="Proof Forensics dependency graph and trust cone inspector" width="860" />
</p>

- Blue solid edges show **statement dependencies**; amber dashed edges show **body/proof dependencies**.
- Click any declaration to inspect its **Transitive Trust Cone** (reachable declarations, transitive `sorry`s, custom axioms, `unsafe`/`native_decide`, and `alias_def` targets).
- Use **Focus cone**, **Path from here / Path to here**, or export subgraphs as DOT, Mermaid, or JSON.

---

## 4. Provenance-Locked Research Views (`/knowledge`, `/ideas`, `/writeups`)

### Knowledge Graph (`/knowledge`)
Explore every minted `C-<12hex>` claim (`formal_proof`, `evidence`, `finding`, `figure`, `live_data`) as an interactive provenance DAG or searchable list, inspect verbatim source spans, and copy `[[claim:C-...]]` citation pills.

<p align="center">
  <img src="./assets/knowledge-graph.png" alt="Knowledge Graph showing evidence and formal proofs backing findings" width="860" />
</p>

### Idea Graph & Work DAG (`/ideas`)
Track parallel research **Ideas** and specialist **Work** tasks (`tasks.sqlite`), inspect visual task groups, causal upstream dependencies (`Blocked By`), bound evidence slots, and active agent assignments.

<p align="center">
  <img src="./assets/ideas-dag.png" alt="Idea Graph and Work DAG view" width="860" />
</p>

### Claim-Backed Writeups (`/writeups`)
Author Markdown reports in `~/.fisher/writeups/` alongside a live **Verified Preview** that turns every `[[claim:C-...]]` token into an interactive green `✓` (verified) or red `⚠` (unresolved) pill—click any pill to inspect its underlying evidence or trust cone inline.

<p align="center">
  <img src="./assets/writeups-verified.png" alt="Claim-backed Writeups editor and verified preview" width="860" />
</p>

---

## 5. Run Proof Sessions & Parallel Search (`/sessions`, `/search`, `/new`)

- **Sessions (`/sessions`):** Start a live `/prove`, `/draft`, `/review`, or `/autoformalize` session, stream tool calls in real time (`/live/<id>`), inject mid-run guidance with **Send**, or audit step-by-step file diffs and hand back manual edits.
- **New Project (`/new`):** Scaffold a `lean-mathlib`, `lean`, or custom template project (or throwaway **Scratch** clone) with live step progress.
- **Goal Board (`/search`):** Launch flat or graph parallel proof search over every `sorry` in a file, inspect per-goal attempts and lemma graphs, retry individual goals, and click **Apply to `<file>`** (protected against concurrent disk edits).

---

## 6. Benchmarks, Learning & Settings (`/runs`, `/runlog`, `/learn`, `/settings`)

- **Runs (`/runs`) & Run Log (`/runlog`):** Compare side-by-side benchmark arms and inspect historical search runs. (Set `fisher config set fisher.repo /path/to/theorem-fisher` if running from a different directory so benchmark gate scripts resolve.)
- **Learn (`/learn`):** Inspect per-shape backend/model routing statistics and pin/drop mined proof lessons.
- **Settings (`/settings`):** Configure provider, default model, autoformalize model, per-role orchestration vs. execution models, context strategy, **Research Dials** (`curiosity`, `parallelism`, `independence`), **Paranoid checker command** (`comparator --paranoid {file}`), API keys (masked to last 4 chars), and Claude Code OAuth login.

---

## Troubleshooting 401 / 403

- **401 Unauthorized:** Open the exact `http://127.0.0.1:<port>/?t=<token>` URL printed by the latest `fisher ui` start—old tokens expire on restart.
- **403 Forbidden:** Access the UI via `127.0.0.1` or `localhost` only; cross-origin requests are rejected by design.
