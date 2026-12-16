# Theorem Fisher

**An AI-native theorem-proving orchestrator, literate proof reader, offline proof-forensics workbench, and provenance-locked research framework** — built in Haskell for **Lean 4**, **Rocq**, and **Isabelle**.

[![License: BSD-3-Clause](https://img.shields.io/badge/License-BSD--3--Clause-blue.svg)](./LICENSE)
[![Haskell GHC 9.6](https://img.shields.io/badge/Haskell-GHC%209.6%20(Stack)-5e5086.svg)](./stack.yaml)
[![Provers: Lean 4 | Rocq | Isabelle](https://img.shields.io/badge/Provers-Lean%204%20%7C%20Rocq%20%7C%20Isabelle-10b981.svg)](#multi-prover--multi-harness)
[![MCP: 20 Research Tools](https://img.shields.io/badge/MCP-20%20Research%20Tools-f59e0b.svg)](#provenance-locked-research-framework)

> **New here?** Start with the [Terminal Quickstart](./docs/quickstart.md), the [Web App Quickstart](./docs/quickstart-ui.md), or run the zero-API-key demos in [`examples/`](./examples/).

<p align="center">
  <img src="./docs/assets/reader-sliders.gif" alt="Theorem Fisher Literate Proof Reader — Granularity and Prosaicness sliders with inline Cmd-click agent popover" width="900" />
</p>

---

## 60-Second Quickstart

Requires [Stack](https://docs.haskellstack.org/) (GHC 9.6.7 / LTS 22.44 is fetched automatically). For Lean proof compilation, install `elan` / `lake`.

```bash
git clone https://github.com/tnrn9b/theorem-fisher.git
cd theorem-fisher
stack install          # installs `fisher` to ~/.local/bin (or use `stack exec fisher -- ...`)
fisher version
```

Try all three built-in examples right away — **no API keys or Lean toolchain required**:

```bash
# 1. Read a Lean 4 proof in plain English or structured spec format
fisher literate inspect examples/literate-proof/SafetyMonitor.lean --granularity 1 --prosaicness 0

# 2. Audit a proof file offline for hidden `sorry`s, custom axioms, and thin aliases
fisher forensics examples/proof-forensics/AuditDemo.lean

# 3. Run the 6-phase research demo (Knowledge Graph, Idea DAG, Leaderboards, Telemetry, Writeup)
python3 examples/research-workflow/run_demo.py

# 4. Launch the local web UI to explore /read, /forensics, /knowledge, /ideas, and /writeups
FISHER_HOME=/tmp/fisher-research-demo/.fisher fisher ui
```

---

## Feature Tour

### 1. Zero-Slop Literate Proof Reader (`/read` & `fisher literate`)

Read, audit, and steer formal proofs without drowning in dashboard chrome. Every Lean 4 file projects across two orthogonal axes:
- **Granularity (`[` / `]`):** `Abstract` → `Outline` (headline theorems) → `Full` (all lemmas, helpers, and proof summaries).
- **Prosaicness (`-` / `=`):** `English` (editorial serif) → `Spec` (structured pre/postconditions) → `Lean` (exact code).

Quiet 3px left-margin bars show per-block verification status (unproved `sorry`, pulsing `agent working`, kernel-checked, `comparator --paranoid` clean, or stale prose after a Lean edit). **Cmd/Ctrl-click** any passage to ask a grounded question or dispatch a scoped agent edit on an isolated staged copy with one-click **Apply** after base-SHA verification.

Want specs checked by Lean's own elaborator? Run `fisher literate init-macros <dir>` to scaffold a zero-dependency `FisherLiterate.lean` macro module alongside the 4-step authoring guide (`fisher literate guide`).

<p align="center">
  <img src="./docs/assets/reader-outline-english.png" alt="Literate Proof Reader showing SafetyMonitor.lean in Outline x English mode" width="880" />
</p>

### 2. Offline Proof Forensics (`/forensics` & `fisher forensics`)

Inspect any Lean 4 file or Lake project statically—even without a running Lean toolchain. Fisher builds a dependency graph separating **statement edges** from **body edges**, computes transitive trust cones, and flags `sorry`, custom `axiom`, `native_decide`, `unsafe`/`partial`/`extern`, `Classical.*`, thin-alias sleights of hand (`def FastSpec := TrivialSpec`), and file-level anomalies (`#exit`, `set_option maxHeartbeats 0`).

<p align="center">
  <img src="./docs/assets/forensics-graph.png" alt="Proof Forensics interactive graph showing hidden_sorry_claim depending on unproved_bridge" width="880" />
</p>

### 3. Provenance-Locked Research Framework (`/knowledge`, `/ideas`, `/writeups`)

Turn ad-hoc agent runs into auditable computational & formal research:
- **Knowledge Graph (`fisher claims`, `/knowledge`):** Mints content-hashed `C-<12hex>` claims from verbatim file spans, static Lean 4 trust cones (`--record-claim`), canonical tables, and synthesized findings (requiring ≥ 2 backing claims or 1 canonical proof/table).
- **Idea Graph & Work DAG (`fisher tasks`, `/ideas`):** Persistent `tasks.sqlite` work graph with specialist agents, typed required-evidence slots, causal lineage, and visual task groups.
- **Canonical Comparison Tables & Python SDK (`tools/fisher_sdk/`):** Zero-dependency Python runtime (`fisher.table`, `fisher.execute_notebook`, `fisher.ingest_live_data`) + versioned metrics & constrained objectives (`evaluate_leaderboard`) that automatically disqualify constraint-violating runs.
- **Claim-Backed Writeups (`/writeups`):** Author Markdown reports with live verified `[[claim:C-...]]` pills and instant unresolved-citation auditing.
- **MCP Server (`fisher research-mcp`):** Exposes all **20 research tools** over stdio JSON-RPC 2.0 to Claude Code, Antigravity, OpenCode, Codex, and native Fisher.

| Provenance Knowledge Graph (`/knowledge`) | Idea Graph & Work DAG (`/ideas`) |
| :---: | :---: |
| <img src="./docs/assets/knowledge-graph.png" alt="Provenance-locked Knowledge Graph" width="430" /> | <img src="./docs/assets/ideas-dag.png" alt="Idea Graph and Work DAG" width="430" /> |

<p align="center">
  <img src="./docs/assets/writeups-verified.png" alt="Claim-backed writeup with green verified citation pills and inline claim inspector" width="880" />
</p>

<details>
<summary><strong>Watch the full Web UI walkthrough GIF</strong> (<code>/read</code> → <code>/forensics</code> → <code>/knowledge</code> → <code>/ideas</code> → <code>/writeups</code>)</summary>
<p align="center">
  <img src="./docs/assets/ui-tour.gif" alt="Theorem Fisher full web UI walkthrough" width="880" />
</p>
</details>

### 4. Multi-Prover & Multi-Harness Proof Search

- **Parallel proof-search swarms (`fisher search`, `/search`):** Flat and graph-orchestrated search across goals, pre-pass tactics, shared kernel-checked lemma libraries, per-role orchestration vs. execution model selection, learned routing policies (`fisher learn`), and wake/sleep reflection cycles (`fisher sleep`).
- **Provers:** Deep Lean 4 integration (LSP client + 22-tool `fisher lean-mcp` server), plus Rocq (`coqc`) and Isabelle (`isabelle build`) support via `fisher check` and `fisher doctor --all`.
- **Agent harnesses & plugins:** Runs natively (`fisher chat` / OpenRouter / custom OpenAI-compatible endpoints) or orchestrates **Claude Code**, **Codex**, **OpenCode**, and **Antigravity**—with bundled plugins and 6 research skills installable via:
  ```bash
  fisher claude install        # Claude Code plugin + marketplace
  fisher antigravity install   # Antigravity plugin + skills + MCP
  fisher opencode install      # OpenCode plugin + MCP
  ```

---

## Runnable Examples

Every example in [`examples/`](./examples/) runs locally with zero API keys:

| Directory | Highlights | Command |
| --- | --- | --- |
| [`examples/literate-proof/`](./examples/literate-proof/) | Annotated Lean 4 simplex safety monitor (`@abstract`, `@english`, `@spec`, `@req`, `@proof`, open `sorry`) | `fisher literate inspect examples/literate-proof/SafetyMonitor.lean` |
| [`examples/proof-forensics/`](./examples/proof-forensics/) | Clean trust cone vs. hidden `sorry`, custom `axiom`, and `alias_def` | `fisher forensics examples/proof-forensics/AuditDemo.lean` |
| [`examples/research-workflow/`](./examples/research-workflow/) | Full 6-phase research pipeline (`research-mcp`, `fisher_sdk`, notebook, telemetry, writeup) | `python3 examples/research-workflow/run_demo.py` |

---

## Documentation

| Guide | Topic |
| --- | --- |
| [Terminal Quickstart](./docs/quickstart.md) | Install, configure models/backends, prove theorems, forensics, literate CLI, and plugins |
| [Web App Quickstart](./docs/quickstart-ui.md) | Visual guide to `fisher ui`: `/read`, `/forensics`, `/knowledge`, `/ideas`, `/writeups`, `/search`, `/sessions`, `/settings` |
| [Graph Orchestrator](./docs/orchestrator.md) | Parallel proof search, lemma splitting, verification, and replay |
| [Context as a File (CLM)](./docs/clm.md) | Persistent markdown context and RLM strategy |
| [Learned Routing & Lessons](./docs/learn.md) | Per-shape routing policy and mined proof lessons |
| [Roles & Provenance](./docs/roles.md) | Role specialization, drift metrics, and provenance |
| [Upstream Parity Notes](./docs/upstream-parity.md) | Historical rewrite reference outputs and parity notes |

---

## Architecture

| Package | Responsibility |
| --- | --- |
| `fisher-core` | Config (`~/.fisher/config.yaml`), `.env`, project model, Knowledge Graph (`knowledge.sqlite`), canonical tables & leaderboards, Idea/Work DAG (`tasks.sqlite`), guardrails, and behavior dials |
| `fisher-search` | Proof-search swarm (flat & graph), kernel verification & splicing, offline Lean 4 forensics (`ForensicsGraph`), Literate Proof Reader IR & verifier (`Literate`, `LiterateRun`), and learned policies |
| `fisher-lean` | Lean 4 LSP client (`lake serve`), diagnostics barriers, scratch slots, and 22-tool `fisher lean-mcp` server |
| `fisher-workflow` | Backend & auth resolution (`fisher`, `claude-code`, `codex`, `opencode`, `antigravity`), launch planning, and managed workflow staging |
| `fisher-llm` / `fisher-agent` / `fisher-tools` / `fisher-mcp` / `fisher-swarm` / `fisher-rlm` | Native LLM clients, agent loop, sandboxed file/shell tools, MCP client, PTY swarm manager, and recursive context engine |
| `fisher-ui` + `ui/` | Local Warp server (`127.0.0.1`, port-scoped token cookie, `Host`/`Origin` guards) embedding the React 18 + Vite web app |
| `fisher-cli` | Single `fisher` binary: interactive shell + `literate`, `forensics`, `claims`, `tasks`, `research-mcp`, `search`, `ui`, `claude`/`antigravity`/`opencode`, `project`, `doctor`, and more |
| `tools/fisher_sdk` | Zero-dependency Python SDK for canonical tables, notebook execution/autocapture, and live telemetry ingestion |

## Building & Testing

```bash
stack build                                   # build all Haskell packages + `fisher` binary
stack test                                    # run full Haskell test suite
cd ui && npm install && npm run build         # rebuild embedded React UI (only needed when editing ui/src/)
python3 -m unittest discover -s tools/fisher_sdk/tests -v   # run Python SDK tests
```

## License

BSD 3-Clause License — see [LICENSE](./LICENSE).
