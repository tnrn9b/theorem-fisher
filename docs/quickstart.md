# Quickstart: Fisher from the Terminal

This guide takes you from a fresh checkout to reading proofs in plain English, auditing trust cones offline, proving theorems with parallel agents, and running the provenance-locked research framework. For the local web app, see [`docs/quickstart-ui.md`](./quickstart-ui.md).

---

## 1. Build and Install

You need [Stack](https://docs.haskellstack.org/) (GHC 9.6.7 / LTS 22.44 is fetched automatically). For compiling Lean 4 projects, install `elan` and `lake` on `PATH`.

```bash
git clone https://github.com/tnrn9b/theorem-fisher.git
cd theorem-fisher
stack build
stack install          # installs `fisher` to ~/.local/bin (ensure it is on PATH)
fisher version
```

Without `stack install`, prefix any command below with `stack exec fisher --`.

---

## 2. Try the Zero-API-Key Examples First (60 Seconds)

Before configuring any LLM credentials, you can test Fisher's offline tooling on the bundled [`examples/`](../examples/):

```bash
# 1. Literate Proof Reader (Granularity 0..2 x Prosaicness 0..2)
fisher literate inspect examples/literate-proof/SafetyMonitor.lean --granularity 1 --prosaicness 0
fisher literate inspect examples/literate-proof/SafetyMonitor.lean --granularity 2 --prosaicness 1

# 2. Offline Proof Forensics (trust cones, sorry, axiom, thin-alias detection)
fisher forensics examples/proof-forensics/AuditDemo.lean
fisher forensics examples/proof-forensics/AuditDemo.lean --target hidden_sorry_claim

# 3. Full 6-phase Research Framework demo (Knowledge Graph, Idea DAG, Leaderboards, Writeup)
python3 examples/research-workflow/run_demo.py
```

---

## 3. Configure a Model or Agent Backend

Fisher stores configuration in `~/.fisher/config.yaml` and credentials in `~/.fisher/.env` (override the home directory with `$FISHER_HOME`).

### Option A: Native `fisher` agent (OpenRouter or custom OpenAI-compatible endpoint)

```bash
fisher setup model                              # interactive provider, model, and API key setup
# or manually:
echo 'OPENROUTER_API_KEY=sk-or-...' >> ~/.fisher/.env
fisher config set model.default anthropic/claude-sonnet-4.5
fisher config set fisher.autoformalize.backend fisher
fisher llm-check                                # verify credentials with a quick ping
```

For a self-hosted or custom OpenAI-compatible endpoint, set `OPENAI_API_KEY` in `~/.fisher/.env` and configure `~/.fisher/config.yaml`:

```yaml
model:
  provider: custom
  default: my-model-name
  base_url: https://inference.example.org/v1
fisher:
  autoformalize:
    backend: fisher
    native_provider: custom
```

### Option B: External coding-agent harness (Claude Code, Codex, OpenCode, Antigravity)

```bash
# Claude Code login (uses Claude Code's own token store)
fisher login --provider claude-code
fisher config set fisher.autoformalize.backend claude-code

# Or choose codex / opencode / antigravity:
fisher config set fisher.autoformalize.backend opencode

# Optional: auto-configure settings for your machine/goals
fisher config auto
```

Verify your environment at any time:

```bash
fisher status
fisher doctor           # add --all to check Rocq and Isabelle alongside Lean 4
```

---

## 4. Point Fisher at a Lean 4 Project

From the root of an existing Lean project (the folder with `lakefile.toml` or `lakefile.lean`):

```bash
fisher project init     # writes .fisher/project.yaml
fisher doctor           # checks Lean, lake, MCP runtime, and credentials
fisher prewarm          # optional: pre-fetches Lean skills and warms Lean MCP
```

Or scaffold a brand-new Lean project from a built-in template:

```bash
fisher project templates
fisher project create ~/proofs/demo --template lean-mathlib
fisher project create ~/proofs/plain --template lean --no-build
```

---

## 5. Prove Theorems & Run Parallel Search

### Interactive shell or single-shot workflow

```bash
fisher                                  # launch the interactive shell
fisher launch /prove Math/Foo.lean      # run a managed /prove workflow
fisher plan /prove Math/Foo.lean        # preview launch argv/env without executing
```

### Parallel proof search across every `sorry`

```bash
# Flat parallel search over open goals
fisher search Math/Foo.lean

# Graph-orchestrated search with lemma splitting and shared lemma library
fisher search --graph Math/Foo.lean

# Inspect learned routing stats and mined lessons
fisher learn stats
fisher lessons list --all
fisher sleep                            # wake/sleep reflection cycle between stages
```

---

## 6. Literate Proof Tooling & Forensics from the CLI

```bash
# Project a Lean file at any (Granularity 0..2, Prosaicness 0..2) zoom level
fisher literate inspect path/to/File.lean --granularity 1 --prosaicness 0

# Synthesize missing/stale English & spec blocks into a SHA-256 hash-locked sidecar
fisher literate synthesize path/to/File.lean --stale-only

# Replayable top-to-bottom verification (use --paranoid for comparator / lean4checker)
fisher config set fisher.literate.paranoidCommand "comparator --paranoid {file}"
fisher literate verify path/to/File.lean --paranoid

# Opt in to code-first Lean 4 spec macros (Approach 2)
fisher literate guide
fisher literate init-macros path/to/lean-project

# Static proof forensics + Knowledge Graph claim minting
fisher forensics path/to/File.lean --target MyTheorem --format mermaid
fisher forensics path/to/File.lean --target MyTheorem --record-claim
```

---

## 7. Research Framework CLI & MCP Server

```bash
# Provenance-locked Knowledge Graph
fisher claims list
fisher claims capture-file notes.md -t "Baseline score" -q "Closes 26/40 theorems" -p high
fisher claims add-finding -t "Parallel gain" -c "Graph search raises solve rate." -s C-... -s C-...

# Persistent Idea Graph & Work DAG
fisher tasks list
fisher tasks add-idea -t "Try omega pre-pass" -d "Benchmark omega on linear goals" --require "solve_rate:float"

# Run the 20-tool stdio MCP server for Claude Code / Antigravity / OpenCode / Codex
fisher research-mcp
```

### Install Harness Plugins (Skills + MCP)

Bundle Theorem Fisher's proof workflows, 6 research skills, and `fisher-research` MCP server directly into your editor/CLI harness:

```bash
fisher claude install
fisher antigravity install
fisher opencode install
```

---

## 8. Rocq and Isabelle

Check Rocq or Isabelle files directly without switching tools:

```bash
fisher check --prover rocq path/to/Proof.v
fisher check --prover isabelle path/to/Theory.thy
```

---

## Next Steps

- Launch the visual workbench with [`docs/quickstart-ui.md`](./quickstart-ui.md) (`fisher ui`).
- Deep-dive into the graph orchestrator in [`docs/orchestrator.md`](./orchestrator.md) or context files in [`docs/clm.md`](./clm.md).
