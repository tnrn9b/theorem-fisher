---
name: fisher-proof-search
description: Run Theorem Fisher's parallel proof-search swarm (`fisher search`), Wake/Sleep consolidation (`fisher sleep`), role-specific model configuration, and Rocq/Isabelle verification (`fisher check`). Use when closing multiple `sorry` goals in a Lean 4 file or running long-horizon proof campaigns.
---

# Fisher Proof Search (`fisher search`)

Use `fisher search` to orchestrate parallel workers, lemma-graph decomposition, role-based drift control, orchestration vs. execution model selection, and Wake/Sleep lesson consolidation.

## Common Workflows

- **Flat parallel search across open goals**:
  ```bash
  fisher search <File.lean> --backends fisher --parallel 4
  ```
- **Lemma-graph decomposition search**:
  ```bash
  fisher search <File.lean> --graph
  ```
- **Multi-stage Wake/Sleep campaign** (consolidates lessons and refreshes learned policies between stages):
  ```bash
  fisher search <File.lean> --wake-sleep --cycles 3
  ```
- **Configure separate orchestration vs. execution models**:
  ```bash
  fisher config set fisher.search.roles.planner claude-opus-4-6
  fisher config set fisher.search.roles.prover claude-sonnet-4-6
  ```
- **Standalone consolidation / overnight schedule**:
  ```bash
  fisher sleep --dry-run
  fisher sleep --schedule "0 2 * * *"
  ```
- **Claude Code backend**:
  ```bash
  fisher search <File.lean> --backends claude-code
  ```
- **Verify Rocq / Isabelle targets**:
  ```bash
  fisher check <File.v>
  ```
- **Inspect results visually**: open `fisher ui` and view the **Search** goal board, **Settings**, and **Learn** tabs.
