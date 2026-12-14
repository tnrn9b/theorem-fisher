# Theorem Fisher for OpenCode

Brings Theorem Fisher's Lean 4, Rocq, and Isabelle workflows into [OpenCode](https://opencode.ai):

- **`fisher-lean` local MCP server** (`fisher lean-mcp`): live Lean 4 tactic goals, diagnostics, and declaration queries configured in `opencode.json`.
- **Skills** (`skills/`):
  - `lean-proof-forensics`: offline static dependency & integrity auditing (`fisher forensics` and `fisher ui /forensics`).
  - `fisher-proof-search`: parallel proof-search swarms, lemma-graph decomposition, role-specific model configuration, and Wake/Sleep consolidation (`fisher search`, `fisher sleep`).
  - `fisher-autoformalize`: managed autoformalization and proving workflows (`fisher plan`, `fisher launch`, and document upload in `fisher ui`).
- **Custom Slash Commands** (`commands/`):
  - `/fisher-forensics`
  - `/fisher-search`
  - `/fisher-autoformalize`
- **Workflow backend**: run Fisher's managed workflows (`/prove`, `/draft`, `/autoformalize`, `/chat`) and `fisher search --backends opencode` directly on `opencode`.

## Installation

Install globally into `~/.config/opencode/` (merges `mcp.fisher-lean` cleanly into your existing `opencode.json`):

```bash
fisher opencode install
```

Or install into the current project's `.opencode/` + `./opencode.json`:

```bash
fisher opencode install --project
```

Also set `opencode` as your default managed workflow backend:

```bash
fisher opencode install --use-backend
```

Inspect or uninstall:

```bash
fisher opencode status
fisher opencode uninstall
```
