# Theorem Fisher Plugin for Claude Code

Brings Theorem Fisher's Lean 4, Rocq, and Isabelle workflows directly into Claude Code:

- **`fisher-lean` MCP server** (`fisher lean-mcp`): live Lean 4 tactic goals, diagnostics, and declaration queries over stdio MCP.
- **Skills**:
  - `lean-proof-forensics`: offline static dependency & integrity auditing (`fisher forensics` and `fisher ui /forensics`).
  - `fisher-proof-search`: parallel proof-search swarms, lemma-graph decomposition, role-model configuration, and Wake/Sleep consolidation (`fisher search`, `fisher sleep`).
  - `fisher-autoformalize`: managed autoformalization and proving workflows (`fisher plan`, `fisher launch`, and document upload in `fisher ui`).
- **Slash commands**:
  - `/theorem-fisher:forensics [PATH] [--target DECL]`
  - `/theorem-fisher:search <FILE.lean> [FLAGS]`
  - `/theorem-fisher:autoformalize <DOC_OR_PROMPT>`

## Installation

From GitHub:

```bash
claude plugin install theorem-fisher --marketplace tnrn9b/theorem-fisher
```

Or from a local `fisher` binary (automatically resolves the `fisher` path in `.mcp.json`):

```bash
fisher claude install
```

Check status or uninstall:

```bash
fisher claude status
fisher claude uninstall
```
