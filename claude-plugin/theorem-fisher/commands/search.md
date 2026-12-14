---
description: Run Theorem Fisher's parallel proof-search swarm on a Lean 4 file
argument-hint: "<FILE.lean> [--graph] [--wake-sleep] [--parallel N]"
---

# /theorem-fisher:search

Arguments: `$ARGUMENTS`.

Read the `fisher-proof-search` skill first.

1. Confirm the target `.lean` file exists and inspect its open `sorry` goals (using `fisher forensics <file>` or the `fisher-lean` MCP server if available).
2. Run `fisher search $ARGUMENTS` (defaulting to `--graph` for multi-lemma files or `--wake-sleep --cycles 2` for harder campaigns if no strategy flags were specified).
3. Monitor progress and report which goals were closed, which remain open, and any lessons mined.
4. After proofs are written, verify the resulting file with `fisher forensics <file>` (and live Lean compilation / `fisher-lean` MCP diagnostics when a Lean toolchain is installed) so no `sorry`, unexpected axioms, or altered theorem statements slip in.
