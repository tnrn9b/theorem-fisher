# Theorem Fisher Rules (OpenCode)

When working on Lean 4, Rocq, or Isabelle proof projects in a workspace where Theorem Fisher (`fisher`) is available:

1. **Use `fisher-lean` MCP tools for live Lean 4 state**: inspect tactic goals (`lean_goal`), diagnostics (`lean_diagnostic_messages`), and local declarations rather than guessing proof states.
2. **Audit proof claims with `fisher forensics` before trusting results**: run `fisher forensics <file-or-dir>` to inspect statement vs. body dependencies, thin alias definitions (`alias_def`), axioms, `sorry`/`admit`, `native_decide`, `unsafe`, and file-level `#exit` / `maxHeartbeats 0` directives.
3. **Never claim a theorem is proved without verification**: check that no `sorry`, unexpected axioms, or definitional aliases alter the intended mathematical statement.
4. **Use `fisher search` for multi-goal proof campaigns**: for files with multiple open `sorry` goals, prefer `fisher search <file> --graph` or `--wake-sleep` over ad-hoc manual loops.
5. **Visual inspection**: launch `fisher ui` and open `/forensics` to explore proof dependency cones, shortest paths, or upload `.pdf`/`.tex`/`.md` documents for `/autoformalize`.
