---
description: Audit Lean 4 files or Lake projects with Theorem Fisher proof forensics
argument-hint: "[FILE_OR_DIR] [--target DECL]"
---

# /theorem-fisher:forensics

Arguments: `$ARGUMENTS`.

Read the `lean-proof-forensics` skill first.

1. If `$ARGUMENTS` is empty, inspect the current workspace for `.lean` files or a `lakefile.lean` / `lakefile.toml` project and ask or target the main Lean file(s).
2. Run `fisher forensics $ARGUMENTS` in the terminal to get the declaration summary, file flags (`#exit`, `maxHeartbeats 0`, `#print axioms`), and top flagged declarations.
3. For any headline theorem (or the `--target` argument), run `fisher forensics <path> --target <DeclarationName>` to inspect its full transitive trust cone.
4. Check for hidden `axiom`, `sorry`/`admit`, `unsafe`, `native_decide`, or suspicious top-hop `alias_def` wrappers that weaken or redirect the intended mathematical statement.
5. Report concrete findings with file names, line numbers, declaration names, and shortest dependency paths (`--from ... --to ...`) where relevant.
