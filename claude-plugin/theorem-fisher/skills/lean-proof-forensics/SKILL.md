---
name: lean-proof-forensics
description: Audit Lean 4 files or Lake projects offline using Theorem Fisher's proof forensics engine (`fisher forensics` and `fisher ui /forensics`). Use when verifying alleged proofs, inspecting declaration dependencies, finding definitional sleights of hand (`alias_def`), checking trust cones, or exporting DOT/Mermaid dependency graphs.
---

# Lean Proof Forensics (`fisher forensics`)

Use Theorem Fisher's static Lean 4 forensic analyzer to inspect proof structure and integrity without needing a live Lean toolchain installed.

## Quick Commands

1. **Whole-file or project integrity summary** (declarations, statement vs. body edges, file flags like `#exit` / `maxHeartbeats 0`, top flagged declarations):
   ```bash
   fisher forensics <path-to-file-or-lake-project>
   ```
2. **Transitive trust cone of a target theorem** (all reachable axioms, sorries, unsafes, `native_decide`, classical choice, and hop-sorted thin `alias_def` wrappers):
   ```bash
   fisher forensics <path> --target <DeclarationName>
   ```
3. **Shortest dependency path between two declarations** (annotated with `-[statement]->` vs `-[body]->` hops):
   ```bash
   fisher forensics <path> --from <StartDecl> --to <EndDecl>
   ```
4. **Graph exports** (Mermaid, Graphviz DOT, or JSON):
   ```bash
   fisher forensics <path> --target <DeclarationName> --depth 2 --format mermaid
   fisher forensics <path> --target <DeclarationName> --depth 2 --format dot
   ```
5. **Interactive visualizer**:
   Run `fisher ui` and open the **Forensics** tab (`/forensics`) to drag-and-drop `.lean` files, explore Cone / Namespace Map / Path Finder views, and inspect source snippets interactively.

## Forensic Checklist

- Check **File flags** first (`#exit`, `set_option maxHeartbeats 0`, `#print axioms`).
- Inspect the target theorem's **Trust Cone** (`--target`) for any `axiom`, `sorry`, `unsafe`, `native_decide`, or suspicious top-hop `alias_def` (e.g., redefining a famous class to a weaker predicate).
- Trace `--from <HeadlineTheorem> --to <ExpectedDefinition>` to verify the theorem actually connects to the intended mathematical definitions, not a decoy.
- Use the `fisher-lean` MCP tools (`lean_goal`, `lean_diagnostic_messages`) whenever a live Lean toolchain is available to double-check compiled axioms and tactic states.
