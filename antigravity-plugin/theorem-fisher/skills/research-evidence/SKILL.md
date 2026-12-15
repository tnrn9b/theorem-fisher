---
name: research-evidence
description: Record provenance-locked evidence, verbatim file/PDF spans, formal proof trust cones, shared comparison tables, and synthesized findings in Theorem Fisher's Knowledge Graph. Auto-invoke when recording metrics, comparing approaches, auditing proofs, or citing results.
---

# Provenance-Locked Evidence & Knowledge Graph

Every empirical number, source quote, figure, and formal proof result belongs in the workspace Knowledge Graph (`fisher claims` / `fisher research-mcp`) with a verified `C-<hex>` claim ID.

## Routing Rules

1. **Lean 4 / Rocq / Isabelle theorem checks** -> call `capture_formal_proof` (or `fisher forensics <file> --target <Decl> --record-claim`) to mint a verified `formal_proof` claim recording file SHA-256, transitive axioms, sorry count, and forensic flags.
2. **Computed measurements & model/strategy comparisons** -> write rows once from the producing Python script via `fisher_sdk.table(name).write(records, row_ids=[...], task_id=...)` and bind declared task outputs via `bind_output(...)`. Never transcribe remembered numbers into tool arguments.
3. **Isolated scalar runtime values** -> `fisher_sdk.add_evidence(name, value, description=...)` or `fisher_sdk.submit_variable(task_id, var_name, value)`.
4. **Source-code facts, logs, or PDF quotes** -> `capture_file_evidence` with the exact verbatim span (must match uniquely in the file).
5. **Figures** -> `capture_figure_file`; pass `claim_id` when revising an existing figure in place so `[[figure:C-...]]` embeds stay valid and keep revision history.
6. **Synthesized inferences** -> `add_finding` citing `>= 2` distinct claim IDs OR `1` canonical `formal_proof` / `live_data` table claim. State *what the evidence means*, not raw restatements. Use `recall_priority: "high"` only for canonical conclusions and workspace constraints.
