---
name: research-paper
description: Reproduce empirical results from a scientific paper in runnable code AND/OR autoformalize and audit its mathematical theorems in Lean 4 / Rocq / Isabelle, comparing verified outcomes against published claims.
---

# Paper Reproduction & Formal Verification

## Dual-Track Workflow

1. **Extract published baselines as verified file/PDF claims**:
   - Quote exact metrics, theorem statements, and assumptions from the paper using `capture_file_evidence` (recording page numbers for PDFs).
2. **Empirical track (code / benchmarks)**:
   - Reproduce the baseline on the exact documented split, seed, and metric definition first; write results to a shared `fisher_sdk.table("paper-repro")` table and define the matching `MetricSpec` via `define_table_metric`.
   - Separate environment drift from scientific discrepancies; reproduce failures on the smallest input before rerunning full jobs.
3. **Formal track (Lean 4 / Rocq / Isabelle)**:
   - Stage `/autoformalize` or `/formalize` via `fisher launch` (or `/forensics` document upload in `fisher ui`).
   - Audit every formalized theorem with `capture_formal_proof` (`fisher forensics <file> --target <Decl> --record-claim`) to check for sorries, unexpected axioms, or definitional `alias_def` shortcuts.
4. **Synthesize comparison findings**:
   - Record `add_finding` comparing the paper's quoted claims against your reproduced table and/or `formal_proof` claims, then cite every claim with `[[claim:C-...]]` pills in your report.
