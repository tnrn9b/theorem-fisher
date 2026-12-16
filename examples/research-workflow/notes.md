# Automated Proof-Search & Formal Verification Benchmark Notes

## Evaluation Protocol
All proof-search strategies are evaluated on the same 40-theorem Lean 4 verification benchmark under a 180-second wall-clock cap per goal. Every accepted proof must compile with zero `sorry` placeholders and zero custom axioms.

## Strategy Comparison
- **Baseline single-agent (`baseline-seq`):** Closes 26/40 theorems (65.0%) with a median repair latency of 44.2 seconds and 1.1x lemma reuse across sibling goals.
- **Parallel graph search + lemma library (`graph-lemma-lib`):** Closes 36/40 theorems (90.0%) with a median repair latency of 16.5 seconds and 2.8x lemma reuse across sibling goals.
- **Unchecked fast heuristic (`fast-unchecked`):** Reaches 95.0% raw completion rate, but fails the zero-custom-axiom integrity constraint (introduces 2 unchecked axioms and 1 `native_decide` shortcut).

## Governance Rule
Any candidate strategy violating the integrity constraint (`axiom_violations > 0`) must be automatically disqualified from the leaderboard regardless of its headline solve rate.
