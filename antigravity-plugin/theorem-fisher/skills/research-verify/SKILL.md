---
name: research-verify
description: Audit Knowledge Graph claims and findings, re-run verification checks and proof forensics, cross-check sources, and revise or prune stale findings.
---

# Claim & Proof Verification (`verify`)

1. **Pull candidate findings**: call `get_claims(knowledge_type="finding")` and expand provenance with `degree=1`.
2. **Audit every backing source**:
   - For `formal_proof` claims: re-run `fisher forensics` / `fisher check` and confirm the file SHA-256 still matches and no new sorries, axioms, or `alias_def` shortcuts appeared.
   - For `file_span` claims: verify the referenced file still contains the quoted text verbatim and matches the current artifact on disk.
   - For `live_data` tables: call `read_table` and `evaluate_leaderboard` to confirm superlative claims ("best", "lowest") still hold on the declared population.
3. **Update the record**:
   - Revise strengthened or qualified findings with `update_finding` (appending new supporting sources or `add_related_ids`), or delete falsified findings with `delete_finding`.
   - Call `check_guardrails` before ending your turn.
