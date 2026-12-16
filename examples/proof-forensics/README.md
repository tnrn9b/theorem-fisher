# Offline Proof Forensics Example

[`AuditDemo.lean`](./AuditDemo.lean) demonstrates Theorem Fisher's static Lean 4 integrity auditing—no live Lean toolchain or API key required. It contains four targets:

- `clean_envelope_bound` — clean trust cone (`0 sorries`, `0 axioms`, `0 flags`)
- `hidden_sorry_claim` — looks complete locally, but depends transitively on `unproved_bridge` (`sorry`)
- `axiom_backed_claim` — depends on custom `axiom oracle_shortcut`
- `suspicious_alias_claim` — proves `VerifiedCryptoSpec`, which is flagged as a thin alias (`alias_def`) for `TrivialSpec`

## CLI commands

```bash
# Overall file integrity report
fisher forensics examples/proof-forensics/AuditDemo.lean

# Inspect a specific declaration's transitive trust cone
fisher forensics examples/proof-forensics/AuditDemo.lean --target hidden_sorry_claim

# Trace shortest dependency path from a claim to a suspicious helper
fisher forensics examples/proof-forensics/AuditDemo.lean --from hidden_sorry_claim --to unproved_bridge

# Export a Mermaid dependency graph
fisher forensics examples/proof-forensics/AuditDemo.lean --target clean_envelope_bound --format mermaid

# Mint a verified formal_proof claim in the Knowledge Graph
fisher forensics examples/proof-forensics/AuditDemo.lean --target clean_envelope_bound --record-claim
```

## Web UI

Run `fisher ui`, open **Forensics** (`/forensics`), and load `examples/proof-forensics/AuditDemo.lean` (or drag and drop the file) to inspect the interactive dependency graph, trust cones, and color-coded integrity flags.
