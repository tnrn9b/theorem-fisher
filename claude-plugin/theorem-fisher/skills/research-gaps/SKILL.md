---
name: research-gaps
description: Build an evidence coverage matrix from the workspace Knowledge Graph and primary literature, distinguish untested mechanisms from failed ones, and design ranked follow-up Idea nodes with decision gates.
---

# Research Gaps & Coverage Matrix

1. **Inventory existing workspace knowledge**:
   - Call `get_claims(minimum_recall_priority="low")` and `get_tasks()` to gather all confirmed findings, negative results, formal-proof trust cones, and tried ideas.
2. **Classify every hypothesis/mechanism into 4 buckets**:
   - **Verified** (backed by `formal_proof` or reproduced `live_data` table)
   - **Disproven / Failed** (backed by negative finding with root cause)
   - **Partially Tested / Confounded** (multi-factor or ambiguous metric; needs controlled pilot)
   - **Untested Gap** (high-value mechanism or lemma not yet attempted)
3. **Propose ranked follow-ups**:
   - For each top gap, define a concrete decision gate (what outcome changes the next step) and propose it as a child `add_tasks(kind="idea", blocked_by=[...])` node with typed `required_evidence`.
