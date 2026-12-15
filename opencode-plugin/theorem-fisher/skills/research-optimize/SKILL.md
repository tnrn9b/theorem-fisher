---
name: research-optimize
description: Grow an Idea Graph to systematically optimize a formal-proving or empirical metric under a constrained objective and budget. Use when hillclimbing a model, tuning a proof-search harness, or grinding a benchmark score.
---

# Research Optimization (`optimize` via Idea Graph)

Use Theorem Fisher's Idea Graph (`fisher tasks` / `fisher research-mcp`), shared canonical comparison tables (`fisher_sdk`), and versioned constrained objectives (`define_table_metric`) to hillclimb rigorously without cherry-picking.

## Protocol

1. **Establish the reporting contract first**:
   - Choose one shared table name (e.g., `campaign-results`), fixed column schema, evaluation split/population, and row identity (`row_id = task_id`).
   - Record the baseline run first (`fisher_sdk.table(...).write(...)`) and define the primary `MetricSpec` + hard `ObjectiveSpec` constraints (e.g., `sorry_count <= 0`, `untrusted_axioms <= 0`, `cost_usd <= budget`) via `define_table_metric`.
2. **Propose distinct hypotheses as Idea nodes (`kind="idea"`)**:
   - Each hypothesis gets its own dedicated agent (`add_tasks(kind="idea", blocked_by=[parent_idea])`).
   - Run controlled small pilots before expensive sweeps; treat multi-factor edits as configuration comparisons, not causal explanations.
   - Cluster parallel sweeps visually with `update_task_group`.
3. **Evaluate against the versioned objective**:
   - Call `evaluate_leaderboard(definition_id="O-...")` — never eyeball or silently pick best-of across repeated runs.
   - Record negative results and disproven hypotheses as findings (`add_finding`) citing the table's `C-...` claim ID so future agents do not repeat dead ends.
4. **Enforce guardrails before stopping**:
   - Call `check_guardrails(objective_id="O-...")` to confirm no assigned tasks remain unfinished and the objective goal or spend cap has been reached.
