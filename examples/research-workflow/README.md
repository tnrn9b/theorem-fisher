# End-to-End Research Framework Example

[`run_demo.py`](./run_demo.py) exercises Theorem Fisher's 6-phase research framework with **zero API keys** against the compiled `fisher` binary and zero-dependency Python [`fisher_sdk`](../../tools/fisher_sdk/):

1. **Knowledge Graph:** Captures verbatim spans from [`notes.md`](./notes.md), audits Lean 4 trust cones on [`SafetyMonitor.lean`](../literate-proof/SafetyMonitor.lean) and [`AuditDemo.lean`](../proof-forensics/AuditDemo.lean), and synthesizes backed findings.
2. **Idea Graph & Work DAG:** Spawns specialist agents, grouped idea/work tasks, and bound required-evidence slots.
3. **Canonical Comparison Table & Constrained Leaderboard:** Scores 3 proof-search strategies and automatically disqualifies `fast-unchecked` for introducing custom axioms.
4. **Notebook Bridge & Live Telemetry:** Runs an `Immutable`-guarded `.ipynb` notebook with automatic evidence capture and ingests [`telemetry/`](./telemetry/) JSONL logs via `create_live_data`.
5. **Claim-Backed Writeup & Guardrails:** Generates `benchmark-summary.md` with 100% verified `[[claim:C-...]]` pills and checks turn-end guardrails (`pass`).

## Run it

```bash
python3 examples/research-workflow/run_demo.py
```

Then launch the web UI pointed at the generated demo home to browse **Knowledge**, **Ideas**, and **Writeups**:

```bash
FISHER_HOME=/tmp/fisher-research-demo/.fisher fisher ui
```
