# Theorem Fisher Examples

Three self-contained, zero-API-key demos you can run immediately after building `fisher`:

| Example | What it demonstrates | Quick run |
| --- | --- | --- |
| [`literate-proof/`](./literate-proof/) | Two-slider Literate Proof Reader (`/read`, `fisher literate inspect`), `@english`/`@spec`/`@req`/`@proof` annotations, and Approach 2 macro scaffolding (`fisher literate init-macros`) | `fisher literate inspect examples/literate-proof/SafetyMonitor.lean` |
| [`proof-forensics/`](./proof-forensics/) | Offline static proof forensics (`/forensics`, `fisher forensics`): dependency graphs, trust cones, and detection of `sorry`, custom `axiom`, and thin-alias definitions | `fisher forensics examples/proof-forensics/AuditDemo.lean` |
| [`research-workflow/`](./research-workflow/) | End-to-end 6-phase research framework (`fisher research-mcp`, `fisher_sdk`, Knowledge Graph, Idea/Work DAG, Constrained Leaderboards, Notebook autocapture, Live Telemetry, and Claim-Backed Writeups) | `python3 examples/research-workflow/run_demo.py` |

To explore any example visually in the local web UI, launch `fisher ui` and open the printed `http://127.0.0.1:8732/?t=...` URL.
