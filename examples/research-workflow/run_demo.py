#!/usr/bin/env python3
"""Zero-API-key end-to-end demo of Theorem Fisher's Research Framework.

Exercises all 6 layers against the local `fisher` binary and `fisher_sdk`:
1. Provenance-locked Knowledge Graph (`capture_file_evidence`, `capture_formal_proof`, `add_finding`)
2. Persistent Idea Graph & Work DAG (`create_agent`, `add_tasks`, `update_task_group`, `update_task`)
3. Canonical Comparison Table + Constrained Objective Leaderboard (`fisher_sdk` + `define_table_metric` + `evaluate_leaderboard`)
4. Turn-end Guardrails (`check_guardrails`)
5. Live Telemetry Ingestion (`create_live_data`) + Notebook Execution Bridge (`fisher_sdk.notebook`)
6. Claim-Backed Writeup (`writeups/benchmark-summary.md`) with 100% verified `[[claim:C-...]]` pills

Usage:
    python3 examples/research-workflow/run_demo.py [--out /tmp/fisher-research-demo]
"""

from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path
from typing import Any, Dict

REPO_ROOT = Path(__file__).resolve().parents[2]
DEMO_DIR = Path(__file__).resolve().parent
SDK_ROOT = REPO_ROOT / "tools" / "fisher_sdk"
sys.path.insert(0, str(SDK_ROOT))

import fisher_sdk as fisher  # noqa: E402


def find_fisher_bin() -> str:
    env_bin = os.environ.get("FISHER_BIN")
    if env_bin and Path(env_bin).is_file():
        return env_bin
    on_path = shutil.which("fisher")
    if on_path:
        return on_path
    candidates = sorted((REPO_ROOT / ".stack-work" / "install").glob("**/bin/fisher"))
    if candidates:
        return str(candidates[-1])
    raise SystemExit("Could not find `fisher` binary. Run `stack build` or set FISHER_BIN=/path/to/fisher.")


class McpClient:
    def __init__(self, fisher_bin: str, fisher_home: Path, workspace: Path) -> None:
        fisher_home.mkdir(parents=True, exist_ok=True)
        self.knowledge_db = fisher_home / "knowledge.sqlite"
        self.tasks_db = fisher_home / "tasks.sqlite"
        for db in (self.knowledge_db, self.tasks_db):
            if db.exists():
                db.unlink()
        self.proc = subprocess.Popen(
            [
                fisher_bin,
                "research-mcp",
                "--db",
                str(self.knowledge_db),
                "--tasks-db",
                str(self.tasks_db),
                "--workspace",
                str(workspace),
            ],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            bufsize=1,
        )
        self._id = 0

    def request(self, method: str, params: Dict[str, Any] | None = None) -> Dict[str, Any]:
        self._id += 1
        payload: Dict[str, Any] = {"jsonrpc": "2.0", "id": self._id, "method": method}
        if params is not None:
            payload["params"] = params
        assert self.proc.stdin and self.proc.stdout
        self.proc.stdin.write(json.dumps(payload) + "\n")
        self.proc.stdin.flush()
        line = self.proc.stdout.readline()
        if not line:
            err = self.proc.stderr.read() if self.proc.stderr else ""
            raise RuntimeError(f"fisher research-mcp exited unexpectedly: {err}")
        return json.loads(line)

    def call_tool(self, name: str, arguments: Dict[str, Any]) -> Any:
        res = self.request("tools/call", {"name": name, "arguments": arguments})["result"]
        txt = res["content"][0]["text"]
        if res.get("isError"):
            raise RuntimeError(f"MCP tool {name} failed: {txt}")
        return json.loads(txt)

    def close(self) -> None:
        if self.proc.stdin:
            self.proc.stdin.close()
        self.proc.wait(timeout=5)


def main() -> None:
    parser = argparse.ArgumentParser(description="Run Theorem Fisher research-framework demo.")
    parser.add_argument(
        "--out",
        default="/tmp/fisher-research-demo",
        help="Output directory for demo FISHER_HOME and notebook (default: /tmp/fisher-research-demo)",
    )
    args = parser.parse_args()

    out_dir = Path(args.out).resolve()
    fisher_home = out_dir / ".fisher"
    writeups_dir = fisher_home / "writeups"
    writeups_dir.mkdir(parents=True, exist_ok=True)

    fisher_bin = find_fisher_bin()
    mcp = McpClient(fisher_bin, fisher_home, REPO_ROOT)
    try:
        mcp.request("initialize", {"protocolVersion": "2025-11-25"})

        # 1. Knowledge Graph: verbatim evidence + Lean 4 trust cones + synthesized findings
        ev_protocol = mcp.call_tool(
            "capture_file_evidence",
            {
                "title": "Benchmark protocol: 40-theorem Lean 4 suite (0 sorries, 0 axioms)",
                "recall_priority": "high",
                "sources": [
                    {
                        "file_path": "examples/research-workflow/notes.md",
                        "content": "All proof-search strategies are evaluated on the same 40-theorem Lean 4 verification benchmark under a 180-second wall-clock cap per goal. Every accepted proof must compile with zero `sorry` placeholders and zero custom axioms.",
                    }
                ],
            },
        )
        ev_strategies = mcp.call_tool(
            "capture_file_evidence",
            {
                "title": "Graph lemma-library search improves solve rate 65% -> 90%",
                "recall_priority": "high",
                "sources": [
                    {
                        "file_path": "examples/research-workflow/notes.md",
                        "content": "- **Baseline single-agent (`baseline-seq`):** Closes 26/40 theorems (65.0%) with a median repair latency of 44.2 seconds and 1.1x lemma reuse across sibling goals.\n- **Parallel graph search + lemma library (`graph-lemma-lib`):** Closes 36/40 theorems (90.0%) with a median repair latency of 16.5 seconds and 2.8x lemma reuse across sibling goals.",
                    }
                ],
            },
        )
        ev_governance = mcp.call_tool(
            "capture_file_evidence",
            {
                "title": "Integrity governance: disqualify strategies with custom axioms",
                "recall_priority": "medium",
                "sources": [
                    {
                        "file_path": "examples/research-workflow/notes.md",
                        "content": "Any candidate strategy violating the integrity constraint (`axiom_violations > 0`) must be automatically disqualified from the leaderboard regardless of its headline solve rate.",
                    }
                ],
            },
        )
        fp_monitor = mcp.call_tool(
            "capture_formal_proof",
            {
                "path": "examples/literate-proof/SafetyMonitor.lean",
                "declaration": "monitor_preserves_safety",
                "title": "Lean 4 Simplex Safety Monitor invariant (0 sorries)",
                "recall_priority": "high",
            },
        )
        fp_envelope = mcp.call_tool(
            "capture_formal_proof",
            {
                "path": "examples/proof-forensics/AuditDemo.lean",
                "declaration": "clean_envelope_bound",
                "title": "Lean 4 clean_envelope_bound trust cone (0 sorries, 0 axioms)",
                "recall_priority": "high",
            },
        )
        f_speedup = mcp.call_tool(
            "add_finding",
            {
                "title": "Parallel graph search cuts latency 2.7x while raising solve rate",
                "content": "Sharing verified lemmas across parallel graph-search workers raises solve rate from 65% to 90% and cuts median repair latency from 44.2s to 16.5s under identical 0-sorry / 0-axiom verification rules.",
                "sources": [ev_protocol["claim_id"], ev_strategies["claim_id"]],
                "recall_priority": "high",
            },
        )
        f_integrity = mcp.call_tool(
            "add_finding",
            {
                "title": "Forensic trust-cone gating blocks unchecked shortcuts",
                "content": "Kernel-checked proofs (monitor_preserves_safety and clean_envelope_bound) pass with 0 sorries and 0 custom axioms, while constrained leaderboard evaluation disqualifies heuristic shortcuts that introduce unchecked axioms.",
                "sources": [fp_monitor["claim_id"], fp_envelope["claim_id"], ev_governance["claim_id"]],
                "recall_priority": "high",
            },
        )

        # 2. Idea Graph & Work DAG
        ag_prover = mcp.call_tool("create_agent", {"role": "helper", "domain": "lean4-proofs"})
        ag_writer = mcp.call_tool("create_agent", {"role": "summarizer", "domain": "writeups"})

        batch = mcp.call_tool(
            "add_tasks",
            {
                "tasks": [
                    {
                        "temp_key": "idea_safety",
                        "kind": "idea",
                        "title": "Audit Simplex Safety Monitor Trust Cone",
                        "objective": "Verify monitor_preserves_safety has 0 sorries and 0 custom axioms.",
                        "domain": "lean4",
                        "required_evidence": [{"name": "proof_claim", "type": "str"}],
                    },
                    {
                        "temp_key": "idea_bench",
                        "kind": "idea",
                        "title": "Compare Proof-Search Strategies Under Integrity Constraints",
                        "objective": "Ingest telemetry, run constrained leaderboard, and autocapture top solve rate.",
                        "domain": "evaluation",
                        "required_evidence": [{"name": "best_solve_rate", "type": "float"}],
                    },
                    {
                        "temp_key": "idea_synth",
                        "kind": "idea",
                        "title": "Synthesize Cross-Strategy Verification Findings",
                        "objective": "Combine formal trust cones with constrained benchmark rankings.",
                        "domain": "synthesis",
                        "blocked_by_batch": ["idea_safety", "idea_bench"],
                    },
                    {
                        "temp_key": "work_brief",
                        "kind": "work",
                        "title": "Author Claim-Backed Benchmark Summary Writeup",
                        "objective": "Write benchmark-summary.md citing verified [[claim:C-...]] IDs.",
                        "domain": "writeups",
                        "assigned_to": ag_writer["agent_id"],
                        "blocked_by_batch": ["idea_synth"],
                    },
                ]
            },
        )
        t_safety, t_bench, t_synth, t_brief = batch["task_ids"]
        mcp.call_tool("update_task_group", {"label": "Formal Verification", "member_ids": [t_safety]})
        mcp.call_tool("update_task_group", {"label": "Benchmark Evaluation", "member_ids": [t_bench]})
        mcp.call_tool(
            "update_task_group",
            {"label": "Synthesis & Writeup", "member_ids": [t_synth, t_brief], "summary_task_id": t_brief},
        )

        # 3. Canonical Comparison Table via Python SDK + Constrained Objective
        tbl = fisher.table(
            "proof-search-benchmark",
            protocol="40-theorem Lean 4 suite under 180s wall-clock cap and 0-axiom integrity constraint",
            knowledge_db=mcp.knowledge_db,
            tasks_db=mcp.tasks_db,
        )
        tbl_receipt = tbl.write(
            [
                {"strategy": "baseline-seq", "solve_rate": 0.65, "median_sec": 44.2, "lemma_reuse": 1.10, "axiom_violations": 0},
                {"strategy": "graph-lemma-lib", "solve_rate": 0.90, "median_sec": 16.5, "lemma_reuse": 2.80, "axiom_violations": 0},
                {"strategy": "fast-unchecked", "solve_rate": 0.95, "median_sec": 9.8, "lemma_reuse": 1.40, "axiom_violations": 2},
            ],
            row_ids=["baseline-seq", "graph-lemma-lib", "fast-unchecked"],
            task_id=t_bench,
        )

        m_solve = mcp.call_tool(
            "define_table_metric",
            {
                "spec": {
                    "table_name": "proof-search-benchmark",
                    "name": "Solve Rate",
                    "value_column": "solve_rate",
                    "population_label": "Lean 4 Benchmark",
                    "unit": "ratio",
                    "preference": "maximize",
                    "task_column": "strategy",
                    "goal": {"comparator": "ge", "threshold": 0.85},
                }
            },
        )
        m_axioms = mcp.call_tool(
            "define_table_metric",
            {
                "spec": {
                    "table_name": "proof-search-benchmark",
                    "name": "Axiom Violations",
                    "value_column": "axiom_violations",
                    "population_label": "Lean 4 Benchmark",
                    "unit": "count",
                    "preference": "minimize",
                    "task_column": "strategy",
                }
            },
        )
        obj = mcp.call_tool(
            "define_table_metric",
            {
                "spec": {
                    "name": "Integrity-Constrained Solve Rate",
                    "primary": {"metric_id": m_solve["metric_id"], "definition_revision": m_solve["revision"]},
                    "constraints": [
                        {
                            "metric": {"metric_id": m_axioms["metric_id"], "definition_revision": m_axioms["revision"]},
                            "comparator": "le",
                            "threshold": 0.0,
                        }
                    ],
                }
            },
        )
        board = mcp.call_tool("evaluate_leaderboard", {"definition_id": obj["objective_id"]})

        # 4. Live Telemetry Ingestion + Notebook Bridge
        live = mcp.call_tool(
            "create_live_data",
            {
                "path": "examples/research-workflow/telemetry",
                "table_name": "search-convergence-telemetry",
            },
        )

        nb_path = out_dir / "analysis.ipynb"
        if nb_path.exists():
            nb_path.unlink()
        fisher.append_cell(
            nb_path,
            "MAX_AXIOM_VIOLATIONS = 0\n",
            tags=["Immutable", "Critical"],
        )
        fisher.append_cell(
            nb_path,
            f"""
from pathlib import Path
rows = fisher.table("proof-search-benchmark", knowledge_db=Path({str(mcp.knowledge_db)!r})).read()
valid = [r for r in rows if r["axiom_violations"] <= MAX_AXIOM_VIOLATIONS]
best_solve_rate = max(float(r["solve_rate"]) for r in valid)
print(f"Best integrity-clean solve rate: {{best_solve_rate:.2%}}")
""".strip(),
        )

        # Complete DAG tasks in dependency order with bound evidence
        mcp.call_tool(
            "update_task",
            {
                "task_id": t_safety,
                "new_status": "in_progress",
                "fill_evidence": [{"name": "proof_claim", "claim_id": fp_monitor["claim_id"]}],
            },
        )
        mcp.call_tool(
            "update_task",
            {
                "task_id": t_safety,
                "new_status": "completed",
                "result_summary": "Verified monitor_preserves_safety trust cone with 0 sorries and 0 axioms.",
            },
        )

        mcp.call_tool("update_task", {"task_id": t_bench, "new_status": "in_progress"})
        fisher.execute_notebook(
            nb_path,
            task_id=t_bench,
            required_vars=["best_solve_rate"],
            knowledge_db=mcp.knowledge_db,
            tasks_db=mcp.tasks_db,
        )
        mcp.call_tool(
            "update_task",
            {
                "task_id": t_bench,
                "new_status": "completed",
                "result_summary": f"Leaderboard {obj['objective_id']} ranked graph-lemma-lib #1 (0.90) and disqualified fast-unchecked.",
            },
        )

        mcp.call_tool("update_task", {"task_id": t_synth, "new_status": "in_progress"})
        mcp.call_tool(
            "update_task",
            {
                "task_id": t_synth,
                "new_status": "completed",
                "result_summary": "Synthesized performance and integrity findings backed by formal proofs.",
            },
        )

        # 5. Claim-Backed Writeup (every [[claim:C-...]] verified!)
        mcp.call_tool("update_task", {"task_id": t_brief, "new_status": "in_progress"})
        ranked_md = "\n".join(
            f"| {i + 1} | `{r['task_key']}` | {r['value']:.2f} | {'Yes' if r.get('meets_goal') else 'No'} |"
            for i, r in enumerate(board["ranked"])
        )
        disq_md = "\n".join(
            f"- `{d['task_key']}` — failed constraint(s): {', '.join(d['failed_constraints'])}"
            for d in board["disqualified"]
        )
        writeup = f"""---
fisher: writeup
title: Proof-Search Benchmark Summary
---

# Proof-Search Benchmark Summary

## Key Findings
Under our 40-theorem Lean 4 evaluation protocol (zero `sorry`s, zero custom axioms) [[claim:{ev_protocol['claim_id']}]], **parallel graph search with a shared lemma library** raises solve rate from 65% to 90% while cutting median repair latency by 2.7x [[claim:{ev_strategies['claim_id']}]] [[claim:{f_speedup['claim_id']}]].

Static trust-cone auditing confirms both `monitor_preserves_safety` [[claim:{fp_monitor['claim_id']}]] and `clean_envelope_bound` [[claim:{fp_envelope['claim_id']}]] contain zero sorries and zero custom axioms, enforcing our integrity governance policy [[claim:{ev_governance['claim_id']}]] [[claim:{f_integrity['claim_id']}]].

## Integrity-Constrained Leaderboard (`{obj['objective_id']}`)
Evaluated over canonical comparison table `proof-search-benchmark` [[claim:{tbl_receipt['claim_id']}]]:

| Rank | Strategy | Solve Rate | Meets >= 0.85 Goal |
| --- | --- | --- | --- |
{ranked_md}

### Disqualified by Integrity Constraint
{disq_md}

## Convergence Telemetry
Ingested {live['rows_written']} live training/search steps across `{', '.join(live['discovered_runs'])}` into `search-convergence-telemetry` [[claim:{live['claim_id']}]].
"""
        writeup_path = writeups_dir / "benchmark-summary.md"
        writeup_path.write_text(writeup, encoding="utf-8")

        cited = sorted(set(re.findall(r"\[\[claim:(C-[a-f0-9]+)\]\]", writeup)))
        resolved = mcp.call_tool("get_claims", {"claim_ids": cited})
        assert len(resolved["claims"]) == len(cited), "All writeup citations must resolve!"

        mcp.call_tool(
            "update_task",
            {
                "task_id": t_brief,
                "new_status": "completed",
                "result_summary": f"Published benchmark-summary.md with {len(cited)}/{len(cited)} verified citations.",
            },
        )

        # 6. Turn-End Guardrails check
        gr = mcp.call_tool(
            "check_guardrails",
            {
                "agent_id": ag_writer["agent_id"],
                "objective_id": obj["objective_id"],
                "target_goals": ["monitor_preserves_safety", "clean_envelope_bound"],
            },
        )

        print("Demo populated successfully!")
        print(f"  FISHER_HOME : {fisher_home}")
        print(f"  Writeup     : {writeup_path} ({len(cited)}/{len(cited)} verified claims)")
        print(f"  Leaderboard : {obj['objective_id']} (goal_met={board['goal_met']}, winner={board['ranked'][0]['task_key']})")
        print(f"  Guardrails  : {gr['verdict']}")
        print(f"\nExplore in the web UI:\n  FISHER_HOME={fisher_home} {fisher_bin} ui")
    finally:
        mcp.close()


if __name__ == "__main__":
    main()
