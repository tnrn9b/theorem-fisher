"""Live experiment telemetry ingestion for Theorem Fisher.

Ingests local W&B run directories (`wandb-history.jsonl` / `wandb-summary.json`)
or generic JSONL metric logs directly into a canonical comparison table in
Theorem Fisher's Knowledge Graph (`knowledge.sqlite`), without requiring any
external watcher daemon or cloud credentials.
"""

from __future__ import annotations

import json
from pathlib import Path
from typing import Any, Dict, List, Optional, Sequence

import fisher_sdk as fisher


def _is_scalar(val: Any) -> bool:
    return isinstance(val, (int, float, str, bool))


def _parse_jsonl_records(
    jsonl_path: Path,
    run_id: str,
    metric_filter: Optional[set[str]],
) -> tuple[List[Dict[str, Any]], List[str]]:
    records: List[Dict[str, Any]] = []
    row_ids: List[str] = []
    with jsonl_path.open("r", encoding="utf-8") as fh:
        for idx, line in enumerate(fh):
            line = line.strip()
            if not line:
                continue
            try:
                obj = json.loads(line)
            except json.JSONDecodeError:
                continue
            if not isinstance(obj, dict):
                continue
            step = obj.get("_step", obj.get("step", idx))
            cleaned: Dict[str, Any] = {"run_id": run_id, "step": step}
            for k, v in obj.items():
                if k.startswith("_") and k != "_step":
                    continue
                if not _is_scalar(v):
                    continue
                if metric_filter is not None and k not in metric_filter and k not in ("step", "run_id"):
                    continue
                cleaned[k] = v
            if len(cleaned) > 2:
                records.append(cleaned)
                row_ids.append(f"{run_id}:step-{step}")
    return records, row_ids


def ingest_live_data(
    source_path: Path,
    *,
    table_name: str,
    run_ids: Optional[Sequence[str]] = None,
    metrics: Optional[Sequence[str]] = None,
    knowledge_db: Optional[Path] = None,
) -> Dict[str, Any]:
    """Backfill/ingest W&B or JSONL telemetry into a canonical live_data table."""
    root = Path(source_path)
    if not root.exists():
        raise FileNotFoundError(f"Telemetry source path does not exist: {root}")

    run_filter = set(run_ids) if run_ids is not None else None
    metric_filter = set(metrics) if metrics is not None else None

    all_records: List[Dict[str, Any]] = []
    all_row_ids: List[str] = []
    discovered_runs: List[str] = []

    if root.is_file():
        rid = root.stem
        if run_filter is None or rid in run_filter:
            discovered_runs.append(rid)
            recs, rids = _parse_jsonl_records(root, rid, metric_filter)
            all_records.extend(recs)
            all_row_ids.extend(rids)
    else:
        candidates = sorted(
            list(root.rglob("wandb-history.jsonl")) + list(root.rglob("metrics.jsonl"))
        )
        for cand in candidates:
            rid = cand.parent.parent.name if cand.parent.name == "files" else cand.parent.name
            if run_filter is not None and rid not in run_filter:
                continue
            discovered_runs.append(rid)
            recs, rids = _parse_jsonl_records(cand, rid, metric_filter)
            all_records.extend(recs)
            all_row_ids.extend(rids)

    tbl = fisher.table(
        table_name,
        protocol=f"live telemetry from {root.name}",
        knowledge_db=knowledge_db,
    )
    receipt = tbl.write(all_records, row_ids=all_row_ids)
    discovered_metrics = sorted(
        {k for rec in all_records for k in rec.keys() if k not in ("run_id", "step")}
    )
    return {
        **receipt,
        "discovered_runs": sorted(set(discovered_runs)),
        "discovered_metrics": discovered_metrics,
    }
