"""Lightweight nbformat-v4 notebook execution bridge for Theorem Fisher.

Features:
- Read, append, edit, and execute `.ipynb` code/markdown cells with zero
  external dependencies (pure Python 3 stdlib).
- Enforces `Immutable` cell tag protection (refuses edits to Immutable cells)
  and reports `Critical` / `Needs Fix` tags.
- Pre-injects `fisher` (`fisher_sdk`) into the shared cell namespace and
  auto-captures declared primitive/list required variables for a task.
- Reports `empty_cells` and `erroring_cells` for turn-end guardrails.
"""

from __future__ import annotations

import contextlib
import io
import json
import traceback
import uuid
from pathlib import Path
from typing import Any, Dict, List, Optional, Sequence

import fisher_sdk as fisher

ALLOWED_AUTOCAPTURE_TYPES = (int, float, str, bool)


def _is_autocapturable(val: Any) -> bool:
    if isinstance(val, ALLOWED_AUTOCAPTURE_TYPES):
        return True
    if isinstance(val, list) and all(isinstance(x, ALLOWED_AUTOCAPTURE_TYPES) for x in val):
        return True
    return False


def _new_notebook() -> Dict[str, Any]:
    return {
        "nbformat": 4,
        "nbformat_minor": 5,
        "metadata": {
            "kernelspec": {
                "display_name": "Python 3 (Theorem Fisher)",
                "language": "python",
                "name": "python3",
            },
            "language_info": {"name": "python"},
        },
        "cells": [],
    }


def load_notebook(path: Path, *, create: bool = False) -> Dict[str, Any]:
    p = Path(path)
    if p.exists():
        return json.loads(p.read_text(encoding="utf-8"))
    if not create:
        raise FileNotFoundError(f"Notebook does not exist: {p}")
    nb = _new_notebook()
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(json.dumps(nb, indent=2) + "\n", encoding="utf-8")
    return nb


def save_notebook(path: Path, nb: Dict[str, Any]) -> None:
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(json.dumps(nb, indent=2) + "\n", encoding="utf-8")


def _cell_tags(cell: Dict[str, Any]) -> List[str]:
    tags = cell.get("metadata", {}).get("tags", [])
    return [str(t) for t in tags] if isinstance(tags, list) else []


def _cell_source(cell: Dict[str, Any]) -> str:
    src = cell.get("source", "")
    return "".join(src) if isinstance(src, list) else str(src)


def append_cell(
    path: Path,
    source: str,
    *,
    cell_type: str = "code",
    tags: Optional[Sequence[str]] = None,
    create: bool = True,
) -> Dict[str, Any]:
    nb = load_notebook(path, create=create)
    cid = uuid.uuid4().hex[:8]
    meta: Dict[str, Any] = {}
    if tags:
        meta["tags"] = list(tags)
    cell: Dict[str, Any] = {
        "id": cid,
        "cell_type": cell_type,
        "metadata": meta,
        "source": source.splitlines(keepends=True),
    }
    if cell_type == "code":
        cell["execution_count"] = None
        cell["outputs"] = []
    nb["cells"].append(cell)
    save_notebook(path, nb)
    return {"cell_id": cid, "index": len(nb["cells"]) - 1, "cell_type": cell_type, "tags": _cell_tags(cell)}


def edit_cell(path: Path, cell_id: str, new_source: str) -> Dict[str, Any]:
    nb = load_notebook(path, create=False)
    for idx, cell in enumerate(nb["cells"]):
        if cell.get("id") == cell_id:
            tags = _cell_tags(cell)
            if "Immutable" in tags:
                raise PermissionError(f"Cell {cell_id} is tagged 'Immutable' and cannot be modified.")
            cell["source"] = new_source.splitlines(keepends=True)
            save_notebook(path, nb)
            return {"cell_id": cell_id, "index": idx, "tags": tags}
    raise KeyError(f"Cell not found: {cell_id}")


def read_notebook_state(path: Path) -> Dict[str, Any]:
    nb = load_notebook(path, create=False)
    cells_summary = []
    empty_cells: List[str] = []
    erroring_cells: List[str] = []
    for idx, cell in enumerate(nb.get("cells", [])):
        cid = str(cell.get("id", f"cell-{idx}"))
        ctype = cell.get("cell_type", "code")
        src = _cell_source(cell)
        tags = _cell_tags(cell)
        has_err = any(o.get("output_type") == "error" for o in cell.get("outputs", []))
        if ctype == "code" and not src.strip():
            empty_cells.append(cid)
        if has_err:
            erroring_cells.append(cid)
        cells_summary.append(
            {
                "id": cid,
                "index": idx,
                "cell_type": ctype,
                "tags": tags,
                "lines": len(src.splitlines()),
                "has_error": has_err,
            }
        )
    return {
        "path": str(path),
        "cell_count": len(cells_summary),
        "empty_cells": empty_cells,
        "erroring_cells": erroring_cells,
        "cells": cells_summary,
    }


def execute_notebook(
    path: Path,
    *,
    cell_ids: Optional[Sequence[str]] = None,
    task_id: Optional[str] = None,
    required_vars: Optional[Sequence[str]] = None,
    knowledge_db: Optional[Path] = None,
    tasks_db: Optional[Path] = None,
) -> Dict[str, Any]:
    """Execute code cells sequentially in a shared namespace with `fisher` pre-imported."""
    nb = load_notebook(path, create=False)
    wanted = set(cell_ids) if cell_ids is not None else None
    namespace: Dict[str, Any] = {"__name__": "__main__", "fisher": fisher}
    exec_counter = 0
    results: List[Dict[str, Any]] = []
    captured: List[Dict[str, Any]] = []
    req_set = set(required_vars or [])

    for idx, cell in enumerate(nb.get("cells", [])):
        if cell.get("cell_type") != "code":
            continue
        cid = str(cell.get("id", f"cell-{idx}"))
        if wanted is not None and cid not in wanted:
            continue
        src = _cell_source(cell)
        if not src.strip():
            continue
        exec_counter += 1
        cell["execution_count"] = exec_counter
        stdout_buf = io.StringIO()
        stderr_buf = io.StringIO()
        outputs: List[Dict[str, Any]] = []
        ok = True
        err_msg: Optional[str] = None
        try:
            with contextlib.redirect_stdout(stdout_buf), contextlib.redirect_stderr(stderr_buf):
                compiled = compile(src, f"{Path(path).name}#{cid}", "exec")
                exec(compiled, namespace)
        except Exception as exc:
            ok = False
            err_msg = f"{type(exc).__name__}: {exc}"
            tb = traceback.format_exc().splitlines()
            outputs.append(
                {
                    "output_type": "error",
                    "ename": type(exc).__name__,
                    "evalue": str(exc),
                    "traceback": tb,
                }
            )
        if stdout_buf.getvalue():
            outputs.append({"output_type": "stream", "name": "stdout", "text": stdout_buf.getvalue().splitlines(keepends=True)})
        if stderr_buf.getvalue():
            outputs.append({"output_type": "stream", "name": "stderr", "text": stderr_buf.getvalue().splitlines(keepends=True)})
        cell["outputs"] = outputs
        results.append(
            {
                "cell_id": cid,
                "ok": ok,
                "stdout": stdout_buf.getvalue(),
                "stderr": stderr_buf.getvalue(),
                "error": err_msg,
            }
        )
        if ok and req_set:
            for var_name in sorted(req_set):
                if var_name in namespace and _is_autocapturable(namespace[var_name]):
                    if task_id:
                        rec = fisher.submit_variable(
                            task_id,
                            var_name,
                            namespace[var_name],
                            description=f"Autocaptured from {Path(path).name}#{cid}",
                            knowledge_db=knowledge_db,
                            tasks_db=tasks_db,
                        )
                    else:
                        rec = fisher.add_evidence(
                            var_name,
                            namespace[var_name],
                            description=f"Autocaptured from {Path(path).name}#{cid}",
                            knowledge_db=knowledge_db,
                        )
                    captured.append(rec)

    save_notebook(path, nb)
    state = read_notebook_state(path)
    return {
        "path": str(path),
        "executed": len(results),
        "results": results,
        "captured": captured,
        "empty_cells": state["empty_cells"],
        "erroring_cells": state["erroring_cells"],
    }
