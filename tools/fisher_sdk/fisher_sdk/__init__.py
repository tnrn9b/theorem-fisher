"""Zero-dependency Python runtime SDK for Theorem Fisher.

Writes computed experimental results directly from Python runtimes into
Theorem Fisher's provenance-locked SQLite Knowledge Graph (`knowledge.sqlite`)
and Idea/Work DAG (`tasks.sqlite`), matching the shared canonical table and
required-evidence binding protocol:

    import fisher_sdk as fisher

    tbl = fisher.table("model-comparison", protocol="5-fold CV holdout")
    receipt = tbl.write(
        [{"model": "rf", "rmse": 0.182, "split": "valid"}],
        row_ids=["T-1"],
        task_id="T-1",
    )
    tbl.bind_output("T-1", "rmse", row_ids=["T-1"], columns=["rmse"])
    rows = tbl.read()
"""

from __future__ import annotations

import hashlib
import json
import os
import sqlite3
from datetime import datetime, timezone
from pathlib import Path
from typing import Any, Dict, Iterable, List, Optional, Sequence


def _iso_now() -> str:
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def _fisher_home() -> Path:
    env = os.environ.get("FISHER_HOME")
    if env:
        return Path(env).expanduser()
    return Path.home() / ".fisher"


def default_knowledge_db() -> Path:
    env = os.environ.get("FISHER_KNOWLEDGE_DB")
    if env:
        return Path(env).expanduser()
    return _fisher_home() / "knowledge.sqlite"


def default_tasks_db() -> Path:
    env = os.environ.get("FISHER_TASKS_DB")
    if env:
        return Path(env).expanduser()
    return _fisher_home() / "tasks.sqlite"


def _connect_knowledge(db_path: Optional[Path] = None) -> sqlite3.Connection:
    path = Path(db_path) if db_path else default_knowledge_db()
    path.parent.mkdir(parents=True, exist_ok=True)
    conn = sqlite3.connect(str(path), timeout=5.0)
    conn.execute("PRAGMA journal_mode=WAL")
    conn.execute("PRAGMA foreign_keys=ON")
    conn.execute(
        """CREATE TABLE IF NOT EXISTS claims (
            claim_id TEXT PRIMARY KEY,
            knowledge_type TEXT NOT NULL,
            title TEXT NOT NULL,
            content TEXT NOT NULL,
            recall_priority TEXT NOT NULL,
            task_id TEXT,
            session_id TEXT,
            revision INTEGER NOT NULL DEFAULT 1,
            created_at TEXT NOT NULL,
            updated_at TEXT NOT NULL
        )"""
    )
    conn.execute(
        """CREATE TABLE IF NOT EXISTS claim_sources (
            id INTEGER PRIMARY KEY AUTOINCREMENT,
            claim_id TEXT NOT NULL REFERENCES claims(claim_id) ON DELETE CASCADE,
            source_type TEXT NOT NULL,
            source_claim_id TEXT,
            payload_json TEXT NOT NULL
        )"""
    )
    conn.execute(
        """CREATE TABLE IF NOT EXISTS canonical_tables (
            table_id TEXT PRIMARY KEY,
            table_name TEXT UNIQUE NOT NULL,
            schema_json TEXT NOT NULL,
            protocol TEXT NOT NULL,
            created_at TEXT NOT NULL
        )"""
    )
    conn.execute(
        """CREATE TABLE IF NOT EXISTS canonical_table_rows (
            table_id TEXT NOT NULL REFERENCES canonical_tables(table_id) ON DELETE CASCADE,
            row_id TEXT NOT NULL,
            task_id TEXT,
            cells_json TEXT NOT NULL,
            updated_at TEXT NOT NULL,
            PRIMARY KEY (table_id, row_id)
        )"""
    )
    return conn


def _connect_tasks(db_path: Optional[Path] = None) -> sqlite3.Connection:
    path = Path(db_path) if db_path else default_tasks_db()
    path.parent.mkdir(parents=True, exist_ok=True)
    conn = sqlite3.connect(str(path), timeout=5.0)
    conn.execute("PRAGMA journal_mode=WAL")
    conn.execute(
        """CREATE TABLE IF NOT EXISTS task_evidence_slots (
            task_id TEXT NOT NULL,
            var_name TEXT NOT NULL,
            var_type TEXT NOT NULL,
            description TEXT,
            status TEXT NOT NULL DEFAULT 'pending',
            claim_id TEXT,
            skip_reason TEXT,
            PRIMARY KEY (task_id, var_name)
        )"""
    )
    return conn


def _next_claim_id(conn: sqlite3.Connection, title: str, content: str) -> str:
    now = _iso_now()
    count = conn.execute("SELECT COUNT(*) FROM claims").fetchone()[0]
    seed = f"{now}|{count}|{title}|{content}".encode("utf-8")
    salt = 0
    while True:
        digest = hashlib.sha256(seed + str(salt).encode("utf-8")).hexdigest()[:12]
        cid = f"C-{digest}"
        if conn.execute("SELECT 1 FROM claims WHERE claim_id = ?", (cid,)).fetchone() is None:
            return cid
        salt += 1


def add_evidence(
    name: str,
    value: Any,
    *,
    description: str = "",
    priority: str = "medium",
    task_id: Optional[str] = None,
    session_id: Optional[str] = None,
    knowledge_db: Optional[Path] = None,
) -> Dict[str, Any]:
    """Record a single runtime-computed scalar/list value in the Knowledge Graph."""
    title = (description or f"Evidence: {name}")[:80]
    content = f"{name} = {json.dumps(value)}" + (f" ({description})" if description else "")
    conn = _connect_knowledge(knowledge_db)
    try:
        cid = _next_claim_id(conn, title, content)
        now = _iso_now()
        payload = {
            "source_type": "runtime",
            "kind": "evidence",
            "label": name,
            "value": value,
        }
        with conn:
            conn.execute(
                """INSERT INTO claims
                   (claim_id, knowledge_type, title, content, recall_priority,
                    task_id, session_id, revision, created_at, updated_at)
                   VALUES (?, 'evidence', ?, ?, ?, ?, ?, 1, ?, ?)""",
                (cid, title, content, priority, task_id, session_id, now, now),
            )
            conn.execute(
                """INSERT INTO claim_sources (claim_id, source_type, source_claim_id, payload_json)
                   VALUES (?, 'runtime', NULL, ?)""",
                (cid, json.dumps(payload)),
            )
        return {"claim_id": cid, "citation": f"[[claim:{cid}]]", "name": name, "value": value}
    finally:
        conn.close()


def submit_variable(
    task_id: str,
    variable_name: str,
    value: Any,
    *,
    description: str = "",
    priority: str = "medium",
    knowledge_db: Optional[Path] = None,
    tasks_db: Optional[Path] = None,
) -> Dict[str, Any]:
    """Record a scalar value as evidence AND bind it to a declared task output slot."""
    rec = add_evidence(
        variable_name,
        value,
        description=description,
        priority=priority,
        task_id=task_id,
        knowledge_db=knowledge_db,
    )
    tconn = _connect_tasks(tasks_db)
    try:
        with tconn:
            cur = tconn.execute(
                """UPDATE task_evidence_slots
                   SET status = 'filled', claim_id = ?, skip_reason = NULL
                   WHERE task_id = ? AND var_name = ?""",
                (rec["claim_id"], task_id, variable_name),
            )
            bound = cur.rowcount > 0
        rec["task_id"] = task_id
        rec["bound_slot"] = bound
        return rec
    finally:
        tconn.close()


def get_outputs(task_id: str, *, tasks_db: Optional[Path] = None) -> Dict[str, Any]:
    """Recover declared evidence slots and backing claim IDs for a task."""
    tconn = _connect_tasks(tasks_db)
    try:
        rows = tconn.execute(
            """SELECT var_name, var_type, status, claim_id, skip_reason
               FROM task_evidence_slots WHERE task_id = ? ORDER BY var_name ASC""",
            (task_id,),
        ).fetchall()
        return {
            name: {
                "type": vtype,
                "status": status,
                "claim_id": claim_id,
                "skip_reason": skip_reason,
            }
            for (name, vtype, status, claim_id, skip_reason) in rows
        }
    finally:
        tconn.close()


def get_evidence(
    *,
    task_id: Optional[str] = None,
    variable_names: Optional[Sequence[str]] = None,
    knowledge_db: Optional[Path] = None,
) -> Dict[str, List[Dict[str, Any]]]:
    """Recover previously recorded runtime evidence claims (e.g. after kernel reset)."""
    conn = _connect_knowledge(knowledge_db)
    try:
        sql = """SELECT c.claim_id, c.title, c.task_id, s.payload_json, c.created_at
                 FROM claims c
                 JOIN claim_sources s ON s.claim_id = c.claim_id
                 WHERE s.source_type = 'runtime'"""
        params: List[Any] = []
        if task_id is not None:
            sql += " AND c.task_id = ?"
            params.append(task_id)
        sql += " ORDER BY c.created_at ASC"
        out: List[Dict[str, Any]] = []
        wanted = set(variable_names) if variable_names is not None else None
        for cid, title, tid, pjson, ts in conn.execute(sql, params).fetchall():
            payload = json.loads(pjson)
            lbl = payload.get("label")
            if wanted is not None and lbl not in wanted:
                continue
            out.append(
                {
                    "claim_id": cid,
                    "title": title,
                    "task_id": tid,
                    "name": lbl,
                    "value": payload.get("value"),
                    "created_at": ts,
                }
            )
        return {"rows": out}
    finally:
        conn.close()


class CanonicalTableHandle:
    """Handle for reading/writing a shared canonical comparison table."""

    def __init__(
        self,
        name: str,
        *,
        protocol: str = "shared comparison table",
        schema: Optional[Sequence[tuple[str, str]]] = None,
        knowledge_db: Optional[Path] = None,
        tasks_db: Optional[Path] = None,
    ) -> None:
        self.name = name.strip()
        self.protocol = protocol
        self.schema = list(schema or [])
        self.knowledge_db = knowledge_db
        self.tasks_db = tasks_db

    def _ensure_table(self, conn: sqlite3.Connection) -> str:
        row = conn.execute(
            "SELECT table_id FROM canonical_tables WHERE table_name = ?",
            (self.name,),
        ).fetchone()
        if row is not None:
            return str(row[0])
        title = f"Table: {self.name}"[:80]
        content = f"Canonical comparison table `{self.name}` ({self.protocol})"
        cid = _next_claim_id(conn, title, content)
        now = _iso_now()
        payload = {
            "source_type": "runtime",
            "kind": "live_data",
            "label": self.name,
            "value": {"table_name": self.name, "protocol": self.protocol},
        }
        conn.execute(
            """INSERT INTO claims
               (claim_id, knowledge_type, title, content, recall_priority,
                task_id, session_id, revision, created_at, updated_at)
               VALUES (?, 'live_data', ?, ?, 'medium', NULL, NULL, 1, ?, ?)""",
            (cid, title, content, now, now),
        )
        conn.execute(
            """INSERT INTO claim_sources (claim_id, source_type, source_claim_id, payload_json)
               VALUES (?, 'runtime', NULL, ?)""",
            (cid, json.dumps(payload)),
        )
        conn.execute(
            """INSERT INTO canonical_tables (table_id, table_name, schema_json, protocol, created_at)
               VALUES (?, ?, ?, ?, ?)""",
            (cid, self.name, json.dumps(self.schema), self.protocol, now),
        )
        return cid

    def write(
        self,
        records: Sequence[Dict[str, Any]],
        *,
        row_ids: Sequence[str],
        task_id: Optional[str] = None,
    ) -> Dict[str, Any]:
        """Atomically upsert records into this shared table in a single write."""
        if len(records) != len(row_ids):
            raise ValueError("records and row_ids must have the same length")
        conn = _connect_knowledge(self.knowledge_db)
        try:
            now = _iso_now()
            with conn:
                tid = self._ensure_table(conn)
                for rid, rec in zip(row_ids, records):
                    conn.execute(
                        """INSERT INTO canonical_table_rows (table_id, row_id, task_id, cells_json, updated_at)
                           VALUES (?, ?, ?, ?, ?)
                           ON CONFLICT(table_id, row_id) DO UPDATE SET
                             task_id = COALESCE(excluded.task_id, canonical_table_rows.task_id),
                             cells_json = excluded.cells_json,
                             updated_at = excluded.updated_at""",
                        (tid, str(rid), task_id, json.dumps(rec), now),
                    )
                total = conn.execute(
                    "SELECT COUNT(*) FROM canonical_table_rows WHERE table_id = ?",
                    (tid,),
                ).fetchone()[0]
                conn.execute(
                    "UPDATE claims SET content = ?, updated_at = ? WHERE claim_id = ?",
                    (f"Canonical table `{self.name}` ({total} rows; {self.protocol})", now, tid),
                )
            return {
                "claim_id": tid,
                "table_name": self.name,
                "rows_written": len(records),
                "total_rows": total,
                "citation": f"[[claim:{tid}]]",
            }
        finally:
            conn.close()

    def read(self) -> List[Dict[str, Any]]:
        """Read all rows currently stored in this canonical table."""
        conn = _connect_knowledge(self.knowledge_db)
        try:
            row = conn.execute(
                "SELECT table_id FROM canonical_tables WHERE table_name = ?",
                (self.name,),
            ).fetchone()
            if row is None:
                return []
            tid = row[0]
            out: List[Dict[str, Any]] = []
            for rid, task_id, cjson, uts in conn.execute(
                "SELECT row_id, task_id, cells_json, updated_at FROM canonical_table_rows WHERE table_id = ? ORDER BY row_id ASC",
                (tid,),
            ).fetchall():
                cells = json.loads(cjson)
                out.append({"row_id": rid, "task_id": task_id, "updated_at": uts, **cells})
            return out
        finally:
            conn.close()

    def bind_output(
        self,
        task_id: str,
        variable_name: str,
        *,
        row_ids: Sequence[str],
        columns: Sequence[str],
    ) -> Dict[str, Any]:
        """Bind a declared task output slot to this canonical table's claim ID."""
        conn = _connect_knowledge(self.knowledge_db)
        try:
            row = conn.execute(
                "SELECT table_id FROM canonical_tables WHERE table_name = ?",
                (self.name,),
            ).fetchone()
            if row is None:
                raise KeyError(f"Canonical table not found: {self.name}")
            table_claim_id = str(row[0])
        finally:
            conn.close()

        tconn = _connect_tasks(self.tasks_db)
        try:
            with tconn:
                cur = tconn.execute(
                    """UPDATE task_evidence_slots
                       SET status = 'filled', claim_id = ?, skip_reason = NULL
                       WHERE task_id = ? AND var_name = ?""",
                    (table_claim_id, task_id, variable_name),
                )
                bound = cur.rowcount > 0
            return {
                "task_id": task_id,
                "variable_name": variable_name,
                "claim_id": table_claim_id,
                "row_ids": list(row_ids),
                "columns": list(columns),
                "bound_slot": bound,
            }
        finally:
            tconn.close()


def table(
    name: str,
    *,
    protocol: str = "shared comparison table",
    schema: Optional[Sequence[tuple[str, str]]] = None,
    knowledge_db: Optional[Path] = None,
    tasks_db: Optional[Path] = None,
) -> CanonicalTableHandle:
    return CanonicalTableHandle(
        name,
        protocol=protocol,
        schema=schema,
        knowledge_db=knowledge_db,
        tasks_db=tasks_db,
    )


from .notebook import (  # noqa: E402
    append_cell,
    edit_cell,
    execute_notebook,
    load_notebook,
    read_notebook_state,
    save_notebook,
)
from .telemetry import ingest_live_data  # noqa: E402

__all__ = [
    "CanonicalTableHandle",
    "add_evidence",
    "append_cell",
    "default_knowledge_db",
    "default_tasks_db",
    "edit_cell",
    "execute_notebook",
    "get_evidence",
    "get_outputs",
    "ingest_live_data",
    "load_notebook",
    "read_notebook_state",
    "save_notebook",
    "submit_variable",
    "table",
]
