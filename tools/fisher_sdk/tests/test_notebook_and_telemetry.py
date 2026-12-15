import json
import sqlite3
import tempfile
import unittest
from pathlib import Path

from fisher_sdk import get_outputs
from fisher_sdk.notebook import append_cell, edit_cell, execute_notebook, read_notebook_state
from fisher_sdk.telemetry import ingest_live_data


class TestNotebookAndTelemetry(unittest.TestCase):
    def test_notebook_cell_tags_and_autocapture(self):
        with tempfile.TemporaryDirectory() as tmp:
            nb_path = Path(tmp) / "exp.ipynb"
            kdb = Path(tmp) / "knowledge.sqlite"
            tdb = Path(tmp) / "tasks.sqlite"

            # Seed required slot on T-1
            tconn = sqlite3.connect(str(tdb))
            tconn.execute(
                """CREATE TABLE task_evidence_slots (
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
            tconn.execute(
                "INSERT INTO task_evidence_slots (task_id, var_name, var_type, status) VALUES ('T-1', 'val_acc', 'float', 'pending')"
            )
            tconn.commit()
            tconn.close()

            c1 = append_cell(nb_path, "base = 0.85\n", tags=["Immutable"])
            c2 = append_cell(nb_path, "val_acc = base + 0.07\nprint(f'val_acc={val_acc:.2f}')\n")

            # Editing an Immutable cell must raise PermissionError
            with self.assertRaises(PermissionError):
                edit_cell(nb_path, c1["cell_id"], "base = 0.1\n")

            # Execute notebook with autocapture for val_acc
            res = execute_notebook(
                nb_path,
                task_id="T-1",
                required_vars=["val_acc"],
                knowledge_db=kdb,
                tasks_db=tdb,
            )
            self.assertEqual(res["executed"], 2)
            self.assertEqual(res["erroring_cells"], [])
            self.assertEqual(len(res["captured"]), 1)
            self.assertAlmostEqual(res["captured"][0]["value"], 0.92)

            outputs = get_outputs("T-1", tasks_db=tdb)
            self.assertEqual(outputs["val_acc"]["status"], "filled")
            self.assertTrue(outputs["val_acc"]["claim_id"].startswith("C-"))

            # State inspection
            st = read_notebook_state(nb_path)
            self.assertEqual(st["cell_count"], 2)
            self.assertEqual(st["cells"][0]["tags"], ["Immutable"])
            self.assertEqual(st["cells"][1]["id"], c2["cell_id"])

    def test_live_telemetry_ingestion(self):
        with tempfile.TemporaryDirectory() as tmp:
            kdb = Path(tmp) / "knowledge.sqlite"
            run_dir = Path(tmp) / "wandb" / "run-20261214-abc123" / "files"
            run_dir.mkdir(parents=True)
            hist = run_dir / "wandb-history.jsonl"
            hist.write_text(
                "\n".join(
                    [
                        json.dumps({"_step": 1, "train_loss": 1.25, "val_acc": 0.61}),
                        json.dumps({"_step": 2, "train_loss": 0.72, "val_acc": 0.84}),
                    ]
                )
                + "\n",
                encoding="utf-8",
            )

            res = ingest_live_data(
                Path(tmp) / "wandb",
                table_name="training-metrics",
                knowledge_db=kdb,
            )
            self.assertTrue(res["claim_id"].startswith("C-"))
            self.assertEqual(res["rows_written"], 2)
            self.assertEqual(res["discovered_runs"], ["run-20261214-abc123"])
            self.assertIn("val_acc", res["discovered_metrics"])
            self.assertIn("train_loss", res["discovered_metrics"])


if __name__ == "__main__":
    unittest.main()
