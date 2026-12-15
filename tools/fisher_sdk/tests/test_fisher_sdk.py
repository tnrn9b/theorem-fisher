import sqlite3
import tempfile
import unittest
from pathlib import Path

import fisher_sdk as fisher


class TestFisherSdk(unittest.TestCase):
    def test_table_write_read_and_bind_output(self):
        with tempfile.TemporaryDirectory() as tmp:
            kdb = Path(tmp) / "knowledge.sqlite"
            tdb = Path(tmp) / "tasks.sqlite"

            # Pre-seed a required evidence slot on T-1 as Fisher.Task.Store does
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
                "INSERT INTO task_evidence_slots (task_id, var_name, var_type, status) VALUES ('T-1', 'rmse', 'float', 'pending')"
            )
            tconn.commit()
            tconn.close()

            tbl = fisher.table("model-comparison", protocol="holdout", knowledge_db=kdb, tasks_db=tdb)
            receipt = tbl.write(
                [{"approach": "gbm", "rmse": 0.182, "split": "valid"}],
                row_ids=["T-1"],
                task_id="T-1",
            )
            self.assertTrue(receipt["claim_id"].startswith("C-"))
            self.assertEqual(receipt["total_rows"], 1)

            rows = tbl.read()
            self.assertEqual(len(rows), 1)
            self.assertAlmostEqual(rows[0]["rmse"], 0.182)

            bound = tbl.bind_output("T-1", "rmse", row_ids=["T-1"], columns=["rmse"])
            self.assertTrue(bound["bound_slot"])
            self.assertEqual(bound["claim_id"], receipt["claim_id"])

            outputs = fisher.get_outputs("T-1", tasks_db=tdb)
            self.assertEqual(outputs["rmse"]["status"], "filled")
            self.assertEqual(outputs["rmse"]["claim_id"], receipt["claim_id"])

    def test_add_evidence_and_recovery(self):
        with tempfile.TemporaryDirectory() as tmp:
            kdb = Path(tmp) / "knowledge.sqlite"
            rec = fisher.add_evidence("accuracy", 0.94, description="Holdout accuracy", task_id="T-2", knowledge_db=kdb)
            self.assertTrue(rec["claim_id"].startswith("C-"))
            recovered = fisher.get_evidence(task_id="T-2", variable_names=["accuracy"], knowledge_db=kdb)["rows"]
            self.assertEqual(len(recovered), 1)
            self.assertAlmostEqual(recovered[0]["value"], 0.94)


if __name__ == "__main__":
    unittest.main()
