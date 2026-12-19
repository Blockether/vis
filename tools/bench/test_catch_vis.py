"""Offline checks with the optional CATCH reference package."""

import importlib.util
import os
import unittest
from pathlib import Path
from unittest.mock import patch

if importlib.util.find_spec("catch_bench"):
    import catch_vis


@unittest.skipUnless(importlib.util.find_spec("catch_bench"), "requires CATCH-Bench")
class CatchVisTests(unittest.TestCase):
    def test_fold_keeps_first_and_latest_in_order(self):
        events = [
            {"content": text, "event_id": str(i), "sequence_index": i, "role": "tool"}
            for i, text in enumerate(["initial", " filler" * 18000, "latest"])
        ]

        def gateway(command, *, env, **kwargs):
            case = Path(env["VIS_CATCH_CASE"])
            self.assertEqual({p.name for p in case.iterdir()}, {"events", "gist"})
            self.assertIn("filler", (case / "events").read_text())
            gist = (case / "gist").read_text()
            self.assertNotIn("filler", gist)
            self.assertLess(gist.index("initial"), gist.index("latest"))
            (case / "memory").write_text("delivered")

        with patch.dict(os.environ, VIS_CATCH_TEST="fixture"), patch.object(
            catch_vis.subprocess, "run", gateway
        ):
            self.assertEqual(catch_vis.commit({"events": events}), "delivered")

    def test_failed_rows_cannot_be_counted_as_prepared(self):
        with self.assertRaisesRegex(ValueError, "stage failed"):
            list(catch_vis.checked([{"status": "ok"}, {"status": "error"}]))
