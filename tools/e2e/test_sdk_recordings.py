"""Check that SDK plan coverage does not count setup or duplicate captures."""

import json
from pathlib import Path
import runpy
import tempfile
import unittest

RUNNER = runpy.run_path(str(Path(__file__).with_name("sdk-recordings.py")))


class PlanCountTest(unittest.TestCase):
    def test_inventory_uses_distinct_capture_references(self):
        def write(path, value):
            path.write_text(json.dumps(value))
            return path

        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            route = "GET /v1/fixture"
            source = write(root / "source.json", {"exchanges": {route: [{}, {}]}})
            step = {"kind": "exchange", "route": route, "index": 1}
            first = write(root / "first.json", {"steps": [{"kind": "setup"}, step]})
            self.assertEqual(RUNNER["plan_inventory"](source, [first]), ({first: 1}, 1))
            second = write(root / "second.json", {"steps": [step]})
            with self.assertRaisesRegex(ValueError, "duplicate SDK capture"):
                RUNNER["plan_inventory"](source, [first, second])

    def test_replay_counts_every_capture(self):
        report = "SDK ordered recordings: 1 match, 1 diff, 1 blocked\n"
        self.assertEqual(RUNNER["plan_result"](report, 3), (1, 1, 1))
        for text, expected in [("", 3), (report, 2), (f"{report}unexpected\n", 3)]:
            with self.assertRaisesRegex(ValueError, "Incomplete ordered SDK replay result"):
                RUNNER["plan_result"](text, expected)
