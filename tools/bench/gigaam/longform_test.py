import tempfile
import unittest
from pathlib import Path

from longform import windows, write
from longform_review import compare, paired


class LongForm(unittest.TestCase):
    def test_exact_coverage(self):
        for size in (1, 28 * 16000, 28 * 16000 + 1, 121 * 16000):
            cursor = 0
            for a, b, left, right in windows(size):
                self.assertEqual(a, cursor)
                self.assertTrue(0 <= left <= a < b <= right <= size)
                cursor = b
            self.assertEqual(cursor, size)

    def test_missing_tail(self):
        with tempfile.TemporaryDirectory() as d:
            out = Path(d) / "out.jsonl"
            with self.assertRaises(ValueError):
                write(out, [{"start": 0, "end": 10}], 11)
            self.assertFalse(out.exists())

    def test_overlap_and_repeat(self):
        candidate = compare(
            {"start": 10, "end": 20, "events": [[20, " go go"]]},
            {
                "start": 10,
                "end": 20,
                "words": [[8, 12, " go", 1], [12, 16, " go", 1], [18, 22, " now", 1]],
                "raw": " go go now",
            },
        )
        self.assertEqual(candidate["offline"], " go go")
        self.assertEqual(candidate["flags"], ["boundary"])
        self.assertIsNone(candidate["reference"])

    def test_incomplete(self):
        with self.assertRaises(ValueError):
            list(paired(["{}"], []))
        self.assertEqual(list(paired(["{"], ["{"], True)), [])
