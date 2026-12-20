"""Small causal readout fixtures. Run from this directory."""

import tempfile
import unittest
from pathlib import Path

import ctc_weights
import numpy as np
from ctc import collapse, metric, passes


class CausalHead(unittest.TestCase):
    def test_gate_requires_both_languages_and_preserves_each_start(self):
        row = metric([(330, "a")], "a", 0)
        stats = {
            (lang, arm): [row] for lang in ("pl", "en") for arm in ("native", "ctc")
        }
        self.assertTrue(passes(stats))
        del stats["pl", "ctc"]
        self.assertFalse(passes(stats))
        stats["pl", "ctc"] = [metric([(300, "b"), (320, "a")], "a", 0)]
        self.assertFalse(passes(stats))

    def test_blank_not_chunk_boundary_separates_repeats(self):
        self.assertEqual(
            collapse([1, 1, 0, 1, 2], [330, 650, 650, 650, 970], "ab"),
            [(330, "a"), (650, "aa"), (970, "aab")],
        )

    def test_premature_fragment_does_not_count(self):
        self.assertEqual(
            metric([(100, "w"), (600, "word")], "word", 150),
            (0, 4, -50, True, False, False, 450, True),
        )

    def test_no_guess_has_infinite_latency(self):
        self.assertEqual(
            metric([], "go", 15),
            (2, 2, float("inf"), False, False, True, float("inf"), False),
        )

    def test_tstt_roundtrip(self):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "head.tstt"
            w = np.arange(4096, dtype=np.float32).reshape(4, 1024)
            b = np.array([1, 2, 3, 4], dtype=np.float32)
            ctc_weights.save(path, w, b, " ąz")
            got, bias, alphabet = ctc_weights.load(path)
            self.assertEqual(alphabet, " ąz")
            np.testing.assert_array_equal(w, got)
            np.testing.assert_array_equal(b, bias)
            path.write_bytes(path.read_bytes()[:-1])
            with self.assertRaises(ValueError):
                ctc_weights.load(path)
