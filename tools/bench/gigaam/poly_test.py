"""Regression cases for the FLEURS AUTO screen."""

import io
import unittest
from contextlib import redirect_stdout

import numpy as np
from poly import align, onset_ms, report, score


class PolyTest(unittest.TestCase):
    def test_tied_alignments_prefer_fewer_deletions(self):
        self.assertEqual(align(["a", "b"], ["b", "a"]), (2, 0))
        self.assertEqual(align(["a", "b", "a"], ["a", "a"]), (1, 1))

    def test_missing_transcript_charges_all_words_and_infinite_time(self):
        s = score(["a", "b"], [(160, "...")], 50)
        self.assertTrue(s.empty)
        self.assertEqual((s.edits, s.deletions), (2, 2))
        self.assertEqual((s.first_ms, s.stable_ms), (float("inf"),) * 2)

    def test_lost_start_and_end_compare_the_same_recording(self):
        ref = ["eins", "zwei"]
        batch = score(ref, [(16000, "Eins, zwei!")], 0)
        live = score(ref, [(1600, "zwe"), (4800, "i")], 0)
        other = score(ref, [(3200, "Eins")], 0)
        self.assertEqual((live.first_ms, live.stable_ms), (100, float("inf")))
        rows = [(2, live, batch, 0.1), (2, other, live, 0.1)]
        with redirect_stdout(io.StringIO()) as out:
            report("de", 320, rows)
        self.assertEqual(out.getvalue().split()[4:12], "2 2 1 1 0 1 1 1".split())

    def test_premature_fragment_fails_even_with_correct_stable_word(self):
        s = score(["hallo"], [(160, "h"), (3200, "allo")], 100)
        with redirect_stdout(io.StringIO()) as out:
            report("de", 320, [(1, s, s, 0.1)])
        self.assertEqual(out.getvalue().split()[-2], "0")

    def test_fragment_and_correct_word_have_separate_deadlines(self):
        s = score(["hallo"], [(3200, "ha"), (8000, "llo")], 0)
        with redirect_stdout(io.StringIO()) as out:
            report("de", 320, [(1, s, s, 0.1)])
        self.assertEqual(out.getvalue().split()[-5:-1], ["1", "1", "0", "1"])

    def test_relative_onset_rejects_silence(self):
        signal = np.r_[np.zeros(3200), np.ones(6400)]
        self.assertEqual(onset_ms(signal * 0.001), 200)
        with self.assertRaises(ValueError):
            onset_ms(np.zeros(6400))
