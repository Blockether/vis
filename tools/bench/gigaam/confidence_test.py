"""Small, model-free checks for the word confidence benchmark."""

import math
import unittest

import numpy as np
from confidence import align, label, means, metrics, paired_ap, words
from confidence_audio import selected


class ConfidenceTest(unittest.TestCase):
    def test_scoring_unit_is_a_token_occurrence_not_a_letter(self):
        tokens = [
            ("[noise] Speaker 2: ", 0.0),
            ("D", 0.125),
            ("zie", 1.0),
            ("ń", 1.0),
            (",", 0.0),
            (" już", 0.8),
            ("! ...", 0.0),
        ]
        self.assertEqual(
            list(words(tokens)), [("dzień", [0.125, 1.0, 1.0]), ("już", [0.8])]
        )
        geom, arith, low, product = means([0.125, 1.0, 1.0])
        self.assertAlmostEqual(geom, 0.5)
        self.assertEqual((arith, low, product), (0.7083333333333334, 0.125, 0.125))
        self.assertEqual(means([0.0, 0.8]), (0.0, 0.4, 0.0, 0.0))
        with self.assertRaises(ValueError):
            list(words([("a", math.nan)]))

    def test_preserve_repeats_and_omit_scores_for_missing_words(self):
        row = {"ref": "Tak, tak, dobrze!", "tokens": [("Tak ", 0.9), ("źle", 0.1)]}
        edits = list(label(row))
        self.assertCountEqual([w["op"] for w in edits], ["D", "C", "S"])
        self.assertNotIn("scores", next(w for w in edits if w["op"] == "D"))
        self.assertEqual(edits[-1]["word"], "źle")
        self.assertEqual(align([], ["a"]), [("I", None, 0)])
        self.assertEqual(align(["a"], []), [("D", "a", None)])
        self.assertEqual([x[0] for x in align(["a", "b"], ["b", "a"])], ["S", "S"])

    def test_error_is_positive_and_budget_counts_scored_words(self):
        errors = np.array([1, 0, 1, 0])
        result = metrics(np.array([0.1, 0.2, 0.3, 1.0]), errors)
        self.assertAlmostEqual(result["ap"], (1 + 2 / 3) / 2)
        self.assertAlmostEqual(result["ece"], (0.1 + 0.8 + 0.3) / 4)
        self.assertAlmostEqual(result["brier"], (0.01 + 0.64 + 0.09) / 4)
        self.assertIsNone(metrics(np.ones(2), np.zeros(2, dtype=int))["ap"])

    def test_review_ties_use_expected_hits_and_ap_groups(self):
        errors = np.array([1, 0] * 50)
        tied = np.full(100, 0.5)
        for order in [errors, errors[::-1]]:
            result = metrics(tied, order)
            self.assertEqual(result["ap"], 0.5)
            self.assertEqual(result["ece"], 0.0)
            for k in (1, 5, 10):
                self.assertEqual(result[f"recall_{k}"], k / 100)
        ci = paired_ap(
            np.repeat([0, 1], 50), np.tile(tied[:, None], (1, 4)), errors, 20
        )
        self.assertEqual(ci["arithmetic"], [0.0, 0.0])

    def test_selection_is_independent_of_archive_order(self):
        self.assertEqual(selected("abcde", 3), selected("edcba", 3))
        with self.assertRaises(ValueError):
            selected(["x"], 2)
