"""Regression cases for the causal first-output metric."""

import unittest

from tools.bench.gigaam.early_report import score


class EarlyScoreTest(unittest.TestCase):
    def measure(self, events, base):
        return score([(320, "auto", "en", 0, "word", events, base)], (2, 0, 1))

    def test_bad_first_attempt_stays_wrong_after_correction(self):
        result = self.measure([(300, 1, 1, "z"), (400, 1, 1, "wo")], (500, "word"))
        self.assertEqual(result, (300, 0, 0, 1, 1, 0, 1, 0))

    def test_native_wins_same_feed(self):
        result = self.measure([(500, 1, 1, "z")], (500, "wo"))
        self.assertEqual(result, (500, 1, 1, 0, 0, 0, 0, 0))

    def test_before_speech_never_counts_as_timely(self):
        result = self.measure([(-10, 1, 1, "w")], (200, "word"))
        self.assertEqual(result[2], 0)
        self.assertEqual(result[5], 1)

    def test_blank_does_not_count(self):
        result = self.measure([], None)
        self.assertEqual(result, (float("inf"), 0, 0, 0, 0, 0, 0, 1))
