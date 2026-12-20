import unittest

from gap_report import compare
from gap_test import word_count


class Audit(unittest.TestCase):
    def test_punctuation_is_not_speech(self):
        self.assertEqual(word_count([(1, "..."), (2, " !")]), 0)
        self.assertEqual(word_count([(1, "hel"), (2, "lo…")]), 1)

    def test_alignment(self):
        blank = {"start": 0, "end": 10, "events": []}
        filled = {**blank, "events": [[8, "one one"]]}
        teacher = {
            "start": 0,
            "end": 10,
            "words": [[1, 2, "one"], [3, 4, " one"], [9, 11, " two"]],
        }
        rows = [[blank], [filled], [teacher]]
        got = compare(rows, 10, True)
        self.assertEqual(got["candidate_matched"], 2)
        self.assertEqual(got["base_blank"], 1)
        self.assertEqual(got["candidate_blank"], 0)
        self.assertEqual(got["reference_words"], 2)
        with self.assertRaises(ValueError):
            compare(rows, 11, True)
        with self.assertRaises(ValueError):
            compare([*rows[:2], []], 10, True)
        self.assertEqual(compare([*rows[:2], []], 10, False)["samples"], 0)
        filled["start"] = 1
        with self.assertRaises(ValueError):
            compare(rows, 10, False)
