"""Paired stream diagnostics. No audio or model required."""

import unittest
from dataclasses import replace

from scale import by_200, passes, score


class StreamBoundaries(unittest.TestCase):
    def test_by_200_excludes_early_and_missing(self):
        for delay in (-1, 201, float("inf")):
            self.assertFalse(by_200(delay))
        for delay in (0, 200):
            self.assertTrue(by_200(delay))

    def test_one_preview_per_feed(self):
        row = score([(330, "g"), (330, "gi"), (650, "gi by")], "go by", 130)
        self.assertFalse(row.prefix)
        self.assertFalse(row.start)
        self.assertTrue(row.end)
        self.assertEqual(row.first_ms, 200)
        self.assertEqual(row.stable_ms, float("inf"))

    def test_prefix_is_not_a_stable_word(self):
        row = score([(330, "g"), (650, "go"), (970, "go by")], "go by", 130)
        self.assertTrue(row.prefix)
        self.assertEqual(row.first_ms, 200)
        self.assertEqual(row.stable_ms, 520)

    def test_count_repeated_spaces_in_character_distance(self):
        row = score([(330, "go  by")], "go by", 0)
        self.assertEqual(row.char_edits, 1)
        self.assertEqual(row.word_edits, 0)

    def test_empty_misses_both_boundaries(self):
        row = score([], "go by", 100)
        self.assertTrue(row.empty)
        self.assertFalse(row.start or row.end)
        self.assertEqual(row.first_ms, float("inf"))
        self.assertFalse(passes(row, row))

    def test_reject_any_lost_boundary_or_regression(self):
        row = score([(330, "go by")], "go by", 130)
        self.assertTrue(passes(row, row))
        for field in ("start", "end", "prefix"):
            self.assertFalse(passes(row, replace(row, **{field: False})))
        for field in ("char_edits", "word_edits", "first_ms", "stable_ms"):
            self.assertFalse(passes(row, replace(row, **{field: 201})))
        self.assertFalse(passes(row, replace(row, first_ms=-1)))
