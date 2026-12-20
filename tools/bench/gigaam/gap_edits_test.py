import unittest

from gap_edits import distance, measure


class GapEdits(unittest.TestCase):
    def test_distance(self):
        for a, b, expected in [
            ("", "abc", 3),
            ("abc", "", 3),
            ("kitten", "sitting", 3),
            ("a" * 130, "a" * 64 + "b" + "a" * 65, 1),
        ]:
            self.assertEqual(distance(a, b), expected)

    def test_delay_and_extra_words(self):
        rows = [
            ("one two", "one", "one two two two"),
            (" three", " two three", " three"),
        ]
        stats = measure(rows)
        self.assertEqual(stats["base_window_edits"], 2)
        self.assertEqual(stats["base_edits"], 0)
        self.assertEqual(stats["candidate_edits"], 2)
        self.assertEqual(stats["edit_worse"], 1)
        self.assertEqual(stats["edit_improved"], 1)

    def test_split_word(self):
        stats = measure([("hello", "hel", ""), ("", "lo", "...")])
        self.assertEqual(stats["base_edits"], 0)
        self.assertEqual(stats["candidate_edits"], 1)

    def test_paired_prefix(self):
        from gap_report import compare

        base = {"start": 0, "end": 10, "events": [[9, "one"]]}
        candidate = {**base, "events": [[9, "one two"]]}
        draft = {"start": 0, "end": 10, "words": [[1, 2, "one"], [9, 11, " two"]]}
        rows = [[base, base], [candidate], [draft]]
        plain = compare(rows, 20, False)
        measured = compare(rows, 20, False, edits=True)
        self.assertNotIn("base_edits", plain)
        self.assertEqual(plain, {key: measured[key] for key in plain})
        self.assertEqual(measured["base_edits"], 0)
        self.assertEqual(measured["candidate_edits"], 1)
