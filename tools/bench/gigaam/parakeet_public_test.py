"""Offline screen scoring fixtures."""

import unittest

from parakeet_public import score


class Scores(unittest.TestCase):
    def test_blank(self):
        self.assertEqual(score(["a", "b"], []), (2, 2, False, False, True))

    def test_keeps_repeated_words(self):
        self.assertEqual(score(["a", "a", "b"], ["a", "b"]), (1, 1, True, True, False))

    def test_reject_empty_reference(self):
        with self.assertRaises(ValueError):
            score([], ["a"])


if __name__ == "__main__":
    unittest.main()
