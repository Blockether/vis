"""Small synthetic tests for teacher projection."""

import unittest

import numpy as np
from teacher_features import cosine, fit, pair


class ProjectionTest(unittest.TestCase):
    def test_alignment(self):
        a, b = pair(np.arange(10).reshape(5, 2), np.ones((3, 4)))
        np.testing.assert_array_equal(a, [[1, 2], [5, 6]])
        self.assertEqual(b.shape, (2, 4))
        with self.assertRaises(ValueError):
            pair(np.ones((8, 2)), np.ones((2, 4)))

    def test_matched_time(self):
        rng = np.random.default_rng(42)
        x = rng.normal(size=(64, 8))
        y = x @ rng.normal(size=(8, 5)) + 4
        mx, my, w = fit(x[:48], y[:48])
        z = (x[48:] - mx) @ w
        self.assertGreater(cosine(z, y[48:] - my), 0.99)
        self.assertLess(cosine(z, y[48:][::-1] - my), 0.5)
