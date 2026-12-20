"""Small teacher and student fixtures. Run from this directory."""

import unittest

import numpy as np
from distill import fit


class Distillation(unittest.TestCase):
    def test_reconstruct_correlated_channel(self):
        x = np.array([[1, 1, 0], [0, 0, 2], [2, 2, 0], [0, 0, 1]], dtype=np.float32)
        w = np.array([[1, 0.4, 0], [0, 0, 1]], dtype=np.float32)
        b = np.array([0.5, -1], dtype=np.float32)
        target = x @ w.T + b
        errors = []
        for flag in (False, True):
            keep, q, scale = fit(x, target, w, b, 2, flag)
            np.testing.assert_array_equal(keep, [0, 2])
            self.assertEqual(q.dtype, np.int8)
            errors.append(
                np.linalg.norm(x[:, keep] @ (q * scale[:, None]).T + b - target)
            )
        self.assertLess(errors[1], errors[0] * 0.1)
