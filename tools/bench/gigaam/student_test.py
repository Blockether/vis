"""Small algebra and layout checks for the student exporter."""

import unittest

import numpy as np
from student import DEPTH, KEEP, fit, passes


class StudentTest(unittest.TestCase):
    def test_gate_rejects_empty_output_and_lost_start(self):
        ref = [(1, True, 900, 2, ["a"])]
        self.assertTrue(passes(ref, ref))
        self.assertFalse(passes(ref, [(1, False, 330, 1, ["b"])]))
        self.assertFalse(passes(ref, [(1, False, float("inf"), 1, [])]))

    def test_order_and_endpoints(self):
        self.assertEqual(sum(map(len, KEEP)), 16)
        for n, ids in zip(DEPTH, KEEP, strict=True):
            self.assertEqual(tuple(sorted(set(ids))), ids)
            self.assertEqual((ids[0], ids[-1]), (0, n - 1))

    def test_projection_moves_toward_teacher(self):
        x = np.eye(4, dtype=np.float32)
        y = np.array([[1, 0], [0, 2], [0, 0], [1, 1]], dtype=np.float32)
        q, s = fit(x, y, np.zeros((2, 4), dtype=np.float32))
        self.assertEqual(q.dtype, np.int8)
        out = x @ (q * s[:, None]).T
        self.assertLess(np.linalg.norm(out - y), 0.12 * np.linalg.norm(y))
        with self.assertRaisesRegex(ValueError, "Unpaired"):
            fit(x, y[:3], q)
