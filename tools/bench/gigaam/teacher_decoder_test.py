"""Small input checks for sequence distillation."""

import unittest
from unittest.mock import Mock

import numpy as np
from teacher_decoder import aligned, label


class TeacherDecoderTest(unittest.TestCase):
    def test_ctc_alignment_capacity(self):
        self.assertFalse(aligned("", 10))
        self.assertFalse(aligned("aa", 2))
        self.assertTrue(aligned("aa", 3))
        self.assertTrue(aligned("aba", 3))

    def test_new_teacher_state_per_utterance(self):
        rec = Mock()
        x = np.zeros(16000, dtype=np.float32)
        a, b = Mock(), Mock()
        a.result.text = "Echo, echo!"
        b.result.text = "ABC."
        rec.create_stream.side_effect = [a, b]
        self.assertEqual(label(rec, x), "echo echo")
        self.assertEqual(label(rec, x), "abc")
        for s in (a, b):
            s.accept_waveform.assert_called_once_with(16000, x)
        self.assertEqual(rec.decode_stream.call_count, 2)
