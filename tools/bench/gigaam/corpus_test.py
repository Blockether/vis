"""Corpus gates on in-memory fixtures."""

import io
import unittest

import numpy as np
import soundfile as sf
from corpus import record, validate


class Corpus(unittest.TestCase):
    def test_leakage(self):
        a = {"group": "a", "sha256": "x", "text": "Go, go!", "split": "train"}
        b = {"group": "b", "sha256": "y", "text": "Stay", "split": "dev"}
        validate([a, b])
        for key, val in [("group", "a"), ("sha256", "x"), ("text", "go GO")]:
            with (
                self.subTest(key=key),
                self.assertRaisesRegex(ValueError, "Cross-split"),
            ):
                validate([a, {**b, key: val}])

    def test_repeated_training_sentence(self):
        a = {"group": "a", "sha256": "x", "text": "Hello", "split": "train"}
        validate([a, {**a, "sha256": "y"}])

    def wav(self, sr=16000, source="vis"):
        f = io.BytesIO()
        sf.write(f, np.full(320, 0.125), sr, format="WAV")
        f.seek(0)
        return record(f, source, "pl", "example.wav", None, "a", "go go", 10)

    def test_vis_is_dev(self):
        row = self.wav()
        self.assertEqual(
            (row["split"], row["label"], row["samples"]), ("dev", "approximate", 320)
        )
        self.assertEqual(row["sha256"], self.wav(source="fleurs")["sha256"])

    def test_rate(self):
        with self.assertRaisesRegex(ValueError, "16 kHz"):
            self.wav(sr=8000)
