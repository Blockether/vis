"""Small deterministic tests without a model download."""

import json
import tempfile
import unittest
import wave
from pathlib import Path

import torch

from tools.bench.gigaam.lab import dataset, edits, loss


class LabTest(unittest.TestCase):
    def test_loss_matches_all_paths_and_gradients(self):
        # Two labels at frames i <= j followed by a mandatory final blank.
        blank = torch.randn(3, 3, dtype=torch.double, requires_grad=True)
        label = torch.randn(3, 2, dtype=torch.double, requires_grad=True)
        paths = []
        for i in range(3):
            for j in range(i, 3):
                paths.append(
                    blank[:i, 0].sum()
                    + label[i, 0]
                    + blank[i:j, 1].sum()
                    + label[j, 1]
                    + blank[j:, 2].sum()
                )
        brute = -torch.logsumexp(torch.stack(paths), 0)
        actual = loss(blank, label)
        torch.testing.assert_close(actual, brute)
        for a, b in zip(
            torch.autograd.grad(brute, (blank, label)),
            torch.autograd.grad(actual, (blank, label)),
            strict=True,
        ):
            torch.testing.assert_close(a, b)

    def test_fastemit_scales_only_label_gradient(self):
        blank = torch.zeros(2, 2, requires_grad=True)
        label = torch.zeros(2, 1, requires_grad=True)

        def grad(weight):
            return torch.autograd.grad(loss(blank, label, fast=weight), (blank, label))

        b, labels = grad(0)
        bf, lf = grad(0.2)
        torch.testing.assert_close(b, bf)
        torch.testing.assert_close(labels * 1.2, lf)

    def test_delay_prefers_first_frame(self):
        label = torch.zeros(2, 1, requires_grad=True)
        loss(torch.zeros(2, 2), label, delay=0.1).backward()
        self.assertLess(label.grad[0].item(), label.grad[1].item())

    def test_repeat_is_a_deletion(self):
        self.assertEqual(edits(["go", "go"], ["go"]), 1)

    def test_split_leakage(self):
        with tempfile.TemporaryDirectory() as root:
            path = Path(root) / "clips.jsonl"
            rows = []
            for i, s in enumerate(("train", "dev", "test")):
                with wave.open(str(path.with_suffix(f".{i}.wav")), "wb") as w:
                    w.setparams((1, 2, 16000, 0, "NONE", ""))
                    w.writeframes(bytes([i, 0]) * 1600)
                rows.append(
                    {
                        "split": s,
                        "group": str(i),
                        "text": s,
                        "onset_ms": 0,
                        "audio": f"clips.{i}.wav",
                    }
                )
            for field in ("audio", "text", "group"):
                copy = [*rows[:2], {**rows[2], field: rows[0][field]}]
                path.write_text("\n".join(map(json.dumps, copy)))
                with self.assertRaisesRegex(ValueError, "Cross-split"):
                    dataset(path)
