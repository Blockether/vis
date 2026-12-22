import csv
import json
import struct
import tempfile
import unittest
import wave
from pathlib import Path

import mlx.core as mx
from export import export, pack
from prepare import digest, prepare


class Pipeline(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)

    def test_splits(self):
        root = self.root
        conf = root / "conf/voxcpm_v2"
        conf.mkdir(parents=True)
        keys = "pretrained_path train_manifest val_manifest save_path tensorboard"
        (conf / "voxcpm_finetune_lora.yaml").write_text(
            "".join(k + ": null\n" for k in keys.split())
        )
        anchor = root / "anchor"
        anchor.write_bytes(b"test")
        rows = []
        for i in range(4):
            path = root / f"{i}.wav"
            with wave.open(str(path), "wb") as w:
                w.setparams((1, 2, 48000, 0, "NONE", "NONE"))
                w.writeframes(struct.pack("<h", i + 1) * 100)
            rows.append(
                [
                    i,
                    path.name,
                    ("pl", "en")[i % 2],
                    ("train", "val")[i // 2],
                    i,
                    digest(anchor),
                    "yes",
                ]
            )

        def build(folder):
            table = root / "clips.csv"
            with table.open("w") as f:
                writer = csv.writer(f)
                writer.writerow(
                    "text audio lang split group anchor_sha256 approved".split()
                )
                writer.writerows(rows)
            prepare(table, anchor, root, root, root / folder)

        build("run")
        self.assertEqual(len((root / "run/train.jsonl").read_text().splitlines()), 2)
        for column, value in [
            (0, "0!"),
            (1, "0.wav"),
            (2, "pl"),
            (4, 0),
            (5, "x"),
            (6, "no"),
        ]:
            old = rows[-1][column]
            rows[-1][column] = value
            with self.assertRaises(ValueError):
                build("bad")
            rows[-1][column] = old

    def test_merge_and_reject_wrong_base(self):
        root = self.root
        key = "base_lm.q_proj"
        weight = mx.arange(128).reshape((2, 64)).astype(mx.bfloat16)
        mx.save_safetensors(str(root / "model.safetensors"), {key + ".weight": weight})
        config = {
            "enable_lm": True,
            "enable_dit": False,
            "r": 1,
            "alpha": 2,
            "target_modules_lm": ["q_proj"],
        }
        (root / "lora_config.json").write_text(json.dumps({"lora_config": config}))
        mx.save_safetensors(
            str(root / "lora_weights.safetensors"),
            {key + ".lora_A": mx.ones((1, 64)), key + ".lora_B": mx.ones((2, 1))},
        )
        header = struct.pack("<8sI16I", b"TSTTVOX2", 3, *([0] * 16))
        contents = b""
        for suffix, data in pack(weight):
            header += struct.pack(
                "<64s8I4Q",
                (key + "." + suffix).encode(),
                *([0] * 8),
                76 + 384 + len(contents),
                len(data),
                0,
                0,
            )
            contents += data
        (root / "VOX2.header").write_bytes(header)
        runtime = root / "VOX2.tstt"
        runtime.write_bytes(header + contents)
        export(root, root, root, root / "out")
        expected = b"".join(v for _, v in pack((weight + 2).astype(mx.bfloat16)))
        self.assertEqual((root / "out/VOX2.tstt").read_bytes(), header + expected)
        self.assertEqual(runtime.read_bytes(), header + contents)
        runtime.write_bytes(header + bytes(len(contents)))
        with self.assertRaisesRegex(ValueError, "Q4 base mismatch"):
            export(root, root, root, root / "bad")
        self.assertFalse((root / "bad").exists())
