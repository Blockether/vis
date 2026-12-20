"""Small binary fixtures and paired speech checks for compact exports."""

import tempfile
import unittest
from pathlib import Path

import numpy as np
from compact import passes, score
from compact_export import export
from ffn import ENTRY, HEADER, read_directory


class CompactTest(unittest.TestCase):
    def test_quality_gate(self):
        ref = ["word", "end"]

        def result(text, at=200):
            return score(([(5000, text)], at, 2), ref)

        base = result("word x end")
        self.assertTrue(passes(base, result("word end")))
        for other in (
            result("x end"),
            result("word x"),
            result("word x y end"),
            result("word end", 201),
            result("word end", -1),
            result("", None),
        ):
            self.assertFalse(passes(base, other))

    def test_pack(self):
        with tempfile.TemporaryDirectory() as folder:
            source = Path(folder) / "base"
            dest = Path(folder) / "compact"
            a = np.arange(-16, 16, dtype="<f4").reshape(2, 16)
            a[1] = 0
            names = (b"raw.whh", b"e2e.whh", b"e2e.gx")
            with source.open("wb") as out:
                out.write(HEADER.pack(b"TSTT", 4, len(names), *([0] * 16)))
                for i, name in enumerate(names):
                    out.write(
                        ENTRY.pack(
                            name, 0, 2, 2, 16, 1, 1, 0, 0, 512 + 128 * i, 128, 0, 0
                        )
                    )
                out.seek(512)
                out.write(a.tobytes() * len(names))
            export(source, dest)
            with dest.open("rb") as f:
                _, entries = read_directory(f)
                self.assertEqual([e[1] for e in entries], [1, 1, 0])
                for e in entries[:2]:
                    self.assertEqual(e[7], 16)
                    f.seek(e[-4])
                    w = np.frombuffer(f.read(e[-3]), "i1").reshape(a.shape)
                    f.seek(e[-2])
                    s = np.frombuffer(f.read(e[-1]), "<f4")
                    self.assertTrue((s > 0).all())
                    np.testing.assert_allclose(w * s[:, None], a, atol=8 / 127)
                f.seek(entries[2][-4])
                self.assertEqual(f.read(entries[2][-3]), a.tobytes())
            with self.assertRaises(FileExistsError):
                export(source, dest)
            with self.assertRaises(ValueError):
                export(dest, Path(folder) / "other")
