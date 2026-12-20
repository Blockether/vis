"""Small binary fixtures for the mixed TSTT packer."""

import tempfile
import unittest
from pathlib import Path

from tools.bench.gigaam.ffn import ENTRY, HEADER, pack, read_directory


def fixture(file, bits):
    names = [b"l0.1.in.w", b"l0.2.out.w", b"l0.qk.w"]
    with file.open("wb") as out:
        out.write(HEADER.pack(b"TSTT", 4, len(names), *([0] * 16)))
        for i, name in enumerate(names):
            offset = 512 + i * 128
            out.write(
                ENTRY.pack(
                    name,
                    1 if bits == 8 else 2,
                    2,
                    1,
                    16,
                    1,
                    1,
                    16,
                    0,
                    offset,
                    bits * 2,
                    offset + 64,
                    bits // 2,
                )
            )
        for i in range(len(names)):
            out.seek(512 + i * 128)
            out.write(bytes([bits + i]) * (bits * 2))
            out.seek(576 + i * 128)
            out.write(bytes([bits]) * (bits // 2))


class PackTest(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.root = Path(folder.name)
        self.q8 = self.root / "q8"
        self.q4 = self.root / "q4"
        fixture(self.q8, 8)
        fixture(self.q4, 4)

    def test_selected_payload_and_scale(self):
        for branch, precision in [
            ("1", [4, 8, 8]),
            ("2", [8, 4, 8]),
            ("both", [4, 4, 8]),
        ]:
            target = self.root / branch
            pack(self.q8, self.q4, target, branch)
            with target.open("rb") as file:
                _, entries = read_directory(file)
                for i, (entry, bits) in enumerate(zip(entries, precision, strict=True)):
                    self.assertEqual(entry[1], 1 if bits == 8 else 2)
                    file.seek(entry[-4])
                    self.assertEqual(
                        file.read(entry[-3]), bytes([bits + i]) * (bits * 2)
                    )
                    file.seek(entry[-2])
                    self.assertEqual(file.read(entry[-1]), bytes([bits]) * (bits // 2))

    def test_reject_invalid(self):
        data = self.q4.read_bytes()
        for bad in (
            b"",
            b"FAIL" + data[4:],
            data[:100],
            data[:-1],
            data.replace(b"l0.1", b"l1.1"),
        ):
            self.q4.write_bytes(bad)
            with self.assertRaises(ValueError):
                pack(self.q8, self.q4, self.root / "out", "both")
            self.assertFalse((self.root / "out").exists())
