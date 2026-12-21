"""Small wire fixtures for the metadata-only reader."""

import unittest

from teacher_weights import fields, tensor


class Audit(unittest.TestCase):
    def test_packed_matches_unpacked(self):
        for dims in (b"\x08\x80\x08\x08\x02", b"\x0a\x03\x80\x08\x02"):
            record = dims + b"\x10\x02\x42\x01w\x4a\x03abc"
            self.assertEqual(tensor(record, 0, len(record)), ("w", 2, (1024, 2)))

    def test_truncated_payload(self):
        with self.assertRaises(ValueError):
            list(fields(b"\x42\x05w", 0, 3))

    def test_truncated_varint(self):
        with self.assertRaises(ValueError):
            list(fields(b"\x08\x80", 0, 2))

    def test_missing_type(self):
        with self.assertRaises(ValueError):
            tensor(b"\x42\x01w", 0, 3)
