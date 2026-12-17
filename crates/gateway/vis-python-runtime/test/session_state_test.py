"""Checkpoint omissions for state the data codec cannot preserve."""

import sys
import unittest
import weakref
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "resources/vis-python"))

import session_state  # noqa: E402


def round_trip(namespace, definitions=()):
    omissions = []
    data = b"".join(
        session_state.capture(namespace, set(), 4096, omissions, 4096, definitions)
    )
    return session_state.restore(data, set()), omissions


class CheckpointTest(unittest.TestCase):
    def test_mutable_alias_is_not_restored_as_an_independent_copy(self):
        a = b = [7]
        (values, _), omissions = round_trip({"a": a, "b": b, "c": [7]})
        self.assertEqual([item["name"] for item in omissions], ["b"])
        self.assertIn("alias", omissions[0]["reason"])
        self.assertEqual(values, {"a": [7], "c": [7]})

    def test_function_with_custom_attributes_is_not_replayed_as_plain(self):
        def f():
            return 7

        f.tag = "custom"
        definitions = {"f": ("function", "def f(): return 7", weakref.ref(f))}
        restored, omissions = round_trip({"f": f}, definitions)
        self.assertEqual([item["name"] for item in omissions], ["f"])
        self.assertIn("attributes", omissions[0]["reason"])
        self.assertEqual(restored, ({}, []))
        del f.tag
        self.assertEqual(round_trip({"f": f}, definitions)[1], [])
