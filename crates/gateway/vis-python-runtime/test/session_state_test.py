"""Checkpoint identity and omissions."""

import sys
import unittest
import weakref
from pathlib import Path
from unittest import mock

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
        self.assertEqual(omissions, [])
        self.assertIs(values["a"], values["b"])
        self.assertIsNot(values["a"], values["c"])
        self.assertEqual(values["a"], [7])

    # User report: a Path was gone after a restart of the worker.
    def test_paths_survive_alone_and_inside_containers(self):
        path = Path("/tmp/vis look")
        namespace = {"path": path, "rows": [path, {"home": path}], "keys": {path: 1}}
        (values, _), omissions = round_trip(namespace)
        self.assertEqual(omissions, [])
        self.assertEqual(values, namespace)
        self.assertIs(type(values["path"]), type(path))

    def test_lost_names_stay_known_until_they_are_set_again(self):
        def pass_on(namespace, lost=()):
            data = b"".join(
                session_state.capture(namespace, set(), 4096, [], 4096, lost=lost)
            )
            names = set()
            session_state.restore(data, set(), names)
            return names

        self.assertEqual(pass_on({"handle": object(), "kept": 1}), {"handle"})
        self.assertEqual(pass_on({"kept": 1}, {"handle"}), {"handle"})
        self.assertEqual(pass_on({"handle": 2}, {"handle"}), set())

    def test_nested_aliases_and_cycles_across_rows(self):
        items = []
        mapping = {"items": items}
        items.extend([mapping, mapping, items])
        (values, _), omissions = round_trip({"x": (items,), "y": mapping})
        self.assertEqual(omissions, [])
        restored = values["x"][0]
        self.assertIs(restored[0], values["y"])
        self.assertIs(restored[1], values["y"])
        self.assertIs(restored[2], restored)
        self.assertIs(values["y"]["items"], restored)

    def test_omitted_row_rolls_back_only_its_new_references(self):
        a, b, s = [], {}, {1}
        (values, _), omissions = round_trip(
            {"a": a, "bad": [a, b, s, object()], "b": b, "s": s, "x": (a, b, s)}
        )
        self.assertEqual([item["name"] for item in omissions], ["bad"])
        for name, value in zip("abs", values["x"], strict=True):
            self.assertIs(values[name], value)

    def test_value_over_the_node_limit_costs_only_its_own_name(self):
        rows = [1, 2]
        namespace = {"first": rows, "big": [0] * 20, "text": "x", "again": rows}
        with mock.patch.object(session_state, "NODES", 20):
            (values, _), omissions = round_trip(namespace)
        self.assertEqual([item["name"] for item in omissions], ["big"])
        self.assertIn("too complex", omissions[0]["reason"])
        self.assertEqual(values, {"first": rows, "text": "x", "again": rows})
        self.assertIs(values["first"], values["again"])

    def test_preorder_refs_skip_tuples_and_number_sets_separately(self):
        s, d = {1}, {}
        x = (s, [d])
        data = b"".join(
            session_state.capture({"x": x, "d": d, "s": s}, set(), 4096, [], 4096)
        )
        legacy = b'["x",["tuple",[["set",[1]],["list",[["dict",[]]]]]]]\n'
        self.assertEqual(session_state.restore(legacy, set()), ({"x": x}, []))
        self.assertEqual(data, legacy + b'["d",["ref",1]]\n["s",["setref",0]]\n')
        values, _ = session_state.restore(data, {"x"})
        self.assertEqual(values, {"d": d, "s": s})

    def test_reject_invalid_refs(self):
        for tag in ("ref", "setref"):
            for index in ("-1", "1", "false", "0.0"):
                with self.subTest(tag=tag, index=index), self.assertRaises(ValueError):
                    session_state.restore(
                        b'["x",["list",[["set",[]]]]]\n'
                        + f'["y",["{tag}",{index}]]\n'.encode(),
                        set(),
                    )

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
