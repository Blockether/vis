"""Checkpoint identity and omissions."""

import ast
import collections
import datetime
import decimal
import fractions
import re
import sys
import types
import unittest
import uuid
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

    # User report: only plain data came back, although pickle can save much more.
    def test_common_values_keep_their_type(self):
        namespace = {
            "moment": datetime.datetime(2026, 1, 2, tzinfo=datetime.UTC),
            "delta": datetime.timedelta(1),
            "price": decimal.Decimal("1.50"),
            "third": fractions.Fraction(1, 3),
            "ident": uuid.UUID(int=1),
            "regex": re.compile("a+"),
            "span": range(3),
            "wave": 1j,
            "endless": float("inf"),
            "buffer": bytearray(b"x"),
            "count": collections.Counter("aab"),
            "groups": collections.defaultdict(list, {"a": [1]}),
            "recent": collections.deque([1], maxlen=3),
            "space": types.SimpleNamespace(a=1),
            "rows": [{"when": datetime.date(2026, 1, 2)}],
        }
        (values, _), omissions = round_trip(namespace)
        self.assertEqual(omissions, [])
        self.assertEqual(values, namespace)
        for name, value in namespace.items():
            self.assertIs(type(values[name]), type(value), name)
        self.assertEqual(values["recent"].maxlen, 3)
        self.assertEqual(values["groups"]["new"], [])

    def test_pickled_values_share_their_parts_with_other_rows(self):
        items = [1]
        space = types.SimpleNamespace(items=items)
        (values, _), omissions = round_trip({"items": items, "a": space, "b": [space]})
        self.assertEqual(omissions, [])
        self.assertIs(values["a"].items, values["items"])
        self.assertIs(values["b"][0], values["a"])

    def test_unreadable_pickle_costs_only_the_rows_that_use_it(self):
        gone = types.SimpleNamespace(a=1)
        shared = [gone]
        omissions = []
        data = b"".join(
            session_state.capture(
                {"a": shared, "b": shared, "c": {"x": gone}, "kept": uuid.UUID(int=1)},
                set(),
                4096,
                omissions,
                4096,
            )
        )
        self.assertEqual(omissions, [])
        with mock.patch.object(types, "SimpleNamespace", None):
            values, _ = session_state.restore(data, set())
        self.assertEqual(values, {"kept": uuid.UUID(int=1)})

    # User decision: a namedtuple and a regex match come back as they were.
    def test_namedtuple_and_match_keep_their_type(self):
        Point = collections.namedtuple("Point", "x y", defaults=(0,))
        Point.__module__ = "__vis_session__"
        found = re.compile("(b)(c)?").search("abc", 1)
        namespace = {"Point": Point, "p": Point(1), "rows": [Point(1, 2)], "m": found}
        omissions = []
        data = b"".join(session_state.capture(namespace, set(), 4096, omissions, 4096))
        self.assertEqual(omissions, [])

        def declare(definitions):
            return {
                name: session_state.named_class(
                    ast.parse(text).body[0], "__vis_session__"
                )
                for name, text in definitions
            }

        values, definitions = session_state.restore(data, set(), declare)
        self.assertEqual([name for name, _ in definitions], ["Point"])
        self.assertEqual((values["p"].x, values["p"].y), (1, 0))
        self.assertIs(type(values["p"]), type(values["rows"][0]))
        self.assertEqual(values["m"].regs, found.regs)
        self.assertEqual(values["m"].groups(), ("b", "c"))

    def test_a_pickle_over_its_limit_is_not_saved_and_not_read(self):
        big = types.SimpleNamespace(a="x" * 400)
        with mock.patch.object(session_state, "PICKLE_BYTES", 200):
            (values, _), omissions = round_trip({"big": big, "kept": 1})
        self.assertEqual([item["name"] for item in omissions], ["big"])
        self.assertEqual(values, {"kept": 1})
        data = b"".join(
            session_state.capture({"big": big, "k": 1}, set(), 4096, [], 4096)
        )
        with mock.patch.object(session_state, "PICKLE_BYTES", 200):
            self.assertEqual(session_state.restore(data, set())[0], {"k": 1})

    def test_the_newest_pickles_stay_when_not_all_fit(self):
        def space():
            return types.SimpleNamespace(a="x" * 400)

        namespace, bound = {"old": space(), "again": space(), "n": 1}, {}
        with mock.patch.object(session_state, "PICKLES_BYTES", 1000):
            list(session_state.capture(namespace, set(), 9999, [], 4096, bound=bound))
            namespace["old"] = space()
            namespace["new"] = space()
            omissions = []
            data = b"".join(
                session_state.capture(
                    namespace, set(), 9999, omissions, 4096, bound=bound
                )
            )
        self.assertEqual([item["name"] for item in omissions], ["again"])
        self.assertEqual(
            list(session_state.restore(data, set())[0]), ["old", "n", "new"]
        )

    def test_live_resources_are_omitted(self):
        with open(__file__, encoding="utf-8") as handle:
            (values, _), omissions = round_trip(
                {"file": handle, "lazy": (i for i in [1]), "fun": lambda: 1, "kept": 1}
            )
        self.assertEqual(values, {"kept": 1})
        self.assertEqual([item["name"] for item in omissions], ["file", "lazy", "fun"])

    def test_names_row_of_an_earlier_release_is_skipped(self):
        data = b'["kept",1]\n{"lost":["handle"]}\n'
        self.assertEqual(session_state.restore(data, set()), ({"kept": 1}, []))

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
            {"a": a, "bad": [a, b, s, lambda: 1], "b": b, "s": s, "x": (a, b, s)}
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
