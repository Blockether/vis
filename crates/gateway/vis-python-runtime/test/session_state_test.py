"""Checkpoint identity and omissions."""

import ast
import collections
import datetime
import decimal
import fractions
import random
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

import session_eval  # noqa: E402
import session_source  # noqa: E402
import session_state  # noqa: E402


def round_trip(namespace, definitions=()):
    omissions = []
    data = b"".join(
        session_state.capture(namespace, set(), 4096, omissions, 4096, definitions)
    )
    return session_state.restore(data, set()), omissions


def restart(source):
    """The session after `source` and a restart, and the names that were not saved."""
    fixed = {"__name__", "__builtins__"}
    before, after = ({"__name__": "__vis_session__"} for _ in range(2))
    tracked, again, omissions = {}, {}, []
    exec(compile(source, "<block>", "exec", dont_inherit=True), before)
    session_eval.record(before, tracked, ast.parse(source), source, "<block>", fixed)
    data = b"".join(
        session_state.capture(before, fixed, 1 << 20, omissions, 4096, tracked)
    )

    def declare(definitions):
        session_eval.restore_definitions(after, definitions, fixed, again)
        return after

    after.update(session_state.restore(data, fixed, declare)[0])
    return after, [item["name"] for item in omissions]


# Each case has a block, and a check that is true before and after a restart.
CASES = {
    "undecodable text": (
        "x = ['\\udcff']; d = {'\\udcff': 1}",
        "x == ['\\udcff'] and d == {'\\udcff': 1}",
    ),
    "undecodable path": (
        "from pathlib import Path\nx = Path('a\\udcff')",
        "str(x) == 'a\\udcff'",
    ),
    "deep list": (
        "x = []\nfor _ in range(60): x = [x]",
        "str(x) == '[' * 61 + ']' * 61",
    ),
    "deep and shared": (
        "a = x = [1]\nfor _ in range(60): x = [x]\ny = x",
        "x is y and a == [1]",
    ),
    "cycle": ("x = []; x.append((x,))", "x[0][0] is x"),
    "renamed fields": (
        "from collections import namedtuple\nP = namedtuple('P', 'a class', rename=True)\nx = P(1, 2)",
        "x._1 == 2 and type(x) is P",
    ),
    "unnamed namedtuple": (
        "from collections import namedtuple\nx = namedtuple('Q', 'a b')(1, [2])",
        "x.b == [2] and type(x).__name__ == 'Q'",
    ),
    "typed namedtuple": (
        "from typing import NamedTuple\nclass R(NamedTuple):\n    a: int\n    b: str = 'z'\nx = [R(1)]",
        "x[0].b == 'z' and type(x[0]) is R",
    ),
    "dataclass": (
        "from dataclasses import dataclass\n@dataclass(frozen=True)\nclass D:\n    a: int\nx = {D(1): 'v'}",
        "x[D(1)] == 'v'",
    ),
    "enum": (
        "from enum import Enum\nclass E(Enum):\n    A = 1\nx = [E.A]",
        "x[0] is E.A",
    ),
    "list subclass": (
        "class L(list):\n    pass\nx = L([1]); x.tag = 2",
        "type(x) is L and x == [1] and x.tag == 2",
    ),
    "recursion in a method": (
        "class N:\n    def __init__(self): self.me = self\nx = N()",
        "x.me is x",
    ),
    "used iterator": ("x = iter([1, 2, 3]); next(x)", "x.__length_hint__() == 2"),
    "open position": (
        "import io\nx = io.StringIO('ab'); x.read(1)",
        "x.tell() == 1 and x.getvalue() == 'ab'",
    ),
    "random state": (
        "import random\nx = random.Random(5); s = x.getstate()",
        "x.getstate() == s",
    ),
}


class CheckpointTest(unittest.TestCase):
    def test_values_are_the_same_after_a_restart(self):
        for label, (source, check) in CASES.items():
            with self.subTest(label):
                after, omitted = restart(source)
                self.assertEqual(omitted, [])
                self.assertTrue(eval(check, after))

    def test_failing_code_of_a_value_costs_only_its_rows(self):
        for label, method in {
            "exit on read": "def __setstate__(self, s): raise SystemExit(3)",
            "hash on read": "def __hash__(self): return hash(self.a)\n    def __setstate__(self, s): pass",
        }.items():
            with self.subTest(label):
                after, _ = restart(
                    f"class K:\n    def __init__(self): self.a = 1\n    {method}\n"
                    "k = K(); x = {k: 1} if '__hash__' in K.__dict__ else k\ny = {k} if x is not k else k\nkept = 1"
                )
                self.assertEqual(after["kept"], 1)
                self.assertNotIn("x", after)
                self.assertNotIn("y", after)

    def test_a_subclass_of_an_unsaved_class_never_becomes_plain(self):
        after, omitted = restart(
            "def make():\n    class L(list):\n        pass\n    return L([1])\nx = make(); kept = 1"
        )
        self.assertEqual(omitted, ["x"])
        self.assertNotIn("x", after)
        self.assertEqual(after["kept"], 1)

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
                name: session_source.named_class(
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

    def test_an_unchanged_value_is_not_encoded_again(self):
        row = {"path": "a", "tags": ["x"]}
        namespace = {"rows": [row, (1, [2])], "same": {"k": {1, 2}}, "n": 0}
        kept = {}

        def save():
            with mock.patch.object(
                session_state, "encode", wraps=session_state.encode
            ) as encode:
                lines = list(
                    session_state.capture(namespace, set(), 4096, [], 4096, kept=kept)
                )
            fresh = session_state.capture(namespace, set(), 4096, [], 4096)
            self.assertEqual(lines, list(fresh))
            return encode.call_count

        self.assertGreater(save(), 10)
        self.assertEqual(save(), 0)
        namespace["n"] = 1
        self.assertEqual(save(), 1)
        # A change below the value itself, and one that keeps the sizes.
        row["tags"].append("y")
        self.assertGreater(save(), 1)
        row["path"] = "b"
        self.assertGreater(save(), 1)
        # An earlier line has the list of a later one now.
        namespace["n"] = namespace["same"]
        namespace["rows"].append(namespace["same"])
        save()
        del namespace["rows"]
        save()
        namespace["n"] = lambda: 1
        list(session_state.capture(namespace, {"same"}, 4096, [], 4096, kept=kept))
        self.assertEqual(kept, {})

    def test_a_kept_line_ends_when_its_class_gets_a_name(self):
        class Result(dict):
            """A class of a library: its items are plain data until the session names it."""

        namespace, kept = {"r": Result(exit=0)}, {}
        tracked = {"Result": ("import", "from lib import Result", lambda: Result)}
        for _ in range(2):
            lines = list(
                session_state.capture(namespace, set(), 4096, [], 4096, kept=kept)
            )
            self.assertEqual(lines, [b'["r",["dict",[["exit",0]]]]\n'])
        namespace["Result"] = Result
        _, line = session_state.capture(
            namespace, set(), 4096, [], 4096, tracked, kept=kept
        )
        self.assertIn(b"pickle", line)

    def test_a_kept_value_that_cannot_be_read_costs_only_its_own_name(self):
        class Rows(list):
            closed = False

            def __iter__(self):
                if self.closed:
                    raise ValueError("closed")
                return super().__iter__()

        namespace, kept = {"rows": Rows([1]), "n": 1}, {}
        list(session_state.capture(namespace, set(), 4096, [], 4096, kept=kept))
        namespace["rows"].closed = True
        omissions = []
        lines = list(
            session_state.capture(namespace, set(), 4096, omissions, 4096, kept=kept)
        )
        self.assertEqual(lines, [b'["n",1]\n'])
        self.assertEqual(omissions, [{"name": "rows", "reason": "closed"}])

    def test_a_container_over_a_limit_is_not_copied(self):
        long = {"zeros": [0] * 5000, "map": dict.fromkeys(range(5000))}
        many = {"zeros": [0] * 1000, "map": dict.fromkeys(range(600))}
        for namespace, nodes in ((long, session_state.NODES), (many, 500)):
            with (
                mock.patch.object(session_state, "_items") as items,
                mock.patch.object(session_state, "NODES", nodes),
            ):
                _, omissions = round_trip(namespace)
            self.assertEqual([item["name"] for item in omissions], ["zeros", "map"])
            items.assert_not_called()

    def test_a_mapping_with_its_own_items_is_saved_by_them(self):
        class First(dict):
            def items(self):
                return [(key, value[0]) for key, value in super().items()]

        (values, _), _ = round_trip({"x": First(a=[1, 2])})
        self.assertEqual(values, {"x": {"a": 1}})

    def test_a_long_text_has_no_second_copy(self):
        kept = {}
        with mock.patch.object(session_state, "TEXT_BYTES", 20):
            namespace = {"text": "x" * 20, "rows": ["x" * 20], "n": 1}
            list(session_state.capture(namespace, set(), 4096, [], 4096, kept=kept))
        self.assertEqual(list(kept), ["rows", "n"])

    def test_kept_lines_give_the_same_state_as_a_new_capture(self):
        module = {"__name__": "guest"}
        source = "class Box:\n    pass\n\n\nclass Rows(list):\n    pass\n"
        exec(source, module)
        module["Pair"] = collections.namedtuple("Pair", "a b", module="guest")
        lib = {
            name: type(name, (base,), {}) for name, base in (("L", list), ("D", dict))
        }
        tracked = {
            name: ("import", f"from lib import {name}", lambda kind=kind: kind)
            for name, kind in lib.items()
        }
        plain = [None, True, 1, 1.5, 2**70, "a", b"x", "\udc80", float("nan")]

        def make(chance, pool, depth=0):
            kind = chance.randrange(16)
            if depth > 5 or kind < 4:
                return chance.choice([*plain, re.compile("x"), module["Pair"]])
            if kind < 7 and pool:
                return chance.choice(pool)
            items = [make(chance, pool, depth + 1) for _ in range(chance.randrange(4))]
            if kind == 13:
                # Around the depth limit, where plain data becomes a pickle.
                for _ in range(chance.choice([3, 22, 26])):
                    items = [items]
            value = {
                8: lambda: dict(zip(["k", 1, (1, 2)], items, strict=False)),
                9: lambda: tuple(items),
                10: lambda: {1, chance.choice("abc")},
                11: lambda: module["Rows"](items),
                12: lambda: module["Pair"](items, 1),
                14: lambda: lib["L"](items),
                15: lambda: lib["D"](enumerate(items)),
            }.get(kind, lambda: items)()
            pool.append(value)
            return value

        def change(chance, namespace, pool):
            value = make(chance, pool)
            target = chance.choice([namespace, *pool])
            if target is namespace:
                namespace[chance.choice("abcdefgh")] = value
            elif isinstance(target, dict):
                target[chance.choice(["k", 1])] = value
            elif isinstance(target, set):
                target ^= {chance.choice("abc")}
            elif isinstance(target, list):
                target[: chance.randrange(2)] = [value]

        for seed in range(300):
            chance = random.Random(seed)
            limit = chance.choice([1 << 20, 600])
            namespace, pool, kept, bounds = {"__name__": "guest"}, [], {}, ({}, {})
            for step in range(8):
                for _ in range(chance.randrange(4)):
                    change(chance, namespace, pool)
                namespace.pop(chance.choice("abcdefghijklmnop"), None)
                if chance.randrange(4) == 0:
                    name = chance.choice("LD")
                    if namespace.pop(name, None) is None:
                        namespace[name] = lib[name]
                results = []
                for bound, lines in zip(bounds, ({}, kept), strict=True):
                    omissions = []
                    state = session_state.capture(
                        namespace,
                        set(),
                        limit,
                        omissions,
                        1 << 20,
                        tracked,
                        bound,
                        lines,
                    )
                    results.append((list(state), omissions))
                self.assertEqual(results[0], results[1], (seed, step))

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
