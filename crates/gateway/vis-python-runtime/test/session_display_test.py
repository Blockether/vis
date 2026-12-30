"""One tool result prints as a summary and reads as every field it holds."""

import base64
import contextlib
import copy
import inspect
import io
import json
import pickle
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "resources/vis-python"))

import session_bindings  # noqa: E402
import session_display  # noqa: E402
import session_processes  # noqa: E402
import session_state  # noqa: E402


def wire_bytes(value):
    """Show decoded bytes as the fixture writes them."""
    if isinstance(value, bytes):
        return {"__vis_bytes__": base64.b64encode(value).decode()}
    if isinstance(value, list):
        return [wire_bytes(item) for item in value]
    if isinstance(value, dict):
        return {key: wire_bytes(item) for key, item in value.items()}
    return value


PASSED = {
    "language": "python",
    "total": 128,
    "passed": 128,
    "failed": 0,
    "skipped": 0,
    "duration_ms": 1842,
    "failures": [],
    "is_passed": True,
}

FAILED = {
    "language": "python",
    "total": 128,
    "passed": 126,
    "failed": 2,
    "skipped": 1,
    "duration_ms": 1842,
    "is_passed": False,
    "failures": [
        {
            "test": "test_create_user",
            "path": "tests/users.py",
            "line": 42,
            "message": "Expected 201, got 500\n\nassert 500 == 201",
        },
        {
            "test": "test_delete_user",
            "path": "tests/users.py",
            "line": 87,
            "message": "Expected 204, got 403",
            "count": 2,
            "also": [
                {
                    "position": 3,
                    "test": "test_delete_admin",
                    "path": "tests/admins.py",
                    "line": 12,
                }
            ],
        },
    ],
    "output": "2 failed, 126 passed",
    "coverage": {
        "language": "python",
        "unit": "lines",
        "covered": 1204,
        "total": 1468,
        "files": [{"path": "src/users.py", "covered": 10, "total": 12, "gaps": [1, 2]}],
        "report": "coverage.json",
    },
}

LINT = {
    "language": "python",
    "files": 41,
    "errors": 3,
    "warnings": 0,
    "diagnostics": [
        {
            "path": "src/users.py",
            "line": 12,
            "column": 1,
            "level": "error",
            "rule": "F401",
            "message": "os imported but unused",
            "count": 3,
            "also": [
                {"position": 1, "path": "src/api.py", "line": 8, "column": 1},
                {"position": 2, "path": "src/auth.py", "line": 24, "column": 1},
            ],
        }
    ],
    "is_clean": False,
}

CLEAN = {
    "language": "python",
    "files": 41,
    "errors": 0,
    "warnings": 0,
    "diagnostics": [],
    "is_clean": True,
}

SYNTAX = {
    "language": "python",
    "files": 2,
    "diagnostics": [
        {
            "path": "src/broken.py",
            "line": 4,
            "column": 9,
            "level": "error",
            "rule": "",
            "message": "invalid syntax",
        }
    ],
    "is_clean": False,
}

FORMAT = {
    "language": "python",
    "changed": ["src/a.py", "src/b.py", "src/c.py"],
    "unchanged": ["src/d.py"],
    "source": "",
    "is_written": True,
    "lines_added": 12,
    "lines_removed": 4,
}


class BindingHelpTest(unittest.TestCase):
    def test_shell_exposes_its_callable_interface(self):
        shell = session_processes.shell
        self.assertIn("async def __call__", inspect.getsource(shell))
        self.assertEqual(inspect.getdoc(shell), inspect.getdoc(shell.__call__))
        self.assertEqual(inspect.signature(shell), inspect.signature(shell.__call__))

    def test_source_and_help_describe_the_selected_tool(self):
        def bind(doc):
            tool = {
                "id": "council.run",
                "path": ["council", "run"],
                "params": [
                    {"name": "tasks", "kind": "positional_or_keyword", "required": True}
                ],
                "doc": doc,
            }
            catalog = session_bindings.prepare([tool])
            return session_bindings.build(catalog, 1, lambda *args: args, {})[
                "council"
            ].run

        run = bind("Start children. Use after for dependencies.")
        other = bind("Different catalog.")
        source = inspect.getsource(run)
        self.assertIn("council.run(tasks)", source)
        self.assertIn("Use after", source)
        self.assertNotIn("grep", source)
        self.assertIn("Different catalog", inspect.getsource(other))
        self.assertEqual(run.__qualname__, "council.run")
        self.assertIn("Use after", inspect.getdoc(run))
        self.assertEqual(str(inspect.signature(run)), "(tasks)")
        self.assertEqual(run(["one"]), (1, "council.run", {"tasks": ["one"]}))


class PrintedTest(unittest.TestCase):
    def test_project_format_prints_sdk_text(self):
        raw = {"changed": ["a.py"], "unchanged": [], "text": "1 file changed"}
        result = session_display.result("py.format", raw)
        self.assertEqual(str(result), raw["text"])
        self.assertEqual(result, {"changed": ["a.py"], "unchanged": []})

    def test_flat_language_results_print_sdk_text_and_keep_fields(self):
        cases = [
            ("py.run_tests", PASSED, "passed", 128),
            ("java.check", LINT, "errors", 3),
            ("rust.build", {"language": "rust", "is_built": True}, "is_built", True),
            ("py.format_code", FORMAT, "changed", FORMAT["changed"]),
            ("py.repl_eval", {"language": "python", "value": "42"}, "value", "42"),
            ("py.repl_status", {"id": "demo", "state": "ready"}, "state", "ready"),
            ("rust.workspace", {"root": ".", "packages": []}, "root", "."),
        ]
        for tool, fields, key, expected in cases:
            with self.subTest(tool=tool):
                value = dict(fields, text="SDK summary\n" + "x" * 220 + "\n")
                result = session_bindings.result(tool, value)
                self.assertEqual(value["text"], str(result))
                self.assertEqual(value["text"], repr(result))
                self.assertFalse(hasattr(result, "text"))
                self.assertNotIn("text", result)
                self.assertEqual(expected, getattr(result, key))
                self.assertEqual(expected, result[key])
                self.assertEqual(fields, dict(result))
                self.assertEqual(fields, json.loads(json.dumps(result)))
                self.assertFalse(hasattr(result, "missing"))

    def test_flat_language_results_survive_pickle_and_checkpoint(self):
        value = dict(PASSED, text="")
        result = session_bindings.result("py.run_tests", value)
        restored = pickle.loads(pickle.dumps(result))
        self.assertEqual(PASSED, restored)
        self.assertEqual(128, restored.passed)
        self.assertEqual("", str(restored))
        encoded = session_state.encode(result, Budget())
        self.assertEqual("dict", encoded[0])
        self.assertEqual(PASSED, session_state.decode(encoded, Budget()))

    def test_an_edited_language_result_prints_its_live_fields(self):
        value = dict(PASSED, text="SDK summary")
        result = session_bindings.result("py.run_tests", value)
        result["passed"] = 127
        self.assertEqual("127 passed · 1.84s", str(result))
        self.assertEqual("127 passed · 1.84s", repr(result))
        self.assertEqual(dict(PASSED, passed=127), json.loads(json.dumps(result)))
        result["passed"] = 128
        self.assertEqual("SDK summary", str(result))
        result["text"] = "My summary"
        self.assertEqual("My summary", result["text"])
        self.assertNotEqual("My summary", str(result))

    def test_a_nested_edit_drops_the_stale_text(self):
        value = json.loads(json.dumps(dict(FAILED, text="SDK summary")))
        result = session_bindings.result("py.run_tests", value)
        result["failures"][0]["also"] = []
        self.assertNotIn("SDK summary", str(result))
        result = session_bindings.result(
            "rust.workspace",
            {"root": ".", "packages": [{"name": "a", "depth": -1}], "text": "1 crate"},
        )
        self.assertEqual("1 crate", str(result))
        result.packages[0]["depth"] = -2
        self.assertEqual(
            "{'root': '.', 'packages': [{'name': 'a', 'depth': -2}]}", str(result)
        )
        result.packages.append(result)
        self.assertIn("{...}", str(result))

    def test_every_mutator_drops_the_stale_text(self):
        edits = {
            "update": lambda row: row.update(root="b"),
            "merge": lambda row: row.__ior__({"root": "b"}),
            "pop": lambda row: row.pop("root"),
            "add": lambda row: row.setdefault("extra", None),
            "type": lambda row: row.update(size=True),
            "append": lambda row: row["packages"].append("a"),
        }
        for label, edit in edits.items():
            with self.subTest(label):
                value = {"root": ".", "packages": [], "size": 1, "text": "SDK"}
                result = session_bindings.result("rust.workspace", value)
                edit(result)
                fields = {key: result[key] for key in result if key != "text"}
                self.assertEqual(repr(fields), str(result))

    def test_cyclic_language_result_survives_pickle_and_deepcopy(self):
        result = session_bindings.result(
            "rust.workspace", {"root": ".", "packages": [], "text": "SDK"}
        )
        result["self"] = result
        for again in (pickle.loads(pickle.dumps(result)), copy.deepcopy(result)):
            self.assertIs(again["self"], again)
            self.assertNotEqual("SDK", str(again))

    def test_a_copy_of_an_edited_language_result_stays_live(self):
        value = dict(PASSED, text="SDK summary")
        result = session_bindings.result("py.run_tests", value)
        for again in (pickle.loads(pickle.dumps(result)), copy.deepcopy(result)):
            self.assertEqual("SDK summary", str(again))
            again["passed"] = 1
            self.assertEqual("1 passed · 1.84s", str(again))
        result["passed"] = 127
        for again in (pickle.loads(pickle.dumps(result)), copy.copy(result)):
            self.assertEqual(result, again)
            self.assertEqual("127 passed · 1.84s", str(again))

    def test_an_edited_check_prints_a_compact_summary(self):
        for tool in ("py.check", "py.lint_code"):
            with self.subTest(tool=tool):
                value = json.loads(json.dumps(dict(LINT, text="SDK summary")))
                result = session_bindings.result(tool, value)
                result["errors"] = 2
                self.assertEqual(
                    [
                        "41 files · 2 errors",
                        "error F401 os imported but unused ×3: "
                        "src/users.py:12:1, src/api.py:8:1, src/auth.py:24:1",
                    ],
                    str(result).splitlines(),
                )
                result["errors"] = 0
                self.assertEqual("41 files · 3 findings", str(result).splitlines()[0])
                result["diagnostics"] = []
                self.assertEqual("41 files · not clean", str(result))
                result["is_clean"] = True
                self.assertEqual("41 files · clean", str(result))

    def test_an_edited_format_prints_a_compact_summary(self):
        for tool in ("py.format_code",):
            with self.subTest(tool=tool):
                result = session_bindings.result(tool, dict(FORMAT, text="SDK"))
                result["changed"] = ["src/a.py"]
                self.assertEqual(
                    [
                        "1 changed · 1 unchanged · written · +12 -4 lines",
                        "changed: src/a.py",
                    ],
                    str(result).splitlines(),
                )
                bare = {"language": "python", "changed": ["a.py"], "unchanged": []}
                result = session_bindings.result(tool, dict(bare, text="SDK"))
                result["changed"] = []
                self.assertEqual("0 changed · 0 unchanged", str(result))

    def test_an_edited_build_prints_a_compact_summary(self):
        value = {
            "language": "rust",
            "target": "debug",
            "artifacts": [{"path": "target/app", "kind": "bin", "size_bytes": 2048}],
            "diagnostics": [],
            "errors": 0,
            "warnings": 0,
            "duration_ms": 1200,
            "output": "log\n" * 500,
            "is_built": True,
            "text": "SDK summary",
        }
        result = session_bindings.result("rust.build", value)
        result["duration_ms"] = 1300
        self.assertEqual(
            ["built · debug · 1 artifact · 1.30s", "target/app · bin · 2 KB"],
            str(result).splitlines(),
        )
        result.update(is_built=False, errors=1, artifacts=[])
        result["diagnostics"] = [
            {
                "path": "src/a.rs",
                "line": 4,
                "column": 2,
                "level": "error",
                "message": "mismatched types",
            }
        ]
        self.assertEqual(
            [
                "✗ not built · debug · 1 error · 1.30s",
                "error mismatched types: src/a.rs:4:2",
            ],
            str(result).splitlines(),
        )
        del result["is_built"]
        self.assertTrue(str(result).startswith("build · debug · 1 error"))

    def test_an_edited_language_result_stays_bounded(self):
        rows = [
            {
                "path": "x" * 400,
                "line": 1,
                "column": 1,
                "level": "error",
                "message": "m",
            }
        ] * 60
        files = [{"path": f"out/{n}", "kind": "lib"} for n in range(60)]
        cases = [
            ("py.check", dict(LINT, diagnostics=rows)),
            ("py.lint_code", dict(LINT, diagnostics=rows)),
            ("py.format", dict(FORMAT, changed=["x" * 40] * 60)),
            ("py.format_code", dict(FORMAT, changed=["x" * 40] * 60)),
            ("py.build", {"is_built": True, "artifacts": files, "diagnostics": rows}),
        ]
        for tool, fields in cases:
            with self.subTest(tool=tool):
                result = session_bindings.result(tool, dict(fields, text="SDK"))
                result["extra"] = "y" * 5000
                lines = str(result).splitlines()
                self.assertLessEqual(len(lines), session_display.MAX_LINES + 1)
                self.assertLessEqual(max(map(len, lines)), session_display.MAX_LINE)
        self.assertEqual("… 102 more diagnostics and artifacts in result", lines[-1])

    def test_an_edited_repl_prints_its_state(self):
        value = {"language": "python", "id": "demo", "state": "starting"}
        for tool in ("py.repl_start", "py.repl_status", "py.repl_connect"):
            with self.subTest(tool=tool):
                result = session_bindings.result(tool, dict(value, text="SDK"))
                result["state"] = "ready"
                self.assertEqual("python · demo · ready", str(result))
                result["detail"] = "stopped by user"
                self.assertEqual("python · demo · ready", str(result))
                del result["state"], result["detail"]
                self.assertEqual("python · demo", str(result))
                result["is_running"] = False
                self.assertEqual("python · demo · stopped", str(result))

    def test_flat_text_does_not_change_other_tools(self):
        cases = [
            ("show", {"language": "python"}),
            ("extension.show", {"language": "python"}),
            ("extension.check", {"status": "ready"}),
            ("extension.workspace", {"packages": []}),
            ("extension.repl_status", {"state": "ready"}),
        ]
        for tool, fields in cases:
            with self.subTest(tool=tool):
                value = dict(fields, text="this is data")
                self.assertIs(value, session_bindings.result(tool, value))

    def test_a_passing_run_prints_its_counts_and_time(self):
        result = session_bindings.result("py.run_tests", dict(PASSED))
        self.assertEqual("128 passed · 1.84s", repr(result))
        self.assertEqual("128 passed · 1.84s", str(result))
        self.assertEqual("128 passed · 1.84s", f"{result}")

    def test_a_failing_run_names_every_failure_and_the_coverage(self):
        result = session_bindings.result("py.run_tests", dict(FAILED))
        self.assertEqual(
            [
                "126 passed · 2 failed · 1 skipped · 1.84s",
                "✗ test_create_user tests/users.py:42: Expected 201, got 500",
                "✗ test_delete_user ×2 tests/users.py:87, tests/admins.py:12: "
                "Expected 204, got 403",
                "coverage 82% of 1468 lines · 2 gaps",
            ],
            repr(result).splitlines(),
        )

    def test_a_repeated_finding_shows_its_count_and_every_location(self):
        result = session_bindings.result("py.lint_code", dict(LINT))
        self.assertEqual(
            [
                "41 files · 3 errors",
                "error F401 os imported but unused ×3: "
                "src/users.py:12:1, src/api.py:8:1, src/auth.py:24:1",
            ],
            repr(result).splitlines(),
        )
        self.assertEqual(3, result["errors"])
        self.assertEqual(3, result["diagnostics"][0]["count"])

    def test_a_clean_lint_says_so(self):
        result = session_bindings.result("py.lint_code", dict(CLEAN))
        self.assertEqual("41 files · clean", repr(result))

    def test_syntax_counts_the_errors_it_found(self):
        result = session_bindings.result("py.check_syntax", dict(SYNTAX))
        self.assertEqual(
            ["2 files · 1 error", "error invalid syntax: src/broken.py:4:9"],
            repr(result).splitlines(),
        )

    def test_format_lists_what_it_changed(self):
        result = session_bindings.result("py.format_code", dict(FORMAT))
        self.assertEqual(
            [
                "3 changed · 1 unchanged · written · +12 -4 lines",
                "changed: src/a.py, src/b.py, src/c.py",
            ],
            repr(result).splitlines(),
        )

    def test_other_tools_answer_their_value_untouched(self):
        value = {"path": "src/a.py", "is_clean": True}
        self.assertIs(value, session_bindings.result("py.repl_status", value))
        self.assertIs(value, session_bindings.result("show", value))
        rows = ["not", "a", "map"]
        self.assertIs(rows, session_display.result("py.run_tests", rows))
        headless = {"passed": "many"}
        self.assertIs(headless, session_display.result("py.run_tests", headless))

    def test_every_contract_envelope_decodes_at_any_depth(self):
        # The same fixture checks every runtime, so no reserved key reaches the model.
        fixture = ROOT.parents[2] / "contract/fixtures/guest-envelopes.json"
        for case in json.loads(fixture.read_text())["cases"]:
            with self.subTest(case["name"]):
                out = io.StringIO()
                with contextlib.redirect_stdout(out):
                    if "error" in case:
                        with self.assertRaises(OSError) as raised:
                            session_bindings.checked(case["reply"])
                        error = raised.exception
                        self.assertEqual(case["error"]["kind"], type(error).__name__)
                        self.assertEqual(case["error"]["message"], str(error))
                        continue
                    value = session_bindings.checked(case["reply"])
                self.assertEqual(case["value"], wire_bytes(value))
                self.assertEqual(case["printed"], out.getvalue())

    def test_a_copy_keeps_the_mapping_and_the_summary(self):
        result = session_bindings.result("py.lint_code", dict(LINT))
        again = pickle.loads(pickle.dumps(result))
        self.assertEqual(LINT, again)
        self.assertEqual(repr(result), repr(again))

    def test_a_summary_crosses_as_an_argument(self):
        import session_peer

        result = session_bindings.result("py.run_tests", dict(PASSED))
        limits = {"args_bytes": 65536, "depth": 8}
        raw = session_peer.invoke_args({"result": result}, limits)
        self.assertEqual(dict(PASSED), json.loads(raw)["result"])

    def test_a_checkpoint_keeps_the_mapping(self):
        result = session_bindings.result("py.run_tests", dict(PASSED))
        encoded = session_state.encode(result, Budget())
        self.assertEqual("dict", encoded[0])
        self.assertEqual(PASSED, session_state.decode(encoded, Budget()))


FIXTURE = ROOT.parents[2] / "contract/fixtures/compact-results.json"

REPL_EVAL = {
    "language": "python",
    "id": "demo",
    "value": "4950",
    "output": "",
    "error": "",
    "repairs": [],
    "duration_ms": 3,
    "is_running": True,
}

REPL_SESSION = {
    "language": "python",
    "id": "demo",
    "directory": ".venv",
    "command": ["python"],
    "is_running": True,
    "detail": "",
}

ATTACHMENT = {
    "id": "a1",
    "filename": "demo.txt",
    "size": 12,
    "media_type": "text/plain",
}


class Budget:
    """The state codec's counter, without a limit."""

    maximum = 1 << 20

    def visit(self, depth):
        pass

    def charge(self, size):
        pass


def shell_task(snapshot):
    """A shell task over one snapshot, without a host."""

    class Task:
        def __init__(self):
            self.snapshot = snapshot
            self.pid = snapshot.get("pid")

        def collect(self):
            return ()

        is_live = staticmethod(session_processes._ShellTask.is_live)

        def text(self, stream):
            return snapshot.get(stream) or ""

    return session_processes.ShellTask(Task())


class ToolSummaryTest(unittest.TestCase):
    def test_a_failed_block_shows_the_fault_first(self):
        value = dict(REPL_EVAL, value="", error="NameError: no 'x'\n  line 3")
        self.assertEqual(
            ["✗ NameError: no 'x'", "    line 3"],
            repr(session_display.result("py.repl_eval", value)).splitlines(),
        )

    def test_a_repair_is_named(self):
        value = dict(REPL_EVAL, repairs=["missing closing parenthesis", "one more"])
        self.assertEqual(
            ["4950", "↳ repaired: missing closing parenthesis · one more"],
            repr(session_display.result("py.repl_eval", value)).splitlines(),
        )

    def test_a_block_that_returned_nothing_says_it_finished(self):
        value = dict(REPL_EVAL, value="", output="")
        self.assertEqual(
            "finished · 3ms", repr(session_display.result("py.repl_eval", value))
        )

    def test_a_repl_prints_its_state_and_where_it_runs(self):
        for tool in ("py.repl_start", "py.repl_status", "py.repl_connect"):
            with self.subTest(tool=tool):
                result = session_display.result(tool, dict(REPL_SESSION))
                self.assertEqual("python · demo · running · .venv", repr(result))
        stopped = dict(REPL_SESSION, is_running=False, detail="stopped by user")
        self.assertEqual(
            "python · demo · stopped by user · .venv",
            repr(session_display.result("py.repl_stop", stopped)),
        )

    def test_members_print_one_line_each(self):
        value = [
            {"session_id": "abc", "title": "Build", "state": "running"},
            {"session_id": "a2", "title": "", "state": "completed"},
        ]
        self.assertEqual(
            ["abc · running · Build", "a2 · completed"],
            repr(session_bindings.result("council.members", value)).splitlines(),
        )

    def test_a_record_shows_status_iterations_and_answer(self):
        value = [
            {
                "session_id": "a1",
                "status": "completed",
                "iterations_used": 42,
                "result": "Implemented compact prints.",
                "answer": "Done.",
                "error": None,
            },
            {"session_id": "a2", "status": "failed", "error": {"message": "boom"}},
        ]
        self.assertEqual(
            [
                "a1 · completed · 42 iterations",
                "result: Implemented compact prints.",
                "answer: Done.",
                "a2 · failed",
                "✗ boom",
            ],
            repr(session_display.result("council.record", value)).splitlines(),
        )

    def test_a_publication_names_its_message_and_targets(self):
        value = {
            "entry_id": 124,
            "thread_id": 7,
            "title": "Compact prints",
            "ping": ["a1", "a2", "a3"],
            "reply_required": True,
            "tasks": [],
        }
        result = session_display.result("council.publish", value)
        self.assertEqual(
            ["published #124 · thread 7 · pinged 3 · reply required", "Compact prints"],
            repr(result).splitlines(),
        )

    def test_wait_keeps_short_rows_after_list_comprehension(self):
        agent = {
            "id": "a1",
            "session_id": "dbd18112-70a2-45fd-bdfe-ff9c6061a8cc",
            "status": "completed",
            "iterations_used": 7,
            "answer": "First line\nSecond line",
            "result": "First line",
            "error": None,
        }
        raw = {
            "done": [0],
            "pending": [1],
            "outcomes": [{"state": "done", "value": agent}],
        }
        wait = session_bindings.result("task.wait", raw)
        row = wait["outcomes"][0]
        self.assertIn("✓ A1 · First line…", str(wait))
        self.assertIn("#1 running", str(wait))
        self.assertEqual("[✓ A1 · First line…]", str(list(wait["outcomes"])))
        self.assertIn("7 iterations", str(row))
        self.assertNotIn("session_id", str(row["value"]))
        self.assertEqual(raw, json.loads(json.dumps(wait)))
        self.assertEqual(
            raw, session_state.decode(session_state.encode(wait, Budget()), Budget())
        )
        self.assertEqual(str(wait), str(pickle.loads(pickle.dumps(wait))))
        row["value"]["answer"] = "x" * 800
        self.assertEqual(120, len(repr(row).split(" · ")[1]))
        self.assertEqual(800, len(row["value"]["answer"]))

    def test_task_operations_show_their_end_and_snapshot(self):
        result = session_bindings.result
        self.assertIs(result("task.operation", True), True)
        gone = result("task.operation", {"state": "cancelled"})
        self.assertEqual("cancelled", str(gone))
        failed = {"id": "a3", "status": "failed", "error": {"message": "boom"}}
        bad = result("task.operation", {"state": "done", "value": failed})
        self.assertIn("boom", str(bad))
        live = result(
            "task.operation",
            {
                "state": "running",
                "snapshot": {"id": "a4", "status": "running", "title": "Review"},
            },
        )
        self.assertIn("A4 · running", str(live))
        self.assertIn("Review", repr(live))

    def test_council_handles_and_pages_hide_transport_fields(self):
        result = session_bindings.result
        handles = [{"id": "a1", "token": "private"}, {"id": "a2", "token": "private"}]
        kids = result("council.run", handles)
        self.assertEqual("A1 · A2", str(kids))
        self.assertEqual("[A1, A2]", repr(list(kids)))
        self.assertEqual(handles, json.loads(json.dumps(kids)))
        self.assertEqual("Watching Council", str(result("council.changed", handles[0])))
        self.assertIs(result("other.run", handles), handles)
        sid = "dbd18112-70a2-45fd-bdfe-ff9c6061a8cc"
        entry = {
            "author_session_id": sid,
            "entry_id": 13,
            "thread_id": 7,
            "content": "Answer",
        }
        page = result(
            "council.read", {"entries": [entry], "after": 13, "has_more": True}
        )
        self.assertIn("#13 · dbd18112 · Answer", str(page))
        self.assertIn("after=13", str(page))
        self.assertNotIn(sid, repr(list(page["entries"])))
        self.assertIn("Answer", str(result("council.get", entry)))
        threads = result(
            "council.threads", {"entries": [{"thread_id": 7, "title": "Review"}]}
        )
        self.assertIn("Thread 7 · Review", str(threads))
        members = result(
            "council.members",
            [{"session_id": sid, "title": "Review", "state": "running"}],
        )
        self.assertEqual("dbd18112 · running · Review", repr(members[0]))

    def test_a_task_wait_says_what_ended_and_what_runs(self):
        value = {
            "done": [0, 1],
            "pending": [2],
            "outcomes": [
                {"state": "done", "value": 42},
                {"state": "missing"},
            ],
        }
        self.assertEqual(
            ["2 done · 1 running", "#0 done · 42", "#1 missing", "#2 running"],
            repr(session_bindings.result("task.wait", value)).splitlines(),
        )

    def test_reused_catalog_keeps_aliases_and_facts_local_to_each_revision(self):
        tool = {"id": "echo", "path": ["demo", "echo"], "params": []}
        doc = {"id": "doc", "path": ["doc"], "params": []}
        catalog = session_bindings.prepare([tool, doc])
        calls = []

        def bind(revision, existing=()):
            return session_bindings.build(
                catalog, revision, lambda *call: calls.append(call), existing
            )

        first = bind(1)
        alias = first["demo"].echo
        first["demo"].echo = None
        alias.__doc__ = "changed"
        alias.__signature__ = None
        first["doc"]()
        calls[-1][2]["facts"]["names"].clear()
        with self.assertRaises(ValueError):
            bind(2, {"demo"})
        second = bind(2)
        self.assertEqual(second["demo"].echo.__doc__, "demo.echo()")
        self.assertEqual(str(second["demo"].echo.__signature__), "()")
        second["doc"]()
        self.assertEqual(calls[-1][2]["facts"]["names"], ["demo.echo", "doc"])
        alias()
        second["demo"].echo()
        self.assertEqual(calls[-2:], [(1, "echo", {}), (2, "echo", {})])

    def test_task_wait_takes_seconds_and_waits_for_all(self):
        def param(name, required=True):
            kind = "positional_or_keyword"
            return {"name": name, "kind": kind, "required": required}

        tool = {
            "id": "task.wait",
            "path": ["task", "wait"],
            "params": [param("handles"), param("mode"), param("timeout", False)],
        }
        calls = []
        wait = session_bindings.stub(
            session_bindings.declaration(tool), 1, lambda *call: calls.append(call), {}
        )
        kids = [{"id": "a1", "token": "x"}, {"id": "a2", "token": "y"}]
        wait(kids, timeout=30, mode="all")
        args = {"handles": kids, "mode": "all", "timeout": 30}
        self.assertEqual([(1, "task.wait", args)], calls)
        for old in ("timeout_ms", "timeout_s"):
            with self.assertRaisesRegex(TypeError, f"'{old}'; use timeout=<seconds>"):
                wait(kids, mode="all", **{old: 1})

    def test_a_wrong_argument_names_the_tool_and_what_it_takes(self):
        def param(name):
            return {"name": name, "kind": "positional_or_keyword", "required": False}

        tool = {
            "id": "vis-lang-rust.check",
            "path": ["rs", "check"],
            "params": [param("cwd"), param("package")],
        }
        check = session_bindings.stub(
            session_bindings.declaration(tool), 1, lambda *call: call, {}
        )
        takes = r"; rs\.check takes cwd, package$"
        with self.assertRaisesRegex(TypeError, "argument 'paths'" + takes):
            check(paths=["src"])
        with self.assertRaisesRegex(TypeError, "too many positional arguments" + takes):
            check(".", "a", "b")

    def test_an_attachment_names_its_id_name_and_size(self):
        value = [
            dict(ATTACHMENT),
            dict(ATTACHMENT, id="a2", filename="b.bin", size=2048),
        ]
        self.assertEqual(
            ["a1 · demo.txt · 12 B", "a2 · b.bin · 2 KB"],
            repr(session_display.result("list_attachments", value)).splitlines(),
        )
        self.assertEqual(
            "a1 · demo.txt · text/plain · 12 B",
            repr(session_display.result("get_attachment", dict(ATTACHMENT))),
        )

    def test_a_read_prints_its_text_or_its_size(self):
        text = session_display.Data(b"hello\nworld")
        self.assertEqual("hello\nworld", str(text))
        self.assertEqual("hello", text.decode().splitlines()[0])
        self.assertEqual(b"hello\nworld", text)
        long = session_display.Data("\n".join(map(str, range(50))).encode())
        lines = str(long).splitlines()
        self.assertEqual(session_display.MAX_LINES, len(lines))
        self.assertEqual("… 31 more lines, 139 B; .decode() reads all", lines[-1])
        binary = session_display.Data(b"\xff" * 2048)
        self.assertEqual("<2 KB binary data>", repr(binary))
        self.assertEqual(binary, pickle.loads(pickle.dumps(binary)))
        encoded = session_state.encode(session_display.Data(b"ab"), Budget())
        self.assertEqual(b"ab", session_state.decode(encoded, Budget()))

    def test_an_mcp_answer_prints_its_text_by_op(self):
        value = {
            "op": "mcp/call",
            "server": "docs",
            "tool": "publish",
            "content": [
                {"type": "text", "text": "found 2"},
                {"type": "image", "mimeType": "image/png", "data": "AAAA"},
                {"type": "resource", "resource": {"uri": "note://1", "text": "body"}},
            ],
            "is_error": False,
        }
        result = session_bindings.result("docs.publish", value)
        self.assertEqual("found 2\n[image · image/png · 3 B]\nbody", repr(result))
        self.assertEqual("docs", result["server"])
        failed = dict(value, content=[{"type": "text", "text": "boom"}], is_error=True)
        self.assertEqual("error: boom", repr(session_display.result("docs.x", failed)))
        structured = dict(value, content=[], structured_content={"n": 1})
        self.assertEqual('{"n": 1}', repr(session_display.result("docs.x", structured)))
        prompt = {
            "op": "mcp/prompt",
            "server": "docs",
            "prompt": "review",
            "description": "Review a change",
            "messages": [],
            "text": "user: look at x",
        }
        printed = repr(session_display.result("docs.prompts.review", prompt))
        self.assertEqual("Review a change\nuser: look at x", printed)

    def test_a_long_answer_keeps_the_head_and_names_the_rest(self):
        rows = [dict(ATTACHMENT, id=f"a{n}", filename=f"f{n}.txt") for n in range(30)]
        lines = repr(session_display.result("list_attachments", rows)).splitlines()
        self.assertEqual(session_display.MAX_LINES, len(lines))
        self.assertEqual('… 11 more in result["attachments"]', lines[-1])

    def test_a_long_line_is_cut(self):
        rows = [dict(ATTACHMENT, filename="d" * 400)]
        lines = repr(session_display.result("list_attachments", rows)).splitlines()
        self.assertEqual(session_display.MAX_LINE, len(lines[0]))

    def test_an_unknown_shape_answers_its_value_untouched(self):
        value = {"path": "src/a.py", "is_clean": True}
        self.assertIs(value, session_display.result("council.members", value))
        self.assertIs(value, session_display.result("py.repl_status", value))
        rows = ["not", "a", "row"]
        self.assertIs(rows, session_display.result("council.members", rows))

    def test_a_summary_list_stays_the_list_it_is(self):
        value = [dict(ATTACHMENT)]
        rows = session_display.result("list_attachments", value)
        self.assertEqual("a1", rows[0]["id"])
        self.assertEqual(value, list(rows))
        self.assertEqual(value, json.loads(json.dumps(rows)))
        self.assertEqual(value, pickle.loads(pickle.dumps(rows)))
        encoded = session_state.encode(rows, Budget())
        self.assertEqual("list", encoded[0])
        self.assertEqual(value, session_state.decode(encoded, Budget()))


class ShellSummaryTest(unittest.TestCase):
    def test_a_finished_command_prints_its_state_and_output(self):
        task = shell_task(
            {
                "status": "exited",
                "exit": 0,
                "pid": 4821,
                "duration_ms": 342,
                "stdout": "hello\nworld\n",
                "stderr": "",
            }
        )
        self.assertEqual(
            ["✓ exit 0 · 342ms", "hello", "world"], repr(task).splitlines()
        )
        self.assertEqual(0, task.returncode)

    def test_a_failed_command_shows_the_reason_first(self):
        task = shell_task(
            {
                "status": "exited",
                "exit": 101,
                "pid": 4821,
                "duration_ms": 842,
                "stdout": "compiling\n",
                "stderr": "error[E0308]: mismatched types\n",
            }
        )
        self.assertEqual(
            ["✗ exit 101 · 842ms", "error[E0308]: mismatched types", "compiling"],
            repr(task).splitlines(),
        )

    def test_a_running_command_names_its_pid_and_time(self):
        task = shell_task(
            {"status": "running", "pid": 4821, "uptime_ms": 1240, "stdout": ""}
        )
        self.assertEqual("⟳ running · pid 4821 · 1.24s", repr(task))

    def test_a_timed_out_command_says_so(self):
        task = shell_task(
            {
                "status": "stopped",
                "exit": -9,
                "pid": 7,
                "duration_ms": 1500,
                "timed_out": True,
                "note": "killed after 1s",
            }
        )
        self.assertEqual("✗ timed out · 1.50s · killed after 1s", repr(task))

    def test_a_very_long_output_shows_its_end_and_its_log(self):
        note = f"Output: 60.0 MB. Full log: ~/{'long/' * 50}job.log"
        cut = f"… 44.0 {session_display.LEFT_OUT}"
        lines = [f"first {n}" for n in range(30)] + [cut]
        lines += [f"last {n}" for n in range(30)]
        task = shell_task(
            {
                "status": "exited",
                "exit": 3,
                "pid": 1,
                "duration_ms": 10,
                "note": note,
                "stdout": "\n".join(lines),
                "stderr": "one\ntwo\nthree",
            }
        )
        shown = repr(task).splitlines()
        self.assertEqual(
            ["✗ exit 3 · 10ms", note, "one", "two", "three", cut], shown[:6]
        )
        self.assertEqual("last 29", shown[-1])
        self.assertEqual(session_display.MAX_LINES, len(shown))

    def test_a_long_output_of_a_stopped_command_names_its_log_and_the_rest(self):
        note = f"Output: 2.0 MB. Full log: ~/{'long/' * 50}job.log"
        task = shell_task(
            {
                "status": "stopped",
                "exit": 143,
                "pid": 1,
                "duration_ms": 1500,
                "timed_out": True,
                "note": note,
                "stdout": "line\n" * 40,
            }
        )
        shown = repr(task).splitlines()
        self.assertTrue(shown[0].startswith("✗ timed out · 1.50s · Output: 2.0 MB."))
        self.assertEqual([note, "line"], shown[1:3])
        self.assertEqual("… 23 more lines in .stdout", shown[-1])
        self.assertEqual(session_display.MAX_LINES, len(shown))

    def test_a_long_output_names_the_lines_it_left_out(self):
        task = shell_task(
            {
                "status": "exited",
                "exit": 0,
                "pid": 1,
                "duration_ms": 10,
                "stdout": "\n".join(str(n) for n in range(40)),
            }
        )
        lines = repr(task).splitlines()
        self.assertEqual(session_display.MAX_LINES, len(lines))
        self.assertEqual("… 22 more lines in .stdout", lines[-1])

    def test_a_print_of_a_command_that_worked_is_its_whole_output(self):
        text = "\n".join(f"  line {n}" + "x" * 300 for n in range(400)) + "\n"
        task = shell_task(
            {"status": "exited", "exit": 0, "pid": 1, "duration_ms": 9, "stdout": text}
        )
        # A character of the print is the same character of `stdout`.
        self.assertEqual(text.rstrip("\n"), str(task))
        self.assertEqual(text.rstrip("\n"), f"{task}")
        self.assertEqual(session_display.MAX_LINES, len(repr(task).splitlines()))

    def test_a_print_of_a_silent_command_says_how_it_ended(self):
        task = shell_task(
            {
                "status": "exited",
                "exit": 0,
                "pid": 1,
                "duration_ms": 342,
                "stdout": "\n",
            }
        )
        self.assertEqual("✓ exit 0 · 342ms", str(task))

    def test_a_print_of_a_failed_command_ends_with_the_reason(self):
        errors = "\n".join(f"error {n}" for n in range(60))
        task = shell_task(
            {
                "status": "exited",
                "exit": 101,
                "pid": 1,
                "duration_ms": 842,
                "stdout": "compiling\n",
                "stderr": errors + "\n",
            }
        )
        self.assertEqual(
            f"compiling\n[stderr]\n{errors}\n✗ exit 101 · 842ms", str(task)
        )

    def test_a_print_keeps_the_errors_of_a_command_that_worked_short(self):
        row = {"status": "exited", "exit": 0, "pid": 1, "duration_ms": 9}
        task = shell_task({**row, "stdout": "done\n", "stderr": "no such file: a\n"})
        self.assertEqual("done\n[stderr]\nno such file: a", str(task))
        noise = "\n".join(f"Compiling {n}" for n in range(60))
        shown = str(shell_task({**row, "stdout": "", "stderr": noise})).splitlines()
        self.assertEqual(["[stderr]", "Compiling 0"], shown[:2])
        self.assertEqual("… 40 more lines in .stderr", shown[-1])

    def test_a_print_of_a_running_command_ends_with_its_state(self):
        task = shell_task(
            {"status": "running", "pid": 48, "uptime_ms": 1240, "stdout": "ready\n"}
        )
        self.assertEqual("ready\n⟳ running · pid 48 · 1.24s", str(task))

    def test_a_print_names_the_log_of_a_very_long_output(self):
        note = "Output: 60.0 MB. Full log: ~/job.log"
        row = {"status": "exited", "exit": 0, "pid": 1, "duration_ms": 9, "note": note}
        self.assertEqual(f"a\n{note}", str(shell_task({**row, "stdout": "a\n"})))

    def test_a_wait_counts_the_tasks_and_still_unpacks(self):
        done = [
            shell_task({"status": "exited", "exit": 0, "pid": 1, "duration_ms": 1240})
        ]
        pending = [shell_task({"status": "running", "pid": 2, "uptime_ms": 900})]
        waited = session_processes.Waited((done, pending))
        self.assertEqual(
            ["1 done · 1 running", "✓ exit 0 · 1.24s", "⟳ running · pid 2 · 900ms"],
            repr(waited).splitlines(),
        )
        first, second = waited
        self.assertEqual((done, pending), (first, second))
        self.assertIsInstance(waited, tuple)


class SharedFixtureTest(unittest.TestCase):
    """The compact cases every runtime answers."""

    def test_every_shared_case_prints_as_pinned(self):
        cases = json.loads(FIXTURE.read_text(encoding="utf-8"))
        for case in cases:
            with self.subTest(tool=case["tool"]):
                printed = session_bindings.result(case["tool"], case["value"])
                self.assertEqual(case["text"], repr(printed))


if __name__ == "__main__":
    unittest.main()
