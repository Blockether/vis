"""Checks for isolated replay and the conditional runtime gate."""
import contextlib
import io
import json
from pathlib import Path
import unittest
from unittest.mock import Mock, patch

import compat
import provider
import harness
from harness import isolated_home, needs_session


class ReplayTest(unittest.TestCase):
    def test_package_copy_keeps_links_and_isolates_writes(self):
        with isolated_home() as (home, _, _):
            packages = home / "packages"
            packages.mkdir()
            program = packages / "program"
            program.write_text("original")
            program.chmod(0o755)
            (packages / "link").symlink_to("program")
            selected = home / "selected"
            selected.symlink_to(packages, target_is_directory=True)
            copy = home / "copied"
            compat.copy_packages(selected, copy)
            self.assertTrue((copy / "link").is_symlink())
            self.assertEqual((copy / "program").stat().st_mode & 0o777, 0o755)
            (copy / "program").write_text("changed")
            self.assertEqual(program.read_text(), "original")

    def test_receipt_replaces_only_the_golden_section(self):
        doc = "# Compat\n\n## Golden\n\nOld.\n\n## Full web speech\n\nKept.\n"
        result = compat.update_table(doc, "| new |")
        self.assertIn("## Golden\n\nGenerated", result)
        self.assertNotIn("Old.", result)
        self.assertTrue(result.endswith("| new |\n\n## Full web speech\n\nKept.\n"))
        self.assertEqual(compat.update_table(result, "| new |"), result)

    def test_full_report_selects_inference_edition(self):
        with isolated_home() as (home, _, _):
            binary = home / "vis"
            binary.touch()
            with patch.object(compat.sys, "argv", ["compat.py", "report", "--full", str(binary)]), \
                    patch.object(compat, "suite", return_value="full table") as suite, \
                    patch.dict(compat.os.environ, {"VIS_INFERENCE_LIB_DIR": str(home)}), \
                    contextlib.redirect_stdout(io.StringIO()) as out:
                compat.main()
            self.assertEqual(suite.call_args.kwargs["inference"], home.resolve())
            self.assertEqual(out.getvalue(), "full table\n")

    def test_package_recording_keeps_the_no_provider_plan(self):
        create = {"request": {"method": "POST", "path": "/v1/sessions"},
                  "capture": {"session": "/body/json/id"}}
        self.assertTrue(needs_session({"steps": [create]}))
        self.assertFalse(needs_session({"steps": [dict(create, capture_fallback=503)]}))
        self.assertFalse(needs_session({"steps": [dict(create, capture={})]}))

    def test_stop_reaps_a_group_that_exits_before_the_signal(self):
        child = Mock(pid=41)
        with patch.object(harness, "group_exists", side_effect=[True, False]), \
                patch.object(harness.os, "killpg", side_effect=PermissionError):
            harness.stop(child)
        child.wait.assert_called_once_with()

    def test_stop_keeps_a_permission_error_if_the_group_is_live(self):
        child = Mock(pid=41)
        with patch.object(harness, "group_exists", return_value=True), \
                patch.object(harness.os, "killpg", side_effect=PermissionError), \
                self.assertRaises(PermissionError):
            harness.stop(child)
        child.wait.assert_not_called()

    def test_isolated_replay_config(self):
        with isolated_home(separate=True) as (home, _, env):
            user, state, workspace = Path(env["HOME"]), Path(env["VIS_HOME"]), home / "workspace"
            self.assertEqual(len({user, state, workspace}), 3)
            self.assertEqual(user, home)
            self.assertEqual(state, home / ".vis")
            self.assertEqual(workspace.parent, home)
            provider.configure(home, 12345, state=state)
            self.assertIn("http://127.0.0.1:12345/v1", (state / "config.yml").read_text())
            self.assertTrue((workspace / "golden.txt").is_file())
            self.assertFalse((user / "config.yml").exists())

    def test_picker_fixture_has_a_new_file_without_changing_stat_fixture(self):
        with isolated_home() as (home, _, _):
            file = home / "workspace" / "golden.txt"
            provider.create_workspace(home)
            self.assertEqual(file.stat().st_mtime, 1700000000)
            provider.refresh_picker_file(home, "cover-file-reads")
            self.assertEqual(file.stat().st_mtime, 1700000000)
            provider.refresh_picker_file(home, "read-populated-sessions")
            self.assertNotEqual(file.stat().st_mtime, 1700000000)
            self.assertEqual(file.read_text(), "Golden file.\n")

    def test_no_provider_refusal_requires_an_installed_runtime(self):
        request = {"method": "POST", "path": "/v1/sessions"}
        def fixture(status, error):
            return {"exchanges": [{"request": request, "response": {"status": status,
                "body": {"json": {"error": {"type": error}}}}}]}
        self.assertTrue(compat.needs_package(fixture(503, "no-provider")))
        self.assertFalse(compat.needs_package(fixture(400, "invalid-runtime")))

    def test_not_staged_exchanges_are_not_matches(self):
        with isolated_home() as (home, _, _):
            fixture = home / "turns.json"
            exchange = {"request": {"method": "POST", "path": "/v1/sessions"},
                        "response": {"status": 201}}
            fixture.write_text(json.dumps({"provider": True, "exchanges": [exchange]}))
            with patch.object(compat, "staged_runtime", return_value=None), patch.dict(compat.os.environ):
                compat.os.environ.pop("VIS_GOLDEN_REQUIRE_RUNTIME", None)
                self.assertIn("| Total | 0 | 0 | 0 | 0 | 1 |", compat.suite(None, [fixture], strict=True))
                compat.os.environ["VIS_GOLDEN_REQUIRE_RUNTIME"] = "1"
                with contextlib.redirect_stdout(io.StringIO()), self.assertRaises(SystemExit):
                    compat.suite(None, [fixture], strict=True)

    def test_not_staged_manuals_are_not_matches(self):
        with isolated_home() as (home, _, _):
            fixture = home / "runtime-manuals.json"
            fixture.write_text(json.dumps({"exchanges": [{"request": {"method": "GET", "path": "/docs"}}]}))
            with patch.object(compat, "staged_manual", return_value=None), patch.dict(compat.os.environ):
                compat.os.environ.pop("VIS_GOLDEN_REQUIRE_DOCS", None)
                self.assertIn("| Total | 0 | 0 | 0 | 0 | 1 |", compat.suite(None, [fixture], strict=True))
                compat.os.environ["VIS_GOLDEN_REQUIRE_DOCS"] = "1"
                with contextlib.redirect_stdout(io.StringIO()), self.assertRaises(SystemExit):
                    compat.suite(None, [fixture], strict=True)

    def test_only_listed_score_paths_can_differ_by_cpu(self):
        score = 'diff POST /v1/systemone {"actual":0.19,"expected":0.5,"path":"/body/json/answers/weather/confidence"}'
        choice = 'diff POST /v1/systemone {"actual":"rainy","expected":"sunny","path":"/body/json/answers/weather/choice"}'
        with patch.dict(compat.os.environ, {"VIS_GOLDEN_CPU_SCORES": "1"}):
            self.assertTrue(compat.cpu_score_diffs("cover-decision-local", [score]))
            self.assertFalse(compat.cpu_score_diffs("cover-decision-local", [score, choice]))
            self.assertFalse(compat.cpu_score_diffs("turns", [score]))
        with patch.dict(compat.os.environ, {"VIS_GOLDEN_CPU_SCORES": "0"}):
            self.assertFalse(compat.cpu_score_diffs("cover-decision-local", [score]))

    def test_a_set_that_reads_a_manual_page_needs_the_manual(self):
        with isolated_home() as (home, _, _):
            fixture = home / "read-fresh-gateway.json"
            fixture.write_text(json.dumps({"exchanges": [
                {"request": {"method": "GET", "path": "/healthz"}},
                {"request": {"method": "GET", "path": "/docs/missing-golden-page"}},
            ]}))
            with patch.object(compat, "staged_manual", return_value=None), patch.dict(compat.os.environ):
                compat.os.environ.pop("VIS_GOLDEN_REQUIRE_DOCS", None)
                self.assertIn("| Total | 0 | 0 | 0 | 0 | 2 |", compat.suite(None, [fixture], strict=True))

    def test_not_staged_model_replay_is_not_a_match(self):
        with isolated_home() as (home, _, _):
            fixture = home / "cover-media-local.json"
            fixture.write_text(json.dumps({"model_assets": "batch", "require_token": False, "exchanges": [
                {"request": {"method": "POST", "path": "/v1/speech"}},
            ]}))
            with patch.object(compat.local_assets, "staged_links", return_value=None):
                self.assertIn("| Total | 0 | 0 | 0 | 0 | 1 |", compat.suite(None, [fixture], inference=home))

    def test_micro_absent_backend_sets_run_without_model_packs(self):
        with isolated_home() as (home, _, _):
            fixture = home / "cover-media-local.json"
            fixture.write_text(json.dumps({"model_assets": "batch", "require_token": False, "exchanges": [
                {"request": {"method": "POST", "path": "/v1/speech"}},
            ]}))
            started = RuntimeError("gateway started")
            with patch.object(compat.local_assets, "staged_links", return_value=None) as links, \
                    patch.object(compat, "isolated_home", side_effect=started), \
                    self.assertRaisesRegex(RuntimeError, "gateway started"):
                compat.suite(None, [fixture], strict=True)
            links.assert_not_called()

    def test_full_replay_can_require_the_model_stage(self):
        with isolated_home() as (home, _, _):
            fixture = home / "cover-decision-register.json"
            fixture.write_text(json.dumps({"model_assets": "decision-register", "exchanges": [
                {"request": {"method": "POST", "path": "/v1/decisions/models"}},
            ]}))
            with patch.object(compat.local_assets, "staged_links", return_value=None), \
                    patch.dict(compat.os.environ, {"VIS_GOLDEN_REQUIRE_MODELS": "0"}):
                self.assertIn("| Total | 0 | 0 | 0 | 0 | 1 |",
                              compat.suite(None, [fixture], strict=True, inference=home))
                compat.os.environ["VIS_GOLDEN_REQUIRE_MODELS"] = "1"
                with contextlib.redirect_stdout(io.StringIO()), self.assertRaises(SystemExit):
                    compat.suite(None, [fixture], strict=True, inference=home)

    def test_provider_config_does_not_imply_a_runtime(self):
        self.assertFalse(compat.needs_package({"provider": True, "exchanges": [
            {"request": {"method": "POST", "path": "/v1/sessions"}},
            {"request": {"method": "GET", "path": "/v1/sessions/${session}/turns"}},
        ]}))

    def test_available_runtime_rows_need_a_stage_even_without_a_provider(self):
        exchange = {"request": {"method": "GET", "path": "/v1/runtimes"},
                    "response": {"body": {"json": {"runtimes": [{"available": True}]}}}}
        self.assertTrue(compat.needs_package({"exchanges": [exchange]}))
        self.assertTrue(compat.needs_package({"exchanges": [exchange]}))
        exchange["response"]["body"]["json"]["runtimes"] = []
        self.assertFalse(compat.needs_package({"exchanges": [exchange]}))
