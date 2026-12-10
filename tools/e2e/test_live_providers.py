"""Check explicit acceptance setup without a provider or a gateway."""
from contextlib import contextmanager, redirect_stdout
import importlib.util
import io
from pathlib import Path
from tempfile import TemporaryDirectory
import unittest
from unittest.mock import patch


spec = importlib.util.spec_from_file_location(
    "live_providers", Path(__file__).with_name("live-providers.py"),
)
live = importlib.util.module_from_spec(spec)
spec.loader.exec_module(live)


class LiveAcceptance(unittest.TestCase):
    def test_the_harness_turns_the_jail_on_unless_the_config_sets_it(self):
        on = "jail:\n  enabled: true\n"
        filesystem = "  filesystem:\n    deny_read: []\nproviders: []\n"
        off = "providers:\n  - id: x\n    enabled: true\njail:\n  enabled: false\n"
        for config, expected in (
            ("{}\n", on),
            ("providers: []\n", "providers: []\n" + on),
            ("jail:\n" + filesystem, on + filesystem),
            (off, off),
        ):
            with self.subTest(config=config):
                self.assertEqual(live.jailed(config), expected)

    def test_plan_lists_each_preset_without_setup_or_calls(self):
        output = io.StringIO()
        with patch.object(live.sys, "argv", ["live-providers.py", "--plan", "--binary", "/missing"]), \
                patch.object(live, "live_setup", side_effect=AssertionError("read credentials")), \
                patch.object(live, "gateway", side_effect=AssertionError("started gateway")), \
                redirect_stdout(output):
            self.assertEqual(live.main(), 0)
        lines = output.getvalue().splitlines()[2:]
        self.assertEqual([line.split("|")[1].strip() for line in lines], list(live.PRESETS))
        self.assertTrue(all("one text turn; one tool turn" in line for line in lines))
        self.assertIn("`VIS_ACCEPT_OPENAI_CODEX_AUTH_JSON`", output.getvalue())
        self.assertIn("`VIS_ACCEPT_ANTIGRAVITY_CLIENT_SECRET`", output.getvalue())
        self.assertIn("`VIS_ACCEPT_OLLAMA_MODEL` | None | None", output.getvalue())

    def test_stages_a_runtime_in_the_probe_home(self):
        with TemporaryDirectory() as temp:
            root = Path(temp)
            source = root / "packages" / "test-runtime" / "1.0" / "vis-runtime.json"
            source.parent.mkdir(parents=True)
            # A runtime descriptor names its roles; the probe needs a session role.
            descriptor = '{"roles": ["session"]}'
            source.write_text(descriptor)
            state = root / "probe"
            for _ in range(2):
                self.assertEqual(live.stage_probe_packages(root / "packages", state), "test-runtime")
            self.assertEqual((state / "runtimes" / source.relative_to(root / "packages")).read_text(), descriptor)

    def test_explicit_environment(self):
        reason, _ = live.live_setup("openai", {
            "OPENAI_API_KEY": "ambient", "VIS_ACCEPT_OPENAI_MODEL": "test-model",
        })
        self.assertEqual(reason, "set VIS_ACCEPT_OPENAI_KEY")
        reason, setup = live.live_setup("openai", {
            "OPENAI_API_KEY": "ambient", "VIS_ACCEPT_OPENAI_KEY": "explicit",
            "VIS_ACCEPT_OPENAI_MODEL": "test-model", "VIS_HOME": "other-home",
        })
        self.assertIsNone(reason)
        self.assertEqual(setup, ("test-model", {"OPENAI_API_KEY": "explicit"}, None))

    def test_reports_all_skips_without_starting_gateway(self):
        output = io.StringIO()
        with patch.dict(live.os.environ, {}, clear=True), redirect_stdout(output):
            with patch.object(live, "gateway") as gateway:
                self.assertEqual(live.live_acceptance(None, live.PRESETS), 0)
        gateway.assert_not_called()
        self.assertEqual(output.getvalue().count(" | skip | "), len(live.PRESETS))
        self.assertEqual(len(output.getvalue().splitlines()), len(live.PRESETS) + 2)

    def test_output_only_usage_passes_the_live_proof(self):
        class Host:
            runtime_id = "fixture"

            def send(self, path, *_args, **_kwargs):
                if path.endswith("/usage"):
                    return {"usage": {"input_tokens": 0, "output_tokens": 3}}
                if path.endswith("?include=trace"):
                    return {"trace": {"iterations": [{"provider": "anthropic"}]}}
                if path.endswith("/turns"):
                    return {"turn_id": "fixture-turn"}
                if path.endswith("/v1/sessions"):
                    return {"id": "fixture-session"}
                if path.endswith("/v1/router"):
                    return {"default_provider": "anthropic", "default_model": "fixture"}
                if path.endswith("/status"):
                    return {"status": {}}
                if path == "/v1/models":
                    return {"models": [{"provider": "anthropic", "name": "fixture"}]}
                raise AssertionError(path)

            def await_value(self, _path, predicate, **_kwargs):
                turn = {"status": "completed", "content": "ready", "cost": {"total_cost": 0.1}}
                assert predicate(turn)
                return turn

        text = ("text", "Reply ready.", "ready")
        self.assertIsNone(live.live_turns(Host(), Path("/fixture"), "anthropic", "fixture", [text]))

    def test_dispatches_only_one_text_and_tool_turn_and_hides_failure(self):
        class Args:
            config = None

        def probe(_host, _project_dir, provider, model, prompts):
            self.assertEqual((provider, model), ("openai", "test-model"))
            self.assertEqual([row[0] for row in prompts], ["text", "tool"])
            if fails:
                raise RuntimeError("credential that must not appear in reports")

        @contextmanager
        def gateway(_args, state, user, *, extra_env, private, auth):
            self.assertEqual(extra_env, {"OPENAI_API_KEY": "explicit"})
            self.assertTrue(private)
            self.assertIsNone(auth)
            self.assertEqual(state.parent, user.parent)
            yield object()

        for fails, expected in ((False, "pass"), (True, "fail")):
            with self.subTest(expected=expected):
                output = io.StringIO()
                with patch.dict(live.os.environ, {
                    "VIS_ACCEPT_OPENAI_KEY": "explicit", "VIS_ACCEPT_OPENAI_MODEL": "test-model",
                }, clear=True), patch.object(live, "gateway", gateway), patch.object(
                    live, "live_turns", side_effect=probe,
                ) as turns, redirect_stdout(output):
                    self.assertEqual(live.live_acceptance(Args(), ["openai"]), int(fails))
                turns.assert_called_once()
                self.assertIn(f"| openai | {expected} |", output.getvalue())
                self.assertNotIn("credential that must not appear", output.getvalue())


if __name__ == "__main__":
    unittest.main()
