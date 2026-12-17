import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import cold_session as cold


class ColdSessionTest(unittest.TestCase):
    @patch("cold_session.perf_counter_ns", side_effect=[1000000, 3500000, 8000000])
    def test_times_first_tool_result_not_final_answer(self, clock):
        probe = cold.Probe("cpython")
        probe.start()
        delta, finish = probe({"messages": []})
        self.assertEqual(finish, "tool_calls")
        call = delta["tool_calls"][0]
        code = json.loads(call["function"]["arguments"])["code"]
        self.assertIn("sys.implementation.name", code)
        result = {"role": "tool", "tool_call_id": call["id"], "content": "cpython:42"}
        probe({"messages": [result]})
        self.assertEqual(probe.timings(), {"first_request_ms": 2.5, "first_result_ms": 7.0})

    @patch("cold_session.Gateway")
    def test_uses_private_home_and_closes_gateway_on_failure(self, gateway):
        client = gateway.return_value
        client.cli.return_value.returncode = 1
        client.cli.return_value.stderr = "failed"
        with tempfile.TemporaryDirectory() as packages:
            with self.assertRaisesRegex(RuntimeError, "failed"):
                cold.sample("micropython", Path(packages), {})
        home, env = gateway.call_args.args
        self.assertEqual(Path(env["HOME"]), home)
        self.assertEqual(Path(env["VIS_HOME"]), home / ".vis")
        self.assertFalse(home.exists())
        self.assertEqual(client.cli.call_args.args[:2], ("--runtime", "micropython"))
        self.assertIs(client.cli.call_args.kwargs["remote"], client)
        client.close.assert_called_once()

    def test_missing_result_or_wrong_engine_fails(self):
        probe = cold.Probe("micropython")
        probe.start()
        delta, _ = probe({"messages": []})
        with self.assertRaises(RuntimeError):
            probe.timings()
        probe({"messages": [{"role": "tool", "tool_call_id": delta["tool_calls"][0]["id"],
                              "content": "cpython:42"}]})
        with self.assertRaises(RuntimeError):
            probe.timings()
