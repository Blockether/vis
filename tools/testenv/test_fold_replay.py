"""Run the real session worker against a loopback provider after tools/test-env stage."""

import json
import unittest
from http.client import HTTPConnection
from urllib.parse import urlsplit

from harness import ready
from test_gateways import MODEL, gateway

BLOCKS = [
    'print("old log A")',
    'await fold_session("t1/i1", "Parser passed")',
    'print("old log B")',
    'print(await fold_session("t1/i3", "Lexer passed"))',
    'print("old log C")',
    'await fold_session("t1/i5", "Build passed")\nprint(6 * 7)',
    'await fold_session("t1/i999", "Invalid range")',
    'print("old log D")',
    'await fold_session("t1/i8", "Tests passed")\nraise RuntimeError("after fold")',
    'print("old log E")',
    'print("old log F")',
    'print(await fold_session("t1/i10", "Format passed"))\n'
    'print(await fold_session("t1/i11", "Lint passed"))',
]
PROGRESS = "Checking the lexer next."


def script(requests, blocks, progress=None):
    def chat(body):
        if not body.get("tools"):
            return None  # Ignore title and suggestion requests.
        index = len(requests)
        requests.append(body["messages"])
        if index >= len(blocks) or blocks[index] is None:
            return {"content": "Done."}, "stop"
        call = {
            "index": 0,
            "id": f"step-{index}",
            "type": "function",
            "function": {
                "name": "py3",
                "arguments": json.dumps({"code": blocks[index]}),
            },
        }
        delta = {"tool_calls": [call]}
        if progress and index == 1:
            delta["content"] = progress
        return delta, "tool_calls"

    return chat


def interactive_session(client):
    port = urlsplit(client.address).port
    token = client.token.read_text().strip()
    protocol = ready(client.child, token, port, timeout=10)
    conn = HTTPConnection("127.0.0.1", port, timeout=10)
    try:
        body = {
            "channel": "web",
            "root": str(client.project),
            "provider": "mistral",
            "model": MODEL,
        }
        conn.request(
            "POST",
            "/v1/sessions",
            json.dumps(body),
            {
                "Authorization": "Bearer " + token,
                "Content-Type": "application/json",
                "X-Vis-Protocol": str(protocol["protocol"]),
                "X-Vis-Min-Gateway-Protocol": str(protocol["min_gateway"]),
            },
        )
        return json.load(conn.getresponse())["id"]
    finally:
        conn.close()


class FoldReplayTest(unittest.TestCase):
    def test_current_fold_keeps_the_prior_wire_prefix(self):
        requests = []
        # Start the runtime before measuring so the standing context stays fixed.
        steps = [
            'print("warm")',
            None,
            'print("prior")',
            None,
            'print("discard")',
            'await fold_session("t3/i1", "Retained fact")',
        ]
        with gateway(
            scripted=False, chat=script(requests, steps), cache_route=True
        ) as client:
            sid = interactive_session(client)
            for prompt in [
                "Start the runtime.",
                "Remember this.",
                "Fold the next result.",
            ]:
                turn = client.prompt(prompt, session=sid, provider="mistral")
                self.assertEqual(turn["status"], "completed")

        self.assertEqual(len(requests), 7)
        before, after = requests[4], requests[6]
        self.assertIn(
            "step-2", [c["id"] for m in before for c in m.get("tool_calls", [])]
        )
        self.assertEqual(after[: len(before)], before)
        self.assertEqual(json.dumps(after).count("Retained fact"), 1)
        self.assertNotIn("discard", json.dumps(after[len(before) :]))

    def test_fold_replay_across_turns_and_restart(self):
        requests = []
        with gateway(scripted=False, chat=script(requests, BLOCKS, PROGRESS)) as client:
            sid = client.prompt("Check the parser.")["session_id"]
            client.prompt("What remains?", session=sid)
            client.close()
            client.start()
            client.prompt("What remains after restart?", session=sid)
            history = client.export(sid).stdout

        for block in BLOCKS:
            self.assertIn(block, history)
        with self.subTest(phase="new receipt in saved history"):
            self.assertIn("folded t1/i3", history)
            self.assertEqual(history.count("Lexer passed"), 1)  # Only in source.
        phases = ("live", "next turn", "restart")
        self.assertEqual(len(requests), len(BLOCKS) + len(phases))
        with self.subTest(phase="after prose and fold"):
            after_progress = requests[2]
            self.assertIn(PROGRESS, json.dumps(after_progress))
            self.assertEqual(after_progress[-1]["role"], "user")
            self.assertTrue(after_progress[-1]["content"])
        with self.subTest(phase="after printed fold"):
            receipt = requests[4][-1]
            self.assertEqual(receipt["role"], "user")
            self.assertIn("folded t1/i3", receipt["content"])
            self.assertIn("before receipt)", receipt["content"])
            self.assertNotIn("Lexer passed", receipt["content"])
        for index, phase in enumerate(phases, start=len(BLOCKS)):
            with self.subTest(phase=phase):
                messages = requests[index]
                text = json.dumps(messages, ensure_ascii=False)
                self.assertNotIn("old log", text)
                for step, gist in [
                    (1, "Parser passed"),
                    (3, "Lexer passed"),
                    (5, "Build passed"),
                    (8, "Tests passed"),
                    (10, "Format passed"),
                    (11, "Lint passed"),
                ]:
                    with self.subTest(step=step):
                        memory = f"[Working memory: t1/i{step}]\n{gist}"
                        self.assertIn({"role": "user", "content": memory}, messages)
                        if step not in (5, 8):  # Mixed code can still contain its gist.
                            self.assertEqual(text.count(gist), 1, gist)
                for step in (3, 10, 11):
                    self.assertEqual(text.count(f"folded t1/i{step} ·"), 1)
                self.assertEqual(text.count("before receipt)"), 3)
                self.assertEqual(text.count(PROGRESS), 1)
                self.assertIn("Invalid range", text)
                self.assertIn("not a completed step", text)
                error = next(
                    m for m in messages if "RuntimeError: after fold" in str(m)
                )
                self.assertEqual(error["role"], "user")
                self.assertIn("raise RuntimeError", error["content"])
                # Only the mixed block still has a tool call and a matching result.
                calls = [c for m in messages for c in m.get("tool_calls", [])]
                results = [m for m in messages if m["role"] == "tool"]
                self.assertEqual(len(calls), 1)
                self.assertIn("print(6 * 7)", calls[0]["function"]["arguments"])
                self.assertEqual([r["tool_call_id"] for r in results], [calls[0]["id"]])
                self.assertIn("42", results[0]["content"])


if __name__ == "__main__":
    unittest.main()
