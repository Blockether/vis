"""Run the real session worker against a loopback provider after tools/test-env stage."""

import json
import re
import shutil
import unittest
from http.client import HTTPConnection
from pathlib import Path
from urllib.parse import urlsplit

from harness import ready
from stage import staged_packages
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
SUGGESTION = "This is an app-generated request for a suggested next user message."


METER = re.compile(r"(ctx \S+ tok · )?\$\d+\.\d\d · \d+m\d\ds")


def without_meter(messages):
    """The history of a request: its last message is the context, price and time of now."""
    *history, meter = messages
    assert meter["role"] == "user" and METER.fullmatch(meter["content"]), meter
    return history


def script(requests, blocks, progress=None, *, tool="py3"):
    def chat(body):
        # Ignore the title request and the request for a suggested next message.
        if not body.get("tools") or SUGGESTION in str(body["messages"][-1]["content"]):
            return None
        index = len(requests)
        requests.append(without_meter(body["messages"]))
        if index >= len(blocks) or blocks[index] is None:
            return {"content": "Done."}, "stop"
        call = {
            "index": 0,
            "id": f"step-{index}",
            "type": "function",
            "function": {
                "name": tool,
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
    def test_helper_cannot_authorize_masking_an_unrelated_method(self):
        requests = []
        gist = "saved alpha result"
        blocks = [
            f'async def save():\n    return await fold_session("t1/i1", "{gist}")\n'
            'class Client:\n    async def fold_session(self, key, text):\n'
            '        return len(text)\nsession = Client()',
            f'print(await save())\nprint(await session.fold_session("t1/i1", "{gist}"))',
        ]
        with gateway(scripted=False, chat=script(requests, blocks)) as client:
            sid = client.prompt("Keep the method intact.")["session_id"]
            client.close()
            client.start()
            client.prompt("Resume.", session=sid)
            self.assertIn(blocks[1], client.export(sid).stdout)
        self.assertEqual(len(requests), 4)
        for messages in requests[2:]:
            self.assertIn(
                {"role": "user", "content": f"[Working memory: t1/i1]\n{gist}"}, messages
            )
            calls = [c for m in messages for c in m.get("tool_calls", [])]
            code = [json.loads(c["function"]["arguments"])["code"] for c in calls]
            self.assertEqual(code, [blocks[1]])
            output = next(m["content"] for m in messages if m["role"] == "tool")
            self.assertTrue(output.endswith(f"\n{len(gist)}"))

    def test_only_the_committed_call_leaves_mixed_blocks(self):
        store = staged_packages()
        self.assertIsNotNone(store, "Run tools/test-env stage first")
        runtimes = set()
        for path in sorted(store.glob("*/*/vis-runtime.json")):
            package = json.loads(path.read_text())
            if "session" in package["roles"]:
                runtimes.add(package["id"])
                with self.subTest(runtime=package["id"]):
                    self.check_mixed_replay(package)
        self.assertGreaterEqual(len(runtimes), 3)

    def check_mixed_replay(self, package):
        gist = "Łódź build verified"
        literals = {1: gist}
        runtime = package["id"]
        tool = package["session"]["tool"]["name"]
        repeat = "exact same note"
        if package["language"] == "clojure":
            duplicate = f'(println (fold-session "t1/i7" "{repeat}"))'
            blocks = [
                '(println "old value")',
                f'(println "sibling output")\n(println (fold-session "t1/i1" "{gist}"))\n'
                '(println (+ 19 23))',
                '(println "more work")',
                '(def note "variable value")\n(println (fold-session "t1/i3" note))',
                '(defn save [] (fold-session "t1/i5" "saved fact"))',
                '(println (save)) ; await fold_session("t1/i5", "saved fact")',
                '(println "previous")',
                f'(println "{repeat}")\n{duplicate}\n{duplicate}',
            ]
            cut = {1: '(println "sibling output")\n(println (+ 19 23))'}
        else:
            self.assertEqual(tool, "py3")
            example = package["session"].get("presentation", {}).get("fold_call", "")
            fold = "fold_session" if "await fold_session(" in example else "session.fold_session"
            duplicate = f'print(await {fold}("t1/i11", "{repeat}"))'
            detail = "Gdańsk; 'ok'\n# line two"
            note = 'second "check"'
            literals.update({5: detail, 7: note})
            blocks = [
                'print("old value")',
                f'print("sibling output")\nprint(await {fold}("t1/i1", "{gist}"))\n'
                'print(19 + 23)',
                'print("more work")',
                f'note = "variable value"\nprint(await {fold}("t1/i3", note))',
                'print("old detail")',
                f'print("before; fold"); print(await {fold}("t1/i5", """{detail}""")); '
                'print("after fold")',
                'print("old note")',
                f"print(17); await {fold}('t1/i7', '''{note}'''); print(29)",
                f'async def save():\n    return await {fold}("t1/i9", "saved fact")',
                f'print(await save()) # ignored; await {fold}("t1/i9", "saved fact")',
                'print("previous")',
                f'print("{repeat}"); {duplicate}; {duplicate}',
                'print("old error")',
                f'print("before error"); await {fold}("t1/i13", """keep this"""); '
                'raise RuntimeError("after fold")',
            ]
            cut = {
                1: 'print("sibling output")\nprint(19 + 23)',
                5: 'print("before; fold"); print("after fold")',
                7: "print(17); print(29)",
            }
        requests = []
        with gateway(scripted=False, chat=script(requests, blocks, tool=tool)) as client:
            if package["language"] == "clojure":
                command = package["commands"]["session"][0].removeprefix("${").removesuffix("}")
                interpreter = shutil.which(command)
                if not interpreter:
                    self.skipTest(f"Install {command} to run the external interpreter.")
                client.close()
                with (Path(client.env["VIS_HOME"]) / "config.yml").open("a") as config:
                    config.write(f"\nruntime_settings:\n  {runtime}:\n")
                    config.write(f"    interpreter: {json.dumps(interpreter)}\n")
                client.start()
            first = client.cli(
                "--runtime", runtime, "-p", "--json", "--persist", "--provider",
                "script", "--model", MODEL, "Work and fold.", remote=client,
            )
            sid = json.loads(first.stdout)["session_id"]
            client.prompt("Continue.", session=sid)
            client.close()
            client.start()
            client.prompt("Check again.", session=sid)
            history = client.export(sid).stdout

        for block in blocks:
            self.assertIn(block, history)
        expected = blocks[1::2]  # A failed block stays whole, with its error as the result.
        for step in literals:
            expected[step // 2] = cut[step]
        # Leave the unrelated print and the no-op repeat byte-for-byte intact.
        repeated = 5 if tool == "py3" else 3
        # The first call folded. The second one changed nothing, so it stays.
        separator = "; " if tool == "py3" else "\n"
        expected[repeated] = blocks[2 * repeated + 1].removesuffix(separator + duplicate)
        outputs = {}
        self.assertEqual(len(requests), len(blocks) + 3)
        # Inspect the request after each fold, the next turn and the restart.
        for index in [*range(2, len(blocks) + 1, 2), len(blocks) + 1, len(blocks) + 2]:
            with self.subTest(request=index):
                messages = requests[index]
                text = json.dumps(messages, ensure_ascii=False)
                for step, value in literals.items():
                    if step < index:
                        memory = f"[Working memory: t1/i{step}]\n{value}"
                        self.assertIn({"role": "user", "content": memory}, messages)
                        encoded = json.dumps(value, ensure_ascii=False)[1:-1]
                        self.assertEqual(text.count(encoded), 1)
                calls = [c for m in messages for c in m.get("tool_calls", [])]
                code = [json.loads(c["function"]["arguments"])["code"] for c in calls]
                self.assertEqual(code, expected[: index // 2])
                results = [m for m in messages if m["role"] == "tool"]
                self.assertEqual([r["tool_call_id"] for r in results], [c["id"] for c in calls])
                for n, result in enumerate(results):
                    output = result["content"]
                    self.assertEqual(output, outputs.setdefault(n, output))
                    step = 2 * n + 1
                    # A failed block keeps its call, and this one does not print a receipt.
                    if tool != "py3" or step != 13:
                        self.assertIn(f"folded t1/i{step}", output)
                    if n == repeated:
                        self.assertIn("No change: already folded", output)
                        memory = f"[Working memory: t1/i{step}]\n{repeat}"
                        self.assertEqual(messages.count({"role": "user", "content": memory}), 1)
                self.assertRegex(outputs[0], r"\nsibling output\nfolded t1/i1[^\n]*\n42$")
                if tool == "py3" and index >= 6:
                    self.assertRegex(outputs[2], r"\nbefore; fold\nfolded t1/i5[^\n]*\nafter fold$")
                if tool == "py3" and index >= 8:
                    told = "folded t1/i7, summary is in working memory"
                    self.assertEqual(outputs[3].splitlines()[1:], ["17", "29", told])
                if tool == "py3" and index >= len(blocks):
                    self.assertRegex(
                        outputs[6], r"\nbefore error\n(.*\n)*RuntimeError: after fold"
                    )

    def test_helper_and_superseded_literal_keep_their_source(self):
        requests = []
        blocks = [
            'print("initial")',
            'await fold_session("t1/i1", "original finding")\nprint(12 + 6)',
            'await fold_session("t1/i1", "[gist omitted]")',
            'async def save(note):\n    return await fold_session("t1/i1", note)\n'
            'print(await save("updated finding"))',
        ]
        with gateway(scripted=False, chat=script(requests, blocks)) as client:
            sid = client.prompt("Update the finding.")["session_id"]
            client.close()
            client.start()
            client.prompt("Check the change.", session=sid)
        self.assertIn("Write the summary itself", requests[3][-1]["content"])
        self.assertEqual(len(requests), 6)
        for messages in requests[4:]:
            self.assertIn(
                {"role": "user", "content": "[Working memory: t1/i1]\nupdated finding"},
                messages,
            )
            calls = [c for m in messages for c in m.get("tool_calls", [])]
            self.assertEqual(
                [json.loads(c["function"]["arguments"])["code"] for c in calls],
                blocks[1:],  # The refused call stays too, with its error.
            )

    def test_current_fold_keeps_the_prior_wire_prefix(self):
        fold = 'await fold_session("t3/i1", "Retained fact")'
        for block in (
            fold,
            fold + "\nprint(7 * 9)",
            'print(7 * 9); await fold_session("t3/i1", """Retained fact""")',
        ):
            with self.subTest(block=block):
                self.check_prior_prefix(block, mixed=block != fold)

    def check_prior_prefix(self, block, *, mixed):
        requests = []
        # Start the runtime before measuring so the standing context stays fixed.
        steps = [
            'print("warm")',
            None,
            'print("prior")',
            None,
            'print("discard")',
            block,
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
        if mixed:
            self.assertIn("63", after[-1]["content"])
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
                        if step != 8:  # Keep the source of a failed block.
                            self.assertEqual(text.count(gist), 1, gist)
                for step in (3, 10, 11):
                    self.assertEqual(len(re.findall(rf"folded t1/i{step}\b", text)), 1)
                self.assertEqual(text.count(PROGRESS), 1)
                self.assertIn("Invalid range", text)
                self.assertIn("not a completed step", text)
                error = next(
                    m for m in messages if "RuntimeError: after fold" in str(m)
                )
                self.assertEqual(error["role"], "tool")
                # The mixed block and the failed ones keep their call and its result.
                calls = [c for m in messages for c in m.get("tool_calls", [])]
                results = [m for m in messages if m["role"] == "tool"]
                code = [json.loads(c["function"]["arguments"])["code"] for c in calls]
                mixed = "print(6 * 7)"
                self.assertEqual(code, [mixed, BLOCKS[6], BLOCKS[8]])
                self.assertEqual([r["tool_call_id"] for r in results], [c["id"] for c in calls])
                told = "42\nfolded t1/i5, summary is in working memory"
                self.assertIn(told, results[0]["content"])


if __name__ == "__main__":
    unittest.main()
