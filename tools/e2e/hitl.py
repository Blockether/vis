#!/usr/bin/env python3
"""Check real TUI input and model restart with a confined worker and loopback model."""

import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
from pathlib import Path
import runpy
import subprocess
import sys
import tempfile
import time

sys.dont_write_bytecode = True
managed = runpy.run_path(str(Path(__file__).with_name("tui-managed.py")))
Case, MODEL, QUEUED, provider, until = (
    managed[k] for k in ("Case", "MODEL", "QUEUED", "provider", "until")
)
TITLE = "Runtime proof name"
PROMPT = "Ask the restart fixture question."
EXPECTED = "The guest received Robin."
DISTRIBUTION = Path(__file__).resolve().parents[2] / "contract/engine/resources/META-INF/vis/distribution.json"
# The unchanged SDK answers the guest form as a separate client.
SDK_ANSWER = """
import sys
from blockether.vis import Client, hitl
url, token, sid, view, title = sys.argv[1:]
with Client.gateway(url, token=token, name="hitl-sdk"):
    rows = hitl.pending(session=sid)
    assert [(row.id, row.title, row.session_id) for row in rows] == [(view, title, sid)], rows
    outcome = rows[0].reply({"name": "Robin"})
    assert outcome["is_accepted"] is True, outcome
    assert hitl.pending(session=sid) == []
print("SDK reply accepted")
"""


def script(calls, body, source, tool, parameter, settled):
    messages = body.get("messages", [])
    users = [json.dumps(msg.get("content", "")) for msg in messages if msg.get("role") == "user"]
    if not any(PROMPT in user for user in users) or (users and QUEUED in users[-1]):
        return None
    if not any(t.get("function", {}).get("name") == tool for t in body.get("tools", [])):
        calls.append("missing-tool")
        return {"content": "The worker was not offered."}, "stop"
    results = {m.get("tool_call_id"): m.get("content", "") for m in messages if m.get("role") == "tool"}
    if "settled" not in results:
        ident, code = "settled", settled
    elif not any(call.get("id") == "ask" for msg in messages for call in msg.get("tool_calls", [])):
        ident, code = "ask", source
    else:
        calls.append("complete")
        output = str(results.get("ask", messages[-1].get("content")))
        return {"content": EXPECTED if "Answer: Robin" in output else output}, "stop"
    calls.append(ident)
    return {"tool_calls": [{"index": 0, "id": ident, "type": "function", "function": {
        "name": tool, "arguments": json.dumps({parameter: code}),
    }}]}, "tool_calls"


def run(case, calls, mode, runtime):
    g = case.gateway
    with case.tui() as terminal:
        pid = case.await_value(terminal, "/readyz", lambda row: row.get("pid"))["pid"]
        g.send("/v1/clients", {"name": "hitl-keepalive", "pid": os.getpid()})
        sid = g.send("/v1/sessions", {"channel": "tui", "root": str(case.path / "work"),
                     "runtime_id": runtime, "idempotency_key": "tui:hitl",
                     "provider": "script", "model": MODEL}, timeout=60)["id"]
    session = f"/v1/sessions/{sid}"
    turns = f"{session}/turns"
    inputs = f"{session}?include=input_views"

    def opening(terminal):
        def pending():
            terminal.drain()
            rows = g.send(inputs)["input_views"]["requests"]
            if not rows:
                steps = g.send(turn + "?include=trace")["trace"]["iterations"]
                if len(steps) > 1:
                    raise AssertionError(steps[-1])
            return rows
        form, = until("the guest input request", pending)
        assert form["title"] == TITLE, form
        terminal.await_prompt(TITLE)
        assert g.send(session)["awaiting_input_count"] == 1
        return form["id"]

    def answer(terminal):
        terminal.send(b"Robin\t\r")
        case.await_value(terminal, inputs, lambda row: not row["input_views"]["requests"])

    with case.tui("--session-id", sid) as terminal:
        assert case.registry() == pid
        accepted = g.send(turns, {"request": PROMPT, "idempotency_key": "hitl:ask"}, timeout=60)
        assert "position" not in accepted, accepted
        turn = f"{turns}/{accepted['turn_id']}"
        old = opening(terminal)
        assert g.send(turn)["status"] == "streaming"
        assert len(g.send(turn + "?include=trace")["trace"]["iterations"]) == 1
        if mode == "native":
            answer(terminal)
        elif mode == "sdk":
            token = (case.state / "gateway.token").read_text().strip()
            subprocess.run([str(case.sdk_interpreter), "-I", "-c", SDK_ANSWER, g.url, token, sid, old, TITLE],
                           check=True, timeout=60, env={"PATH": "/usr/bin:/bin", "NO_PROXY": "*"})
            case.await_value(terminal, inputs, lambda row: not row["input_views"]["requests"])
        elif mode == "operator":
            other = g.send("/v1/sessions", {
                "channel": "tui", "root": str(case.path / "work"),
                "runtime_id": runtime, "idempotency_key": "tui:other",
                "provider": "script", "model": MODEL,
            }, timeout=60)["id"]
            assert other != sid
            submission = {"action": "submit", "values": {"name": "Robin"}}
            try:
                g.send(f"/v1/sessions/{other}/views/{old}/actions", submission)
            except RuntimeError as refused:
                assert ': HTTP 404 ' in str(refused) and '"view-not-found"' in str(refused), refused
            else:
                raise AssertionError("A different session accepted the input answer.")
            assert [form["id"] for form in g.send(inputs)["input_views"]["requests"]] == [old]
            accepted = g.send(f"{session}/views/{old}/actions", submission)
            assert accepted == {"action": "submit", "is_accepted": True, "view_id": old}
        elif mode == "cancel":
            g.send(turn + "/cancel", {})
            end = g.await_value(turn, lambda row: row["status"] == "cancelled")
            assert end["status"] == "cancelled", end
            # Worker cancellation closes its View after the turn status changes.
            assert case.await_value(terminal, inputs, lambda row: not row["input_views"]["requests"]) ["input_views"] == {"requests": []}
            case.await_value(terminal, session, lambda row: row["awaiting_input_count"] == 0)
            assert calls == ["settled", "ask"], calls
            print("HITL cancel: the waiting View closed and the turn stopped", flush=True)
            case.stop()
            return
        else:
            g.send(turns, {"request": QUEUED, "idempotency_key": "hitl:queued"})
        if mode == "clean":
            with ThreadPoolExecutor(max_workers=1) as pool:
                drain = pool.submit(g.send, "/v1/admin/drain", {"timeout_ms": 4_000, "grace_ms": 2_000})
                # The handler waits for the current tool step. Give it time to
                # enter drain before we send the answer on another connection.
                time.sleep(0.25)
                assert not drain.done()
                answer(terminal)
                assert drain.result() == {"parked": 1, "forced": 0, "running": 0}
            assert len(g.send(turn + "?include=trace")["trace"]["iterations"]) == 2
        elif mode == "forced":
            assert g.send("/v1/admin/drain", {"timeout_ms": 0, "grace_ms": 2_000}) == {
                "parked": 1, "forced": 1, "running": 0,
            }
            case.await_value(terminal, inputs, lambda row: not row["input_views"]["requests"])
            assert len(g.send(turn + "?include=trace")["trace"]["iterations"]) == 1
    if mode == "killed":
        assert g.send(inputs)["input_views"]["requests"][0]["id"] == old
        case.kill(pid)
        until("SIGKILL closes the port", case.closed)
    if mode in {"clean", "forced"}:
        assert g.send(turn)["status"] == "streaming"
        case.stop()
    if mode in {"clean", "forced", "killed"}:
        with case.tui("--session-id", sid) as terminal:
            new = case.await_value(terminal, "/readyz", lambda row: row.get("pid") != pid)["pid"]
            assert new == case.registry()
            g.send("/v1/clients", {"name": "hitl-keepalive", "pid": os.getpid()})
            if mode != "clean":
                assert opening(terminal) != old, "A dead worker cannot own the old receipt."
                assert g.send(turn)["status"] == "streaming"
                answer(terminal)
            else:
                assert g.send(inputs)["input_views"] == {"requests": []}
            g.await_value(turns, lambda row: any(
                item["status"] == "completed" and item["request"] == QUEUED for item in row["turns"]
            ))

    end = g.await_value(turn, lambda row: row["status"] != "streaming")
    assert end["status"] == "completed" and EXPECTED in json.dumps(end["content"]), end
    rows = g.send(turns)["turns"]
    assert sum(row["request"] == PROMPT for row in rows) == 1, rows
    assert g.send(session)["awaiting_input_count"] == 0
    steps = g.send(turn + "?include=trace")["trace"]["iterations"]
    assert len(steps) == 3 and steps[0]["forms"][0]["stdout"].strip() == "settled-before-input", steps
    assert steps[1]["forms"][0]["stdout"].strip() == "Answer: Robin", steps
    expected = ["settled", "ask"] + (["ask"] if mode in {"forced", "killed"} else []) + ["complete"]
    assert calls == expected, (mode, calls)
    print(f"HITL {mode}: {pid=}; one turn and one committed answer; calls={calls}", flush=True)
    case.stop()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    managed["add_client_args"](parser)
    modes = ("native", "operator", "sdk", "cancel", "clean", "forced", "killed")
    parser.add_argument("--mode", choices=modes, action="append")
    # Keep a virtual environment path: resolving its link would select the base interpreter.
    parser.add_argument("--sdk-interpreter", "--sdk-python", type=lambda s: Path(s).absolute(),
                        help="Interpreter with the unchanged SDK installed; needed for --mode sdk.")
    parser.add_argument("--sdk-self", action="store_true",
                        help="Use this interpreter with its installed SDK as --sdk-interpreter.")
    parser.add_argument("--runtime")
    parser.add_argument("--proof", type=Path, default=Path(__file__).with_name("runtime-package-proof.json"))
    args = parser.parse_args()
    managed["check_client_args"](parser, args)
    if args.sdk_self:
        args.sdk_interpreter = Path(sys.executable).absolute()
    if "sdk" in (args.mode or ()) and not (args.sdk_interpreter and args.sdk_interpreter.is_file()):
        parser.error("--mode sdk needs --sdk-interpreter.")
    selected = args.mode or [mode for mode in modes if mode != "sdk" or args.sdk_interpreter]
    runtime = args.runtime or json.loads(DISTRIBUTION.read_text())["runtime"]
    proof = json.loads(args.proof.read_text())
    source, settled = proof["input"], proof["settled"]
    manifests = sorted((args.runtimes / runtime).glob("*/vis-runtime.json"))
    if len(manifests) != 1:
        parser.error("Stage exactly one release of the selected runtime.")
    command = json.loads(manifests[0].read_text())["session"]["tool"]
    tool, parameter = command["name"], command["source_parameter"]
    for mode in selected:
        calls = []
        with tempfile.TemporaryDirectory(prefix="vg-hitl-", dir="/tmp") as temp, provider(chat=lambda body: script(calls, body, source, tool, parameter, settled)) as port:
            case = Case(args, port, Path(temp).resolve())
            case.sdk_interpreter = args.sdk_interpreter
            try:
                run(case, calls, mode, runtime)
            except BaseException:
                token = case.state / "gateway.token"
                logs = list((case.state / "logs").glob("*/gateway-boot-*.log"))
                logs.extend((case.path / "tmp").rglob("worker.log"))
                for log in sorted(logs):
                    data = log.read_bytes()[-4096:]
                    if token.exists():
                        data = data.replace(token.read_bytes().strip(), b"[token]")
                    print(data.decode(errors="replace"), file=sys.stderr)
                print(f"Provider calls: {calls}", file=sys.stderr)
                raise
            finally:
                case.cleanup()


if __name__ == "__main__":
    main()
