"""Check HTTP turn faults and cancellation against a real jailed session peer."""

import argparse
import json
import os
import runpy
import signal
import subprocess
import tempfile
import time
from pathlib import Path

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
BLOCK = runpy.run_path(str(Path(__file__).with_name("session-peer.py")))["block"]
SOURCES = {
    "py3": {
        "tool": "py3",
        "seed": "persisted = 41\ndef live_only(): return 123\nprint(persisted)",
        "fault": "print('before-error')\nraise ValueError('pos-marker')",
        "busy": "busy = 99\nwhile True: pass",
        "capture": 'large = "x" * 32_000_000; print("capture ready")',
        "unsaved": 'print("large" in globals())',
        "missing": "False",
        "read": "print(persisted)",
        "live": "print(live_only(), busy)",
    },
    "bb": {
        "tool": "bb",
        "seed": "(def persisted 41) (println persisted)",
        "fault": '(println "before-error")\n(throw (ex-info "pos-marker" {}))',
        "busy": "(def busy 99) (while true nil)",
        "capture": '(def large (.repeat "x" 32000000)) (println "capture ready")',
        "unsaved": "(println (boolean (resolve 'large)))",
        "missing": "false",
        "read": "(println persisted)",
        "live": "(println (resolve 'busy))",
    },
}


def peer_pid(state):
    rows = subprocess.check_output(["ps", "-ax", "-o", "pid=,command="], text=True)
    [pid] = [
        row.split()[0]
        for row in rows.splitlines()
        if str(state) in row
        and ("/session_peer.py" in row or "/session_peer.clj" in row)
    ]
    return pid


def cancel_capture(host, turn, state, sid, pid, source):
    artifacts = state / "runtime-state" / f"{sid}.peer"
    deadline = time.monotonic() + 8
    while not list(artifacts.glob(".state-*")) and time.monotonic() < deadline:
        time.sleep(0.001)
    assert list(artifacts.glob(".state-*")), "did not intercept capture"
    os.kill(int(pid), signal.SIGSTOP)
    started = time.monotonic()
    try:
        assert host.send(turn + "/cancel", {})["status"] == "cancelling"
        host.await_value(turn, lambda row: row["status"] == "cancelled", timeout=3)
        assert not list(artifacts.glob(".state-*")), "staged checkpoint survived cancel"
        trace = host.send(turn + "?include=trace")["trace"]
        form = trace["iterations"][0]["forms"][0]
        assert form["stdout"] == "capture ready" and not form.get("error"), form
    finally:
        try:
            os.kill(int(pid), signal.SIGCONT)
        except ProcessLookupError:
            pass
    elapsed = time.monotonic() - started
    BLOCK(host, sid, source["read"], "41")
    BLOCK(host, sid, source["unsaved"], source["missing"])
    restored_pid = peer_pid(state)
    assert restored_pid != pid, (pid, restored_pid)
    print(f"Capture cancelled in {elapsed:.2f}s; restored head in peer {restored_pid}")


def check(args):
    descriptor = next((args.packages / args.runtime).glob("*/vis-runtime.json"))
    tool = json.loads(descriptor.read_text())["session"]["tool"]["name"]
    source = SOURCES[tool]

    def chat(body):
        tail = body["messages"][-1]
        if tail.get("role") == "user" and f"peer {args.case} fixture" in json.dumps(
            tail["content"]
        ):
            return {
                "tool_calls": [
                    {
                        "index": 0,
                        "id": args.case,
                        "type": "function",
                        "function": {
                            "name": source["tool"],
                            "arguments": json.dumps({"code": source[args.case]}),
                        },
                    }
                ]
            }, "tool_calls"
        return {"content": "Done."}, "stop"

    with (
        tempfile.TemporaryDirectory(prefix="vis-peer-turn-") as temp,
        LIVE["provider"](chat=chat) as port,
    ):
        work = Path(temp).resolve()
        state, user = work / "state", work / "user"
        project = work / "project"
        project.mkdir()
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
        if args.interpreter:
            args.config += f"\nruntime_settings:\n  {args.runtime}:\n    interpreter: {args.interpreter}\n"
        env = {"PATH": os.environ["PATH"], "VIS_ENV_IDLE_TTL_MS": "180000"}
        with LIVE["gateway"](args, state, user, extra_env=env) as host:
            sid = host.send(
                "/v1/sessions",
                {"channel": "tui", "root": str(project), "runtime_id": args.runtime},
            )["id"]
            if args.interpreter:
                code = "import sys; print(sys.version.split()[0])"
                version = subprocess.check_output(
                    [args.interpreter, "-I", "-c", code], text=True
                ).strip()
                BLOCK(host, sid, code, version)
                print(f"Interpreter {version}")
            BLOCK(host, sid, source["seed"], "41")
            pid = peer_pid(state)
            turns = f"/v1/sessions/{sid}/turns"
            turn = (
                f"{turns}/"
                + host.send(turns, {"request": f"peer {args.case} fixture"})["turn_id"]
            )
            if args.case == "fault":
                host.await_value(
                    turn, lambda row: row["status"] in {"completed", "failed"}
                )
                form = host.send(turn + "?include=trace")["trace"]["iterations"][0][
                    "forms"
                ][0]
                assert (
                    form["stdout"] == "before-error" and "pos-marker" in form["error"]
                ), form
                span = form["result_detail"]["span"]
                assert span["start"] == source["fault"].index("\n") + 1, form
                assert span["start"] < span["end"] <= len(source["fault"]), form
                print(f"{args.runtime}: fault span {span}")
            elif args.case == "capture":
                cancel_capture(host, turn, state, sid, pid, source)
            else:
                host.await_value(turn, lambda row: row["status"] == "streaming")
                # Give the already warm peer time to enter the synchronous loop.
                time.sleep(1)
                host.send(turn + "/cancel", {})
                host.await_value(turn, lambda row: row["status"] == "cancelled")
                BLOCK(host, sid, source["read"], "41")
                restored_pid = peer_pid(state)
                if tool == "py3":
                    BLOCK(host, sid, source["live"], "123 99")
                    assert restored_pid == pid, (pid, restored_pid)
                else:
                    BLOCK(host, sid, source["live"], "nil")
                    assert restored_pid != pid, (pid, restored_pid)
                print(f"{args.runtime}: peer PID {pid} -> {restored_pid}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("binary", "packages", "resources"):
        parser.add_argument(key, type=lambda s: Path(s).resolve(strict=True))
    parser.add_argument("runtime", help="runtime package directory name")
    parser.add_argument("case", choices=("busy", "fault", "capture"))
    parser.add_argument("--interpreter")
    check(parser.parse_args())
