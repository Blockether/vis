#!/usr/bin/env python3
"""Fork real jailed turns and check independent worker state."""

import argparse
import json
from pathlib import Path
import runpy
import tempfile


LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
SOURCES = {
    "set fork value": "fork_value = 41; print(fork_value)",
    "change fork value": "fork_value = 42; print(fork_value)",
    "change child value": "fork_value = 99; print(fork_value)",
    "read fork value": "print(fork_value)",
}


def chat(body):
    messages = body["messages"]
    tail = messages[-1]
    if tail.get("role") == "user":
        content = json.dumps(tail.get("content", ""))
        for name, code in SOURCES.items():
            if name in content:
                return ({"tool_calls": [{"index": 0, "id": "fork-call",
                         "type": "function", "function": {"name": "py3",
                         "arguments": json.dumps({"code": code})}}]}, "tool_calls")
    return {"content": "Fork check done."}, "stop"


def turn(host, sid, request, stdout):
    base = f"/v1/sessions/{sid}/turns"
    result = host.send(base, {"request": request})
    tid = result["turn_id"]
    path = f"{base}/{tid}"
    row = host.await_value(path, lambda v: v["status"] in {"completed", "failed"}, timeout=90)
    assert row["status"] == "completed", row
    steps = host.send(path + "?include=trace")["trace"]["iterations"]
    form = steps[0]["forms"][0]
    assert form.get("stdout", "").strip() == stdout, form
    return tid


def refusal(host, path, body, code):
    try:
        host.send(path, body)
    except RuntimeError as error:
        _, separator, response = str(error).partition(": HTTP 409 ")
        assert separator and json.loads(response)["error"]["type"] == code, error
        return
    raise AssertionError(f"Expected a fork refusal: {code}")


def check(args):
    with tempfile.TemporaryDirectory(prefix="vis-fork-state-") as temp, LIVE["provider"](chat=chat) as port:
        work = Path(temp).resolve()
        state, user = work / "state", work / "user"
        project_dir = work / "project"
        project_dir.mkdir()
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
        with LIVE["gateway"](args, state, user) as host:
            parent = host.send("/v1/sessions", {"channel": "tui", "root": str(project_dir),
                                               "runtime_id": host.runtime_id})["id"]
            blank = host.send("/v1/sessions", {"channel": "tui", "root": str(project_dir),
                                              "runtime_id": host.runtime_id})["id"]
            first = turn(host, parent, "set fork value", "41")
            second = turn(host, parent, "change fork value", "42")
            endpoint = f"/v1/sessions/{parent}/forks"
            child = host.send(endpoint, {"through_turn_id": first})["session"]["id"]
            latest = host.send(endpoint, {})["session"]["id"]
            turn(host, child, "read fork value", "41")
            turn(host, latest, "read fork value", "42")
            copied = host.send(f"/v1/sessions/{latest}/turns")["turns"]
            first_copy = next(row["turn_id"] for row in copied if row["position"] == 1)
            nested = host.send(f"/v1/sessions/{latest}/forks", {
                "through_turn_id": first_copy,
            })["session"]["id"]
            turn(host, nested, "read fork value", "41")
            turn(host, child, "change child value", "99")
            turn(host, parent, "read fork value", "42")
        _, resources = LIVE["staged_paths"]()
        env = {"VIS_GATEWAY_RESOURCES": str(resources), "VIS_NO_AUTO_INSTALL": "1"}
        with LIVE["gateway"](args, state, user, reuse=True, extra_env=env) as host:
            turn(host, child, "read fork value", "99")
            turn(host, parent, "read fork value", "42")
            reopened = host.send(endpoint, {"through_turn_id": second})["session"]["id"]
            turn(host, reopened, "read fork value", "42")
            for _ in range(8):
                turn(host, parent, "read fork value", "42")
            refusal(host, endpoint, {"through_turn_id": first}, "fork-failed")
        print("Historical, latest and nested forks restore independent state; pruned forks fail.")

        # Keep the runtime store present, but not the exact pinned package.
        installed = state / "runtimes"
        installed.rename(work / "unavailable-runtimes")
        installed.mkdir()
        with LIVE["gateway"](args, state, user, reuse=True, extra_env=env) as host:
            refusal(host, f"/v1/sessions/{blank}/forks", {}, "no-turns")
            refusal(host, endpoint, {"through_turn_id": blank}, "unknown-turn")
            transcript_fork = host.send(endpoint, {})["session"]["id"]
            turns = host.send(f"/v1/sessions/{transcript_fork}/turns")["turns"]
            assert turns, "Fork lost the transcript without the pinned package"
        print("Fork keeps the transcript without the pinned package.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("binary", type=lambda path: Path(path).resolve())
    check(parser.parse_args())
