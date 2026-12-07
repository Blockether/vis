"""Run native goals with a locked session runtime and a loopback model."""

import argparse
import json
from pathlib import Path
import runpy
import shutil
import tempfile

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
LIMIT = "Test one budgeted reply."
OBJECTIVE = "Verify the four blue cards."
DONE = "All four cards checked."
SEED = "Write a plain answer for the next turn."
FOLLOWUP = "Check that the last answer is in this conversation."
HISTORY = "The previous reply is in the request."


def run(host, workspace, requests):
    runtimes = host.send("/v1/runtimes")["runtimes"]
    assert len(runtimes) == 1, runtimes
    runtime = runtimes[0]

    def session():
        sid = host.send("/v1/sessions", {"channel": "tui", "root": str(workspace),
                                         "runtime_id": runtime["id"]}, timeout=75)["id"]
        return f"/v1/sessions/{sid}"

    def turn(base, text):
        turns = base + "/turns"
        tid = host.send(turns, {"request": text})["turn_id"]
        path = f"{turns}/{tid}"
        result = host.await_value(path, lambda v: v["status"] in {"completed", "failed", "cancelled"})
        assert result["status"] == "completed", result
        return result, host.send(path + "/trace")

    base = session()
    commands = host.send(base + "/slashes?channel=tui")["commands"]
    assert any(row["name"] == "/goal" and row.get("saveable") for row in commands), commands
    result, _ = turn(base, f"/goal --budget 1 {LIMIT}")
    assert "budget reached" in json.dumps(result["content"]), result
    limited = host.send(base)["goal"]
    assert limited["status"] == "budget_limited" and limited["iterations_used"] == 1, limited
    assert limited["iteration_budget"] == 1 and limited["tokens_used"] > 0, limited
    assert requests == ["budget"], requests
    turn(base, "/goal --clear")
    assert host.send(base)["goal"]["status"] == "cleared"
    assert requests == ["budget"], requests

    base = session()
    result, trace = turn(base, f"/goal --budget 2 {OBJECTIVE}")
    assert DONE in json.dumps(result["content"]), (result, trace)
    goal = host.send(base)["goal"]
    assert goal["status"] == "complete" and goal["objective"] == OBJECTIVE, goal
    assert goal["iteration_budget"] == 2 and goal["iterations_used"] == 1, goal
    assert requests == ["budget", "tool", "done"], (requests, trace)

    turn(base, SEED)
    result, trace = turn(base, FOLLOWUP)
    assert HISTORY in json.dumps(result["content"]), (result, trace)
    assert requests == ["budget", "tool", "done", "seed", "history"], requests
    usage = host.send(base + "/usage")["usage"]
    health = usage["health"]
    assert health["token_count_source"] == "byte-estimate", health
    assert any(row["label"] == "System instructions" for row in health["breakdown"]), health
    assert health["last_request_tokens"] == result["utilization"]["last_request_tokens"], health
    assert usage["cache_read_share_percent"] == 0, usage
    assert isinstance(usage["reusable_prefix_estimated"], bool), usage


def script(requests, body):
    messages = body["messages"]
    fields = json.dumps(messages)
    if any(m["role"] == "user" and FOLLOWUP in json.dumps(m) for m in messages):
        previous = any(m["role"] == "assistant" and DONE in json.dumps(m) for m in messages)
        requests.append("history" if previous else "missing history")
        return {"content": HISTORY if previous else "No previous reply."}, "stop"
    if any(m["role"] == "user" and SEED in json.dumps(m) for m in messages):
        requests.append("seed")
        return {"content": DONE}, "stop"
    if LIMIT in fields:
        requests.append("budget")
        return {"content": "Progress, not completion."}, "stop"
    results = [m for m in messages if m["role"] == "tool"]
    if results:
        requests.append("done")
        text = DONE if "GOAL TOOL OK" in json.dumps(results) else json.dumps(results)
        return {"content": text}, "stop"
    if OBJECTIVE not in fields or 'goal_status' not in fields:
        requests.append("missing context")
        return {"content": "The goal is not in the model context."}, "stop"
    requests.append("tool")
    code = (f"assert session['goal_objective'] == {OBJECTIVE!r}, session\n"
            "assert session['goal_status'] == 'active'\n"
            "assert update_goal(status='complete')['goal_status'] == 'complete'\n"
            "print('GOAL TOOL OK')")
    [tool] = body["tools"]
    definition = tool["function"]
    [parameter] = definition["parameters"]["required"]
    return {"tool_calls": [{"index": 0, "id": "goal-update", "type": "function", "function": {
        "name": definition["name"], "arguments": json.dumps({parameter: code}),
    }}]}, "tool_calls"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis-micro")
    parser.add_argument("--packages", type=Path, required=True, help="The staged runtimes directory.")
    parser.add_argument("--resources", type=Path, required=True, help="The staged gateway resources directory.")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    args.text_only = True  # Discover the installed package, not the legacy worker.
    requests = []
    with (tempfile.TemporaryDirectory(prefix="vg-goals-") as temp,
          LIVE["provider"](chat=lambda body: script(requests, body)) as port):
        root = Path(temp).resolve()
        workspace = root / "workspace"
        workspace.mkdir()
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
        state = root / "state"
        shutil.copytree(args.packages, state / "runtimes")
        env = {"VIS_GATEWAY_RESOURCES": str(args.resources.resolve(strict=True))}
        with LIVE["gateway"](args, state, root / "user", reuse=True, extra_env=env) as host:
            run(host, workspace, requests)
    print("Goal control, the guest goal update and prior-turn history passed.")


if __name__ == "__main__":
    main()
