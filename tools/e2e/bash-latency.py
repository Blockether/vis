"""Time a trivial bash tool call in a turn on a warm session worker."""

import argparse
import json
import runpy
import statistics
import tempfile
import time
from pathlib import Path

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))

# The limit for one `bash("echo hi")` on a warm worker, from the call to the result.
LIMIT_MS = 200
RUNS = 7
WARM = "Bash latency warm-up."
TIMED = "Bash latency timed."

# The model block of the timed turn. A top-level call must give the result,
# not a running handle that the model must wait for in a second block.
CODE = {
    WARM: 'print((await bash("echo warm")).out, end="")',
    TIMED: r"""
import json, time
rows = []
for _ in range(RUNS):
    start = time.perf_counter()
    result = await bash("echo hi")
    rows.append({"ms": (time.perf_counter() - start) * 1000,
                 "out": getattr(result, "out", None),
                 "status": getattr(result, "status", None)})
print(json.dumps(rows))
""".replace("RUNS", str(RUNS)),
}
for index in range(RUNS):
    CODE[f"Bash latency single {index}."] = 'print((await bash("echo hi")).out, end="")'


def chat(body):
    """Give one py3 call for the request, then a final text after the tool result."""
    messages = body.get("messages", [])
    if messages and messages[-1].get("role") == "tool":
        return {"content": "Done."}, "stop"
    users = [
        json.dumps(m.get("content", "")) for m in messages if m.get("role") == "user"
    ]
    code = next(
        (code for key, code in CODE.items() if users and key in users[-1]), None
    )
    if code is None:
        return None
    call = {
        "index": 0,
        "id": "bash-latency",
        "type": "function",
        "function": {"name": "py3", "arguments": json.dumps({"code": code})},
    }
    return {"tool_calls": [call]}, "tool_calls"


def turn(host, sid, request):
    """Run one turn and return the form of its tool call."""
    prefix = f"/v1/sessions/{sid}/turns"
    tid = host.send(
        prefix, {"request": request, "idempotency_key": request}, timeout=75
    )["turn_id"]
    end = host.await_value(
        f"{prefix}/{tid}",
        lambda v: v["status"] in {"completed", "failed", "cancelled", "suspended"},
        timeout=120,
    )
    assert end["status"] == "completed", end
    trace = host.send(f"{prefix}/{tid}?include=trace")["trace"]["iterations"]
    forms = [form for step in trace for form in step.get("forms", [])]
    assert len(forms) == 1, trace
    assert not forms[0].get("error"), forms[0]
    return forms[0]


def check(host, project_dir):
    sid = host.send(
        "/v1/sessions",
        {"channel": "tui", "root": str(project_dir), "runtime_id": host.runtime_id},
        timeout=75,
    )["id"]
    # Start the worker and the first shell. Only warm calls count.
    warm = turn(host, sid, WARM)
    assert warm["stdout"].rstrip("\n") == "warm", f"bash did not give its result: {warm}"
    rows = json.loads(turn(host, sid, TIMED)["stdout"].strip().splitlines()[-1])
    assert all(row["out"] == "hi\n" and row["status"] == "exited" for row in rows), rows
    inner = [row["ms"] for row in rows]
    outer = []
    for key in CODE:
        if key.startswith("Bash latency single"):
            form = turn(host, sid, key)
            assert form["stdout"].rstrip("\n") == "hi", form
            outer.append(form["duration_ms"])
    print("bash call in the worker (ms):", [round(ms, 1) for ms in inner])
    print("tool call with one bash (ms):", outer)
    for name, values in (("bash call", inner), ("tool call", outer)):
        median = statistics.median(values)
        assert median < LIMIT_MS, (
            f"{name}: median {median:.1f} ms is not below {LIMIT_MS} ms: {values}"
        )


def check_run(host, project_dir):
    """A block run without a turn uses the kept worker: the same process."""
    sid = host.send(
        "/v1/sessions", {"root": str(project_dir), "runtime_id": host.runtime_id}
    )["id"]
    run = f"/v1/sessions/{sid}/run"
    pids, times = [], []
    for index in range(RUNS):
        start = time.perf_counter()
        reply = host.send(
            run,
            {"code": f"import os\nkept = {index}\nprint(os.getpid())"},
            timeout=120,
        )
        times.append((time.perf_counter() - start) * 1000)
        assert not reply.get("is_error"), reply
        pids.append(reply["result"].strip())
    state = host.send(run, {"code": "print(kept)"}, timeout=60)
    assert state["result"].strip() == str(RUNS - 1), state
    print("block run without a turn (ms):", [round(ms) for ms in times])
    assert len(set(pids)) == 1, f"each block run started a new worker: {pids}"
    warm = statistics.median(times[1:])
    assert warm < LIMIT_MS, (
        f"block run: median {warm:.1f} ms is not below {LIMIT_MS} ms"
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis"
    )
    parser.add_argument(
        "--packages", type=Path, help="A runtime store with the session package."
    )
    parser.add_argument("--resources", type=Path, help="The gateway jail resources.")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    with (
        tempfile.TemporaryDirectory(prefix="vg-bash-latency-") as temp,
        LIVE["provider"](chat=chat) as port,
    ):
        # The product default runs bash without the jail. The jail is optional. Time both.
        for jail in ("false", "true"):
            args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
jail:
  enabled: {jail}
"""
            root = Path(temp).resolve() / f"jail-{jail}"
            project_dir = root / "project"
            project_dir.mkdir(parents=True)
            print(f"jail.enabled: {jail}")
            with LIVE["gateway"](args, root / "state", root / "user") as host:
                check(host, project_dir)
                check_run(host, project_dir)
    print(f"A warm bash tool call gave its result in under {LIMIT_MS} ms.")


if __name__ == "__main__":
    main()
