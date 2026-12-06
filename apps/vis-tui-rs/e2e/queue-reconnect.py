#!/usr/bin/env python3
"""Replay a failed queue read and record both clients' next attach controls."""

import argparse
import copy
import json
import os
from pathlib import Path
import subprocess
import time
from contextlib import ExitStack

APP = Path(__file__).resolve().parents[1]
BIN = Path(os.environ.get("TUIDIFF_BIN", APP / "target/debug/tuidiff")).resolve()


def data(chunk):
    return json.loads(chunk["data"].split("data: ", 1)[1])


def world(client):
    # Start with the recorded same-epoch reconnect, not a mock gateway.
    source = json.loads((APP / "e2e/worlds/reconnect.json").read_text())
    exchanges = source["exchanges"]
    first, second = [e for e in exchanges if e["request"]["path"] == "/v1/attach"]
    sid = data(first["response"]["chunks"][1])["session_id"]
    turns = f"/v1/sessions/{sid}/turns"
    initial = next(e for e in exchanges if e["request"].get("query") == [["status", "queued"]])
    a, b, c = (f"00000000-0000-4000-8000-00000000000{i}" for i in range(1, 4))

    def row(id, text, position):
        return {"turn_id": id, "session_id": sid, "status": "queued", "request": text,
                "display_request": text, "request_kind": "user", "role": "assistant",
                "content": [], "queue_position": position, "created_at": 1796527199968}

    def http(exchange, payload, status=200):
        exchange["response"].update(data=json.dumps(payload), status=status)

    refusal = {"error": {"type": "unavailable", "message": "Fixture failure"}}
    failed = copy.deepcopy(initial)
    fresh = copy.deepcopy(initial)
    http(initial, {"turns": [row(a, "Original queue A", 1), row(b, "Original queue B", 2)],
                   "queue_paused": None})
    http(failed, refusal, 503)
    failed["trigger"] = 3
    http(fresh, {"turns": [row(c, "Canonical queue after reconnect", 1)], "queue_paused": None})
    move = copy.deepcopy(initial)
    move["request"] = {"method": "PATCH", "path": f"{turns}/{b}",
                       "body": '{"queue_position":1}'}
    http(move, refusal, 503)
    exchanges.extend([move, failed, fresh])
    first["response"]["chunks"][-1]["after_request"] = 3
    chunks = second["response"]["chunks"]
    chunk = chunks[1]
    frame = data(chunk)
    if client == "candidate":
        # The cold reply and queue state are fault-injection overlays.
        control = next(e for e in exchanges if e.get("trigger") == 2)
        plan = json.loads(control["request"]["body"])
        for field in ("after", "epoch"):
            del plan["attach"][0][field]
        control["request"]["body"] = json.dumps(plan)
        del frame["missed"]
        frame["reset"] = True
    else:
        # A title event confirms reconnect without relying on turn settlement.
        frame["missed"] = []
        title = {"type": "session.title_updated", "session_id": sid, "seq": frame["seq"] + 1,
                 "title": "Queue reconnect ready", "ts": frame["server_time_ms"], "schema": 1}
        chunks.append({"at_ms": 0, "after_request": chunk["after_request"],
                       "data": f"id: {title['seq']}\nevent: {title['type']}\ndata: {json.dumps(title)}\n\n"})
    chunk["data"] = f"id: {frame['seq']}\nevent: session.attached\ndata: {json.dumps(frame)}\n\n"
    return source


def gateway(stack, args, log, env):
    output = stack.enter_context(log.open("w"))
    process = subprocess.Popen([BIN, "gateway", *args, "--port", "0"], env=env,
                               stdout=output, stderr=subprocess.STDOUT)

    def stop():
        if process.poll() is None:
            process.terminate()
            try:
                process.wait(timeout=5)
            except subprocess.TimeoutExpired:
                process.kill()
                process.wait()

    stack.callback(stop)
    deadline = time.monotonic() + 10
    while time.monotonic() < deadline and process.poll() is None:
        for line in log.read_text().splitlines():
            if line.startswith("Gateway: "):
                return line.split()[1]
        time.sleep(0.05)
    raise RuntimeError(f"Gateway did not start: {log}")


def verify(client, trace):
    exchanges = json.loads(trace.read_text())["exchanges"]
    stream = [(i, [data(c) for c in e["response"]["chunks"] if "data: " in c["data"]])
              for i, e in enumerate(exchanges) if e["request"]["path"] == "/v1/attach"]
    controls = [(i, json.loads(e["request"]["body"])["attach"][0])
                for i, e in enumerate(exchanges) if e["request"]["path"].startswith("/v1/attach/")]
    queue = [(i, e["response"]["status"]) for i, e in enumerate(exchanges)
             if e["request"].get("query") == [["status", "queued"]]]
    ref = client == "reference"
    assert len(stream) == len(controls) == 2, (stream, controls)
    epoch = stream[0][1][0]["epoch"]
    assert stream[1][1][0]["epoch"] == epoch, stream
    reset, = (frame["reset"] for frame in stream[1][1] if frame["type"] == "session.attached")
    assert reset is not ref
    assert [status for _, status in queue] == ([200, 503] if ref else [200, 503, 200]), queue
    move, = (i for i, e in enumerate(exchanges) if e["request"]["method"] == "PATCH"
             and "/turns/" in e["request"]["path"] and e["response"]["status"] == 503)
    assert queue[0][0] < move < queue[1][0] < stream[1][0] < controls[1][0], (queue, stream, controls)
    entry = controls[1][1]
    screen = trace.with_name("after-reconnect.txt").read_text()
    if ref:
        assert entry["after"] == 1 and entry["epoch"] == epoch, entry
        assert "Original queue B" in screen, screen
        print("Reference: DIFFERENT by intent: client.clj:2397 (sent after=1, no queue read)")
    else:
        assert "after" not in entry and "epoch" not in entry, entry
        assert stream[1][0] < queue[2][0], (queue, stream)
        assert "Original queue" not in screen, screen
        print("Rust: omitted after and epoch, then read the canonical queue (HTTP 200)")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--client", choices=("candidate", "reference", "both"), default="both")
    args = parser.parse_args()
    clients = ("candidate", "reference") if args.client == "both" else (args.client,)
    for client in clients:
        out = args.output.resolve() / client
        out.mkdir(parents=True)
        (out / "gates").mkdir()
        (out / "world.json").write_text(json.dumps(world(client)))
        scenario = (APP / "e2e/scenarios/queue-reconnect.tuid").read_text()
        if client == "reference":
            # Clear the failure notice so that the new tab title is visible.
            settle = 'wait-text "Could not move the queued message" 30000\ntick 4000'
            marker = "Queue reconnect ready"
        else:
            # Keep the clock fixed so that the timed queue retry does not run.
            settle = "sleep 500"
            marker = "Canonical queue after reconnect"
        (out / "scene.tuid").write_text(scenario.replace("SETTLE", settle).replace("RESULT_TEXT", marker))
        env = os.environ | {"TUIDIFF_BIN": str(BIN), "TUIDIFF_GATE_DIR": str(out / "gates"),
                            "TUIDIFF_SCENARIO": str(out / "scene.tuid"),
                            "TUIDIFF_WORKSPACE": str(out / "project")}
        with ExitStack() as stack:
            replay = gateway(stack, ["replay", str(out / "world.json")], out / "replay.log", env)
            trace = out / "wire.json"
            recorder = gateway(stack, ["record", "--upstream", replay, "--token", "fixture",
                                       "--out", str(trace)], out / "record.log", env)
            subprocess.run([APP / f"e2e/{client}.sh", "session", "dark", out, recorder],
                           check=True, env=env, cwd=APP)
            verify(client, trace)


if __name__ == "__main__":
    main()
