#!/usr/bin/env python3
"""Inject attach control failures into a recorded reconnect and compare PTY cells."""

import argparse
import copy
import json
import os
from pathlib import Path
import runpy
import subprocess
from contextlib import ExitStack

helper = runpy.run_path(str(Path(__file__).with_name("queue-reconnect.py")))
APP, BIN, gateway, data = (helper[name] for name in ("APP", "BIN", "gateway", "data"))


def world(status):
    world = json.loads((APP / "e2e/worlds/reconnect.json").read_text())
    exchanges = world["exchanges"]
    resume, = (e for e in exchanges if e.get("trigger") == 2)
    reopened, = (e for e in exchanges if e["request"]["path"] == "/v1/attach"
                 and not e["response"]["closed"])
    refused = copy.deepcopy(resume)
    refused["response"].update(status=status, data=json.dumps({"error": {"message": "Fixture refusal"}}))
    exchanges.insert(exchanges.index(resume), refused)
    control = json.loads(resume["request"]["body"])
    control["attach"][0]["attach_id"] = 2
    resume["request"]["body"] = json.dumps(control)
    body = json.loads(resume["response"]["data"])
    body["attached"][0]["attach_id"] = 2
    resume["response"]["data"] = json.dumps(body)
    resume["trigger"] = 3
    for chunk in reopened["response"]["chunks"][1:]:
        frame = data(chunk)
        frame["attach_id"] = 2
        prefix = chunk["data"].split("data: ", 1)[0]
        chunk["data"] = f"{prefix}data: {json.dumps(frame)}\n\n"
        chunk["after_request"] = 3
    return world


def check_wire(trace, status):
    exchanges = json.loads(trace.read_text())["exchanges"]
    streams = [e for e in exchanges if e["request"]["path"] == "/v1/attach"]
    controls = [e for e in exchanges if e["request"]["path"].startswith("/v1/attach/")]
    assert len(streams) == 2, "One reconnect for the SSE loss, none for the refusal"
    assert [e["response"]["status"] for e in controls] == [200, status, 200]
    first, second = [json.loads(e["request"]["body"])["attach"][0] for e in controls[1:]]
    assert first["attach_id"] == 1 and second == (first | {"attach_id": 2})
    assert first["after"] == 1
    assert controls[1]["request"]["path"] == controls[2]["request"]["path"]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--client", choices=("candidate", "reference", "both"), default="both")
    args = parser.parse_args()
    clients = ("reference", "candidate") if args.client == "both" else (args.client,)
    for status in (413, 500):
        for theme in ("dark", "light"):
            base = args.output.resolve() / str(status) / theme
            for client in clients:
                out = base / client
                (out / "gates").mkdir(parents=True)
                screens = out / "screens"
                (out / "world.json").write_text(json.dumps(world(status)))
                # Let the async cold reads finish before the first stream closes.
                scene = (APP / "e2e/scenarios/reconnect.tuid").read_text()
                (out / "scene.tuid").write_text(scene.replace("release 1", "sleep 1500\nrelease 1"))
                env = os.environ | {"TUIDIFF_GATE_DIR": str(out / "gates"),
                                    "TUIDIFF_SCENARIO": str(out / "scene.tuid"),
                                    "TUIDIFF_WORKSPACE": str(out / "project")}
                with ExitStack() as stack:
                    replay = gateway(stack, ["replay", str(out / "world.json")], out / "replay.log", env)
                    trace = out / "wire.json"
                    recorder = gateway(stack, ["record", "--upstream", replay, "--token", "fixture",
                                               "--out", str(trace)], out / "record.log", env)
                    subprocess.run([APP / f"e2e/{client}.sh", "session", theme, screens, recorder],
                                   check=True, env=env, cwd=APP)
                check_wire(trace, status)
            if args.client == "both":
                subprocess.run([BIN, "compare", base / "reference/screens", base / "candidate/screens"], check=True)
            print(f"HTTP {status}, {theme}: recovery proof passed", flush=True)


if __name__ == "__main__":
    main()
