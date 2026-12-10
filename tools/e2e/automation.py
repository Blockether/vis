#!/usr/bin/env python3
"""Run a scheduled turn and collect its signed callback and relay alert."""

import argparse
import base64
from contextlib import contextmanager
import hashlib
import hmac
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
import signal
from pathlib import Path
from queue import Queue
import runpy
import tempfile
from threading import Event, Thread
import time
from urllib.parse import urlencode

FIXTURE = runpy.run_path(str(Path(__file__).with_name("client-extensions.py")))
LIVE = FIXTURE["LIVE"]
PROVIDER = FIXTURE["PROVIDER"]
request = FIXTURE["request"]
open_request = FIXTURE["open_request"]
NAME = "Automation fixture"
PROMPT = "Run the scheduled fixture."
ANSWER = "The scheduled fixture ran."
GRANT = "fixture-grant-not-a-credential"


def scripted_turn(messages):
    if any(PROMPT in json.dumps(m.get("content", "")) for m in messages if m.get("role") == "user"):
        return {"content": ANSWER}, "stop"
    return None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis")
    for name in ("packages", "resources"):
        parser.add_argument("--" + name, type=Path)
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    if bool(args.packages) != bool(args.resources):
        parser.error("Set both --packages and --resources, or use the staged inputs.")
    if args.packages:
        args.packages = args.packages.resolve(strict=True)
        args.resources = args.resources.resolve(strict=True)
    PROVIDER.council_script = scripted_turn
    deliveries = Queue()

    class Receiver(BaseHTTPRequestHandler):
        def log_message(self, *_):
            pass

        def do_POST(self):
            body = self.rfile.read(int(self.headers["content-length"]))
            deliveries.put((self.path, self.headers, body))
            self.send_response(204)
            self.end_headers()

    with ThreadingHTTPServer(("127.0.0.1", 0), Receiver) as receiver:
        thread = Thread(target=receiver.serve_forever)
        thread.start()
        try:
            with tempfile.TemporaryDirectory(prefix="vg-automation-") as temp, PROVIDER.provider(council=True) as port:
                args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
                root = Path(temp)
                project_dir = root / "project"
                project_dir.mkdir()
                with LIVE["gateway"](args, root / "state", root / "user") as host:
                    run_fixture(host, project_dir, receiver.server_port, deliveries)
            with tempfile.TemporaryDirectory(prefix="vg-automation-restart-") as temp:
                root = Path(temp)
                project_dir = root / "project"
                project_dir.mkdir()
                recovery(args, root, project_dir)
        finally:
            receiver.shutdown()
            thread.join()
    print("Scheduled delivery, stopped-run recovery and one-time catch-up passed.")


@contextmanager
def automation_signals(host, lease):
    path = "/v1/events?" + urlencode({"topic": "vis.automation.#", "scope": "global"})
    with open_request(host, "GET", path, lease=lease, accept="text/event-stream", timeout=30) as stream:
        assert stream.status == 200 and stream.headers.get("Content-Type") == "text/event-stream"
        assert stream.readline().rstrip() == b": ready"
        yield stream


def completed_signal(stream):
    deadline = time.monotonic() + 30
    while time.monotonic() < deadline:
        line = stream.readline()
        assert line, "The topic stream closed before the automation completed."
        if line.startswith(b"data: "):
            signal = json.loads(line[6:])
            if signal["topic"] == "vis.automation.run.completed":
                return signal
    raise AssertionError("No completion signal arrived on the topic stream.")


def run_fixture(host, project_dir, port, deliveries):
    base = f"http://127.0.0.1:{port}"
    # The host must read this at delivery, not only on startup.
    (host.home / "relay.json").write_text(json.dumps({"url": base}))
    lease = request(host, "POST", "/v1/clients", {"kind": "python-sdk", "name": "fixture"})["client_id"]
    request(host, "POST", "/v1/events", {"topic": "vis.automation.changed", "scope": "global", "data": {}},
            lease=lease, expected=403)
    row = host.send("/v1/devices", {"grant": GRANT, "platform": "ios"})
    assert row["device"]["is_relayed"] is True and GRANT not in json.dumps(row), row
    with automation_signals(host, lease) as signals:
        run = check_delivery(host, project_dir, base, deliveries)
        completed = completed_signal(signals)
        assert completed["scope"] == "global" and completed["data"]["run_id"] == run, completed


def check_delivery(host, project_dir, base, deliveries):
    trigger = int(time.time() * 1000) + 3000
    automation = host.send("/v1/automations", {
        "name": NAME, "prompt": PROMPT,
        "target": {"mode": "temporary", "root": str(project_dir)},
        "triggers": [{"kind": "once", "at": trigger}],
        "delivery": {"push": True, "callback": {"url": base + "/callback", "events": ["run.completed"]}},
    })["id"]
    secret = host.send(f"/v1/automations/{automation}/secrets", {"kind": "callback"})["secret"]
    seen = {}
    for _ in range(2):
        path, headers, body = deliveries.get(timeout=30)
        assert path not in seen, path
        seen[path] = headers, body
    headers, body = seen["/callback"]
    payload = json.loads(body)
    assert payload["type"] == "run.completed" and payload["data"]["answer"] == ANSWER, payload
    run = payload["data"]["id"]
    signed = headers["webhook-id"].encode() + b"." + headers["webhook-timestamp"].encode() + b"." + body
    key = base64.b64decode(secret.removeprefix("whsec_"))
    expected = "v1," + base64.b64encode(hmac.digest(key, signed, hashlib.sha256)).decode()
    assert headers["webhook-signature"] == expected
    assert headers["user-agent"] == "Vis-Automations"
    headers, body = seen["/v1/push"]
    alert = json.loads(body)
    assert headers["authorization"] == "Bearer " + GRANT
    assert (alert["title"], alert["body"], alert["data"]["run_id"]) == (NAME, ANSWER, run), alert
    assert alert["data"]["type"] == "automation.run" and alert["data"]["status"] == "completed", alert
    assert (alert["thread_id"], alert["collapse_id"]) == (f"automation:{automation}", f"automation:{run}"), alert
    stored = host.send(f"/v1/automations/runs/{run}")
    assert stored["status"] == "completed" and stored["trigger"] == "once", stored
    return run


def recovery(args, root, project_dir):
    held_request, release = Event(), Event()

    def hold(body):
        if any(LIVE["HOLD"] in json.dumps(m.get("content", ""))
               for m in body.get("messages", []) if m.get("role") == "user"):
            held_request.set()
            release.wait(10)
        return {"content": "The fixture request ended."}, "stop"

    with PROVIDER.provider(chat=hold) as port:
        args.config = args.config.replace(args.config.split("base_url: ", 1)[1].splitlines()[0],
                                          f"http://127.0.0.1:{port}/v1")
        try:
            check_restarts(args, root, project_dir, held_request)
        finally:
            release.set()


def check_restarts(args, root, project_dir, held_request):
    state, user = root / "restart-state", root / "restart-user"
    with LIVE["gateway"](args, state, user) as host:
        automations = "/v1/automations"
        held = host.send(automations, {"name": "Abandoned run", "prompt": LIVE["HOLD"],
                        "target": {"mode": "persistent", "root": str(project_dir)},
                        "triggers": [{"kind": "once", "at": int(time.time() * 1000) + 3600000}]})["id"]
        run = host.send(f"{automations}/{held}/run", {})["id"]
        assert held_request.wait(5), "The loopback provider must have the running request."
        run_path = f"{automations}/runs/{run}"
        host.await_value(run_path, lambda row: row["status"] == "running" and row.get("turn_id"))
        when = int(time.time() * 1000) + 2_500
        missed = host.send(automations, {"name": "Missed one-time run", "prompt": "Scheduled while stopped.",
                          "deliver_only": True, "target": {"mode": "temporary", "root": str(project_dir)},
                          "triggers": [{"kind": "once", "at": when}]})["id"]
        host.process.kill()
        assert host.process.wait(timeout=5) == -signal.SIGKILL
    time.sleep(max(0, when / 1000 - time.time() + 0.1))
    missed_path = f"{automations}/runs?automation_id={missed}"
    for _ in range(2):
        with LIVE["gateway"](args, state, user, reuse=True) as host:
            abandoned = host.send(run_path)
            assert abandoned["status"] == "unknown" and abandoned["finished_at"] > 0, abandoned
            assert abandoned["reason"] == "The gateway stopped before the run finished.", abandoned
            done = host.await_value(missed_path, lambda r: any(run["status"] == "completed" for run in r["runs"]))
            once, = done["runs"]
            assert once["trigger"] == "once" and once["answer"] == "Scheduled while stopped.", once


if __name__ == "__main__":
    main()
