"""Replay the same calls through the three public SDKs on one loopback fixture."""

import json
import os
import subprocess
import sys
from pathlib import Path

from blockether import vis
from test_client import _HANDSHAKE, endpoint

ROOT = Path(__file__).resolve().parents[5]
SID = "245ade54-9f62-4e8d-ae2b-7ca1c8b53758"
SDK = ROOT / "plugins/sdk"


def run():
    rows = json.loads((ROOT / "contract/schema/session-services.json").read_text())[
        "x-vis-session-tools"
    ]
    tab = {"id": "T", "engine": "webkit", "profile": "X"}
    results = {"tab": tab, "tabs": [tab], "profiles": ["X"], "posts": [], "empty": None}
    requests = []
    answers = []
    for row in rows:
        name = row["name"]
        kwargs = {p["name"]: p["name"] for p in row["params"] if p["kind"] == "needs"}
        if name == "grep":
            kwargs = {"query": "hello '世界'\n", "context": 1}
        if name == "browser.start":
            kwargs = {"engine": "webkit"}
        requests.append({"name": name, "args": [], "kwargs": kwargs})
        answers.append(results.get(row.get("result"), name))
    requests.extend(
        [
            {"name": "board.read", "args": ["a"], "kwargs": {"detail": True}},
            {"name": "board.missing", "args": ["b"], "kwargs": {}},
        ]
    )
    answers.extend([{"nested": [1, False, None]}, {"failure": "missing tool"}])
    received = []

    def respond(method, path, body):
        assert (method, path) == ("POST", f"/v1/sessions/{SID}/tools")
        received.append(json.loads(body))
        value = answers[len(received) - 1]
        if value == answers[-1]:
            return 200, {
                "status": "failure",
                "error": {"type": "Missing", "message": "missing tool"},
            }
        return 200, {"status": "success", "result": value}

    def check(label, actual):
        assert received == requests, (label, received)
        assert actual == answers, (label, actual)
        print(f"{label}: {len(actual)} requests and results matched")
        received.clear()

    with endpoint(respond, handshake=True) as (url, _):
        actual = []
        with vis.Client.gateway(url) as client, client.bind(session=SID):
            for row in requests:
                tool = vis.tools
                for part in row["name"].split("."):
                    tool = getattr(tool, part)
                try:
                    actual.append(tool(*row["args"], **row["kwargs"]))
                except RuntimeError as error:
                    actual.append({"failure": str(error)})
        check("Python", actual)
        package = Path(sys.argv[1]).resolve()
        assert (package / "vis.clj").is_file(), package
        for label, command in [
            ("TypeScript", ["node", SDK / "parity/run.mjs"]),
            (
                "Babashka",
                [
                    "bb",
                    "-cp",
                    os.pathsep.join(map(str, (SDK, package))),
                    SDK / "parity/run.clj",
                ],
            ),
        ]:
            output = subprocess.check_output(
                [*command, url, SID, str(_HANDSHAKE["protocol"]["const"])],
                text=True,
                input=json.dumps(requests),
                timeout=40,
            )
            check(label, json.loads(output))


if __name__ == "__main__":
    run()
