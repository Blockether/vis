"""Replay the same calls through the three public SDKs on one loopback fixture."""

import asyncio
import json
import os
import subprocess
import sys
from pathlib import Path

from blockether import vis
from test_client import endpoint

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
    cases = json.loads((ROOT / "contract/fixtures/session-tools.json").read_text())
    assert set(cases) == {row["name"] for row in rows}
    for row in rows:
        name = row["name"]
        kwargs = cases[name]
        requests.append({"name": name, "args": [], "kwargs": kwargs})
        answers.append(results.get(row.get("result"), name))
    requests.extend(
        [
            {"name": "board.read", "args": ["a"], "kwargs": {"detail": True}},
            {"name": "board.missing", "args": ["b"], "kwargs": {}},
        ]
    )
    answers.extend([{"nested": [1, False, None]}, {"failure": "missing tool"}])
    requests.append({"name": "browser.tabs.list", "args": [], "kwargs": {}})
    answers.append({"status": 409, "code": "browser_inactive"})
    received = []

    sessions = [SID if i % 2 == 0 else "second" for i in range(len(requests))]

    def respond(method, path, body):
        sid = sessions[len(received)]
        assert (method, path) == ("POST", f"/v1/sessions/{sid}/tools")
        received.append(json.loads(body))
        value = answers[len(received) - 1]
        if value == answers[-1]:
            return 409, {
                "error": {
                    "type": "browser_inactive",
                    "message": "Start the browser.",
                    "is_public": True,
                }
            }
        if value == answers[-2]:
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
        for label, actual in clients({"url": url}, requests, sessions):
            check(label, actual)


def invoke(tools, row):
    if row["args"]:
        return tools.call(row["name"], row["args"], row["kwargs"])
    for part in row["name"].split("."):
        tools = getattr(tools, part)
    return tools(**row["kwargs"])


def failure(error):
    if isinstance(error, vis.errors.GatewayError):
        return {"status": error.status, "code": error.code}
    return {"failure": str(error)}


async def async_calls(options, requests, sessions):
    actual = []
    async with vis.create_async_client(**options) as client:
        for row, sid in zip(requests, sessions, strict=True):
            try:
                actual.append(await invoke(client.session(sid).tools, row))
            except RuntimeError as error:
                actual.append(failure(error))
    return actual


def clients(options, requests, sessions):
    actual = []
    with vis.create_client(**options) as client:
        for row, sid in zip(requests, sessions, strict=True):
            try:
                actual.append(invoke(client.session(sid).tools, row))
            except RuntimeError as error:
                actual.append(failure(error))
    yield "Python", actual
    yield "Async Python", asyncio.run(async_calls(options, requests, sessions))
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
            command,
            text=True,
            input=json.dumps(
                {"options": options, "requests": requests, "sessions": sessions}
            ),
            timeout=40,
        )
        yield label, json.loads(output)


def live():
    """Use a dedicated idle session with marker.txt and no running browser."""
    options = {
        "url": os.environ["VIS_GATEWAY_URL"],
        "token": os.environ["VIS_GATEWAY_TOKEN"],
    }
    sid = os.environ["VIS_TEST_SESSION_ID"]

    def request(name, **kwargs):
        return {"name": name, "kwargs": kwargs, "args": []}

    def compare(rows):
        results = list(clients(options, rows, [sid] * len(rows)))
        assert len(results) == 4
        expected = results[0][1]
        for label, answers in results:
            assert answers == expected, label
            print(f"{label}: {len(answers)} live results matched")
        return expected

    hit, file, missing, doc, found, shells, inactive = compare(
        [
            request("grep", query="Vis SDK parity marker", max_pages=None),
            request("show", path="marker.txt"),
            request("show", path="missing-file.txt"),
            request("doc", target="grep"),
            request("apropos", pattern="grep"),
            request("shell_operation", operation="list"),
            request("browser.tabs.list"),
        ]
    )
    assert "marker.txt" in hit and "Vis SDK parity marker" in file
    assert "failure" in missing
    assert "grep" in doc and "grep" in str(found)
    assert isinstance(shells, list)
    assert inactive == {"status": 409, "code": "browser_inactive"}
    with vis.create_client(**options) as client:
        browser = client.session(sid).tools.browser
        browser.start(engine="webkit")
        try:
            tab = browser.tabs.open()
            tabs, profiles = compare(
                [request("browser.tabs.list"), request("browser.profiles.list")]
            )
            assert tab in tabs and tab["profile"] in profiles
            if other := os.environ.get("VIS_TEST_SECOND_SESSION_ID"):
                assert other != sid
                checks = [request("browser.tabs.list")] * 3
                for label, results in clients(options, checks, [sid, other, sid]):
                    assert results == [tabs, inactive, tabs], label
                    print(f"{label}: two sessions isolated on one client")
        finally:
            browser.stop()


if __name__ == "__main__":
    if sys.argv[2:] == ["--live"]:
        live()
    else:
        run()
