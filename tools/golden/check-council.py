#!/usr/bin/env python3
"""Check native Council turns with a private home and a loopback provider."""
from contextlib import contextmanager
import json
from pathlib import Path
import subprocess
import sys
import time
from urllib.error import HTTPError
from urllib.request import Request, urlopen

from replay import address
from provider import provider
from harness import ROOT, isolated_home, ready, stop


@contextmanager
def gateway(binary, home, token, env):
    log = home / "gateway.log"
    command = [binary, "gateway", "start", "--host", "127.0.0.1", "--port", "0",
               "--token-file", token, "--db", env["VIS_DB_PATH"], "--require-token"]
    with log.open("wb") as stream:
        process = subprocess.Popen(command, cwd=home / "workspace", env=env,
                                   stdout=stream, stderr=stream, start_new_session=True)
        try:
            url, port = address(process, log, 20)
            ready(process, token.read_text().strip(), port, timeout=20)
            yield url
        except BaseException:
            print(log.read_text().replace(token.read_text().strip(), "<token>"), file=sys.stderr)
            raise
        finally:
            stop(process)


def check(url, token, workspace):
    headers = {"authorization": f"Bearer {token}", "x-vis-gateway-secret": token,
               "x-vis-client": "vis-sdk", "content-type": "application/json",
               "x-vis-protocol": "24", "x-vis-min-gateway-protocol": "24"}

    def call(path, body=None):
        data = None if body is None else json.dumps(body).encode()
        req = Request(url + path, data=data, headers=headers)
        try:
            with urlopen(req, timeout=5) as response:
                return json.load(response)
        except HTTPError as error:
            raise AssertionError((path, error.code, error.read().decode())) from None

    token_header = call("/v1/clients", {"name": "council-fixture"})["client_id"]
    headers["x-vis-client-id"] = token_header
    sid = call("/v1/sessions", {"channel": "tui", "root": str(workspace), "title": "Council fixture",
                                "runtime_id": "python", "extensions": [], "idempotency_key": "tui:council-fixture"})["id"]
    base = f"/v1/sessions/{sid}"
    turn = call(f"{base}/turns", {"request": "Council fixture leader", "idempotency_key": "council-fixture"})["turn_id"]
    deadline = time.monotonic() + 24
    result = {}
    while time.monotonic() < deadline:
        turns = call(f"{base}/turns")["turns"]
        result = next((t for t in turns if t["turn_id"] == turn), {})
        if result.get("status") in ("completed", "failed", "cancelled"):
            break
        time.sleep(0.1)
    assert result["status"] == "completed", result
    assert "Both children finished. The first used copper." in json.dumps(result["content"]), result
    for task, expected in (("t1", "First child used copper."), ("t2", "Second child completed.")):
        record = call(f"{base}/tasks/{task}?include_record=true")
        assert record["task"]["state"] == "done", record
        assert record["record"]["answer"] == expected, record
    entries = call(f"{base}/council/entries")["entries"]
    assert sorted(e["content"] for e in entries) == sorted([
        "Council fixture child asks", "Council fixture child works", "Use copper or brass?", "Use copper.",
    ]), entries
    question = next(e for e in entries if e["content"] == "Use copper or brass?")
    answer = next(e for e in entries if e["content"] == "Use copper.")
    assert answer["reply_to"] == question["entry_id"], (question, answer)
    for ordinal in ("a1", "a2"):
        child = call(f"{base}/agents/{ordinal}/timeline")
        assert child["items"][-1]["status"] == "completed", child
    print("Council loopback: both children finished and the leader answered the question")


def main():
    binary = Path(sys.argv[1]).resolve(strict=True)
    if len(sys.argv) > 2:
        golden = Path(sys.argv[2]).resolve(strict=True)
        for name, count in (("council-idle", 15), ("subagents-idle", 10)):
            with isolated_home() as (home, token, env), provider() as port:
                env["VIS_TEST_PROVIDER_PORT"] = str(port)
                with gateway(binary, home, token, env) as url:
                    run = subprocess.run([golden, "replay", url, "--shadow-home", home,
                                          "--token-file", token, name],
                                         text=True, capture_output=True, check=True, timeout=30, cwd=ROOT)
                    print(run.stdout, end="")
                    assert f"{name}: {count} match, 0 absent-backend, 0 diff, 0 unimplemented;" in run.stdout, run.stdout
    with isolated_home() as (home, token, env), provider(council=True) as port:
        env["VIS_TEST_PROVIDER_PORT"] = str(port)
        with gateway(binary, home, token, env) as url:
            check(url, token.read_text().strip(), home / "workspace")


if __name__ == "__main__":
    main()
