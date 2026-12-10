#!/usr/bin/env python3
"""Send a jailed guest callback to the client that owns the session manifest."""

import argparse
import importlib
import json
from pathlib import Path
import runpy
import tempfile
import urllib.error
import urllib.request

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
PROVIDER = importlib.import_module("provider")
REQUEST = "Run the client fixture in this session."
DONE = "The client callback returned the fixture value."
SOURCE = "print(await fixture.echo(text='the sample'))"


def scripted_client(messages):
    users = [json.dumps(m.get("content", "")) for m in messages if m.get("role") == "user"]
    if not any(REQUEST in text for text in users):
        return None
    results = [m for m in messages if m.get("role") == "tool"]
    if not results:
        return {"tool_calls": [{
            "index": 0, "id": "client-fixture", "type": "function",
            "function": {"name": "py3", "arguments": json.dumps({"code": SOURCE})},
        }]}, "tool_calls"
    found = "client fixture: the sample" in json.dumps(results[-1].get("content"))
    return {"content": DONE if found else "The client did not return the fixture value."}, "stop"


def open_request(host, method, path, body=None, lease=None, *, accept="application/json", timeout=5):
    token = (host.home / "gateway.token").read_text().strip()
    headers = {
        "authorization": f"Bearer {token}", "accept": accept,
        "content-type": "application/json", "x-vis-client": "vis-tui", "x-vis-client-version": "0.9.2",
        "x-vis-protocol": "25", "x-vis-min-gateway-protocol": "25",
    }
    if lease is not None:
        headers["x-vis-client-id"] = lease
    req = urllib.request.Request(host.url + path, method=method, headers=headers,
                                 data=None if body is None else json.dumps(body).encode())
    client = urllib.request.build_opener(urllib.request.ProxyHandler({}))
    return client.open(req, timeout=timeout)


def request(host, method, path, body=None, lease=None, expected=200):
    try:
        res = open_request(host, method, path, body, lease)
    except urllib.error.HTTPError as error:
        res = error
    with res:
        result = json.load(res)
        assert res.status == expected, (res.status, result)
        return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis")
    for name in ("worker", "sources", "resources"):
        parser.add_argument("--" + name, type=Path, required=True)
    args = parser.parse_args()
    for name in ("binary", "worker", "sources", "resources"):
        setattr(args, name, getattr(args, name).resolve(strict=True))
    PROVIDER.council_script = scripted_client
    with tempfile.TemporaryDirectory(prefix="vg-client-ext-") as temp, PROVIDER.provider(council=True) as port:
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
            owner, other = (request(host, "POST", "/v1/clients", {
                "kind": "python-sdk", "name": name,
            })["client_id"] for name in ("owner", "other"))
            sid = host.send("/v1/sessions", {
                "channel": "tui", "root": str(project_dir), "runtime_id": "python",
            })["id"]
            session = f"/v1/sessions/{sid}"
            symbol = {"name": "fixture.echo", "tag": "observation", "hidden": False, "doc": "Echo text.",
                      "params": ["text"], "varargs": False, "contract": {
                          "version": 1, "name": "fixture.echo", "tag": "observation", "description": "Echo text.",
                          "signature": "(text)", "parameters": [], "returns": {"kind": "any", "name": "Any"},
                      }}
            request(host, "PUT", session + "/client-extensions", {"extensions": [
                {"name": "fixture", "description": "Fixture extension.", "alias": "fixture", "symbols": [symbol]},
            ]}, lease=owner)
            tid = host.send(session + "/turns", {"request": REQUEST, "idempotency_key": "client-fixture"})["turn_id"]
            calls = session + "/client-calls"
            request(host, "GET", calls, lease=other, expected=403)
            import time
            for _ in range(120):
                rows = request(host, "GET", calls, lease=owner)["calls"]
                if rows:
                    break
                time.sleep(0.05)
            else:
                raise AssertionError(host.send(f"{session}/turns/{tid}?include=trace")["trace"])
            call = rows[0]
            assert call["name"] == "fixture.echo" and call["kwargs"] == {"text": "the sample"}, call
            result = {"status": "success", "result": "client fixture: the sample"}
            reply = calls + "/" + call["id"] + "/result"
            request(host, "POST", reply, result, lease=other, expected=403)
            request(host, "POST", reply, result, lease=owner)
            turn = f"{session}/turns/{tid}"
            end = host.await_value(turn, lambda v: v["status"] in {"completed", "failed", "cancelled"})
            assert end["status"] == "completed" and DONE in json.dumps(end["content"]), (end, host.send(turn + "?include=trace")["trace"])
    print(DONE)


if __name__ == "__main__":
    main()
