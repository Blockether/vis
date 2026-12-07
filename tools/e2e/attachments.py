#!/usr/bin/env python3
"""Check confined guest attachment creation, lookup and commit with a loopback model."""

import argparse
from collections import Counter
import json
from pathlib import Path
import runpy
import shutil
import tempfile
import urllib.request

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
PROMPT = "Check guest file attachments."
FIRST = "attachment bytes from disk"
SECOND = "attachment bytes in memory"
SOURCES = {
    "create": f"""
a = attach('note.txt')
assert a['filename'] == 'note.txt' and a['version'] == 1 and a['is_pending']
assert get_attachment(a['id'])['id'] == a['id']
assert read_attachment('note.txt') == {FIRST.encode()!r}
assert [row['version'] for row in list_attachments('note.txt')] == [1]
print('created and read pending attachment')
""",
    "inspect": f"""
assert get_attachment('note.txt')['is_pending'] is False
b = attach({SECOND.encode()!r}, filename='note.txt')
assert b['version'] == 2 and b['is_pending']
assert read_attachment('note.txt', version=1) == {FIRST.encode()!r}
assert read_attachment(b) == {SECOND.encode()!r}
assert [row['version'] for row in list_attachments('note.txt')] == [1, 2]
print('read stored and pending attachment versions')
""",
}


def chat(body, attempts):
    messages = body.get("messages", [])
    if not any(PROMPT in json.dumps(m.get("content", "")) for m in messages if m.get("role") == "user"):
        return None
    if not any(t.get("function", {}).get("name") == "py3" for t in body.get("tools", [])):
        return {"content": "The worker was not offered."}, "stop"
    seen = {m.get("tool_call_id"): str(m.get("content")) for m in messages if m.get("role") == "tool"}
    for ident, expected in (("create", "created and read pending attachment"),
                            ("inspect", "read stored and pending attachment versions")):
        if ident not in seen:
            attempts[ident] += 1
            if attempts[ident] > 1:
                return {"content": "The provider did not get the guest result."}, "stop"
            return {"tool_calls": [{"index": 0, "id": ident, "type": "function", "function": {
                "name": "py3", "arguments": json.dumps({"code": SOURCES[ident]}),
            }}]}, "tool_calls"
        if expected not in seen[ident]:
            return {"content": "The guest attachment check failed."}, "stop"
    return {"content": "The guest attachment check passed."}, "stop"


def run(host, project_dir):
    sid = host.send("/v1/sessions", {"channel": "tui", "root": str(project_dir),
                                     "runtime_id": "python"}, timeout=30)["id"]
    turns = f"/v1/sessions/{sid}/turns"
    tid = host.send(turns, {"request": PROMPT, "idempotency_key": "guest-attachments"})["turn_id"]
    turn = f"{turns}/{tid}"
    try:
        end = host.await_value(turn, lambda v: v["status"] in {"completed", "cancelled", "failed"})
    except RuntimeError as error:
        raise AssertionError(host.send(turn + "/trace")["iterations"][:3]) from error
    assert end["status"] == "completed" and "guest attachment check passed" in json.dumps(end["content"]), (
        end, host.send(turn + "/trace"))
    session = f"/v1/sessions/{sid}"
    rows = host.send(session + "/artifacts")["artifacts"]
    rows.sort(key=lambda r: r["version"])
    assert [r["version"] for r in rows] == [1, 2], rows
    assert all(r["turn_id"] == tid and r["filename"] == "note.txt" for r in rows), rows
    for row, expected in zip(rows, (FIRST, SECOND), strict=True):
        path = f"{session}/iterations/{row['iteration_id']}/attachments/{row['index']}"
        headers = {
            "authorization": "Bearer " + (host.home / "gateway.token").read_text().strip(),
            "x-vis-client": "vis-tui", "x-vis-client-version": "0.9.2",
            "x-vis-protocol": "24", "x-vis-min-gateway-protocol": "24",
        }
        client = urllib.request.build_opener(urllib.request.ProxyHandler({}))
        with client.open(urllib.request.Request(host.url + path, headers=headers), timeout=5) as response:
            assert response.read() == expected.encode()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis-micro")
    parser.add_argument("--runtime-package", type=Path, required=True)
    parser.add_argument("--resources", type=Path, required=True)
    args = parser.parse_args()
    args.binary, args.runtime_package, args.resources = (
        p.resolve(strict=True) for p in (args.binary, args.runtime_package, args.resources))
    args.text_only = True
    attempts = Counter()
    with tempfile.TemporaryDirectory(prefix="vg-attachments-") as temp, LIVE["provider"](
            chat=lambda body: chat(body, attempts)) as port:
        root = Path(temp)
        project_dir = root / "project"
        project_dir.mkdir()
        (project_dir / "note.txt").write_text(FIRST)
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
        dest = state / "runtimes" / "python" / args.runtime_package.name
        shutil.copytree(args.runtime_package, dest, symlinks=True)
        env = {"VIS_GATEWAY_RESOURCES": str(args.resources)}
        with LIVE["gateway"](args, state, root / "user", reuse=True, extra_env=env) as host:
            run(host, project_dir)
    print("The confined guest read pending and committed attachments with the same filename.")


if __name__ == "__main__":
    main()
