#!/usr/bin/env python3
"""Check confined guest attachment creation, lookup and commit with a loopback model."""

import argparse
import base64
from collections import Counter
import json
from pathlib import Path
import runpy
import shutil
import struct
import tempfile
import urllib.request
import zlib

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
SSE = runpy.run_path(str(Path(__file__).with_name("sdk-bash.py")))
PROMPT = "Check guest file attachments."
FIRST = "attachment bytes from disk"
SECOND = "attachment bytes in memory"


def pixel(value):
    def chunk(kind, data):
        return struct.pack(">I", len(data)) + kind + data + struct.pack(">I", zlib.crc32(kind + data))

    header = struct.pack(">IIBBBBB", 1, 1, 8, 0, 0, 0, 0)
    return (b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", header)
            + chunk(b"IDAT", zlib.compress(bytes([0, value]))) + chunk(b"IEND", b""))


PICTURES = {name: pixel(shade) for name, shade in (("both", 0), ("model", 128), ("user", 255))}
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
    "images": """
attach('both.png')
attach('model.png', audience='model')
attach('user.png', audience='user')
print('attached three images')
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
                            ("inspect", "read stored and pending attachment versions"),
                            ("images", "attached three images")):
        if ident not in seen:
            attempts[ident] += 1
            if attempts[ident] > 1:
                return {"content": "The provider did not get the guest result."}, "stop"
            return {"tool_calls": [{"index": 0, "id": ident, "type": "function", "function": {
                "name": "py3", "arguments": json.dumps({"code": SOURCES[ident]}),
            }}]}, "tool_calls"
        if expected not in seen[ident]:
            return {"content": "The guest attachment check failed."}, "stop"
    images = [part["image_url"]["url"] for m in messages if isinstance(m.get("content"), list)
              for part in m["content"] if part.get("type") == "image_url"]
    expected_images = ["data:image/png;base64," + base64.b64encode(PICTURES[name]).decode()
                       for name in ("both", "model")]
    if Counter(images) != Counter(expected_images):
        return {"content": f"Expected both and model PNGs. Received {len(images)} image parts."}, "stop"
    return {"content": "The guest attachment check passed."}, "stop"


def run(host, project_dir):
    sid = host.send("/v1/sessions", {"channel": "tui", "root": str(project_dir),
                                     "runtime_id": "python"}, timeout=30)["id"]
    turns = f"/v1/sessions/{sid}/turns"
    live_images = []
    with SSE["open_events"](host, sid, timeout=60) as stream:
        assert SSE["first_frame"](stream)["type"] == "subscription.ready"
        tid = host.send(turns, {"request": PROMPT, "idempotency_key": "guest-attachments"})["turn_id"]
        while True:
            frame = SSE["first_frame"](stream)
            if frame.get("turn_id") != tid:
                continue
            if frame["type"] == "iteration.completed":
                live_images.extend(row for row in frame.get("attachments", []) if row["filename"].endswith(".png"))
            if frame["type"] in ("turn.completed", "turn.failed", "turn.cancelled"):
                break
    turn = f"{turns}/{tid}"
    try:
        end = host.await_value(turn, lambda v: v["status"] in {"completed", "cancelled", "failed"})
    except RuntimeError as error:
        raise AssertionError(host.send(turn + "?include=trace")["trace"]["iterations"][:3]) from error
    assert end["status"] == "completed" and "guest attachment check passed" in json.dumps(end["content"]), (
        end, host.send(turn + "?include=trace")["trace"])
    session = f"/v1/sessions/{sid}"
    rows = host.send(session + "/artifacts")["artifacts"]
    rows = sorted((r for r in rows if r["filename"] == "note.txt"), key=lambda r: r["version"])
    assert [r["version"] for r in rows] == [1, 2], rows
    assert all(r["turn_id"] == tid and r["filename"] == "note.txt" for r in rows), rows
    assert [row["filename"] for row in live_images] == ["both.png", "user.png"], live_images
    files = list(zip(rows, (FIRST.encode(), SECOND.encode())))
    for row in live_images:
        files.append((row, PICTURES[Path(row["filename"]).stem]))
    for row, expected in files:
        path = f"{session}/iterations/{row['iteration_id']}/attachments/{row['index']}"
        headers = {
            "authorization": "Bearer " + (host.home / "gateway.token").read_text().strip(),
            "x-vis-client": "vis-tui", "x-vis-client-version": "0.9.2",
            "x-vis-protocol": "25", "x-vis-min-gateway-protocol": "25",
        }
        client = urllib.request.build_opener(urllib.request.ProxyHandler({}))
        with client.open(urllib.request.Request(host.url + path, headers=headers), timeout=5) as response:
            assert response.read() == expected


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis")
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
        for name, data in PICTURES.items():
            (project_dir / f"{name}.png").write_bytes(data)
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
        is_vision_supported: true
"""
        state = root / "state"
        dest = state / "runtimes" / "python" / args.runtime_package.name
        shutil.copytree(args.runtime_package, dest, symlinks=True)
        env = {"VIS_GATEWAY_RESOURCES": str(args.resources)}
        with LIVE["gateway"](args, state, root / "user", reuse=True, extra_env=env) as host:
            run(host, project_dir)
    print("The guest read attachment versions. The next provider request contained both model-visible PNGs.")


if __name__ == "__main__":
    main()
