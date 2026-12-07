#!/usr/bin/env python3
"""Read session files through the same grant for preview, range and open."""

import argparse
import json
from pathlib import Path
import runpy
import tempfile
import time
import urllib.error
import urllib.parse
import urllib.request

FIXTURE = runpy.run_path(str(Path(__file__).with_name("client-extensions.py")))
LIVE = FIXTURE["LIVE"]
PROVIDER = FIXTURE["PROVIDER"]
request = FIXTURE["request"]
MEDIA = b"RIFF\x08\x00\x00\x00WAVEdata"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis-micro")
    for name in ("packages", "resources"):
        parser.add_argument("--" + name, type=Path)
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    if args.packages:
        args.packages = args.packages.resolve(strict=True)
    if args.resources:
        args.resources = args.resources.resolve(strict=True)
    with tempfile.TemporaryDirectory(prefix="vg-files-") as temp, PROVIDER.provider() as port:
        root = Path(temp).resolve()
        project_dir = root / "project"
        project_dir.mkdir()
        (project_dir / "notes.txt").write_text("First line.\nSecond line.\n")
        (project_dir / "sample.wav").write_bytes(MEDIA)
        (project_dir / "blocked.txt").write_text("Project deny rule.")
        outside = root / "outside.txt"
        outside.write_text("Not in the project.")
        (project_dir / "link.txt").symlink_to(outside)
        marker = root / "editor-path"
        editor = root / "editor"
        editor.write_text(f"#!/bin/sh\nprintf '%s' \"$1\" > '{marker}'\n")
        editor.chmod(0o700)
        args.config = denial("blocked.txt") + f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
"""
        with LIVE["gateway"](args, root / "state", root / "user", extra_env={"VIS_FILE_EDITOR": str(editor)}) as host:
            run_fixture(host, project_dir, outside, marker)
            writes(host, project_dir, outside)
    print("File picker, SDK writes and live session read grants passed.")


def denial(*files):
    return f"jail:\n  filesystem:\n    deny_read: {json.dumps(files)}\n"


def run_fixture(host, project_dir, outside, marker):
    sid = host.send("/v1/sessions", {"channel": "tui", "root": str(project_dir), "runtime_id": "python"})["id"]
    base = f"/v1/sessions/{sid}"
    preview = base + "/fs/file?path="
    opener = base + "/fs/actions/open"
    text = host.send(preview + "notes.txt")
    assert text["kind"] == "text" and text["lines"] == ["First line.", "Second line."], text
    assert text["path"] == str(project_dir / "notes.txt"), text
    missing = request(host, "GET", preview + "missing.txt", expected=404)
    assert missing["error"]["type"] == "not-a-file", missing
    suggested = host.send(base + "/suggest?q=.txt")
    assert [row["name"] for row in suggested] == ["notes.txt"], suggested
    for denied in ("blocked.txt", "link.txt", str(outside), str(host.home / "gateway.token")):
        query = urllib.parse.quote(denied, safe="")
        require_denied(request(host, "GET", preview + query, expected=403))
        require_denied(request(host, "POST", opener, {"path": denied}, expected=403))
    opened = host.send(opener, {"path": "notes.txt"})
    assert opened == {"path": text["path"], "is_open": True}, opened
    until = time.monotonic() + 5
    while time.monotonic() < until and (not marker.exists() or marker.read_text() != text["path"]):
        time.sleep(0.02)
    assert marker.read_text() == text["path"]
    media = host.send(preview + "sample.wav")
    assert media["kind"] == "media" and media["media_type"] == "audio/wav", media
    ticket = urllib.request.Request(host.url + media["content_url"], headers={"Range": "bytes=4-7"})
    client = urllib.request.build_opener(urllib.request.ProxyHandler({}))
    with client.open(ticket, timeout=5) as res:
        assert res.status == 206 and res.headers["content-range"] == f"bytes 4-7/{len(MEDIA)}"
        assert res.headers["content-type"] == "audio/wav" and res.read() == MEDIA[4:8]
    # A refused open must not reach the editor.
    assert marker.read_text() == text["path"]
    # A signed preview URL is not a permanent file grant.
    (host.home / "config.yml").write_text(denial("blocked.txt", "sample.wav"))
    try:
        client.open(ticket, timeout=5).close()
    except urllib.error.HTTPError as error:
        with error:
            assert error.code == 403, error
            require_denied(json.load(error))
    else:
        raise AssertionError("A revoked read returned content.")


def writes(host, project_dir, outside):
    picker = "/v1/fs"
    maker = picker + "/actions/mkdir"
    target = project_dir / "Project"
    create = {"path": str(project_dir), "name": " Project "}
    for _ in range(2):
        assert request(host, "POST", maker, create, expected=201) == {
            "path": str(target), "name": "Project", "entry_count": 0, "is_repo": False,
        }
    dirs = host.send(picker + "?path=" + urllib.parse.quote(str(project_dir), safe=""))
    assert dirs["path"] == str(project_dir) and [row["name"] for row in dirs["entries"]] == ["Project"], dirs
    request(host, "POST", maker, {"path": str(project_dir), "name": "../other"}, expected=400)
    assert not (project_dir.parent / "other").exists()
    alias = project_dir / "Project alias"
    alias.symlink_to(target, target_is_directory=True)
    blocked_alias = project_dir / "State alias"
    blocked_alias.symlink_to(host.home, target_is_directory=True)

    def list_at(path):
        return picker + "?path=" + urllib.parse.quote(str(path), safe="")

    assert [row["name"] for row in host.send(list_at(project_dir))["entries"]] == ["Project", "Project alias"]
    browse_alias = host.send(list_at(alias))
    assert browse_alias["path"] == str(alias) and browse_alias["parent"] == str(project_dir)
    assert request(host, "POST", maker, {"path": str(project_dir), "name": alias.name}, expected=201)["path"] == str(alias)
    made = request(host, "POST", maker, {"path": str(alias), "name": "Through link"}, expected=201)
    assert made["path"] == str(alias / "Through link") and (target / "Through link").is_dir()
    request(host, "GET", list_at(blocked_alias), expected=403)
    request(host, "POST", maker, {"path": str(blocked_alias), "name": "Blocked"}, expected=403)
    assert not (host.home / "Blocked").exists()
    sid = host.send("/v1/sessions", {"channel": "tui", "root": str(project_dir), "runtime_id": "python"})["id"]
    routes = f"/v1/sessions/{sid}/fs/actions/"
    lease = host.send("/v1/clients", {"kind": "python-sdk", "name": "file-test"})["client_id"]
    write = {"path": "Project/data", "data": "a\n"}
    request(host, "POST", routes + "write", write, expected=403)
    request(host, "POST", routes + "write", {**write, "append": None}, lease=lease, expected=400)
    assert host.send(routes + "write", write, lease=lease) == {"value": 2}
    assert host.send(routes + "write", {**write, "data": "YgA=", "encoding": "base64", "append": True}, lease=lease) == {"value": 2}
    assert (target / "data").read_bytes() == b"a\nb\x00"
    assert host.send(routes + "read", {"path": "Project/data"}, lease=lease) == {"value": "YQpiAA=="}
    assert host.send(routes + "copy", {"src": "Project/data", "dst": "copy"}, lease=lease) == {"value": 4}
    assert host.send(routes + "move", {"src": "copy", "dst": "moved"}, lease=lease) == {"value": None}
    assert host.send(routes + "remove", {"path": "moved"}, lease=lease) == {"value": True}
    assert host.send(routes + "mkdir", {"path": "Project/Nested"}, lease=lease) == {"value": True}
    assert host.send(routes + "mkdir", {"path": "Project/Nested"}, lease=lease) == {"value": False}
    for path in ("../outside.txt", "link.txt", "blocked.txt"):
        request(host, "POST", routes + "write", {**write, "path": path}, lease=lease, expected=403)
    assert outside.read_text() == "Not in the project."
    assert (project_dir / "blocked.txt").read_text() == "Project deny rule."


def require_denied(body):
    assert body["error"]["type"] == "file-access-denied", body


if __name__ == "__main__":
    main()
