"""Check the native SDK Bash and Files ports in a temporary project."""

import argparse
from datetime import datetime, timezone
import json
import os
from pathlib import Path
import runpy
import select
import shlex
import subprocess
import tempfile
import time
import urllib.request

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))


def refused(action, status, message):
    try:
        action()
    except RuntimeError as error:
        assert f"HTTP {status}" in str(error) and message in str(error), error
    else:
        raise AssertionError(f"Expected HTTP {status} {message}")


def open_events(host, sid, *, timeout=5):
    token = (host.home / "gateway.token").read_text().strip()
    request = urllib.request.Request(f"{host.url}/v1/events?sids={sid}:0", headers={
        "authorization": f"Bearer {token}",
        "accept": "text/event-stream",
        "x-vis-client": "vis-tui",
        "x-vis-client-version": "0.9.2",
        "x-vis-protocol": "25",
        "x-vis-min-gateway-protocol": "25",
    })
    return urllib.request.build_opener(urllib.request.ProxyHandler({})).open(request, timeout=timeout)


def first_frame(stream):
    for line in stream:
        if line.startswith(b"data: "):
            return json.loads(line[6:])
    raise AssertionError("Expected an SSE ready frame")


def check_bridge(host, project_dir, binary, path, lease):
    body = {"command": "printf 'ready\\n'; read a; printf 'answer:%s\\n' \"$a\"; read b",
            "is_jailed": True, "is_tty": True, "id": "operator"}
    live = host.send(path, body, lease=lease)
    assert live["id"] == "t3" and live["attach"] == "vis-agent extension bash attach operator", live
    log = Path(live["log_path"])
    date = datetime.fromtimestamp(live["started_at"] / 1000, tz=timezone.utc).date()
    assert log == host.home / "tool-output" / str(date) / "shell" / live["session_id"] / "operator.log", log
    assert log.stat().st_mode & 0o777 == 0o600
    assert isinstance(live["cpu_ms"], int) and live["cpu_ms"] >= 0, live
    assert isinstance(live["cpu_percent"], (int, float)) and live["cpu_percent"] >= 0, live
    assert isinstance(live["rss_bytes"], int) and live["rss_bytes"] > 0, live
    with subprocess.Popen([binary, "extension", "bash", "attach", "operator"],
                          env=host.env, cwd=project_dir, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, bufsize=0) as cli:
        data = bytearray()
        def until(marker):
            end = time.monotonic() + 10
            while marker not in data and select.select([cli.stdout], [], [], max(0, end - time.monotonic()))[0]:
                chunk = os.read(cli.stdout.fileno(), 4096)
                if not chunk:
                    break
                data.extend(chunk)
            assert marker in data, bytes(data)
        try:
            until(b"ready")
            cli.stdin.write(b"pass-through\n")
            until(b"answer:pass-through")
            cli.stdin.write(b"\x1d")
            assert cli.wait(timeout=5) == 0, cli.stderr.read()
        finally:
            if cli.poll() is None:
                cli.kill()
    handle = f"{path}/{live['id']}"
    assert host.send(handle, lease=lease)["status"] == "running"
    host.send(f"{handle}/input", {"text": "finish"}, lease=lease)
    ended = host.send(f"{handle}?wait_ms=3000", lease=lease)
    assert ended["status"] == "exited", ended
    assert b"answer:pass-through" in log.read_bytes(), log
    assert all(ended[col] is None for col in ("cpu_ms", "cpu_percent", "rss_bytes")), ended
    missing = subprocess.run([binary, "extension", "bash", "attach", "operator"],
                             env=host.env, cwd=project_dir, capture_output=True, timeout=5)
    assert missing.returncode == 2 and b"no live background shell socket for operator" in missing.stderr, missing
    host.send(f"{path.rsplit('/', 1)[0]}/tasks/{live['id']}/acknowledge", {})


def check(host, project_dir, binary, outside):
    # The text fixture stages a descriptor-only runtime, not the default one.
    sid = host.send("/v1/sessions", {"channel": "tui", "root": str(project_dir),
                                     "runtime_id": host.runtime_id})["id"]
    path = f"/v1/sessions/{sid}/shell"
    first = host.send("/v1/clients", {"name": "first-sdk"})["client_id"]
    other = host.send("/v1/clients", {"name": "other-sdk"})["client_id"]
    refused(lambda: host.send(path), 403, "live named SDK client lease")
    assert host.send(path, lease=first) == {"shell": []}
    body = {"command": "printf '%s' confined-sdk", "is_jailed": True}
    refused(lambda: host.send(path, {**body, "allow_read_write": [str(outside)]}, lease=first),
            403, "does not have permission for this operation")
    # The alias is too long for a socket on all supported Unix platforms.
    no_bridge = {**body, "id": "no-bridge-" * 10, "is_jailed": False}
    row = host.send(path, no_bridge, lease=first)
    assert row["attach"] is None and row["id"] == "t1", row
    denied = host.send(path, {"command": f"printf denied > {shlex.quote(str(outside))}",
                              "is_jailed": False}, lease=other)
    ended = host.send(f"{path}/{denied['id']}?wait_ms=3000", lease=other)
    assert denied["id"] == "t2" and ended["exit"] != 0 and not outside.exists(), ended
    handle = f"{path}/{row['id']}"
    assert row["session_id"] == sid
    ended = host.send(f"{handle}?wait_ms=3000", lease=first)
    assert ended["exit"] == 0 and ended["out"] == "confined-sdk", ended
    listed = host.send(path, lease=first)["shell"]
    assert [item["id"] for item in listed] == [row["id"]], listed
    assert [item["id"] for item in host.send(path, lease=other)["shell"]] == [denied["id"]]
    refused(lambda: host.send(handle, lease=other), 404, "No such Shell process")
    tasks = f"/v1/sessions/{sid}/tasks"
    task = f"{tasks}/{row['id']}"
    denied_task = f"{tasks}/{denied['id']}"
    assert host.send(f"{denied_task}/acknowledge", {}) == {"acknowledged": True}
    assert [item["id"] for item in host.send(tasks)["tasks"]] == [row["id"]]
    saved = host.send(task)["task"]
    assert saved["state"] == "done"
    # The gateway sends Task rows only on the Task polling page. A negative cursor reads the baseline.
    ready = host.send(f"/v1/sessions/{sid}/events-since?tasks=true&cursor=-1")["events"][0]
    assert ready["type"] == "subscription.ready" and ready["tasks"] == [saved], ready
    seq = host.send(f"/v1/sessions/{sid}?include=resume")["attach"]["cursor"]
    assert ready["tasks_seq"] == seq, ready
    with open_events(host, sid) as events:
        assert first_frame(events)["type"] == "subscription.ready"
        # Open streams count in addition to the three named leases.
        extra = host.send("/v1/clients", {"name": "inspect-sdk"})
        assert extra["status"]["clients"] == 4, extra
        host.send(f"/v1/clients/{extra['client_id']}", method="DELETE")
    assert host.send(f"{task}/log") == {"lines": ["confined-sdk"]}
    assert host.send(f"{task}/acknowledge", {}) == {"acknowledged": True}
    assert host.send(tasks) == {"tasks": []}
    ready = host.send(f"/v1/sessions/{sid}/events-since?tasks=true&cursor=-1")["events"][0]
    assert ready["tasks"] == [], ready
    check_bridge(host, project_dir, binary, path, first)
    bg = host.send(path, {**body, "id": "sdk-background", "command": "sleep 30"}, lease=other)
    assert bg["id"] == "t4", bg
    resources = f"/v1/sessions/{sid}/resources"
    assert [item["id"] for item in host.send(resources)["resources"]] == ["sdk-background"]
    assert host.send(f"{resources}/stop?rid=sdk-background", {}) == {
        "result": "stopped", "id": "sdk-background",
    }
    assert host.send(resources) == {"resources": []}
    host.send(f"{path}/{bg['id']}?wait_ms=3000", lease=other)
    files = f"/v1/sessions/{sid}/fs/actions"
    draft = {"path": "test.txt", "data": "SDK file test."}
    refused(lambda: host.send(f"{files}/write", draft), 403, "live named SDK client lease")
    host.send(f"{files}/write", draft, lease=first)
    assert host.send(f"{files}/read_text", {"path": "test.txt"}, lease=first) == {"value": "SDK file test."}
    refused(lambda: host.send(f"{files}/read_text", {"path": "../other.txt"}, lease=first),
            403, "permission-denied")
    host.send(f"/v1/clients/{first}", method="DELETE")
    refused(lambda: host.send(handle, lease=first), 403, "live named SDK client lease")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis")
    parser.add_argument("--resources", type=Path, required=True)
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    args.text_only = True
    env = {"VIS_GATEWAY_RESOURCES": str(args.resources.resolve(strict=True))}
    # Each jail can write /tmp and the temporary directory. The denied write
    # must go to a path outside both of them.
    target = LIVE["ROOT"] / "target"
    target.mkdir(exist_ok=True)
    with (tempfile.TemporaryDirectory(prefix="vg-sdk-bash-") as temp,
          tempfile.TemporaryDirectory(prefix="vg-sdk-outside-", dir=target) as outside,
          LIVE["provider"]() as port):
        outside = Path(outside).resolve()
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
        root = Path(temp).resolve()
        project_dir = root / "project"
        project_dir.mkdir()
        env["VIS_BRIDGE_DIR"] = str(root / "b")
        with LIVE["gateway"](args, root / "state", root / "user", extra_env=env) as host:
            check(host, project_dir, args.binary, outside / "outside")
    print("The confined Bash and Files ports passed.")


if __name__ == "__main__":
    main()
