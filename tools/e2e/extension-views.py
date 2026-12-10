#!/usr/bin/env python3
"""Check a released worker's View callbacks, validation and generation changes."""

import argparse
import json
from pathlib import Path
import runpy
import shutil
import subprocess
import tempfile
import time

from provider import provider
import provider as scripted_provider

SOURCE = '''from uuid import uuid4
from blockether import vis
from blockether.vis import _binding

ext = vis.Extension()
generation = str(uuid4())
current = None


def nodes(text):
    return [vis.ui.paragraph("result", text),
            {"type":"plaintext", "id":"port", "label":"Port",
             "validate": lambda value: None if value == "443" else "Use port 443."},
            {"type":"button", "id":"send", "label":"Send", "action":"submit"}]


@ext.app_action("action")
def action(event):
    if event.type == "submit":
        current.update(nodes("The worker heard a submit."))


@ext.app(key="proof")
def reopen(payload):
    global current
    current = vis.View.attach({"placement":"attachment", "title":"Worker check", "key":"proof",
                               "nodes":nodes("Opened " + generation)},
                              on_event=action, on_reload=reopen)
    if payload.get("view_id"):
        assert current.id == payload["view_id"], payload


@ext.tool(name="show")
def show():
    reopen({})
    return {"view": current.id, "worker": generation}


@ext.tool(name="probe")
def probe(view):
    try:
        state = _binding.current.get().backend._invoke("live", {"op":"state","view_id":view})
    except Exception as error:
        return {"worker":generation, "error":str(error)}
    return {"worker":generation, "open":state["is_open"]}
'''


def check(args, root):
    state, user, project_dir, package = [root / name for name in ("state", "user", "project", "package")]
    project_dir.mkdir()
    package.mkdir()
    runtime = json.loads((args.runtime / "vis-runtime.json").read_text())
    runtime_id = runtime["id"]
    (package / "extension.py").write_text(SOURCE)
    (package / "vis-extension.json").write_text(json.dumps({
        "name": "fixture-views", "version": "1.0.0", "description": "Check extension Views.",
        "contract_version": 2, "implementations": {runtime_id: "extension.py"},
        "category": "tools", "alias": "fixture_views",
        "apps": [{"placement": "session", "key": "proof", "title": "Worker check", "handler": "reopen"}],
        "app_actions": [{"id": "action", "handler": "action"}],
        "tools": [
            {"id": "show", "doc": "Open a View.", "parameters": [], "result": {"type": "object"}},
            {"id": "probe", "doc": "Check a View.", "parameters": [
                {"name": "view", "type": "string", "required": True}], "result": {"type": "object"}},
        ],
    }))
    shutil.copytree(args.runtime, state / "runtimes" / runtime["id"] / runtime["version"], symlinks=True)
    tool = runtime["session"]["tool"]
    if isinstance(tool, str):
        tool = json.loads((args.runtime / tool).read_text())
    requests, offered = {}, set()

    def reply(messages):
        user = next((json.dumps(row.get("content", "")) for row in reversed(messages) if row.get("role") == "user"), "")
        step = next((key for key in requests if key in user), None)
        if step is None:
            return None
        if step in offered:
            return {"content": "The View fixture returned."}, "stop"
        offered.add(step)
        code = f"import json\nprint('PROOF:' + json.dumps({requests[step]}))"
        return {"tool_calls": [{"index": 0, "id": step, "type": "function", "function": {
            "name": tool["name"], "arguments": json.dumps({tool["source_parameter"]: code}),
        }}]}, "tool_calls"

    scripted_provider.council_script = reply
    gateway = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))["gateway"]
    args.text_only = True
    with provider(council=True) as port:
        args.config = f"""runtime: {runtime_id}
providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
        with gateway(args, state, user, reuse=True, private=True,
                     extra_env={"VIS_GATEWAY_RESOURCES": str(args.resources),
                                "VIS_ENV_IDLE_TTL_MS": "5000", "VIS_ENV_REAPER_INTERVAL_MS": "200",
                                "VIS_EXTENSION_IDLE_TTL_MS": "5000",
                                "VIS_EXTENSION_REAPER_INTERVAL_MS": "200"}) as host:
            installed = subprocess.run([args.binary, "--runtime", runtime_id, "extension", "install",
                                        str(package), "--trust", "--global"], cwd=project_dir,
                                       env=host.env, capture_output=True, text=True, timeout=100)
            assert installed.returncode == 0, (installed.stdout, installed.stderr)

            def session():
                return host.send("/v1/sessions", {"channel": "tui", "root": str(project_dir), "runtime_id": runtime_id}, timeout=70)["id"]

            def turn(sid, operation):
                step = f"view-proof-{len(requests)+1}"
                requests[step] = operation
                base = f"/v1/sessions/{sid}/turns"
                tid = host.send(base, {"request": step, "idempotency_key": step}, timeout=70)["turn_id"]
                path = f"{base}/{tid}"
                end = host.await_value(path, lambda v: v["status"] in {"completed", "failed", "cancelled"}, timeout=90)
                trace = host.send(path + "?include=trace")["trace"]
                assert end["status"] == "completed", (end, trace)
                def proof(value):
                    if isinstance(value, str) and "PROOF:" in value:
                        try:
                            return json.JSONDecoder().raw_decode(value.split("PROOF:", 1)[1])[0]
                        except ValueError:
                            pass
                    for item in (value.values() if isinstance(value, dict) else value if isinstance(value, list) else []):
                        if (row := proof(item)) is not None:
                            return row
                    return None
                found = proof(trace)
                assert found is not None, trace
                return found

            sid = session()
            opened = turn(sid, "fixture_views_show()")
            view = opened["view"]
            action = f"/v1/sessions/{sid}/views/{view}/actions"
            picture = f"/v1/sessions/{sid}/views/live/{view}"
            def submit(value, key):
                return host.send(action, {"action": "submit", "node_id": "send", "values": {"port": value},
                                          "idempotency_key": key}, timeout=12)
            rejected = submit("80", "view-invalid-first")
            assert rejected["errors"] == {"port": "Use port 443."}, rejected
            assert submit("443", "view-valid-first")["is_accepted"] is True
            submitted = host.await_value(picture, lambda row: row["view"]["nodes"][0]["text"] == "The worker heard a submit.")["view"]
            print("A View validates and calls its worker on submit.")
            operation = f"fixture_views_probe({view!r})"
            assert turn(sid, operation) == {"worker": opened["worker"], "open": True}
            print("A later turn uses the same View worker.")
            other_sid = session()
            other = turn(other_sid, operation)
            assert other["worker"] != opened["worker"] and "does not own" in other["error"], other
            time.sleep(5.5)
            cleaned = turn(other_sid, operation)
            assert cleaned["worker"] != other["worker"], cleaned
            assert host.send(picture)["view"].get("is_stale") is not True
            print("A live View keeps its owner; an idle session loses its worker.")
            try:
                host.send(f"/v1/sessions/{sid}/release", {})
            except json.JSONDecodeError:
                pass  # The release route answers 204 without a body.
            stale = host.send(picture)["view"]
            assert stale["is_stale"] and stale["is_reconnectable"], stale
            new = turn(sid, operation)
            assert new["worker"] != opened["worker"] and "The extension view owner is no longer active." in new["error"], new
            connected = host.send(action, {"action": "connect"}, timeout=70)
            assert connected["is_accepted"], connected
            adopted = host.send(picture)["view"]
            for key in ("created_at", "nodes", "seq"):
                assert adopted[key] == submitted[key], adopted
            assert submit("80", "view-invalid-reload")["errors"] == {"port": "Use port 443."}
    print("The View worker validates, receives events, rejects old owners, and reconnects by hook.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("binary", "runtime", "resources"):
        parser.add_argument(f"--{key}", type=Path, required=True)
    args = parser.parse_args()
    for key in ("binary", "runtime", "resources"):
        setattr(args, key, getattr(args, key).resolve(strict=True))
    with tempfile.TemporaryDirectory(prefix="vis-extension-views-") as temp:
        check(args, Path(temp).resolve())
