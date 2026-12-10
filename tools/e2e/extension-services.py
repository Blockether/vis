"""Check state, attachments, Views and signals in a released SDK worker."""

import argparse
import base64
import hashlib
import importlib
import json
import os
import re
from pathlib import Path
import runpy
import shutil
import subprocess
import sys
import tarfile
import tempfile
import threading
import time


HERE = Path(__file__).resolve().parent
FIXTURE = HERE / "fixtures" / "extension-services"

NESTED = """

@ext.tool
def leaf(text):
    return text

@ext.tool
def fail():
    raise ValueError("The inner fixture failed.")

@ext.tool
async def nested():
    assert vis.tools.call("fixture_services_leaf", [], {"text": "one"}) == "one"
    assert vis.tools.call("fixture-services/leaf", ["two"], {}) == "two"
    assert vis.tools.call("fixture_peer_relay", [], {}) == "three"
    for name, message in [
        ("fixture_services_fail", "The inner fixture failed."),
        ("fixture_missing", "vis.tools: no active tool is named `fixture_missing` in this session"),
    ]:
        try:
            vis.tools.call(name, [], {})
        except Exception as error:
            assert getattr(error, "code", None) == "service-error", error
            assert message in str(error), error
        else:
            raise AssertionError("Expected the nested tool to fail.")
    return "Nested extension tools returned."
"""

STATE_DIR = """
def persistent_file():
    from pathlib import Path
    path = Path(_binding.current.get().backend._invoke("state-dir", None))
    assert path.is_absolute() and path.name == "fixture-services", path
    assert path.parents[2].name == "extension-state", path
    return path / "proof.txt"


"""

PEER = """from blockether import vis

ext = vis.Extension()

@ext.tool
def relay():
    return vis.tools.call("fixture_services_leaf", ["three"], {})
"""


def process_identity(pid):
    try:
        fields = Path(f"/proc/{pid}/stat").read_text().rsplit(") ", 1)[1].split()
    except FileNotFoundError:
        return None
    # A PID can be reused. Pair it with its kernel start time and ignore zombies.
    return (pid, fields[19]) if fields[0] not in {"Z", "X"} else None


def package_workers(pid, programs):
    """Find the two live worker roles in this isolated gateway's descendants."""
    found = {}
    pending = [pid]
    seen = set()
    while pending:
        child = pending.pop()
        if child in seen:
            continue
        seen.add(child)
        proc = Path(f"/proc/{child}")
        for path in proc.glob("task/*/children"):
            try:
                pending.extend(map(int, path.read_text().split()))
            except FileNotFoundError:
                pass
        try:
            argv = (proc / "cmdline").read_bytes().split(b"\0")
        except FileNotFoundError:
            continue
        # Match the package executable, not bubblewrap with the same arguments.
        if (role := programs.get(argv[0])) and (identity := process_identity(child)):
            found.setdefault(role, set()).add(identity)
    return found


def check_worker_exit(host, workers):
    host.process.kill()
    host.process.wait(timeout=8)
    expected = set().union(*workers.values())
    deadline = time.monotonic() + 8
    while time.monotonic() < deadline:
        alive = {entry for entry in expected if process_identity(entry[0]) == entry}
        if not alive:
            print("Both confined workers served separate calls after launch and died with the gateway.")
            return
        time.sleep(0.02)
    raise AssertionError(f"Confined workers survived gateway death: {alive}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("binary", "resources", "runtime"):
        parser.add_argument(f"--{key}", type=Path, required=True)
    parser.add_argument("--nested", action="store_true", help="Call tools on the same and another worker.")
    parser.add_argument("--state-dir", action="store_true", help="Write the installed package state leaf and read it after restart.")
    parser.add_argument("--upload", action="store_true", help="Stage an SDK file for a later turn.")
    parser.add_argument("--archive", action="store_true", help="Install a checked ustar archive.")
    parser.add_argument("--dynamic-prompt", action="store_true", help="Use a prompt callback.")
    parser.add_argument("--linux-worker-lifetime", action="store_true", help="Check the confined Python worker lifetimes.")
    args = parser.parse_args()
    if args.linux_worker_lifetime and sys.platform != "linux":
        parser.error("The worker lifetime check requires Linux /proc.")
    for key in ("binary", "resources", "runtime"):
        setattr(args, key, getattr(args, key).resolve(strict=True))
    runtime = json.loads((args.runtime / "vis-runtime.json").read_text())
    tool = runtime["session"]["tool"]
    if isinstance(tool, str):
        tool = json.loads((args.runtime / tool).read_text())
    args.text_only = True
    live = runpy.run_path(str(HERE / "live-providers.py"))
    provider = importlib.import_module("provider")
    requests = {
        "write": "Write extension state and attach a message.",
        "read": "Read extension state and the attachment.",
        "reread": "Read the setting again after it changes.",
        "upload": "Stage an SDK file for another turn.",
        "use": "Use the staged SDK file.",
        "open_signal": "Open a signal stream and read a signal.",
        "check_signal": "Check the signal stream from the last call.",
        "lifetime": "Check that the confined workers are still running.",
        "nested": "Run nested extension tools.",
    }
    checkpoints = [(threading.Event(), threading.Event()) for _ in range(2)]
    offered = set()
    prompt = "Read the approved extension instructions."

    def reply_with_tool(step, call_id):
        code = f"import json\nprint('PROOF:' + json.dumps(fixture_services_{step}()))"
        if step == "upload":
            code = "row = fixture_services_upload()\nprint(row['filename'], row['size'], 'UPLOAD:' + row['upload'])"
        return {"tool_calls": [{"index": 0, "id": call_id, "type": "function",
            "function": {"name": tool["name"],
                         "arguments": json.dumps({tool["source_parameter"]: code})}}]}, "tool_calls"

    def scripted(messages):
        user = next((json.dumps(m.get("content", "")) for m in reversed(messages)
                     if m.get("role") == "user"), "")
        step = next((s for s, text in requests.items() if text in user), None)
        if step is None:
            return None
        if step == "use":
            return {"content": "The later turn ran."}, "stop"
        if step not in offered:
            system = [message.get("content") for message in messages if message.get("role") == "system"]
            expected = "Use the scoped prompt for project." if args.dynamic_prompt else prompt
            assert any(";; -- EXTENSION fixture-services --" in json.dumps(text)
                       and expected in json.dumps(text)
                       and (args.dynamic_prompt or "Keep the instructions from the worker binding." in json.dumps(text))
                       for text in system), system
            offered.add(step)
            method = {"lifetime": "check_signal", "reread": "read"}.get(step, step)
            return reply_with_tool(method, f"sdk-{step}")
        if step == "lifetime":
            result = next(m for m in reversed(messages) if m.get("role") == "tool")
            assert "The signal receipt ended with its call." in json.dumps(result), result
            call_id = result["tool_call_id"]
            assert call_id in {"sdk-lifetime", "sdk-lifetime-2"}, call_id
            observed, released = checkpoints[int(call_id == "sdk-lifetime-2")]
            observed.set()
            # The eval and extension call returned. Keep the turn open: normal
            # end of turn can retire the session worker before gateway death.
            assert released.wait(20), "The lifetime probe did not release the provider."
            if call_id == "sdk-lifetime":
                return reply_with_tool("check_signal", "sdk-lifetime-2")
        return {"content": f"Finished the {step} step."}, "stop"

    provider.council_script = scripted
    with tempfile.TemporaryDirectory(prefix="vg-extension-services-") as temp, provider.provider(council=True) as port:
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
        state, user, project_dir = (root / s for s in ("state", "user", "project"))
        project_dir.mkdir()
        (project_dir / "notes.txt").write_text("Read the notes.")
        (project_dir / "vis.yml").write_text("toggles:\n  fixture_service_mode: project mode\n")
        installed = state / "runtimes" / runtime["id"] / runtime["version"]
        shutil.copytree(args.runtime, installed)
        options = dict(reuse=True, extra_env={"VIS_GATEWAY_RESOURCES": str(args.resources)})

        def start_turn(host, sid, step, **options):
            base = f"/v1/sessions/{sid}/turns"
            tid = host.send(base, {"request": requests[step], "idempotency_key": f"sdk-{step}", **options}, timeout=70)["turn_id"]
            return f"{base}/{tid}"

        def turn(host, sid, step, expected, **options):
            path = start_turn(host, sid, step, **options)
            end = host.await_value(path, lambda v: v["status"] in {"completed", "failed", "cancelled"}, timeout=90)
            trace = host.send(path + "?include=trace")["trace"]
            actual = end["content"] if step == "use" else trace
            assert end["status"] == "completed" and expected in json.dumps(actual), (end, trace)
            return path, trace

        source = root / "fixture-services"
        shutil.copytree(FIXTURE, source)
        manifest = source / "vis-extension.json"
        declaration = json.loads(manifest.read_text())
        declaration["implementations"] = {runtime["id"]: "extension.py"}
        declaration["prompt"] = prompt
        if args.dynamic_prompt:
            declaration["prompt"] = {"handler": "prompt", "audience": "all"}
            entry = source / "extension.py"
            entry.write_text(entry.read_text().replace(
                'ext = vis.Extension(prompt="Keep the instructions from the worker binding.")',
                """def prompt(env):
    assert set(env) == {'cwd', 'project_root', 'session_id', 'channel', 'session_root'}
    assert env['cwd'] == env['project_root'] == env['session_root']
    assert env['channel'] == 'tui' and env['session_id']
    return 'Use the scoped prompt for ' + env['session_root'].rsplit('/', 1)[-1] + '.'


ext = vis.Extension(prompt=prompt)"""))
        if args.state_dir:
            entry = source / "extension.py"
            entry.write_text(entry.read_text().replace(
                "@ext.tool\ndef write():\n",
                STATE_DIR + "@ext.tool\ndef write():\n"
                "    persistent_file().write_text('Package state survived restart.')\n",
            ).replace(
                "@ext.tool\ndef read():\n",
                "@ext.tool\ndef read():\n"
                "    assert persistent_file().read_text() == 'Package state survived restart.'\n",
            ))
        if args.nested:
            entry = source / "extension.py"
            entry.write_text(entry.read_text() + NESTED)
            declaration["tools"].extend([
                {"id": "leaf", "doc": "Return the value.", "parameters": [{"name": "text", "type": "string", "required": True}], "result": {"type": "string"}},
                {"id": "fail", "doc": "Raise the test error.", "parameters": [], "result": {}},
                {"id": "nested", "doc": "Call the test tools.", "parameters": [], "result": {"type": "string"}},
            ])
            peer = root / "fixture-peer"
            peer.mkdir()
            (peer / "extension.py").write_text(PEER)
            (peer / "vis-extension.json").write_text(json.dumps({
                "contract_version": 2, "name": "fixture-peer", "version": "1.0.0",
                "description": "Call another worker.", "category": "tools", "implementations": declaration["implementations"],
                "tools": [{"id": "relay", "doc": "Return the other worker result.", "parameters": [], "result": {"type": "string"}}],
            }))
        manifest.write_text(json.dumps(declaration))

        with live["gateway"](args, state, user, **options) as host:
            def cli(*command, code=0):
                result = subprocess.run([args.binary, "--runtime", runtime["id"], "extension", *command],
                                        cwd=project_dir, env=host.env, capture_output=True, text=True, timeout=70)
                assert result.returncode == code, (command, result.returncode, result.stderr, result.stdout)
                return result.stderr if code else result.stdout

            name, version = declaration["name"], declaration["version"]
            if args.archive:
                package = root / "fixture-services.tar"
                with tarfile.open(package, "w", format=tarfile.USTAR_FORMAT) as tar:
                    tar.add(source, arcname="fixture-services")
                digest = hashlib.sha256(package.read_bytes()).hexdigest()
                options_install = (str(package), "--trust", "--project", "--subdirectory", "fixture-services", "--sha256")
                error = cli("install", *options_install, "0" * 64, code=2)
                assert "does not match the reviewed SHA-256 digest" in error, error
                store = project_dir / ".vis" / "extensions"
                assert not store.exists(), store
                assert f"Installed {name}@{version} (archive)" in cli("install", *options_install, digest)
                receipt = store / ".runtimes" / runtime["id"] / name / version / "receipt.json"
                assert json.loads(receipt.read_text())["archive_sha256"] == digest
                marker = receipt.parent.parent / ".disabled"
                marker.touch()
                assert f"project  {name}  {version}  disabled" in cli("list")
                blocked = host.send("/v1/sessions", {"channel": "tui", "root": str(project_dir), "runtime_id": runtime["id"]}, timeout=70)["id"]
                report = host.send("/v1/extensions/reload", {"scope": "session", "target_id": blocked}, timeout=70)
                assert report["loaded"] == 0, report
                marker.unlink()
            else:
                cli("install", str(source), "--trust", "--project")
            if args.nested:
                cli("install", str(peer), "--trust", "--project")
            sid = host.send("/v1/sessions", {"channel": "tui", "root": str(project_dir), "runtime_id": runtime["id"]}, timeout=70)["id"]
            host.send("/v1/settings", {"scope": "session", "target_id": sid,
                "id": "subagents", "action": "value", "value": False}, timeout=70)
            if args.nested:
                turn(host, sid, "nested", "Nested extension tools returned.")
            _, trace = turn(host, sid, "write", "Read the notes.")
            proof = json.dumps(trace)
            assert all(text in proof for text in ("text/tab-separated-values", "project mode",
                       "Provider seen by the extension: script")), trace
            pid = re.search(r'pid\\"\s*:\s*(\d+)', proof)
            assert pid, trace
            (project_dir / "vis.yml").write_text("toggles:\n  fixture_service_mode: refreshed mode\n")
            _, trace = turn(host, sid, "reread", "refreshed mode")
            assert pid[0] in json.dumps(trace), trace
            views = host.send(f"/v1/sessions/{sid}?include=live_views")["live_views"]
            assert "View from the extension." in json.dumps(views), views
            turn(host, sid, "open_signal", "Signal reached its owner.")
            turn(host, sid, "check_signal", "The signal receipt ended with its call.")
            if args.upload:
                _, trace = turn(host, sid, "upload", "staged note.txt")
                data = b"Use this file in a later turn."
                proof = re.search(rf"staged note\.txt {len(data)} UPLOAD:([a-f0-9-]{{36}})", json.dumps(trace))
                assert proof, trace
                path, _ = turn(host, sid, "use", "The later turn ran.",
                               attachments=[{"upload_id": proof[1]}])
                rows = host.send(path + "/attachments")["attachments"]
                assert len(rows) == 1 and rows[0]["filename"] == "staged note.txt", rows
                assert rows[0]["media_type"] == "text/plain" and rows[0]["size"] == len(data), rows
                assert rows[0]["base64"] == base64.b64encode(data).decode(), rows
            if args.linux_worker_lifetime:
                programs = {os.fsencode(installed / runtime["commands"][role][0]): role
                            for role in ("session", "extension")}
                try:
                    start_turn(host, sid, "lifetime")
                    (first, next_eval), (second, _) = checkpoints
                    assert first.wait(90), "The first probe eval did not reach the provider."
                    workers = package_workers(host.process.pid, programs)
                    assert workers.keys() == {"session", "extension"}, workers
                    next_eval.set()
                    assert second.wait(90), "The second probe eval did not reach the provider."
                    current = package_workers(host.process.pid, programs)
                    assert current == workers, (workers, current)
                    check_worker_exit(host, workers)
                finally:
                    for _, released in checkpoints:
                        released.set()
        with live["gateway"](args, state, user, **options) as host:
            turn(host, sid, "read", "Keep this message.")
    print("The extension read its signal and closed the stream with its call. State and attachment bytes survived restart.")
    if args.state_dir:
        print("The reviewed package wrote its confined state leaf and read it after restart.")


if __name__ == "__main__":
    main()
