"""Run the py3 hooks of an installed package and give it its approved programs.

The package declares a `before` and an `after` hook on py3 and one approved program.
The hooks write a journal in the state folder of the package, which the worker gets as
`VIS_HOME`. A `block` decision of the `before` hook refuses the block. The check runs
once with the jail on and once with the jail off. A loopback provider gives one
scripted tool call. No real model is used.
"""

import argparse
import json
from pathlib import Path
import runpy
import shutil
import subprocess
import tempfile

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
FIXTURE = Path(__file__).with_name("fixtures") / "hooks"
CALL = 'import json\nprint("PROBE " + json.dumps(await probe.environment()))\n'
REQUEST = "Call the probe."


def scripted(tool):
    def reply(body):
        tail = body["messages"][-1]
        if tail.get("role") == "user" and REQUEST in json.dumps(tail.get("content", "")):
            return ({"tool_calls": [{"index": 0, "id": "probe-call", "type": "function",
                     "function": {"name": tool[0], "arguments": json.dumps({"code": CALL})}}]},
                    "tool_calls")
        return {"content": "Done."}, "stop"
    return reply


def journal(state):
    rows = []
    for path in sorted((state / "extension-state").rglob("hooks.jsonl")):
        rows.extend(json.loads(line) for line in path.read_text().splitlines())
    return rows


def check(host, args, session_root, state, tool):
    runtime_id = host.runtime_id
    source = session_root.parent / "fixture"
    shutil.copytree(FIXTURE, source)
    manifest = json.loads((source / "vis-extension.json").read_text())
    manifest["implementations"] = {runtime_id: manifest["implementations"].pop("fixture-runtime")}
    (source / "vis-extension.json").write_text(json.dumps(manifest, indent=2) + "\n")
    install = subprocess.run([str(args.binary), "--runtime", runtime_id, "extension", "install",
                              str(source), "--trust", "--project"], cwd=session_root,
                             env=host.env, capture_output=True, text=True, timeout=120)
    assert install.returncode == 0, (install.returncode, install.stdout, install.stderr)
    sid = host.send("/v1/sessions", {"root": str(session_root), "runtime_id": runtime_id}, timeout=60)["id"]
    report = host.send("/v1/extensions/reload", {"scope": "session", "target_id": sid}, timeout=60)
    assert report["loaded"] == 1 and report["failed"] == 0, report

    reply = host.send(f"/v1/sessions/{sid}/run", {"code": "print(6 * 7)"}, timeout=120)
    assert not reply.get("is_error"), reply
    rows = journal(state)
    assert [row["phase"] for row in rows] == ["before", "after"], rows
    assert rows[0] == {"phase": "before", "op": "py3", "code": "print(6 * 7)"}, rows
    assert rows[1]["result"]["output"].strip() == "42", rows

    refused = host.send(f"/v1/sessions/{sid}/run", {"code": "print('REFUSE')"}, timeout=120)
    assert refused.get("is_error"), refused
    assert "The probe refused the block." in refused["result"], refused
    assert [row["phase"] for row in journal(state)] == ["before", "after", "before"], journal(state)

    # A reinstall of a changed local source at the same version uses the new files,
    # also a changed declaration.
    code = source / "extension.py"
    code.write_text(code.read_text().replace('"phase": "before",', '"phase": "before", "edition": 2,'))
    declared = source / "vis-extension.json"
    manifest = json.loads(declared.read_text())
    manifest["description"] += " Edition 2."
    declared.write_text(json.dumps(manifest, indent=2) + "\n")
    again = subprocess.run([str(args.binary), "--runtime", runtime_id, "extension", "install",
                            str(source), "--trust", "--project"], cwd=session_root,
                           env=host.env, capture_output=True, text=True, timeout=120)
    assert again.returncode == 0, (again.returncode, again.stdout, again.stderr)
    report = host.send("/v1/extensions/reload", {"scope": "session", "target_id": sid}, timeout=60)
    assert report["loaded"] == 1 and report["failed"] == 0, report
    host.send(f"/v1/sessions/{sid}/run", {"code": "print(1)"}, timeout=120)
    assert journal(state)[-2].get("edition") == 2, journal(state)

    rows = host.send("/v1/runtimes")["runtimes"]
    tool[0] = next(row["tool_name"] for row in rows if row["id"] == runtime_id)
    turns = f"/v1/sessions/{sid}/turns"
    tid = host.send(turns, {"request": REQUEST}, timeout=60)["turn_id"]
    end = host.await_value(f"{turns}/{tid}", lambda v: v["status"] in {"completed", "failed", "cancelled"},
                           timeout=120)
    trace = host.send(f"{turns}/{tid}?include=trace")["trace"]
    assert end["status"] == "completed", (end, trace)
    stdout = trace["iterations"][0]["forms"][0].get("stdout", "")
    line = next((row for row in stdout.splitlines() if row.startswith("PROBE ")), None)
    assert line, trace
    seen = json.loads(line.removeprefix("PROBE "))
    assert seen["executables"] == {"sh": str(Path("/bin/sh").resolve())}, seen
    assert Path(seen["state"]).resolve().is_relative_to(state.resolve() / "extension-state"), seen
    # A jailed worker has a scratch HOME. It finds its `~` grants under VIS_USER_HOME.
    assert Path(seen["user_home"]).resolve() == (state.parent / "user").resolve(), seen
    return seen


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis")
    parser.add_argument("--packages", type=Path, help="A runtime store with the session package.")
    parser.add_argument("--resources", type=Path, help="The gateway jail resources.")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    for jail in ("true", "false"):
        tool = [None]
        with tempfile.TemporaryDirectory(prefix="vg-hooks-") as temp, \
                LIVE["provider"](chat=scripted(tool)) as port:
            args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
jail:
  enabled: {jail}
"""
            root = Path(temp).resolve()
            session_root = root / "project"
            session_root.mkdir()
            with LIVE["gateway"](args, root / "state", root / "user") as host:
                seen = check(host, args, session_root, root / "state", tool)
        print(f"jail.enabled={jail}: hooks ran; the worker got {seen['executables']}.")


if __name__ == "__main__":
    main()
