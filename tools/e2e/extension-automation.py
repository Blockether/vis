#!/usr/bin/env python3
"""Run an installed automation without a model and read its receipt after restart."""

import argparse
import json
from pathlib import Path
import runpy
import shutil
import subprocess
import tempfile


SOURCE = r'''from pathlib import Path
from blockether import vis

ext = vis.Extension()
triggers = [{"kind": "every", "seconds": 3600}]

@ext.automation("receipt", triggers=triggers, session="persistent")
def receipt(payload):
    """Record exactly one call."""
    assert payload["run"]["trigger_kind"] == "manual", payload
    assert payload["automation"]["key"] == "receipt", payload
    assert payload["session_id"] == vis.Session.current().id, payload
    with Path(__MARKER__).open("a") as out:
        out.write(payload["run"]["id"] + "\n")
    return vis.slash.ok("The receipt is ready.")

@ext.automation("refuse", triggers=triggers)
def refuse(payload):
    """Try to ask the user."""
    try:
        vis.hitl.ask("The automation cannot wait.", {"type": "plaintext", "id": "answer"})
    except Exception:
        pass
    return "The caller did not answer."
'''


def check(args, root):
    state, user, project_dir, package = [root / name for name in ("state", "user", "project", "package")]
    project_dir.mkdir()
    package.mkdir()
    runtime = json.loads((args.runtime / "vis-runtime.json").read_text())
    runtime_id = runtime["id"]
    marker = project_dir / "calls"
    (package / "extension.py").write_text(SOURCE.replace("__MARKER__", repr(str(marker))))
    (package / "vis-extension.json").write_text(json.dumps({
        "name": "fixture-automation", "version": "1.0.0", "description": "Check extension automation.",
        "contract_version": 2, "implementations": {runtime_id: "extension.py"},
        "category": "tools", "alias": "fixtureauto", "tools": [],
        "automations": [
            {"key": key, "name": name, "handler": key, "doc": doc, "session": session,
             "triggers": [{"kind": "every", "seconds": 3600}], "push": False}
            for key, name, doc, session in [
                ("receipt", "Fixture receipt", "Record exactly one call.", "persistent"),
                ("refuse", "Fixture refusal", "Try to ask the user.", "temporary"),
            ]
        ],
        "permissions": {"files": [{"path": str(project_dir), "mode": "read_write", "reason": "Store the callback receipt."}]},
    }))
    shutil.copytree(args.runtime, state / "runtimes" / runtime["id"] / runtime["version"], symlinks=True)
    args.text_only = True
    args.config = f"runtime: {runtime_id}\nproviders: []\n"
    gateway = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))["gateway"]
    resources = {"VIS_GATEWAY_RESOURCES": str(args.resources)}
    with gateway(args, state, user, reuse=True, private=True, extra_env=resources) as host:
        installed = subprocess.run([args.binary, "--runtime", runtime_id, "extension", "install",
                                    str(package), "--trust", "--global"], cwd=project_dir,
                                   env=host.env, capture_output=True, text=True, timeout=70)
        assert installed.returncode == 0, (installed.stdout, installed.stderr)
        loaded = host.send("/v1/extensions/reload", {"scope": "global"}, timeout=35)
        assert loaded["loaded"] == 1 and loaded["failed"] == 0, loaded
        rows = host.send("/v1/automations")["automations"]
        assert len(rows) == 2, rows
        automations = {row["owner"]["key"]: row for row in rows}
        assert automations["receipt"]["owner"] == {"extension": "fixture-automation", "key": "receipt", "root": ""}
        assert automations["receipt"]["model"] is None

        def run(key):
            item = host.send(f"/v1/automations/{automations[key]['id']}/run", {})
            path = f"/v1/automations/runs/{item['id']}"
            return path, host.await_value(path, lambda v: v["status"] not in ("running", "queued"))

        path, receipt = run("receipt")
        assert receipt["status"] == "completed" and receipt["answer"] == "The receipt is ready.", receipt
        assert receipt["session_id"] and receipt["turn_id"], receipt
        _, refusal = run("refuse")
        assert refusal["status"] == "failed", refusal
        assert refusal["error"] == "The automation asked for input. An automation cannot answer questions.", refusal
        assert marker.read_text().splitlines() == [receipt["id"]]
    with gateway(args, state, user, reuse=True, private=True, extra_env=resources) as host:
        assert host.send(path) == receipt
        assert marker.read_text().splitlines() == [receipt["id"]]
        rows = host.send("/v1/automations")["automations"]
        assert {row["id"] for row in rows} == {row["id"] for row in automations.values()}
    print("The model-free automation receipt survives restart and input is refused.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("binary", "runtime", "resources"):
        parser.add_argument(f"--{key}", type=Path, required=True)
    args = parser.parse_args()
    for key in ("binary", "runtime", "resources"):
        setattr(args, key, getattr(args, key).resolve(strict=True))
    with tempfile.TemporaryDirectory(prefix="vis-extension-automation-") as temp:
        check(args, Path(temp).resolve())
