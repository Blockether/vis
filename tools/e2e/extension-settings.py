#!/usr/bin/env python3
"""Check reviewed settings and callbacks with the released worker."""

import argparse
import json
from pathlib import Path
import runpy
import shutil
import subprocess
import tempfile


SOURCE = r"""from pathlib import Path
from blockether import vis

ext = vis.Extension()

def changed(old, new, scope):
    if new == "broken":
        raise ValueError("cannot apply broken")
    with Path(__HOOK__).open("a") as out:
        out.write(f"{old} {new} {scope}\n")

def secret_changed(old, new, scope):
    if new:
        raise ValueError(new)

def read(root):
    path = Path(root) / "preference.txt"
    return path.read_text() if path.exists() else None

def write(root, value):
    path = Path(root) / "preference.txt"
    if value == "broken":
        raise ValueError("cannot write broken")
    if value is None:
        path.unlink(missing_ok=True)
    else:
        path.write_text(value)

ext.setting("fixture_mode", on_change=changed)
ext.setting("fixture_token", on_change=secret_changed)
ext.setting("fixture_preference", read=read, write=write)
"""


def check(args, root):
    state, user, project_dir, package = [root / name for name in ("state", "user", "project", "package")]
    project_dir.mkdir()
    package.mkdir()
    runtime = json.loads((args.runtime / "vis-runtime.json").read_text())
    runtime_id = runtime["id"]
    marker = project_dir / "changed.txt"
    (package / "extension.py").write_text(SOURCE.replace("__HOOK__", repr(str(marker))))
    (package / "vis-extension.json").write_text(json.dumps({
        "name": "fixture-settings", "version": "1.0.0", "description": "Check extension settings.",
        "contract_version": 2, "implementations": {runtime_id: "extension.py"},
        "category": "tools", "alias": "fixturesettings", "tools": [],
        "settings": [
            {"id": "fixture_mode", "label": "Fixture mode", "type": "enum", "default": "default",
             "choices": ["default", "changed", "broken"], "scopes": ["global", "project"], "on_change": "changed"},
            {"id": "fixture_token", "label": "Fixture token", "type": "string", "default": "",
             "is_secret": True, "scopes": ["global"], "on_change": "secret_changed"},
            {"id": "fixture_preference", "label": "Fixture preference", "type": "string", "default": "default",
             "scopes": ["project"], "read": "read", "write": "write"},
        ],
        "permissions": {"files": [{"path": str(project_dir), "mode": "read_write", "reason": "Store the test setting."}]},
    }))
    shutil.copytree(args.runtime, state / "runtimes" / runtime["id"] / runtime["version"], symlinks=True)
    args.text_only = True
    args.config = f"""runtime: {runtime_id}
providers:
  - id: fixture
    base_url: http://127.0.0.1:9/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: fixture-chat
        is_tools_supported: true
"""
    gateway = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))["gateway"]
    resources = {"VIS_GATEWAY_RESOURCES": str(args.resources)}
    secret = "fixture-value-do-not-show-137452"
    with gateway(args, state, user, reuse=True, private=True, extra_env=resources) as host:
        installed = subprocess.run([args.binary, "--runtime", runtime_id, "extension", "install",
                                    str(package), "--trust", "--global"], cwd=project_dir,
                                   env=host.env, capture_output=True, text=True, timeout=70)
        assert installed.returncode == 0, (installed.stdout, installed.stderr)
        project = host.send("/v1/projects", {"name": "Fixture", "root": str(project_dir)})

        catalog = host.send("/v1/settings", timeout=70)
        section, = [row for row in catalog["groups"] if row["id"] == "extension:fixture-settings"]
        assert section["title"] == "fixture-settings", section
        state_row = section["extension"]
        assert state_row["name"] == "fixture-settings" and state_row["origin"] == "global", state_row
        assert state_row["status"] == "loaded", state_row
        assert [row["id"] for row in section["toggles"]] == ["fixture_mode", "fixture_token"], section
        for row in catalog["groups"]:
            if row is not section:
                assert not any(item["id"].startswith("fixture_") for item in row["toggles"]), row["id"]

        def setting(id, action="value", value=None, *, scope="project"):
            body = {"id": id, "action": action, "value": value, "scope": scope}
            if scope == "project":
                body["target_id"] = project["id"]
            return host.send("/v1/settings", body, timeout=35)

        assert setting("fixture_mode", value="changed")["value"] == "changed"
        setting("fixture_mode", value="changed")
        assert marker.read_text() == "default changed project\n"
        row = setting("fixture_mode", value="broken")
        assert row["value"] == "broken", row
        assert row["change_error"] == "Saved, but the change hook of Fixture mode failed: cannot apply broken", row
        assert setting("fixture_preference", value="custom")["value"] == "custom"
        assert (project_dir / "preference.txt").read_text() == "custom"
        try:
            setting("fixture_preference", value="broken")
        except RuntimeError as err:
            assert "409" in str(err) and "Fixture preference was not saved: cannot write broken" in str(err), err
        else:
            raise AssertionError("Expected the external write to fail")
        assert setting("fixture_preference", action="inherit")["value"] == "default"
        assert not (project_dir / "preference.txt").exists()
        row = setting("fixture_token", value=secret, scope="global")
        assert secret not in json.dumps(row), "The setting response exposed the secret."
        assert row["is_set"] is True and row["own_value"] is None and "value" not in row, row
        assert row["change_error"] == "Saved, but the change hook of Fixture token failed.", row
    assert secret not in (root / "gateway.log").read_text()
    for path in [*state.rglob("*.jsonl"), *(state / "extension-approvals").glob("*.json")]:
        assert secret not in path.read_text(), "A receipt or event log exposed the secret."
    saved_log = (root / "gateway.log").read_text()
    with gateway(args, state, user, reuse=True, private=True, extra_env=resources) as host:
        row = host.send("/v1/settings?ids=fixture_token")["items"]["fixture_token"]["setting"]
        assert secret not in json.dumps(row) and row["is_set"] is True

        def load_state(status):
            catalog = host.send("/v1/settings", timeout=70)
            group, = [row for row in catalog["groups"] if row["id"] == "extension:fixture-settings"]
            extension = group["extension"]
            assert extension["status"] == status and extension["error"], extension
            assert extension["origin"] == "global" and extension["path"].endswith("/vis-extension.json")
            assert not group["toggles"] and secret not in json.dumps(catalog), group["id"]

        approval, = (state / "extension-approvals").glob("*.json")
        backup = approval.with_suffix(".fixture")
        approval.rename(backup)
        load_state("failed")
        backup.rename(approval)
        frozen = (state / "extensions" / ".runtimes" / runtime_id / "fixture-settings" / "current").resolve(strict=True)
        with (frozen / "extension.py").open("a") as source:
            source.write("\n# This file changed after review.\n")
        load_state("stale")
    assert secret not in saved_log + (root / "gateway.log").read_text()
    print("Extension settings use the reviewed callbacks and hide the saved secret.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("binary", "runtime", "resources"):
        parser.add_argument(f"--{name}", type=Path, required=True)
    args = parser.parse_args()
    for name in ("binary", "runtime", "resources"):
        setattr(args, name, getattr(args, name).resolve(strict=True))
    with tempfile.TemporaryDirectory(prefix="vg-extension-settings-") as temp:
        check(args, Path(temp).resolve())


if __name__ == "__main__":
    main()
