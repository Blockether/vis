"""Replace an old-layout package when its declaration names another source.

An old Vis release kept a package as `<extensions>/<name>/current`. When the project
declares another source or pin, `extension sync` cannot migrate the old package. It must
move the old folder to a hidden `.old-product` name, keep its files and install the
declared package. The session then loads the declared package. An old folder that no
declaration names moves aside when the runtime store has a package of its name.
A package that a person installed gives way to a new declared pin of the same source.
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
NAME = "package-hooks"


def copy(runtime_id, target, version):
    shutil.copytree(FIXTURE, target)
    manifest = json.loads((target / "vis-extension.json").read_text())
    manifest["implementations"] = {runtime_id: manifest["implementations"].pop("fixture-runtime")}
    manifest["version"] = version
    (target / "vis-extension.json").write_text(json.dumps(manifest, indent=2) + "\n")


def check(host, args, session_root):
    runtime_id = host.runtime_id
    old, new = session_root.parent / "old", session_root.parent / "new"
    copy(runtime_id, old, "1.0.0")
    copy(runtime_id, new, "1.1.0")
    extensions = session_root / ".vis/extensions"
    container = extensions / NAME
    container.mkdir(parents=True)
    (container / "1.0.0").symlink_to(old)
    (container / "current").symlink_to("1.0.0")
    (session_root / "vis.yml").write_text(f"extensions:\n  {NAME}:\n    source: {new}\n")

    def sync(*extra):
        done = subprocess.run([str(args.binary), "--runtime", runtime_id, "extension", "sync",
                               "--project", *extra], cwd=session_root, env=host.env,
                              capture_output=True, text=True, timeout=180)
        assert done.returncode == 0, (done.returncode, done.stdout, done.stderr)
        return done.stdout

    preview = sync("--dry-run")
    assert f"project  {NAME}  would-replace-legacy" in preview, preview
    assert (container / "current").is_symlink(), preview
    out = sync("--trust")
    retired = extensions / f".{NAME}.old-product"
    assert f"Moved the legacy extension to {retired}." in out, out
    assert not container.exists(), out
    assert (retired / "current").is_symlink() and (old / "extension.py").is_file(), out
    store = extensions / ".runtimes" / runtime_id / NAME
    assert (store / "current").readlink() == Path("1.1.0"), out
    again = sync("--trust")
    assert f"project  {NAME}  current  1.1.0" in again, again
    # An old folder that no declaration names gives way to the installed package.
    container.mkdir()
    (container / "1.0.0").symlink_to(old)
    (container / "current").symlink_to("1.0.0")
    (session_root / "vis.yml").write_text("extensions: {}\n")
    stale = sync("--trust")
    assert f"project  {NAME}  retired-legacy" in stale, stale
    assert (extensions / f".{NAME}.old-product-2" / "current").is_symlink(), stale
    assert not container.exists(), stale
    sid = host.send("/v1/sessions", {"root": str(session_root), "runtime_id": runtime_id}, timeout=60)["id"]
    report = host.send("/v1/extensions/reload", {"scope": "session", "target_id": sid}, timeout=60)
    assert report["loaded"] == 1 and report["failed"] == 0, report
    return out


def check_pin(host, args, project):
    """A person installed version 1.0.0. The declaration now gives 2.0.0: sync installs it."""
    runtime_id = host.runtime_id
    source = project.parent / "pinned-source"
    copy(runtime_id, source, "1.0.0")
    project.mkdir()

    def cli(*command):
        done = subprocess.run([str(args.binary), "--runtime", runtime_id, "extension", *command],
                              cwd=project, env=host.env, capture_output=True, text=True, timeout=180)
        assert done.returncode == 0, (command, done.returncode, done.stdout, done.stderr)
        return done.stdout

    cli("install", str(source), "--trust", "--project")
    store = project / ".vis/extensions/.runtimes" / runtime_id / NAME
    assert (store / "current").readlink() == Path("1.0.0")
    manifest = json.loads((source / "vis-extension.json").read_text())
    manifest["version"] = "2.0.0"
    (source / "vis-extension.json").write_text(json.dumps(manifest, indent=2) + "\n")
    (project / "vis.yml").write_text(f"extensions:\n  {NAME}:\n    source: {source}\n")
    out = cli("sync", "--project", "--trust")
    assert (store / "current").readlink() == Path("2.0.0"), out
    assert (store / "1.0.0").is_dir(), out


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis-micro")
    parser.add_argument("--packages", type=Path, help="A runtime store with the session package.")
    parser.add_argument("--resources", type=Path, help="The gateway jail resources.")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    # A session needs a provider. The check makes no model call.
    args.config = """providers:
  - id: script
    base_url: http://127.0.0.1:9/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
    with tempfile.TemporaryDirectory(prefix="vg-legacy-") as temp:
        root = Path(temp).resolve()
        session_root = root / "project"
        session_root.mkdir()
        with LIVE["gateway"](args, root / "state", root / "user") as host:
            out = check(host, args, session_root)
            check_pin(host, args, root / "pinned")
    print(out.strip())
    print("Sync moved the old package aside and installed the declared source.")
    print("Sync replaced a package that a person installed with the declared pin.")


if __name__ == "__main__":
    main()
