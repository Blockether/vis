"""Check read-only Center preview, trust, and pruning with a released or fixture runtime."""

import argparse
import hashlib
import json
from pathlib import Path
import runpy
import shutil
import subprocess
import tempfile


FIXTURE = Path(__file__).resolve().parent / "fixtures" / "extension-services"


def fixture_runtime(root):
    """Use the pinned installer test's package operations, with one artifact."""
    root.mkdir()
    descriptor = {
        "descriptor_version": 1, "id": "fixture", "version": "1.0.0",
        "display_name": "Fixture", "language": "fixture", "protocol_version": 1,
        "roles": ["extension"], "commands": {"package": ["tool"], "extension": ["tool"]},
    }
    (root / "vis-runtime.json").write_text(json.dumps(descriptor))
    tool = root / "tool"
    tool.write_text(r'''#!/bin/sh
set -eu
IFS= read -r request
case "$1" in
    inspect) printf '%s\n' '{"ok":true,"problems":[]}' ;;
    files)
        case "$request" in
            *'guest/entry.ext#fixture.core'*) printf '%s\n' '{"ok":true,"paths":["guest"]}' ;;
            *) printf '%s\n' '{"ok":true,"paths":["extension.py"]}' ;;
        esac ;;
    prepare)
        out=${request#*'"out_dir":"'}
        test "$out" != "$request"
        out=${out%%\"*}
        printf 'Prepared fixture.\n' > "$out/artifact"
        printf '%s\n' '{"ok":true,"prepared":{"fixture":true},"artifacts":["artifact"]}' ;;
    *) exit 2 ;;
esac
''')
    tool.chmod(0o755)
    return root


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("binary", "resources"):
        parser.add_argument(f"--{key}", type=Path, required=True)
    group = parser.add_mutually_exclusive_group(required=True)
    group.add_argument("--runtime", type=Path)
    group.add_argument("--fixture", action="store_true")
    parser.add_argument("--pinned-greeter", type=Path, help="Use the exported dual-greeter package.")
    args = parser.parse_args()
    if args.pinned_greeter and not args.fixture:
        parser.error("--pinned-greeter requires --fixture")
    binary, resources = (getattr(args, key).resolve(strict=True) for key in ("binary", "resources"))
    digest = runpy.run_path(str(Path(__file__).with_name("extensions.py")))["digest"]
    with tempfile.TemporaryDirectory(prefix="vg-sync-") as temp:
        root = Path(temp).resolve()
        runtime = fixture_runtime(root / "fixture-runtime") if args.fixture else args.runtime.resolve(strict=True)
        desc = json.loads((runtime / "vis-runtime.json").read_text())
        assert "extension" in desc["roles"], desc.get("roles")
        home, state, project, scratch = (root / part for part in ("home", "state", "project", "tmp"))
        for path in (home, state, project, scratch):
            path.mkdir()
        env = {"HOME": str(home), "VIS_HOME": str(state), "TMPDIR": str(scratch),
               "VIS_GATEWAY_RESOURCES": str(resources), "PATH": "/usr/bin:/bin"}
        project_config = project / "vis.yml"
        overlay = project / ".vis" / "config.yml"
        destination = overlay.parent / "extensions"
        store = destination / ".runtimes" / desc["id"]
        destination.mkdir(parents=True)

        def cli(*command, code=0, operation="sync"):
            result = subprocess.run([binary, "--runtime", desc["id"], "extension", operation, *command],
                                    cwd=project, env=env, capture_output=True, text=True, timeout=100)
            assert result.returncode == code, (command, result.returncode, result.stdout, result.stderr)
            return result.stdout, result.stderr

        output, error = cli("--dry-run", code=2)
        assert not output, output
        assert error == f"vis-agent: Runtime {json.dumps(desc['id'])} is not available for extensions.\n", error
        for command in ("enable", "disable"):
            output, error = cli("missing", code=2, operation=command)
            assert f"Unknown command: vis-agent extension {command} missing" in output and not error, (output, error)
        shutil.copytree(runtime, state / "runtimes" / desc["id"] / desc["version"])

        def source(directory, name):
            shutil.copytree(FIXTURE, directory)
            manifest = directory / "vis-extension.json"
            declaration = json.loads(manifest.read_text())
            declaration.update(name=name, implementations={desc["id"]: "extension.py"})
            manifest.write_text(json.dumps(declaration))
            return declaration["version"]

        version = source(root / "package", "fixture-services")
        source(root / "old-package", "old-package")
        link = destination / "old-package"
        link.mkdir()
        (link / "current").symlink_to(version)
        (link / version).symlink_to(root / "old-package")
        receipt = destination / ".sync.json"
        old_receipt = json.dumps({"old-package": {
            "spec": {"source": str(root / "old-package")}, "target": str(root / "old-package"),
            "result": {"mode": "source", "version": version}}})
        receipt.write_text(old_receipt)

        # Whole-package replacement at the overlay; its relative source starts at .vis.
        project_config.write_text("extensions:\n  fixture-services:\n    source: ./not-the-package\n")
        overlay.write_text("""extensions:
  fixture-services:
    source: ../../package
  old-package:
    source: ../../old-package
  old-glob:
    source: ../../*.py
""")
        cli(code=2)
        before = {p: p.lstat().st_mtime_ns for p in root.rglob("*")}
        output, error = cli("--dry-run")
        assert not error, error
        for name in ("fixture-services", "old-package"):
            assert f"{name}  would-install" in output, output
        assert "old-glob" not in output, output
        assert before == {p: p.lstat().st_mtime_ns for p in root.rglob("*")}, output
        assert not store.exists(), store

        output, _ = cli("--trust", "--project")
        for name in ("fixture-services", "old-package"):
            assert f"{name}  installed  {version}" in output, output
            assert (store / name / "current").readlink() == (store / name / ".sync-current").readlink() == Path(version)
        installed = json.loads((store / "old-package" / version / "receipt.json").read_text())
        assert "legacy_entry" not in installed, installed
        output, error = cli("--dry-run", "--project")
        assert not error and f"fixture-services  current  {version}" in output, (output, error)
        overlay.write_text("extensions: {}\n")
        project_config.unlink()
        output, _ = cli("--dry-run", "--project", "--prune")
        for name in ("fixture-services", "old-package"):
            assert f"{name}  would-prune" in output and (store / name / "current").exists(), output
        output, _ = cli("--trust", "--project", "--prune")
        for name in ("fixture-services", "old-package"):
            assert f"{name}  pruned" in output and not (store / name / "current").is_symlink(), output
            assert (store / name / version / "receipt.json").exists()
        assert receipt.read_text() == old_receipt and (link / "current").readlink() == Path(version)
        assert (link / "current" / "extension.py").is_file(), link

        # Save an approved source, not its install-store snapshot.
        original = b"# Keep project YAML\r\nextensions: {} # Keep this too\r\nruntime: fixture\r\n"
        source(root / "saved-package", "saved-package")
        project_config.write_bytes(original)
        output, error = cli(str(root / "saved-package"), "--trust", "--save", "--project",
                            operation="install")
        assert not error, error
        installed = f"Installed saved-package@{version} (source). Start Vis or reload to load the extension.\n"
        if args.fixture:
            assert output.startswith("Approved prepared artifact: ") and output.endswith(installed), output
        else:
            assert output == installed, output
        saved = project_config.read_bytes()
        assert saved.startswith(b"# Keep project YAML\r\nextensions:  # Keep this too\r\n"), saved
        assert b'source: "../saved-package"\r\n' in saved and saved.endswith(b"runtime: fixture\r\n"), saved
        current = store / "saved-package" / "current"
        owner = current.with_name(".sync-current")
        assert current.readlink() == owner.readlink() == Path(version)
        snapshot = (current.parent / version).resolve()
        receipt = json.loads((snapshot / "receipt.json").read_text())
        assert receipt == {"name": "saved-package", "version": version, "source": str(root / "saved-package"),
                           "repository_url": None, "revision": None, "subdirectory": ""}, receipt
        def approval():
            for path in (state / "extension-approvals").glob("*.json"):
                if (row := json.loads(path.read_text()))["path"] == str(snapshot):
                    return path, row
            raise AssertionError("Expected an approval for the active snapshot.")
        approval_path, proof = approval()
        assert proof["snapshot_digest"] == digest(snapshot), proof
        identity = {key: proof[key] for key in ("path", "runtime_id", "runtime_version", "runtime_digest")}
        encoded = json.dumps(identity, sort_keys=True, separators=(",", ":")).replace("/", r"\/").encode()
        assert approval_path.name == hashlib.sha256(encoded).hexdigest() + ".json", proof
        assert proof["trust"] and proof["bind_grants"] == "reviewed_code", proof
        assert proof["runtime_digest"] == digest(state / "runtimes" / desc["id"] / desc["version"], runtime=True), proof
        assert ("prepared_artifact" in proof) == args.fixture, proof
        if args.fixture:
            assert (snapshot / "artifact").read_bytes() == b"Prepared fixture.\n"
            assert json.loads((snapshot / "prepared.json").read_text()) == {"fixture": True}
            # Another runtime's active link and the saved declaration are not changed.
            other = destination / ".runtimes/other/saved-package"
            (other / "9.0.0").mkdir(parents=True)
            (other / "current").symlink_to("9.0.0")
            before = {p: p.stat().st_mtime_ns for p in snapshot.rglob("*")}
            approval_path.unlink()
            output, error = cli("--dry-run", "--project")
            assert not error and "saved-package  would-update" in output, (output, error)
            assert not approval_path.exists()
            output, error = cli("--trust", "--project")
            assert not error and f"saved-package  installed  {version}" in output, (output, error)
            assert approval()[1]["snapshot_digest"] == digest(snapshot)
            assert before == {p: p.stat().st_mtime_ns for p in snapshot.rglob("*")}
            changed = root / "saved-package" / "extension.py"
            source_bytes = changed.read_bytes()
            changed.write_bytes(source_bytes + b"\n# Changed after review.\n")
            approval()[0].unlink()
            output, _ = cli("--trust", "--project", code=2)
            assert "snapshot differs from the reviewed package" in output, output
            assert before == {p: p.stat().st_mtime_ns for p in snapshot.rglob("*")}
            changed.write_bytes(source_bytes)
            assert (other / "current").readlink() == Path("9.0.0")
        cli(str(root / "saved-package"), "--trust", "--save", "--project", operation="install")
        assert project_config.read_bytes() == saved
        output, _ = cli("--dry-run", "--project")
        assert f"saved-package  current  {version}" in output, output

        source(root / "blocked-package", "blocked-package")
        overlay.write_text("extensions:\n  blocked-package:\n    source: ../../package\n")
        _, error = cli(str(root / "blocked-package"), "--trust", "--save", "--project",
                       operation="install", code=2)
        assert "overlay overrides" in error and project_config.read_bytes() == saved, error
        assert not (store / "blocked-package" / "current").is_symlink()

        cli(str(root / "package"), "--trust", "--save", "--global", operation="install")
        state_yaml = (state / "state.yml").read_text()
        assert "fixture-services" in state_yaml and str(root / "package") in state_yaml, state_yaml
        output, _ = cli("--dry-run", "--global")
        assert f"fixture-services  current  {version}" in output, output

        if args.pinned_greeter:
            source_dir = args.pinned_greeter.resolve(strict=True)
            manifest = json.loads((source_dir / "vis-extension.json").read_text())
            assert manifest["implementations"][desc["id"]] == "guest/entry.ext#fixture.core", manifest
            output, error = cli(str(source_dir), "--trust", "--project", operation="install")
            assert not error and "Installed vis-greeter@1.0.0 (source)." in output, (output, error)
            saved = store / "vis-greeter" / "1.0.0"
            assert (saved / "guest/entry.ext").read_bytes() == (source_dir / "guest/entry.ext").read_bytes()
            assert not (saved / "extension.py").exists()
            output, error = cli("vis-greeter", "--project", operation="remove")
            assert not error and "The active link was removed. Its source is unchanged." in output, (output, error)
            assert not (saved.parent / "current").is_symlink()
    print("The Center preview was read-only. Trust prepared the packages. Prune kept both sources and the old receipt.")


if __name__ == "__main__":
    main()
