"""Keep the approval of an installed package when the runtime version changes.

The check installs and approves a package with an older release of the runtime, then
adds the staged release and starts the gateway again. The package must still load: its
files and grants did not change. A runtime
release must be original bytes, so give the older release with --older, for example
~/.vis/runtimes/<runtime>/<version>.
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
CONFIG = """providers:
  - id: script
    base_url: http://127.0.0.1:9/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""


def load(host, session_root, runtime_id):
    sid = host.send("/v1/sessions", {"root": str(session_root), "runtime_id": runtime_id}, timeout=60)["id"]
    return host.send("/v1/extensions/reload", {"scope": "session", "target_id": sid}, timeout=60)


def rebuilt(state, runtime_id, version):
    """True when an approval row names the package for `version` of the runtime."""
    for path in (state / "extension-approvals").glob("*.json"):
        row = json.loads(path.read_text())
        if row.get("runtime_id") == runtime_id and row.get("runtime_version") == version:
            return True
    return False


def versions(state, runtime_id):
    return sorted((state / "runtimes" / runtime_id).iterdir(),
                  key=lambda path: [int(part) for part in path.name.split(".")])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis-micro")
    parser.add_argument("--packages", type=Path, help="A runtime store with the session package.")
    parser.add_argument("--resources", type=Path, help="The gateway jail resources.")
    parser.add_argument("--older", type=Path, required=True, help="An older runtime release folder.")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    if args.resources is None:
        # A restart with installed runtimes does not stage the jail again.
        args.resources = LIVE["staged_paths"]()[1]
    args.config = CONFIG
    with tempfile.TemporaryDirectory(prefix="vg-bump-") as temp:
        root = Path(temp).resolve()
        session_root, state, user = root / "project", root / "state", root / "user"
        session_root.mkdir()
        with LIVE["gateway"](args, state, user) as host:
            runtime_id = host.runtime_id
        # Restarts must use the runtime versions in this home.
        args.packages = None
        [staged] = versions(state, runtime_id)
        old, new = args.older.resolve().name, staged.name
        assert old != new, (old, new)
        parked = root / "parked"
        staged.rename(parked)
        shutil.copytree(args.older, staged.parent / old, symlinks=True)
        with LIVE["gateway"](args, state, user, reuse=True) as host:
            source = root / "fixture"
            shutil.copytree(FIXTURE, source)
            manifest = json.loads((source / "vis-extension.json").read_text())
            manifest["implementations"] = {runtime_id: manifest["implementations"].pop("fixture-runtime")}
            (source / "vis-extension.json").write_text(json.dumps(manifest, indent=2) + "\n")
            install = subprocess.run([str(args.binary), "--runtime", runtime_id, "extension", "install",
                                      str(source), "--trust", "--project"], cwd=session_root, env=host.env,
                                     capture_output=True, text=True, timeout=120)
            assert install.returncode == 0, (install.returncode, install.stdout, install.stderr)
            report = load(host, session_root, runtime_id)
            assert report["loaded"] == 1 and report["failed"] == 0, report
            assert rebuilt(state, runtime_id, old), f"Missing approval for {old}"
            assert not rebuilt(state, runtime_id, new), f"Already approved for {new}"
        parked.rename(staged)
        with LIVE["gateway"](args, state, user, reuse=True) as host:
            report = load(host, session_root, runtime_id)
            assert report["loaded"] == 1 and report["failed"] == 0, report
            # The load prepares the package again in the background and keeps the approval:
            # an approval row for the new runtime version appears without a sync.
            host.await_value("/v1/runtimes", lambda _: rebuilt(state, runtime_id, new), timeout=180)
            report = load(host, session_root, runtime_id)
            assert report["loaded"] == 1 and report["failed"] == 0, report
    print(f"The package loaded after the runtime moved from {old} to {new}.")


if __name__ == "__main__":
    main()
