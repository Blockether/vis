"""Use an installed Vis release as a person would, with a loopback provider.

Start the selected engine as a gateway on its own port with the installed
VIS_HOME, make a session, run a text turn and a jailed runtime tool turn, check
the turn trace, and run the installed terminal client. The provider is the
golden script on 127.0.0.1, so no request leaves the computer.
"""
import argparse
import os
from pathlib import Path
import runpy
import subprocess
import sys
import tempfile

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))


def selected_bundle(home):
    record = (home / "install" / "selected").read_text().split()
    names = [item.split("=", 1)[1] for item in record if item.startswith("bundle=")]
    if len(names) != 1:
        raise RuntimeError(f"No selected bundle in {home / 'install' / 'selected'}")
    return home / "install" / "bundles" / names[0]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--home", type=Path, required=True, help="the VIS_HOME of the installation")
    args = parser.parse_args()
    home = args.home.resolve(strict=True)
    exe = ".exe" if os.name == "nt" else ""
    bundle = selected_bundle(home)
    args.binary = bundle / f"vis-agent-native{exe}"
    tui = bundle / f"vis-tui{exe}"
    with tempfile.TemporaryDirectory(prefix="vis-release-smoke-") as temp, LIVE["provider"]() as port:
        workspace = Path(temp) / "workspace"
        workspace.mkdir()
        # The placeholder credential only goes to the test server on loopback.
        args.config = f"""providers:
  - id: golden
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: golden-chat
        tool_call: true
        pricing:
          input: 5
          output: 15
"""
        with LIVE["gateway"](args, home, Path(temp) / "user", reuse=True) as host:
            LIVE["check"](host, workspace.resolve(), "chat")
            print("release smoke: gateway, session, text turn and jailed tool turn passed", flush=True)
    version = subprocess.run([str(tui), "--version"], check=True, capture_output=True, text=True)
    if not version.stdout.strip() or version.stdout.strip() == "dev":
        raise RuntimeError(f"vis-tui has no release version: {version.stdout!r}")
    print(f"release smoke: vis-tui {version.stdout.strip()}", flush=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
