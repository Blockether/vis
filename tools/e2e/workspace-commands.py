"""Check local workspace commands without a model."""

import argparse
import os
from pathlib import Path
import runpy
import tempfile

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
STAGE = runpy.run_path(str(Path(__file__).parents[1] / "testenv/stage.py"))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis-micro")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    args.text_only = True
    args.config = """providers:
  - id: script
    base_url: http://127.0.0.1:1/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
"""
    env = STAGE["staged_runtime"]()
    if env is None:
        parser.error("Prepare the native runtime with bin/test-env stage.")
    with tempfile.TemporaryDirectory(prefix="vg-workspace-commands-") as temp:
        root = Path(temp).resolve()
        workspace = root / "workspace"
        workspace.mkdir()
        with LIVE["gateway"](args, root / "state", root / "user", extra_env=env) as host:
            sid = host.send("/v1/sessions", {"channel": "tui", "root": str(workspace)})["id"]
            base = f"/v1/sessions/{sid}"
            commands = host.send(base + "/slashes?channel=tui")["commands"]
            assert any(row["name"] == "/reload" for row in commands), commands

            def command(text):
                before = host.send(base + "/seq")["seq"]
                tid = host.send(base + "/turns", {"request": text})["turn_id"]
                turn = host.await_value(base + f"/turns/{tid}", lambda row: row["status"] == "completed")
                events = host.send(base + f"/events-since?cursor={before}")["events"]
                assert any(e["type"] == "turn.completed" and e.get("turn_id") == tid
                           and e.get("content") == turn["content"] for e in events), events
                return turn["content"][0]["markdown"]

            assert command("/reload --invalid") == "**Usage: /reload [--all]**"
            assert command("/reload --all").startswith("**Reloaded 0 extensions · all loaded again**")
            assert command("/test") == "**Extension tests are not available in this process**"
            if os.name != "nt":
                report = command("/net-probe https://unresolved.invalid/")
                assert "Target: HTTPS GET unresolved.invalid:443/" in report, report
                assert "No request was sent." in report, report
    print("The local workspace commands passed.")


if __name__ == "__main__":
    main()
