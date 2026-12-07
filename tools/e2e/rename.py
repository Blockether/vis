"""Check that /rename writes a title and broadcasts it without a model."""

import argparse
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
    with tempfile.TemporaryDirectory(prefix="vg-rename-") as temp:
        root = Path(temp).resolve()
        workspace = root / "workspace"
        workspace.mkdir()
        with LIVE["gateway"](args, root / "state", root / "user", extra_env=env) as host:
            sid = host.send("/v1/sessions", {"channel": "tui", "root": str(workspace)})["id"]
            base = f"/v1/sessions/{sid}"
            commands = host.send(base + "/slashes?channel=tui")["commands"]
            assert any(row["name"] == "/rename" for row in commands)
            before = host.send(base + "/seq")["seq"]
            tid = host.send(base + "/turns", {"request": "/rename  New   title"})["turn_id"]
            turn = host.await_value(base + f"/turns/{tid}", lambda row: row["status"] == "completed")
            assert turn["content"][0]["markdown"] == "**Renamed session to 'New title'**"
            assert host.send(base)["title"] == "New title"
            events = host.send(base + f"/events-since?cursor={before}")["events"]
            assert any(e["type"] == "session.title_updated" and e["title"] == "New title"
                       for e in events), events
            tid = host.send(base + "/turns", {"request": "/rename"})["turn_id"]
            turn = host.await_value(base + f"/turns/{tid}", lambda row: row["status"] == "completed")
            assert turn["content"][0]["markdown"] == "**Name it: /rename <new title>**"
            assert host.send(base)["title"] == "New title"
        with LIVE["gateway"](args, root / "state", root / "user", reuse=True, extra_env=env) as host:
            assert host.send(base)["title"] == "New title"
    print("The local rename command passed.")


if __name__ == "__main__":
    main()
