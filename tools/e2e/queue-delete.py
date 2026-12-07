"""Check the queued-turn DELETE replies against the loopback provider."""

import argparse
import json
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
    env = STAGE["staged_runtime"]()
    if env is None:
        parser.error("Prepare the native runtime with bin/test-env stage.")
    with tempfile.TemporaryDirectory(prefix="vg-queue-delete-") as temp, LIVE["provider"]() as port:
        root = Path(temp).resolve()
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
"""
        with LIVE["gateway"](args, root / "state", root / "user", extra_env=env) as host:
            sid = host.send("/v1/sessions", {"channel": "tui", "root": str(root)})["id"]
            base = f"/v1/sessions/{sid}/turns"
            held = host.send(base, {"request": LIVE["HOLD"]})["turn_id"]
            LIVE["await_provider_hold"](port)
            queued = host.send(base, {"request": LIVE["QUEUED"]})["turn_id"]
            try:
                host.send(f"{base}/{held}", method="DELETE")
            except RuntimeError as err:
                status, reply = str(err).split(": HTTP ", 1)[1].split(" ", 1)
                assert status == "409", err
                assert json.loads(reply)["error"] == {"type": "not-queued",
                    "message": "turn is not queued", "turn_id": held, "turn_status": "running"}, err
            else:
                raise AssertionError("DELETE accepted a running turn.")
            assert host.send(f"{base}/{queued}", method="DELETE") == {"status": "deleted"}
    print("The queued-turn DELETE replies passed.")


if __name__ == "__main__":
    main()
