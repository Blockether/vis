"""Run a block using the installed self-contained session command."""

import json
import os
from pathlib import Path
import subprocess
import sys
import threading


def check(store):
    found = []
    for path in store.glob("*/*/vis-runtime.json"):
        descriptor = json.loads(path.read_bytes())
        if "session" not in descriptor["roles"] or descriptor.get("interpreter"):
            continue
        root = path.parent.resolve()
        program, *args = descriptor["commands"]["session"]
        command = [root / program, *(arg.replace("${runtime_dir}", str(root)) for arg in args)]
        frames = [
            dict(id=1, op="hello", protocol_version=2, role="session", limits={"frame_bytes": 4096}),
            dict(id=2, op="configure", revision=1, context={}, tools=[]),
            dict(id=3, op="eval", revision=1, source={"text": "print(6 * 7)"}),
            dict(id=4, op="shutdown"),
        ]
        with subprocess.Popen(command, stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True) as peer:
            timer = threading.Timer(30, peer.kill)
            timer.start()
            try:
                for frame in frames:
                    print(json.dumps(frame), file=peer.stdin, flush=True)
                    if frame["op"] == "eval":
                        output = json.loads(peer.stdout.readline())
                        if output["text"] != "42\n":
                            raise RuntimeError(output)
                    reply = json.loads(peer.stdout.readline())
                    if reply["id"] != frame["id"] or "value" not in reply:
                        raise RuntimeError(reply)
                    if frame["op"] == "eval" and reply["value"]["status"] != "ok":
                        raise RuntimeError(reply)
                if peer.wait() != 0:
                    raise RuntimeError("Session shutdown failed")
            finally:
                timer.cancel()
                if peer.poll() is None:
                    peer.kill()
        found.append(descriptor["id"])
    if not found:
        raise RuntimeError(f"No self-contained session in {store}")
    print("Verified sessions:", *found)


if __name__ == "__main__":
    temp = Path(os.environ.get("RUNNER_TEMP", "."))
    home = temp / ("local/Vis" if os.name == "nt" else "home/.vis")
    check(Path(sys.argv[1]) if len(sys.argv) > 1 else home / "runtimes")
