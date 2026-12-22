"""Run the session suite against installed self-contained packages."""

import json
import os
import subprocess
import sys
from pathlib import Path


def check(store):
    found = []
    for path in store.glob("*/*/vis-runtime.json"):
        descriptor = json.loads(path.read_bytes())
        if "session" not in descriptor["roles"] or descriptor.get("interpreter"):
            continue
        root = path.parent.resolve()
        suite = Path(__file__).with_name("runtime-conformance.py")
        subprocess.run([sys.executable, suite, root], check=True)
        found.append(descriptor["id"])
    if not found:
        raise RuntimeError(f"No self-contained session in {store}")
    print("Verified sessions:", *found)


if __name__ == "__main__":
    temp = Path(os.environ.get("RUNNER_TEMP", "."))
    home = temp / ("local/Vis" if os.name == "nt" else "home/.vis")
    check(Path(sys.argv[1]) if len(sys.argv) > 1 else home / "runtimes")
