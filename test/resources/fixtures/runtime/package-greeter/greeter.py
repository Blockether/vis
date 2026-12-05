import errno
import json
import os
from pathlib import Path
import socket
import subprocess
import sys


def greet(person, /, *, suffix="!", probe_port=None):
    if person == "run-program":
        programs = json.loads(os.environ["VIS_EXTENSION_EXECUTABLES"])
        return subprocess.check_output([programs["echo"], "Approved program"], text=True).strip()
    if person == "bad-result":
        return 42
    if person in ("workspace-read", "workspace-write"):
        try:
            path = Path(suffix)
            if person == "workspace-write":
                path.write_text("Changed", encoding="utf-8")
            return path.read_text(encoding="utf-8")
        except OSError:
            return "Denied"
    if probe_port is not None:
        for path in (Path(__file__), Path(sys.prefix).parents[1] / "vis-runtime.json"):
            try:
                with path.open("ab"):
                    raise AssertionError("The worker can write to a package file.")
            except OSError as error:
                if error.errno not in (errno.EACCES, errno.EPERM, errno.EROFS):
                    raise
        try:
            with socket.create_connection(("127.0.0.1", probe_port), timeout=1):
                raise AssertionError("The worker can connect to the host listener.")
        except OSError:
            pass
    return f"Hello, {person}{suffix}"


def hidden():
    return "Not declared."
