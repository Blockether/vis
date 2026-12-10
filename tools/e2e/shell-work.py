"""Check normal work and denials in a real session shell."""

import argparse
import json
import os
import runpy
import shlex
import shutil
import socket
import sys
import tempfile
import time
from pathlib import Path

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
INTERPRETER = LIVE["RUNTIME"] + "3"

WORK = {
    "git": "git init -q repo && git -C repo -c user.email=test@example.test "
    "-c user.name=Test commit -qm smoke --allow-empty",
    "gcc": 'd=$(mktemp -d "${TMPDIR%/}/tool.XXXXXX"); gcc main.c -o app; ./app; gcc main.c -o "$d/app"; "$d/app"',
    "multiprocessing": f"{INTERPRETER} pools.py",
    "uv": '"$HOME/.local/bin/uv" --version',
    "make": "make -sj2",
    "mkfifo": 'mkfifo fifo; printf test >fifo & test "$(cat fifo)" = test; wait',
    "flock": "flock lock true",
    "tar": 'tar -cf archive.tar main.c; test "$(tar -tf archive.tar)" = main.c',
}

POOLS = """from concurrent.futures import ProcessPoolExecutor
from multiprocessing import get_context

if __name__ == "__main__":
    ctx = get_context("fork")
    pool = ctx.Pool(2)
    assert pool.map(abs, [-1, -2]) == [1, 2]
    pool.close()
    pool.join()
    with ProcessPoolExecutor(2, mp_context=ctx) as workers:
        assert list(workers.map(abs, [-3, -4])) == [3, 4]
"""

DENIALS = """import errno
import os
import socket
import sys


def denied(name, action):
    try:
        action()
    except OSError as error:
        assert error.errno in (errno.EACCES, errno.EPERM), (name, error)
        print(f"PASS {name}")
    else:
        raise AssertionError(f"{name} was permitted")


def connect(family, address):
    with socket.socket(family) as sock:
        sock.settimeout(3)
        sock.connect(address)


outside, unix, tcp, pid = sys.argv[1:]
denied("write outside project", lambda: open(outside, "w"))
denied("AF_UNIX connect", lambda: connect(socket.AF_UNIX, unix))
denied("outbound IP with network off", lambda: connect(socket.AF_INET, ("127.0.0.1", int(tcp))))
if sys.platform == "linux":
    denied("read another process in /proc", lambda: open(f"/proc/{pid}/environ", "rb"))
"""


def script(project, user, outside, unix, tcp):
    """Build small test inputs and commands for one sandbox shell."""
    (project / "main.c").write_text("int main(void) { return 0; }\n")
    (project / "pools.py").write_text(POOLS)
    (project / "denials.py").write_text(DENIALS)
    (project / "Makefile").write_text("all: a b\na b:\n\t@true\n")
    rows = ["failed=0"]
    uv = Path.home() / ".local/bin/uv"
    if uv.is_file() and sys.platform == "linux":
        fixture = user / ".local/bin/uv"
        fixture.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(uv, fixture)
    for name, command in WORK.items():
        if name == "uv" and not (user / ".local/bin/uv").is_file():
            rows.append("echo 'SKIP uv: no Linux ~/.local/bin/uv fixture'")
            continue
        if name == "flock" and sys.platform == "darwin":
            command = shlex.join([INTERPRETER, "-c", 'import fcntl; fcntl.flock(open("lock", "w"), fcntl.LOCK_EX)'])
        rows.append(
            f"if /bin/bash -ec {shlex.quote(command)}; then echo 'PASS {name}'; "
            f"else echo 'FAIL {name}'; failed=1; fi"
        )
    args = shlex.join([str(outside), str(unix), str(tcp), str(os.getpid())])
    rows.extend([f"{INTERPRETER} denials.py {args} || failed=1", 'exit "$failed"'])
    return "\n".join(rows)


def check(args, root, outside, unix, tcp):
    project = root / "project"
    user = root / "user"
    project.mkdir()
    with LIVE["gateway"](args, root / "state", user) as host:
        command = script(project, user, outside, unix, tcp)
        sid = host.send(
            "/v1/sessions",
            {
                "channel": "tui",
                "root": str(project),
                "runtime_id": host.runtime_id,
            },
        )["id"]
        wrapped = (
            f"/bin/bash -c {shlex.quote(command)} > work.log 2>&1; echo $? > work.exit"
        )
        code = f'print((await session.shell({json.dumps({"command": wrapped, "timeout": 30})}))["id"])'
        reply = host.send(f"/v1/sessions/{sid}/run", {"code": code}, timeout=60)
        assert not reply.get("is_error"), reply
        log, status = project / "work.log", project / "work.exit"
        deadline = time.monotonic() + 35
        while time.monotonic() < deadline:
            if status.exists() and status.read_text().endswith("\n"):
                break
            time.sleep(0.05)
        assert log.exists(), "Shell did not start"
        print(log.read_text(), end="")
        assert status.exists() and status.read_text().strip() == "0", (
            "Shell work failed"
        )
        assert not outside.exists(), outside


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, required=True)
    parser.add_argument("--packages", type=Path, required=True)
    parser.add_argument("--resources", type=Path, required=True)
    args = parser.parse_args()
    for field in ("binary", "packages", "resources"):
        setattr(args, field, getattr(args, field).resolve(strict=True))
    with (
        tempfile.TemporaryDirectory(prefix="vis-shell-", dir="/tmp") as temp,
        LIVE["provider"]() as port,
        socket.socket(socket.AF_UNIX) as unix,
        socket.socket() as tcp,
    ):
        root = Path(temp).resolve()
        sock = root / "listener"
        unix.bind(str(sock))
        unix.listen()
        tcp.bind(("127.0.0.1", 0))
        tcp.listen()
        args.config = f"""runtime_settings:
  {LIVE["RUNTIME"]}:
    interpreter: {json.dumps(str(Path(sys.executable).resolve()))}
providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
jail:
  enabled: true
"""
        check(args, root, root / "outside", sock, tcp.getsockname()[1])


if __name__ == "__main__":
    main()
