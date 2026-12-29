"""One warm local Vis gateway that SDK processes share (#489).

`Client.local()` finds or starts one `vis-agent gateway` in a private state
folder and connects to it. While a client holds a lease,
the next `Agent` attaches in milliseconds instead of starting an engine. The
gateway stops by itself when its last client leaves. Supports Linux and macOS.
"""

from __future__ import annotations

import contextlib
import json
import os
import secrets
import shutil
import signal
import socket
import subprocess
import threading
import time
import urllib.request
from collections.abc import Generator, Iterator, Sequence
from pathlib import Path
from typing import TYPE_CHECKING, TypedDict, cast

from blockether.vis._backend._install import (
    _COMMAND,
    _NATIVE,
    _PINNED,
    InstallError,
    _vis_home,
    ensure_installed,
)
from blockether.vis.errors import TransportError, VisTimeout

if TYPE_CHECKING:
    from blockether.vis._types_generated import GatewayStatus

_HOST = "127.0.0.1"
# Errors quote at most this much of the gateway log, starting at a line.
_LOG_TAIL = 4096
# The gateway log says this when another program opened the chosen port first.
_PORT_TAKEN = "Address already in use"
_PORT_TRIES = 5
# A started gateway that nobody waits for would stay a zombie of this process.
_STARTED: list[subprocess.Popen[bytes]] = []


class _PortTaken(TransportError):
    """Another program opened the chosen port before the gateway."""


class _Record(TypedDict):
    url: str
    pid: int
    group: int
    command: list[str]
    db: str
    started_at: int


def _targets(
    home: str | os.PathLike[str] | None,
    executable: str | os.PathLike[str] | Sequence[str],
    startup_timeout: float,
    timeout: float,
) -> Generator[tuple[_Record, str | None, bool], None, None]:
    """Hold the service lock until the client acquires a lease or gives up."""
    folder = _folder(home)
    command = _resolve(executable)
    with _locked(folder / "lock", time.monotonic() + startup_timeout + timeout):
        record = _read(folder)
        token = _token(folder)
        health = _health(record, token) if record else None
        if record and health:
            busy = health.get("clients") or health.get("running_turns")
            if record["command"] == command or busy:
                yield record, token, True
                # The client could not attach; the idle gateway may have stopped.
                _retire(folder, record)
            else:
                _stop(folder, record, token)
        elif record:
            _retire(folder, record)
        record, token = _start(folder, command, startup_timeout)
        yield record, token, False


def _shutdown(home: str | os.PathLike[str] | None) -> bool:
    folder = _folder(home)
    with _locked(folder / "lock", time.monotonic() + 60):
        record = _read(folder)
        token = _token(folder)
        is_running = bool(record and _health(record, token))
        if record and is_running:
            _stop(folder, record, token)
        elif record:
            _retire(folder, record)
        return is_running


def _folder(home: str | os.PathLike[str] | None) -> Path:
    """Create the private state folder. The engine refuses a runtime folder others can write."""
    if os.name != "posix":
        raise ValueError("the shared local gateway currently supports Linux and macOS")
    folder = Path(home) if home is not None else _vis_home() / "sdk" / "service"
    folder.mkdir(mode=0o700, parents=True, exist_ok=True)
    folder = folder.resolve(strict=True)
    for path in (folder, folder / "runtime"):
        path.mkdir(mode=0o700, exist_ok=True)
        path.chmod(0o700)
    return folder


def _resolve(executable: str | os.PathLike[str] | Sequence[str]) -> list[str]:
    """Return the engine argv, resolved and downloaded when missing."""
    command = (
        [os.fspath(executable)]
        if isinstance(executable, (str, os.PathLike))
        else list(executable)
    )
    if not command or not all(isinstance(arg, str) and arg for arg in command):
        raise ValueError("executable must be a nonempty argv sequence")
    if command == [_COMMAND]:
        try:
            return [ensure_installed()]
        except InstallError as error:
            raise TransportError(
                f"could not start shared local gateway: {error}"
            ) from None
    return command


@contextlib.contextmanager
def _locked(path: Path, deadline: float) -> Iterator[None]:
    """Hold the exclusive lock of the state folder. Each open file has its own lock."""
    import fcntl  # POSIX only; the SDK still imports on other systems.

    fd = os.open(path, os.O_RDWR | os.O_CREAT, 0o600)
    try:
        while True:
            try:
                fcntl.flock(fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
                break
            except BlockingIOError:
                if time.monotonic() >= deadline:
                    raise VisTimeout(
                        "another process holds the lock of the shared local gateway"
                    ) from None
                time.sleep(0.05)
        yield
    finally:
        os.close(fd)


def _read(folder: Path) -> _Record | None:
    try:
        data = json.loads((folder / "gateway.json").read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None
    fields = {"url": str, "pid": int, "group": int, "command": list, "db": str}
    if not isinstance(data, dict) or not all(
        type(data.get(key)) is kind for key, kind in fields.items()
    ):
        return None
    return data  # pyright: ignore[reportReturnType]


def _write(folder: Path, record: _Record) -> None:
    """Replace the record in one step, so a reader never sees half of it."""
    target = folder / "gateway.json"
    partial = target.with_suffix(f".{os.getpid()}.tmp")
    fd = os.open(partial, os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
    with os.fdopen(fd, "w", encoding="utf-8") as stream:
        json.dump(record, stream)
    os.replace(partial, target)


def _token(folder: Path) -> str | None:
    try:
        return (folder / "token").read_text(encoding="utf-8").strip() or None
    except OSError:
        return None


def _health(record: _Record, token: str | None) -> GatewayStatus | None:
    """Return the health of the recorded gateway, or None when it is not that gateway."""
    if token is None or not _alive(record["pid"]):
        return None
    health = _probe(record["url"], token)
    if health is None or health.get("pid") != record["pid"]:
        return None
    return health


def _alive(pid: int) -> bool:
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return False
    except PermissionError:
        return True
    return True


def _owned(record: _Record) -> bool:
    """True when the recorded process still runs this service's gateway, not a reused PID."""
    if not _alive(record["pid"]):
        return False
    try:
        line = subprocess.run(
            ["ps", "-p", str(record["pid"]), "-o", "command="],
            capture_output=True,
            text=True,
            timeout=5,
            check=False,
        ).stdout
    except (OSError, subprocess.SubprocessError):
        return False
    return record["db"] in line


def _signal_group(record: _Record, sig: int) -> None:
    try:
        os.killpg(record["group"], sig)
    except (ProcessLookupError, PermissionError):
        pass


def _wait_exit(pid: int, seconds: float) -> bool:
    deadline = time.monotonic() + seconds
    while _alive(pid):
        if time.monotonic() >= deadline:
            return False
        time.sleep(0.05)
    return True


def _retire(folder: Path, record: _Record) -> None:
    """Remove a stale record. End its process only when it is still this gateway."""
    if _owned(record):
        for sig in (signal.SIGTERM, signal.SIGKILL):
            _signal_group(record, sig)
            if _wait_exit(record["pid"], 5):
                break
    (folder / "gateway.json").unlink(missing_ok=True)


def _stop(folder: Path, record: _Record, token: str | None) -> None:
    """Ask the gateway to stop, then end its process group if it does not exit."""
    request = urllib.request.Request(
        record["url"] + "/v1/admin/stop",
        data=b"",
        method="POST",
        headers={"Authorization": f"Bearer {token}"},
    )
    try:
        with urllib.request.urlopen(request, timeout=10) as reply:
            reply.read(65536)
    except (OSError, ValueError):
        pass
    if not _wait_exit(record["pid"], 15):
        _retire(folder, record)
    (folder / "gateway.json").unlink(missing_ok=True)


def _runs_native(command: list[str]) -> bool:
    """True when `command` runs the native engine, which takes `-D` arguments.

    A binary is native. A `vis-agent` launcher runs the native engine beside it when
    it is pinned, else the installed one unless its track is `dev`; with no native
    engine it runs source on the JVM. Any other argument list runs a JVM.
    """
    if len(command) != 1:
        return False
    found = shutil.which(command[0])
    if found is None:
        return False
    path = Path(found).resolve()
    try:
        with open(path, "rb") as stream:
            if stream.read(2) != b"#!":
                return True
    except OSError:
        return False
    install = _vis_home() / "install"
    beside = path.parent / _NATIVE
    if (path.parent / _PINNED).is_file() and os.access(beside, os.X_OK):
        return True
    try:
        if (install / "track").read_text(encoding="utf-8").strip() == "dev":
            return False
    except OSError:
        pass
    return any(os.access(native, os.X_OK) for native in (beside, install / _NATIVE))


def _java_option(option: str) -> str:
    """Quote an option with a space for JAVA_TOOL_OPTIONS."""
    return f'"{option}"' if any(char.isspace() for char in option) else option


def _free_port() -> int:
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as probe:
        probe.bind((_HOST, 0))
        return probe.getsockname()[1]


def _start(
    folder: Path, command: list[str], startup_timeout: float
) -> tuple[_Record, str]:
    """Start the gateway. Choose a new port when another program took the first one."""
    for _ in range(_PORT_TRIES - 1):
        with contextlib.suppress(_PortTaken):
            return _launch(folder, command, startup_timeout)
    return _launch(folder, command, startup_timeout)


def _launch(
    folder: Path, command: list[str], startup_timeout: float
) -> tuple[_Record, str]:
    """Start the gateway, wait for its health and write its record."""
    token = secrets.token_urlsafe(32)
    fd = os.open(folder / "token", os.O_WRONLY | os.O_CREAT | os.O_TRUNC, 0o600)
    with os.fdopen(fd, "w", encoding="utf-8") as stream:
        stream.write(token)
    db = str(folder / "sessions.sqlite")
    url = f"http://{_HOST}:{_free_port()}"
    env = {**os.environ, "VIS_DB_PATH": db, "VIS_RUNTIME_DIR": str(folder / "runtime")}
    # Push state (paired devices, APNs, FCM and Web Push keys) and logs stay in
    # `folder`: else this gateway would send its turns to the user's devices. Only
    # properties move them. A native engine reads them as arguments, a JVM engine
    # from JAVA_TOOL_OPTIONS, and the JVM command line refuses unknown flags.
    properties = [
        f"-Dvis.push.home={folder / 'push'}",
        f"-Dvis.logs.dir={folder / 'logs'}",
    ]
    if _runs_native(command):
        command = [*command, *properties]
    else:
        env["JAVA_TOOL_OPTIONS"] = " ".join(
            [env.get("JAVA_TOOL_OPTIONS", ""), *map(_java_option, properties)]
        ).strip()
    # Managed: it stops when its last lease ends, and a stray SIGINT or SIGHUP is
    # ignored. Its registry key is its own database, so no other Vis adopts it.
    env["VIS_GATEWAY_MANAGED"] = "1"
    env.pop("VIS_GATEWAY_URL", None)
    log = folder / "gateway.log"
    try:
        with open(log, "wb") as output:
            process = subprocess.Popen(
                [
                    *command,
                    "gateway",
                    "start",
                    "--host",
                    _HOST,
                    "--port",
                    url.rsplit(":", 1)[1],
                    "--token-file",
                    str(folder / "token"),
                    "--db",
                    db,
                    "--require-token",
                ],
                cwd=folder,
                env=env,
                stdin=subprocess.DEVNULL,
                stdout=output,
                stderr=output,
                start_new_session=True,
            )
    except OSError as error:
        raise TransportError(f"could not start shared local gateway: {error}") from None
    _STARTED.append(process)
    threading.Thread(
        target=_reap, args=(process,), name="vis-sdk-service", daemon=True
    ).start()
    record: _Record = {
        "url": url,
        "pid": process.pid,
        "group": process.pid,
        "command": command,
        "db": db,
        "started_at": time.time_ns() // 1_000_000,
    }
    deadline = time.monotonic() + startup_timeout
    while True:
        # The launcher can start the engine as a child, so the gateway names its PID.
        health = _probe(url, token, ready=True)
        pid = None if health is None else health.get("pid")
        if type(pid) is int:
            record["pid"] = pid
            _write(folder, record)
            return record, token
        if process.poll() is not None:
            tail = _log_tail(log)
            error = _PortTaken if _PORT_TAKEN in tail else TransportError
            raise error(
                f"shared local gateway exited with status {process.returncode}{tail}"
            )
        if time.monotonic() >= deadline:
            _signal_group(record, signal.SIGKILL)
            raise VisTimeout(
                "shared local gateway did not answer in time" + _log_tail(log)
            )
        time.sleep(0.1)


def _probe(url: str, token: str, *, ready: bool = False) -> GatewayStatus | None:
    """Check the gateway's identity and, at startup, wait for its store."""
    request = urllib.request.Request(
        url + ("/readyz" if ready else "/healthz"),
        headers={
            "X-Vis-Gateway-Secret": token,
            # A probe must not make the engine repair its own registry.
            "X-Vis-Suppress-Registry-Recovery": "true",
        },
    )
    try:
        with urllib.request.urlopen(request, timeout=2) as reply:
            health = json.loads(reply.read(65536))
    except (OSError, ValueError):
        return None
    if (
        isinstance(health, dict)
        and health.get("status") == "ok"
        and health.get("secret_match") is True
    ):
        return cast("GatewayStatus", health)
    return None


def _reap(process: subprocess.Popen[bytes]) -> None:
    process.wait()
    with contextlib.suppress(ValueError):
        _STARTED.remove(process)


def _log_tail(log: Path) -> str:
    try:
        with open(log, "rb") as stream:
            size = stream.seek(0, os.SEEK_END)
            stream.seek(max(0, size - _LOG_TAIL))
            end = stream.read()
    except OSError:
        return ""
    if size > _LOG_TAIL:
        end = end.partition(b"\n")[2] or end
    text = end.decode("utf-8", "replace").strip()
    return f"\nShared local gateway log:\n{text}" if text else ""
