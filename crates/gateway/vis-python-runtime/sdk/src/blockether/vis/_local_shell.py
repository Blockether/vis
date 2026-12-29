"""Shell processes of the local test backend."""

from __future__ import annotations

import base64
import os
import subprocess
import threading
from collections.abc import Mapping, Sequence
from pathlib import Path
from typing import IO


def shell_argv(command: str, args: Sequence[str], *, is_login: bool) -> list[str]:
    """Return the argv that runs `command` with `args` as its literal words."""
    shell = ["/bin/bash", *(["-l"] if is_login else []), "-c"]
    return [*shell, command + ' "$@"', "bash", *args] if args else [*shell, command]


def stdin_bytes(stdin: str | Mapping[str, str] | None) -> bytes | None:
    """Return the stdin data of a start: text, `{"base64": ...}` or None."""
    if stdin is None or isinstance(stdin, str):
        return None if stdin is None else stdin.encode("utf-8")
    return base64.b64decode(stdin["base64"], validate=True)


def _feed(writer: IO[bytes], data: bytes, close: bool) -> threading.Thread:
    """Write `data` to `writer` in a thread; close it after when asked, to give EOF."""

    def run() -> None:
        try:
            if data:
                writer.write(data)
                writer.flush()
        except (OSError, ValueError):
            pass
        if close:
            try:
                writer.close()
            except OSError:
                pass

    thread = threading.Thread(target=run, daemon=True, name="vis-shell-stdin")
    thread.start()
    return thread


class ShellInput:
    """The open stdin of a process."""

    def __init__(self, writer: IO[bytes], data: bytes | None, *, is_tty: bool) -> None:
        self.writer = writer
        self.is_tty = is_tty
        self._lock = threading.Lock()
        self._initial = _feed(writer, data, False) if data else None

    def send(self, text: str, *, is_enter: bool, is_last: bool) -> None:
        close = is_last and not self.is_tty
        if is_enter and (text or not close):
            text += "\n"
        with self._lock:
            if self._initial is not None:
                self._initial.join()
                self._initial = None
            if text:
                self.writer.write(text.encode("utf-8"))
                self.writer.flush()
            if close:
                self.close()

    def close(self) -> None:
        self.writer.close()

    @property
    def closed(self) -> bool:
        return self.writer.closed


def _copy(reader: IO[bytes], sink: IO[bytes]) -> None:
    with reader, sink:
        while True:
            try:
                chunk = reader.read(65536)
            except OSError:
                return
            if not chunk:
                return
            sink.write(chunk)
            sink.flush()


def _spawn_terminal(
    argv: list[str],
    cwd: Path,
    env: Mapping[str, str] | None,
    output: Path,
    data: bytes | None,
) -> tuple[subprocess.Popen[bytes], ShellInput, threading.Thread]:
    import fcntl
    import struct
    import termios

    master, slave = os.openpty()
    fcntl.ioctl(slave, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 120, 0, 0))

    def own_terminal() -> None:
        # After setsid the terminal becomes the controlling one, for /dev/tty.
        fcntl.ioctl(0, termios.TIOCSCTTY, 0)

    try:
        process = subprocess.Popen(
            argv,
            stdin=slave,
            stdout=slave,
            stderr=slave,
            preexec_fn=own_terminal,
            cwd=cwd,
            env=env,
            start_new_session=True,
        )
    except BaseException:
        os.close(master)
        raise
    finally:
        os.close(slave)
    copier = threading.Thread(
        target=_copy,
        args=(
            os.fdopen(master, "rb", buffering=0),
            stream_path(output, "stdout").open("wb"),
        ),
        daemon=True,
        name="vis-shell-terminal",
    )
    writer = os.fdopen(os.dup(master), "wb", buffering=0)
    copier.start()
    return process, ShellInput(writer, data, is_tty=True), copier


def spawn_shell(
    argv: list[str],
    *,
    cwd: Path,
    env: Mapping[str, str] | None,
    output: Path,
    data: bytes | None,
    is_tty: bool,
    is_stdin_open: bool,
) -> tuple[subprocess.Popen[bytes], ShellInput | None, threading.Thread | None]:
    """Start `argv`, with stdout and stderr in two files next to `output`.

    Return the process, its input writer and the thread that copies the text of a
    terminal. A terminal has one stream, so all its text goes to stdout. Without one,
    stdin ends after `data` unless `is_stdin_open` is true.
    """
    if is_tty and os.name == "posix":
        return _spawn_terminal(argv, cwd, env, output, data)
    keep_open = is_tty or is_stdin_open
    with (
        stream_path(output, "stdout").open("wb") as stdout,
        stream_path(output, "stderr").open("wb") as stderr,
    ):
        process = subprocess.Popen(
            argv,
            stdin=subprocess.PIPE if keep_open or data else subprocess.DEVNULL,
            stdout=stdout,
            stderr=subprocess.STDOUT if is_tty else stderr,
            cwd=cwd,
            env=env,
            start_new_session=True,
        )
    if keep_open:
        return process, ShellInput(_pipe(process), data, is_tty=is_tty), None
    if data:
        _feed(_pipe(process), data, True)
    return process, None, None


def _pipe(process: subprocess.Popen[bytes]) -> IO[bytes]:
    """The input of a process that was started with one."""
    assert process.stdin is not None
    return process.stdin


def stream_path(output: Path, stream: str) -> Path:
    return output.with_suffix(f".{stream}")


def stream_text(output: Path, stream: str) -> str:
    """Return the whole text that the process wrote to one stream so far."""
    try:
        raw = stream_path(output, stream).read_bytes()
    except FileNotFoundError:
        return ""
    return _terminal_text(raw.decode("utf-8", "replace"))


def _escape_step(mode: str, c: str) -> tuple[str, bool]:
    """Step the escape parser of the gateway. Return the next mode and whether `c` shows."""
    if mode in ("osc", "osc-escape"):
        if c == "\x07" or (mode == "osc-escape" and c == "\\"):
            return "plain", False
        return ("osc-escape" if c == "\x1b" else "osc"), False
    if mode == "escape":
        if c == "[":
            return "csi", False
        if c == "]":
            return "osc", False
    if mode in ("escape", "escape-intermediate"):
        if " " <= c <= "/":
            return "escape-intermediate", False
        if "0" <= c <= "~":
            return "plain", False
    if mode == "csi" and "0" <= c <= "?":
        return "csi", False
    if mode in ("csi", "csi-intermediate"):
        if " " <= c <= "/":
            return "csi-intermediate", False
        if "@" <= c <= "~":
            return "plain", False
    if c == "\x1b":
        return "escape", False
    if c == "\x9b":
        return "csi", False
    return "plain", True


def _terminal_text(text: str) -> str:
    """Show text as the gateway does: without escape codes, and a CR starts a redraw."""
    out: list[str] = []
    frame: list[str] = []
    mode, redraw = "plain", False
    for c in text:
        mode, shown = _escape_step(mode, c)
        if not shown:
            continue
        if c == "\r":
            redraw = True
        elif c == "\n":
            out.extend(frame)
            out.append("\n")
            frame.clear()
            redraw = False
        elif (c < " " and c != "\t") or "\x7f" <= c <= "\x9f":
            continue
        else:
            if redraw:
                frame.clear()
                redraw = False
            frame.append(c)
    out.extend(frame)
    return "".join(out)
