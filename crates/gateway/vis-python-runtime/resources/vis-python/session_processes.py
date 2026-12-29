"""Run Python subprocesses as supervised Vis shell tasks."""

import asyncio
import base64
import io
import os
import math
import session_display
import subprocess
import sys
import time

TYPE_CHECKING = False
if TYPE_CHECKING:
    from typing import Any

WAIT_STEP = 600
PIPE_CHUNK = 64 * 1024
TEXT_CHUNK = 256 * 1024
# The most text of one stream that a task holds: its start and its end.
TEXT_HEAD, TEXT_TAIL = 4_000_000, 12_000_000
DEFAULT_WAIT = 10
_DEFAULT: "Any" = object()
_native_run = subprocess.run
# The name that the model calls, and the two calls that its methods make.
SHELL = "powershell" if os.name == "nt" else "bash"
WAIT, OPERATION = f"{SHELL}_wait", f"{SHELL}_operation"
SERVICES = {SHELL, WAIT, OPERATION}
OFF = (
    "vis sandbox: shell commands are off in this session, so subprocess, "
    "os.system, os.popen and asyncio subprocesses cannot run"
)
_call = _call_async = None


def install(call, call_async=None):
    """Route process creation through the session, or refuse it with shell off."""
    global _call, _call_async
    _call, _call_async = call, call_async
    subprocess.run = run
    subprocess.Popen = ShellPopen  # os.popen looks up subprocess.Popen at call time.
    os.system = system
    asyncio.create_subprocess_exec = asyncio.subprocess.create_subprocess_exec = (
        create_exec
    )
    asyncio.create_subprocess_shell = asyncio.subprocess.create_subprocess_shell = (
        create_shell
    )


def _host(tool, **args):
    if _call is None:
        raise RuntimeError(OFF)
    return _call(tool, args)


async def _host_async(tool, **args):
    if _call_async is None:
        raise RuntimeError(OFF)
    return await _call_async(tool, args)


def _text(data):
    return data if isinstance(data, str) else bytes(data).decode("utf-8", "replace")


def _stdin(data):
    if isinstance(data, str) and data not in ("tty", "null"):
        return data
    raw = data.encode() if isinstance(data, str) else memoryview(data)
    return {"base64": base64.b64encode(raw).decode("ascii")}


def _options(
    args, cwd, env, stdin, shell, start_new_session=False, preexec_fn=None, launch=()
):
    launch_ops, new_session = _preexec(preexec_fn)
    launch_ops += launch
    single = isinstance(args, (str, bytes, os.PathLike))
    options: dict
    if shell:
        if not single:
            raise TypeError("Use a command string with shell=True")
        options = {"command": os.fsdecode(args)}
    else:
        words = [os.fsdecode(arg) for arg in ([args] if single else args)]
        if not words or not words[0]:
            raise ValueError("A program name is required")
        options = {"argv": words}
    if start_new_session or new_session:
        options["start_new_session"] = True
    if launch_ops:
        options["launch_ops"] = launch_ops
    if cwd is not None:
        options["cwd"] = os.fsdecode(os.fspath(cwd))
    if env is not None:
        requested = {os.fsdecode(k): os.fsdecode(v) for k, v in env.items()}
        if os.name == "nt":
            requested = {k.upper(): v for k, v in requested.items()}
        options["inherit_env"] = False
        options["env"] = requested
    if stdin == subprocess.PIPE:
        options["is_stdin_open"] = True
    elif hasattr(stdin, "read"):
        options["stdin"] = _stdin(stdin.read())
    elif stdin not in (None, subprocess.DEVNULL):
        raise ValueError("Unsupported subprocess stdin")
    return options


def _write_sink(sink, data, inherited):
    if not data or sink in (subprocess.PIPE, subprocess.DEVNULL, subprocess.STDOUT):
        return
    if sink is None:
        inherited.write(_text(data))
    elif isinstance(sink, int):
        while data:
            data = data[os.write(sink, data) :]
    else:
        try:
            sink.write(data)
        except TypeError:
            sink.write(_text(data))


class _ShellTask:
    def __init__(self, started, stdout, stderr):
        self.handle = {"id": started["id"]}
        if started.get("token"):
            self.handle["token"] = started["token"]
        self.snapshot = started.get("snapshot") or {}
        self.pid = None
        self.returncode = None
        self.streams = ("out",) if stderr == subprocess.STDOUT else ("stdout", "stderr")
        self.sinks = (stdout, stderr)
        self.output = {}
        self.texts = {}
        self.delivered = False
        self.update(self.snapshot)

    @staticmethod
    def is_live(snapshot):
        return snapshot.get("status") in (None, "running", "starting")

    def update(self, snapshot):
        self.pid = snapshot.get("pid") or self.pid
        if self.is_live(snapshot):
            return False
        self.snapshot = snapshot
        return True

    def wait_args(self, timeout):
        return {"handles": [self.handle], "timeout": timeout}

    def waited(self, reply):
        return any(
            self.update(row.get("snapshot") or {})
            for row in reply.get("finished") or []
        )

    def operation(self, operation, **options):
        return {"handle": self.handle, "operation": operation, "options": options}

    def sends(self, data, last):
        raw = data.encode() if isinstance(data, str) else memoryview(data).cast("B")
        for start in range(0, max(1, len(raw)), PIPE_CHUNK):
            end = start + PIPE_CHUNK
            yield self.operation(
                "send", data=_stdin(raw[start:end]), is_last=last and end >= len(raw)
            )

    async def send_async(self, data, last):
        for request in self.sends(data, last):
            await _host_async(OPERATION, **request)

    def text(self, stream):
        """The whole text of one stream. A running command is read again each time."""
        if stream in self.texts:
            return self.texts[stream]
        is_live = self.is_live(self.snapshot)
        if not is_live and not self.snapshot.get(f"{stream}_omitted_chars"):
            return self.snapshot.get(stream) or ""
        text = self.read_text(stream)
        if not is_live:
            self.texts[stream] = text
        return text

    def read_text(self, stream):
        """Read the log in parts: one answer of the host cannot hold a long text."""
        parts, offset, end, tail = [], 0, None, 0
        while end is None or offset < end:
            options = {"stream": stream, "offset": offset, "limit": TEXT_CHUNK}
            page = _host(OPERATION, **self.operation("read_text", **options))
            parts.append(page["text"])
            if end is None:
                # A running command can write faster than this reads.
                end = page["size"]
                tail = end - TEXT_TAIL
            if page["next"] <= offset:
                break
            offset = page["next"]
            if TEXT_HEAD <= offset < tail:
                gap = (tail - offset) / 1e6
                parts.append(f"\n… {gap:.1f} {session_display.LEFT_OUT}\n")
                offset = tail
        return "".join(parts)

    def read_request(self, stream, offset):
        return self.operation("read_bytes", stream=stream, offset=offset)

    @staticmethod
    def append_page(stream, data, page, partial=False):
        chunk = base64.b64decode(page["base64"], validate=True)
        data.extend(chunk)
        if (
            type(page["next"]) is not int
            or page["next"] != len(data)
            or type(page["eof"]) is not bool
        ):
            raise ValueError("Invalid shell byte page")
        if not chunk and not page["eof"] and not partial:
            raise ValueError("Incomplete shell byte stream")
        return page["eof"] or not chunk

    async def collect_async(self):
        for stream in self.collect():
            data = bytearray()
            while True:
                page = await _host_async(
                    OPERATION, **self.read_request(stream, len(data))
                )
                if self.append_page(stream, data, page):
                    break
            self.output[stream] = bytes(data)

    def collect(self):
        for stream, sink in zip(self.streams, self.sinks):
            if sink == subprocess.DEVNULL:
                continue
            yield stream
        code = self.snapshot.get("exit")
        self.returncode = code if isinstance(code, int) else -9

    def deliver(self):
        if self.delivered:
            return
        self.delivered = True
        for stream, sink, inherited in zip(
            self.streams, self.sinks, (sys.stdout, sys.stderr)
        ):
            _write_sink(sink, self.output.get(stream, b""), inherited)


class _Input(io.RawIOBase):
    """A writable pipe; writes go to the running shell task."""

    def __init__(self, popen):
        self.popen = popen

    def writable(self):
        return True

    def write(self, data):
        if self.closed:
            raise ValueError("write to closed file")
        data = memoryview(data).tobytes()
        if data:
            self.popen._send(data)
        return len(data)

    def close(self):
        if not self.closed:
            try:
                self.popen._send(b"", last=True)
            finally:
                super().close()


class _Output(io.RawIOBase):
    """The output of a command; the first read waits for the command to end."""

    def __init__(self, popen, stream):
        self.popen = popen
        self.stream = stream
        self.data = None
        self.at = 0

    def readable(self):
        return True

    def readinto(self, buffer):
        if self.data is None:
            self.popen.wait()
            self.data = self.popen._task.output.get(self.stream, b"")
        count = min(len(buffer), len(self.data) - self.at)
        buffer[:count] = self.data[self.at : self.at + count]
        self.at += count
        return count


LIMITS = ("as", "core", "cpu", "data", "fsize", "memlock", "nofile", "nproc", "stack")
PREEXEC = (
    "preexec_fn cannot run Python in a Vis shell task; use os.setpgrp, os.setsid "
    "or functools.partial of os.umask, os.nice, resource.setrlimit or "
    "signal.signal(sig, signal.SIG_DFL)"
)


def _whole(value, low=None, high=None):
    if isinstance(value, bool) or not isinstance(value, int):
        raise TypeError
    if (low is not None and value < low) or (high is not None and value > high):
        raise TypeError
    return int(value)


def _rlimit(args):
    import resource

    names = {getattr(resource, "RLIMIT_" + name.upper(), None): name for name in LIMITS}
    names.pop(None, None)
    if len(args) != 2 or not isinstance(args[1], (tuple, list)) or len(args[1]) != 2:
        raise TypeError
    name = names.get(_whole(args[0]))
    if name is None:
        raise TypeError

    def bound(value):
        return None if value == resource.RLIM_INFINITY else _whole(value, 0)

    return {
        "op": "setrlimit",
        "resource": name,
        "soft": bound(args[1][0]),
        "hard": bound(args[1][1]),
    }


def _preexec(preexec_fn):
    """Turn a known preexec_fn into launch ops and a new session flag."""
    if preexec_fn is None:
        return [], False
    if os.name == "nt":
        raise ValueError("preexec_fn is not supported on Windows platforms")
    if preexec_fn is os.setsid:
        return [], True
    if preexec_fn is os.setpgrp:
        return [{"op": "setpgid"}], False
    import functools
    import resource
    import signal

    if type(preexec_fn) is functools.partial and not preexec_fn.keywords:
        target, args = preexec_fn.func, preexec_fn.args
        try:
            if target is os.umask and len(args) == 1:
                return [{"op": "umask", "value": _whole(args[0], 0, 0o777)}], False
            if target is os.nice and len(args) == 1:
                return [{"op": "nice", "value": _whole(args[0], 1, 19)}], False
            if target is resource.setrlimit:
                return [_rlimit(args)], False
            if target is signal.signal and len(args) == 2 and args[1] is signal.SIG_DFL:
                return [{"op": "reset_signal", "signal": _whole(args[0], 1)}], False
        except TypeError:
            pass
    raise ValueError(PREEXEC)


_fd_sequence = 0


def _fd_channel():
    """Return the session descriptor socket from VIS_FD_CHANNEL, or refuse."""
    try:
        return int(os.environ["VIS_FD_CHANNEL"])
    except (KeyError, ValueError):
        raise ValueError(
            "pass_fds needs a descriptor channel to the gateway, "
            "and this session has none"
        ) from None


def _pass_fds(pass_fds):
    """Check pass_fds like the gateway does: unique, ascending, 3 or more, at most 64."""
    if not pass_fds:
        return []
    if os.name == "nt":
        raise ValueError("pass_fds not supported on Windows.")
    fds = sorted({_whole(fd) for fd in pass_fds})
    if fds[0] < 3 or len(fds) > 64:
        raise ValueError("pass_fds takes at most 64 descriptors of 3 or more")
    _fd_channel()
    return fds


def _hand_over(options, fds):
    """Send fds over the descriptor channel just before the launch request names them."""
    global _fd_sequence
    if not fds:
        return
    import socket

    _fd_sequence = max(_fd_sequence + 1, time.time_ns())
    from session_policy import HANDOVER

    HANDOVER.active = True
    try:
        channel = socket.socket(fileno=os.dup(_fd_channel()))
        try:
            socket.send_fds(channel, [_fd_sequence.to_bytes(8, "little")], fds)
        finally:
            channel.close()
    finally:
        HANDOVER.active = False
    options["pass_fds"] = fds


CREATE_NEW_PROCESS_GROUP = 0x200
# Windows priority classes; a shell task can only lower priority, so only these map to nice.
PRIORITY_NICE = {0x20: None, 0x4000: 10, 0x40: 19}
PRIORITY_CLASSES = (0x20, 0x4000, 0x40, 0x8000, 0x80, 0x100)
UNSUPPORTED = "Unsupported subprocess launch options"


def _handle_list(startupinfo):
    """Return the sorted handle values of a STARTUPINFO that sets only handle_list."""
    attributes = getattr(startupinfo, "lpAttributeList", None) or {}
    if (
        getattr(startupinfo, "dwFlags", 0)
        or getattr(startupinfo, "wShowWindow", 0)
        or any(
            getattr(startupinfo, name, None) is not None
            for name in ("hStdInput", "hStdOutput", "hStdError")
        )
        or not isinstance(attributes, dict)
        or set(attributes) - {"handle_list"}
    ):
        raise ValueError(UNSUPPORTED)
    try:
        handles = sorted(
            {_whole(handle, 1) for handle in attributes.get("handle_list") or ()}
        )
    except TypeError:
        raise ValueError(UNSUPPORTED) from None
    if len(handles) > 64:
        raise ValueError(UNSUPPORTED)
    return handles


def _windows_launch(creationflags, startupinfo):
    """Map Windows creationflags and a handle_list to launch ops and shell options."""
    if isinstance(creationflags, bool) or not isinstance(creationflags, int):
        raise ValueError(UNSUPPORTED)
    priority = [flag for flag in PRIORITY_CLASSES if creationflags & flag]
    rest = creationflags & ~(CREATE_NEW_PROCESS_GROUP | sum(PRIORITY_CLASSES))
    if rest or len(priority) > 1 or (priority and priority[0] not in PRIORITY_NICE):
        raise ValueError(UNSUPPORTED)
    ops, extra = [], {}
    if creationflags & CREATE_NEW_PROCESS_GROUP:
        extra["start_new_session"] = True
    if priority and PRIORITY_NICE[priority[0]]:
        ops.append({"op": "nice", "value": PRIORITY_NICE[priority[0]]})
    handles = [] if startupinfo is None else _handle_list(startupinfo)
    if handles:
        extra["pass_fds"] = handles
    return ops, extra


def _launch_defaults(
    *,
    pass_fds=(),
    restore_signals=True,
    creationflags=0,
    startupinfo=None,
    group=None,
    extra_groups=None,
    user=None,
    umask=-1,
    pipesize=-1,
    process_group=None,
):
    """Refuse launch options a shell task cannot honour.

    Return launch ops, pass_fds to hand over, and extra shell options from Windows flags.
    """
    fds = _pass_fds(pass_fds)
    windows_ops, extra = [], {}
    if os.name == "nt":
        windows_ops, extra = _windows_launch(creationflags, startupinfo)
        creationflags, startupinfo = 0, None
    if (
        not restore_signals
        or creationflags
        or startupinfo is not None
        or group is not None
        or extra_groups is not None
        or user is not None
        or pipesize != -1
        or process_group not in (None, -1, 0)
        or (umask != -1 and (os.name == "nt" or not 0 <= umask <= 0o777))
        or (process_group == 0 and os.name == "nt")
    ):
        raise ValueError(UNSUPPORTED)
    ops = windows_ops + ([] if umask == -1 else [{"op": "umask", "value": umask}])
    return ops + ([{"op": "setpgid"}] if process_group == 0 else []), fds, extra


def _signal_task(process, sig):
    if sig == 0:
        return
    if sig not in (9, 15):
        raise ValueError("Vis shell tasks support only termination signals")
    process.kill()


class ShellPopen:
    """A subprocess.Popen that runs the command as a Vis shell task."""

    def __init__(
        self,
        args,
        bufsize=-1,
        executable=None,
        stdin=None,
        stdout=None,
        stderr=None,
        preexec_fn=None,
        close_fds=True,
        shell=False,
        cwd=None,
        env=None,
        universal_newlines=None,
        *rest,
        text=None,
        encoding=None,
        errors=None,
        start_new_session=False,
        **launch,
    ):
        launch, fds, extra = _launch_defaults(**launch)
        if _call is None:
            raise RuntimeError(OFF)
        if executable is not None or not close_fds or rest:
            raise ValueError("Unsupported subprocess launch options")
        if (
            text is not None
            and universal_newlines is not None
            and bool(text) != bool(universal_newlines)
        ):
            raise subprocess.SubprocessError(
                "Cannot disambiguate when both text and universal_newlines are supplied but different"
            )
        self.args = args
        self.text_mode = bool(text or universal_newlines or encoding or errors)
        self.encoding, self.errors = encoding or "utf-8", errors or "strict"
        self._input_closed = False
        options = _options(
            args, cwd, env, stdin, shell, start_new_session, preexec_fn, launch
        )
        options.update(extra)
        _hand_over(options, fds)
        started = _host(SHELL, options=options)
        self._task = _ShellTask(started, stdout, stderr)
        self.stdin = self.stdout = self.stderr = None
        if stdin == subprocess.PIPE:
            self.stdin = self._wrap(_Input(self))
        if stdout == subprocess.PIPE:
            self.stdout = self._wrap(
                io.BufferedReader(_Output(self, self._task.streams[0]))
            )
        if stderr == subprocess.PIPE:
            self.stderr = self._wrap(io.BufferedReader(_Output(self, "stderr")))
        self._settle(self._task.snapshot)

    def _wrap(self, stream):
        if self.text_mode:
            return io.TextIOWrapper(
                stream, encoding=self.encoding, errors=self.errors, write_through=True
            )
        return stream

    @property
    def pid(self):
        return self._task.pid

    @property
    def returncode(self):
        return self._task.returncode

    def _settle(self, snapshot):
        if self._task.update(snapshot):
            self._collect()

    def _read_bytes(self, stream, partial=False):
        data = bytearray()
        while True:
            page = _host(OPERATION, **self._task.read_request(stream, len(data)))
            if self._task.append_page(stream, data, page, partial):
                return bytes(data)

    def _collect(self):
        for stream in self._task.collect():
            self._task.output[stream] = self._read_bytes(stream)

    def _send(self, data, last=False):
        if self._input_closed or self.returncode is not None:
            if data:
                raise BrokenPipeError("shell task stdin is closed")
            return
        try:
            for request in self._task.sends(data, last):
                _host(OPERATION, **request)
        except Exception as error:
            if self.poll() is None:
                raise
            if data:
                raise BrokenPipeError("shell task stdin is closed") from error
        finally:
            if last:
                self._input_closed = True

    def wait(self, timeout=None) -> int:
        deadline = None if timeout is None else time.monotonic() + timeout
        while self.returncode is None:
            left = WAIT_STEP if deadline is None else deadline - time.monotonic()
            try:
                reply = _host(
                    WAIT, **self._task.wait_args(max(0, min(left, WAIT_STEP)))
                )
            except BaseException:
                # An interrupted eval must not leave the command running.
                try:
                    self.kill()
                finally:
                    self._task.returncode = -9
                raise
            if self._task.waited(reply):
                self._collect()
                break
            if deadline is not None and time.monotonic() >= deadline:
                # A deadline comes from a timeout.
                raise subprocess.TimeoutExpired(self.args, timeout)  # pyright: ignore[reportArgumentType]
        self._task.deliver()
        # The loop ends only with a code.
        return self.returncode  # pyright: ignore[reportReturnType]

    def poll(self):
        try:
            return self.wait(0)
        except subprocess.TimeoutExpired:
            return None

    def _feed(self, input):
        if self.stdin is not None and not self.stdin.closed:
            if input is not None:
                input = (
                    input.encode(self.encoding, self.errors)
                    if self.text_mode
                    else memoryview(input).tobytes()
                )
            try:
                self._send(input or b"", last=True)
            except BrokenPipeError:
                pass
            finally:
                self.stdin.close()

    def communicate(self, input=None, timeout=None):
        self._feed(input)
        try:
            self.wait(timeout)
        except subprocess.TimeoutExpired as error:
            # Keep the pipes intact for a retry. Timeout output is always bytes.
            for stream, sink in zip(self._task.streams, self._task.sinks):
                if sink != subprocess.PIPE:
                    continue
                try:
                    data = self._read_bytes(stream, partial=True)
                except Exception:
                    # A log failure must not mask the timeout or prevent run() cleanup.
                    continue
                if data:
                    if stream == "stderr":
                        error.stderr = data
                    else:
                        error.output = data
            raise
        return tuple(
            stream.read() if stream is not None else None
            for stream in (self.stdout, self.stderr)
        )

    def send_signal(self, sig):
        _signal_task(self, sig)

    def kill(self):
        """Stop the shell task, also while the eval is being interrupted."""
        if self.returncode is None:
            if _call is None:
                raise RuntimeError(OFF)
            self._input_closed = True
            _call(OPERATION, self._task.operation("cancel"), False)

    terminate = kill

    def __enter__(self):
        return self

    def __exit__(self, *_):
        for stream in (self.stdout, self.stderr, self.stdin):
            if stream is not None:
                stream.close()
        self.wait()

    def __repr__(self):
        return f"<ShellPopen: returncode: {self.returncode} args: {self.args!r}>"


def system(command):
    """Run a command as a Vis shell task, like os.system."""
    code = ShellPopen(os.fsdecode(command), shell=True).wait()
    return code << 8 if os.name != "nt" and code >= 0 else code


class _AsyncInput:
    """Keep writes in order while the event loop waits for host replies."""

    def __init__(self, process):
        self._process = process
        self._pending = None
        self._closed = False

    def _queue(self, data, last):
        previous = self._pending

        async def send():
            if previous is not None:
                await previous
            if self._process.returncode is not None:
                if data:
                    raise BrokenPipeError("shell task stdin is closed")
                return
            await self._process._task.send_async(data, last)

        self._pending = asyncio.create_task(send())

    def write(self, data):
        if self._closed:
            raise BrokenPipeError("shell task stdin is closed")
        data = memoryview(data).tobytes()
        if data:
            self._queue(data, False)

    def writelines(self, lines):
        self.write(b"".join(lines))

    def _finish(self, data=b""):
        if not self._closed:
            self._closed = True
            self._queue(data, True)

    def close(self):
        self._finish()

    write_eof = close

    def can_write_eof(self):
        return True

    def is_closing(self):
        return self._closed

    async def drain(self):
        if self._pending is not None:
            await asyncio.shield(self._pending)

    wait_closed = drain


class _AsyncProcess:
    def __init__(self, started, stdin, stdout, stderr, limit):
        self._task = _ShellTask(started, stdout, stderr)
        self.stdin = _AsyncInput(self) if stdin == subprocess.PIPE else None
        self.stdout = asyncio.StreamReader(limit) if stdout == subprocess.PIPE else None
        self.stderr = asyncio.StreamReader(limit) if stderr == subprocess.PIPE else None
        self._stopping = None
        self._completion = asyncio.create_task(self._complete())

    @property
    def returncode(self):
        return self._task.returncode

    @property
    def pid(self):
        return self._task.pid

    async def _complete(self):
        readers = ((self.stdout, self._task.streams[0]), (self.stderr, "stderr"))
        try:
            while not self._task.update(self._task.snapshot):
                reply = await _host_async(WAIT, **self._task.wait_args(WAIT_STEP))
                if self._task.waited(reply):
                    break
            await self._task.collect_async()
            self._task.deliver()
        except BaseException as error:
            for reader, _ in readers:
                if reader is not None:
                    # A cancelled read must see the cancel. typeshed names only Exception.
                    reader.set_exception(error)  # pyright: ignore[reportArgumentType]
            raise
        for reader, stream in readers:
            if reader is not None:
                reader.feed_data(self._task.output.get(stream, b""))
                reader.feed_eof()
        return self.returncode

    async def wait(self):
        if self._stopping is not None:
            await asyncio.shield(self._stopping)
        return await asyncio.shield(self._completion)

    async def communicate(self, input=None):
        if self.stdin is not None:
            self.stdin._finish(
                memoryview(input).tobytes() if input is not None else b""
            )
            try:
                await self.stdin.wait_closed()
            except (BrokenPipeError, ConnectionResetError):
                pass
        await self.wait()
        out = await self.stdout.read() if self.stdout is not None else None
        err = await self.stderr.read() if self.stderr is not None else None
        return out, err

    def kill(self):
        if self.returncode is None and self._stopping is None:
            self._stopping = asyncio.create_task(
                _host_async(OPERATION, **self._task.operation("cancel"))
            )

    terminate = kill

    def send_signal(self, sig):
        _signal_task(self, sig)


async def _create_async(
    args,
    stdin,
    stdout,
    stderr,
    limit,
    *,
    shell,
    cwd=None,
    env=None,
    start_new_session=False,
    preexec_fn=None,
    **launch,
):
    launch, fds, extra = _launch_defaults(**launch)
    if _call_async is None:
        raise RuntimeError(OFF)
    if limit <= 0:
        raise ValueError("Limit cannot be <= 0")
    options = _options(
        args, cwd, env, stdin, shell, start_new_session, preexec_fn, launch
    )
    options.update(extra)
    _hand_over(options, fds)
    started = await _host_async(SHELL, options=options)
    return _AsyncProcess(started, stdin, stdout, stderr, limit)


async def create_exec(
    program, *args, stdin=None, stdout=None, stderr=None, limit=2**16, **kwargs
):
    return await _create_async(
        (program, *args), stdin, stdout, stderr, limit, shell=False, **kwargs
    )


async def create_shell(
    cmd, stdin=None, stdout=None, stderr=None, limit=2**16, **kwargs
):
    return await _create_async(cmd, stdin, stdout, stderr, limit, shell=True, **kwargs)


def _task_id(value):
    """Refuse anything but one exact shell task ID."""
    if type(value) is not str or not value.strip():
        raise ValueError("Use the exact shell task ID from the session context.")
    return value


def _duration(seconds):
    if seconds is not None and (not math.isfinite(seconds) or seconds < 0):
        raise ValueError("Wait must be nonnegative and finite, or None")


class ShellTask:
    """A session-owned command. Waiting never stops it.

    `stdout` and `stderr` are the whole text so far, also while the command runs.
    A text over 16 MB keeps its start and its end, and says how much it leaves out.
    `print(r)` shows the whole output, the errors if there are any, and how a command
    failed. Filter or slice the streams in Python: `r.stdout[8000:16000]`.
    """

    def __init__(self, task, process=None, check=False):
        self._task = task
        self._process = process
        self._check = check
        self._result = None

    async def _finish(self):
        if self._process is None or self._result is not None:
            return
        await self._task.collect_async()
        out, err = self._process.communicate()
        self._result = subprocess.CompletedProcess(
            self._process.args,
            self.returncode,  # pyright: ignore[reportArgumentType]  Set by collect_async().
            out,
            err,
        )
        self._process = None

    def __getattr__(self, name):
        raise AttributeError(
            f"A shell task has no {name!r}. Its output is the text in stdout and "
            "stderr, also while it runs."
        )

    @property
    def pid(self):
        return self._task.pid

    @property
    def returncode(self):
        snapshot = self._task.snapshot
        if self._task.is_live(snapshot):
            return None
        return snapshot.get("exit") if isinstance(snapshot.get("exit"), int) else -9

    @property
    def stdout(self):
        if self._result is not None:
            return self._result.stdout
        return self._task.text("stdout")

    @property
    def stderr(self):
        if self._result is not None:
            return self._result.stderr
        return self._task.text("stderr")

    async def wait(self, timeout=None):
        await shell.wait([self], timeout=timeout)
        return self

    async def snapshot(self):
        """Return the state now, without its output and without waiting for exit."""
        row = await _host_async(OPERATION, **self._task.operation("snapshot"))
        snapshot = row["snapshot"]
        self._task.snapshot = snapshot
        if self._task.update(snapshot):
            await self._finish()
        return {
            key: snapshot.get(key)
            for key in (
                "status",
                "pid",
                "exit",
                "waiting_for_input",
                "note",
                "timed_out",
                "timeout_ms",
            )
            if key in snapshot
        }

    async def send(self, text, *, eof=False):
        await self._task.send_async(text, eof)

    async def cancel(self):
        return await _host_async(OPERATION, **self._task.operation("cancel"))

    def facts(self):
        """The state that one printed line shows."""
        snapshot = self._task.snapshot
        return {
            "status": snapshot.get("status"),
            "pid": self.pid,
            "exit": self.returncode,
            "duration_ms": snapshot.get("duration_ms") or snapshot.get("uptime_ms"),
            "timed_out": snapshot.get("timed_out"),
            "note": snapshot.get("note"),
        }

    def __repr__(self):
        # In a list or a dict, a task is its state and the start of its output.
        return session_display.shell(self._shown())

    def __str__(self):
        return session_display.shell_print(self._shown())

    def _shown(self):
        return {**self.facts(), "stdout": self.stdout, "stderr": self.stderr}


class Waited(tuple):
    """(done, pending) that prints as one line per task, never their output."""

    __slots__ = ()

    def __repr__(self):
        return session_display.shell_wait(
            [task.facts() for task in self[0]], [task.facts() for task in self[1]]
        )

    __str__ = __repr__


class Shell:
    async def __call__(
        self,
        command,
        *,
        wait=DEFAULT_WAIT,
        tty=False,
        cwd=None,
        env=None,
        stdin=None,
        stdin_open=False,
        timeout=None,
        args=None,
    ):
        """Start a command and return its task after at most wait seconds."""
        _duration(wait)
        options = {"command": command}
        if stdin is not None:
            stdin = _stdin(stdin)
        if cwd is not None:
            cwd = os.fsdecode(cwd)
        for key, value in dict(
            cwd=cwd, env=env, stdin=stdin, timeout=timeout, args=args
        ).items():
            if value is not None:
                options[key] = value
        if tty:
            options["is_tty"] = True
        if stdin_open:
            options["is_stdin_open"] = True
        started = await _host_async(SHELL, options=options)
        job = ShellTask(_ShellTask(started, None, None))
        if wait != 0:
            await job.wait(wait)
        return job

    __wrapped__ = __call__
    __doc__ = __call__.__doc__

    async def wait(self, tasks, timeout=None, *, mode="first"):
        """Return (done, pending) in input order. Mode is first or all."""
        _duration(timeout)
        tasks = list(tasks)
        if mode not in ("first", "all") or not 1 <= len(tasks) <= 64:
            raise ValueError("Use first or all with 1 to 64 shell tasks")
        if not all(isinstance(t, ShellTask) for t in tasks):
            raise TypeError("Expected shell tasks")
        deadline = None if timeout is None else time.monotonic() + timeout
        remaining = timeout
        pending = [t for t in tasks if t.returncode is None]
        while pending and (mode == "all" or len(pending) == len(tasks)):
            step = WAIT_STEP if remaining is None else min(remaining, WAIT_STEP)
            reply = await _host_async(
                WAIT,
                handles=[t._task.handle for t in pending],
                timeout=step,
                steerable=True,
            )
            for i, row in zip(reply["done"], reply["finished"], strict=True):
                pending[i]._task.update(row["snapshot"])
            pending = [t for t in pending if t.returncode is None]
            if reply.get("steered"):
                break
            if deadline is not None:
                if not reply["done"] and step == remaining:
                    break
                remaining = deadline - time.monotonic()
                if remaining <= 0:
                    break
        done = [t for t in tasks if t.returncode is not None]
        for task in done:
            await task._finish()
        for task in done:
            if task._check and task._result is not None:
                task._result.check_returncode()
        return Waited((done, pending))

    async def list(self, *, summary=False, status=None, limit=None, offset=None):
        """List task IDs or, with summary=True, dicts with id, status, started_at and exit.

        The host filters by status ("running" or "finished"), skips offset tasks
        (a nonnegative integer), then applies limit (a positive integer).
        """
        options = {}
        if summary is not False:
            options["summary"] = summary
        if status is not None:
            options["status"] = status
        if limit is not None:
            options["limit"] = limit
        if offset is not None:
            options["offset"] = offset
        rows = await _host_async(OPERATION, operation="list", options=options)
        expected = dict if summary is True else str
        if type(rows) is not list or not all(type(row) is expected for row in rows):
            kind = "summary objects" if summary is True else "exact task IDs"
            raise ValueError(f"The shell service must list {kind}.")
        return rows

    async def get(self, id):
        """Return the task for an ID without waiting for it."""
        started = await _host_async(
            OPERATION, operation="get", options={"id": _task_id(id)}
        )
        if type(started) is not dict or "id" not in started:
            raise ValueError("The shell service returned no task for that ID.")
        return ShellTask(_ShellTask(started, None, None))

    async def remove(self, id):
        """Remove a stopped task and its log. True means it is gone."""
        removed = await _host_async(
            OPERATION, operation="remove", options={"id": _task_id(id)}
        )
        if type(removed) is not bool:
            raise ValueError("The shell service must answer a boolean for remove.")
        return removed


shell = Shell()


def run(
    *popenargs,
    input=None,
    capture_output=False,
    timeout=_DEFAULT,
    check=False,
    **kwargs,
):
    """Yield on steering or after ten seconds. Explicit timeouts use Python semantics."""
    if timeout is not _DEFAULT:
        return _native_run(
            *popenargs,
            input=input,
            capture_output=capture_output,
            timeout=timeout,
            check=check,
            **kwargs,
        )
    if input is not None:
        if kwargs.get("stdin") is not None:
            raise ValueError("stdin and input cannot both be used")
        kwargs["stdin"] = subprocess.PIPE
    if capture_output:
        if kwargs.get("stdout") is not None or kwargs.get("stderr") is not None:
            raise ValueError("stdout and stderr cannot be used with capture_output")
        kwargs.update(stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    p = ShellPopen(*popenargs, **kwargs)
    try:
        p._feed(input)
        if p.returncode is None:
            reply = _host(WAIT, steerable=True, **p._task.wait_args(DEFAULT_WAIT))
            if not p._task.waited(reply):
                return ShellTask(p._task, p, check)
            p._collect()
        stdout, stderr = p.communicate()
    except BaseException:
        p.kill()
        raise
    result = subprocess.CompletedProcess(
        p.args,
        p.returncode,  # pyright: ignore[reportArgumentType]  communicate() set it.
        stdout,
        stderr,
    )
    if check:
        result.check_returncode()
    return result
