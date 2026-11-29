"""Owned local Vis subprocess, with the same session API and no HTTP listener.

Pass an executable, or keep the default `vis-agent`. The default runs the engine of
this SDK's release (see `ensure_installed`). There is no gateway discovery or
user-server shutdown. Each engine gets a temporary database and stderr log, and
closing discards them.
Supports Linux and macOS. Threads can share an instance: its requests take turns on
the one stdio pipe.
"""

from __future__ import annotations

import base64
import io
import json
import os
import select
import signal
import subprocess
import tempfile
import threading
import time
import weakref
from collections.abc import Callable, Mapping, Sequence
from email.message import Message
from pathlib import Path
from typing import BinaryIO, Self, TypedDict, Unpack, cast
from urllib.parse import urlencode

from ._client import (
    _PROTOCOL,
    EngineClient,
    JobEvents,
    ProtocolError,
    Session,
    SessionOptions,
    TransportError,
    VisTimeout,
    _duration,
    _gateway_error,
    _PollingEvents,
    _SessionPollingEvents,
    _SessionStreamOptions,
    _StreamOptions,
)
from ._install import _COMMAND, InstallError, ensure_installed
from ._routes import Query
from ._types import JSONValue, VoiceJob

# Errors quote at most this much of the engine's stderr, starting at a line.
_STDERR_TAIL = 4096


class _Reply(io.BytesIO):
    def __init__(
        self, status: int, content: bytes, headers: Mapping[str, JSONValue]
    ) -> None:
        super().__init__(content)
        self.status = status
        self.headers = Message()
        for name, value in headers.items():
            self.headers[name] = str(value)


def _request_frame(
    method: str,
    route: str,
    *,
    query: Query | None = None,
    body: object = None,
    content: bytes | BinaryIO | None = None,
    headers: Mapping[str, str] | None = None,
) -> dict[str, object]:
    """Build one SDK request frame for the stdio and extension host transports."""
    frame = {
        "method": method,
        "route": route,
        "query": urlencode(query) if query else None,
    }
    if headers:
        frame["headers"] = headers
    if body is not None:
        frame["body"] = body
    if content is not None:
        frame["content"] = base64.b64encode(cast(bytes, content)).decode("ascii")
    return frame


class _ReplyEnvelope(TypedDict):
    status: int
    headers: dict[str, JSONValue]
    content: str


def _envelope(response: object, what: str) -> tuple[int, bytes, dict[str, JSONValue]]:
    """Check one reply envelope and return its status, decoded content and headers."""
    response = cast(_ReplyEnvelope, response)
    try:
        status = response["status"]
        headers = response.get("headers") or {}
        decoded = base64.b64decode(response["content"], validate=True)
    except (ValueError, TypeError, KeyError, AttributeError):
        raise ProtocolError(f"malformed {what}") from None
    if type(status) is not int or not isinstance(headers, dict):
        raise ProtocolError(f"malformed {what}")
    return status, decoded, headers


def _stop(process: subprocess.Popen[bytes]) -> None:
    """Close the pipes of `process` and stop its group: wait, then SIGTERM, then SIGKILL."""
    if process.stdin:
        process.stdin.close()

    def signal_process(sig: signal.Signals) -> None:
        # The child owns a new session. Prefer its group so subprocesses
        # are stopped too; a denied group signal need not deny its PID.
        if process.poll() is not None:
            return
        try:
            os.killpg(process.pid, sig)
        except (PermissionError, ProcessLookupError):
            # Popen checks for exit before signaling this owned child.
            # Other failures propagate: cleanup must remain retryable.
            process.send_signal(sig)

    try:
        process.wait(timeout=2)
    except subprocess.TimeoutExpired:
        signal_process(signal.SIGTERM)
        try:
            process.wait(timeout=2)
        except subprocess.TimeoutExpired:
            signal_process(signal.SIGKILL)
            process.wait()
    if process.stdout:
        process.stdout.close()


def _reap(
    process: subprocess.Popen[bytes], home: tempfile.TemporaryDirectory[str]
) -> None:
    """Stop an engine that nobody closed, then remove its temporary directory.

    The engine stops first: a live engine can write its database again after the
    directory is removed.
    """
    _stop(process)
    home.cleanup()


def _reply(status: int, decoded: bytes, headers: Mapping[str, JSONValue]) -> _Reply:
    """Raise the gateway error of a refused reply, or wrap a successful one."""
    if status >= 400:
        raise _gateway_error(status, decoded[:65536])
    return _Reply(status, decoded, headers)


class StdioEngineClient(EngineClient):
    """Own a private Vis process over standard input and output, without an HTTP server.

    `Agent()` without a client creates one of these. Use this class yourself when
    you need to choose an executable, share one local process between agents, or
    call the session API directly. Its sessions are temporary. To keep sessions and
    start the engine one time for many programs, use
    `blockether.vis.engine.HttpLocalEngineClient`.

    With the default `vis-agent`, `connect` uses the installed command when it runs
    this SDK's release. Otherwise it downloads that release once into
    `$VIS_HOME/sdk` and checks it against the release checksums. Set
    `VIS_NO_AUTO_INSTALL=1` to turn off the download. This class never discovers
    a gateway. Supported platforms are Linux and macOS.

    Args:
        executable: Executable path/name or nonempty argument sequence. The SDK
            appends `stdio`. It does not parse shell commands.
        root: Existing local working directory, resolved at construction.
        timeout: Positive finite timeout in seconds for each transport operation.
        startup_timeout: Positive finite deadline in seconds for initial boot and,
            when it is longer than `timeout`, for each session creation.

    Construction is lazy. `connect` or context entry starts the subprocess, and repeated
    connection calls reuse it. `close` stops only this owned process and discards its
    temporary session database. It does not revert project edits or stop any separately
    running Vis server. Explicitly injected agents borrow this client. Close those agents
    before you leave the client's context. If you do not close the client, the process
    stops and the temporary database is removed when Python collects the client or exits.
    Do not rely on this: an unclosed client keeps its process until then.

    The first session of a new engine copy can take more than a minute, for example
    after the first download or an SDK update. The engine then prepares the installed
    Python extensions for its embedded Python: it installs their dependencies and
    compiles them. A project with its own extensions can need this once too. So
    `sessions.create` waits up to `startup_timeout`.

    ```python
    from blockether.vis.engine import Agent, StdioEngineClient

    with StdioEngineClient(executable="vis-agent", root=".") as client:
        with Agent(project=".", client=client) as agent:
            result = agent.run("Summarize this project without changing files.")
            print(result["status"])
    ```

    A pipe timeout stops the process: a late reply must never be mistaken for the
    next request's answer. This differs from a `blockether.vis.engine.Turn.wait`
    deadline, which does not itself request cancellation. Startup, protocol and
    transport failures propagate as the corresponding engine exception. When the
    engine exited by itself or wrote to stderr, the message ends with that exit
    status and the last 4 KiB of its stderr.
    """

    def __init__(
        self,
        *,
        executable: str | os.PathLike[str] | Sequence[str] = "vis-agent",
        root: str | os.PathLike[str] = ".",
        timeout: float = 30,
        startup_timeout: float = 120,
    ) -> None:
        super().__init__(timeout=timeout)
        if os.name != "posix":
            raise ValueError("local engines currently support Linux and macOS")
        self._command = (
            [str(executable)]
            if isinstance(executable, (str, os.PathLike))
            else list(executable)
        )
        if not self._command or not all(
            isinstance(arg, str) and arg for arg in self._command
        ):
            raise ValueError("executable must be a nonempty argv sequence")
        self._root = self._session_options(os.fspath(root))["root"]
        self._startup_timeout = _duration(startup_timeout)
        self._process = None
        self._home = None
        self._buffer = b""
        self._exit_status = None
        self._stderr_tail = ""
        self._cleanup_complete = False
        self._reaper = None
        # The stdio frames carry no request ids, so only one exchange can be in flight.
        self._exchange = threading.RLock()

    def _session_options(self, project: str | os.PathLike[str] = ".") -> SessionOptions:
        """Resolve an existing local directory before the caller changes directory."""
        path = Path(project).resolve(strict=True)
        if not path.is_dir():
            raise NotADirectoryError(str(path))
        return {"root": str(path)}

    def _ensure_client_lease(self, *, pid: int | None = None) -> str:
        # Stdio shares the application host; its PID keeps idle callbacks alive.
        return super()._ensure_client_lease(pid=os.getpid() if pid is None else pid)

    def _read_line(self, deadline: float) -> JSONValue:
        # connect() starts the engine with piped stdio before any read.
        assert self._process is not None and self._process.stdout is not None
        while b"\n" not in self._buffer:
            remaining = deadline - time.monotonic()
            if (
                remaining <= 0
                or not select.select([self._process.stdout], [], [], remaining)[0]
            ):
                raise VisTimeout("local engine response timed out")
            chunk = os.read(self._process.stdout.fileno(), 65536)
            if not chunk:
                # Stdout closes as the engine exits; let the exit land so the
                # error can report the status the engine chose.
                try:
                    self._process.wait(timeout=1)
                except subprocess.TimeoutExpired:
                    pass
                raise TransportError("local engine closed its output")
            self._buffer += chunk
            if len(self._buffer) > 67108864:
                raise ProtocolError("local engine frame exceeds 64 MiB")
        line, self._buffer = self._buffer.split(b"\n", 1)
        try:
            return json.loads(line)
        except (ValueError, UnicodeError):
            raise ProtocolError("malformed local engine response") from None

    def connect(self) -> Self:
        """Start the owned process once and validate its protocol handshake.

        Return this client for chaining. A closed client cannot be restarted. After a
        failure or close, create a new one. A startup failure cleans up the process and
        temporary database before the error propagates.
        """
        with self._exchange:
            return self._connect()

    def _connect(self) -> Self:
        if self._closed:
            raise TransportError("client is closed")
        if self._process is not None:
            return self
        if self._command == [_COMMAND]:
            try:
                self._command = [ensure_installed()]
            except InstallError as error:
                self.close()
                raise TransportError(f"could not start local engine: {error}") from None
        self._home = tempfile.TemporaryDirectory(prefix="vis-sdk-")
        env = {
            **os.environ,
            "VIS_DB_PATH": str(Path(self._home.name) / "sessions.sqlite"),
        }
        try:
            # A file, not a pipe: nobody drains a pipe, and a full one would block
            # the engine. Failures quote its end before the directory is removed.
            with open(Path(self._home.name) / "stderr.log", "wb") as stderr:
                self._process = subprocess.Popen(
                    [*self._command, "stdio"],
                    cwd=self._root,
                    env=env,
                    stdin=subprocess.PIPE,
                    stdout=subprocess.PIPE,
                    stderr=stderr,
                    start_new_session=True,
                )
            # Registered after the directory, so at exit it runs first.
            self._reaper = weakref.finalize(self, _reap, self._process, self._home)
            assert self._process.stdin is not None  # Popen got stdin=PIPE.
            os.set_blocking(self._process.stdin.fileno(), False)
            hello = self._read_line(time.monotonic() + self._startup_timeout)
            if (
                not isinstance(hello, dict)
                or type(hello.get("protocol")) is not int
                or hello["protocol"] != _PROTOCOL
            ):
                raise ProtocolError("incompatible local engine protocol")
            return self
        except BaseException as error:
            self.close()
            if isinstance(error, OSError):
                raise TransportError(f"could not start local engine: {error}") from None
            if isinstance(error, TransportError):
                raise self._explained(error) from None
            raise

    def _open(
        self,
        method: str,
        route: str,
        *,
        query: Query | None = None,
        body: object = None,
        content: bytes | BinaryIO | None = None,
        timeout: float | None = None,
    ) -> _Reply:
        self.connect()
        assert self._process is not None and self._process.stdin is not None
        deadline = time.monotonic() + _duration(
            self.timeout if timeout is None else timeout
        )
        request = _request_frame(
            method,
            route,
            query=query,
            body=body,
            content=content,
            headers=None if self._lease is None else {"x-vis-client-id": self._lease},
        )
        data = (json.dumps(request, allow_nan=False) + "\n").encode()
        if len(data) > 67108864:
            raise ValueError("local request exceeds 64 MiB")
        if not self._exchange.acquire(timeout=max(0.0, deadline - time.monotonic())):
            raise VisTimeout("local engine request timed out")
        try:
            return self._exchange_frame(data, deadline)
        finally:
            self._exchange.release()

    def _exchange_frame(self, data: bytes, deadline: float) -> _Reply:
        """Write one request frame and read its reply. The caller holds `_exchange`."""
        if self._process is None or self._process.stdin is None:
            raise TransportError("client is closed")
        try:
            offset = 0
            while offset < len(data):
                remaining = deadline - time.monotonic()
                if (
                    remaining <= 0
                    or not select.select([], [self._process.stdin], [], remaining)[1]
                ):
                    raise VisTimeout("local engine request timed out")
                offset += os.write(self._process.stdin.fileno(), data[offset:])
            status, decoded, headers = _envelope(
                self._read_line(deadline), "local response envelope"
            )
        except (TransportError, ProtocolError) as error:
            self.close()
            raise self._explained(error) from None
        except (OSError, ValueError, TypeError, KeyError):
            self.close()
            # A write to an engine that already died lands here as a broken pipe.
            raise self._explained(
                ProtocolError("malformed local engine exchange; process was closed")
            ) from None
        return _reply(status, decoded, headers)

    def _session_create_timeout(self, timeout: float | None) -> float | None:
        """Wait for the first session up to the startup deadline of the client."""
        return max(self.timeout, self._startup_timeout) if timeout is None else timeout

    def _session(self, session_id: str) -> _LocalSession:
        return _LocalSession(self, session_id)

    def _job_events(
        self,
        route: str,
        job_id: str,
        event_name: str,
        snapshot: Callable[[], VoiceJob] | None,
        **options: Unpack[_StreamOptions],
    ) -> JobEvents:
        return _LocalJobEvents(self, route, job_id, event_name, snapshot, **options)

    def close(self) -> None:
        """Stop this process, close its streams and remove its temporary database.

        Repeated calls are safe, including retrying cleanup after a signal fails.
        A failed close still prevents new requests. Unfinished local work cannot
        continue after the process stops. File edits and separately running
        gateways are untouched.
        """
        if self._cleanup_complete:
            return
        self._closed = True
        self._clear_client_extensions()
        for stream in tuple(self._streams):
            stream.close()
        process = self._process
        if process is not None:
            # Before stdin closes: only an exit the engine chose explains a failure.
            self._exit_status = process.poll()
            _stop(process)
        if self._home is not None:
            self._stderr_tail = self._stderr_end(self._home.name)
            self._home.cleanup()
        if self._reaper is not None:
            self._reaper.detach()
        self._cleanup_complete = True

    def _stderr_end(self, home: str) -> str:
        """Return the end of the engine's stderr log in `home`, from a line start."""
        try:
            with open(Path(home) / "stderr.log", "rb") as stream:
                size = stream.seek(0, os.SEEK_END)
                stream.seek(max(0, size - _STDERR_TAIL))
                end = stream.read()
        except OSError:
            return ""
        if size > _STDERR_TAIL:
            _, newline, rest = end.partition(b"\n")
            end = rest if newline else end
        return end.decode("utf-8", "replace").strip()

    def _explained(self, error: TransportError) -> TransportError:
        """Return `error` with the engine's own exit status and stderr end."""
        message = str(error)
        status = self._exit_status
        if status is not None:
            message += (
                f"; the engine exited with status {status}"
                if status >= 0
                else f"; the engine was stopped by signal {-status}"
            )
        if self._stderr_tail:
            message += "\nEngine stderr:\n" + self._stderr_tail
        return error if message == str(error) else type(error)(message)


class _LocalSession(Session):
    """A session of a local engine. It reads events by polling."""

    __slots__ = ()

    def events(self, **options: Unpack[_SessionStreamOptions]) -> _SessionPollingEvents:
        """Return a polling stream of the events of this session."""
        return _SessionPollingEvents(self, **options)


class _LocalJobEvents(_PollingEvents, JobEvents):
    """A polling stream of the events of one local job."""

    def __init__(
        self,
        client: EngineClient,
        route: str,
        job_id: str,
        event_name: str,
        snapshot: Callable[[], VoiceJob] | None,
        **options: Unpack[_StreamOptions],
    ) -> None:
        super().__init__(
            client, route, job_id, event_name, snapshot=snapshot, **options
        )

    def _page(self) -> list[tuple[str, VoiceJob]]:
        snapshot = self._snapshot
        assert snapshot is not None  # Local job streams always supply a reader.
        return [(self._event_name, snapshot())]
