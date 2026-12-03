"""Owned local Vis subprocess, with the same session API and no HTTP listener.

Pass an executable, or keep the default `vis-agent`. The default runs the engine of
this SDK's release (see `ensure_installed`). There is no gateway discovery or
user-server shutdown. Each engine gets a temporary database and stderr log, and
closing discards them.
Supports Linux and macOS. Threads can share an instance: its requests take turns on
the one stdio pipe.
"""

from __future__ import annotations

import asyncio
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
from collections import deque
from collections.abc import Mapping, Sequence
from email.message import Message
from itertools import count
from pathlib import Path
from typing import BinaryIO, Self, TypedDict, cast
from urllib.parse import urlencode

from blockether.vis._backend._install import _COMMAND, ensure_installed
from blockether.vis._backend._route_methods import Query
from blockether.vis._backend._transport import (
    _PROTOCOL,
    SessionOptions,
    _duration,
    _gateway_error,
)
from blockether.vis._wire import JSONValue, compact_json_bytes
from blockether.vis.errors import (
    InstallError,
    ProtocolError,
    TransportError,
    VisTimeout,
)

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


def _frame_bytes(frame: Mapping[str, object]) -> bytes:
    data = (json.dumps(frame, allow_nan=False) + "\n").encode()
    if len(data) > 67108864:
        raise ValueError("local request exceeds 64 MiB")
    return data


class _AsyncPipe:
    """Exchange tagged frames on the owner event loop."""

    def __init__(self, process: subprocess.Popen[bytes]) -> None:
        assert process.stdout is not None and process.stdin is not None
        self._loop = asyncio.get_running_loop()
        self._read_fd = process.stdout.fileno()
        self._write_fd = process.stdin.fileno()
        self._ids = count(1)
        self._pending: dict[int, asyncio.Future[JSONValue]] = {}
        self._buffer = bytearray()
        self._writes: deque[memoryview] = deque()
        self._failure: TransportError | None = None
        os.set_blocking(self._read_fd, False)
        self._loop.add_reader(self._read_fd, self._read)

    async def exchange(self, request: dict[str, object], timeout: float) -> _Reply:
        if self._failure is not None:
            raise self._failure
        ident = next(self._ids)
        data = _frame_bytes({**request, "id": ident})
        promise = self._loop.create_future()
        self._pending[ident] = promise
        self._send(data)
        try:
            async with asyncio.timeout(timeout):
                response = await promise
        except (asyncio.CancelledError, TimeoutError) as error:
            if self._pending.pop(ident, None) is not None and self._failure is None:
                self._send(_frame_bytes({"cancel": ident}))
            if isinstance(error, TimeoutError):
                raise VisTimeout("local engine response timed out") from None
            raise
        status, decoded, headers = _envelope(response, "local response envelope")
        return _reply(status, decoded, headers)

    def _send(self, data: bytes) -> None:
        if not self._writes:
            self._loop.add_writer(self._write_fd, self._write)
        self._writes.append(memoryview(data))

    def _write(self) -> None:
        try:
            while self._writes:
                data = self._writes[0]
                sent = os.write(self._write_fd, data)
                if sent != len(data):
                    self._writes[0] = data[sent:]
                    return
                self._writes.popleft()
        except BlockingIOError:
            return
        except OSError:
            self.close(TransportError("could not write to local engine"))
        else:
            self._loop.remove_writer(self._write_fd)

    def _read(self) -> None:
        try:
            chunk = os.read(self._read_fd, 65536)
        except BlockingIOError:
            return
        except OSError:
            self.close(TransportError("could not read from local engine"))
            return
        if not chunk:
            self.close(TransportError("local engine closed its output"))
            return
        self._buffer.extend(chunk)
        while (end := self._buffer.find(b"\n")) >= 0 and end <= 67108864:
            line = self._buffer[:end]
            del self._buffer[: end + 1]
            try:
                response = json.loads(line)
                if (
                    not isinstance(response, dict)
                    or type(response.get("id")) is not int
                ):
                    raise ValueError("expected a response ID")
            except (ValueError, UnicodeError):
                self.close(ProtocolError("malformed local engine response"))
                return
            promise = self._pending.pop(response["id"], None)
            if promise is not None and not promise.done():
                promise.set_result(response)
        if len(self._buffer) > 67108864:
            self.close(ProtocolError("local engine frame exceeds 64 MiB"))

    def close(self, error: TransportError | None = None) -> None:
        if self._failure is not None:
            return
        self._failure = error or TransportError("client is closed")
        self._loop.remove_reader(self._read_fd)
        self._loop.remove_writer(self._write_fd)
        self._writes.clear()
        self._buffer.clear()
        pending, self._pending = self._pending, {}
        for promise in pending.values():
            if not promise.done():
                promise.set_exception(self._failure)


class _StdioProcess:
    """Own the process, serial frame exchange, and temporary files."""

    def __init__(
        self,
        *,
        executable: str | os.PathLike[str] | Sequence[str] = "vis-agent",
        root: str | os.PathLike[str] = ".",
        timeout: float = 30,
        startup_timeout: float = 120,
    ) -> None:
        self.timeout = _duration(timeout)
        self._lease: str | None = None
        self._closed = False
        self._streams = set()
        self._client_extensions = {}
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
        self._multiplex = False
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
            self._multiplex = hello.get("multiplex") is True
            return self
        except BaseException as error:
            self.close()
            if isinstance(error, TransportError):
                raise self._explained(error) from None
            if isinstance(error, OSError):
                raise TransportError(f"could not start local engine: {error}") from None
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
        compact: bool = False,
    ) -> _Reply:
        self.connect()
        assert self._process is not None and self._process.stdin is not None
        deadline = time.monotonic() + _duration(
            self.timeout if timeout is None else timeout
        )
        data = _frame_bytes(
            self._frame(method, route, query, body, content, compact=compact)
        )
        if not self._exchange.acquire(timeout=max(0.0, deadline - time.monotonic())):
            raise VisTimeout("local engine request timed out")
        try:
            return self._exchange_frame(data, deadline)
        finally:
            self._exchange.release()

    def _frame(
        self,
        method: str,
        route: str,
        query: Query | None,
        body: object,
        content: bytes | BinaryIO | None,
        *,
        compact: bool = False,
    ) -> dict[str, object]:
        encoded = compact and isinstance(body, bytes)
        request = _request_frame(
            method,
            route,
            query=query,
            body=json.loads(body) if encoded else body,
            content=content,
            headers=None if self._lease is None else {"x-vis-client-id": self._lease},
        )
        if method == "POST" and route == "/v1/events" and "body" in request:
            request["body_json"] = json.dumps(request.pop("body"), allow_nan=False)
        elif compact and "body" in request:
            # Older engines use the parsed body. New engines count the request text.
            data = body if isinstance(body, bytes) else compact_json_bytes(body)
            request["body_json"] = data.decode("utf-8")
        return request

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

    def _clear_client_extensions(self) -> None:
        for callbacks in self._client_extensions.values():
            callbacks.clear()
        self._client_extensions.clear()
