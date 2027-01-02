"""Route transport for an explicitly supplied, trusted Native session."""

from __future__ import annotations

import asyncio
import base64
import json
from contextlib import contextmanager, suppress
from enum import StrEnum
from itertools import count
from pathlib import PurePosixPath
from threading import Event
from typing import TYPE_CHECKING, NotRequired, Self, TypedDict, TypeVar, Unpack

from blockether.vis import errors
from blockether.vis._backend._native_auth import Denied, Session
from blockether.vis._backend._operator import OperatorSession
from blockether.vis._backend._routes import RouteBackend, RouteRequest
from blockether.vis._backend._transport import CallOptions, Response, _duration
from blockether.vis._backend.gateway import _Frames, check_status, resolve
from blockether.vis._wire import compact_json_bytes, to_wire

if TYPE_CHECKING:
    from collections.abc import AsyncGenerator, Callable, Generator, Iterator
    from os import PathLike

    from blockether.vis._backend._callbacks import ClientExtensions
    from blockether.vis._backend._streams import _Replay
    from blockether.vis._backend._transport import (
        PathParams,
        QueryParams,
        SessionOptions,
    )


class _Operation(StrEnum):
    REQUEST = "request"
    OPEN = "stream.open"
    NEXT = "stream.next"
    CLOSE = "stream.close"


class _Request(TypedDict):
    method: str
    target: str
    timeout_ms: int
    media_type: str | None
    content: str
    stream: NotRequired[int]


class _Stream(TypedDict):
    stream: int
    timeout_ms: int


_HEADERS = frozenset({"content-type", "content-disposition", "content-length", "etag"})
_END = object()
_T = TypeVar("_T")


@contextmanager
def _host_errors() -> Iterator[None]:
    # The Host is trusted with credentials. Do not copy its exception text or
    # response errors across the boundary, even when it fails unexpectedly.
    try:
        yield
    except Denied:
        raise errors.PermissionDenied("native session denied") from None
    except TimeoutError:
        raise errors.VisTimeout("native gateway request timed out") from None
    except OSError:
        raise errors.TransportError("native gateway request failed") from None
    except Exception:
        raise errors.ProtocolError("native gateway host failed") from None


async def finish_worker(
    work: Callable[[], _T],
    *,
    abandon: Callable[[_T], None] | None = None,
    stop: Event | None = None,
) -> _T:
    """Settle a bounded native call before disposing its result after cancellation."""
    task = asyncio.create_task(asyncio.to_thread(work))
    try:
        return await asyncio.shield(task)
    except asyncio.CancelledError:
        if stop is not None:
            stop.set()
        while not task.done():
            try:
                await asyncio.shield(task)
            except asyncio.CancelledError:
                continue
            except Exception:
                break
        if not task.cancelled() and task.exception() is None and abandon is not None:
            with suppress(errors.VisError):
                await finish_worker(lambda: abandon(task.result()))
        raise


def _response(raw: bytes) -> Response:
    try:
        body = json.loads(raw)
        status, content, headers = body["status"], body["content"], body["headers"]
        if (
            type(status) is not int
            or not 200 <= status <= 599
            or type(content) is not str
            or type(headers) is not dict
            or any(type(k) is not str or type(v) is not str for k, v in headers.items())
        ):
            raise ValueError
        data = base64.b64decode(content, validate=True)
    except (ValueError, KeyError, TypeError, RecursionError):
        raise errors.ProtocolError("invalid native gateway response") from None
    check_status(status, b"")
    return Response(status, data, {k: v for k, v in headers.items() if k in _HEADERS})


class NativeBackend(RouteBackend):
    """One fixed session generation; no HTTP pool, lease, or response cache."""

    _reconnect_streams = False

    def __init__(
        self,
        session: Session | OperatorSession,
        generation: object,
        timeout: float,
        name: str,
    ) -> None:
        self._session = session
        self._generation = generation
        self.timeout = timeout
        self.name = name
        self._closed = False
        self._handles = count(1)
        self._client_extensions: dict[str, ClientExtensions] = {}

    @classmethod
    def login(
        cls, session: Session | OperatorSession, timeout: float, name: str
    ) -> Self:
        timeout = _duration(timeout)
        with _host_errors():
            generation = session.login()
        return cls(session, generation, timeout, name)

    def renew(self) -> Self:
        with _host_errors():
            generation = self._session.renew(self._generation)
        self._closed = True
        return type(self)(self._session, generation, self.timeout, self.name)

    def connect(self) -> None:
        with _host_errors():
            self._session.check(self._generation)

    async def aconnect(self) -> None:
        await asyncio.to_thread(self.connect)

    def close(self) -> None:
        self._closed = True
        with _host_errors():
            self._session.logout(self._generation)

    async def aclose(self) -> None:
        await finish_worker(self.close)

    def clear_runtime_cache(self) -> None:
        """Native replies are never cached by the SDK."""

    def session_options(self, project: str | PathLike[str]) -> SessionOptions:
        path = PurePosixPath(project)
        if not path.is_absolute():
            raise ValueError("project must be an absolute path on the gateway")
        return {"root": str(path), "channel": "app"}

    def _milliseconds(self, timeout: float | None) -> int:
        return max(
            1, round(1000 * (self.timeout if timeout is None else _duration(timeout)))
        )

    def _prepare(
        self, method: str, route: str, options: CallOptions, *, stream: bool = False
    ) -> _Request:
        if route.startswith(("/v1/identity", "/v1/clients")) or route == "/v1/proxy":
            raise errors.NotSupported("this route is not available in a native session")
        if route.startswith(
            ("/v1/sessions/:sid/client-calls", "/v1/sessions/:sid/client-plugins")
        ):
            raise errors.NotSupported("client-owned extensions need a lease")
        body, content = options.get("body"), options.get("content")
        target, _ = resolve(
            method,
            route,
            options.get("path"),
            options.get("query"),
            body,
            content,
            stream=stream,
        )
        media = None
        if body is not None:
            media = "application/json"
            content = compact_json_bytes(to_wire(body))
        elif content is not None:
            media = "application/octet-stream"
        return _Request(
            method=method,
            target=target,
            timeout_ms=self._milliseconds(options.get("timeout")),
            media_type=media,
            content=base64.b64encode(content or b"").decode("ascii"),
        )

    def _dispatch_host(
        self, operation: _Operation, payload: _Request | _Stream
    ) -> bytes:
        document = compact_json_bytes(payload)
        with _host_errors():
            if isinstance(self._session, OperatorSession):
                raise Denied
            raw = self._session.dispatch(self._generation, operation, document)
        if type(raw) is not bytes:
            raise errors.ProtocolError("invalid native gateway response")
        return raw

    def request(
        self, method: str, route: str, **options: Unpack[CallOptions]
    ) -> Response:
        request = self._prepare(method, route, options)
        if isinstance(self._session, OperatorSession):
            with _host_errors():
                if (
                    method != "GET"
                    or request["target"] != "/v1/projects"
                    or request["content"]
                ):
                    raise Denied
                return self._session.projects(
                    self._generation, request["timeout_ms"] / 1000
                )
        return _response(self._dispatch_host(_Operation.REQUEST, request))

    async def arequest(
        self, method: str, route: str, **options: Unpack[CallOptions]
    ) -> Response:
        return await asyncio.to_thread(self.request, method, route, **options)

    def _stream_settings(self, op: str, route: RouteRequest) -> RouteRequest:
        if op == "Session.events":
            return RouteRequest(
                "GET",
                "/v1/events",
                {},
                {"sids": route.path_params["sid"], "replay": "full"},
                None,
            )
        return route

    def _replay_source(
        self, route: RouteRequest, replay: _Replay
    ) -> Generator[object, None, None]:
        return self._stream(*route, replay.timeout(), replay=replay)

    def _areplay_source(
        self, route: RouteRequest, replay: _Replay
    ) -> AsyncGenerator[object, None]:
        return self._astream(*route, replay.timeout(), replay=replay)

    def _stream(
        self,
        method: str,
        path: str,
        path_params: PathParams,
        query: QueryParams,
        body: object,
        timeout: float | None,
        *,
        replay: _Replay | None = None,
        stop: Event | None = None,
    ) -> Generator[object, None, None]:
        request = self._prepare(
            method,
            path,
            CallOptions(path=path_params, query=query, body=body, timeout=timeout),
            stream=True,
        )
        handle = next(self._handles)
        request["stream"] = handle
        try:
            if self._dispatch_host(_Operation.OPEN, request):
                raise errors.ProtocolError("invalid native stream open response")
            while replay is None or replay.running():
                # Heartbeats can keep a single next(source) alive indefinitely.
                if stop is not None and stop.is_set():
                    return
                read_timeout = timeout if replay is None else replay.timeout()
                if not (
                    chunk := self._dispatch_host(
                        _Operation.NEXT,
                        _Stream(
                            stream=handle, timeout_ms=self._milliseconds(read_timeout)
                        ),
                    )
                ):
                    return
                # Reject read-ahead: each event needs a fresh Authority check,
                # including when the same generation expires between reads.
                frames = _Frames().feed(chunk)
                if (frame := next(frames, None)) is not None:
                    if next(frames, None) is not None:
                        raise errors.ProtocolError("invalid native stream frame batch")
                    name, raw = frame
                    self.connect()
                    yield raw if replay is None else replay.frame(name, raw)
        finally:
            # Close by SDK-owned handle even if the opening reply was lost.
            with suppress(errors.VisError):
                self._dispatch_host(
                    _Operation.CLOSE,
                    _Stream(stream=handle, timeout_ms=self._milliseconds(timeout)),
                )

    async def _astream(
        self,
        method: str,
        path: str,
        path_params: PathParams,
        query: QueryParams,
        body: object,
        timeout: float | None,
        *,
        replay: _Replay | None = None,
    ) -> AsyncGenerator[object, None]:
        stop = Event()
        source = self._stream(
            method, path, path_params, query, body, timeout, replay=replay, stop=stop
        )
        try:
            while (
                frame := await finish_worker(lambda: next(source, _END), stop=stop)
            ) is not _END:
                await self.aconnect()
                yield frame
        finally:
            await finish_worker(source.close)
