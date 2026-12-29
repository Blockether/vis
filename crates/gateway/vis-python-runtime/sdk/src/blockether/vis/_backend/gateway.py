"""HTTP transport for the script SDK."""

from __future__ import annotations

import asyncio
import gzip
import ipaddress
import json
import re
import socket
import sys
import threading
import time
from _thread import LockType
from collections.abc import (
    AsyncGenerator,
    Callable,
    Generator,
    Iterator,
    Mapping,
)
from contextlib import aclosing, contextmanager, suppress
from os import PathLike
from pathlib import Path, PurePosixPath
from typing import TYPE_CHECKING, Self, TypedDict, Unpack, cast
from urllib.parse import urlencode, urlsplit

from blockether.vis import errors
from blockether.vis._backend._routes import RouteBackend, RouteRequest
from blockether.vis._backend._streams import (
    _AsyncStream,
    _Replay,
    _SyncStream,
)
from blockether.vis._backend._transport import (
    _LEASE_POLICY,
    _MIN_GATEWAY,
    _OPERATIONS,
    _PROTOCOL,
    Response,
    _duration,
    _field,
    _gateway_error,
    _segment,
)
from blockether.vis._binding import Binding
from blockether.vis._contracts import schema
from blockether.vis._wire import _LazyModule, compact_json_bytes, to_wire

if TYPE_CHECKING:
    import httpx
    from blockether.vis._backend import Args
    from blockether.vis._backend._transport import (
        CallOptions,
        RouteOperation,
        SessionOptions,
    )
    from blockether.vis._client import _LocalService
    from blockether.vis._entities.view import _Data, _EventRelay, _WatchGroup
    from blockether.vis._wire import JSONObject
else:
    httpx = _LazyModule("httpx")

_LEASE_TIMEOUT = _LEASE_POLICY["keepalive_timeout_ms"] / 1000
_MAX_FRAME = schema("gateway")["x-vis-sse-frame-max-bytes"]
_GZIP_MIN_BYTES = 1024


def resolve(
    method: str,
    route: str,
    path: Mapping[str, object] | None = None,
    query: Mapping[str, object] | None = None,
    body: object = None,
    content: bytes | None = None,
    *,
    stream: bool = False,
) -> tuple[str, RouteOperation]:
    """Check a route against the contract and resolve its path and query."""
    if (operation := _OPERATIONS.get((method, route))) is None:
        raise ValueError("not a canonical SDK operation")
    if operation["response"] == "websocket":
        raise ValueError("WebSocket media is not supported by this SDK")
    streams = operation["response"] == "sse" or any(
        "text/event-stream" in status.get("media", ())
        for status in operation.get("statuses", {}).values()
    )
    if (stream and not streams) or (not stream and operation["response"] == "sse"):
        raise ValueError("route does not support this response mode")
    if body is not None and operation["request"] != "json":
        raise ValueError("this operation does not accept a JSON body")
    if content is not None:
        if operation["request"] != "binary":
            raise ValueError("this operation does not accept a binary body")
        if not isinstance(content, bytes):
            raise ValueError("binary operations require bytes")
    path = {} if path is None else path
    parts = route.split("/")
    if set(path) != {part[1:] for part in parts if part.startswith(":")}:
        raise ValueError("path parameters do not match route")
    if query is not None and not isinstance(query, Mapping):
        raise TypeError("query must be a mapping")
    request = "/".join(
        _segment(path[part[1:]]) if part.startswith(":") else part for part in parts
    )
    encoded = (
        urlencode(
            {
                key: str(value).lower() if isinstance(value, bool) else value
                for key, value in query.items()
            }
        )
        if query
        else ""
    )
    return request + ("?" + encoded if encoded else ""), operation


def _resolve_options(
    method: str, route: str, options: CallOptions
) -> tuple[str, RouteOperation]:
    return resolve(
        method,
        route,
        options.get("path"),
        options.get("query"),
        options.get("body"),
        options.get("content"),
    )


def _is_remote(origin: str) -> bool:
    host = urlsplit(origin).hostname
    if host in (None, "localhost"):
        return False
    try:
        return not ipaddress.ip_address(host).is_loopback
    except ValueError:
        return True


def protocol(answer: object) -> frozenset[str]:
    """Check that both peers support one protocol version."""
    caps: JSONObject = answer if isinstance(answer, dict) else {}
    peer = caps.get("protocol")
    if not isinstance(peer, dict):
        raise errors.ProtocolError("malformed gateway handshake")
    version, minimum = peer.get("protocol"), peer.get("min_client")
    if (
        type(version) is not int
        or type(minimum) is not int
        or version < _MIN_GATEWAY
        or minimum > _PROTOCOL
    ):
        raise errors.ProtocolError("incompatible gateway protocol")
    return frozenset(
        name
        for name in ("session_create_client_extensions", "owner_turn_wait")
        if caps.get(name) is True
    )


def check_status(status: int, content: bytes, token: str | None = None) -> None:
    """Raise safe typed errors, without including free-form server text."""
    if not 200 <= status < 300:
        error = _gateway_error(status, content[:65536], token)
        if status == 501:
            raise errors.NotSupported(str(error)) from None
        if status == 403:
            denied = errors.PermissionDenied(str(error))
            denied.status, denied.code = error.status, error.code
            raise denied from None
        raise error from None


def origin(url: str) -> str:
    """Validate an origin before an authorization header can be sent to it."""
    parts = urlsplit(url)
    if (
        parts.scheme not in {"http", "https"}
        or not parts.hostname
        or parts.username is not None
        or parts.password is not None
        or parts.query
        or parts.fragment
        or parts.path not in {"", "/"}
    ):
        raise ValueError("provide an HTTP(S) origin without credentials, path or query")
    return url.rstrip("/")


@contextmanager
def exchange_errors() -> Iterator[None]:
    """Convert HTTP transport failures without leaking request credentials."""
    try:
        yield
    except httpx.TimeoutException:
        raise errors.VisTimeout("gateway request timed out") from None
    except (httpx.HTTPError, httpx.InvalidURL):
        raise errors.TransportError("gateway connection failed") from None


class _Frames:
    """Decode bounded SSE frames from arbitrary network chunk boundaries."""

    _break = re.compile(rb"[\r\n]")

    def __init__(self) -> None:
        self._line = bytearray()
        self._size = 0
        self._data: list[bytes] = []
        self._name: str | None = None
        self._cr = False

    def feed(self, chunk: bytes) -> Iterator[tuple[str | None, object]]:
        """Yield the name and JSON value of each complete SSE frame."""
        start = 0
        for match in self._break.finditer(chunk):
            end = match.start()
            if self._cr and end == start and chunk[end] == 10:
                self._cr = False
                start = end + 1
                continue
            self._append(chunk[start:end], newline=True)
            line = self._line
            self._line = bytearray()
            self._cr = chunk[end] == 13
            start = end + 1
            if not line:
                if self._data:
                    try:
                        event = json.loads(b"\n".join(self._data))
                    except (ValueError, UnicodeError):
                        raise errors.ProtocolError("malformed event JSON") from None
                    self._data.clear()
                    yield self._name, event
                self._name = None
                self._size = 0
            elif line.startswith(b"data:"):
                self._data.append(bytes(line[5:]).removeprefix(b" "))
            elif line.startswith(b"event:"):
                try:
                    self._name = line[6:].strip().decode("utf-8")
                except UnicodeError:
                    raise errors.ProtocolError("invalid event name") from None
        if start < len(chunk):
            self._cr = False
            self._append(chunk[start:])

    def _append(self, part: bytes, *, newline: bool = False) -> None:
        self._size += len(part) + int(newline)
        if self._size > _MAX_FRAME:
            raise errors.ProtocolError("event frame exceeds 1 MiB")
        self._line.extend(part)


def _event_media(response: httpx.Response) -> None:
    if (
        response.headers.get("content-type", "").split(";", 1)[0].strip()
        != "text/event-stream"
    ):
        raise errors.ProtocolError("expected event stream")


class _HttpOptions(TypedDict):
    """What the HTTP client takes with a method and a URL."""

    headers: dict[str, str]
    timeout: float
    content: bytes | None


class _RuntimeCache:
    """One catalog per client lease. Keep bytes, never caller-owned JSON."""

    def __init__(self, reply: Response | None = None) -> None:
        self.reply = None
        self.expires = 0.0
        if reply is None:
            return
        controls = reply.headers.get("cache-control", "").lower().split(",")
        policy: dict[str, str] = {}
        for item in controls:
            name, _, value = item.partition("=")
            policy[name.strip()] = value.strip()
        if "no-store" in policy:
            return
        age = reply.headers.get("age", "0")
        lifetime = policy.get("max-age", "")
        if (
            "no-cache" not in policy
            and age == "0"
            and re.fullmatch(r"[1-9][0-9]*", lifetime)
        ):
            self.expires = time.monotonic() + 1
        if self.expires or reply.headers.get("etag"):
            with suppress(errors.ProtocolError):
                _field(reply.json(), "runtimes", list)
                self.reply = reply

    def prepare(self, headers: dict[str, str]) -> Response | None:
        if self.reply is not None:
            if time.monotonic() < self.expires:
                return self.reply
            if etag := self.reply.headers.get("etag"):
                headers["If-None-Match"] = etag
        return None

    def revalidated(self, headers: dict[str, str]) -> Response:
        if self.reply is None or not self.reply.headers.get("etag"):
            raise errors.ProtocolError("unexpected 304 for runtime catalog")
        return Response(200, self.reply.content, self.reply.headers | headers)


class GatewayBackend(RouteBackend):
    """Use one pooled HTTP connection per client, with an owner lease."""

    def __init__(
        self,
        url: str,
        *,
        token: str | None,
        timeout: float,
        name: str,
        asynchronous: bool = False,
    ) -> None:
        self.clear_runtime_cache()
        self._url = origin(url)
        self._is_remote = _is_remote(self._url)
        self._inflates = False
        self._token = token
        self.timeout: float = _duration(timeout)
        self.name = name
        pool = httpx.AsyncClient if asynchronous else httpx.Client
        self._pool = pool(timeout=self.timeout, follow_redirects=False, trust_env=False)
        self._lease = None
        self._lease_seen = 0.0
        self._lease_lost = None
        self._lease_error = None
        self._heartbeat = None
        self._wake = asyncio.Event() if asynchronous else threading.Event()
        self._connect_lock = asyncio.Lock() if asynchronous else threading.Lock()
        self._closed = False
        self._closing = False
        self._client_extensions = {}
        self._streams: set[_SyncStream | _AsyncStream | _WatchGroup] = set()
        self._local_service: _LocalService | None = None

    def clear_runtime_cache(self) -> None:
        self._runtime_cache = _RuntimeCache()

    def _options(
        self,
        body: object,
        content: bytes | None,
        timeout: float | None,
        stream: bool,
        *,
        compact: bool = False,
    ) -> tuple[str | None, _HttpOptions]:
        if self._closed:
            raise errors.TransportError("client is closed")
        lease = self._lease
        headers = {
            "x-vis-protocol": str(_PROTOCOL),
            "x-vis-min-gateway-protocol": str(_MIN_GATEWAY),
            "x-vis-client": "vis-python",
            "Accept": "text/event-stream" if stream else "application/json",
            "Accept-Encoding": "gzip" if self._is_remote else "identity",
        }
        if self._token:
            headers["Authorization"] = "Bearer " + self._token
        if lease:
            headers["x-vis-client-id"] = lease
        if body is not None:
            if content is not None:
                raise ValueError("body and content are mutually exclusive")
            if compact:
                content = body if isinstance(body, bytes) else compact_json_bytes(body)
            else:
                content = json.dumps(to_wire(body), allow_nan=False).encode()
            headers["Content-Type"] = "application/json"
            if self._is_remote and self._inflates and len(content) >= _GZIP_MIN_BYTES:
                content = gzip.compress(content, 6, mtime=0)
                headers["Content-Encoding"] = "gzip"
        return lease, {
            "headers": headers,
            "timeout": self.timeout if timeout is None else _duration(timeout),
            "content": content,
        }

    def _note_lease(self, sent: str | None, response: httpx.Response) -> None:
        if sent and sent == self._lease:
            if response.headers.get(_LEASE_POLICY["unknown_header"]) == sent:
                self._protocol_features = None
                self._lease_lost = sent
                self._wake.set()
            elif response.is_success:
                self._lease_seen = time.monotonic()

    def _note_codings(self, response: httpx.Response) -> None:
        if "gzip" in response.headers.get("Accept-Encoding", "").lower():
            self._inflates = True

    def _reply(
        self, lease: str | None, response: httpx.Response, cache: _RuntimeCache | None
    ) -> Response:
        self._note_lease(lease, response)
        self._note_codings(response)
        if cache is not None and response.status_code == 304:
            reply = cache.revalidated(dict(response.headers))
        else:
            check_status(response.status_code, response.content, self._token)
            reply = Response(
                response.status_code, response.content, dict(response.headers)
            )
        if cache is not None and reply.status == 200:
            # A clear or a newer response can supersede an in-flight request.
            if cache is self._runtime_cache:
                self._runtime_cache = _RuntimeCache(reply)
        return reply

    def _prepare_exchange(
        self,
        resolved: tuple[str, RouteOperation],
        *,
        body: object = None,
        content: bytes | None = None,
        timeout: float | None = None,
        path: Mapping[str, object] | None = None,
        query: Mapping[str, object] | None = None,
    ) -> tuple[str, str | None, _HttpOptions]:
        target, operation = resolved
        lease, options = self._options(
            body,
            content,
            timeout,
            False,
            compact=operation.get("request_schema") == "client_call_result",
        )
        return target, lease, options

    def _cache_for(self, method: str, target: str) -> _RuntimeCache | None:
        if method == "GET" and target == "/v1/runtimes":
            return self._runtime_cache
        return None

    def _send(
        self, method: str, target: str, lease: str | None, options: _HttpOptions
    ) -> Response:
        cache = self._cache_for(method, target)
        if cache and (hit := cache.prepare(options["headers"])):
            return hit
        with exchange_errors():
            pool = self._pool
            assert isinstance(pool, httpx.Client)
            response = pool.request(method, self._url + target, **options)
        return self._reply(lease, response, cache)

    async def _asend(
        self, method: str, target: str, lease: str | None, options: _HttpOptions
    ) -> Response:
        cache = self._cache_for(method, target)
        if cache and (hit := cache.prepare(options["headers"])):
            return hit
        with exchange_errors():
            pool = self._pool
            assert isinstance(pool, httpx.AsyncClient)
            response = await pool.request(method, self._url + target, **options)
        return self._reply(lease, response, cache)

    def _exchange(
        self, method: str, route: str, **options: Unpack[CallOptions]
    ) -> Response:
        resolved = _resolve_options(method, route, options)
        return self._send(method, *self._prepare_exchange(resolved, **options))

    async def _aexchange(
        self, method: str, route: str, **options: Unpack[CallOptions]
    ) -> Response:
        resolved = _resolve_options(method, route, options)
        return await self._asend(method, *self._prepare_exchange(resolved, **options))

    def request(
        self, method: str, route: str, **options: Unpack[CallOptions]
    ) -> Response:
        """Send one low-level request from Routes."""
        resolved = _resolve_options(method, route, options)
        self.connect()
        for sid in self._callback_sessions(method, route, options):
            self._pump(sid)
        return self._send(method, *self._prepare_exchange(resolved, **options))

    async def arequest(
        self, method: str, route: str, **options: Unpack[CallOptions]
    ) -> Response:
        """Send one low-level request from AsyncRoutes."""
        resolved = _resolve_options(method, route, options)
        await self.aconnect()
        for sid in self._callback_sessions(method, route, options):
            await self._apump(sid)
        return await self._asend(method, *self._prepare_exchange(resolved, **options))

    def _stream(
        self,
        method: str,
        path: str,
        path_params: Mapping[str, str],
        query: Mapping[str, object],
        body: object,
        timeout: float | None,
        *,
        own: Callable[[Callable[[], None] | None], None] | None = None,
        replay: _Replay | None = None,
    ) -> Generator[object, None, None]:
        if path == "/v1/sessions/:sid/events-since":
            yield from self._poll_stream(path, path_params, query, timeout)
            return
        self.connect()
        target, _ = resolve(method, path, path_params, query, body, stream=True)
        lease, options = self._options(body, None, timeout, True)
        frames = _Frames()
        pool = self._pool
        assert isinstance(pool, httpx.Client)
        with (
            exchange_errors(),
            pool.stream(method, self._url + target, **options) as response,
        ):
            self._note_lease(lease, response)
            if not response.is_success:
                check_status(response.status_code, response.read(), self._token)
            _event_media(response)

            def interrupt() -> None:
                stream = response.extensions.get("network_stream")
                if (
                    stream is not None
                    and (sock := stream.get_extra_info("socket")) is not None
                ):
                    with suppress(OSError):
                        sock.shutdown(socket.SHUT_RDWR)
                    # Winsock can leave a pending select blocked after shutdown.
                    if sys.platform == "win32":
                        with suppress(OSError):
                            sock.close()

            if own is not None:
                own(interrupt)
            if replay is not None:
                replay.own(interrupt)
            try:
                for chunk in response.iter_bytes():
                    if replay is not None and not replay.running():
                        return
                    for name, raw in frames.feed(chunk):
                        yield raw if replay is None else replay.frame(name, raw)
            finally:
                if own is not None:
                    own(None)
                if replay is not None:
                    replay.own(None)

    async def _astream(
        self,
        method: str,
        path: str,
        path_params: Mapping[str, str],
        query: Mapping[str, object],
        body: object,
        timeout: float | None,
        *,
        replay: _Replay | None = None,
    ) -> AsyncGenerator[object, None]:
        if path == "/v1/sessions/:sid/events-since":
            async with aclosing(
                self._apoll_stream(path, path_params, query, timeout)
            ) as source:
                async for event in source:
                    yield event
            return
        await self.aconnect()
        target, _ = resolve(method, path, path_params, query, body, stream=True)
        lease, options = self._options(body, None, timeout, True)
        frames = _Frames()
        pool = self._pool
        assert isinstance(pool, httpx.AsyncClient)
        with exchange_errors():
            async with pool.stream(method, self._url + target, **options) as response:
                self._note_lease(lease, response)
                if not response.is_success:
                    check_status(
                        response.status_code, await response.aread(), self._token
                    )
                _event_media(response)
                chunks = response.aiter_bytes()
                while replay is None or replay.running():
                    try:
                        async with asyncio.timeout(
                            None if replay is None else replay.timeout()
                        ):
                            chunk = await anext(chunks)
                    except StopAsyncIteration:
                        return
                    except TimeoutError:
                        if replay is not None and not replay.running():
                            return
                        raise errors.VisTimeout("gateway request timed out") from None
                    for name, raw in frames.feed(chunk):
                        yield raw if replay is None else replay.frame(name, raw)

    @property
    def is_local(self) -> bool:
        return self._local_service is not None

    def _stream_settings(self, op: str, route: RouteRequest) -> RouteRequest:
        if (
            op == "Session.events"
            and route.path_params["sid"] not in self._client_extensions
        ):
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

    def _view_opened(
        self, route: RouteRequest, raw: object, args: Args, binding: Binding
    ) -> _Data:
        from blockether.vis._client import _watch_view

        view = super()._view_opened(route, raw, args, binding)
        relay = cast("_EventRelay", args["on_event"])
        if relay.wants_events:
            _watch_view(self, route, view, relay, binding)
        return view

    async def _aview_opened(
        self, route: RouteRequest, raw: object, args: Args, binding: Binding
    ) -> _Data:
        return self._view_opened(route, raw, args, binding)

    def _check(self) -> None:
        if self._closed or self._closing:
            raise errors.TransportError("client is closed")
        if self._lease_error:
            raise errors.TransportError(self._lease_error)

    def _lease_body(self) -> dict[str, str]:
        return {"kind": "python-sdk", "name": self.name}

    def _set_lease(
        self, response: Response, features: frozenset[str] | None = None
    ) -> None:
        self._protocol_features = features
        self.clear_runtime_cache()
        self._lease = _field(response.json(), "client_id", str)
        self._lease_seen = time.monotonic()
        self._lease_lost = None

    def _connect_origin(self) -> None:
        features = protocol(self._exchange("GET", "/v1/capabilities").json())
        self._set_lease(
            self._exchange("POST", "/v1/clients", body=self._lease_body()), features
        )

    async def _aconnect_origin(self) -> None:
        features = protocol((await self._aexchange("GET", "/v1/capabilities")).json())
        self._set_lease(
            await self._aexchange("POST", "/v1/clients", body=self._lease_body()),
            features,
        )

    def connect(self) -> Self:
        """Connect once and start the sync lease keepalive."""
        lock = self._connect_lock
        assert isinstance(lock, LockType)
        with lock:
            self._check()
            if self._lease is None:
                if self._local_service is None:
                    self._connect_origin()
                else:
                    self._local_service.connect(self)
                self._heartbeat = threading.Thread(
                    target=self._keepalive, name="vis-sdk-lease", daemon=True
                )
                self._heartbeat.start()
        return self

    async def aconnect(self) -> Self:
        """Connect once and start the async lease keepalive."""
        lock = self._connect_lock
        assert isinstance(lock, asyncio.Lock)
        async with lock:
            self._check()
            if self._lease is None:
                if self._local_service is None:
                    await self._aconnect_origin()
                else:
                    await self._local_service.aconnect(self)
                self._heartbeat = asyncio.create_task(
                    self._akeepalive(), name="vis-sdk-lease"
                )
        return self

    def _heartbeat_request(self) -> tuple[str, str, dict[str, str] | None] | None:
        expired = (
            self._lease_lost is not None
            or time.monotonic() - self._lease_seen >= _LEASE_POLICY["ttl_ms"] / 1000
        )
        if expired:
            if any(item.manifest for item in self._client_extensions.values()):
                self._lease_error = "client lease lost; create a new client"
                return None
            return "POST", "/v1/clients", self._lease_body()
        return "GET", _LEASE_POLICY["keepalive_route"], None

    def _heartbeat_failure(self, error: errors.VisError | OSError) -> float:
        if isinstance(error, errors.PermissionDenied) or (
            isinstance(error, errors.GatewayError)
            and error.status < 500
            and error.status not in (408, 429)
            and self._lease_lost is None
        ):
            self._lease_error = "client lease keepalive failed; create a new client"
        return _LEASE_POLICY["touch_ms"] / 1000

    def _keepalive(self) -> None:
        wake = self._wake
        assert isinstance(wake, threading.Event)
        interval = delay = _LEASE_POLICY["keepalive_ms"] / 1000
        while not self._closing and not self._lease_error:
            wake.wait(delay)
            wake.clear()
            if self._closing or (request := self._heartbeat_request()) is None:
                return
            method, route, body = request
            try:
                reply = self._exchange(
                    method, route, body=body, timeout=min(self.timeout, _LEASE_TIMEOUT)
                )
                if body is not None:
                    self._set_lease(reply)
                delay = interval
            except (errors.VisError, OSError) as error:
                delay = self._heartbeat_failure(error)

    async def _akeepalive(self) -> None:
        wake = self._wake
        assert isinstance(wake, asyncio.Event)
        interval = delay = _LEASE_POLICY["keepalive_ms"] / 1000
        while not self._closing and not self._lease_error:
            try:
                await asyncio.wait_for(wake.wait(), delay)
            except TimeoutError:
                pass
            wake.clear()
            if self._closing or (request := self._heartbeat_request()) is None:
                return
            method, route, body = request
            try:
                reply = await self._aexchange(
                    method, route, body=body, timeout=min(self.timeout, _LEASE_TIMEOUT)
                )
                if body is not None:
                    self._set_lease(reply)
                delay = interval
            except (errors.VisError, OSError) as error:
                delay = self._heartbeat_failure(error)

    def close(self) -> None:
        """Stop keepalive and release the lease and the HTTP connection pool."""
        lock = self._connect_lock
        assert isinstance(lock, LockType)
        with lock:
            if self._closed:
                return
            self._closing = True
            for stream in tuple(self._streams):
                stream.close()
            self._wake.set()
            if (heartbeat := self._heartbeat) is not None:
                assert isinstance(heartbeat, threading.Thread)
                heartbeat.join()
            try:
                if self._lease:
                    self._exchange(
                        "DELETE", "/v1/clients/:cid", path={"cid": self._lease}
                    )
            finally:
                self._closed = True
                pool = self._pool
                assert isinstance(pool, httpx.Client)
                pool.close()
                self._release()

    async def aclose(self) -> None:
        """Stop async keepalive and release the lease and the connection pool."""
        lock = self._connect_lock
        assert isinstance(lock, asyncio.Lock)
        async with lock:
            if self._closed:
                return
            self._closing = True
            for stream in tuple(self._streams):
                if isinstance(stream, _AsyncStream):
                    await stream.aclose()
            if (heartbeat := self._heartbeat) is not None:
                assert isinstance(heartbeat, asyncio.Task)
                heartbeat.cancel()
                await asyncio.gather(heartbeat, return_exceptions=True)
            try:
                if self._lease:
                    await self._aexchange(
                        "DELETE", "/v1/clients/:cid", path={"cid": self._lease}
                    )
            finally:
                self._closed = True
                pool = self._pool
                assert isinstance(pool, httpx.AsyncClient)
                await pool.aclose()
                self._release()

    def shutdown(self, service: _LocalService) -> bool:
        """Stop the local gateway, then release this client's resources."""
        from blockether.vis._backend._service import _shutdown

        try:
            return _shutdown(service.home)
        finally:
            self._lease = None
            self.close()

    async def ashutdown(self, service: _LocalService) -> bool:
        """Stop the local gateway without blocking the event loop."""
        from blockether.vis._backend._service import _shutdown
        from blockether.vis._client import _worker

        try:
            return await _worker(_shutdown, service.home)
        finally:
            self._lease = None
            await self.aclose()

    def _release(self) -> None:
        self.clear_runtime_cache()
        self._lease = self._token = self._protocol_features = None
        for extensions in self._client_extensions.values():
            extensions.clear()
        self._client_extensions.clear()

    def session_options(self, project: str | PathLike[str]) -> SessionOptions:
        """Use an absolute project path on the engine machine."""
        if self._local_service is not None:
            path = Path(project).resolve(strict=True)
            if not path.is_dir():
                raise NotADirectoryError(str(path))
        else:
            path = PurePosixPath(project)
            if not path.is_absolute():
                raise ValueError("project must be an absolute path on the gateway")
        return {"root": str(path), "channel": "app"}

    def session_timeout(self, timeout: float | None) -> float | None:
        """Allow enough time for the first project extension load."""
        if timeout is not None:
            return timeout
        service = self._local_service
        return max(self.timeout, 120 if service is None else service.startup_timeout)
