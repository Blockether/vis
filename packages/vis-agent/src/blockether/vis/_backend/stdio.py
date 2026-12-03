"""Private process transport for the script SDK."""

from __future__ import annotations

import asyncio
import os
import signal
from collections.abc import AsyncIterator, Callable, Iterator
from contextlib import aclosing
from os import PathLike
from typing import Any, Never, Self, TypeVar

from blockether.vis import errors
from blockether.vis._backend import Args
from blockether.vis._backend._process import _AsyncPipe, _StdioProcess
from blockether.vis._backend._routes import RouteBackend, RouteRequest
from blockether.vis._backend._streams import _AsyncStream
from blockether.vis._backend._transport import (
    Response,
    SessionOptions,
    _decode_route,
    _duration,
    _field,
)
from blockether.vis._backend.gateway import _OPERATIONS, check_status, resolve
from blockether.vis._binding import Binding
from blockether.vis._wire import to_wire

_T = TypeVar("_T")


class StdioBackend(RouteBackend):
    """Send SDK requests to an owned engine process."""

    def __init__(self, *, name: str, **options: Any) -> None:
        self._engine = _StdioProcess(**options)
        self.name = name
        self.timeout: float = self._engine.timeout
        self._client_extensions = self._engine._client_extensions
        self._streams = self._engine._streams
        self._aserial = asyncio.Lock()
        self._pipe: _AsyncPipe | None = None

    @property
    def _closed(self) -> bool:
        return self._engine._closed

    def connect(self) -> Self:
        """Start the process and register a lease that lives with the parent PID."""
        engine = self._engine
        with engine._exchange:
            engine.connect()
            if engine._lease is None:
                response = self._exchange_raw(
                    "POST",
                    "/v1/clients",
                    body={"kind": "python-sdk", "name": self.name, "pid": os.getpid()},
                ).json()
                engine._lease = _field(response, "client_id", str)
        return self

    async def _in_worker(self, fn: Callable[..., _T], *args: Any, **options: Any) -> _T:
        # Frames have no IDs. If the caller stops waiting after the worker
        # starts, retire that pipe instead of reusing an ambiguous reply.
        async with self._aserial:
            started = asyncio.create_task(asyncio.to_thread(fn, *args, **options))
            try:
                return await asyncio.shield(started)
            except asyncio.CancelledError:
                if not started.done():
                    engine = self._engine
                    engine._closed = True
                    if (
                        process := engine._process
                    ) is not None and process.poll() is None:
                        try:
                            os.killpg(process.pid, signal.SIGTERM)
                        except (ProcessLookupError, PermissionError):
                            process.terminate()
                await asyncio.gather(started, return_exceptions=True)
                await asyncio.to_thread(self.close)
                raise

    async def aconnect(self) -> Self:
        """Start the process without blocking the event loop."""
        if self._closed:
            raise errors.TransportError("client is closed")
        if self._engine._lease is None:
            await self._in_worker(self.connect)
        if self._engine._multiplex and self._pipe is None:
            process = self._engine._process
            assert process is not None
            self._pipe = _AsyncPipe(process)
        return self

    def _exchange_raw(
        self,
        method: str,
        route: str,
        *,
        path: Any = None,
        query: Any = None,
        body: Any = None,
        content: bytes | None = None,
        timeout: float | None = None,
    ) -> Response:
        target, operation = resolve(method, route, path, query, body, content)
        with self._engine._open(
            method,
            target.partition("?")[0],
            query=query,
            body=body,
            content=content,
            timeout=timeout,
            compact=operation.get("request_schema") == "client_call_result",
        ) as raw:
            return Response(raw.status, raw.read(), dict(raw.headers))

    def request(self, method: str, route: str, **options: Any) -> Response:
        """Send one low-level request over the pipe."""
        for sid in self._callback_sessions(route, options.get("path") or {}):
            self._pump(sid)
        return self._exchange_request(method, route, **options)

    def _exchange_request(self, method: str, route: str, **options: Any) -> Response:
        # Both callers have already checked callback ownership on their own thread.
        if "upload_length" in options:
            raise errors.NotSupported("streaming model uploads require HTTP")
        self.connect()
        if options.get("body") is not None:
            options["body"] = to_wire(options["body"])
        try:
            return self._exchange_raw(method, route, **options)
        except errors.GatewayError as error:
            self._raise_gateway_error(error)

    @staticmethod
    def _raise_gateway_error(error: errors.GatewayError) -> Never:
        if error.status == 501:
            raise errors.NotSupported(str(error)) from None
        if error.status == 403:
            denied = errors.PermissionDenied(str(error))
            denied.status, denied.code = error.status, error.code
            raise denied from None
        raise error

    async def arequest(self, method: str, route: str, **options: Any) -> Response:
        """Exchange a request without making the caller wait on a pipe read."""
        for sid in self._callback_sessions(route, options.get("path") or {}):
            await self._apump(sid)
        await self.aconnect()
        if self._pipe is None:
            return await self._in_worker(
                self._exchange_request, method, route, **options
            )
        if "upload_length" in options:
            raise errors.NotSupported("streaming model uploads require HTTP")
        query, body, content = (
            options.get(key) for key in ("query", "body", "content")
        )
        if body is not None:
            body = to_wire(body)
        target, operation = resolve(
            method, route, options.get("path"), query, body, content
        )
        frame = self._engine._frame(
            method,
            target.partition("?")[0],
            query,
            body,
            content,
            compact=operation.get("request_schema") == "client_call_result",
        )
        timeout = options.get("timeout")
        try:
            reply = await self._pipe.exchange(
                frame, _duration(self.timeout if timeout is None else timeout)
            )
        except errors.GatewayError as error:
            self._raise_gateway_error(error)
        except errors.VisTimeout:
            raise
        except errors.TransportError as error:
            if not self._closed:
                await self._aclose_process()
                raise self._engine._explained(error) from None
            raise
        with reply:
            return Response(reply.status, reply.read(), dict(reply.headers))

    def _request(
        self,
        method: str,
        path: str,
        path_params: dict[str, Any],
        query: dict[str, Any],
        body: Any,
        timeout: float | None,
    ) -> Any:
        operation = _OPERATIONS[(method, path)]
        raw = operation["request"] == "binary"
        response = self.request(
            method,
            path,
            path=path_params,
            query=query,
            body=None if raw else body,
            content=body if raw else None,
            timeout=timeout,
        )
        check_status(response.status, response.content)
        return _decode_route(path, response, operation)

    async def _arequest(
        self,
        method: str,
        path: str,
        path_params: dict[str, Any],
        query: dict[str, Any],
        body: Any,
        timeout: float | None,
    ) -> Any:
        operation = _OPERATIONS[(method, path)]
        raw = operation["request"] == "binary"
        response = await self.arequest(
            method,
            path,
            path=path_params,
            query=query,
            body=None if raw else body,
            content=body if raw else None,
            timeout=timeout,
        )
        check_status(response.status, response.content)
        return _decode_route(path, response, operation)

    @property
    def is_local(self) -> bool:
        return True

    def _view_opened(
        self, route: RouteRequest, raw: Any, args: Args, binding: Binding
    ) -> Any:
        from blockether.vis._client import _watch_view

        view = super()._view_opened(route, raw, args, binding)
        relay = args["on_event"]
        if relay.wants_events:
            _watch_view(self, route, view, relay, binding)
        return view

    async def _aview_opened(
        self, route: RouteRequest, raw: Any, args: Args, binding: Binding
    ) -> Any:
        return self._view_opened(route, raw, args, binding)

    def _open_subscription(self, query: dict[str, Any]) -> RouteRequest:
        body = {"topic": query["topic"], "scope": query["scope"]}
        if "session" in query:
            body["session_id"] = query["session"]
        return RouteRequest("POST", "/v1/events/subscriptions", {}, {}, body)

    def _subscription_route(self, opened: Any) -> RouteRequest:
        return RouteRequest(
            "GET",
            "/v1/events/subscriptions/:subscription-id",
            {"subscription-id": _field(opened, "subscription_id", str)},
            {"wait_ms": 100},
            None,
        )

    def _stream(
        self,
        method: str,
        path: str,
        path_params: dict[str, Any],
        query: dict[str, Any],
        body: Any,
        timeout: float | None,
    ) -> Iterator[Any]:
        cleanup = None
        if path == "/v1/events":
            subscribed = self._subscription_route(
                self._request(*self._open_subscription(query), None)
            )
            path, path_params, query = (
                subscribed.path,
                subscribed.path_params,
                subscribed.query,
            )
            cleanup = subscribed._replace(method="DELETE", query={})
        try:
            yield from self._poll_stream(path, path_params, query, timeout)
        finally:
            if cleanup is not None and not self._closed:
                self._request(*cleanup, None)

    async def _astream(
        self,
        method: str,
        path: str,
        path_params: dict[str, Any],
        query: dict[str, Any],
        body: Any,
        timeout: float | None,
    ) -> AsyncIterator[Any]:
        cleanup = None
        if path == "/v1/events":
            subscribed = self._subscription_route(
                await self._arequest(*self._open_subscription(query), None)
            )
            path, path_params, query = (
                subscribed.path,
                subscribed.path_params,
                subscribed.query,
            )
            cleanup = subscribed._replace(method="DELETE", query={})
        try:
            async with aclosing(
                self._apoll_stream(path, path_params, query, timeout)
            ) as source:
                async for event in source:
                    yield event
        finally:
            if cleanup is not None and not self._closed:
                await self._arequest(*cleanup, None)

    def close(self) -> None:
        """Stop only the owned process."""
        with self._engine._exchange:
            self._engine.close()

    async def aclose(self) -> None:
        """Stop only the owned process without blocking the event loop."""
        for stream in tuple(self._streams):
            if isinstance(stream, _AsyncStream):
                await stream.aclose()
        await self._aclose_process()

    async def _aclose_process(self) -> None:
        if self._pipe is not None:
            self._pipe.close()
        async with self._aserial:
            await asyncio.to_thread(self.close)

    def session_options(self, project: str | PathLike[str]) -> SessionOptions:
        """Resolve the engine's local project path."""
        return self._engine._session_options(project)

    def session_timeout(self, timeout: float | None) -> float | None:
        """Allow the startup deadline for the first session."""
        return self._engine._session_create_timeout(timeout)
