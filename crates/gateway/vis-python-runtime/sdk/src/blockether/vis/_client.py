"""Connect scripts to Vis and set a context-local SDK binding."""

from __future__ import annotations

import asyncio
import inspect
import logging
import re
import sys
import threading
from collections.abc import (
    AsyncIterator,
    Awaitable,
    Callable,
    Generator,
    Iterator,
    Sequence,
)
from contextlib import (
    AbstractAsyncContextManager,
    AbstractContextManager,
    aclosing,
    asynccontextmanager,
    closing,
    contextmanager,
)
from dataclasses import replace
from os import PathLike
from pathlib import Path
from types import TracebackType
from typing import TYPE_CHECKING, Literal, ParamSpec, Self, TypeVar, Unpack, cast

from blockether.vis import _binding, errors
from blockether.vis._backend import _proxy
from blockether.vis._backend._native import NativeBackend, finish_worker
from blockether.vis._backend._native_auth import Session as NativeSession
from blockether.vis._backend._operator import OperatorSession, remote_alias
from blockether.vis._backend._route_methods import AsyncRoutes, Routes
from blockether.vis._backend._routes import RouteRequest, _task_reader
from blockether.vis._backend._service import _HOST, _Record, _targets
from blockether.vis._backend._transport import Response, _duration
from blockether.vis._backend.gateway import GatewayBackend
from blockether.vis._binding import Binding
from blockether.vis._session_tools import (
    AsyncSessionScope,
    AsyncTools,
    SessionScope,
    Tools,
    check_session,
)

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._backend._transport import CallOptions
    from blockether.vis._entities.view import _Data, _EventRelay

_P = ParamSpec("_P")
_T = TypeVar("_T")
_UNSET = object()
_OWNER = re.compile(r"[A-Za-z0-9][A-Za-z0-9._-]{0,127}")


def _name(name: str | None) -> str:
    if name is None:
        stem = Path(sys.argv[0]).stem if sys.argv else ""
        return re.sub(r"[^A-Za-z0-9._-]", "-", stem).lstrip("._-")[:128] or "python-sdk"
    if not isinstance(name, str) or not _OWNER.fullmatch(name):
        raise ValueError(
            "client name must be 1 to 128 letters, digits, dots, underscores or hyphens and start with a letter or digit"
        )
    return name


async def _worker(fn: Callable[_P, _T], *args: _P.args, **kwargs: _P.kwargs) -> _T:
    """Wait for an interrupted service operation before releasing its file lock."""
    task = asyncio.create_task(asyncio.to_thread(fn, *args, **kwargs))
    try:
        return await asyncio.shield(task)
    except asyncio.CancelledError:
        await asyncio.gather(task, return_exceptions=True)
        raise


class _LocalService:
    def __init__(
        self,
        executable: str | PathLike[str] | Sequence[str],
        home: str | PathLike[str] | None,
        startup_timeout: float,
    ) -> None:
        self.executable = executable
        self.home = home
        self.startup_timeout: float = _duration(startup_timeout)

    def _targets(
        self, backend: GatewayBackend
    ) -> Generator[tuple[_Record, str | None, bool], None, None]:
        return _targets(
            self.home, self.executable, self.startup_timeout, backend.timeout
        )

    def _point(
        self, backend: GatewayBackend, target: tuple[_Record, str | None, bool]
    ) -> bool:
        record, token, existing = target
        if token is None:
            raise errors.TransportError(
                "the shared local gateway has no token; call shutdown()"
            )
        backend._url, backend._token = record["url"], token
        return existing

    def connect(self, backend: GatewayBackend) -> None:
        with closing(self._targets(backend)) as targets:
            while True:
                existing = self._point(backend, next(targets))
                try:
                    backend._connect_origin()
                except (errors.TransportError, errors.GatewayError):
                    if not existing:
                        raise
                else:
                    return

    async def aconnect(self, backend: GatewayBackend) -> None:
        targets = self._targets(backend)
        try:
            while True:
                existing = self._point(backend, await _worker(next, targets))
                try:
                    await backend._aconnect_origin()
                except (errors.TransportError, errors.GatewayError):
                    if not existing:
                        raise
                else:
                    return
        finally:
            await _worker(targets.close)


_LOG = logging.getLogger(__name__)


class _ViewStop(threading.Event):
    def __init__(self) -> None:
        super().__init__()
        self._lock = threading.Lock()
        self._close = None

    def own(self, close: Callable[[], None] | None) -> None:
        with self._lock:
            if close is not None and self.is_set():
                close()
            else:
                self._close = close

    def set(self) -> None:
        with self._lock:
            super().set()
            if self._close is not None:
                self._close()
                self._close = None


def _watch_view(
    backend: GatewayBackend,
    route: RouteRequest,
    view: _Data,
    callback: _EventRelay,
    binding: Binding,
) -> None:
    from blockether.vis._backend._transport import _field

    ident = view.get("view_id") or view.get("id")
    if not isinstance(ident, str):
        raise errors.ProtocolError("live view has no id")
    path = (
        "/v1/sessions/:sid/views/live"
        if "sid" in route.path_params
        else "/v1/views/live"
    ) + "/:view-id/events"
    params = {**route.path_params, "view-id": ident}
    declaration = (
        route.fields if route.method == "POST" and route.fields.get("key") else None
    )
    after = int(cast(int, view.get("events_cursor") or 0))
    stop = _ViewStop()

    def read_route() -> RouteRequest:
        return RouteRequest(
            "GET",
            path,
            params,
            {
                "after": after,
                "wait_ms": 150,
                "include_validations": "true",
            },
            None,
        )

    def reopen_route() -> RouteRequest | None:
        if declaration is None:
            return None
        return route._replace(
            body={**declaration, "validators": callback.validator_ids()}
        )

    def reopened(raw: object) -> bool:
        nonlocal after
        reply = cast("_types.ViewLiveView", raw)
        if (reply.get("view_id") or reply.get("id")) != ident:
            _LOG.warning("View %s: the app key reopened a different view", ident)
            return False
        after = int(reply.get("events_cursor") or 0)
        return True

    def event_is_new(event: _types.SdkViewEvent) -> bool:
        nonlocal after
        if event.get("type") != "validate" and type(seq := event.get("seq")) is int:
            if seq <= after:
                return False
            after = seq
        return True

    def read_page(raw: object) -> bool:
        nonlocal after
        after = max(after, _field(raw, "cursor", int))
        return bool(cast("_types.SdkViewEvents", raw).get("is_open", True))

    def recovery(error: errors.VisError) -> Literal["retry", "reopen", "stop"]:
        if stop.is_set() or backend._closed or getattr(backend, "_lease_error", None):
            return "stop"
        if isinstance(error, errors.GatewayError) and error.status == 404:
            return "reopen"
        if isinstance(error, (errors.VisTimeout, errors.TransportError)) or (
            isinstance(error, errors.GatewayError) and error.status >= 500
        ):
            return "retry"
        _LOG.warning("View %s: the event listener stopped: %s", ident, error)
        return "stop"

    def retry_delay(failures: int) -> float:
        if failures == 1 or failures % 10 == 0:
            _LOG.warning("View %s: the gateway is not reachable; retrying", ident)
        return min(5.0, 0.1 * failures)

    def deliver(event: _types.SdkViewEvent) -> None:
        if stop.is_set() or not event_is_new(event):
            return
        try:
            result = callback(event)
            if inspect.isawaitable(result):
                asyncio.run(_await_callback(result))
        except Exception:
            _LOG.exception("View %s: an event callback failed", ident)

    async def adeliver(event: _types.SdkViewEvent) -> None:
        if stop.is_set() or not event_is_new(event):
            return
        try:
            result = callback(event)
            if inspect.isawaitable(result):
                await result
        except Exception:
            _LOG.exception("View %s: an event callback failed", ident)

    def watch_request(request: RouteRequest) -> object:
        token = _task_reader.set(True)
        try:
            return backend._request(*request, None)
        finally:
            _task_reader.reset(token)

    def run() -> None:
        with _binding.bind(held):
            failures = 0
            while not stop.is_set():
                try:
                    if isinstance(backend, GatewayBackend):
                        with closing(
                            backend._stream(
                                "GET",
                                path,
                                params,
                                {"after": after, "include_validations": "true"},
                                None,
                                None,
                                own=stop.own,
                            )
                        ) as source:
                            for event in source:
                                if stop.is_set():
                                    return
                                deliver(cast("_types.SdkViewEvent", event))
                    if stop.is_set():
                        return
                    page = watch_request(read_route())
                    for event in _field(page, "events", list):
                        deliver(event)
                    if not read_page(page):
                        return
                    failures = 0
                    stop.wait(0.02)
                    continue
                except errors.VisError as error:
                    action = recovery(error)
                if action == "reopen":
                    request = reopen_route()
                    if request is None or stop.is_set():
                        return
                    try:
                        if not reopened(watch_request(request)):
                            return
                    except errors.VisError as error:
                        action = recovery(error)
                    else:
                        failures = 0
                        continue
                if action != "retry":
                    return
                failures += 1
                stop.wait(retry_delay(failures))

    async def arun() -> None:
        with _binding.bind(held):
            failures = 0
            while not stop.is_set():
                try:
                    if isinstance(backend, GatewayBackend):
                        async with aclosing(
                            backend._astream(
                                "GET",
                                path,
                                params,
                                {"after": after, "include_validations": "true"},
                                None,
                                None,
                            )
                        ) as source:
                            async for event in source:
                                if stop.is_set():
                                    return
                                await adeliver(cast("_types.SdkViewEvent", event))
                    if stop.is_set():
                        return
                    page = await backend._arequest(*read_route(), None)
                    for event in _field(page, "events", list):
                        await adeliver(event)
                    if not read_page(page):
                        return
                    failures = 0
                    await asyncio.sleep(0.02)
                    continue
                except errors.VisError as error:
                    action = recovery(error)
                if action == "reopen":
                    request = reopen_route()
                    if request is None or stop.is_set():
                        return
                    try:
                        if not reopened(await backend._arequest(*request, None)):
                            return
                    except errors.VisError as error:
                        action = recovery(error)
                    else:
                        failures = 0
                        continue
                if action != "retry":
                    return
                failures += 1
                await asyncio.sleep(retry_delay(failures))

    held = replace(
        binding, session_id=route.path_params.get("sid", binding.session_id), call=None
    )
    if (previous := backend._views.get(ident)) is not None:
        previous[0].set()
        if isinstance(previous[1], asyncio.Task):
            previous[1].cancel()
    if binding.flavor == "async":
        task = asyncio.create_task(arun(), name="vis-view-events")
        backend._views[ident] = stop, task
    else:
        thread = threading.Thread(target=run, name="vis-view-events", daemon=True)
        backend._views[ident] = stop, thread
        thread.start()


async def _await_callback(awaitable: Awaitable[object]) -> object:
    return await awaitable


def _close_view(backend: GatewayBackend, ident: str) -> None:
    if (item := backend._views.pop(ident, None)) is not None:
        stop, thread = item
        stop.set()
        assert isinstance(thread, threading.Thread)
        if thread is not threading.current_thread():
            thread.join(timeout=min(0.5, backend.timeout))


async def _aclose_view(backend: GatewayBackend, ident: str) -> None:
    if (item := backend._views.pop(ident, None)) is not None:
        stop, task = item
        stop.set()
        assert isinstance(task, asyncio.Task)
        if task is not asyncio.current_task():
            task.cancel()
            await asyncio.gather(task, return_exceptions=True)


class _Client:
    _flavor: Literal["sync", "async"]

    def __init__(self, backend: GatewayBackend | NativeBackend) -> None:
        self._backend = backend
        if isinstance(backend, GatewayBackend):
            backend._views = {}
        self._binding = _binding.Binding(backend, self._flavor, owner=backend.name)

    def clear_runtime_cache(self) -> None:
        """Force the next runtime listing to fetch a fresh gateway catalog."""
        self._backend.clear_runtime_cache()

    @classmethod
    def gateway(
        cls,
        url: str,
        *,
        token: str | None = None,
        timeout: float = 30,
        name: str | None = None,
    ) -> Self:
        """Prepare a client for an HTTP(S) gateway. No connection is made yet."""
        return cls(
            GatewayBackend(
                url,
                token=token,
                timeout=timeout,
                name=_name(name),
                asynchronous=cls._flavor == "async",
            ),
        )

    @classmethod
    def local(
        cls,
        *,
        name: str | None = None,
        executable: str | PathLike[str] | Sequence[str] = "vis-agent",
        home: str | PathLike[str] | None = None,
        timeout: float = 30,
        startup_timeout: float = 120,
    ) -> Self:
        """Prepare a client for the local gateway shared by scripts."""
        service = _LocalService(executable, home, startup_timeout)
        backend = GatewayBackend(
            f"http://{_HOST}",
            token=None,
            timeout=timeout,
            name=_name(name),
            asynchronous=cls._flavor == "async",
        )
        backend._local_service = service
        return cls(backend)

    def _narrow(self, session: object, extension: object) -> Binding:
        active = _binding.current.get()
        current = (
            active
            if active is not None and active.backend is self._backend
            else self._binding
        )
        changes: _binding._Changes = {}
        if session is not _UNSET:
            changes["session_id"] = (
                None if session is None else _binding.session_id(current, session)
            )
        if extension is not _UNSET:
            changes["extension"] = cast("str | None", extension)
        return replace(current, **changes)

    def _native_backend(self) -> NativeBackend:
        if not isinstance(self._backend, NativeBackend):
            raise errors.NotSupported("this operation needs a native session")
        return self._backend

    def _local_backend(self) -> tuple[GatewayBackend, _LocalService]:
        backend = self._backend
        if not isinstance(backend, GatewayBackend) or backend._local_service is None:
            raise ValueError("shutdown() needs a local client")
        return backend, backend._local_service

    def _proxy_backend(self) -> GatewayBackend:
        backend = self._backend
        if not isinstance(backend, GatewayBackend):
            raise errors.NotSupported("a forward proxy needs an HTTP gateway")
        if not backend._token and backend._local_service is None:
            raise ValueError("the gateway proxy needs the gateway token")
        return backend

    @property
    def timeout(self) -> float:
        """The default request timeout in seconds."""
        return self._backend.timeout


class Client(_Client):
    """Use Vis from a synchronous script."""

    _flavor = "sync"

    @classmethod
    def operator(cls, *, timeout: float = 30, name: str | None = None) -> Self:
        """Use the LOCAL projects-read grant of the unlocked LOCAL agent."""
        session = OperatorSession(None, timeout)
        return cls(NativeBackend.login(session, timeout, _name(name)))

    @classmethod
    def remote(
        cls, alias: str, *, timeout: float = 30, name: str | None = None
    ) -> Self:
        """Use the REMOTE projects-read grant of the unlocked LOCAL agent."""
        session = OperatorSession(remote_alias(alias), timeout)
        return cls(NativeBackend.login(session, timeout, _name(name)))

    @classmethod
    def native(
        cls, session: NativeSession, *, timeout: float = 30, name: str | None = None
    ) -> Self:
        """Log in with a trusted host's `blockether.vis._backend._native_auth.Session`."""
        return cls(NativeBackend.login(session, timeout, _name(name)))

    def renew(self) -> Self:
        """Rotate this native session and return a client for the new generation."""
        return type(self)(self._native_backend().renew())

    def logout(self) -> None:
        """Revoke this native client's generation and release its resources."""
        self._native_backend()
        self.close()

    def __init__(self, backend: GatewayBackend | NativeBackend) -> None:
        super().__init__(backend)
        self.routes: Routes = Routes(self)
        backend._sdk_routes = self.routes
        self._context: AbstractContextManager[Self] | None = None
        backend._pump = self._pump

    def session(self, sid: str) -> SessionScope:
        """Select a session without changing this connection or its ambient context."""
        check_session(sid)
        return SessionScope(Tools(self.routes, sid))

    def _pump(self, session: str, pending: Response | None = None) -> None:
        from blockether.vis._agent import _pump

        _pump(self, session, pending)

    def proxy(self) -> _proxy.GatewayProxy | None:
        """Read the forward proxy settings, or return None when it is off."""
        backend = self._proxy_backend()
        backend.connect()
        return _proxy.from_origin(
            self.routes.get_proxy(), origin=backend._url, token=backend._token
        )

    def _request(
        self, method: str, route: str, **options: Unpack[CallOptions]
    ) -> Response:
        return self._backend.request(method, route, **options)

    def connect(self) -> Self:
        """Connect once and return this client."""
        self._backend.connect()
        return self

    def close(self) -> None:
        """Release this transport; a current native client logs out."""
        backend = self._backend
        if isinstance(backend, GatewayBackend):
            for ident in tuple(backend._views):
                _close_view(backend, ident)
        backend.close()

    def shutdown(self) -> bool:
        """Stop the shared local gateway without deleting its sessions."""
        backend, service = self._local_backend()
        for ident in tuple(backend._views):
            _close_view(backend, ident)
        return backend.shutdown(service)

    @contextmanager
    def bind(
        self, *, session: object = _UNSET, extension: object = _UNSET
    ) -> Iterator[Self]:
        """Bind or narrow this client for one block. Reset on exit."""
        with _binding.bind(self._narrow(session, extension)):
            yield self

    def __enter__(self) -> Self:
        if self._context is not None:
            raise RuntimeError("use client.bind() to nest a client context")
        try:
            self.connect()
        except BaseException:
            self.close()
            raise
        self._context = self.bind()
        return self._context.__enter__()

    def __exit__(
        self,
        kind: type[BaseException] | None,
        error: BaseException | None,
        trace: TracebackType | None,
    ) -> None:
        try:
            assert self._context is not None
            self._context.__exit__(kind, error, trace)
        finally:
            self._context = None
            self.close()


class AsyncClient(_Client):
    """Use Vis from an asyncio script. Import shared operations from `blockether.vis.aio`."""

    _flavor = "async"

    @classmethod
    async def operator(cls, *, timeout: float = 30, name: str | None = None) -> Self:
        """Use the LOCAL projects-read grant of the unlocked LOCAL agent."""
        session = OperatorSession(None, timeout)
        return cls(
            await finish_worker(
                lambda: NativeBackend.login(session, timeout, _name(name)),
                abandon=NativeBackend.close,
            )
        )

    @classmethod
    async def remote(
        cls, alias: str, *, timeout: float = 30, name: str | None = None
    ) -> Self:
        """Use the REMOTE projects-read grant of the unlocked LOCAL agent."""
        session = OperatorSession(remote_alias(alias), timeout)
        return cls(
            await finish_worker(
                lambda: NativeBackend.login(session, timeout, _name(name)),
                abandon=NativeBackend.close,
            )
        )

    @classmethod
    async def native(
        cls, session: NativeSession, *, timeout: float = 30, name: str | None = None
    ) -> Self:
        """Log in with a trusted host's `blockether.vis._backend._native_auth.Session`."""
        backend = await finish_worker(
            lambda: NativeBackend.login(session, timeout, _name(name)),
            abandon=NativeBackend.close,
        )
        return cls(backend)

    async def renew(self) -> Self:
        """Rotate this native session and return a client for the new generation."""
        backend = await finish_worker(
            self._native_backend().renew, abandon=NativeBackend.close
        )
        return type(self)(backend)

    async def logout(self) -> None:
        """Revoke this native client's generation and release its resources."""
        self._native_backend()
        await self.close()

    def __init__(self, backend: GatewayBackend | NativeBackend) -> None:
        super().__init__(backend)
        self.routes: AsyncRoutes = AsyncRoutes(self)
        backend._sdk_routes = self.routes
        self._context: AbstractAsyncContextManager[Self] | None = None
        backend._apump = self._apump

    def session(self, sid: str) -> AsyncSessionScope:
        """Select a session without changing this connection or its ambient context."""
        check_session(sid)
        return AsyncSessionScope(AsyncTools(self.routes, sid))

    async def _apump(self, session: str, pending: Response | None = None) -> None:
        from blockether.vis._agent import _apump

        await _apump(self, session, pending)

    async def proxy(self) -> _proxy.GatewayProxy | None:
        """Read the forward proxy settings, or return None when it is off."""
        backend = self._proxy_backend()
        await backend.aconnect()
        return _proxy.from_origin(
            await self.routes.get_proxy(), origin=backend._url, token=backend._token
        )

    async def _arequest(
        self, method: str, route: str, **options: Unpack[CallOptions]
    ) -> Response:
        return await self._backend.arequest(method, route, **options)

    async def connect(self) -> Self:
        """Connect once without blocking the event loop and return this client."""
        await self._backend.aconnect()
        return self

    async def close(self) -> None:
        """Release this transport; a current native client logs out."""
        backend = self._backend
        if isinstance(backend, GatewayBackend):
            for ident in tuple(backend._views):
                await _aclose_view(backend, ident)
        await backend.aclose()

    async def aclose(self) -> None:
        """Release resources. This is the same as `await close()`."""
        await self.close()

    async def shutdown(self) -> bool:
        """Stop the shared local gateway without deleting its sessions."""
        backend, service = self._local_backend()
        for ident in tuple(backend._views):
            await _aclose_view(backend, ident)
        return await backend.ashutdown(service)

    @asynccontextmanager
    async def bind(
        self, *, session: object = _UNSET, extension: object = _UNSET
    ) -> AsyncIterator[Self]:
        """Bind or narrow this client for one task. Reset on exit or cancellation."""
        with _binding.bind(self._narrow(session, extension)):
            yield self

    async def __aenter__(self) -> Self:
        if self._context is not None:
            raise RuntimeError("use client.bind() to nest a client context")
        try:
            await self.connect()
        except BaseException:
            await self.close()
            raise
        self._context = self.bind()
        return await self._context.__aenter__()

    async def __aexit__(
        self,
        kind: type[BaseException] | None,
        error: BaseException | None,
        trace: TracebackType | None,
    ) -> None:
        try:
            assert self._context is not None
            await self._context.__aexit__(kind, error, trace)
        finally:
            self._context = None
            await self.close()
