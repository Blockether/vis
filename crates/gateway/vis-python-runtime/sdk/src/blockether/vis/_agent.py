"""Run an agent in one session, with optional script-owned extensions."""

from __future__ import annotations

import asyncio
import time
from collections.abc import Awaitable, Iterable, Iterator, Mapping
from contextlib import contextmanager
from dataclasses import replace
from os import PathLike
from typing import TYPE_CHECKING, Any, Generic, Self, TypeVar, cast, overload

from blockether.vis import Session, _binding, aio, errors
from blockether.vis._backend._callbacks import ClientExtensions
from blockether.vis._backend._routes import RouteBackend, RouteRequest
from blockether.vis._backend._streams import (
    _TURN_TERMINAL_EVENTS,
    _TURN_WAIT_EVENT_REASONS,
    _WAIT_TIMEOUT,
    _AsyncStream,
    _Replay,
    _SyncStream,
)
from blockether.vis._backend._transport import (
    _TURN_SETTLED_STATUSES,
    Event,
    Response,
    _duration,
    _field,
)
from blockether.vis._binding import Binding
from blockether.vis._client import AsyncClient, Client
from blockether.vis._declare import Extension
from blockether.vis._ops import mirror_class
from blockether.vis._wire import JSONValue
from blockether.vis.types import TurnRecord

if TYPE_CHECKING:
    from blockether.vis._structured import ResponseModel
    from blockether.vis.types import ClientCallsCallsItem
else:
    ResponseModel = TypeVar("ResponseModel")


@contextmanager
def _callback(
    binding: Binding, extensions: ClientExtensions, call: Any
) -> Iterator[None]:
    if not isinstance(call, Mapping):
        raise errors.ProtocolError("invalid client extension call")
    extension = extensions._owners.get(call.get("name"))
    tools = {
        symbol["name"]: extensions._functions[symbol["name"]]
        for declaration in extensions.manifest
        for symbol in declaration["symbols"]
    }
    local_call = {**call, "_attachments": [], "_tools": tools}
    with _binding.bind(replace(binding, extension=extension, call=local_call)):
        yield


def _calls(wire: Any) -> list[ClientCallsCallsItem]:
    if (
        not isinstance(wire, dict)
        or set(wire) != {"calls"}
        or not isinstance(wire["calls"], list)
        or len(wire["calls"]) > 64
    ):
        raise errors.ProtocolError("invalid client extension call batch")
    return wire["calls"]


def _gone(error: errors.GatewayError) -> bool:
    return error.status == 410 and error.code == "client_call_gone"


def _result_too_large(error: errors.GatewayError) -> bool:
    return error.status == 413 and error.code == "client_call_result_limit"


_CALL_RESULT = "/v1/sessions/:sid/client-calls/:call_id/result"


def _pump(client: Client, sid: str, pending: Response | None = None) -> None:
    extensions = client._backend._client_extensions.get(sid)
    if extensions is None or extensions._draining:
        return
    extensions._draining = True
    try:
        with client.bind(session=sid):
            binding = _binding.get("sync")
            wire = (
                pending.json()
                if pending is not None
                else client.routes.get_session_client_calls(sid)
            )
            for call in _calls(wire):
                with _callback(binding, extensions, call):
                    receipt = extensions.dispatch(call)
                path = {"sid": sid, "call_id": call["id"]}
                try:
                    client._backend.request(
                        "POST", _CALL_RESULT, path=path, body=receipt
                    )
                except errors.GatewayError as error:
                    if _result_too_large(error):
                        bounded = extensions._replace_oversized_receipt(call["id"])
                        try:
                            client._backend.request(
                                "POST", _CALL_RESULT, path=path, body=bounded
                            )
                        except errors.GatewayError as retry:
                            if not _gone(retry):
                                raise
                    elif not _gone(error):
                        raise
    finally:
        extensions._draining = False


async def _apump(
    client: AsyncClient, sid: str, pending: Response | None = None
) -> None:
    extensions = client._backend._client_extensions.get(sid)
    if extensions is None or extensions._draining:
        return
    extensions._draining = True
    try:
        async with client.bind(session=sid):
            binding = _binding.get("async")
            wire = (
                pending.json()
                if pending is not None
                else await client.routes.get_session_client_calls(sid)
            )
            for call in _calls(wire):
                with _callback(binding, extensions, call):
                    receipt = await extensions.adispatch(call)
                path = {"sid": sid, "call_id": call["id"]}
                try:
                    await client._backend.arequest(
                        "POST", _CALL_RESULT, path=path, body=receipt
                    )
                except errors.GatewayError as error:
                    if _result_too_large(error):
                        bounded = extensions._replace_oversized_receipt(call["id"])
                        try:
                            await client._backend.arequest(
                                "POST", _CALL_RESULT, path=path, body=bounded
                            )
                        except errors.GatewayError as retry:
                            if not _gone(retry):
                                raise
                    elif not _gone(error):
                        raise
    finally:
        extensions._draining = False


class _TurnWait:
    def __init__(self, turn_id: str, timeout: float) -> None:
        self.turn_id = turn_id
        self.deadline = time.monotonic() + _duration(timeout)
        self._first_ready = True

    def remaining(self) -> float:
        remaining = self.deadline - time.monotonic()
        if remaining <= 0:
            raise errors.VisTimeout(_WAIT_TIMEOUT)
        return remaining

    @staticmethod
    def settled(record: TurnRecord) -> bool:
        return _field(record, "status", str) in _TURN_SETTLED_STATUSES

    def repair(self, event: Event, cursor: int) -> bool:
        if event.type == "subscription.ready":
            repair = not self._first_ready or event.cursor != cursor
            self._first_ready = False
            return repair
        reason = _TURN_WAIT_EVENT_REASONS.get(event.type)
        own = event.turn_id == self.turn_id
        if reason == "session-deleted" or (own and reason == "turn-deleted"):
            raise errors.GatewayError(404, reason)
        return (event.type == "event.elided" and (own or event.turn_id is None)) or (
            own and (reason == "sent" or event.type in _TURN_TERMINAL_EVENTS)
        )


class _Turn:
    def __init__(
        self,
        backend: RouteBackend,
        session: Session,
        ident: str,
        cursor: int | None,
        binding: _binding.Binding,
    ) -> None:
        self._backend = backend
        self._binding = binding
        self.session = session
        self.id = ident
        self.cursor = cursor

    @property
    def _path(self) -> dict[str, str]:
        return {"sid": self.session.id, "tid": self.id}

    @property
    def _attach_head(self) -> RouteRequest:
        return RouteRequest(
            "GET",
            "/v1/sessions/:sid",
            {"sid": self.session.id},
            {"include": "queued"},
            None,
        )

    @staticmethod
    def _head_cursor(reply: Any) -> int:
        return _field(_field(reply, "attach", dict), "cursor", int)

    def _events(self, cursor: int, wait: _TurnWait) -> dict[str, Any]:
        args = {
            "self": {"id": self.session.id},
            "cursor": cursor,
            "_deadline": wait.deadline,
        }
        return {**args, "_replay": _Replay("Session.events", args)}


class Turn(_Turn):
    """A submitted turn with a synchronous result API."""

    def read(self, *, timeout: float | None = None) -> TurnRecord:
        """Read the current result and service pending callbacks."""
        return self._backend._request(
            "GET", "/v1/sessions/:sid/turns/:tid", self._path, {}, None, timeout
        )

    def cancel(self) -> Any:
        """Request cancellation of this turn."""
        return self._backend._request(
            "POST", "/v1/sessions/:sid/turns/:tid/cancel", self._path, {}, None, None
        )

    def wait(self, *, timeout: float = 300) -> TurnRecord:
        """Wait for settlement. A timeout does not cancel this turn."""
        wait = _TurnWait(self.id, timeout)
        try:
            cursor = self.cursor
            if cursor is None:
                cursor = self._head_cursor(
                    self._backend._request(*self._attach_head, wait.remaining())
                )
            record = self.read(timeout=wait.remaining())
            if wait.settled(record):
                return record
            args = self._events(cursor, wait)
            stream = _SyncStream(
                self._backend.stream("Session.events", args, self._binding),
                args["_replay"],
                getattr(self._backend, "_streams", None),
            )
            with stream:
                for event in stream:
                    if wait.repair(event, cursor):
                        record = self.read(timeout=wait.remaining())
                        if wait.settled(record):
                            return record
        except errors.VisTimeout:
            raise errors.VisTimeout(_WAIT_TIMEOUT) from None
        raise errors.TransportError("event stream ended before the turn")


class AsyncTurn(_Turn):
    """A submitted turn with an asynchronous result API."""

    async def read(self, *, timeout: float | None = None) -> TurnRecord:
        """Read the current result and service pending callbacks."""
        return await self._backend._arequest(
            "GET", "/v1/sessions/:sid/turns/:tid", self._path, {}, None, timeout
        )

    async def cancel(self) -> Any:
        """Request cancellation of this turn."""
        return await self._backend._arequest(
            "POST", "/v1/sessions/:sid/turns/:tid/cancel", self._path, {}, None, None
        )

    async def wait(self, *, timeout: float = 300) -> TurnRecord:
        """Wait for settlement without blocking the event loop."""
        wait = _TurnWait(self.id, timeout)
        try:
            cursor = self.cursor
            if cursor is None:
                cursor = self._head_cursor(
                    await self._backend._arequest(*self._attach_head, wait.remaining())
                )
            record = await self.read(timeout=wait.remaining())
            if wait.settled(record):
                return record
            args = self._events(cursor, wait)
            stream = _AsyncStream(
                self._backend.astream("Session.events", args, self._binding),
                args["_replay"],
                getattr(self._backend, "_streams", None),
            )
            async with stream:
                async for event in stream:
                    if wait.repair(event, cursor):
                        record = await self.read(timeout=wait.remaining())
                        if wait.settled(record):
                            return record
        except errors.VisTimeout:
            raise errors.VisTimeout(_WAIT_TIMEOUT) from None
        raise errors.TransportError("event stream ended before the turn")


def _turn_handle(
    backend: RouteBackend,
    session_id: str,
    result: Any,
    cursor: int | None,
    binding: Binding,
) -> Turn | AsyncTurn:
    cls, turn = (
        (mirror_class(Session), AsyncTurn)
        if binding.flavor == "async"
        else (Session, Turn)
    )
    bound = replace(binding, session_id=session_id, extension=None, call=None)
    return turn(
        backend,
        cls._from_wire({"id": session_id, "session_id": session_id}, bound),
        _field(result, "turn_id", str),
        cursor,
        bound,
    )


_Client = TypeVar("_Client", Client, AsyncClient)
_Session = TypeVar("_Session", Session, aio.Session)


class _Agent(Generic[_Client, _Session]):
    _client_class: type[_Client]
    client: _Client
    _session: _Session | None

    def _prepare(
        self,
        project: str | PathLike[str],
        client: _Client | None,
        extensions: Iterable[Extension],
        tools: Iterable[str] | None,
        provider: str | None,
        model: str | None,
    ) -> None:
        if client is not None and not isinstance(client, self._client_class):
            raise TypeError(f"client must be a {self._client_class.__name__}")
        self._extensions = ClientExtensions(extensions)
        self._owns_client = client is None
        if tools is not None:
            if isinstance(tools, str):
                raise TypeError("tools must be an iterable of tool names")
            tools = list(tools)
            if not all(isinstance(name, str) for name in tools):
                raise TypeError("tools must be an iterable of tool names")
        self.client = client if client is not None else self._client_class.local()
        options = self.client._backend.session_options(project)
        self.project: str = options["root"]
        self._options: dict[str, JSONValue] = {"root": self.project}
        if "channel" in options:
            self._options["channel"] = options["channel"]
        if tools is not None:
            self._options["tools"] = list(tools)
        if provider is not None:
            self._options["provider"] = provider
        if model is not None:
            self._options["model"] = model
        if self._extensions.manifest:
            self._options["client_extensions"] = {
                "extensions": self._extensions.manifest
            }
        self._closed = False
        self._session = None

    def _cleanup(self) -> None:
        if self._session is not None:
            self.client._backend._client_extensions.pop(self._session.id, None)
        self._extensions.clear()

    @staticmethod
    def _require_client_extensions(enabled: bool) -> None:
        if not enabled:
            raise errors.NotSupported(
                "this gateway does not support client extensions on session creation"
            )

    def _record(self, cls: type[_Session], raw: Any) -> _Session:
        ident = _field(raw, "id", str)
        binding = replace(self.client._binding, session_id=ident)
        return cls._from_wire({**raw, "session_id": ident}, binding)


class Agent(_Agent[Client, Session]):
    """Run requests in one session. Without a client, it uses `Client.local()`."""

    _client_class = Client

    def __init__(
        self,
        project: str | PathLike[str] = ".",
        *,
        client: Client | None = None,
        extensions: Iterable[Extension] = (),
        tools: Iterable[str] | None = None,
        provider: str | None = None,
        model: str | None = None,
    ) -> None:
        self._prepare(project, client, extensions, tools, provider, model)

    @property
    def session(self) -> Session:
        """Create the session when it is first used."""
        if self._closed:
            raise errors.TransportError("agent is closed")
        if self._session is None:
            try:
                if self._extensions.manifest:
                    features = self.client.connect()._backend._protocol_features
                    flag = "session_create_client_extensions"
                    self._require_client_extensions(
                        self.client.routes.get_capabilities().get(flag) is True
                        if features is None
                        else flag in features
                    )
                raw = self.client.routes.post_sessions(
                    body=self._options,
                    timeout=self.client._backend.session_timeout(None),
                )
                self._session = self._record(Session, raw)
                if self._extensions.manifest:
                    self.client._backend._client_extensions[self._session.id] = (
                        self._extensions
                    )
            except BaseException:
                try:
                    self.close()
                except Exception:
                    pass
                raise
        return self._session

    def send(self, request: str, **options: Any) -> Turn:
        """Submit a turn without waiting for its answer."""
        return self.session.send(request, **options)

    @overload
    def run(
        self,
        request: str,
        *,
        timeout: float = 300,
        response_model: None = None,
        max_corrections: int = 2,
        **options: Any,
    ) -> TurnRecord: ...

    @overload
    def run(
        self,
        request: str,
        *,
        timeout: float = 300,
        response_model: type[ResponseModel],
        max_corrections: int = 2,
        **options: Any,
    ) -> ResponseModel: ...

    @overload
    def run(
        self,
        request: str,
        *,
        timeout: float = 300,
        response_model: type[ResponseModel] | None,
        max_corrections: int = 2,
        **options: Any,
    ) -> TurnRecord | ResponseModel: ...

    def run(
        self,
        request: str,
        *,
        timeout: float = 300,
        response_model: type[ResponseModel] | None = None,
        max_corrections: int = 2,
        **options: Any,
    ) -> TurnRecord | ResponseModel:
        """Submit a turn and wait for its answer."""
        return self.session.run(
            request,
            timeout=timeout,
            response_model=response_model,
            max_corrections=max_corrections,
            **options,
        )

    def close(self) -> None:
        """Detach the extensions and close only an owned client."""
        if self._closed:
            return
        self._closed = True
        try:
            if (
                self._session is not None
                and self._extensions.manifest
                and not self.client._backend._closed
            ):
                self.client.routes.delete_session_client_extensions(self._session.id)
        finally:
            try:
                for stream in tuple(getattr(self._session, "_event_streams", ())):
                    stream.close()
            finally:
                self._cleanup()
                if self._owns_client:
                    self.client.close()

    def __enter__(self) -> Self:
        _ = self.session
        return self

    def __exit__(self, *exc: object) -> None:
        self.close()


class AsyncAgent(_Agent[AsyncClient, aio.Session]):
    """Run requests in one session with an asynchronous client."""

    _client_class = AsyncClient

    def __init__(
        self,
        project: str | PathLike[str] = ".",
        *,
        client: AsyncClient | None = None,
        extensions: Iterable[Extension] = (),
        tools: Iterable[str] | None = None,
        provider: str | None = None,
        model: str | None = None,
    ) -> None:
        self._prepare(project, client, extensions, tools, provider, model)
        self._session_lock = asyncio.Lock()

    @property
    def session(self) -> Awaitable[aio.Session]:
        """Await the session. Concurrent access creates it only once."""
        return self._get_session()

    async def _get_session(self) -> aio.Session:
        async with self._session_lock:
            if self._closed:
                raise errors.TransportError("agent is closed")
            if self._session is None:
                try:
                    routes: Any = (
                        self.client.routes
                    )  # Async methods are generated from Routes.
                    if self._extensions.manifest:
                        features = (
                            await self.client.connect()
                        )._backend._protocol_features
                        flag = "session_create_client_extensions"
                        self._require_client_extensions(
                            (await routes.get_capabilities()).get(flag) is True
                            if features is None
                            else flag in features
                        )
                    raw = await routes.post_sessions(
                        body=self._options,
                        timeout=self.client._backend.session_timeout(None),
                    )
                    self._session = self._record(aio.Session, raw)
                    if self._extensions.manifest:
                        self.client._backend._client_extensions[self._session.id] = (
                            self._extensions
                        )
                except BaseException:
                    try:
                        await self._close()
                    except Exception:
                        pass
                    raise
            return self._session

    async def send(self, request: str, **options: Any) -> AsyncTurn:
        """Submit a turn without waiting for its answer."""
        return await (await self.session).send(request, **options)

    @overload
    async def run(
        self,
        request: str,
        *,
        timeout: float = 300,
        response_model: None = None,
        max_corrections: int = 2,
        **options: Any,
    ) -> TurnRecord: ...

    @overload
    async def run(
        self,
        request: str,
        *,
        timeout: float = 300,
        response_model: type[ResponseModel],
        max_corrections: int = 2,
        **options: Any,
    ) -> ResponseModel: ...

    @overload
    async def run(
        self,
        request: str,
        *,
        timeout: float = 300,
        response_model: type[ResponseModel] | None,
        max_corrections: int = 2,
        **options: Any,
    ) -> TurnRecord | ResponseModel: ...

    async def run(
        self,
        request: str,
        *,
        timeout: float = 300,
        response_model: type[ResponseModel] | None = None,
        max_corrections: int = 2,
        **options: Any,
    ) -> TurnRecord | ResponseModel:
        """Submit a turn and wait for its answer without blocking the event loop."""
        return await (await self.session).run(
            request,
            timeout=timeout,
            response_model=response_model,
            max_corrections=max_corrections,
            **options,
        )

    async def close(self) -> None:
        """Detach the extensions and close only an owned client."""
        async with self._session_lock:
            await self._close()

    async def _close(self) -> None:
        if self._closed:
            return
        self._closed = True
        try:
            if (
                self._session is not None
                and self._extensions.manifest
                and not self.client._backend._closed
            ):
                routes: Any = self.client.routes
                await routes.delete_session_client_extensions(self._session.id)
        finally:
            try:
                streams = cast(
                    "Iterable[_AsyncStream]",
                    getattr(self._session, "_event_streams", ()),
                )
                for stream in tuple(streams):
                    await stream.aclose()
            finally:
                self._cleanup()
                if self._owns_client:
                    await self.client.close()

    async def __aenter__(self) -> Self:
        await self.session
        return self

    async def __aexit__(self, *exc: object) -> None:
        await self.close()
