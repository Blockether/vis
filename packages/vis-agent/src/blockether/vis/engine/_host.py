"""Session API for a Python extension, through the door of its Vis host.

The host serves each request in its own process, without a port, token or child
process. It allows session, turn, Council, subagent and model routes. It refuses a
change to a session that the extension does not own, and it records the extension
as the origin of each session that the extension creates.
"""

from __future__ import annotations

import json
from collections.abc import Callable
from functools import cached_property
from os import PathLike
from pathlib import PurePosixPath
from typing import Any, BinaryIO, Self, Unpack, cast

from . import types as _types
from ._client import (
    EngineClient,
    ExtensionModels,
    ExtensionSession,
    GatewayError,
    JobEvents,
    ProtocolError,
    SessionOptions,
    SessionPollingEvents,
    SessionStreamOptions,
    StreamOptions,
    TransportError,
    _Sessions,
)
from ._local import (
    _envelope,
    _LocalJobEvents,
    _LocalSession,
    _Reply,
    _reply,
    _request_frame,
)
from ._routes import Query


class HostLayer(EngineClient):
    """Client that sends each SDK request through an extension host door.

    `call` takes one JSON request frame and returns one JSON reply envelope. The
    extension module creates this client; an extension does not construct it.
    Responses follow the gateway contract. Refusals raise `GatewayError`, and
    a host without a gateway raises `TransportError`. Events use polling.

    The host serves each request to its end. `timeout` does not stop one request,
    because the host cannot abandon a change that it started. A wait, such as
    `Turn.wait`, checks its deadline between two requests. The deadline of the
    callback limits the whole work.
    """

    def __init__(
        self,
        call: Callable[[str], str],
        *,
        timeout: float = 30,
        read_session: Callable[[dict], Any] | None = None,
        bound_session: Callable[[], str | None] | None = None,
    ) -> None:
        super().__init__(timeout=timeout)
        self._call = call
        self._read_session = read_session
        self._bound = bound_session

    def _inspect_session(
        self, session_id: str | None, query: dict
    ) -> _types.SessionInspect:
        """Read a session view through the host, as the sandbox reads it.

        The host also takes a prefix or a `vis_session_id#<uuid>` marker, and without
        `session_id` it reads the bound session.
        """
        if self._read_session is None:
            return super()._inspect_session(session_id, query)
        keys = ("view", "turn", "iteration", "block", "offset", "limit", "search")
        options = {"target": None if session_id is None else str(session_id)}
        answer = self._read_session({**options, **{k: query.get(k) for k in keys}})
        # The gateway route refuses these two answers, so both paths raise the same error.
        if not isinstance(answer, dict) or answer.get("session") is None:
            raise GatewayError(404, "session-not-found")
        if answer.get("error"):
            raise GatewayError(400, "invalid-request")
        return cast(_types.SessionInspect, answer)

    def connect(self) -> Self:
        """Return this layer. The host is already running."""
        if self._closed:
            raise TransportError("host layer is closed")
        return self

    def close(self) -> None:
        """Stop new requests through this layer. Sessions continue."""
        self._closed = True
        self._clear_client_extensions()

    def _session_options(self, project: str | PathLike[str] = ".") -> SessionOptions:
        """Prepare an app-channel session for an absolute path on the host machine."""
        path = PurePosixPath(project)
        if not path.is_absolute():
            raise ValueError("project must be an absolute path on the host machine")
        return {"root": str(path), "channel": "app"}

    def _session(self, session_id: str) -> _LocalSession:
        return _LocalSession(self, session_id)

    @cached_property
    def extension_sessions(self) -> ExtensionSessions:
        return ExtensionSessions(self)

    @cached_property
    def extension_models(self) -> ExtensionModels:
        return ExtensionModels(self)

    def _job_events(
        self,
        route: str,
        job_id: str,
        event_name: str,
        snapshot: Callable[[], _types.VoiceJob] | None,
        **options: Unpack[StreamOptions],
    ) -> JobEvents:
        return _LocalJobEvents(self, route, job_id, event_name, snapshot, **options)

    def _ensure_client_lease(self, *, pid: int | None = None) -> str:
        raise TransportError(
            "client extensions are not available through the extension host"
        )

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
        if self._closed:
            raise TransportError("host layer is closed")
        frame = _request_frame(method, route, query=query, body=body, content=content)
        # `timeout` is not sent: the host runs the request to its end.
        try:
            text = self._call(json.dumps(frame, allow_nan=False))
        except RuntimeError as error:
            raise TransportError(str(error)) from None
        try:
            reply = json.loads(text)
        except (ValueError, TypeError):
            raise ProtocolError("malformed host reply") from None
        return _reply(*_envelope(reply, "host reply"))


class _HostSession(ExtensionSession):
    """Read extension session events by polling the host."""

    __slots__ = ()

    def events(self, **options: Unpack[SessionStreamOptions]) -> SessionPollingEvents:
        """Return a polling stream of this session's events."""
        return SessionPollingEvents(self, **options)


class ExtensionSessions(_Sessions[ExtensionSession]):
    """Sessions that the host gives to an extension."""

    def _make_handle(self, session_id: str) -> ExtensionSession:
        return _HostSession(self._client, session_id)
