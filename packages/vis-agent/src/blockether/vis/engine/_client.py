"""Shared engine session API and explicit HTTP gateway transport.

EngineClient owns the session API without choosing a transport. Its `routes`
object, from `_routes.py`, holds one method for each gateway route.
GatewayClient adds authenticated HTTP, leases and bounded SSE. A timeout never
means that a submitted mutation was rolled back.
"""

from __future__ import annotations

import asyncio
import builtins
import gzip
import http.client
import ipaddress
import json
import math
import re
import socket
import threading
import time
import uuid
import zlib
from abc import ABC, abstractmethod
from collections.abc import Callable, Generator, Iterable, Mapping
from concurrent.futures import ThreadPoolExecutor
from dataclasses import dataclass, field
from email.message import Message
from functools import cached_property
from os import PathLike
from pathlib import PurePosixPath
from types import MappingProxyType
from typing import (
    IO,
    TYPE_CHECKING,
    Any,
    BinaryIO,
    Generic,
    NotRequired,
    Protocol,
    Self,
    TypedDict,
    TypeVar,
    Unpack,
    cast,
    overload,
)
from urllib.error import HTTPError, URLError
from urllib.parse import quote, urlencode, urlsplit
from urllib.request import HTTPRedirectHandler, Request, build_opener

from blockether.vis._contracts import definition, schema, validate
from blockether.vis._wire import _LazyModule
from blockether.vis.activity import ActivityProjection
from blockether.vis.engine import _proxy, _types
from blockether.vis.engine._groups import SessionGroup
from blockether.vis.engine._models import Model, SessionModel
from blockether.vis.engine._proxy import GatewayProxy
from blockether.vis.engine._routes import Query, Routes
from blockether.vis.engine._types import JSONValue as JSONValue
from blockether.vis.engine._views import (
    EVENT_DEFINITIONS,
    InputViewRecord,
    LiveViewRecord,
    ViewEvent,
)

from . import _agent

if TYPE_CHECKING:
    from blockether.vis import extension as _extension

    from . import _council, _sounds, _speech

if TYPE_CHECKING:
    from ._types import StreamEvent
else:
    _extension = _LazyModule("blockether.vis.extension")


class _ResponseHeaders(Protocol):
    @property
    def headers(self) -> Message: ...


class _WholeResponse(_ResponseHeaders, Protocol):
    @property
    def status(self) -> int: ...

    def read(self) -> bytes: ...

    def __enter__(self) -> Self: ...

    def __exit__(self, *args: object) -> None: ...


class _BinaryResponse(_WholeResponse, Protocol):
    def read(self, size: int = -1) -> bytes: ...

    def read1(self, size: int) -> bytes: ...

    def readline(self, limit: int) -> bytes: ...

    def close(self) -> None: ...


class _SessionTransportOptions(TypedDict, total=False):
    query: Query
    body: object
    content: bytes | BinaryIO | None
    timeout: float | None


class _SessionRequestOptions(_SessionTransportOptions, total=False):
    path: Mapping[str, object]


class _TransportOptions(TypedDict, total=False):
    query: Query | None
    body: object
    content: bytes | BinaryIO | None
    timeout: float | None


class _UploadOptions(TypedDict, total=False):
    upload_sha256: str | None
    upload_length: int | None


class _RequestOptions(_TransportOptions, _UploadOptions):
    pass


class _StreamOptions(TypedDict, total=False):
    reconnects: int
    retry_delay: float
    idle_timeout: float | None


class _SessionStreamOptions(_StreamOptions, total=False):
    cursor: int


class SessionOptions(TypedDict):
    """The session creation options of a project, from `Sessions.options`.

    Give them to `Sessions.create` with `**`. `root` is the folder that the
    session works in. `channel` names the kind of client.
    """

    root: str
    channel: NotRequired[str]


_PROTOCOL = definition("gateway", "handshake")["properties"]["protocol"]["const"]
_MIN_GATEWAY = definition("gateway", "handshake")["properties"]["min_gateway"]["const"]
_ROUTES = schema("gateway")["x-vis-routes"]
_LEASE_POLICY = schema("gateway")["x-vis-client-lease"]
_MAX_DECISION_ARCHIVE = definition("gateway", "decision_archive_bytes")["maximum"]
_SESSION_EVENT_VARIANTS = definition("gateway", "session_event_type")["oneOf"]
_TURN_TERMINAL_EVENTS = frozenset(
    branch["const"]
    for branch in _SESSION_EVENT_VARIANTS
    if branch.get("x-vis-turn-terminal")
)
_TURN_WAIT_EVENT_REASONS = {
    branch["const"]: branch["x-vis-turn-wait-end"]
    for branch in _SESSION_EVENT_VARIANTS
    if "x-vis-turn-wait-end" in branch
}
_JOB_EVENTS = {
    branch["x-vis-direction"]: branch["const"]
    for branch in definition("gateway", "job_event_type")["oneOf"]
}
# A polling stream waits this long after a page with an event, and doubles the
# wait after each quiet page up to the maximum.
_POLL_MIN_SECONDS = 0.1
_POLL_MAX_SECONDS = 1.0
_TURN_SETTLED_STATUSES = frozenset(
    definition("gateway", "turn_execution_terminal_status")["enum"]
) | frozenset(
    status
    for variant in definition("gateway", "turn_settled_status")["oneOf"]
    for status in variant.get("enum", ())
)


class TransportError(RuntimeError):
    """Connection failed or the client has been closed."""


class VisTimeout(TransportError):
    """Deadline expired. The remote operation can still be running."""


class ProtocolError(TransportError):
    """Peer is incompatible or returned malformed protocol data."""


class GatewayError(RuntimeError):
    """HTTP failure with a safe code, never the gateway's free-form message.

    Decision input-limit errors also expose ``input_tokens`` and ``max_input_tokens``.
    These are ``None`` when the gateway does not supply valid numeric diagnostics.
    """

    def __init__(
        self,
        status: int,
        code: str,
        *,
        input_tokens: int | None = None,
        max_input_tokens: int | None = None,
    ) -> None:
        self.status = status
        self.code = code
        self.input_tokens = input_tokens
        self.max_input_tokens = max_input_tokens
        message = f"Gateway HTTP {status} ({code})"
        if code == "input-too-long":
            if input_tokens is not None and max_input_tokens is not None:
                message += (
                    f": Decision input has {input_tokens} tokens; "
                    f"the per-question limit is {max_input_tokens}."
                )
            else:
                message += ": Decision input exceeds the per-question token limit."
            message += (
                " Shorten the state, question instructions or criteria."
                " Input is not truncated."
            )
        super().__init__(message)


class _NoRedirect(HTTPRedirectHandler):
    def redirect_request(
        self,
        req: Request,
        fp: IO[bytes],
        code: int,
        msg: str,
        headers: Message,
        newurl: str,
    ) -> None:
        return None


_REFUSAL_REASON = re.compile(r"[a-z][a-z0-9_]{0,63}")


def _gateway_error(
    status: int, content: bytes, token: str | None = None
) -> GatewayError:
    """Decode the shared error envelope without exposing its message or credentials."""
    code = "http_error"
    counts = {}
    try:
        body = json.loads(content)
        error = body.get("error")
        if isinstance(error, dict) and isinstance(error.get("type"), str):
            code = error["type"]
            if token and token in code:
                code = "http_error"
            if code == "input-too-long":
                validate("gateway", "error_response", {"error": error})
                counts = {
                    key: int(error[key])
                    for key in ("input_tokens", "max_input_tokens")
                    if key in error and not (token and token in str(int(error[key])))
                }
        elif body.get("is_accepted") is False:
            # A refused view action answers its outcome. Its reason is a closed token.
            reason = body.get("reason")
            if isinstance(reason, str) and _REFUSAL_REASON.fullmatch(reason):
                if not (token and token in reason):
                    code = reason
    except (ValueError, AttributeError):
        pass
    return GatewayError(status, code, **counts)


# A smaller JSON body costs more to compress than it saves.
_GZIP_MIN_BYTES = 1024


def _is_loopback(host: str) -> bool:
    """Tell if a gateway host is this machine, where compression saves nothing."""
    if host == "localhost":
        return True
    try:
        return ipaddress.ip_address(host).is_loopback
    except ValueError:
        return False


def _inflated(content: bytes, limit: int) -> bytes:
    """Give at most `limit` plain bytes of a gzip body that can be cut short."""
    try:
        return zlib.decompressobj(31).decompress(content, limit)
    except zlib.error:
        return b""


class _Inflated:
    """One whole gzip answer, read as its plain bytes."""

    def __init__(self, raw: _BinaryResponse) -> None:
        self._raw = raw
        self.status = raw.status
        self.headers = raw.headers
        del self.headers["Content-Encoding"]
        del self.headers["Content-Length"]

    def __enter__(self) -> Self:
        return self

    def __exit__(self, *args: object) -> None:
        self._raw.close()

    def read(self) -> bytes:
        try:
            return gzip.decompress(self._raw.read())
        except (EOFError, zlib.error):
            raise OSError("gzip answer cut short") from None


class _InflatedLines:
    """The lines of one gzip event stream, each given when the gateway flushes it."""

    def __init__(self, raw: _BinaryResponse) -> None:
        self._raw = raw
        self._inflate = zlib.decompressobj(31)
        self._plain = bytearray()

    def readline(self, limit: int) -> bytes:
        while True:
            end = self._plain.find(b"\n", 0, limit)
            if end >= 0 or len(self._plain) >= limit:
                size = end + 1 if end >= 0 else limit
                line = bytes(self._plain[:size])
                del self._plain[:size]
                return line
            # read1 returns the bytes that are there; it does not wait for more.
            packed = self._inflate.unconsumed_tail or self._raw.read1(8192)
            if not packed:
                line = bytes(self._plain)
                self._plain.clear()
                return line
            try:
                self._plain += self._inflate.decompress(packed, limit)
            except zlib.error:
                raise OSError("gzip event stream is damaged") from None


def _duration(value: float) -> float:
    if not math.isfinite(value) or value <= 0:
        raise ValueError("timeout must be positive and finite")
    return value


def _segment(value: Any) -> str:
    value = str(value)
    if not value or value in {".", ".."}:
        raise ValueError("path identifiers must be nonempty, non-dot segments")
    return quote(value, safe="")


def _response_socket(raw: object) -> socket.socket | None:
    """Answer the socket of an open HTTP response, when it has one."""
    return getattr(getattr(getattr(raw, "fp", None), "raw", None), "_sock", None)


def _set_read_timeout(raw: object, seconds: float) -> None:
    """Set the read timeout of an open HTTP response socket, when it has one."""
    sock = _response_socket(raw)
    if sock is not None:
        sock.settimeout(seconds)


def _group_id(group: SessionGroup | str) -> str:
    return group.id if isinstance(group, SessionGroup) else group


def _project_scope(root: str | None, project_id: str | None, id_name: str) -> dict:
    """Name one project by its folder or by its ID, in the field names of a route."""
    if (root is None) == (project_id is None):
        raise ValueError("give root or project_id, not both")
    return {"root": root} if root is not None else {id_name: project_id}


def _group(data: Any) -> SessionGroup:
    try:
        return SessionGroup.from_wire(data)
    except ValueError:
        raise ProtocolError("invalid session group response") from None


def _agent_name(row: Any) -> str:
    """The name of an `agent_name` setting answer."""
    if not isinstance(row, dict) or row.get("id") != "agent_name":
        raise ProtocolError("invalid agent_name setting answer")
    value = row.get("value")
    if not isinstance(value, str) or not value.strip():
        raise ProtocolError("invalid agent_name setting answer")
    return value.strip()


def _machine_name(row: Any) -> str | None:
    """The effective name of a `machine_name` setting answer. Blank is no name."""
    if not isinstance(row, dict) or row.get("id") != "machine_name":
        raise ProtocolError("invalid machine_name setting answer")
    value = row.get("value")
    if value is not None and not isinstance(value, str):
        raise ProtocolError("invalid machine_name setting answer")
    return (value or "").strip() or None


def _field(data: Any, name: str, kind: type) -> Any:
    """Validate a consumed field without reflecting a potentially sensitive body."""
    value = data.get(name) if isinstance(data, dict) else None
    if type(value) is not kind or (kind is str and not value):
        raise ProtocolError(f"invalid response field: {name}")
    if type(value) is int and value < 0:
        raise ProtocolError(f"invalid response field: {name}")
    return value


@dataclass(frozen=True, slots=True)
class Response:
    """Response bytes with their status and headers, before content decoding.

    Returned by binary and transcript APIs. Use `content` directly for files,
    inspect `headers` for their media type, or call `json` for JSON transcripts.
    `json` raises `ProtocolError` for malformed or non-JSON content.
    """

    status: int
    content: bytes
    headers: dict[str, str]

    def json(self) -> Any:
        """Decode `content` as JSON, or raise `ProtocolError` if it is invalid.

        The value has no schema here. Typed routes specify their response shapes
        separately, from the gateway contract.
        """
        try:
            return json.loads(self.content)
        except (ValueError, UnicodeError):
            raise ProtocolError("invalid JSON response") from None


_TASK_EVENT_PAYLOADS = {
    event["const"]: event["x-vis-payload"]
    for event in definition("gateway", "session_event_type")["oneOf"]
    if event.get("x-vis-payload") == "task_event_payload"
}


@dataclass(frozen=True, slots=True)
class Event:
    """Typed envelope that `Events` yields. Payload fields depend on `type`.

    Attributes:
        type: Event name identifying how to interpret the payload.
        session_id: Conversation that emitted the event.
        seq: Sequence number for a journal event, when supplied.
        cursor: Replay position from a subscription control event, when
            supplied.
        turn_id: Request associated with this event, or `None` for session
            events.
        data: Event-specific dictionary. It is not a final turn result by
            itself. A check of `type` gives `data` the typed fields of that
            event type, from the payload schema of the gateway contract.
        activity: Validated activity projection, when this event carries one.
        view: Validated view event, when this event carries one.

    Stream readers validate wire records through `from_wire`. Use `Turn.read` or
    `Turn.wait` for the final result of a request. Do not treat each event as a
    completed response.
    """

    type: str
    session_id: str
    seq: int | None = None
    cursor: int | None = None
    turn_id: str | None = None
    data: Mapping[str, Any] = field(default_factory=dict)
    activity: ActivityProjection | None = None
    view: ViewEvent | None = None

    @classmethod
    def from_wire(cls, value: Any) -> Event:
        """Read an event from the gateway.

        Raise ProtocolError when a required field is missing or a checked field
        or payload is not correct.
        """
        event_type = _field(value, "type", str)
        session_id = _field(value, "session_id", str)
        for name in ("seq", "cursor"):
            if name in value:
                _field(value, name, int)
        turn_id = value.get("turn_id")
        if turn_id is not None:
            _field(value, "turn_id", str)
        if event_type == "subscription.ready":
            _field(value, "cursor", int)
            if "tasks" in value or "tasks_seq" in value:
                try:
                    validate("gateway", "task_list", {"tasks": value.get("tasks")})
                    if _field(value, "tasks_seq", int) < 0 or any(
                        row["session_id"] != session_id for row in value["tasks"]
                    ):
                        raise ValueError("invalid Task snapshot")
                except ValueError:
                    raise ProtocolError("invalid Task snapshot") from None
        else:
            _field(value, "seq", int)
        activity = None
        if event_type == "event.elided":
            try:
                validate("gateway", "event_elided_payload", value)
            except ValueError:
                raise ProtocolError("invalid elision event") from None
        if event_type == "block.activity":
            _field(value, "iteration", int)
            _field(value, "form_index", int)
            try:
                activity = ActivityProjection.from_wire(value.get("activity"))
            except ValueError:
                raise ProtocolError("invalid Activity event") from None
        payload = _TASK_EVENT_PAYLOADS.get(event_type)
        if payload is not None:
            try:
                validate("gateway", payload, {"task": value.get("task")})
                if value["task"]["session_id"] != session_id:
                    raise ValueError("foreign Task")
            except ValueError:
                raise ProtocolError("invalid Task event") from None
        envelope = {"type", "session_id", "seq", "cursor", "turn_id"}
        if activity is not None:
            envelope.add("activity")
        view = None
        if event_type in EVENT_DEFINITIONS:
            view_fields = {"kind", "view_id", "view", "patch", "result", "first_seq"}
            try:
                view = ViewEvent.from_wire(
                    event_type, {k: v for k, v in value.items() if k in view_fields}
                )
            except ValueError:
                raise ProtocolError("invalid View event") from None
            envelope.update(view_fields)
        return cls(
            type=event_type,
            session_id=session_id,
            seq=value.get("seq"),
            cursor=value.get("cursor"),
            turn_id=turn_id,
            data={k: v for k, v in value.items() if k not in envelope},
            activity=activity,
            view=view,
        )


class EngineClient(ABC):
    """Shared session API for local processes and explicit gateway connections.

    Applications normally choose `blockether.vis.engine.StdioEngineClient`,
    `blockether.vis.engine.HttpLocalEngineClient` or
    `blockether.vis.engine.GatewayClient`, then use `sessions.create` to start a
    conversation or `sessions.handle` to attach to an existing session ID. `Agent` wraps
    this API when you only need one conversation.

    `routes` gives one method for each lower-level gateway route. Their `body`
    and `query` values use the gateway's wire schema, not any Python object. For
    ordinary workflows, use `Session` and `Turn` methods. Route failures raise
    `GatewayError`. IO failures and malformed replies raise `TransportError` or
    its subclasses. Mutations are not automatically retried.

    Args:
        timeout: Positive finite transport timeout in seconds. Defaults to 30.
            This is independent of a turn's wait deadline.

    Use each client and its session handles on one calling thread. Two exceptions
    apply to event streams: `close` is safe from any thread, and `async for`
    reads a stream on one worker thread that the stream owns. Context entry
    calls `connect`, and context exit calls `close`. A custom transport
    implements `connect`, `close`, `_session_options` and `_open`. `_open`
    returns a context-managed binary response with status and headers. Path and
    channel defaults belong to the client, not to `Agent`.
    """

    def __init__(self, *, timeout: float = 30) -> None:
        self.timeout: float = _duration(timeout)
        self._lease: str | None = None
        self._closed = False
        self._streams: set[_EventStream] = set()
        self._client_extensions = {}

    @abstractmethod
    def connect(self) -> Self:
        """Connect or start the client. Repeated calls keep the same connection."""

    @abstractmethod
    def close(self) -> None:
        """Release this client's resources without deleting remote sessions."""

    @abstractmethod
    def _session_options(self, project: str | PathLike[str] = ".") -> SessionOptions:
        """Validate a project and return its wire-ready session creation options."""

    @abstractmethod
    def _open(
        self,
        method: str,
        route: str,
        *,
        query: Query | None = None,
        body: object = None,
        content: bytes | BinaryIO | None = None,
        timeout: float | None = None,
    ) -> Any:
        """Run one transport exchange. Do not retry mutations."""

    def _open_whole(
        self, method: str, route: str, **options: Unpack[_RequestOptions]
    ) -> Any:
        """Run one exchange whose answer the caller reads whole, not as a stream."""
        return self._open(method, route, **cast("_TransportOptions", options))

    def _open_events(self, route: str, **options: Unpack[_RequestOptions]) -> Any:
        """Open one event stream. The caller inflates a gzip answer line by line."""
        return self._open("GET", route, **cast("_TransportOptions", options))

    def _ensure_client_lease(self, *, pid: int | None = None) -> str:
        if self._closed:
            raise TransportError("client is closed")
        if self._lease is None:
            body: dict[str, JSONValue] = {"kind": "python-sdk"}
            if pid is not None:
                body["pid"] = pid
            lease = self._request("POST", "/v1/clients", body=body).json()
            client_id: str = _field(lease, "client_id", str)
            self._lease = client_id
        return self._lease

    def __enter__(self) -> Self:
        """Connect and return this client."""
        return self.connect()

    def __exit__(self, *args: object) -> None:
        """Close the client at the end of the `with` block."""
        self.close()

    def _request(
        self,
        method: str,
        route: str,
        *,
        path: Mapping[str, object] | None = None,
        query: Mapping[str, str | int | float | bool | None] = MappingProxyType({}),
        body: object = None,
        content: bytes | BinaryIO | None = None,
        timeout: float | None = None,
        upload_sha256: str | None = None,
        upload_length: int | None = None,
    ) -> Response:
        """Call an SDK route template. Binary responses stay bytes.

        Method, template and path parameter names are checked before network IO.
        Mutations are sent once, including on timeout or ambiguous disconnect.
        """
        entry = next((r for r in _ROUTES if r["path"] == route), None)
        if (
            not entry
            or entry["audience"] != "sdk"
            or method.lower() not in entry["operations"]
        ):
            raise ValueError("not a canonical SDK operation")
        operation = entry["operations"][method.lower()]
        if not isinstance(query, Mapping):
            raise TypeError("query must be a mapping; omit it when no query is needed")
        if operation["response"] == "sse":
            raise ValueError("SSE requires a streaming API")
        if operation["response"] == "websocket":
            raise ValueError("WebSocket media is not supported by this SDK")
        request_kind = operation["request"]
        if body is not None and request_kind != "json":
            raise ValueError("this operation does not accept a JSON body")
        if content is not None and request_kind != "binary":
            raise ValueError("this operation does not accept a binary body")
        streaming = content is not None and not isinstance(content, bytes)
        if streaming and not callable(getattr(content, "read", None)):
            raise ValueError("binary operations require bytes or a readable stream")
        if streaming or upload_sha256 is not None or upload_length is not None:
            if (
                route != "/v1/decisions/models"
                or method != "POST"
                or not streaming
                or not isinstance(upload_sha256, str)
                or len(upload_sha256) != 64
                or any(
                    character not in "0123456789abcdef" for character in upload_sha256
                )
                or type(upload_length) is not int
                or upload_length <= 0
            ):
                raise ValueError(
                    "decision upload requires a bounded stream and SHA-256"
                )
            if upload_length > _MAX_DECISION_ARCHIVE:
                raise ValueError(
                    f"Decision archive is {upload_length} bytes; "
                    f"maximum is {_MAX_DECISION_ARCHIVE} bytes"
                )
        names = {s[1:] for s in route.split("/") if s.startswith(":")}
        path = path or {}
        if set(path) != names:
            raise ValueError("path parameters do not match route")
        resolved = "/".join(
            _segment(path[s[1:]]) if s.startswith(":") else s for s in route.split("/")
        )
        try:
            with self._open_whole(
                method.upper(),
                resolved,
                query=query,
                body=body,
                content=content,
                timeout=timeout,
                **(
                    cast(
                        "_UploadOptions",
                        {"upload_sha256": upload_sha256, "upload_length": upload_length}
                        if streaming
                        else {},
                    )
                ),
            ) as raw:
                return Response(raw.status, raw.read(), dict(raw.headers))
        except TimeoutError:
            raise VisTimeout("gateway response timed out") from None
        except OSError:
            raise TransportError("gateway response interrupted") from None

    @cached_property
    def sessions(self) -> Sessions:
        """Return the `Sessions` API: create, handle, list, inspect and restore sessions."""
        return Sessions(self)

    @cached_property
    def models(self) -> Models:
        """Return the `Models` API: the models and provider limits of the gateway."""
        return Models(self)

    @cached_property
    def groups(self) -> Groups:
        """Return the `Groups` API: the session groups of a project."""
        return Groups(self)

    @cached_property
    def apps(self) -> Apps:
        """Return the `Apps` API: the global apps."""
        return Apps(self)

    @cached_property
    def brand(self) -> Brand:
        """Return the `Brand` API: the white label of the web app."""
        return Brand(self)

    @cached_property
    def agent(self) -> AgentName:
        """Return the `AgentName` API: the name of the agent."""
        return AgentName(self)

    @cached_property
    def machine(self) -> MachineName:
        """Return the `MachineName` API: the name of the gateway machine."""
        return MachineName(self)

    @property
    def speech(self) -> _speech.Speech:
        """Return the `Speech` API: voices, synthesis and transcription."""
        from ._speech import Speech

        return Speech(self)

    @property
    def sounds(self) -> _sounds.Sounds:
        """Return the `Sounds` API: the sounds that the gateway machine plays."""
        from ._sounds import Sounds

        return Sounds(self)

    @cached_property
    def routes(self) -> Routes:
        """Return the `Routes` API: one method for each gateway route."""
        return Routes(self)

    def _session(self, session_id: str) -> Session:
        """Return a lightweight handle for an existing session ID.

        This does not fetch or validate the remote session. Use `Session.read`
        to get its state. That request reports a missing session. The handle
        borrows this client and does not own its lifetime.
        """
        return Session(self, session_id)

    def _inspect_session(
        self, session_id: str | None, query: dict
    ) -> _types.SessionInspect:
        """Read the inspection record of session `session_id` through the gateway route."""
        if session_id is None:
            raise ValueError("client.sessions.inspect needs a session ID")
        return self.routes.get_session_inspect(session_id, query=query)

    def _session_create_timeout(self, timeout: float | None) -> float | None:
        """Wait for the first extension load of a project, which a fast request outlives."""
        return max(self.timeout, 120) if timeout is None else timeout

    def _pump_client_extensions(self, session_id: str) -> None:
        extensions = self._client_extensions.get(session_id)
        if extensions is not None and extensions.manifest:
            extensions.drain(self, session_id)

    def _clear_client_extensions(self) -> None:
        for extensions in self._client_extensions.values():
            extensions.clear()
        self._client_extensions.clear()

    def _job_events(
        self,
        route: str,
        job_id: str,
        event_name: str,
        snapshot: Callable[[], _types.VoiceJob] | None,
        **options: Unpack[_StreamOptions],
    ) -> JobEvents:
        return JobEvents(self, route, job_id, event_name, snapshot=snapshot, **options)

    @staticmethod
    def _job_route(kind: str, job_id: str, session_id: str | None = None) -> str:
        prefix = (
            f"/v1/sessions/{_segment(session_id)}" if session_id is not None else "/v1"
        )
        return f"{prefix}/{kind}/jobs/{_segment(job_id)}/events"


class _ClientNamespace:
    """One group of methods of an `EngineClient`. It borrows the client."""

    def __init__(self, client: EngineClient) -> None:
        self._client = client


_SessionT = TypeVar("_SessionT", bound="ExtensionSession")


class _Sessions(_ClientNamespace, Generic[_SessionT]):
    """The sessions of the gateway that one client talks to.

    Get it from `EngineClient.sessions`. `create` starts a conversation and
    `handle` constructs a handle for a session ID. Both return a `Session` handle. `list`
    returns one page of session rows and `inspect` reads the record of one
    session. `restore` loads a snapshot that `Session.export` made.
    """

    def handle(self, session_id: str) -> _SessionT:
        """Return a lightweight handle for an existing session ID.

        This does not fetch or validate the remote session. Use `Session.read`
        to get its state. That request reports a missing session. The handle
        borrows the client and does not own its lifetime.
        """
        return self._make_handle(session_id)

    @abstractmethod
    def _make_handle(self, session_id: str) -> _SessionT:
        """Construct a handle for this client."""

    def options(self, project: str | PathLike[str]) -> SessionOptions:
        """Validate a project and return its wire-ready session creation options."""
        return self._client._session_options(project)

    def create(
        self,
        *,
        provider: str | None = None,
        model: str | None = None,
        group: SessionGroup | str | None = None,
        timeout: float | None = None,
        **options: object,
    ) -> _SessionT:
        """Create a conversation and return a `Session` handle.

        Args:
            provider: Optional provider ID from `Models.list`. Give it with `model`.
            model: Optional model name. The pair pins the model of the session
                before its first turn.
            group: Optional `SessionGroup` or group ID. The new session is in that
                group and in the project of the group. A `root` option still sets
                the folder that the session works in.
            timeout: Optional timeout in seconds for this creation request.
                Without it, the request waits at least 120 seconds: the first
                session of a project loads the extensions of that project.
            **options: Session creation fields from the gateway contract. For a
                project path, pass `**client.sessions.options(project)`. This
                applies local and gateway path rules and channel defaults
                correctly.

        This sends a creation request immediately. Unlike `handle`, it creates
        a new record. To attach to it later, use the returned handle's `id`.
        """
        if (provider is None) != (model is None):
            raise ValueError("provider and model must be given together")
        if provider is not None:
            options = {**options, "provider": provider, "model": model}
        if group is not None:
            options = {**options, "group_id": _group_id(group)}
        data = self._client._request(
            "POST",
            "/v1/sessions",
            body=options,
            timeout=self._client._session_create_timeout(timeout),
        ).json()
        return self.handle(_field(data, "id", str))

    def restore(
        self,
        data: bytes,
        *,
        root: str | None = None,
        group_id: str | None = None,
        key: str | None = None,
        timeout: float | None = None,
    ) -> _SessionT:
        """Restore a session snapshot as a new session and return its handle.

        Args:
            data: The bytes that `Session.export` returned, for example read from a
                `.vissnap` file.
            root: Optional folder for the restored sessions. Without it, the gateway
                uses the project folder of `group_id`, else its own folder.
            group_id: Optional session group for the restored session.
            key: Optional restore key. A second restore with the same key returns
                the session of the first restore and creates nothing.
            timeout: Optional timeout in seconds for this request.

        Each restored session and child gets a new ID. Your own permissions apply,
        not the permissions in the snapshot. A child that was running fails, so you
        can resume it. Read the manifest first with `snapshot_manifest`.
        """
        query = {
            name: value
            for name, value in (("root", root), ("group_id", group_id), ("key", key))
            if value is not None
        }
        reply = self._client.routes.post_sessions_import(
            query=query, timeout=timeout, content=data
        )
        return self.handle(_field(reply, "id", str))

    @staticmethod
    def snapshot_manifest(data: bytes) -> dict[str, JSONValue]:
        """Read the manifest of session snapshot `data` without a gateway request.

        The manifest gives `format_version`, `vis_version`, `created_at`,
        `root_session_id`, `sessions`, `counts`, `sizes` and `payload_sha256`.
        Raises `ValueError` when `data` is not a Vis session snapshot.
        """
        view = memoryview(data)
        if len(view) < 16 or bytes(view[:8]) != b"VISSNAP\0":
            raise ValueError("This file is not a Vis session snapshot")
        version = int.from_bytes(view[8:12], "big", signed=True)
        length = int.from_bytes(view[12:16], "big", signed=True)
        if version != 1:
            raise ValueError(f"Unsupported session snapshot format version {version}")
        if length < 0 or 16 + length > len(view):
            raise ValueError("The session snapshot manifest is damaged")
        try:
            manifest = json.loads(bytes(view[16 : 16 + length]))
        except (ValueError, UnicodeError):
            raise ValueError("The session snapshot manifest is damaged") from None
        if not isinstance(manifest, dict):
            raise ValueError("The session snapshot manifest is damaged")
        return manifest

    def inspect(
        self,
        session_id: str | None = None,
        *,
        view: str = "index",
        turn: int | None = None,
        iteration: int | None = None,
        block: int | None = None,
        offset: int | None = None,
        limit: int | None = None,
        search: str | None = None,
    ) -> _types.SessionInspect:
        """Read the stored record of one session for diagnostics.

        Args:
            session_id: The session ID. An extension can also give a unique prefix or a
                copied `vis_session_id#<uuid>` marker, or omit it for its bound session.
            view: `index` (the default), `blocks`, `diagnosis`, `usage`,
                `council`, `events` or `full`.
            turn: Optional turn number, from 1. It limits the answer to that turn.
            iteration: Optional iteration number in the turn, from 1.
            block: Optional block number in the iteration, from 1.
            offset: Optional number of rows to skip in a paged view.
            limit: Optional maximum number of rows in a paged view.
            search: Optional words to find, for the views `index` and `blocks`.
                The answer then has `matches`, the lines that hold the words.

        The answer is the answer of `vis.sessions.inspect` in an extension.
        `Session.read` gives the current state of a session, not this record.
        """
        query = {
            name: value
            for name, value in (
                ("view", view),
                ("turn", turn),
                ("iteration", iteration),
                ("block", block),
                ("offset", offset),
                ("limit", limit),
                ("search", search),
            )
            if value is not None
        }
        return self._client._inspect_session(session_id, query)

    def list(
        self,
        search: str | None = None,
        *,
        limit: int | None = None,
        cursor: str | None = None,
        **query: str | int | float | bool | None,
    ) -> _types.SessionList | _types.SessionSearch:
        """Return one page of sessions. It does not fetch every session.

        Args:
            search: Optional text. The page then holds only the sessions that
                match it, best match first.
            limit: Optional maximum number of sessions in the page.
            cursor: Optional `next_cursor` of the page before this page.
            **query: Other filters of the gateway route, for example `root`,
                `group_id` or `archived`.

        The page has `sessions`, `next_cursor` and `has_more`. Without `search`,
        the list does not show a session that has no title, no turns and no
        running turn. Give include_empty="true" to also show these sessions,
        for example a session that you created and did not run yet.
        """
        if limit is not None:
            query["limit"] = limit
        if cursor is not None:
            query["after"] = cursor
        if search is None:
            return self._client.routes.get_sessions(query=query)
        return self._client.routes.get_sessions_search(query={**query, "q": search})


class Sessions(_Sessions["Session"]):
    """The sessions of a gateway or local client."""

    def _make_handle(self, session_id: str) -> Session:
        return self._client._session(session_id)


class ExtensionModels(_ClientNamespace):
    """The models that the gateway serves.

    Get it from `EngineClient.models`.
    """

    def list(
        self,
        *,
        provider: str | None = None,
        is_available: bool | None = None,
        timeout: float | None = None,
    ) -> tuple[Model, ...]:
        """Return the models that the gateway pickers show, in picker order.

        Args:
            provider: Optional provider ID. Only its models are returned.
            is_available: Optional filter. True keeps models of signed-in
                providers. False keeps the others.
            timeout: Optional timeout in seconds for this request.

        Each `Model` carries its price, billing, capabilities and the limits
        report of its provider. The gateway reads provider limits in parallel
        and bounds each read, so a slow provider gives an error report.
        """
        data = self._client.routes.get_models(timeout=timeout)
        return tuple(
            model
            for model in Model.many(_field(data, "models", list))
            if (provider is None or model.provider == provider)
            and (is_available is None or model.is_available is is_available)
        )


class Models(ExtensionModels):
    """The gateway models and provider limits of a client."""

    def limits(
        self, provider: str, *, timeout: float | None = None
    ) -> _types.ProviderReport:
        """Return the current limits report of one provider.

        Use it to refresh the `Model.limits` of that provider's models. The
        report follows the provider limits schema. A failed read gives an
        error report, not an exception.
        """
        answer = self._client.routes.get_provider_limits(provider, timeout=timeout)
        report = answer.get("report") if isinstance(answer, dict) else None
        if not isinstance(report, dict):
            raise ProtocolError("provider limits must be an object")
        validate("provider", "report", report)
        return report


class Groups(_ClientNamespace):
    """The session groups of the projects of the gateway.

    Get it from `EngineClient.groups`. A session reads and changes its own
    group with `Session.group`.
    """

    def create(
        self,
        name: str,
        *,
        root: str | None = None,
        project_id: str | None = None,
        color: str | None = None,
    ) -> SessionGroup:
        """Create a session group in one project and return it.

        With `root`, the gateway also creates the project of that folder when it
        does not exist. `color` is a palette token. A second group with the same
        name in the project raises `GatewayError` with the status 409. To get
        the group that exists, use `group`.
        """
        body = {"name": name, **_project_scope(root, project_id, "project_id")}
        if color is not None:
            body["color"] = color
        return _group(self._client.routes.post_session_groups(body=body))

    def ensure(
        self,
        name: str,
        *,
        root: str | None = None,
        project_id: str | None = None,
        color: str | None = None,
    ) -> SessionGroup:
        """Return the group `name` of one project. Create it when it does not exist.

        An archived group with that name is returned as it is. `color` applies
        only to a new group.
        """

        def find(same: Callable[[str], bool]) -> SessionGroup | None:
            rows = self._client.groups.list(
                root=root, project_id=project_id, archived="include"
            )
            return next((row for row in rows if same(row.name)), None)

        found = find(name.__eq__)
        if found is not None:
            return found
        try:
            return self._client.groups.create(
                name, root=root, project_id=project_id, color=color
            )
        except GatewayError as error:
            if error.status != 409:
                raise
            # Another program created the group between the read and the write.
            found = find(name.__eq__) or find(
                lambda held: held.casefold() == name.casefold()
            )
            if found is None:
                raise
            return found

    def update(
        self,
        group: SessionGroup | str,
        *,
        name: str | None = None,
        color: str | None = None,
        archived: bool | None = None,
    ) -> SessionGroup:
        """Rename, recolor, archive or restore a group and return its new record."""
        body: dict[str, JSONValue] = {
            key: value
            for key, value in (("name", name), ("color", color), ("archived", archived))
            if value is not None
        }
        if not body:
            raise ValueError("give name, color or archived")
        return _group(
            self._client.routes.patch_session_group(_group_id(group), body=body)
        )

    def delete(
        self, group: SessionGroup | str, *, delete_sessions: bool = False
    ) -> _types.SessionGroupDeleted:
        """Delete a group. Its sessions stay in the project without a group.

        With `delete_sessions=True`, the sessions of the group are deleted too.
        The answer has `scattered_session_ids` and `deleted_session_ids`.
        """
        mode = "delete" if delete_sessions else "detach"
        return self._client.routes.delete_session_group(
            _group_id(group), query={"sessions": mode}
        )

    def list(
        self,
        *,
        root: str | None = None,
        project_id: str | None = None,
        archived: str = "exclude",
    ) -> builtins.list[SessionGroup]:
        """List the session groups of one project, newest activity first.

        Name the project with `root`, its folder on the gateway machine, or with
        `project_id`. `archived` is `exclude`, `include` or `only`. A folder
        without a project has no groups.
        """
        query = {**_project_scope(root, project_id, "project"), "archived": archived}
        rows = _field(
            self._client.routes.get_session_groups(query=query), "groups", list
        )
        return [_group(row) for row in rows]


class Apps(_ClientNamespace):
    """The global apps: the apps that belong to no session.

    Get it from `EngineClient.apps`. The apps of one session are in
    `Session.views`.
    """

    def get(self, view_id: str) -> LiveViewRecord:
        """Read one global app by id, also a closed or restored app."""
        data = _field(self._client.routes.get_app(view_id), "view", dict)
        try:
            return LiveViewRecord.from_wire(data)
        except ValueError:
            raise ProtocolError("invalid live View response") from None

    def action(
        self, view_id: str, action: str, **values: JSONValue
    ) -> _types.ViewOutcome:
        """Send an operator action to a global app, as `SessionViews.action` does."""
        body = {**values, "action": action}
        validate("view", "operator_action", body)
        return self._client.routes.post_app_actions(view_id, body=body)

    def attach(
        self,
        app: Mapping[str, object],
        *,
        owner: str,
        on_event: Callable[[_extension.LiveEvent], object] | None = None,
    ) -> _extension.LiveAttachment:
        """Open or adopt a global app as owner program `owner`.

        A global app belongs to no session; people open it from the global apps
        button. `app` is a `vis.ui.app(..., key=...)` declaration or an app row
        from `list`. A declaration needs a `key`, and its `scope` is `global`.
        Opening the same owner and key again adopts the open app, also after a
        gateway restart. With `is_persistent=False`, a gateway restart drops it.
        The other rules are those of `SessionViews.attach`; the door is
        `POST /v1/apps`. Answers a `LiveAttachment`.
        """
        from blockether.vis.extension import _APP_MEDIA_TYPE, LiveAttachment, _AppDoor

        if isinstance(app, Mapping) and app.get("media_type") != _APP_MEDIA_TYPE:
            if app.get("scope", "global") != "global":
                raise ValueError(
                    "apps.attach opens only global apps; use session.views.attach"
                )
            if not str(app.get("key") or "").strip():
                raise ValueError("a global app needs vis.ui.app(..., key=...)")
            app = {**app, "scope": "global"}
        return LiveAttachment._from(
            app, door=_AppDoor(self._client, owner), on_event=on_event
        )

    def list(self, archived: bool = False) -> builtins.list[LiveViewRecord]:
        """Read the global apps, oldest first, as typed `LiveViewRecord` records.

        A closed app stays listed. `archived=True` lists only the archived apps.
        The list is empty while the person turns global apps off. This is a
        snapshot; the owner gets the events of its app from `attach`.
        """
        answer = self._client.routes.get_apps(
            query={"archived": "true"} if archived else {}
        )
        try:
            return [
                LiveViewRecord.from_wire(item) for item in _field(answer, "views", list)
            ]
        except ValueError:
            raise ProtocolError("invalid live View response") from None


class Brand(_ClientNamespace):
    """The white label of the web app that the gateway serves.

    Get it from `EngineClient.brand`.
    """

    def get(self) -> _types.WebBrand:
        """Read the white label of the web app that this gateway serves.

        The answer has only the keys that are set: `name`, `logo`, `href`,
        `links` and `theme`. An empty answer means the Vis default.
        """
        brand = self._client.routes.get_web_brand()
        if not isinstance(brand, dict):
            raise ProtocolError("invalid web brand response")
        return brand

    def set(
        self,
        *,
        name: str | None = None,
        logo: str | None = None,
        href: str | None = None,
        links: Iterable[Mapping[str, str]] | None = None,
        theme: Mapping[str, JSONValue] | None = None,
    ) -> _types.WebBrand:
        """Replace the white label of the web app that this gateway serves.

        `name` shows beside the logo and in the page title. `logo` is an
        `https://` address, a path of the web app or a base64 `data:image/`
        URL. `href` is the address that the logo opens. `links` are the icon
        links of the header: each has `icon` (an app icon name), `label` and
        `href`. `theme` makes one theme the only theme, and the app then shows
        no theme choice: `base` names a shipped theme, `colors` replaces its
        CSS variables and `label` names it.

        The call replaces the whole brand: an argument that is None goes back
        to the Vis default. An open page shows the new brand after a reload.
        Answers the saved brand.
        """
        body: dict[str, JSONValue] = {}
        if name is not None:
            body["name"] = name
        if logo is not None:
            body["logo"] = logo
        if href is not None:
            body["href"] = href
        if links is not None:
            body["links"] = [{**link} for link in links]
        if theme is not None:
            body["theme"] = {**theme}
        validate("gateway", "web_brand", body)
        brand = self._client.routes.put_web_brand(body=body)
        if not isinstance(brand, dict):
            raise ProtocolError("invalid web brand response")
        return brand

    def clear(self) -> None:
        """Remove the white label: the web app shows the Vis default again."""
        self._client.routes.delete_web_brand()


class AgentName(_ClientNamespace):
    """The name that the gateway gives to the agent.

    Get it from `EngineClient.agent`.
    """

    def get(self) -> str:
        """Return the name that the gateway gives to the agent.

        This is the name for a session without a project name. The environment
        variable `VIS_AGENT_NAME` of the gateway and a locked name are the name
        of the agent in each project.
        """
        return _agent_name(
            self._client.routes.get_setting("agent_name", query={"scope": "global"})
        )

    def set(self, name: str, *, locked: bool | None = None) -> str:
        """Save the agent name of the gateway and return the name in effect.

        `locked=True` also locks the name: it is then the only name of the
        agent, no project changes it and no client can rename the agent.
        `locked=False` removes the lock. Without `locked`, the lock stays as it
        is, and the gateway refuses the change of a locked name with
        `GatewayError` (status 409). While `VIS_AGENT_NAME` is set on the
        gateway, the gateway refuses each change in the same way.
        """
        if not isinstance(name, str):
            raise TypeError("an agent name must be text")
        if locked is not None and not isinstance(locked, bool):
            raise TypeError("locked must be True, False or None")
        body: dict[str, JSONValue] = {
            "scope": "global",
            "id": "agent_name",
            "action": "value",
            "value": name.strip(),
        }
        if locked is not None:
            body["is_locked"] = locked
        return _agent_name(self._client.routes.post_settings(body=body))


class MachineName(_ClientNamespace):
    """The name of the gateway machine.

    Get it from `EngineClient.machine`.
    """

    def get(self) -> str | None:
        """Return the name of the gateway machine, or None when it has no name.

        Clients show this name for the machine in place of the host of its URL.
        The environment variable `VIS_MACHINE_NAME` of the gateway wins over the
        saved name.
        """
        return _machine_name(
            self._client.routes.get_setting("machine_name", query={"scope": "global"})
        )

    def set(self, name: str) -> str | None:
        """Save the name of the gateway machine and return the name in effect.

        None or a blank name removes the saved name. The gateway refuses a name
        that is too long or has control characters with `GatewayError`. When
        `VIS_MACHINE_NAME` is set on the gateway, the answer is still the name
        from that variable: the saved name applies when the variable is not set.
        """
        if not isinstance(name, str):
            raise TypeError("a machine name must be text or None")
        body: dict[str, JSONValue] = {"scope": "global", "id": "machine_name"}
        if not name.strip():
            raise ValueError("machine name must not be blank; use clear()")
        body.update(action="value", value=name.strip())
        return _machine_name(self._client.routes.post_settings(body=body))

    def clear(self) -> str | None:
        """Remove the saved machine name and return the name in effect."""
        return _machine_name(
            self._client.routes.post_settings(
                body={"scope": "global", "id": "machine_name", "action": "inherit"}
            )
        )


class _UploadStream:
    """Bound a chunked upload to its declared length without buffering the body."""

    def __init__(self, source: BinaryIO, length: int) -> None:
        self._source = source
        self._remaining = length

    def read(self, size: int = 8192) -> bytes:
        if size == 0:
            return b""
        if self._remaining == 0:
            if self._source.read(1):
                raise ValueError("decision upload stream length does not match")
            return b""
        chunk = self._source.read(min(size if size > 0 else 8192, self._remaining))
        if not chunk or len(chunk) > self._remaining:
            raise ValueError("decision upload stream length does not match")
        self._remaining -= len(chunk)
        return chunk


class GatewayClient(EngineClient):
    """Use an existing Vis gateway through an explicit HTTP(S) origin.

    Choose this client when sessions must outlive your Python process, or when
    the engine runs on another machine. It never starts or discovers a gateway,
    and it never reads locally saved credentials. Get an authorized gateway URL
    and token separately. Keep tokens out of source code and logs.

    Args:
        url: HTTP(S) origin such as `https://gateway.example.com`, without a
            path, query, fragment or embedded credentials.
        token: Optional bearer token supplied by your application.
        timeout: Positive finite transport timeout in seconds. Defaults to 30.

    Construction makes no network request. Context entry calls `connect` to
    check protocol compatibility and acquire a client lease. Closing releases
    this client's lease and streams, not the gateway or its stored sessions.
    Reuse the same client for multiple agents, then close it after those agents.

    ```python
    import os
    from blockether.vis.engine import Agent, GatewayClient

    with GatewayClient(
        "https://gateway.example.com", token=os.environ["VIS_GATEWAY_TOKEN"]
    ) as client:
        with Agent(project="/workspace/project", client=client) as agent:
            result = agent.run("Summarize this project without changing files.")
            print(result["status"])
    ```

    The project path is absolute and belongs to the gateway machine, not this
    Python process. TLS certificate verification is enabled. Redirects are
    refused, so credentials cannot follow them to another origin. With a gateway
    on another machine, whole answers and large JSON bodies travel compressed
    with gzip. Event streams stay plain. Each instance and its session handles
    use one calling thread. HTTP failures raise `GatewayError`. Connection,
    deadline and protocol failures use the `TransportError` exception family.
    """

    def __init__(
        self, url: str, *, token: str | None = None, timeout: float = 30
    ) -> None:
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
            raise ValueError(
                "provide an HTTP(S) origin without credentials, path or query"
            )
        self._url = url.rstrip("/")
        self._token = token
        super().__init__(timeout=timeout)
        self._heartbeat_stop = threading.Event()
        self._heartbeat = None
        # Wakes the keepalive at once, for example when an answer names a lost lease.
        self._lease_wake = threading.Event()
        # Why this client cannot send requests anymore, or None.
        self._lease_error: str | None = None
        # The lease that an answer named as unknown, until a new lease replaces it.
        self._lease_lost: str | None = None
        self._lease_seen = 0.0
        # Compression pays only over a network. A loopback exchange stays plain.
        self._is_remote = not _is_loopback(parts.hostname)
        # True after an answer says that this gateway inflates gzip request bodies.
        self._inflates = False
        self._opener = build_opener(_NoRedirect())

    def _open(
        self,
        method: str,
        route: str,
        *,
        query: Query | None = None,
        body: object = None,
        content: bytes | BinaryIO | None = None,
        timeout: float | None = None,
        upload_sha256: str | None = None,
        upload_length: int | None = None,
        is_inflated: bool = False,
    ) -> _BinaryResponse:
        if self._closed:
            raise TransportError("client is closed")
        if self._lease_error:
            raise TransportError(self._lease_error)
        lease = self._lease
        headers = {
            "x-vis-protocol": str(_PROTOCOL),
            "x-vis-min-gateway-protocol": str(_MIN_GATEWAY),
            "x-vis-client": "vis-python",
            "Accept": "application/json",
        }
        if self._token:
            headers["Authorization"] = "Bearer " + self._token
        if lease:
            headers["x-vis-client-id"] = lease
        if body is not None:
            if content is not None:
                raise ValueError("body and content are mutually exclusive")
            content = json.dumps(body, allow_nan=False).encode()
            headers["Content-Type"] = "application/json"
            if self._is_remote and self._inflates and len(content) >= _GZIP_MIN_BYTES:
                content = gzip.compress(content, 6, mtime=0)
                headers["Content-Encoding"] = "gzip"
        # Only a caller that inflates the answer asks for gzip: a whole answer, or
        # an event stream, where the gateway flushes each event when it writes it.
        if is_inflated and self._is_remote:
            headers["Accept-Encoding"] = "gzip"
        data: bytes | BinaryIO | _UploadStream | None = content
        if upload_sha256 is not None:
            headers["Content-Type"] = "application/zip"
            headers["Transfer-Encoding"] = "chunked"
            # _request sends a hash only with a bounded stream and its length.
            assert content is not None and not isinstance(content, bytes)
            assert upload_length is not None
            data = _UploadStream(content, upload_length)
            headers["X-Content-SHA256"] = upload_sha256
        url = self._url + route + ("?" + urlencode(query) if query else "")
        try:
            raw = self._opener.open(
                Request(url, data=data, headers=headers, method=method),
                timeout=_duration(self.timeout if timeout is None else timeout),
            )
        except HTTPError as exc:
            with exc:
                self._note_lease(lease, exc, is_answered=False)
                self._note_codings(exc)
                detail = exc.read(65536)
                if exc.headers.get("Content-Encoding") == "gzip":
                    detail = _inflated(detail, 65536)
                raise _gateway_error(exc.code, detail, self._token) from None
        except TimeoutError:
            raise VisTimeout("gateway request timed out") from None
        except (URLError, OSError) as exc:
            if isinstance(getattr(exc, "reason", None), TimeoutError):
                raise VisTimeout("gateway request timed out") from None
            raise TransportError("gateway connection failed") from None
        self._note_lease(lease, raw, is_answered=True)
        self._note_codings(raw)
        return raw

    def _open_whole(
        self, method: str, route: str, **options: Unpack[_RequestOptions]
    ) -> _WholeResponse:
        raw = self._open(method, route, is_inflated=True, **options)
        if raw.headers.get("Content-Encoding") == "gzip":
            return _Inflated(raw)
        return raw

    def _open_events(
        self, route: str, **options: Unpack[_RequestOptions]
    ) -> _BinaryResponse:
        return self._open("GET", route, is_inflated=True, **options)

    def _note_codings(self, answer: _ResponseHeaders) -> None:
        """Record that an answer says the gateway inflates gzip request bodies."""
        if "gzip" in (answer.headers.get("Accept-Encoding") or "").lower():
            self._inflates = True

    def _note_lease(
        self, sent: str | None, answer: object, *, is_answered: bool
    ) -> None:
        """Record what one gateway answer says about the lease that it carried."""
        headers = getattr(answer, "headers", None)
        if not sent or headers is None:
            return
        if headers.get(_LEASE_POLICY["unknown_header"]) == sent:
            self._lease_lost = sent
            self._lease_wake.set()
        elif is_answered:
            self._lease_seen = time.monotonic()

    def post_decision_model(
        self,
        *,
        content: BinaryIO,
        sha256: str,
        length: int,
        timeout: float | None = None,
    ) -> _types.DecisionModel:
        """POST /v1/decisions/models — stream a verified FP32 bundle once."""
        return self._request(
            "POST",
            "/v1/decisions/models",
            content=content,
            upload_sha256=sha256,
            upload_length=length,
            timeout=timeout,
        ).json()

    def proxy(self) -> GatewayProxy | None:
        """Return the forward proxy of this gateway, or None when it is off.

        The gateway opens the hosts of `gateway.proxy` in its global configuration
        through the network of its machine, for example a company VPC. The proxy
        listens on the host of this client's URL and needs the gateway token, so a
        client without a token raises `ValueError`. Each call asks the gateway
        again, so a configuration change shows at once.

        ```python
        proxy = client.proxy()
        if proxy and proxy.covers(link):
            with proxy.opener().open(link) as answer:
                body = answer.read()
        ```
        """
        if not self._token:
            raise ValueError("the gateway proxy needs the gateway token")
        answer = self.routes.get_proxy()
        return _proxy.from_answer(
            answer, host=urlsplit(self._url).hostname or "", token=self._token
        )

    def connect(self) -> Self:
        """Check protocol compatibility and acquire this client's lease once.

        Return this client. Repeated calls reuse its lease. An incompatible
        gateway raises `ProtocolError`. Authentication and other HTTP failures
        raise `GatewayError`.

        A short outage of the gateway does not end the lease. When the gateway
        no longer holds the lease, for example after a restart, the client takes
        a new lease. A client with registered application extensions cannot move
        them to a new lease. It then raises `TransportError` for each request:
        create a new client. A refused keepalive has the same result.
        """
        if self._lease_error:
            raise TransportError(self._lease_error)
        if self._lease:
            return self
        caps = self._request("GET", "/v1/capabilities").json()
        peer = caps.get("protocol", {}) if isinstance(caps, dict) else {}
        if not isinstance(peer, dict):
            raise ProtocolError("malformed gateway handshake")
        version, minimum = peer.get("protocol"), peer.get("min_client")
        if (
            type(version) is not int
            or type(minimum) is not int
            or version < _MIN_GATEWAY
            or minimum > _PROTOCOL
        ):
            raise ProtocolError("incompatible gateway protocol")
        self._ensure_client_lease()
        self._lease_seen = time.monotonic()
        self._heartbeat = threading.Thread(
            target=self._keepalive, name="vis-sdk-lease", daemon=True
        )
        self._heartbeat.start()
        return self

    def _keepalive(self) -> None:
        policy = _LEASE_POLICY
        interval = policy["keepalive_ms"] / 1000
        # While the gateway does not answer, try again at the refresh granularity.
        retry = policy["touch_ms"] / 1000
        ttl = policy["ttl_ms"] / 1000
        wait = interval
        while True:
            self._lease_wake.wait(wait)
            self._lease_wake.clear()
            if self._heartbeat_stop.is_set():
                return
            try:
                lost = self._lease_lost is not None and self._lease_lost == self._lease
                if lost or time.monotonic() - self._lease_seen >= ttl:
                    # A restart lost the lease, or the reaper retired it in an outage.
                    if not self._renew_lease():
                        return
                else:
                    with self._open(
                        "GET",
                        policy["keepalive_route"],
                        timeout=min(
                            self.timeout, policy["keepalive_timeout_ms"] / 1000
                        ),
                    ) as raw:
                        raw.read(65536)
                wait = interval
            except GatewayError as exc:
                if exc.status < 500 and exc.status not in (408, 429):
                    self._lease_error = (
                        "client lease keepalive failed; create a new client"
                    )
                    return
                wait = retry
            except (TransportError, OSError):
                wait = retry

    def _renew_lease(self) -> bool:
        """Take a new lease after the gateway lost this one. False when it must stop."""
        if any(extensions.manifest for extensions in self._client_extensions.values()):
            # The registration of these extensions belonged to the lost lease.
            self._lease_error = "client lease lost; create a new client"
            return False
        lease = self._request("POST", "/v1/clients", body={"kind": "python-sdk"}).json()
        self._lease = _field(lease, "client_id", str)
        self._lease_lost = None
        self._lease_seen = time.monotonic()
        return True

    def close(self) -> None:
        """Close streams and release this client's lease without stopping the gateway.

        Stored remote sessions are not deleted. Repeated calls are safe, but
        this closed client cannot be reused. Use `Turn.cancel` when you need
        explicit cancellation rather than merely detaching a client.
        """
        if self._closed:
            return
        self._heartbeat_stop.set()
        self._lease_wake.set()
        if self._heartbeat is not None:
            self._heartbeat.join()
        self._lease_error = None
        try:
            for stream in tuple(self._streams):
                stream.close()
            if self._lease:
                self._request("DELETE", "/v1/clients/:cid", path={"cid": self._lease})
        finally:
            self._closed = True
            self._clear_client_extensions()
            self._lease = None
            self._token = None

    def _session_options(self, project: str | PathLike[str] = ".") -> SessionOptions:
        """Prepare an app-channel session using a path on the gateway machine."""
        path = PurePosixPath(project)
        if not path.is_absolute():
            raise ValueError("project must be an absolute path on the gateway")
        return {"root": str(path), "channel": "app"}


@dataclass(frozen=True, slots=True)
class ExtensionSession:
    """A conversation handle bound to one client and session ID.

    Get it from `vis.session` or `vis.sessions`. Constructing a handle does not read the session.
    The handle borrows the client. Keep the client open while you use the handle.

    Use `send` for a new turn and `turns` for history. `read` fetches the
    current session state. `events` follows progress. `transcript`, `artifacts` and
    `attachments` cover content exchange. `council` binds
    messaging and managed-agent controls to this conversation.

    Requests return dictionaries in contract form, unless a method documents a
    typed handle or `Response`. HTTP errors raise `GatewayError`, including
    missing or inaccessible session IDs. No method automatically retries
    mutations.
    """

    _client: EngineClient
    id: str

    def _call(
        self, method: str, suffix: str = "", **kwargs: Unpack[_SessionRequestOptions]
    ) -> Any:
        path = {"sid": self.id, **kwargs.pop("path", {})}
        response = self._client._request(
            method,
            "/v1/sessions/:sid" + suffix,
            path=path,
            **cast("_SessionTransportOptions", kwargs),
        )
        return response.json() if response.content else None

    @property
    def attachments(self) -> SessionAttachments:
        """Return the `SessionAttachments` API: the files of this session."""
        return SessionAttachments(self)

    @property
    def model(self) -> SessionModelChoice:
        """Return the `SessionModelChoice` API: the model of the next turns."""
        return SessionModelChoice(self)

    @property
    def group(self) -> ExtensionGroupChoice:
        """Read the group of this session."""
        return ExtensionGroupChoice(self)

    def council(self, *, group_id: str | None = None) -> _council.Council:
        """Bind communication to the current run without blocking session-only controls.

        Disabled or unavailable Council groups are reported when you use
        communication or group_id. A successful binding keeps the activation
        that it had when it was acquired.
        """
        from ._council import Council

        try:
            binding = self._call(
                "GET",
                "/council",
                query={"group_id": group_id} if group_id is not None else {},
            )
        except GatewayError as error:
            if error.code not in {"disabled", "group-not-found"}:
                raise
            return Council(self, "", None, error)
        validate("council", "binding", binding)
        return Council(self, binding["default_group_id"], binding["activation_id"])

    def read(self) -> _types.SessionRecord:
        """Fetch the current session record as a dictionary.

        Pending application-owned tool calls are serviced on the calling thread
        before fetching state. This is a fresh read, not a cached snapshot.
        """
        self._client._pump_client_extensions(self.id)
        return self._call("GET")

    def update(self, **fields: object) -> _types.SessionRecord:
        """Patch session fields and return the engine's JSON response.

        Field names and validation follow the gateway session-update contract.
        The engine rejects unknown or invalid fields.
        """
        return self._call("PATCH", body=fields)

    def delete(self) -> None:
        """Ask the engine to delete this conversation.

        This is a destructive session operation, not a connection close. It does
        not undo changes already made to project files. Do not use this handle
        for further conversation requests after successful deletion.
        """
        self._call("DELETE")

    def turns(
        self, **query: str | int | float | bool | None
    ) -> list[_types.TurnRecord]:
        """Read turn history, or the queued subset with status='queued'."""
        return _field(self._call("GET", "/turns", query=query), "turns", list)

    def artifacts(
        self, **query: str | int | float | bool | None
    ) -> _types.SessionArtifacts:
        """Return the gateway's artifact inventory without downloading its bytes."""
        return self._call("GET", "/artifacts", query=query)

    def transcript(
        self, *, format: str = "json", **query: str | int | float | bool | None
    ) -> Response:
        """Read a JSON, Markdown or HTML transcript, preserving bytes and headers."""
        suffixes = {"json": "", "markdown": ".md", "html": ".html"}
        if format not in suffixes:
            raise ValueError("transcript format must be json, markdown or html")
        return self._client._request(
            "GET",
            "/v1/sessions/:sid/transcript" + suffixes[format],
            path={"sid": self.id},
            query=query,
        )

    def _turn_ids(self, turns: Any) -> set[str]:
        """Resolve `Turn` handles, turn IDs and history indexes to turn IDs."""
        if isinstance(turns, (Turn, str)) or not isinstance(turns, Iterable):
            turns = [turns]
        history: list[Any] = []
        ids = set()
        for turn in turns:
            if isinstance(turn, Turn):
                ids.add(turn.id)
            elif isinstance(turn, str):
                ids.add(turn)
            elif type(turn) is int:
                history = history or self.turns()
                ids.add(_field(history[turn], "turn_id", str))
            else:
                raise TypeError("a turn must be a Turn, a turn ID or an integer index")
        return ids

    def goal(
        self,
        objective: str,
        *,
        iteration_budget: int | None = None,
        idempotency_key: str | None = None,
        **options: object,
    ) -> Turn:
        """Submit an explicit goal through /goal and return its execution Turn.

        No goal is inferred from ordinary messages. Read its state in
        `read()['goal']`. To pause, resume or cancel it, use
        `send('/goal --pause')`, `--resume` or `--cancel`. `--clear` forgets the
        goal; the goal then has status 'cleared' and the model no longer sees it.

        The optional budget counts loop iterations, including prose and empty
        replies. The last iteration can run its tools, and then the limit blocks
        the next model request. Token usage is recorded only as a statistic.
        """
        # The gateway schema owns the bounds of a goal.
        rules = definition("gateway", "session_goal")["properties"]
        text, budget = rules["objective"], rules["iteration_budget"]
        if (
            not isinstance(objective, str)
            or not text["minLength"] <= len(objective.strip()) <= text["maxLength"]
        ):
            raise ValueError(
                f"objective must contain {text['minLength']}–{text['maxLength']} "
                "characters"
            )
        if iteration_budget is not None and (
            type(iteration_budget) is not int
            or not budget["minimum"] <= iteration_budget <= budget["maximum"]
        ):
            raise ValueError(
                f"iteration_budget must be an integer from {budget['minimum']} to "
                f"{budget['maximum']}"
            )
        if "token_budget" in options:
            raise TypeError(
                "Use iteration_budget; goal budgets count iterations, not tokens"
            )
        budget = f"--budget {iteration_budget} " if iteration_budget is not None else ""
        return self.send(
            f"/goal {budget}-- {objective.strip()}",
            idempotency_key=idempotency_key,
            **options,
        )

    def send(
        self,
        request: str,
        *,
        idempotency_key: str | None = None,
        **options: object,
    ) -> Turn:
        """Submit a user message or slash command and return its `Turn` handle.

        Args:
            request: Message text sent to this conversation.
            idempotency_key: Stable key for retrying the same submission after
                uncertain IO. If you omit it, each call creates a new key.
            **options: Turn submission fields such as `provider`, `model` and
                `attachments`. Upload attachment bytes first with `attachments.create`, and
                pass the returned upload IDs in `attachments`.

        A return does not mean that the model has finished. Use `Turn.wait` or
        `Turn.read`. The returned cursor marks the event position before this
        submission. Pass it to `events` to follow later progress. Model requests
        can cost money and change project files. Submission failures propagate,
        and the SDK never automatically retries this mutation.
        """
        cursor = _field(self._call("GET", "/seq"), "seq", int)
        data = self._call(
            "POST",
            "/turns",
            body={
                **options,
                "request": request,
                "idempotency_key": idempotency_key or str(uuid.uuid4()),
            },
        )
        return Turn(self, _field(data, "turn_id", str), cursor)

    @overload
    def run(
        self,
        request: str,
        *,
        timeout: float = 300,
        response_model: None = None,
        max_corrections: int = 2,
        **options: object,
    ) -> _types.TurnRecord: ...

    @overload
    def run(
        self,
        request: str,
        *,
        response_model: type[_agent.ResponseModel],
        timeout: float = 300,
        max_corrections: int = 2,
        **options: object,
    ) -> _agent.ResponseModel: ...

    def run(
        self,
        request: str,
        *,
        timeout: float = 300,
        response_model: type[_agent.ResponseModel] | None = None,
        max_corrections: int = 2,
        **options: object,
    ) -> _types.TurnRecord | _agent.ResponseModel:
        """Submit a request and wait for its result, as `Agent.run` does.

        Without `response_model`, return the turn dictionary in contract form.
        With a Pydantic model, validate the final answer and return the instance.
        An invalid answer starts up to `max_corrections` correction turns.
        `Agent.run` describes the answer rules, the errors and the timeout.
        """
        from ._agent import _run

        return _run(
            lambda: self,
            request,
            timeout=timeout,
            response_model=response_model,
            max_corrections=max_corrections,
            options=options,
        )

    def fork(self, through_turn_id: str | None = None) -> Self:
        """Copy this conversation into a new independent session and return it.

        The fork holds every turn through `through_turn_id`, or through the last
        turn when you omit it. The source session does not change.
        """
        body = {} if through_turn_id is None else {"through_turn_id": through_turn_id}
        data = self._call("POST", "/forks", body=body)
        return type(self)(
            self._client, _field(_field(data, "session", dict), "id", str)
        )

    def export(self) -> bytes:
        """Return a snapshot of this session and its managed children as bytes.

        Save the bytes as a `.vissnap` file, and restore them with
        `Sessions.restore`. The snapshot holds turns, attachments
        and the Council entries inside the session tree. It does not hold
        provider credentials or workspace files. The `session_snapshot_limit`
        setting limits its size.
        """
        return self._client.routes.get_session_snapshot(self.id).content

    def events(
        self,
        *,
        cursor: int = 0,
        reconnects: int = 3,
        retry_delay: float = 0.2,
        idle_timeout: float | None = None,
    ) -> Events:
        """Follow this conversation's progress as an iterable of `Event` records.

        Args:
            cursor: Nonnegative replay position. Defaults to 0.
            reconnects: Retries after a lost connection. Defaults to 3.
            retry_delay: Seconds between retries. Defaults to 0.2.
            idle_timeout: Positive seconds without a new event after which the
                iteration ends normally, with no exception. The time starts when
                you call this method and again after each event. Heartbeats do
                not count as events. Defaults to None: the stream follows the
                conversation until you close it.

        Use a context manager to close the stream when you stop iterating. The
        stream spans the conversation, not just one turn. To track a specific
        request, filter on `turn_id`. Closing the stream does not cancel work.
        `close` is safe from another thread and stops a waiting iteration at once.

        Iterate with `for`, or with `async for` in a coroutine (`async with`
        closes the stream). The async form reads on one worker thread that the
        stream owns, one read at a time. Do not iterate one stream from two tasks.
        Cancellation of the waiting task closes the stream.

        Gateway sessions normally use SSE. Local execution and application-owned
        callbacks use finite event-page polling so Python callbacks run on the
        calling thread, or on the worker thread of `async for`. Both expose the
        same event interface.
        """
        options = {
            "cursor": cursor,
            "reconnects": reconnects,
            "retry_delay": retry_delay,
            "idle_timeout": idle_timeout,
        }
        extensions = self._client._client_extensions.get(self.id)
        if extensions is not None and extensions.manifest:
            return _SessionPollingEvents(self, **options)
        return Events(self, **options)


class Session(ExtensionSession):
    """A session of a gateway or local client.

    Get it from `Agent.session`, `Sessions.create`, or `Sessions.handle`. Use
    `views` for pending human input and `speech` for session speech events.
    """

    __slots__ = ()

    def __init__(self, client: EngineClient, id: str) -> None:
        super().__init__(client, id)

    @property
    def client(self) -> EngineClient:
        """Return the client that owns this handle."""
        return self._client

    @property
    def views(self) -> SessionViews:
        """Return the `SessionViews` API: the live Views and apps of this session."""
        return SessionViews(self)

    @property
    def keybindings(self) -> SessionKeybindings:
        """Return the `SessionKeybindings` API: the key bindings of this session."""
        return SessionKeybindings(self)

    @property
    def group(self) -> SessionGroupChoice:
        """Return the `SessionGroupChoice` API: the session group of this session."""
        return SessionGroupChoice(self)

    @property
    def speech(self) -> SessionSpeech:
        """Return the `SessionSpeech` API: the speech job events of this session."""
        return SessionSpeech(self)


class _SessionNamespace:
    """One group of methods of a `Session`. It borrows the session."""

    __slots__ = ("_session",)

    def __init__(self, session: ExtensionSession) -> None:
        self._session = session


class SessionAttachments(_SessionNamespace):
    """The files of one session.

    Get it from `Session.attachments`. `list` gives the files that the agent
    attached. `create` uploads a file for a request.
    """

    __slots__ = ()

    def create(
        self, content: bytes, *, filename: str, media_type: str
    ) -> _types.Upload:
        """Upload bytes. Pass the returned upload_id in send(attachments=[...])."""
        if not filename or not media_type:
            raise ValueError("filename and media_type are required")
        return self._session._call(
            "POST",
            "/attachments",
            content=content,
            query={"filename": filename, "media_type": media_type},
        )

    def read(self, iteration_id: str, index: int) -> Response:
        """Download one persisted iteration attachment without decoding binary data."""
        if type(index) is not int or index < 0:
            raise ValueError("attachment index must be a nonnegative integer")
        return self._session._client._request(
            "GET",
            "/v1/sessions/:sid/iterations/:iid/attachments/:idx",
            path={"sid": self._session.id, "iid": iteration_id, "idx": index},
        )

    def list(self, turns: Any = None) -> builtins.list[Attachment]:
        """List the files that the agent attached, oldest turn first.

        Without `turns`, the list covers the whole conversation. `turns` is one
        turn or an iterable of turns. A turn is a `Turn`, a turn ID, or an integer
        index into `turns()`: 0 is the first turn and -1 is the last turn. An
        index outside the history raises `IndexError`.

        The list holds metadata only. Call `Attachment.read` for the bytes. When
        the agent attaches a filename again, the list holds each version. A file
        that a person uploaded with a request is not in the list, and a file for
        the model only is not in it either.
        """
        found = [
            Attachment._from(self._session, row)
            for row in _field(self._session.artifacts(), "artifacts", list)
        ]
        if turns is None:
            return found
        wanted = self._session._turn_ids(turns)
        return [item for item in found if item.turn_id in wanted]


class SessionModelChoice(_SessionNamespace):
    """The model of the next turns of one session.

    Get it from `Session.model`.
    """

    __slots__ = ()

    def get(self) -> SessionModel:
        """Read the model of the next turn: the pin, else the default pair."""
        return SessionModel.from_wire(self._session._call("GET", "/model"))

    def set(self, provider: str, model: str) -> SessionModel:
        """Pin the provider and model of the next turns.

        Get the names from `Models.list`. The gateway refuses a provider
        that it does not serve. A running or queued turn keeps its model. A model
        request can cost money; `Model.pricing` gives the rates.
        """
        if not isinstance(provider, str) or not isinstance(model, str):
            raise TypeError(
                "provider and model must be text; use clear() to remove the pin"
            )
        return self._set(provider, model)

    def clear(self) -> SessionModel:
        """Remove the model pin and return the default pair."""
        return self._set(None, None)

    def _set(self, provider: str | None, model: str | None) -> SessionModel:
        return SessionModel.from_wire(
            self._session._call(
                "PATCH", "/model", body={"provider": provider, "model": model}
            )
        )


class SessionViews(_SessionNamespace):
    """The live Views and apps of one session.

    Get it from `Session.views`. `list_inputs` and `reply` handle pending human
    input. `attach` opens an app that your program owns.
    """

    __slots__ = ()

    def list_inputs(self) -> builtins.list[InputViewRecord]:
        """Read pending input requests as typed `InputViewRecord` records.

        Use their view IDs with `reply` to submit values. An empty list means no
        input requests were returned in this snapshot.
        """
        data = _field(self._session._call("GET", "/views/input"), "requests", list)
        try:
            return [InputViewRecord.from_wire(item) for item in data]
        except ValueError:
            raise ProtocolError("invalid input View response") from None

    def get(self, view_id: str) -> LiveViewRecord:
        """Read one live view or app by id, also a closed or restored app.

        This is a snapshot, like `list`. Malformed view data raises
        `ProtocolError`.
        """
        answer = self._session._call(
            "GET", "/views/live/:view-id", path={"view-id": view_id}
        )
        data = _field(answer, "view", dict)
        try:
            return LiveViewRecord.from_wire(data)
        except ValueError:
            raise ProtocolError("invalid live View response") from None

    def action(
        self, view_id: str, action: str, **values: JSONValue | Mapping[str, JSONValue]
    ) -> _types.ViewOutcome:
        """Send an operator action to a view and return the engine's JSON response.

        `values` supplies the action-specific fields of the operator action
        schema. The request is validated before submission. For the common case
        of submitting input values, use `reply`. A refused action returns
        `is_accepted: false` and a `reason`, such as `stale_revision`. A conflict
        can also return the current `seq` or `revision` for a retry.
        """
        body = {**values, "action": action}
        validate("view", "operator_action", body)
        return self._session._call(
            "POST",
            "/views/:view-id/actions",
            path={"view-id": view_id},
            body=body,
        )

    def reply(
        self, view_id: str, values: Mapping[str, JSONValue]
    ) -> _types.ViewOutcome:
        """Submit input values to a view, returning the engine's response.

        Pass a view ID from `list_inputs` and values matching that input request.
        This is shorthand for `action(view_id, "submit", values=values)`.
        """
        return self.action(view_id, "submit", values=values)

    def attach(
        self,
        app: Mapping[str, object],
        *,
        owner: str,
        on_event: Callable[[_extension.LiveEvent], object] | None = None,
    ) -> _extension.LiveAttachment:
        """Open or adopt an app in this session as owner program `owner`.

        `app` is a `vis.ui.app(...)` declaration or an app attachment row. The
        engine records the owner as `sdk/<owner>`; `owner` uses 1 to 64 characters
        of `a-z`, `0-9`, `.`, `_` and `-`. A declaration with a `key` adopts the
        open app of the same owner and key, so a restarted program gets its app
        back. Answers the same `LiveAttachment` handle that extensions use.

        `on_event(event)` runs on a daemon thread that long-polls the app events,
        until the app closes. A callback error is logged and polling goes on. To
        serve events on the calling thread, use `LiveAttachment.run` instead.
        """
        from blockether.vis.extension import LiveAttachment, _AppDoor

        return LiveAttachment._from(
            app, door=_AppDoor(self._session, owner), on_event=on_event
        )

    def list(
        self, placement: str | None = None, archived: bool = False
    ) -> builtins.list[LiveViewRecord]:
        """Read current live views as typed `LiveViewRecord` records.

        This fetches a snapshot and does not subscribe to future updates. Use
        `events` to follow view events. A `placement` (`inline`, `panel` or
        `attachment`) keeps only those views. `archived=True` lists only the
        archived apps. Malformed view data raises `ProtocolError`.
        """
        query = {} if placement is None else {"placement": str(placement)}
        if archived:
            query["archived"] = "true"
        data = _field(
            self._session._call("GET", "/views/live", query=query), "views", list
        )
        try:
            return [LiveViewRecord.from_wire(item) for item in data]
        except ValueError:
            raise ProtocolError("invalid live View response") from None


class SessionKeybindings(_SessionNamespace):
    """The key bindings that the extensions of one session declare.

    Get it from `Session.keybindings`.
    """

    __slots__ = ()

    def run(
        self, extension: str, key: str, group: str | None = None
    ) -> _types.KeybindingRunResult:
        """Run the function of one run binding, as if the person pressed its key.

        Give the `extension`, `key` and `group` that `list` gives. The
        run adds no turn. The answer is `{"status": "ok" | "error", "title",
        "body"}`; a function that fails answers `status` `error`.
        """
        body = {"extension": extension, "key": key}
        if group is not None:
            body["group"] = group
        answer = self._session._call("POST", "/keybindings/run", body=body)
        if not isinstance(answer, dict):
            raise ProtocolError("invalid key binding run result")
        return cast(_types.KeybindingRunResult, dict(answer))

    def list(self) -> builtins.list[_types.Keybinding]:
        """Read the TUI key bindings that the extensions of this session declare.

        Each binding has `key`, `extension` and `command` with `label` and
        `group`, `run` with `label` and `group`, or `action`. The list is in
        extension order, then declaration order.
        """
        answer = self._session._call("GET", "/keybindings")
        return list(_field(answer, "keybindings", list))


class ExtensionGroupChoice(_SessionNamespace):
    """The session group of one session.

    Get it from `Session.group`. `EngineClient.groups` lists and changes the
    groups themselves.
    """

    __slots__ = ()

    def get(self) -> str | None:
        """Return the ID of the group of this session, or None without a group."""
        return self._session.read().get("group_id")


class SessionGroupChoice(ExtensionGroupChoice):
    """Read or change the group of a client session."""

    __slots__ = ()

    def set(self, group: SessionGroup | str) -> _types.SessionRecord:
        """Put this session in a group and return the session record.

        The session moves to the project of the group.
        """
        return self._set(_group_id(group))

    def clear(self) -> _types.SessionRecord:
        """Take this session out of its group. It stays in its project."""
        return self._set(None)

    def _set(self, group_id: str | None) -> _types.SessionRecord:
        return self._session._call("PUT", "/group", body={"group_id": group_id})


class SessionSpeech(_SessionNamespace):
    """The speech job events of one session.

    Get it from `Session.speech`. `EngineClient.speech` speaks and transcribes.
    """

    __slots__ = ()

    def events(self, job_id: str, **options: Unpack[_StreamOptions]) -> JobEvents:
        """Session-scoped synthesis snapshots. Close never cancels the job."""
        client, session_id = self._session._client, self._session.id
        return client._job_events(
            client._job_route("speech", job_id, session_id),
            job_id,
            _JOB_EVENTS["synthesize"],
            lambda: client.routes.get_session_speech_job(session_id, job_id),
            **options,
        )

    def transcription_events(
        self, job_id: str, **options: Unpack[_StreamOptions]
    ) -> JobEvents:
        """Session-scoped transcription snapshots. Close never cancels the job."""
        client, session_id = self._session._client, self._session.id
        return client._job_events(
            client._job_route("voice", job_id, session_id),
            job_id,
            _JOB_EVENTS["transcribe"],
            lambda: client.routes.get_session_voice_job(session_id, job_id),
            **options,
        )


@dataclass(frozen=True, slots=True)
class Turn:
    """Handle for one submitted request, independent of other session turns.

    Returned by `Agent.send` or `Session.send`. `id` identifies this request.
    `cursor` is the session event position captured before submission. The
    handle borrows its session and client. Keep that client open while you call
    `read`, `wait` or `cancel`.
    """

    session: ExtensionSession
    id: str
    cursor: int = 0

    def read(self, *, timeout: float | None = None) -> _types.TurnRecord:
        """Fetch this turn's current record, including its `status`.

        `timeout` optionally overrides this request's transport deadline in
        seconds. Application-owned callbacks are serviced before reading state.
        """
        self.session._client._pump_client_extensions(self.session.id)
        return self.session._call(
            "GET", "/turns/:tid", path={"tid": self.id}, timeout=timeout
        )

    def cancel(self) -> _types.TurnCancel:
        """Request cancellation of this turn and return the engine's response.

        Use `read` or `wait` to inspect the resulting status. Cancellation does
        not revert file edits or other side effects that already happened.
        """
        return self.session._call("POST", "/turns/:tid/cancel", path={"tid": self.id})

    def attachments(self) -> list[Attachment]:
        """List the files that the agent attached in this turn.

        The rules are those of `SessionAttachments.list`. Read a finished turn for a
        complete list; a running turn can attach more files.
        """
        return self.session.attachments.list(self)

    def wait(self, *, timeout: float = 300) -> _types.TurnRecord:
        """Wait for this turn to finish, suspend or go into a running turn.

        Args:
            timeout: Positive finite overall wait deadline in seconds.

        Returns:
            A dictionary in contract form. Its `status` is `completed`,
            `failed`, `cancelled`, `suspended`, `error` or `sent`. `sent` means
            this request went into `into_turn_id`. A failure status is data,
            not a raised model-work exception. Inspect it before you use the result.

        Raises:
            VisTimeout: The deadline expired. This method does not request
                cancellation. You can wait again or explicitly call `cancel`.
            GatewayError: The stream reports `turn-deleted` or `session-deleted`.

        Transport and HTTP errors also propagate. For a local engine, a timeout
        of the underlying pipe operation closes that process. This keeps replies
        in order. It is different from only ending the wait.

        Read the record before subscribing, after a settlement event, or when
        the stream cannot prove replay continuity. Application-owned callbacks run
        while the stream waits. The reconnect budget of the stream counts only
        connections that bring no new event, so a proxy that ends long streams
        does not end the wait.
        """
        end = time.monotonic() + _duration(timeout)

        def remaining() -> float:
            left = end - time.monotonic()
            if left <= 0:
                raise VisTimeout("turn wait timed out; turn was not cancelled")
            return left

        # Read the position first: a turn that is still open here ends later.
        cursor = _field(
            self.session._call("GET", "/seq", timeout=remaining()), "seq", int
        )
        data = self.read(timeout=remaining())
        if _field(data, "status", str) in _TURN_SETTLED_STATUSES:
            return data
        is_first_ready = True
        while True:
            events = self.session.events(cursor=cursor)
            events._deadline = end
            if isinstance(events, _SessionPollingEvents):
                events._repair_interval = _POLL_MAX_SECONDS
            is_progress = False
            try:
                with events:
                    for event in events:
                        if event.type == "subscription.ready":
                            # The first matching cursor follows the /seq barrier.
                            # After a reconnect the same number can come from a new gateway.
                            repair = not is_first_ready or event.cursor != cursor
                            is_first_ready = False
                        else:
                            is_progress = True
                            reason = _TURN_WAIT_EVENT_REASONS.get(event.type)
                            own = event.turn_id == self.id
                            if reason == "session-deleted" or (
                                own and reason == "turn-deleted"
                            ):
                                raise GatewayError(404, reason)
                            repair = (
                                event.type == "event.elided"
                                and (own or event.turn_id is None)
                            ) or (
                                own
                                and (
                                    reason == "sent"
                                    or event.type in _TURN_TERMINAL_EVENTS
                                )
                            )
                        cursor = events.cursor
                        if repair:
                            data = self.read(timeout=remaining())
                            if _field(data, "status", str) in _TURN_SETTLED_STATUSES:
                                return data
            except VisTimeout:
                raise VisTimeout(
                    "turn wait timed out; turn was not cancelled"
                ) from None
            except ProtocolError:
                raise
            except TransportError:
                # A proxy can end each connection. Streams that brought new events
                # are not failures: follow again from the cursor, until the deadline.
                if not is_progress:
                    raise
                cursor = events.cursor
                continue
            raise TransportError("event stream ended before the turn")


@dataclass(frozen=True, slots=True)
class Attachment:
    """One file that the agent attached in a turn.

    Returned by `SessionAttachments.list` and `Turn.attachments`. The record holds
    metadata only: `read` downloads the bytes and `text` decodes them. `index`
    is the position of the file in the iteration `iteration_id`, the address
    that `SessionAttachments.read` takes. `version` counts from 1 and grows
    each time the agent attaches the same `filename` again. The record borrows
    its session and client. Keep that client open while you read.
    """

    session: ExtensionSession
    turn_id: str
    iteration_id: str
    index: int
    filename: str | None
    media_type: str
    kind: str
    size: int
    version: int
    id: str | None = None

    @classmethod
    def _from(cls, session: ExtensionSession, row: Any) -> Attachment:
        """Build the record from one row of the gateway artifact inventory."""
        filename = row.get("filename") if isinstance(row, dict) else None
        identity = row.get("attachment_id") if isinstance(row, dict) else None
        if not isinstance(filename, (str, type(None))) or not isinstance(
            identity, (str, type(None))
        ):
            raise ProtocolError("invalid response field: attachment")
        return cls(
            session=session,
            turn_id=_field(row, "turn_id", str),
            iteration_id=_field(row, "iteration_id", str),
            index=_field(row, "index", int),
            filename=filename,
            media_type=_field(row, "media_type", str),
            kind=_field(row, "kind", str),
            size=_field(row, "size", int),
            version=_field(row, "version", int),
            id=identity,
        )

    def read(self) -> bytes:
        """Download the bytes of the file."""
        return self.session.attachments.read(self.iteration_id, self.index).content

    def text(self, encoding: str = "utf-8") -> str:
        """Download the file and decode it as text."""
        return self.read().decode(encoding)


class _ActivityStreamDecoder:
    """Rebuild compact Activity receipts of ONE SSE connection.

    The gateway sends a form's receipt whole once on a connection. Each later
    `block.activity` event of that form carries `row_ids`, every row id in order,
    and only the rows that changed. This decoder returns the whole receipt without
    `row_ids` and passes every other event unchanged. It mirrors
    `com.blockether.vis.contract.activity/decode-stream-event`.
    """

    _FORM_LIMIT = 256

    def __init__(self) -> None:
        self._forms = {}

    @staticmethod
    def _rows(
        activity: Mapping[str, JSONValue],
    ) -> dict[str, dict[str, JSONValue]] | None:
        rows = activity.get("rows")
        if not isinstance(rows, list):
            return None
        by_id = {}
        for row in rows:
            row_id = row.get("id") if isinstance(row, dict) else None
            if not isinstance(row_id, str) or not row_id or row_id in by_id:
                return None
            by_id[row_id] = row
        return by_id

    def __call__(self, event: JSONValue) -> JSONValue:
        if not isinstance(event, dict):
            return event
        if event.get("type") == "event.elided":
            self._forms.clear()
            return event
        turn = (event.get("session_id"), event.get("turn_id"))
        activity = event.get("activity")
        if event.get("type") != "block.activity" or not isinstance(activity, dict):
            if event.get("type") in _TURN_TERMINAL_EVENTS:
                self._forms = {k: v for k, v in self._forms.items() if k[:2] != turn}
            return event
        key = (*turn, event.get("iteration"), event.get("form_index"))
        changed = self._rows(activity)
        row_ids = event.get("row_ids")
        if isinstance(row_ids, list) and changed is not None:
            known = {**self._forms.get(key, {}), **changed}
            event = {k: v for k, v in event.items() if k != "row_ids"}
            event["activity"] = {
                **activity,
                "rows": [
                    known[i] for i in row_ids if isinstance(i, str) and i in known
                ],
            }
        rows = self._rows(cast("dict[str, JSONValue]", event["activity"]))
        if rows is None:
            self._forms.pop(key, None)
        else:
            if len(self._forms) >= self._FORM_LIMIT:
                self._forms = {}
            self._forms[key] = rows
        return event


_T = TypeVar("_T")


class _EventStream(Generic[_T]):
    """One bounded SSE reader. Subclasses own event identity and replay policy.

    The owner thread iterates. `close` is safe from any thread: it sets a flag,
    shuts down the open response socket and wakes a retry or poll delay. The
    generator steps under `_step`, so a close from another thread never resumes
    a running generator. `async for` steps on one worker thread of the stream.
    """

    def __init__(
        self,
        client: EngineClient,
        *,
        reconnects: int = 3,
        retry_delay: float = 0.2,
        idle_timeout: float | None = None,
    ) -> None:
        if (
            type(reconnects) is not int
            or reconnects < 0
            or not math.isfinite(retry_delay)
            or retry_delay < 0
        ):
            raise ValueError("invalid replay options")
        self.client = client
        self.reconnects: int = reconnects
        self.retry_delay: float = retry_delay
        self._idle_timeout = None if idle_timeout is None else _duration(idle_timeout)
        self._idle_end: float | None = None
        self._raw: _BinaryResponse | None = None
        self._closing = threading.Event()
        # Guards `_raw` and `_worker` against a close from another thread.
        self._guard = threading.Lock()
        self._step = threading.Lock()
        self._worker: ThreadPoolExecutor | None = None
        # A monotonic end of an SDK wait. It replaces the idle timeout.
        self._deadline: float | None = None
        self._touch()
        self._iterator = self._iterate()
        client._streams.add(self)

    @property
    def _closed(self) -> bool:
        return self._closing.is_set()

    def __enter__(self) -> Self:
        """Return this stream for a `with` block."""
        return self

    def __exit__(self, *args: object) -> None:
        """Close the stream at the end of the `with` block."""
        self.close()

    def __iter__(self) -> Self:
        """Return this stream as its own iterator."""
        return self

    def __next__(self) -> _T:
        """Return the next event. Raise StopIteration when the stream is closed or ends."""
        with self._step:
            if not self._closed:
                event = next(self._iterator)
                if not self._closed:
                    return event
            # A close from another thread cannot close a running generator.
            self._iterator.close()
            raise StopIteration

    async def __aenter__(self) -> Self:
        """Return this stream for an `async with` block."""
        return self

    async def __aexit__(self, *args: object) -> None:
        """Close the stream at the end of the `async with` block."""
        self.close()

    def __aiter__(self) -> Self:
        """Return this stream as its own async iterator."""
        return self

    async def __anext__(self) -> _T:
        """Wait for the next event without blocking the event loop.

        Raise StopAsyncIteration when the stream is closed or ends. A
        cancellation closes the stream.
        """
        loop = asyncio.get_running_loop()
        with self._guard:
            if self._closed:
                raise StopAsyncIteration
            if self._worker is None:
                self._worker = ThreadPoolExecutor(1, thread_name_prefix="vis-events")
            future = loop.run_in_executor(self._worker, self._next_or_none)
        try:
            event = await future
        except asyncio.CancelledError:
            self.close()
            raise
        if event is None:
            raise StopAsyncIteration
        return event

    def _next_or_none(self) -> _T | None:
        """Step once on the worker thread. A future cannot carry StopIteration."""
        try:
            return self.__next__()
        except StopIteration:
            return None

    def close(self) -> None:
        """Release this event subscription without cancelling conversation work.

        Close the active response and iterator, and detach the stream from its
        client. Repeated calls are safe, and further iteration stops. The client
        and session stay open. Context exit calls this method automatically.
        A call from another thread stops a waiting iteration at once: the
        iteration ends normally and does not connect again.
        """
        self._closing.set()
        with self._guard:
            sock = _response_socket(self._raw) if self._raw is not None else None
            if sock is not None:
                try:
                    # A blocked readline returns end of stream.
                    sock.shutdown(socket.SHUT_RDWR)
                except OSError:
                    pass
            worker = self._worker
        if worker is not None:
            worker.shutdown(wait=False)
        # A pipe failure can close its owning client from inside this generator.
        if self._step.acquire(blocking=False):
            try:
                self._iterator.close()
            finally:
                self._step.release()
        self.client._streams.discard(self)

    def _touch(self) -> None:
        """Start the idle time again, after the call or a new event."""
        if self._idle_timeout is not None:
            self._idle_end = time.monotonic() + self._idle_timeout

    def _limit(self) -> float | None:
        """Answer the earliest monotonic end of this iteration, or None."""
        ends = [end for end in (self._deadline, self._idle_end) if end is not None]
        return min(ends) if ends else None

    def _should_stop(self) -> bool:
        """Answer True when the iteration ends normally: a close or idle time."""
        return self._closed or (
            self._idle_end is not None and time.monotonic() >= self._idle_end
        )

    def _read_timeout(self) -> float:
        """Answer the socket read timeout, shortened to the deadline of a wait."""
        if self._expired():
            raise VisTimeout("event wait timed out")
        limit = self._limit()
        if limit is None:
            return self.client.timeout
        return min(self.client.timeout, max(limit - time.monotonic(), 0.001))

    def _expired(self) -> bool:
        return self._deadline is not None and time.monotonic() >= self._deadline

    def _attach(self, raw: _BinaryResponse) -> bool:
        """Publish the open response for `close`. Answer False after a close."""
        with self._guard:
            if self._closed:
                return False
            self._raw = raw
            return True

    def _detach(self) -> None:
        with self._guard:
            self._raw = None

    def _iterate(self) -> Generator[_T, None, None]:
        try:
            for attempt in range(self.reconnects + 1):
                if attempt and self._closing.wait(self.retry_delay):
                    return
                if self._should_stop():
                    return
                try:
                    route, query = self._endpoint()
                    with self.client._open_events(
                        route, query=query, timeout=self._read_timeout()
                    ) as raw:
                        if not self._attach(raw):
                            return
                        decode = _ActivityStreamDecoder()
                        if raw.headers.get_content_type() != "text/event-stream":
                            raise ProtocolError("expected event stream")
                        data, size, event_name = [], 0, None
                        lines = raw
                        if raw.headers.get("Content-Encoding") == "gzip":
                            lines = _InflatedLines(raw)
                        while line := lines.readline(1048577):
                            if self._should_stop():
                                return
                            if self._limit() is not None:
                                # Heartbeats keep the socket busy past a deadline.
                                _set_read_timeout(raw, self._read_timeout())
                            size += len(line)
                            if size > 1048576:
                                raise ProtocolError("event frame exceeds 1 MiB")
                            if line in {b"\n", b"\r\n", b"\r"}:
                                if data:
                                    try:
                                        value = decode(json.loads(b"\n".join(data)))
                                    except (ValueError, UnicodeError):
                                        raise ProtocolError(
                                            "malformed event JSON"
                                        ) from None
                                    event = self._accept(event_name, value)
                                    if event is not None:
                                        yield event
                                        self._touch()
                                        if self._terminal(event):
                                            return
                                data, size, event_name = [], 0, None
                            elif line.startswith(b"data:"):
                                data.append(line[5:].removeprefix(b" ").rstrip(b"\r\n"))
                            elif line.startswith(b"event:"):
                                try:
                                    event_name = line[6:].strip().decode("utf-8")
                                except UnicodeError:
                                    raise ProtocolError("invalid event name") from None
                except (ProtocolError, GatewayError):
                    raise
                except (OSError, TransportError, http.client.IncompleteRead):
                    # A cut chunked stream raises IncompleteRead, also after close.
                    if self._expired():
                        raise VisTimeout("event wait timed out") from None
                    if self._should_stop():
                        return
                    if reason := getattr(self.client, "_lease_error", None):
                        raise TransportError(reason) from None
                finally:
                    self._detach()
            raise TransportError("event reconnect budget exhausted")
        finally:
            self.client._streams.discard(self)

    def _terminal(self, event: _T) -> bool:
        return False

    def _endpoint(self) -> tuple[str, Query | None]:
        """Return the route and query of this subscription."""
        raise NotImplementedError

    def _accept(self, name: str | None, value: object) -> _T | None:
        """Return the event of one frame, or None to skip the frame."""
        raise NotImplementedError


class _PollingEvents(_EventStream[_T]):
    """Poll finite event pages so callback code runs on the SDK calling thread."""

    def _poll_idle_timeout(self) -> float | None:
        return self.client.timeout

    def _iterate(self) -> Generator[_T, None, None]:
        idle_timeout = self._poll_idle_timeout()
        idle = None if idle_timeout is None else time.monotonic() + idle_timeout
        delay = _POLL_MIN_SECONDS
        try:
            while True:
                if self._expired():
                    raise VisTimeout("event wait timed out")
                if self._should_stop():
                    return
                if (
                    idle is not None
                    and self._limit() is None
                    and time.monotonic() >= idle
                ):
                    raise VisTimeout("event stream idle timeout")
                self._pump()
                for name, value in self._page():
                    event = self._accept(name, value)
                    if event is not None:
                        yield event
                        self._touch()
                        if self._terminal(event):
                            return
                        idle = (
                            None
                            if idle_timeout is None
                            else time.monotonic() + idle_timeout
                        )
                        delay = _POLL_MIN_SECONDS
                limit = self._limit()
                limit = idle if limit is None else limit
                # A close wakes the delay at once.
                self._closing.wait(
                    delay
                    if limit is None
                    else min(delay, max(0, limit - time.monotonic()))
                )
                # A quiet stream costs at most one page each second.
                delay = min(delay * 2, _POLL_MAX_SECONDS)
        finally:
            self.client._streams.discard(self)

    def _pump(self) -> None:
        pass

    def _page(self) -> Iterable[tuple[str | None, object]]:
        """Return the next finite page of `(event name, value)` pairs."""
        raise NotImplementedError


class Events(_EventStream["StreamEvent"]):
    """Iterate typed session events, with replay and bounded reconnection.

    Get a stream from `Session.events`. It yields `Event` objects. Inspect
    `type`, `turn_id` and the event-specific `data` instead of parsing raw SSE.
    The stream covers the whole conversation and does not stop when one turn
    completes. Use it in a `with` block, or call `close` when you are done.

    Args:
        session: Conversation whose events you want to follow.
        cursor: Nonnegative replay position, normally a saved cursor or the
            cursor from `Session.send`. Defaults to 0.
        **options: `reconnects` limits retries (default 3). `retry_delay` is a
            nonnegative finite delay in seconds (default 0.2). `idle_timeout`
            ends the iteration normally after that many seconds without a new
            event (default None).

    The stream replays every stored event after `cursor`, including the progress
    of turns that finished before you subscribed. Duplicate events are
    suppressed. `subscription.ready` resets the cursor, also after a daemon
    restart. So save the stream's current `cursor`, and do not assume that it
    always increases.

    Without `idle_timeout`, the socket read timeout is the client's timeout.
    `close` is safe from another thread. The stream also supports `async for`
    and `async with`; see `Session.events`. Closing the stream never cancels a
    turn. Invalid replay options raise `ValueError`. Malformed events raise
    `ProtocolError`.
    """

    def __init__(
        self,
        session: ExtensionSession,
        *,
        cursor: int = 0,
        **options: Unpack[_StreamOptions],
    ) -> None:
        if type(cursor) is not int or cursor < 0:
            raise ValueError("invalid replay cursor")
        self.session: ExtensionSession = session
        self.cursor: int = cursor
        super().__init__(session._client, **options)

    def _endpoint(self) -> tuple[str, Query]:
        return "/v1/events", {
            "sids": f"{self.session.id}:{self.cursor}",
            "replay": "full",
        }

    def _accept(self, name: str | None, value: object) -> StreamEvent | None:
        event = cast("StreamEvent", Event.from_wire(value))
        if event.session_id != self.session.id:
            raise ProtocolError("unexpected event session")
        if name is not None and name != event.type:
            raise ProtocolError("event name disagrees with payload")
        reset = event.type == "subscription.ready" or (
            event.type == "event.elided" and event.cursor is not None
        )
        seq = event.cursor if reset else event.seq
        assert seq is not None  # Event.from_wire requires the field of each type.
        if reset or seq > self.cursor:
            self.cursor = seq
            return event
        if (
            seq == self.cursor
            and event.type == "event.elided"
            and event.data["event_type"] == "replay"
        ):
            return event
        return None


class _SessionPollingEvents(_PollingEvents["StreamEvent"], Events):
    """Use the session journal for stdio and application-owned gateway callbacks."""

    _repair_interval: float | None = None
    _next_repair = 0.0

    def _pump(self) -> None:
        self.client._pump_client_extensions(self.session.id)

    def _page(self) -> Iterable[tuple[None, Any]]:
        data = self.client.routes.get_session_events_since(
            self.session.id, query={"cursor": self.cursor, "replay": "full"}
        )
        if not isinstance(data, dict) or not isinstance(data.get("events"), list):
            raise ProtocolError("malformed session event page")
        for value in data["events"]:
            yield None, value
        if "cursor" in data:
            self.cursor = max(self.cursor, _field(data, "cursor", int))
            self._next_repair = 0.0
        elif (interval := self._repair_interval) is not None:
            now = time.monotonic()
            if now < self._next_repair:
                return
            # A Turn waiter checks its record while an old gateway cannot prove
            # continuity. Plain streams do not invent events for quiet pages.
            self._next_repair = now + interval
            yield (
                None,
                {
                    "type": "event.elided",
                    "event_type": "replay",
                    "reason": "replay_unavailable",
                    "session_id": self.session.id,
                    "seq": self.cursor,
                },
            )


@dataclass(frozen=True, slots=True)
class JobEvent:
    """Current speech job snapshot, not a session event or a replay cursor."""

    type: str
    id: str
    phase: str
    is_done: bool
    data: dict[str, Any] = field(default_factory=dict)


class JobEvents(_EventStream[JobEvent]):
    """Snapshot-first job SSE.

    A reconnect reads the state again. A terminal is_done ends the stream.

    Job streams have no cursor and make no exactly-once claim. Identical
    snapshots are suppressed within this iterator. Other fields stay as the JSON
    that the contract defines.
    """

    def __init__(
        self,
        client: EngineClient,
        route: str,
        job_id: str,
        event_name: str,
        *,
        snapshot: Callable[[], _types.VoiceJob] | None = None,
        **options: Unpack[_StreamOptions],
    ) -> None:
        self._route, self._job_id, self._event_name = route, job_id, event_name
        self._snapshot = snapshot
        self._previous = None
        super().__init__(client, **options)

    def _endpoint(self) -> tuple[str, None]:
        return self._route, None

    def _accept(self, name: str | None, value: object) -> JobEvent | None:
        if name != self._event_name or not isinstance(value, dict):
            raise ProtocolError("unexpected job event")
        elided = value.get("is_elided") is True
        if ("id" in value or not elided) and _field(value, "id", str) != self._job_id:
            raise ProtocolError("unexpected job event")
        if elided:
            if self._snapshot is None:
                raise ProtocolError("no snapshot reader for elided job")
            value = self._snapshot()
            if _field(value, "id", str) != self._job_id:
                raise ProtocolError("unexpected job snapshot")
        event = JobEvent(
            cast(str, name),
            value["id"],
            _field(value, "phase", str),
            _field(value, "is_done", bool),
            {k: v for k, v in value.items() if k not in {"id", "phase", "is_done"}},
        )
        if event == self._previous:
            return None
        self._previous = event
        return event

    def _terminal(self, event: JobEvent) -> bool:
        return event.is_done


if not TYPE_CHECKING:
    from . import _council, _sounds, _speech  # noqa: E402
