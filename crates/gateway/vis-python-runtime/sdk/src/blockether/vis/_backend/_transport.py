"""Shared request and response values for the SDK transports."""

from __future__ import annotations

import json
import math
import re
from collections.abc import Mapping
from dataclasses import dataclass, field
from pathlib import Path
from typing import TYPE_CHECKING, NotRequired, TypeAlias, TypedDict, TypeVar, cast
from urllib.parse import quote, urlencode

from blockether.vis._backend._transport_types import ViewJournalEvent
from blockether.vis._contracts import definition, schema, validate
from blockether.vis._wire import AuthorValue, JSONObject, JSONValue
from blockether.vis.errors import GatewayError, ProtocolError

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types

_DECISION_INPUT_LIMIT_CODE = definition("gateway", "decision_input_limit_code")["const"]
_HANDSHAKE = definition("gateway", "handshake")["properties"]
_PROTOCOL = int(_HANDSHAKE["protocol"]["const"])
_MIN_GATEWAY = int(_HANDSHAKE["min_gateway"]["const"])


class RouteStatus(TypedDict):
    """What a route answers with one status."""

    media: NotRequired[list[str]]


class RouteOperation(TypedDict):
    """One method of a route, as `x-vis-routes` of the gateway contract describes it."""

    request: str
    response: str
    summary: str
    request_schema: NotRequired[str]
    statuses: NotRequired[dict[str, RouteStatus]]


class RouteEntry(TypedDict):
    """One route of the gateway: an entry of `x-vis-routes`."""

    path: str
    audience: str
    operations: dict[str, RouteOperation]


_ROUTES = schema("gateway")["x-vis-routes"]
_OPERATIONS: dict[tuple[str, str], RouteOperation] = {
    (method.upper(), entry["path"]): spec
    for entry in _ROUTES
    if entry["audience"] == "sdk"
    for method, spec in entry["operations"].items()
}
_LEASE_POLICY = schema("gateway")["x-vis-client-lease"]

_TURN_SETTLED_STATUSES = frozenset(
    definition("gateway", "turn_execution_terminal_status")["enum"]
) | frozenset(
    status
    for variant in definition("gateway", "turn_settled_status")["oneOf"]
    for status in variant.get("enum", ())
)

_REFUSAL_REASON = re.compile(r"[a-z][a-z0-9_]{0,63}")

_TASK_EVENT_PAYLOADS = {
    event["const"]: event["x-vis-payload"]
    for event in definition("gateway", "session_event_type")["oneOf"]
    if event.get("x-vis-payload") == "task_event_payload"
}


PathParams: TypeAlias = Mapping[str, str]
"""The values of the `:name` parts of a route, by name."""
QueryValue: TypeAlias = str | int | float | bool | None
QueryParams: TypeAlias = Mapping[str, QueryValue]
"""The query of a request, by name. A route takes one value for each name."""


class StreamOptions(TypedDict, total=False):
    """How an event stream reconnects and when it stops for silence."""

    reconnects: int
    retry_delay: float
    idle_timeout: float | None


class SessionStreamOptions(StreamOptions, total=False):
    """The options of a session event stream, with the cursor to start after."""

    cursor: int


class CallOptions(TypedDict, total=False):
    """What a caller gives with the method and the route of one request."""

    path: PathParams
    query: QueryParams | None
    body: object
    content: bytes | None
    timeout: float | None


class SessionOptions(TypedDict):
    """The session creation options of a project, from `Session.options`.

    Give them to `Session.create` with `**`. `root` is the folder that the
    session works in. `channel` names the kind of client.
    """

    root: str
    channel: NotRequired[str]


def _gateway_error(
    status: int, content: bytes, token: str | None = None
) -> GatewayError:
    """Decode the error envelope without exposing private text or credentials."""
    code = "http_error"
    counts = {}
    public_message = None
    try:
        body = json.loads(content)
        error = body.get("error")
        if isinstance(error, dict) and isinstance(error.get("type"), str):
            code = error["type"]
            if token and token in code:
                code = "http_error"
            if code == _DECISION_INPUT_LIMIT_CODE:
                validate("gateway", "decision_input_limit_error", error)
                counts = {
                    key: int(error[key])
                    for key in ("input_tokens", "max_input_tokens")
                    if key in error and not (token and token in str(int(error[key])))
                }
            message = error.get("message")
            if (
                error.get("is_public") is True
                and isinstance(message, str)
                and message.isprintable()
                and not (token and token in message)
            ):
                public_message = message
        elif body.get("is_accepted") is False:
            # A refused view action answers its outcome. Its reason is a closed token.
            reason = body.get("reason")
            if isinstance(reason, str) and _REFUSAL_REASON.fullmatch(reason):
                if not (token and token in reason):
                    code = reason
    except (ValueError, AttributeError):
        pass
    return GatewayError(
        status,
        code,
        public_message=public_message,
        **counts,
    )


def _duration(value: float | None) -> float:
    if value is None:
        raise TypeError("timeout must be a number of seconds")
    if not math.isfinite(value) or value <= 0:
        raise ValueError("timeout must be positive and finite")
    return value


_Kind = TypeVar("_Kind")


def _segment(part: object) -> str:
    value = str(part)
    if not value or value in {".", ".."}:
        raise ValueError("path identifiers must be nonempty, non-dot segments")
    return quote(value, safe="")


def _query_text(query: QueryParams) -> str:
    """Write a query as the gateway reads it: a flag is `true` or `false`."""
    return urlencode(
        {
            key: str(value).lower() if isinstance(value, bool) else value
            for key, value in query.items()
        }
    )


def _field(data: object, name: str, kind: type[_Kind]) -> _Kind:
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

    def json(self) -> AuthorValue:
        """Decode `content` as JSON, or raise `ProtocolError` if it is invalid.

        The value has no schema here. Typed routes specify their response shapes
        separately, from the gateway contract.
        """
        try:
            return json.loads(self.content)
        except (ValueError, UnicodeError):
            raise ProtocolError("invalid JSON response") from None


def _decode_route(path: str, response: Response, operation: RouteOperation) -> object:
    """Keep transcript bytes and headers; decode other replies by media type."""
    if path in {
        "/v1/sessions/:sid/transcript",
        "/v1/sessions/:sid/transcript.md",
        "/v1/sessions/:sid/transcript.html",
    }:
        return response
    media = next(
        (
            value
            for key, value in response.headers.items()
            if key.lower() == "content-type"
        ),
        "",
    )
    if not response.content:
        return None
    if (
        operation["response"] == "json"
        or media.split(";", 1)[0].strip() == "application/json"
    ):
        return response.json()
    return response.content


_STEP_EVENT_FIELDS: dict[str, tuple[tuple[str, type], ...]] = {
    "step.updated": (("step", dict),),
    "block.updated": (
        ("step_id", str),
        ("base_revision", int),
        ("revision", int),
        ("block", dict),
    ),
    "step.text": (
        ("step_id", str),
        ("base_revision", int),
        ("revision", int),
        ("field", str),
        ("offset", int),
    ),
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
    data: Mapping[str, AuthorValue] = field(default_factory=dict)
    view: ViewJournalEvent | None = None

    @classmethod
    def from_wire(cls, value: object) -> Event:
        """Read an event from the gateway.

        Raise ProtocolError when a required field is missing or a checked field
        or payload is not correct.
        """
        from blockether.vis._backend._transport_types import (
            EVENT_DEFINITIONS,
        )

        event_type = _field(value, "type", str)
        session_id = _field(value, "session_id", str)
        raw = cast("JSONObject", value)
        seq = _field(raw, "seq", int) if "seq" in raw else None
        cursor = _field(raw, "cursor", int) if "cursor" in raw else None
        turn_id = None
        if raw.get("turn_id") is not None:
            turn_id = _field(raw, "turn_id", str)
        if event_type == "subscription.ready":
            _field(value, "cursor", int)
            if "tasks" in raw or "tasks_seq" in raw:
                try:
                    listed = {"tasks": raw.get("tasks")}
                    validate("gateway", "task_list", listed)
                    if _field(value, "tasks_seq", int) < 0 or any(
                        row["session_id"] != session_id
                        for row in cast("_types.TaskList", listed)["tasks"]
                    ):
                        raise ValueError("invalid Task snapshot")
                except ValueError:
                    raise ProtocolError("invalid Task snapshot") from None
        else:
            _field(value, "seq", int)
        if event_type == "event.elided":
            try:
                validate("gateway", "event_elided_payload", value)
            except ValueError:
                raise ProtocolError("invalid elision event") from None
        # `TurnTranscript` reads these fields to apply the transcript events.
        for name, kind in _STEP_EVENT_FIELDS.get(event_type, ()):
            _field(value, name, kind)
        # An empty text is valid: it removes the text after `offset`.
        if event_type == "step.text" and type(raw.get("text")) is not str:
            raise ProtocolError("invalid response field: text")
        payload = _TASK_EVENT_PAYLOADS.get(event_type)
        if payload is not None:
            try:
                told = {"task": raw.get("task")}
                validate("gateway", payload, told)
                if cast("_types.TaskStatus", told)["task"]["session_id"] != session_id:
                    raise ValueError("foreign Task")
            except ValueError:
                raise ProtocolError("invalid Task event") from None
        envelope = {"type", "session_id", "seq", "cursor", "turn_id"}
        view = None
        if event_type in EVENT_DEFINITIONS:
            view_fields = {"kind", "view_id", "view", "patch", "result", "first_seq"}
            # Elision also appears in the generated ViewPatchData projection.
            payload_fields = (
                view_fields | {"is_elided", "last_seq"}
                if event_type == "view.patch"
                else view_fields
            )
            try:
                view = ViewJournalEvent.from_wire(
                    event_type, {k: v for k, v in raw.items() if k in payload_fields}
                )
            except ValueError:
                raise ProtocolError("invalid View event") from None
            envelope.update(view_fields)
        return cls(
            type=event_type,
            session_id=session_id,
            seq=seq,
            cursor=cursor,
            turn_id=turn_id,
            data={k: v for k, v in raw.items() if k not in envelope},
            view=view,
        )


@dataclass(frozen=True, slots=True)
class JobEvent:
    """Current speech job snapshot, not a session event or a replay cursor."""

    type: str
    id: str
    phase: str
    is_done: bool
    data: dict[str, AuthorValue] = field(default_factory=dict)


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
    if version != 4:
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


def _audio_bytes(audio: str | Path | bytes) -> bytes:
    if isinstance(audio, bytes):
        return audio
    return Path(audio).expanduser().read_bytes()


def _media_type(headers: dict[str, str]) -> str:
    for key, value in headers.items():
        if key.lower() == "content-type" and value:
            return value.split(";")[0].strip()
    return "audio/wav"
