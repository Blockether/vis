"""Sessions that run turns and keep their results."""

from __future__ import annotations

import builtins
from collections.abc import Iterator
from os import PathLike
from typing import (
    TYPE_CHECKING,
    Generic,
    Literal,
    TypeAlias,
    TypedDict,
    TypeVar,
    Unpack,
    cast,
    overload,
)
from weakref import WeakSet

import blockether.vis as _vis
from blockether.vis._backend._transport import SessionOptions, _field, snapshot_manifest
from blockether.vis._entities._data import field
from blockether.vis._ops import Entity, Maker, operation
from blockether.vis._wire import JSONValue, Keywords, _LazyModule
from blockether.vis.types import Event, Response

from .space import Space

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._backend import _streams
    from blockether.vis._types_generated import (
        SessionHistory,
        SessionList,
        SessionModelRecord,
        SessionRecord,
        SpaceRecord,
    )

    from .. import _models
    from . import history as _histories
else:
    _histories = _LazyModule("blockether.vis._entities.history")
    _models = _LazyModule("blockether.vis._models")
    _streams = _LazyModule("blockether.vis._backend._streams")
    _types = _LazyModule("blockether.vis._types_generated")

_Events: TypeAlias = "_streams._SyncStream | _streams._AsyncStream"
_T = TypeVar("_T")
_ResponseModel = TypeVar("_ResponseModel")


class Page(TypedDict, Generic[_T], total=False):
    """A page of sessions and the information to get the next page."""

    sessions: list[_T]
    total: int
    limit: int | None
    has_more: bool
    next_cursor: str | None


def _session(raw: object, maker: Maker) -> Session:
    if isinstance(raw, dict) and "session" in raw:
        raw = raw["session"]
    return maker.make(Session, raw)


def _created(raw: object, maker: Maker) -> Session:
    _field(raw, "id", str)
    return maker.make(Session, raw)


def _page(raw: SessionList, maker: Maker) -> Page[Session]:
    return cast(
        Page[Session], {**raw, "sessions": maker.many(Session, raw["sessions"])}
    )


def _model(
    raw: _models.SessionModel | SessionModelRecord, maker: Maker
) -> _models.SessionModel:
    cls = _models.SessionModel
    return raw if isinstance(raw, cls) else cls.from_wire(raw)


def _history(
    raw: SessionHistory, maker: Maker
) -> _histories.History | _histories.Matches:
    return _histories.convert(raw, maker.binding.backend, maker.binding, maker.flavor)


def _spaces(raw: list[SpaceRecord], maker: Maker) -> list[Space]:
    from .space import Space

    return maker.many(Space, raw)


def _event_stream(source: _Events, args: Keywords) -> _Events:
    session = cast(Session, args["self"])
    if (streams := getattr(session, "_event_streams", None)) is None:
        session._event_streams = streams = WeakSet()
    streams.add(source)
    return source


_Record: TypeAlias = "SessionRecord"


class Session(Entity[_Record]):
    """A Vis session that belongs to one client.

    Data fields describe the response that returned this handle. Fields absent
    from that response are `None`. Use `read()` to get the current fields.
    """

    channel: str | None = field("channel", "The session channel.", None)
    runtime_id: str | None = field(
        "runtime_id", "The fixed runtime of this session.", None
    )
    agent_name: str | None = field("agent_name", "The session agent name.", None)
    title: str | None = field("title", "The session title.", None)
    goal_state: _types.SessionGoal | None = field(
        "goal", "The state of the session goal.", None
    )
    model_name: str | None = field("model", "The name of the session model.", None)
    created_at: int | None = field("created_at", "The session created at.", None)
    project_id: str | None = field("project_id", "The session project id.", None)
    project_name: str | None = field("project_name", "The session project name.", None)
    project_position: int | None = field(
        "project_position", "The session project position.", None
    )
    space_ids: builtins.list[str] | None = field(
        "space_ids", "The IDs of the Spaces that hold the session.", None
    )
    favorite_rank: float | None = field(
        "favorite_rank", "The session favorite rank.", None
    )
    archived_at: int | None = field("archived_at", "The session archived at.", None)
    origin: _types.SessionOrigin | None = field("origin", "The session origin.", None)
    status: Literal["idle", "running", "suspended"] | None = field(
        "status", "The session status.", None
    )
    live: bool | None = field("live", "The session live.", None)
    is_awaiting_input: bool | None = field(
        "is_awaiting_input", "The session is awaiting input.", None
    )
    awaiting_input_count: int | None = field(
        "awaiting_input_count", "The session awaiting input count.", None
    )
    current_turn_id: str | None = field(
        "current_turn_id", "The session current turn id.", None
    )
    turn_count: int | None = field("turn_count", "The session turn count.", None)
    answer_count: int | None = field("answer_count", "The session answer count.", None)
    was_interrupted: bool | None = field(
        "was_interrupted", "The session was interrupted.", None
    )
    was_failed: bool | None = field("was_failed", "The session was failed.", None)
    team: _types.SessionTeam | None = field("team", "The session team.", None)
    agent: _types.SessionAgent | None = field("agent", "The session agent.", None)
    server_time_ms: int | None = field(
        "server_time_ms", "The session server time ms.", None
    )
    model_pref: None | _types.ModelPref = field(
        "model_pref", "The session model pref.", None
    )
    root: str | None = field("root", "The session root directory.", None)
    modified_at: int | None = field("modified_at", "The session modified at.", None)
    running_request: str | None = field(
        "running_request", "The session running request.", None
    )
    running_request_kind: str | None = field(
        "running_request_kind", "The session running request kind.", None
    )
    running_council: _types.TurnCouncil | None = field(
        "running_council", "The session running council.", None
    )
    running_started_at: int | None = field(
        "running_started_at", "The session running started at.", None
    )
    running_position: int | None = field(
        "running_position", "The session running position.", None
    )
    running_created_at: int | None = field(
        "running_created_at", "The session running created at.", None
    )
    queued_turns: builtins.list[_types.TurnRecord] | None = field(
        "queued_turns", "The session queued turns.", None
    )
    queue_paused: None | _types.QueuePausedMarker = field(
        "queue_paused", "The session queue paused.", None
    )
    unread_answers: int | None = field(
        "unread_answers", "The session unread answers.", None
    )
    is_unread: bool | None = field("is_unread", "The session is unread.", None)
    match: _types.SessionMatch | None = field("match", "The session match.", None)
    _event_streams: WeakSet[_streams._SyncStream | _streams._AsyncStream]

    @classmethod
    @operation("Session.list", kind="classmethod", result=_page)
    def list(
        cls,
        search: str | None = None,
        *,
        limit: int | None = None,
        cursor: str | None = None,
        include_empty: bool | None = None,
    ) -> Page[Session]:
        """List sessions or search for matching sessions.

        Set `include_empty` to include sessions with no title or turns in the list.
        """
        ...

    @classmethod
    @operation("Session.list_runtimes", kind="classmethod")
    def list_runtimes(cls) -> builtins.list[_types.RuntimeRuntimeDescriptor]:
        """List the session runtimes that the gateway reports.

        HTTP clients may reuse the catalog for up to one second. Call
        `client.clear_runtime_cache()` to force a fresh request.
        """
        ...

    @classmethod
    @operation("Session.get", kind="classmethod", result=_session)
    def get(cls, id: str) -> Session:
        """Get the session with this id."""
        ...

    @classmethod
    @operation("Session.current", kind="classmethod", result=_session)
    def current(cls) -> Session:
        """Get the session bound to this block."""
        ...

    @classmethod
    @operation("Session.create", kind="classmethod", result=_created)
    def create(
        cls,
        *,
        provider: str | None = None,
        model: str | None = None,
        spaces: builtins.list[Space | str] | None = None,
        root: str | None = None,
        channel: str | None = None,
        title: str | None = None,
        idempotency_key: str | None = None,
        is_child: bool | None = None,
        runtime_id: str | None = None,
        timeout: float | None = None,
    ) -> Session:
        """Make a session with the specified model and root.

        Pass each Space in `spaces` as a `Space` or its ID.
        Omit `runtime_id` to use the runtime configured on the gateway.
        The runtime does not change after creation.
        A retry with the same `idempotency_key` returns the same session.
        Only an extension with a bound session can set `is_child` to true.
        """
        ...

    @classmethod
    @operation("Session.restore", kind="classmethod", result=_session)
    def restore(
        cls,
        data: bytes,
        *,
        root: str | None = None,
        space_id: str | None = None,
        key: str | None = None,
        timeout: float | None = None,
    ) -> Session:
        """Restore a session from snapshot data."""
        ...

    @classmethod
    @operation("Session.options", kind="classmethod")
    def options(cls, project: str | PathLike[str]) -> SessionOptions:
        """Make session options for this project."""
        ...

    @classmethod
    @operation("Session.snapshot_manifest", kind="classmethod", pure=True)
    def snapshot_manifest(cls, data: bytes) -> dict[str, JSONValue]:
        """Read the manifest from snapshot data."""
        return snapshot_manifest(data)

    @operation("Session.send", kind="method")
    def send(
        self,
        request: str,
        *,
        idempotency_key: str | None = None,
        **options: Unpack[_types.SessionSendOptions],
    ) -> _vis.types.Turn:
        """Send a request and return the turn without waiting for it."""
        ...

    @operation("Session.run", kind="method")
    def run(
        self,
        request: str,
        *,
        timeout: float = 300,
        response_model: type[_ResponseModel] | None = None,
        max_corrections: int = 2,
        **options: Unpack[_types.SessionRunOptions],
    ) -> _types.TurnRecord | _ResponseModel:
        """Send a request and wait for the turn result."""
        ...

    @operation("Session.goal", kind="method")
    def goal(
        self,
        objective: str,
        *,
        iteration_budget: int | None = None,
        idempotency_key: str | None = None,
        **options: Unpack[_types.SessionGoalOptions],
    ) -> _vis.types.Turn:
        """Start a turn that works toward this objective."""
        ...

    @operation(
        "Session.goals",
        kind="method",
        result=lambda raw, maker: _field(raw, "goals", list),
    )
    def goals(self) -> builtins.list[_types.SessionGoal]:
        """List the goals of this session, oldest first. The last one is the present goal."""
        ...

    @operation("Session.control_goal", kind="method")
    def control_goal(self, action: Literal["pause", "clear"]) -> _types.SessionGoal:
        """Pause or clear the goal at once, without a turn."""
        ...

    @operation("Session.fork", kind="method", result=_session)
    def fork(self, through_turn_id: str | None = None) -> Session:
        """Make a new session from this session's history."""
        ...

    @operation("Session.read", kind="method", result=_session)
    def read(self) -> Session:
        """Return a handle with the current session fields."""
        ...

    @operation("Session.update", kind="method", result=_session)
    def update(self, **fields: Unpack[_types.SessionUpdateFields]) -> Session:
        """Change the specified fields and return a handle with the updated fields."""
        ...

    @operation("Session.delete", kind="method", result=lambda raw, maker: None)
    def delete(self) -> None:
        """Delete this session."""
        ...

    @operation("Session.cancel", kind="method")
    def cancel(self, *, idempotency_key: str | None = None) -> _types.TurnCancel:
        """Stop the turn that runs now. With a key, stop only the turn of that submission."""
        ...

    @operation("Session.turn", kind="method")
    def turn(self, turn_id: str) -> _types.TurnRecord:
        """Read one turn record from this session."""
        ...

    @operation(
        "Session.turns",
        kind="method",
        result=lambda raw, maker: _field(raw, "turns", list),
    )
    def turns(
        self, **query: str | int | float | bool | None
    ) -> builtins.list[_types.TurnRecord]:
        """List turn records that match the query."""
        ...

    @operation("Session.artifacts", kind="method")
    def artifacts(
        self, **query: str | int | float | bool | None
    ) -> _types.SessionArtifacts:
        """Read the artifact inventory for this session."""
        ...

    @operation("Session.export", kind="method")
    def export(self) -> bytes:
        """Return a snapshot of this session and its children for `Session.restore`."""
        ...

    @operation("Session.transcript", kind="method")
    def transcript(
        self, *, format: str = "json", **query: str | int | float | bool | None
    ) -> Response:
        """Read the session transcript in the specified format."""
        ...

    @operation(
        "Session.events", kind="method", stream=True, stream_handle=_event_stream
    )
    def events(
        self,
        *,
        cursor: int = 0,
        reconnects: int = 3,
        retry_delay: float = 0.2,
        idle_timeout: float | None = None,
    ) -> Iterator[Event]:
        """Read session events from this cursor, with bounded reconnects.

        If the cursor is outside the stored range, the stream sends
        `event.elided` with reason `replay_unavailable` at the current head.
        Read the stored state again. The stream then continues with live events.
        Use `idle_timeout` to end a quiet stream, or close it to stop reading
        without cancelling a turn.
        """
        ...

    @overload
    def history(
        self,
        *,
        turn: int | None = None,
        from_turn: int | None = None,
        to_turn: int | None = None,
        search: None = None,
    ) -> _histories.History: ...

    @overload
    def history(
        self,
        *,
        turn: int | None = None,
        from_turn: int | None = None,
        to_turn: int | None = None,
        search: str,
    ) -> _histories.Matches: ...

    @operation("Session.history", kind="method", result=_history)
    def history(
        self,
        *,
        turn: int | None = None,
        from_turn: int | None = None,
        to_turn: int | None = None,
        search: str | None = None,
    ) -> _histories.History | _histories.Matches:
        """Read the history of this session, as the sandbox `read_session` does.

        The index holds turns, iterations, blocks, shells and routing failures.
        `turn` or `from_turn` and `to_turn` select turns; `search` returns
        matching lines. Long texts are handles: `text.read()` returns the whole
        text (`await text.read()` in the async client).
        """
        ...

    @operation("Session.model", kind="method", result=_model)
    def model(self) -> _models.SessionModel:
        """Read the model for the next turn."""
        ...

    @operation("Session.select_model", kind="method", result=_model)
    def select_model(self, provider: str, model: str) -> _models.SessionModel:
        """Set the model for the next turn."""
        ...

    @operation("Session.reset_model", kind="method", result=_model)
    def reset_model(self) -> _models.SessionModel:
        """Use the default model for the next turn."""
        ...

    @operation("Session.spaces", kind="method", result=_spaces)
    def spaces(self) -> builtins.list[Space]:
        """Read the Spaces that hold this session."""
        ...

    @operation("Session.add_space", kind="method", result=_session)
    def add_space(self, space: Space | str) -> Session:
        """Add this session to a Space. Its other Spaces do not change."""
        ...

    @operation("Session.remove_space", kind="method", result=_session)
    def remove_space(self, space: Space | str) -> Session:
        """Take this session out of a Space."""
        ...
