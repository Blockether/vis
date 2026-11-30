"""Sessions that run turns and keep their results."""

from __future__ import annotations

import builtins
from collections.abc import Iterator
from os import PathLike
from typing import TYPE_CHECKING, Any, Generic, TypedDict, TypeVar, cast
from weakref import WeakSet

import blockether.vis as _vis
from blockether.vis._backend._transport import SessionOptions, _field, snapshot_manifest
from blockether.vis._ops import Entity, Maker, operation
from blockether.vis._wire import _LazyModule
from blockether.vis.types import (
    Event,
    JSONValue,
    Response,
    SessionArtifacts,
    SessionInspect,
    SessionRecord,
    TurnCancel,
    TurnRecord,
)

from .group import Group

if TYPE_CHECKING:
    from .. import _models
else:
    _models = _LazyModule("blockether.vis._models")

_T = TypeVar("_T")
_ResponseModel = TypeVar("_ResponseModel")


class Page(TypedDict, Generic[_T], total=False):
    """A page of sessions and the information to get the next page."""

    sessions: list[_T]
    total: int
    limit: int | None
    has_more: bool
    next_cursor: str | None


def _session(raw: Any, maker: Maker) -> Session:
    if isinstance(raw, dict) and "session" in raw:
        raw = raw["session"]
    return maker.make(Session, raw)


def _created(raw: Any, maker: Maker) -> Session:
    _field(raw, "id", str)
    return maker.make(Session, raw)


def _page(raw: dict, maker: Maker) -> Page[Session]:
    return cast(
        Page[Session], {**raw, "sessions": maker.many(Session, raw["sessions"])}
    )


def _model(raw: Any, maker: Maker) -> _models.SessionModel:
    cls = _models.SessionModel
    return raw if isinstance(raw, cls) else cls.from_wire(raw)


def _group(raw: Any, maker: Maker) -> Group | None:
    from .group import Group

    return None if raw is None else maker.make(Group, raw)


def _event_stream(source: Any, args: dict[str, Any]) -> Any:
    session = args["self"]
    if (streams := getattr(session, "_event_streams", None)) is None:
        session._event_streams = streams = WeakSet()
    streams.add(source)
    return source


class Session(Entity):
    """A Vis session that belongs to one client."""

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
        group: Group | str | None = None,
        root: str | None = None,
        channel: str | None = None,
        title: str | None = None,
        idempotency_key: str | None = None,
        is_child: bool | None = None,
        timeout: float | None = None,
    ) -> Session:
        """Make a session with the specified model, group, and workspace.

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
        group_id: str | None = None,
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
        self, request: str, *, idempotency_key: str | None = None, **options: Any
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
        **options: Any,
    ) -> TurnRecord | _ResponseModel:
        """Send a request and wait for the turn result."""
        ...

    @operation("Session.goal", kind="method")
    def goal(
        self,
        objective: str,
        *,
        iteration_budget: int | None = None,
        idempotency_key: str | None = None,
        **options: Any,
    ) -> _vis.types.Turn:
        """Start a turn that works toward this objective."""
        ...

    @operation("Session.fork", kind="method", result=_session)
    def fork(self, through_turn_id: str | None = None) -> Session:
        """Make a new session from this session's history."""
        ...

    @operation("Session.read", kind="method")
    def read(self) -> SessionRecord:
        """Read the current session record."""
        ...

    @operation("Session.update", kind="method")
    def update(self, **fields: Any) -> SessionRecord:
        """Change the specified fields and return the session record."""
        ...

    @operation("Session.delete", kind="method", result=lambda raw, maker: None)
    def delete(self) -> None:
        """Delete this session."""
        ...

    @operation("Session.cancel", kind="method")
    def cancel(self, *, idempotency_key: str | None = None) -> TurnCancel:
        """Cancel the active work in this session."""
        ...

    @operation("Session.turn", kind="method")
    def turn(self, turn_id: str) -> TurnRecord:
        """Read one turn record from this session."""
        ...

    @operation(
        "Session.turns",
        kind="method",
        result=lambda raw, maker: _field(raw, "turns", list),
    )
    def turns(
        self, **query: str | int | float | bool | None
    ) -> builtins.list[TurnRecord]:
        """List turn records that match the query."""
        ...

    @operation("Session.artifacts", kind="method")
    def artifacts(self, **query: str | int | float | bool | None) -> SessionArtifacts:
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

        Save the stream's cursor to resume later. A new gateway can reset it.
        Use `idle_timeout` to end a quiet stream, or close it to stop reading
        without cancelling a turn.
        """
        ...

    @operation("Session.inspect", kind="method")
    def inspect(
        self,
        *,
        view: str = "index",
        turn: int | None = None,
        iteration: int | None = None,
        block: int | None = None,
        offset: int | None = None,
        limit: int | None = None,
        search: str | None = None,
    ) -> SessionInspect:
        """Inspect a part of the session history."""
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

    @operation("Session.group", kind="method", result=_group)
    def group(self) -> Group | None:
        """Read the group of this session."""
        ...

    @operation("Session.assign_group", kind="method")
    def assign_group(self, group: Group | str | None) -> SessionRecord:
        """Move this session to a group or remove it from its group."""
        ...
