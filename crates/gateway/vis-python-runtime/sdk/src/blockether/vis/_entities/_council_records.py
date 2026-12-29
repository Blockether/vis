"""Hydrated records for Council responses."""

from __future__ import annotations

from collections.abc import Callable
from dataclasses import dataclass
from typing import TYPE_CHECKING, Generic, Literal, Self, TypeVar, overload

from blockether.vis._contracts import validate
from blockether.vis._wire import apply

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
else:
    from blockether.vis._wire import _LazyModule

    # `types` gives the classes of this file, so it cannot load first.
    _types = _LazyModule("blockether.vis._types_generated")

_Row = TypeVar("_Row")
_Item = TypeVar("_Item", bound="CouncilEntry | CouncilThread", covariant=True)


@dataclass(frozen=True, slots=True)
class CouncilSource:
    """The session step that wrote a Council entry: session, turn, iteration and form."""

    session_id: str
    turn: int | None
    iteration: int | None
    form: int | None
    operation_id: str | None = None
    session_state_id: str | None = None
    session_turn_soul_id: str | None = None
    session_turn_state_id: str | None = None
    session_turn_iteration_id: str | None = None
    tool_call_id: str | None = None

    @classmethod
    def from_wire(cls, data: _types.CouncilSourceRef) -> Self:
        """Make a source reference from its wire form. Raise ValueError when the data does not match the contract schema."""
        validate("council", "source_ref", data)
        return cls(
            data["session_id"],
            (data["scope"] or {}).get("turn"),
            (data["scope"] or {}).get("iter"),
            (data["scope"] or {}).get("next_form"),
            data.get("operation_id"),
            data.get("session_state_id"),
            data.get("session_turn_soul_id"),
            data.get("session_turn_state_id"),
            data.get("session_turn_iteration_id"),
            data.get("tool_call_id"),
        )


@dataclass(frozen=True, slots=True)
class CouncilReply:
    """The reply state of one pinged session for a Council entry."""

    session_id: str
    state: str
    reply_entry_id: int | None = None
    delivered_turn_id: str | None = None
    delivered_at: int | None = None


@dataclass(frozen=True, slots=True)
class CouncilTask:
    """A task that a ping started again in an own subagent."""

    id: str
    session_id: str


@dataclass(frozen=True, slots=True)
class CouncilEntry:
    """One Council message with its author, thread, pings and replies."""

    entry_id: int
    thread_id: int
    space_id: str | None
    content: str
    author_session_id: str
    created_at: int
    source: str
    ping: tuple[str, ...]
    title: str | None = None
    source_ref: CouncilSource | None = None
    reply_required: bool = False
    reply_to: int | None = None
    replies: tuple[CouncilReply, ...] = ()
    tasks: tuple[CouncilTask, ...] = ()

    @classmethod
    def from_wire(cls, data: _types.CouncilEntryRecord) -> Self:
        """Make a Council entry from its wire form. Raise ValueError when the data does not match the contract schema."""
        validate("council", "entry", data)
        record = {
            **data,
            "ping": tuple(data["ping"]),
            "replies": tuple(CouncilReply(**item) for item in data.get("replies", [])),
            "tasks": tuple(
                CouncilTask(item["id"], item["session_id"])
                for item in data.get("tasks", [])
                if "session_id" in item
            ),
            "source_ref": CouncilSource.from_wire(data["source_ref"])
            if "source_ref" in data
            else None,
        }
        return apply(cls, record)


@dataclass(frozen=True, slots=True)
class CouncilMember:
    """One session of a Council, with its title and state."""

    session_id: str
    title: str
    state: str


@dataclass(frozen=True, slots=True)
class CouncilThread:
    """One Council thread: its id, title, author and creation time."""

    thread_id: int
    title: str
    author_session_id: str
    created_at: int


@dataclass(frozen=True, slots=True)
class CouncilPage(Generic[_Item]):
    """One page of Council entries or threads, and the cursor for the next page."""

    entries: tuple[_Item, ...]
    after: int
    has_more: bool

    @overload
    @classmethod
    def from_wire(
        cls,
        data: _types.CouncilEntryPage,
        row: Callable[[_types.CouncilEntryRecord], CouncilEntry],
        definition: Literal["entry_page"],
    ) -> CouncilPage[CouncilEntry]: ...

    @overload
    @classmethod
    def from_wire(
        cls,
        data: _types.CouncilThreadPage,
        row: Callable[[_types.CouncilThreadRecord], CouncilThread],
        definition: Literal["thread_page"],
    ) -> CouncilPage[CouncilThread]: ...

    @classmethod
    def from_wire(
        cls: type[CouncilPage[CouncilEntry | CouncilThread]],
        data: _types.CursorPage[_Row],
        row: Callable[[_Row], CouncilEntry | CouncilThread],
        definition: str,
    ) -> CouncilPage[CouncilEntry | CouncilThread]:
        """Make a page from its wire form. Raise ValueError when the data does not match the contract schema.

        Use `row` to convert each item. Use `definition` to select the Council
        schema.
        """
        validate("council", definition, data)
        return cls(
            tuple(row(item) for item in data["entries"]),
            data["after"],
            data["has_more"],
        )
