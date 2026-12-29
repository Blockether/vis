"""Council operations within the selected session scope."""

from __future__ import annotations

from collections.abc import Callable, Generator, Sequence
from typing import TYPE_CHECKING, Literal, TypedDict, cast

import blockether.vis as _vis
from blockether.vis import _binding, errors
from blockether.vis._contracts import validate
from blockether.vis._ops import Entity, Maker, operation
from blockether.vis._wire import _LazyModule

from ._council_records import CouncilEntry, CouncilMember, CouncilPage, CouncilThread
from ._council_tasks import (
    AsyncSubagentTask,
    CouncilTask,
    CouncilWatch,
    Subagent,
    SubagentRecord,
    SubagentTask,
)

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._backend import Args
    from blockether.vis._types_generated import (
        AgentsAgent,
        AgentsRecord,
        CouncilMemberRecord,
    )
else:
    _types = _LazyModule("blockether.vis._types_generated")


class CouncilData(TypedDict, total=False):
    """What a handle keeps of its Council. `CouncilBinding` is the wire answer."""

    session_id: str
    space_id: str | None
    activation_id: str | None
    _is_implied: bool
    _binding_error: tuple[int, str] | None


def _entry(raw: _types.CouncilEntryRecord | CouncilEntry, maker: Maker) -> CouncilEntry:
    return raw if isinstance(raw, CouncilEntry) else CouncilEntry.from_wire(raw)


def _members(
    raw: list[CouncilMemberRecord | CouncilMember], maker: Maker
) -> list[CouncilMember]:
    return [CouncilMember(**row) if isinstance(row, dict) else row for row in raw]


def _entry_page(
    raw: _types.CouncilEntryPage, maker: Maker
) -> CouncilPage[CouncilEntry]:
    return CouncilPage.from_wire(raw, CouncilEntry.from_wire, "entry_page")


def _thread_page(
    raw: _types.CouncilThreadPage, maker: Maker
) -> CouncilPage[CouncilThread]:
    return CouncilPage.from_wire(raw, lambda row: CouncilThread(**row), "thread_page")


def _page_request(args: Args) -> None:
    validate(
        "council",
        "page_request",
        {
            key: args[key]
            for key in ("after", "limit", "thread_id")
            if args.get(key) is not None
        },
    )


def _get_request(args: Args) -> None:
    validate("council", "get_request", {"entry_id": args["entry_id"]})


def _request(name: str, *keys: str, contract: str = "agents") -> Callable[[Args], None]:
    def check(args: Args) -> None:
        given = {key: value for key, value in args.items() if key in keys}
        validate(contract, name, {k: v for k, v in given.items() if v is not None})

    return check


def _run_request(args: Args) -> None:
    # A check runs before the call, so `self` is still the handle.
    owner = cast(Council, args["self"])

    def reference(value: str | SubagentTask | AsyncSubagentTask) -> str:
        if isinstance(value, AsyncSubagentTask):
            value = value._subagent
        if isinstance(value, SubagentTask):
            if not value._owns(owner._binding.backend, owner._data.get("session_id")):
                raise ValueError("the SubagentTask belongs to another session")
            return value.session_id
        return value

    def normalize(task: CouncilTask) -> CouncilTask:
        # The contract refuses a task of another type below.
        if isinstance(task, dict) and isinstance(after := task.get("after"), list):
            return {**task, "after": [reference(child) for child in after]}
        return task

    if isinstance(tasks := args["tasks"], list):
        args["tasks"] = [normalize(task) for task in tasks]
    validate("agents", "run", {"tasks": args["tasks"]})


def _spawned(raw: AgentsAgent, maker: Maker) -> Subagent:
    return Subagent.from_wire(raw)


def _record(raw: list[AgentsRecord], maker: Maker) -> SubagentRecord:
    rows = SubagentRecord.many(raw)
    if len(rows) != 1:
        raise errors.ProtocolError("Expected one subagent record")
    return rows[0]


def _timeline(raw: _types.AgentsTimeline, maker: Maker) -> _types.AgentsTimeline:
    return validate("agents", "timeline", raw)


class Council(Entity[CouncilData]):
    """A Council scope in which sessions can exchange messages and work."""

    @property
    def space_id(self) -> str | None:
        """Return the Space of this Council. It is None when Vis must pick the Space."""
        if (failure := self._data.get("_binding_error")) is not None:
            raise errors.GatewayError(*failure)
        return self._data.get("space_id")

    @property
    def id(self) -> str:
        """Return the id of the Space, or of the session for a private council."""
        if self._data.get("_binding_error") is None and self.space_id is not None:
            return self.space_id
        return self._data.get("session_id") or _binding.session_id(self._binding)

    def __hash__(self) -> int:
        return hash((type(self).__name__, self.id))

    @operation("Council", kind="constructor")
    def __init__(
        self,
        space: _vis.Space | str | None = None,
        *,
        session: _vis.Session | None = None,
    ) -> None:
        """Get the Council of a Space, or of the only Space of the session."""
        ...

    def _async_await(self) -> Generator[object, None, Council]:
        """Wait for the async council handle and return it."""
        if (started := getattr(self, "_started", None)) is not None:
            yield from started.__await__()
        return self

    @operation("Council.members", kind="method", result=_members)
    def members(self) -> list[CouncilMember]:
        """List the sessions in this council."""
        ...

    @operation("Council.publish", kind="method", result=_entry)
    def publish(
        self,
        content: str,
        *,
        thread_id: int | None = None,
        title: str | None = None,
        ping: list[str] | Literal["all"] | None = None,
        idempotency_key: str | None = None,
        reply_required: bool = False,
        reply_to: int | None = None,
    ) -> CouncilEntry:
        """Send a message. Set ping to a list of session IDs or "all"."""
        ...

    @operation("Council.get", kind="method", result=_entry, validate=_get_request)
    def get(self, entry_id: int) -> CouncilEntry:
        """Read the full content of the selected entry in this council."""
        ...

    @operation(
        "Council.read", kind="method", result=_entry_page, validate=_page_request
    )
    def read(
        self, *, thread_id: int | None = None, after: int = 0, limit: int = 50
    ) -> CouncilPage[CouncilEntry]:
        """Read a page of messages without acknowledging any ping."""
        ...

    @operation(
        "Council.threads", kind="method", result=_thread_page, validate=_page_request
    )
    def threads(self, *, after: int = 0, limit: int = 50) -> CouncilPage[CouncilThread]:
        """List thread roots in entry order. Replies do not reorder them."""
        ...

    @operation("Council.wake", kind="method", result=_entry)
    def wake(
        self,
        content: str,
        *,
        thread_id: int | None = None,
        title: str | None = None,
        idempotency_key: str | None = None,
    ) -> CouncilEntry:
        """Send a ping to the bound session. Only managed idle subagents wake."""
        ...

    @operation(
        "Council.spawn",
        kind="method",
        result=_spawned,
        validate=_request(
            "spawn",
            "task",
            "title",
            "role",
            "key",
        ),
    )
    def spawn(
        self,
        task: str,
        *,
        title: str,
        role: str | None = None,
        key: str | None = None,
    ) -> Subagent:
        """Start one subagent for this task. The title is its short name for people."""
        ...

    @operation("Council.run", kind="method", validate=_run_request)
    def run(self, tasks: Sequence[CouncilTask]) -> list[SubagentTask]:
        """Start subagent tasks. Each one needs a ``title`` and a ``task``."""
        ...

    @operation("Council.wait", kind="method")
    def wait(
        self, session_ids: list[str] | None = None, timeout: float | None = None
    ) -> _types.CouncilWatchTask:
        """Wait for an event from the selected sessions."""
        ...

    @operation("Council.timeline", kind="method", result=_timeline)
    def timeline(self, session_id: str) -> _types.AgentsTimeline:
        """Read the activity of the selected subagent."""
        ...

    @operation(
        "Council.changed",
        kind="method",
        validate=_request("council_watch_request", "after", contract="gateway"),
    )
    def changed(self, *, after: str | None = None) -> CouncilWatch:
        """Watch for changes after this cursor."""
        ...

    @operation(
        "Council.answer",
        kind="method",
        result=_record,
        validate=_request("answer", "session_id", "text"),
    )
    def answer(self, session_id: str, text: str) -> SubagentRecord:
        """Send an answer to a subagent question."""
        ...
