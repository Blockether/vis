"""Council operations within the selected session scope."""

from __future__ import annotations

from collections.abc import Callable, Generator
from typing import Any, cast

import blockether.vis as _vis
from blockether.vis import _binding, errors
from blockether.vis._contracts import validate
from blockether.vis._ops import Entity, Maker, operation
from blockether.vis.types import (
    AgentsTimeline,
    CouncilEntryPage,
    CouncilEntryRecord,
    CouncilOwner,
    CouncilThreadPage,
)

from ._council_records import CouncilEntry, CouncilMember, CouncilPage, CouncilThread
from ._council_tasks import (
    AsyncSubagentTask,
    CouncilWatch,
    Subagent,
    SubagentRecord,
    SubagentTask,
)


def _entry(raw: Any, maker: Maker) -> CouncilEntry:
    if isinstance(raw, dict):
        return CouncilEntry.from_wire(cast("CouncilEntryRecord", raw))
    return raw


def _members(raw: Any, maker: Maker) -> list[CouncilMember]:
    return [CouncilMember(**row) if isinstance(row, dict) else row for row in raw]


def _entry_page(raw: Any, maker: Maker) -> CouncilPage[CouncilEntry]:
    return CouncilPage.from_wire(
        cast("CouncilEntryPage", raw), CouncilEntry.from_wire, "entry_page"
    )


def _thread_page(raw: Any, maker: Maker) -> CouncilPage[CouncilThread]:
    return CouncilPage.from_wire(
        cast("CouncilThreadPage", raw), lambda row: CouncilThread(**row), "thread_page"
    )


def _page_request(args: dict[str, Any]) -> None:
    validate(
        "council",
        "page_request",
        {
            key: args[key]
            for key in ("after", "limit", "thread_id")
            if args.get(key) is not None
        },
    )


def _get_request(args: dict[str, Any]) -> None:
    validate("council", "get_request", {"entry_id": args["entry_id"]})


def _request(
    name: str, *keys: str, contract: str = "agents"
) -> Callable[[dict[str, Any]], None]:
    def check(args: dict[str, Any]) -> None:
        validate(
            contract, name, {key: args[key] for key in keys if args[key] is not None}
        )

    return check


def _run_request(args: dict[str, Any]) -> None:
    owner = args["self"]

    def reference(value: Any) -> Any:
        if isinstance(value, AsyncSubagentTask):
            value = value._subagent
        if isinstance(value, SubagentTask):
            if not value._owns(owner._binding.backend, owner._data.get("session_id")):
                raise ValueError("the SubagentTask belongs to another session")
            return value.session_id
        return value

    def normalize(task: Any) -> Any:
        if not isinstance(task, dict):
            return task
        task = task.copy()
        if isinstance(task.get("after"), list):
            task["after"] = [reference(child) for child in task["after"]]
        return task

    if isinstance(tasks := args["tasks"], list):
        args["tasks"] = [normalize(task) for task in tasks]
    validate("agents", "run", {"tasks": args["tasks"]})


def _spawned(raw: Any, maker: Maker) -> Subagent:
    return Subagent.from_wire(raw)


def _record(raw: Any, maker: Maker) -> SubagentRecord:
    rows = SubagentRecord.many(raw)
    if len(rows) != 1:
        raise errors.ProtocolError("Expected one subagent record")
    return rows[0]


def _timeline(raw: Any, maker: Maker) -> AgentsTimeline:
    return validate("agents", "timeline", raw)


class Council(Entity):
    """A Council scope in which sessions can exchange messages and work."""

    @property
    def group_id(self) -> str | None:
        """Return the local Council scope ID, if it has one."""
        if (failure := self._data.get("_binding_error")) is not None:
            raise errors.GatewayError(*failure)
        return self._data.get("group_id", self._data.get("default_group_id"))

    @property
    def id(self) -> str:
        """Return the id of the group, or of the session for a private council."""
        if self._data.get("_binding_error") is None and self.group_id is not None:
            return self.group_id
        return self._data.get("session_id") or _binding.session_id(self._binding)

    def __hash__(self) -> int:
        return hash((type(self).__name__, self.id))

    @operation("Council", kind="constructor")
    def __init__(
        self,
        group: _vis.Group | str | None = None,
        *,
        session: _vis.Session | None = None,
    ) -> None:
        """Get Council for a Private Space or the selected session’s scope."""
        ...

    def _async_await(self) -> Generator[Any, None, Council]:
        """Wait for the async council handle and return it."""
        if (started := getattr(self, "_started", None)) is not None:
            yield from started.__await__()
        return self

    @operation("Council.members", kind="method", result=_members)
    def members(self) -> list[CouncilMember]:
        """List the sessions in this council."""
        ...

    @operation(
        "Council.owners",
        kind="method",
        validate=_request("owners_request", "paths", "revision", contract="council"),
    )
    def owners(
        self, paths: list[str] | None = None, *, revision: str | None = None
    ) -> list[CouncilOwner]:
        """Name the sessions that changed paths in this workspace.

        Rows are candidates, never one culprit, highest confidence first.
        `source` is journal (Review journal), revision (content at the Git
        revision), metadata (a Vis-Session commit trailer) or unknown.
        """
        ...

    @operation("Council.publish", kind="method", result=_entry)
    def publish(
        self,
        content: str,
        *,
        thread_id: int | None = None,
        title: str | None = None,
        ping: list[str] | dict[str, list[str]] | str | None = None,
        idempotency_key: str | None = None,
        reply_required: bool = False,
        reply_to: int | None = None,
        files: dict[str, list[str]] | None = None,
    ) -> CouncilEntry:
        """Send a message to the council."""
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
            "iteration_budget",
            "files",
            "key",
        ),
    )
    def spawn(
        self,
        task: str,
        *,
        title: str | None = None,
        role: str | None = None,
        iteration_budget: int | None = None,
        files: dict[str, list[str]] | None = None,
        key: str | None = None,
    ) -> Subagent:
        """Start one subagent for this task."""
        ...

    @operation("Council.run", kind="method", validate=_run_request)
    def run(self, tasks: list[str | dict[str, Any]]) -> list[SubagentTask]:
        """Start the specified subagent tasks."""
        ...

    @operation("Council.wait", kind="method")
    def wait(
        self, session_ids: list[str] | None = None, timeout: float | None = None
    ) -> Any:
        """Wait for an event from the selected sessions."""
        ...

    @operation("Council.timeline", kind="method", result=_timeline)
    def timeline(self, session_id: str) -> AgentsTimeline:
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
        "Council.extend",
        kind="method",
        result=_record,
        validate=_request("extend", "session_id", "iterations"),
    )
    def extend(self, session_id: str, iterations: int) -> SubagentRecord:
        """Add iterations to the subagent's budget."""
        ...

    @operation(
        "Council.deny",
        kind="method",
        result=_record,
        validate=_request("deny", "session_id", "reason"),
    )
    def deny(self, session_id: str, reason: str) -> SubagentRecord:
        """Deny a request for more iterations."""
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

    @operation(
        "Council.grant",
        kind="method",
        result=_record,
        validate=_request("grant", "session_id", "files"),
    )
    def grant(self, session_id: str, files: dict[str, list[str]]) -> SubagentRecord:
        """Give a subagent access to the specified files."""
        ...
