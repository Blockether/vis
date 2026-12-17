"""Council task handles and the records returned by managed subagents."""

from __future__ import annotations

import asyncio
import threading
import time
from abc import abstractmethod
from collections.abc import Generator, Mapping, Sequence
from concurrent.futures import Future
from contextlib import closing
from contextvars import copy_context
from dataclasses import dataclass
from typing import (
    TYPE_CHECKING,
    Any,
    Generic,
    Literal,
    Protocol,
    TypeAlias,
    TypeVar,
    cast,
)

from blockether.vis._contracts import validate
from blockether.vis._task_future import HostFuture
from blockether.vis.errors import GatewayError, ProtocolError, TransportError
from blockether.vis.types import (
    AgentsRecord,
    AgentsSubagentTask,
    CouncilReadiness,
    CouncilWatchTask,
    Task,
    TaskKind,
    TaskStatus,
)

if TYPE_CHECKING:
    from blockether.vis._backend._routes import RouteBackend

_T = TypeVar("_T")


_Settlement: TypeAlias = (
    tuple[Literal["done"], _T]
    | tuple[Literal["running", "cancelled"], None]
    | tuple[Literal["failed"], BaseException]
)


class _TaskSession(Protocol):
    @property
    def id(self) -> str: ...

    def _call(
        self,
        method: str,
        suffix: str,
        *,
        path: Mapping[str, object],
        query: Mapping[str, str] | None = None,
    ) -> Any: ...


class _SessionTask(HostFuture[_T], Generic[_T]):
    _kind: TaskKind

    def __init__(self, session: _TaskSession, task_id: str, kind: TaskKind) -> None:
        super().__init__()
        self._session = session
        self._task_id = task_id
        self._kind = kind

    @property
    def task_id(self) -> str:
        """The identity of this Task in its owning session."""
        return self._task_id

    def _status(self) -> TaskStatus:
        return self._checked_status(
            self._session._call(
                "GET",
                "/tasks/:task-id",
                path={"task-id": self.task_id},
                query={"include_record": "true"},
            )
        )

    async def _astatus(self, owner: _TaskOwner) -> TaskStatus:
        return self._checked_status(
            await owner._acall(
                "GET",
                "/tasks/:task-id",
                path={"task-id": self.task_id},
                query={"include_record": "true"},
            )
        )

    def _checked_status(self, raw: Any) -> TaskStatus:
        answer: TaskStatus = validate("gateway", "task_status", raw)
        task = answer["task"]
        if (task["kind"], task["id"], task["session_id"]) != (
            self._kind,
            self.task_id,
            self._session.id,
        ):
            raise ProtocolError("Task status does not match the session Task")
        return answer

    def cancel(self, msg: object = None) -> bool:
        """Ask the owning session to interrupt this work."""
        if self.done():
            return False
        return self._cancel_requested(
            self._session._call(
                "POST",
                "/tasks/:task-id/cancel",
                path={"task-id": self.task_id},
            )
        )

    async def _acancel(self, owner: _TaskOwner) -> bool:
        if self.done():
            return False
        return self._cancel_requested(
            await owner._acall(
                "POST",
                "/tasks/:task-id/cancel",
                path={"task-id": self.task_id},
            )
        )

    @staticmethod
    def _cancel_requested(raw: Any) -> bool:
        return validate("gateway", "task_cancel", raw)["requested"]

    def _settle_cancelled(self) -> None:
        super().cancel()

    def _settlement(self) -> _Settlement[_T]:
        return self._outcome(self._status())

    def _outcome(self, answer: TaskStatus) -> _Settlement[_T]:
        row = answer["task"]
        state = row["state"]
        if state == "done":
            return state, self._result_from(answer)
        if state == "cancelled":
            if row.get("cancel_reason") != "worker_death" or "record" in answer:
                self._cancelled_record(answer)
            return state, None
        if state == "running":
            return state, None
        return "failed", RuntimeError(row.get("error") or f"Task {self.task_id} failed")

    @abstractmethod
    def _result_from(self, answer: TaskStatus) -> _T:
        raise NotImplementedError

    def _cancelled_record(self, answer: TaskStatus) -> None:
        pass


class CouncilWatch(_SessionTask[CouncilReadiness]):
    """A wait for the next change of a Council, as a future that the host settles."""

    def _result_from(self, answer: TaskStatus | CouncilWatchTask) -> CouncilReadiness:
        return cast(
            CouncilReadiness,
            validate("gateway", "council_readiness", answer.get("value")),
        )

    def _acknowledge(self) -> None:
        try:
            self._session._call(
                "POST", "/tasks/:task-id/acknowledge", path={"task-id": self.task_id}
            )
        except (GatewayError, TransportError):
            # A receipt can have expired or the gateway can predate this route.
            # Acknowledgement does not change the result we already read.
            pass

    async def _aacknowledge(self, owner: _TaskOwner) -> None:
        try:
            await owner._acall(
                "POST", "/tasks/:task-id/acknowledge", path={"task-id": self.task_id}
            )
        except (GatewayError, TransportError):
            pass


@dataclass(frozen=True, slots=True)
class Subagent:
    """One subagent session: its task, status, budget and route."""

    session_id: str
    parent_id: str
    leader_id: str
    team_id: str
    task: str
    status: str
    iteration_budget: int
    iterations_used: int
    role: str | None = None
    provider: str | None = None
    model: str | None = None
    pending_input: bool = False
    question: str | None = None
    question_entry_id: int | None = None
    budget_request: dict[str, Any] | None = None
    files_request: dict[str, Any] | None = None
    activity: str | None = None
    note: str | None = None
    usage: dict[str, Any] | None = None
    files: dict[str, list[str]] | None = None
    title: str | None = None
    result: str | None = None
    outcome: str | None = None
    created_at: int | None = None
    resumed_at: int | None = None
    finished_at: int | None = None
    worked_ms: int | None = None
    busy_started_at: int | None = None
    elapsed_ms: int | None = None

    @classmethod
    def from_wire(cls, value: dict[str, Any]) -> Subagent:
        """Make a subagent from its wire form. Raise ValueError when the data does not match the contract schema."""
        validate("agents", "agent", value)
        return cls(
            **{key: value[key] for key in cls.__dataclass_fields__ if key in value}
        )


@dataclass(frozen=True, slots=True)
class SubagentRecord:
    """The state of one subagent after a control: answer, open question or request.

    ``status`` is ``asking`` when the child waits for its parent. Then ``question``,
    ``budget_request`` or ``files_request`` tells what it needs. ``held`` means that a
    human holds the queue of the child; only a person can release it. ``unknown`` names a
    session that is not a subagent of the caller. ``warning`` reports a file overlap. A child
    that a 429 stopped is ``failed`` with ``error`` (code ``rate_limited``). Another provider
    failure gives code ``provider_failed``. A turn that ended with another error, such as an engine fault, gives
    code ``turn_failed`` and that error as its ``message``. Every record has the same keys
    for each status; a key without a value is ``None``. A running child has values in
    ``notes``, ``messages``, ``step_secs``, ``elapsed_secs`` and ``alerts``: its current
    progress. A child that ended without an answer has its last ``notes``. The verifier
    verdict is ``outcome``: ``passed``, ``failed``, or ``None`` if there is no verdict.
    """

    session_id: str
    status: str
    answer: str | None = None
    question: str | None = None
    question_entry_id: int | None = None
    budget_request: dict[str, Any] | None = None
    files_request: dict[str, Any] | None = None
    files: dict[str, list[str]] | None = None
    iteration_budget: int | None = None
    iterations_used: int | None = None
    warning: str | None = None
    error: dict[str, Any] | None = None
    notes: list[str] | None = None
    messages: list[dict[str, Any]] | None = None
    step_secs: int | None = None
    elapsed_secs: int | None = None
    alerts: list[str] | None = None
    id: str | None = None
    after: list[str] | None = None
    result: str | None = None
    outcome: str | None = None

    def __repr__(self) -> str:
        label = f"{self.id or self.session_id} {self.status}"
        if self.outcome is not None:
            label = (
                f"{self.id or self.session_id} verify: {self.status} [{self.outcome}]"
            )
        if self.status == "asking":
            kind = (
                "budget"
                if self.budget_request is not None
                else ("files" if self.files_request is not None else "question")
            )
            return f"{label} #{self.question_entry_id}; kind: {kind}"
        if self.error and self.error.get("code"):
            message = " ".join(str(self.error.get("message") or "").split())
            code = self.error["code"]
            return f"{label} {code} - {message}" if message else f"{label} {code}"
        if self.result:
            return f"{label} - {' '.join(self.result.split())}"
        return label

    __str__ = __repr__

    @classmethod
    def from_wire(cls, value: AgentsRecord | dict[str, Any]) -> SubagentRecord:
        """Make a subagent record from its wire form. Raise ValueError when the data does not match the contract schema."""
        validate("agents", "record", value)
        return cls(
            **{key: value[key] for key in cls.__dataclass_fields__ if key in value}
        )

    @classmethod
    def many(cls, value: list[dict[str, Any]]) -> tuple[SubagentRecord, ...]:
        """Make a tuple of subagent records from a wire list. Raise ValueError when the data does not match the contract schema."""
        validate("agents", "records", value)
        return tuple(cls.from_wire(row) for row in value)


class SubagentTask(_SessionTask[SubagentRecord]):
    """One attempt of a managed subagent, owned by the session that started it.

    `id` is the child ordinal, `session_id` is the child session and `task_id`
    identifies this attempt. A follow-up keeps the child and gets a new Task.
    Wait with `await task` or either Python wait function. `result()` does not wait.
    Use `record()` for current progress or a pending question. Answer the question
    through Council before waiting for the result. Child failure is a record;
    a transport or Task failure raises an exception.
    """

    _vis_cancel_on_await = True

    def __init__(self, session: _TaskSession, descriptor: AgentsSubagentTask) -> None:
        validate("agents", "subagent_task", descriptor)
        super().__init__(session, descriptor["task_id"], "subagent")
        self._descriptor = descriptor.copy()
        self._terminal_record: SubagentRecord | None = None

    @property
    def id(self) -> str:
        """The child ordinal, such as `a1`."""
        return self._descriptor["id"]

    @property
    def session_id(self) -> str:
        """The session of the child, not the session that owns the Task."""
        return self._descriptor["session_id"]

    def _owns(self, backend: object, session_id: str) -> bool:
        owner = self._session
        return (
            isinstance(owner, _TaskOwner)
            and owner.backend is backend
            and owner.id == session_id
        )

    def _result_from(self, answer: TaskStatus) -> SubagentRecord:
        record = answer.get("record")
        if (
            record is None
            or record["session_id"] != self.session_id
            or record.get("id") not in (None, self.id)
        ):
            raise ProtocolError("Task record does not match the subagent attempt")
        return SubagentRecord.from_wire(record)

    def _cancelled_record(self, answer: TaskStatus) -> None:
        self._terminal_record = self._result_from(answer)

    def _outcome(self, answer: TaskStatus) -> _Settlement[SubagentRecord]:
        outcome = super()._outcome(answer)
        if outcome[0] == "done":
            self._terminal_record = outcome[1]
        return outcome

    def record(self) -> SubagentRecord:
        """Read the current snapshot without waiting for the child to finish."""
        return self._terminal_record or self._result_from(self._status())

    def running(self) -> bool:
        """Return True until this future reaches a final state."""
        return not self.done()


class _AsyncTask(Generic[_T]):
    def __init__(self, task: _SessionTask[_T], owner: _TaskOwner) -> None:
        self._task = task
        self._owner = owner
        task._vis_cancel_on_await = False

    @property
    def task_id(self) -> str:
        return self._task.task_id

    def done(self) -> bool:
        return self._task.done()

    def cancelled(self) -> bool:
        return self._task.cancelled()

    def result(self) -> _T:
        return self._task.result()

    def exception(self) -> BaseException | None:
        return self._task.exception()

    async def cancel(self) -> bool:
        """Ask the owning session to interrupt this work."""
        return await self._task._acancel(self._owner)

    def __await__(self) -> Generator[Any, None, _T]:
        return self._wait().__await__()

    async def _wait(self) -> _T:
        return await self._task


class AsyncSubagentTask(_AsyncTask[SubagentRecord]):
    """An awaitable attempt of a managed subagent on an async client."""

    def __init__(self, task: SubagentTask, owner: _TaskOwner) -> None:
        super().__init__(task, owner)
        self._subagent = task

    @property
    def id(self) -> str:
        return self._subagent.id

    @property
    def session_id(self) -> str:
        return self._subagent.session_id

    def running(self) -> bool:
        return not self.done()

    async def record(self) -> SubagentRecord:
        """Read the current snapshot without waiting for the child to finish."""
        return self._subagent._terminal_record or self._subagent._result_from(
            await self._subagent._astatus(self._owner)
        )

    async def _wait(self) -> SubagentRecord:
        try:
            return await super()._wait()
        except asyncio.CancelledError:
            if not self.done():
                try:
                    await self.cancel()
                except (GatewayError, TransportError):
                    pass
            raise


class AsyncCouncilWatch(_AsyncTask[CouncilReadiness]):
    """An awaitable request for the next change of a Council on an async client."""


@dataclass(frozen=True, slots=True)
class _TaskOwner:
    backend: RouteBackend
    id: str

    def _call(
        self,
        method: str,
        suffix: str,
        *,
        path: Mapping[str, object],
        query: Mapping[str, str] | None = None,
    ) -> Any:
        return self.backend._request(
            method,
            "/v1/sessions/:sid" + suffix,
            {"sid": self.id, **path},
            dict(query or {}),
            None,
            None,
        )

    async def _acall(
        self,
        method: str,
        suffix: str,
        *,
        path: Mapping[str, object],
        query: Mapping[str, str] | None = None,
    ) -> Any:
        return await self.backend._arequest(
            method,
            "/v1/sessions/:sid" + suffix,
            {"sid": self.id, **path},
            dict(query or {}),
            None,
            None,
        )


@dataclass(frozen=True, slots=True)
class _TaskRequest:
    method: str
    suffix: str
    path: Mapping[str, object]
    query: Mapping[str, str] | None = None

    def call(self, owner: _TaskOwner) -> Any:
        return owner._call(self.method, self.suffix, path=self.path, query=self.query)

    async def acall(self, owner: _TaskOwner) -> Any:
        return await owner._acall(
            self.method, self.suffix, path=self.path, query=self.query
        )


def _task_status(task_id: str) -> _TaskRequest:
    return _TaskRequest(
        "GET", "/tasks/:task-id", {"task-id": task_id}, {"include_record": "true"}
    )


def _task_ack(task_id: str) -> _TaskRequest:
    return _TaskRequest("POST", "/tasks/:task-id/acknowledge", {"task-id": task_id})


def _transient(error: GatewayError | TransportError) -> bool:
    if isinstance(error, GatewayError):
        return error.status in {408, 429} or 500 <= error.status < 600
    return not isinstance(error, ProtocolError)


def _cancelled_receipt(
    error: BaseException, row: Task | None, sid: str, kind: TaskKind
) -> bool:
    return (
        isinstance(error, GatewayError)
        and (error.status, error.code) == (404, "task-not-found")
        and row is not None
        and (row["state"], row["kind"], row["session_id"]) == ("cancelled", kind, sid)
    )


_lock = threading.Lock()
_observers: dict[tuple[RouteBackend, str], _Observer] = {}


class _Observer:
    def __init__(self, owner: _TaskOwner) -> None:
        self.owner = owner
        self.pending: dict[str, list[_SessionTask[Any]]] = {}
        self.shells: dict[str, list[_ShellReceipt]] = {}
        self.generation = 0
        self.worker: asyncio.Task[None] | None = None

    def _active(self) -> bool:
        return bool(self.pending or self.shells)

    def _retries(
        self, request: _TaskRequest
    ) -> Generator[_TaskRequest | float, Any, Any]:
        delay = 0.1
        while True:
            try:
                return (yield request)
            except (GatewayError, TransportError) as error:
                backend = self.owner.backend
                if (
                    not _transient(error)
                    or getattr(backend, "_lease_error", None)
                    or getattr(backend, "_closed", False)
                    or getattr(backend, "_closing", False)
                ):
                    raise
                yield delay
                delay = min(delay * 2, 1.0)

    def read(
        self, task_id: str, row: Task | None = None
    ) -> Generator[_TaskRequest | float, Any, None]:
        with _lock:
            handles = tuple(self.pending.get(task_id, ()))
        for handle in handles:
            try:
                raw = yield from self._retries(_task_status(handle.task_id))
                state, value = handle._outcome(handle._checked_status(raw))
            except Exception as error:
                if _cancelled_receipt(error, row, self.owner.id, handle._kind):
                    state, value = "cancelled", None
                else:
                    state, value = "failed", error
            if state == "running":
                continue
            if isinstance(handle, CouncilWatch) and state in {"done", "cancelled"}:
                try:
                    yield _task_ack(handle.task_id)
                except (GatewayError, TransportError):
                    pass
            with _lock:
                group = self.pending[task_id]
                group.remove(handle)
                if not group:
                    del self.pending[task_id]
            if state == "done":
                cast(HostFuture[Any], handle).set_result(value)
            elif state == "cancelled":
                handle._settle_cancelled()
            else:
                handle.set_exception(cast(BaseException, value))

    def plan(self) -> Generator[_TaskRequest | float, Any, None]:
        from blockether.vis._backend._transport import Event

        generation, cursor, barrier = -1, -1, 0
        while True:
            with _lock:
                if not self._active():
                    del _observers[self.key]
                    return
                if generation != self.generation:
                    # A newly admitted task could have ended before this reader saw its receipt.
                    generation, cursor, barrier = self.generation, -1, 0
                watches = tuple(
                    task_id
                    for task_id, handles in self.pending.items()
                    if isinstance(handles[0], CouncilWatch)
                )
                pending = tuple(
                    task_id for task_id in self.pending if task_id not in watches
                )
                read_events = bool(pending or self.shells)
                missing = tuple(
                    receipt
                    for receipts in self.shells.values()
                    for receipt in receipts
                    if receipt.missing and not receipt.future.done()
                )
            # Council watches are not listed and do not publish lifecycle events.
            for task_id in watches:
                yield from self.read(task_id)
            if not read_events:
                yield 0.05
                continue
            reply = yield from self._retries(
                _TaskRequest(
                    "GET",
                    "/events-since",
                    {},
                    {"cursor": str(cursor), "tasks": "true"},
                )
            )
            if (
                not isinstance(reply, dict)
                or not isinstance(reply.get("events"), list)
                or type(reply.get("cursor")) is not int
                or reply["cursor"] < 0
            ):
                raise ProtocolError("malformed Task event page")
            cursor = reply["cursor"]
            for raw in reply["events"]:
                event = Event.from_wire(raw)
                if event.session_id != self.owner.id:
                    raise ProtocolError("Task event does not match the session")
                if event.type == "subscription.ready" and "tasks" in raw:
                    barrier = raw["tasks_seq"]
                    for row in raw["tasks"]:
                        self.shell_ended(row)
                    running = {
                        row["id"] for row in raw["tasks"] if row["state"] == "running"
                    }
                    for task_id in pending:
                        if task_id not in running:
                            yield from self.read(task_id)
                elif event.type == "event.elided" and raw["event_type"] in {
                    "replay",
                    "subscription.ready",
                    "task.ended",
                }:
                    for task_id in pending:
                        yield from self.read(task_id)
                elif event.type == "task.ended" and raw["seq"] > barrier:
                    row = raw["task"]
                    self.shell_ended(row)
                    if row["id"] in pending:
                        yield from self.read(row["id"], row)
                elif event.type == "session.deleted":
                    raise TransportError("Session was deleted before its tasks settled")
            with _lock:
                for receipt in missing:
                    if not receipt.future.done():
                        receipt.future.set_result(False)
            yield 0.05

    def shell_ended(self, row: Task) -> None:
        if (row["kind"], row["state"], row["session_id"]) != (
            "shell",
            "cancelled",
            self.owner.id,
        ):
            return
        with _lock:
            for receipt in self.shells.get(row["id"], ()):
                if not receipt.future.done():
                    receipt.future.set_result(True)

    @property
    def key(self) -> tuple[RouteBackend, str]:
        return self.owner.backend, self.owner.id

    def _failed(self, error: BaseException) -> None:
        with _lock:
            if _observers.get(self.key) is not self:
                return
            del _observers[self.key]
            groups = tuple(self.pending.values())
            self.pending.clear()
            for receipts in self.shells.values():
                for receipt in receipts:
                    if not receipt.future.done():
                        receipt.future.set_result(False)
        for handles in groups:
            for handle in handles:
                if not handle.done():
                    handle.set_exception(error)

    def run(self) -> None:
        with closing(self.plan()) as plan:
            try:
                effect = next(plan)
                while True:
                    try:
                        value = (
                            effect.call(self.owner)
                            if isinstance(effect, _TaskRequest)
                            else time.sleep(effect)
                        )
                    except Exception as error:
                        effect = plan.throw(error)
                    else:
                        effect = plan.send(value)
            except StopIteration:
                pass
            except Exception as error:
                self._failed(error)

    async def arun(self) -> None:
        with closing(self.plan()) as plan:
            try:
                effect = next(plan)
                while True:
                    try:
                        value = (
                            await effect.acall(self.owner)
                            if isinstance(effect, _TaskRequest)
                            else await asyncio.sleep(effect)
                        )
                    except Exception as error:
                        effect = plan.throw(error)
                    else:
                        effect = plan.send(value)
            except StopIteration:
                pass
            except asyncio.CancelledError:
                self._failed(TransportError("Task observation stopped"))
                raise
            except Exception as error:
                self._failed(error)


def _reader(owner: _TaskOwner, is_async: bool) -> _Observer:
    # The caller holds _lock and adds its registration before releasing it.
    key = (owner.backend, owner.id)
    if (observer := _observers.get(key)) is not None:
        return observer
    observer = _observers[key] = _Observer(owner)
    from blockether.vis._backend._routes import _task_reader

    context = copy_context()
    context.run(_task_reader.set, True)
    try:
        if is_async:
            observer.worker = asyncio.create_task(observer.arun(), context=context)
        else:
            threading.Thread(
                target=context.run,
                args=(observer.run,),
                name="vis-task-observer",
                daemon=True,
            ).start()
    except BaseException:
        del _observers[key]
        raise
    return observer


def _observe(
    owner: _TaskOwner, handles: Sequence[_SessionTask[Any]], *, is_async: bool
) -> None:
    with _lock:
        observer = _reader(owner, is_async)
        for handle in handles:
            observer.pending.setdefault(handle.task_id, []).append(handle)
        observer.generation += 1


class _ShellReceipt:
    def __init__(self, owner: _TaskOwner, task_id: str, *, is_async: bool) -> None:
        self.task_id = task_id
        self.missing = False
        self.future: Future[bool] = Future()
        with _lock:
            self.observer = _reader(owner, is_async)
            self.observer.shells.setdefault(task_id, []).append(self)

    def __enter__(self) -> _ShellReceipt:
        return self

    def __exit__(self, *exc: object) -> None:
        with _lock:
            row = self.observer.shells[self.task_id]
            row.remove(self)
            if not row:
                del self.observer.shells[self.task_id]

    def _mark_missing(self) -> None:
        with _lock:
            self.missing = True

    def cancelled(self, timeout: float | None) -> bool:
        self._mark_missing()
        try:
            return self.future.result(timeout)
        except TimeoutError:
            return False

    async def acancelled(self, timeout: float | None) -> bool:
        self._mark_missing()
        try:
            return await asyncio.wait_for(asyncio.wrap_future(self.future), timeout)
        except TimeoutError:
            return False


def _run(
    owner: _TaskOwner, raw: Any, count: int, *, is_async: bool = False
) -> list[SubagentTask]:
    rows = validate("agents", "subagent_tasks", raw)
    if len(rows) != count or len({row["task_id"] for row in rows}) != count:
        raise ProtocolError("Council.run did not return one Task for each input")
    handles = [SubagentTask(owner, row) for row in rows]
    _observe(owner, handles, is_async=is_async)
    return handles


def _watch(owner: _TaskOwner, raw: Any, *, is_async: bool = False) -> CouncilWatch:
    row = validate("gateway", "council_watch_task", raw)
    watch = CouncilWatch(owner, row["id"], row["kind"])
    if "value" in row:
        watch.set_result(watch._result_from(row))
    else:
        _observe(owner, [watch], is_async=is_async)
    return watch
