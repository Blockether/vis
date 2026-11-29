"""Observe session-owned Tasks through one task-only page loop per owner."""

from __future__ import annotations

import threading
from abc import abstractmethod
from collections.abc import Callable, Iterable, Iterator
from contextvars import Context, copy_context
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
from weakref import WeakKeyDictionary, WeakValueDictionary

from blockether.vis._contracts import validate
from blockether.vis._task_future import HostFuture
from blockether.vis._wire import _DoorRequest

from ._client import EngineClient, ExtensionSession
from .types import (
    CouncilReadiness,
    CouncilWatchTask,
    SessionEvent,
    SubscriptionReady,
    Task,
    TaskKind,
    TaskStatus,
)

if TYPE_CHECKING:
    from .types import StreamEvent

_observers: WeakKeyDictionary[EngineClient, WeakValueDictionary[str, _Observer]] = (
    WeakKeyDictionary()
)
_door_observers: dict[object, list[tuple[_DoorHandle, Context, _DoorRequest]]] = {}
_lock = threading.Lock()
_T = TypeVar("_T")


_Settlement: TypeAlias = (
    tuple[Literal["done"], _T]
    | tuple[Literal["running", "cancelled"], None]
    | tuple[Literal["failed"], BaseException]
)


class _TaskStream(Protocol):
    def __enter__(self) -> _TaskStream: ...
    def __exit__(self, *args: object) -> None: ...
    def __iter__(self) -> Iterator[StreamEvent]: ...
    def close(self) -> None: ...
    def retry_request(self, request: Callable[[], _T]) -> _T: ...


class _DoorHandle(Protocol):
    def done(self) -> bool: ...
    # Each handle reads the answer shape of its own door.
    def _observe_outcome(self, answer: Any) -> None: ...


class _SessionTask(HostFuture[_T], Generic[_T]):
    _kind: TaskKind

    def __init__(self, session: ExtensionSession, task_id: str, kind: TaskKind) -> None:
        super().__init__()
        self._session = session
        self._task_id = task_id
        self._kind = kind

    @property
    def task_id(self) -> str:
        """The identity of this Task in its owning session."""
        return self._task_id

    def _status(self) -> TaskStatus:
        from ._client import ProtocolError

        answer = validate(
            "gateway",
            "task_status",
            self._session._call(
                "GET",
                "/tasks/:task-id",
                path={"task-id": self.task_id},
                query={"include_record": "true"},
            ),
        )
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
        return validate(
            "gateway",
            "task_cancel",
            self._session._call(
                "POST",
                "/tasks/:task-id/cancel",
                path={"task-id": self.task_id},
            ),
        )["requested"]

    def _settle_cancelled(self) -> None:
        super().cancel()

    def _settlement(self) -> _Settlement[_T]:
        answer = self._status()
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
        from ._client import GatewayError, TransportError

        try:
            self._session._client.routes.post_session_task_acknowledge(
                self._session.id, self.task_id
            )
        except (GatewayError, TransportError):
            # A receipt can have expired or the gateway can predate this route.
            # Acknowledgement does not change the result we already read.
            pass


class _AdmittedHandle(Protocol):
    @property
    def _task_id(self) -> str: ...

    @property
    def _kind(self) -> TaskKind: ...

    def _settlement(self) -> _Settlement[object]: ...
    def _settle_cancelled(self) -> None: ...

    def done(self) -> bool: ...

    def set_exception(self, exception: BaseException, /) -> None: ...


_Handles = TypeVar("_Handles", bound=Iterable[_AdmittedHandle])


def _admit(session: ExtensionSession, submit: Callable[[], _Handles]) -> _Handles:
    # Do not open another observer for another Session wrapper of this owner.
    with _lock:
        owners = _observers.setdefault(session._client, WeakValueDictionary())
        observer = owners.get(session.id)
        if observer is None:
            observer = owners[session.id] = _Observer(session)
    return observer.admit(submit)


class _Observer:
    def __init__(self, session: ExtensionSession) -> None:
        self._session = session
        self._lock = threading.Lock()
        self._pending: dict[str, list[_AdmittedHandle]] = {}
        self._stream: _TaskStream | None = None

    def admit(self, submit: Callable[[], _Handles]) -> _Handles:
        with self._lock:
            fresh = self._stream is None
            handles = submit()
            pending = [handle for handle in handles if not handle.done()]
            if not pending:
                return handles
            for handle in pending:
                self._pending.setdefault(handle._task_id, []).append(handle)
            if fresh:
                try:
                    self._stream = stream = _task_events(self._session)
                    threading.Thread(
                        target=self._run,
                        args=(stream,),
                        name="vis-task-observer",
                        daemon=True,
                    ).start()
                except Exception as error:
                    if self._stream is not None:
                        self._stream.close()
                    self._stream = None
                    self._pending.clear()
                    for handle in pending:
                        handle.set_exception(error)
            return handles

    def _run(self, stream: _TaskStream) -> None:
        from ._client import TransportError

        barrier = 0
        try:
            with stream:
                for event in stream:
                    if event.type == "subscription.ready":
                        rows = event.data.get("tasks")
                        if rows is None:
                            continue
                        barrier = cast(int, event.data.get("tasks_seq"))
                        with self._lock:
                            pending = tuple(self._pending)
                        running = {
                            row["id"] for row in rows if row["state"] == "running"
                        }
                        for task_id in pending:
                            if task_id not in running:
                                self._read_all(stream, task_id)
                    elif event.type == "event.elided" and event.data["event_type"] in {
                        "replay",
                        "subscription.ready",
                        "task.ended",
                    }:
                        with self._lock:
                            pending = tuple(self._pending)
                        for task_id in pending:
                            self._read_all(stream, task_id)
                    elif event.type == "task.ended" and event.seq > barrier:
                        row = event.data["task"]
                        self._read_all(stream, row["id"], row)
                    with self._lock:
                        if not self._pending:
                            stream.close()
                            self._stream = None
                            return
                    if event.type == "session.deleted":
                        break
                raise TransportError(
                    "Task observation ended before the host reported an outcome"
                )
        except Exception as error:
            with self._lock:
                self._stream = None
                pending, self._pending = self._pending, {}
            for handles in pending.values():
                for handle in handles:
                    handle.set_exception(error)

    def _read_all(
        self, stream: _TaskStream, task_id: str, row: Task | None = None
    ) -> None:
        with self._lock:
            handles = tuple(self._pending.get(task_id, ()))
        for handle in handles:
            self._read(stream, handle, row)

    def _read(
        self, stream: _TaskStream, handle: _AdmittedHandle, row: Task | None
    ) -> None:
        from ._client import GatewayError

        # A Task admitted during a ready frame may not be in its snapshot yet.
        # Leave it registered when the detail read says it is still running.
        try:
            state, result = stream.retry_request(handle._settlement)
        except Exception as error:
            # Worker loss can remove the receipt before publishing cancellation.
            if (
                isinstance(error, GatewayError)
                and (error.status, error.code) == (404, "task-not-found")
                and row is not None
                and (row["state"], row["kind"], row["session_id"])
                == (
                    "cancelled",
                    handle._kind,
                    self._session.id,
                )
            ):
                state, result = "cancelled", None
            else:
                state, result = "failed", error
        if state == "running":
            return
        if isinstance(handle, CouncilWatch) and state in {"done", "cancelled"}:
            handle._acknowledge()
        with self._lock:
            handles = self._pending[handle._task_id]
            handles.remove(handle)
            if not handles:
                del self._pending[handle._task_id]
        if state == "done":
            cast(HostFuture[object], handle).set_result(result)
        elif state == "cancelled":
            handle._settle_cancelled()
        else:
            handle.set_exception(cast(BaseException, result))


def _observe_door(
    door: object,
    batch: Callable[[list[_DoorRequest]], object],
    handle: _DoorHandle,
    request: _DoorRequest,
) -> None:
    """Read a vector of nonblocking outcomes in one call per door and tick."""
    key = getattr(door, "_task_batch_key", None)
    if key is None:
        key = (id(getattr(door, "__self__", door)), getattr(door, "__name__", None))
    with _lock:
        observer = _door_observers.get(key)
        pending = (handle, copy_context(), request)
        if observer is not None:
            observer.append(pending)
            return
        pending_reads = _door_observers[key] = [pending]
        try:
            threading.Thread(
                target=_poll_door,
                args=(key, batch, pending_reads),
                name="vis-task-door-observer",
                daemon=True,
            ).start()
        except BaseException:
            del _door_observers[key]
            raise


def _poll_door(
    key: object,
    batch: Callable[[list[_DoorRequest]], object],
    pending: list[tuple[_DoorHandle, Context, _DoorRequest]],
) -> None:
    delay = threading.Event()
    interval = 0.02
    while True:
        with _lock:
            snapshot = tuple(pending)
        reading = [read for read in snapshot if not read[0].done()]
        if reading:
            try:
                answers = reading[0][1].run(
                    batch, [request for _, _, request in reading]
                )
                if not isinstance(answers, list) or len(answers) != len(reading):
                    raise ValueError("Malformed Task batch reply")
            except Exception as error:
                answers = [{"state": "failed", "error": error}] * len(reading)
            for (handle, context, _), answer in zip(reading, answers, strict=True):
                context.run(handle._observe_outcome, answer)
        ended = {read[0] for read in snapshot if read[0].done()}
        with _lock:
            changed = len(pending) != len(snapshot) or bool(ended)
            pending[:] = [read for read in pending if read[0] not in ended]
            if not pending:
                del _door_observers[key]
                return
        interval = 0.02 if changed else min(interval * 2, 0.25)
        delay.wait(interval)


def _task_events(session: ExtensionSession) -> _TaskStream:
    from ._client import SessionPollingEvents

    class PollingTasks(SessionPollingEvents):
        def __init__(self, session: ExtensionSession) -> None:
            super().__init__(session)
            self.cursor = -1

        def _poll_idle_timeout(self) -> None:
            # A quiet Task has no observation deadline. Each page is still bounded.
            return None

        def _pump(self) -> None:
            # Application callbacks belong to the caller, not this reader.
            pass

        def retry_request(self, request: Callable[[], _T]) -> _T:
            from ._client import GatewayError, ProtocolError, TransportError

            delay = 0.1
            while True:
                try:
                    return request()
                except (GatewayError, TransportError) as error:
                    if isinstance(error, GatewayError):
                        transient = (
                            error.status in {408, 429} or 500 <= error.status < 600
                        )
                    else:
                        transient = not isinstance(
                            error, ProtocolError
                        ) and not getattr(self.client, "_lease_error", None)
                    if not transient or self._closing.wait(delay):
                        raise
                    delay = min(delay * 2, 1.0)

        def _page(self) -> Iterator[tuple[None, SessionEvent | SubscriptionReady]]:
            from ._client import ProtocolError

            answer = self.retry_request(
                lambda: self.client.routes.get_session_events_since(
                    self.session.id, query={"cursor": self.cursor, "tasks": "true"}
                )
            )
            if (
                not isinstance(answer, dict)
                or not isinstance(answer.get("events"), list)
                or type(answer.get("cursor")) is not int
                or cast(int, answer.get("cursor")) < 0
            ):
                raise ProtocolError("malformed Task event page")
            for row in answer["events"]:
                yield None, row
            self.cursor = cast(int, answer.get("cursor"))

    return PollingTasks(session)
