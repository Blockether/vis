"""Shared replay, deadlines, and stream ownership for the SDK transports."""

from __future__ import annotations

import asyncio
import math
import threading
import time
from collections.abc import AsyncGenerator, Callable, Generator, Mapping
from typing import Any, Self, cast

from blockether.vis import errors
from blockether.vis._backend._transport import Event, JobEvent, _duration, _field
from blockether.vis._contracts import definition
from blockether.vis._wire import JSONValue

_EVENTS = definition("gateway", "session_event_type")["oneOf"]
_TURN_TERMINAL_EVENTS = frozenset(
    branch["const"] for branch in _EVENTS if branch.get("x-vis-turn-terminal")
)
_TURN_WAIT_EVENT_REASONS = {
    branch["const"]: branch["x-vis-turn-wait-end"]
    for branch in _EVENTS
    if "x-vis-turn-wait-end" in branch
}
_JOB_EVENTS = {
    branch["x-vis-direction"]: branch["const"]
    for branch in definition("gateway", "job_event_type")["oneOf"]
}
_WAIT_TIMEOUT = "turn wait timed out; turn was not cancelled"
_POLL_MAX = 1.0


class _Replay:
    """Track the cursor, retry budget, and deadlines of one logical stream."""

    def __init__(self, op: str, args: Mapping[str, Any]) -> None:
        options = args.get("options", args)
        cursor = options.get("cursor", 0)
        reconnects = options.get("reconnects", 3)
        delay = options.get("retry_delay", 0.2)
        idle = options.get("idle_timeout")
        if type(cursor) is not int or cursor < 0:
            raise ValueError("invalid replay cursor")
        if (
            type(reconnects) is not int
            or reconnects < 0
            or type(delay) not in (int, float)
            or not math.isfinite(delay)
            or delay < 0
        ):
            raise ValueError("invalid replay options")
        self.op = op
        self.cursor: int = cursor
        self.reconnects: int = reconnects
        self._budget = reconnects
        self.delay = delay
        self.idle: float | None = None if idle is None else _duration(idle)
        self.idle_end: float | None = None
        self.deadline: float | None = args.get("_deadline")
        self.closed: threading.Event = threading.Event()
        self._lock = threading.Lock()
        self._interrupt: Callable[[], None] | None = None
        self._timer: threading.Timer | None = None
        self.progress: bool = False
        self.previous: JobEvent | None = None
        self._next_repair = 0.0
        self.poll_delay: float = 0.1

    def start(self) -> None:
        if self.idle_end is None:
            self.touch()

    def touch(self) -> None:
        if self.idle is not None:
            with self._lock:
                self.idle_end = time.monotonic() + self.idle

    def remaining(self) -> float | None:
        ends = [end for end in (self.deadline, self.idle_end) if end is not None]
        return None if not ends else min(ends) - time.monotonic()

    def running(self) -> bool:
        if self.closed.is_set():
            return False
        if self.deadline is not None and time.monotonic() >= self.deadline:
            raise errors.VisTimeout(_WAIT_TIMEOUT)
        return self.idle_end is None or time.monotonic() < self.idle_end

    def timeout(self) -> float | None:
        remaining = self.remaining()
        return None if remaining is None else max(0.001, remaining)

    def own(self, interrupt: Callable[[], None] | None) -> None:
        """Register how to interrupt a blocked sync response read."""
        with self._lock:
            if self._timer is not None:
                self._timer.cancel()
                self._timer = None
            self._interrupt = interrupt
            if interrupt is not None:
                self._arm()

    def _arm(self) -> None:
        if self._interrupt is None:
            return
        remaining = self.remaining()
        if self.closed.is_set() or (remaining is not None and remaining <= 0):
            self._interrupt()
        elif remaining is not None:
            timer = threading.Timer(remaining, self._alarm)
            timer.daemon = True
            self._timer = timer
            timer.start()

    def _alarm(self) -> None:
        with self._lock:
            if self._timer is threading.current_thread():
                self._timer = None
                self._arm()

    def stop(self) -> bool:
        with self._lock:
            if self.closed.is_set():
                return False
            self.closed.set()
            if self._timer is not None:
                self._timer.cancel()
                self._timer = None
            if self._interrupt is not None:
                self._interrupt()
            return True

    def pause(self, delay: float) -> float:
        remaining = self.remaining()
        return delay if remaining is None else max(0, min(delay, remaining))

    def retry(self) -> bool:
        if not self.running():
            return False
        if self.deadline is not None and self.progress:
            self.reconnects = self._budget
        if self.reconnects == 0:
            raise errors.TransportError("event reconnect budget exhausted")
        self.reconnects -= 1
        self.progress = False
        return True

    def event(self, raw: Any, sid: str) -> Event | None:
        event = Event.from_wire(raw)
        if event.session_id != sid:
            raise errors.ProtocolError("unexpected event session")
        reset = event.type == "subscription.ready" or (
            event.type == "event.elided" and event.cursor is not None
        )
        seq = event.cursor if reset else event.seq
        assert seq is not None
        if reset or seq > self.cursor:
            self.cursor = seq
        elif not (
            seq == self.cursor
            and event.type == "event.elided"
            and event.data.get("event_type") == "replay"
        ):
            return None
        if event.type != "subscription.ready":
            self.progress = True
        return event

    @property
    def job_type(self) -> str:
        direction = (
            "transcribe" if self.op == "speech.transcription_events" else "synthesize"
        )
        return _JOB_EVENTS[direction]

    def frame(self, name: str | None, raw: Any) -> Any:
        if self.op == "Session.events":
            if name is not None and name != _field(raw, "type", str):
                raise errors.ProtocolError("event name disagrees with payload")
        elif name != self.job_type:
            raise errors.ProtocolError("unexpected job event")
        return raw

    def job(self, raw: Any, ident: str) -> JobEvent | None:
        if _field(raw, "id", str) != ident:
            raise errors.ProtocolError("unexpected job event")
        item = JobEvent(
            self.job_type,
            ident,
            _field(raw, "phase", str),
            _field(raw, "is_done", bool),
            {k: v for k, v in raw.items() if k not in {"id", "phase", "is_done"}},
        )
        if item == self.previous:
            return None
        self.previous = item
        return item

    def page(self, raw: Any, sid: str, initial: int) -> Generator[Any, None, None]:
        yield from _field(raw, "events", list)
        if "cursor" in raw:
            cursor = _field(raw, "cursor", int)
            if cursor >= self.cursor:
                self.cursor = cursor
            elif self.cursor == initial:
                self.cursor = cursor
                yield self._unproven(sid)
            self._next_repair = 0
        elif self.deadline is not None and time.monotonic() >= self._next_repair:
            self._next_repair = time.monotonic() + _POLL_MAX
            yield self._unproven(sid)
        if raw["events"]:
            self.poll_delay = 0.1

    def _unproven(self, sid: str) -> dict[str, Any]:
        return {
            "type": "event.elided",
            "session_id": sid,
            "seq": self.cursor,
            "event_type": "replay",
            "reason": "replay_unavailable",
        }

    def poll_pause(self) -> float:
        wait = self.pause(self.poll_delay)
        self.poll_delay = min(_POLL_MAX, 2 * self.poll_delay)
        return wait


class _SyncStream:
    """Close from another thread without closing a running generator."""

    def __init__(
        self, source: Generator[Any, None, None], replay: _Replay, owners: Any
    ) -> None:
        self._source = source
        self._replay = replay
        self._owners = owners
        self._step = threading.Lock()
        if owners is not None:
            owners.add(self)

    @property
    def cursor(self) -> int:
        return self._replay.cursor

    def __iter__(self) -> Self:
        return self

    def __next__(self) -> Any:
        with self._step:
            try:
                if not self._replay.closed.is_set():
                    self._replay.start()
                    item = next(self._source)
                    if not self._replay.closed.is_set():
                        return item
                raise StopIteration
            except BaseException:
                self._finish()
                raise

    def _finish(self) -> None:
        try:
            self._source.close()
        finally:
            if self._owners is not None:
                self._owners.discard(self)

    def close(self) -> None:
        self._replay.stop()
        if self._step.acquire(blocking=False):
            try:
                self._finish()
            finally:
                self._step.release()

    def __enter__(self) -> Self:
        return self

    def __exit__(self, *_exc: object) -> None:
        self.close()


def _cancel_reader(reader: asyncio.Task[Any]) -> None:
    if not reader.done() and not reader.cancelling():
        reader.cancel()


class _AsyncStream:
    """Own native async iteration and cancel only the active read."""

    def __init__(
        self, source: AsyncGenerator[Any, None], replay: _Replay, owners: Any
    ) -> None:
        self._source = source
        self._replay = replay
        self._owners = owners
        self._reader: asyncio.Task[Any] | None = None
        self._starting = False
        self._finish_lock = asyncio.Lock()
        self._finished = False
        if owners is not None:
            owners.add(self)

    @property
    def cursor(self) -> int:
        return self._replay.cursor

    def __aiter__(self) -> Self:
        return self

    async def __anext__(self) -> Any:
        if self._starting or self._reader is not None:
            raise RuntimeError("this stream is already being read")
        if self._replay.closed.is_set():
            await self._finish()
            raise StopAsyncIteration
        self._replay.start()
        # Start the source in this turn, as a direct await would. In particular,
        # an in-process signal stream registers before it first waits for a signal.
        self._starting = True
        try:
            self._reader = asyncio.Task(
                anext(self._source), loop=asyncio.get_running_loop(), eager_start=True
            )
        finally:
            self._starting = False
        try:
            # The source can close the stream before Task returns its reader.
            if self._replay.closed.is_set():
                _cancel_reader(self._reader)
            item = await self._reader
            if self._replay.closed.is_set():
                raise StopAsyncIteration
            return item
        except BaseException as error:
            await self._finish()
            waiter = asyncio.current_task()
            if (
                self._replay.closed.is_set()
                and isinstance(error, asyncio.CancelledError)
                and (waiter is None or not waiter.cancelling())
            ):
                raise StopAsyncIteration from None
            raise
        finally:
            self._reader = None

    async def _finish(self) -> None:
        async with self._finish_lock:
            if self._finished:
                return
            try:
                await self._source.aclose()
            finally:
                self._finished = True
                if self._owners is not None:
                    self._owners.discard(self)

    def close(self) -> None:
        if self._replay.stop() and (reader := self._reader) is not None:
            reader.get_loop().call_soon_threadsafe(_cancel_reader, reader)

    async def aclose(self) -> None:
        if self._starting or (
            self._reader is not None and self._reader is asyncio.current_task()
        ):
            self._replay.stop()
            return
        self.close()
        if (reader := self._reader) is not None:
            await asyncio.gather(reader, return_exceptions=True)
        await self._finish()

    async def __aenter__(self) -> Self:
        return self

    async def __aexit__(self, *_exc: object) -> None:
        await self.aclose()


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
        self._forms: dict[tuple[Any, ...], dict[str, dict[str, JSONValue]]] = {}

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

    def __call__(self, event: Any) -> Any:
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
                self._forms.clear()
            self._forms[key] = rows
        return event
