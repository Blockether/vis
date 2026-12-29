"""Shared replay, deadlines, and stream ownership for the SDK transports."""

from __future__ import annotations

import asyncio
import math
import threading
import time
from collections.abc import AsyncGenerator, Callable, Generator
from typing import TYPE_CHECKING, Self, TypedDict, cast
from weakref import WeakSet

from blockether.vis import errors
from blockether.vis._backend._transport import Event, JobEvent, _duration, _field
from blockether.vis._contracts import definition
from blockether.vis._wire import AuthorValue, JSONObject

if TYPE_CHECKING:
    from blockether.vis._backend import Args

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


class _ReplayOptions(TypedDict, total=False):
    """How a stream starts and how long it waits. The caller can give any value."""

    cursor: object
    reconnects: object
    retry_delay: object
    idle_timeout: float | None
    _deadline: float | None


class _Replay:
    """Track the cursor, retry budget, and deadlines of one logical stream."""

    def __init__(self, op: str, args: Args | _ReplayOptions) -> None:
        options = cast("_ReplayOptions", args.get("options", args))
        cursor = options.get("cursor", 0)
        reconnects = options.get("reconnects", 3)
        delay = options.get("retry_delay", 0.2)
        idle = options.get("idle_timeout")
        if type(cursor) is not int or cursor < 0:
            raise ValueError("invalid replay cursor")
        if (
            type(reconnects) is not int
            or reconnects < 0
            or (type(delay) is not int and type(delay) is not float)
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
        self.deadline = args.get("_deadline")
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

    def event(self, raw: object, sid: str) -> Event | None:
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

    def frame(self, name: str | None, raw: object) -> object:
        if self.op == "Session.events":
            if name is not None and name != _field(raw, "type", str):
                raise errors.ProtocolError("event name disagrees with payload")
        elif name != self.job_type:
            raise errors.ProtocolError("unexpected job event")
        return raw

    def job(self, raw: object, ident: str) -> JobEvent | None:
        if _field(raw, "id", str) != ident:
            raise errors.ProtocolError("unexpected job event")
        item = JobEvent(
            self.job_type,
            ident,
            _field(raw, "phase", str),
            _field(raw, "is_done", bool),
            {
                k: v
                for k, v in cast("JSONObject", raw).items()
                if k not in {"id", "phase", "is_done"}
            },
        )
        if item == self.previous:
            return None
        self.previous = item
        return item

    def page(
        self, raw: object, sid: str, initial: int
    ) -> Generator[object, None, None]:
        events = _field(raw, "events", list)
        yield from events
        if "cursor" in cast("JSONObject", raw):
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
        if events:
            self.poll_delay = 0.1

    def _unproven(self, sid: str) -> JSONObject:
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
        self,
        source: Generator[AuthorValue, None, None],
        replay: _Replay,
        owners: WeakSet[_SyncStream | _AsyncStream] | None,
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

    def __next__(self) -> AuthorValue:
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


def _cancel_reader(reader: asyncio.Task[object]) -> None:
    if not reader.done() and not reader.cancelling():
        reader.cancel()


class _AsyncStream:
    """Own native async iteration and cancel only the active read."""

    def __init__(
        self,
        source: AsyncGenerator[AuthorValue, None],
        replay: _Replay,
        owners: WeakSet[_SyncStream | _AsyncStream] | None,
    ) -> None:
        self._source = source
        self._replay = replay
        self._owners = owners
        self._reader: asyncio.Task[object] | None = None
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

    async def __anext__(self) -> AuthorValue:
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
