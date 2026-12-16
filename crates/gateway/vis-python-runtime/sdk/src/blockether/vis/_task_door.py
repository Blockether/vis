"""Batch observation of work owned by an extension host door."""

from __future__ import annotations

import threading
from collections.abc import Callable
from contextvars import Context, copy_context
from typing import Any, Protocol

from ._wire import _DoorRequest


class _DoorHandle(Protocol):
    def done(self) -> bool: ...
    # Each handle reads the answer shape of its own door.
    def _observe_outcome(self, answer: Any) -> None: ...


_lock = threading.Lock()
_door_observers: dict[object, list[tuple[_DoorHandle, Context, _DoorRequest]]] = {}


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
