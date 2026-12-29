"""Read replies and nested calls while an extension waits for a host service."""

from __future__ import annotations

import asyncio
from collections.abc import Callable, Mapping, Sequence
from concurrent.futures import ThreadPoolExecutor
from typing import TypedDict


class _Fault(TypedDict):
    code: str
    message: str


class Frame(TypedDict):
    """A reply, a nested call or a cancellation from the host. Each has its own keys."""

    id: int
    op: str
    call: str
    value: object
    error: _Fault


Sender = Callable[[Mapping[str, object]], None]
Dispatch = Callable[[Frame], None]


class Cancelled(BaseException):
    """The host cancelled a call. Unwind to that call, not to the nearest service."""

    def __init__(self, call: str) -> None:
        self.call = call


MAX_CALL_DEPTH = 16


def _nested_call(dispatch: Dispatch, frame: Frame) -> None:
    """Suspend the caller. A nested async handler needs its own event loop."""
    try:
        asyncio.get_running_loop()
    except RuntimeError:
        dispatch(frame)
    else:
        # The parent is parked on this thread. The child alone uses the
        # connection until it returns. Never transfer an SDK binding to it.
        with ThreadPoolExecutor(max_workers=1) as executor:
            executor.submit(dispatch, frame).result()


def service_reply(
    frame_id: int,
    read: Callable[[], Frame | None],
    send: Sender,
    dispatch: Dispatch,
    active: Sequence[str | None],
    fault: Callable[[str, str], Exception],
) -> object:
    while (frame := read()) is not None:
        if frame.get("op") == "call" and len(active) < MAX_CALL_DEPTH:
            _nested_call(dispatch, frame)
        elif frame.get("op") == "cancel":
            target = frame["call"]
            send({"id": frame["id"], "value": None})
            if target in active:
                raise Cancelled(target)
        elif frame.get("id") == frame_id and "op" not in frame:
            if error := frame.get("error"):
                raise fault(error["code"], error["message"])
            if "value" in frame:
                return frame["value"]
            break
        else:
            break
    raise fault("protocol-mismatch", "Expected a reply to the host service call.")
