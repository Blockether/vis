"""Run the nested calls of the host while an extension waits for a host service."""

from __future__ import annotations

import asyncio
from collections.abc import Callable
from concurrent.futures import ThreadPoolExecutor
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types


class Cancelled(BaseException):
    """The host cancelled a call. Unwind to that call, not to the nearest service."""

    def __init__(self, call: _types.RuntimeProtocolCallId) -> None:
        self.call = call


MAX_CALL_DEPTH = 16


def nested_call(
    dispatch: Callable[[_types.RuntimeProtocolCallRequest], None],
    frame: _types.RuntimeProtocolCallRequest,
) -> None:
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
