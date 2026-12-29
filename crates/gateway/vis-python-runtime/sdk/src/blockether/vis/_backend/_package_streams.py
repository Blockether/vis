"""Read the extension bus on the thread that owns the worker connection."""

from __future__ import annotations

from collections.abc import AsyncGenerator, Generator, Iterator
from contextlib import contextmanager, suppress
from typing import TYPE_CHECKING, cast

from blockether.vis._backend import WAIT_MS

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._backend import Args
    from blockether.vis._backend._extension_waits import Invoke, Wait

_SERVICE = "bus-subscribe"


@contextmanager
def _subscription(
    invoke: Invoke, args: Args
) -> Iterator[_types.ExtensionHostBusSubscribeServicePayloadPoll]:
    """Open the subscription. Give the poll that reads its next signal."""
    opening = {"op": "open", "pattern": args["pattern"], "scope": args["scope"]}
    opened = invoke(_SERVICE, opening)
    receipt = cast("_types.ExtensionHostBusSubscribeServiceResultId", opened)["id"]
    try:
        yield {"op": "poll", "id": receipt, "wait_ms": WAIT_MS}
    finally:
        # When the connection or call is gone, the host closes the receipt.
        with suppress(Exception):
            invoke(_SERVICE, {"op": "close", "id": receipt})


def _news(answer: object) -> _types.BusSignal | None:
    return cast("_types.ExtensionHostBusSubscribeServiceResultSignal", answer)["signal"]


def bus_signals(invoke: Invoke, args: Args) -> Generator[_types.BusSignal, None, None]:
    with _subscription(invoke, args) as poll:
        while True:
            if (signal := _news(invoke(_SERVICE, poll))) is not None:
                yield signal


async def abus_signals(
    invoke: Invoke, wait: Wait, args: Args
) -> AsyncGenerator[_types.BusSignal, None]:
    with _subscription(invoke, args) as poll:
        while True:
            if (signal := _news(await wait(_SERVICE, poll))) is not None:
                yield signal
