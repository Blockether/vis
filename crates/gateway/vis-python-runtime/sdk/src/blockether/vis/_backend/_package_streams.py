"""Read the extension bus on the thread that owns the worker connection."""

from __future__ import annotations

from collections.abc import AsyncGenerator, Generator, Iterator, Mapping
from contextlib import contextmanager, suppress
from typing import TYPE_CHECKING, TypedDict, cast

from blockether.vis._backend import WAIT_MS

if TYPE_CHECKING:
    from blockether.vis._backend import Args
    from blockether.vis._backend._extension_waits import Invoke, Wait
    from blockether.vis.events import _SignalRow

_SERVICE = "bus-subscribe"


class _Receipt(TypedDict):
    id: str


class _Poll(TypedDict):
    signal: _SignalRow | None


@contextmanager
def _subscription(invoke: Invoke, args: Args) -> Iterator[Mapping[str, object]]:
    """Open the subscription. Give the poll that reads its next signal."""
    opening = {"op": "open", "pattern": args["pattern"], "scope": args["scope"]}
    receipt = cast(_Receipt, invoke(_SERVICE, opening))["id"]
    try:
        yield {"op": "poll", "id": receipt, "wait_ms": WAIT_MS}
    finally:
        # When the connection or call is gone, the host closes the receipt.
        with suppress(Exception):
            invoke(_SERVICE, {"op": "close", "id": receipt})


def bus_signals(invoke: Invoke, args: Args) -> Generator[_SignalRow, None, None]:
    with _subscription(invoke, args) as poll:
        while True:
            if (signal := cast(_Poll, invoke(_SERVICE, poll))["signal"]) is not None:
                yield signal


async def abus_signals(
    invoke: Invoke, wait: Wait, args: Args
) -> AsyncGenerator[_SignalRow, None]:
    with _subscription(invoke, args) as poll:
        while True:
            if (
                signal := cast(_Poll, await wait(_SERVICE, poll))["signal"]
            ) is not None:
                yield signal
