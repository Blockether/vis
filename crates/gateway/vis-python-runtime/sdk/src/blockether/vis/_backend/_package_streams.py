"""Read the extension bus on the thread that owns the worker connection."""

from __future__ import annotations

import asyncio
from collections.abc import AsyncGenerator, Callable, Generator, Iterator
from contextlib import contextmanager, suppress
from typing import TYPE_CHECKING, TypedDict, cast

if TYPE_CHECKING:
    from blockether.vis._backend import Args
    from blockether.vis.events import _SignalRow


Invoke = Callable[[str, object], object]


class _Receipt(TypedDict):
    id: str


class _Poll(TypedDict):
    signal: _SignalRow | None


@contextmanager
def _subscription(
    invoke: Invoke, args: Args
) -> Iterator[Callable[[int], _SignalRow | None]]:
    service = "bus-subscribe"
    opening = {"op": "open", "pattern": args["pattern"], "scope": args["scope"]}
    receipt = cast(_Receipt, invoke(service, opening))["id"]

    def poll(wait_ms: int) -> _SignalRow | None:
        answer = invoke(service, {"op": "poll", "id": receipt, "wait_ms": wait_ms})
        return cast(_Poll, answer)["signal"]

    try:
        yield poll
    finally:
        # When the connection or call is gone, the host closes the receipt.
        with suppress(Exception):
            invoke(service, {"op": "close", "id": receipt})


def bus_signals(invoke: Invoke, args: Args) -> Generator[_SignalRow, None, None]:
    with _subscription(invoke, args) as poll:
        while True:
            if (signal := poll(1000)) is not None:
                yield signal


async def abus_signals(invoke: Invoke, args: Args) -> AsyncGenerator[_SignalRow, None]:
    with _subscription(invoke, args) as poll:
        while True:
            if (signal := poll(0)) is not None:
                yield signal
            else:
                await asyncio.sleep(0.05)
