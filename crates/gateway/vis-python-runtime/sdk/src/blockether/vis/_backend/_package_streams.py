"""Read the extension bus on the thread that owns the worker connection."""

from __future__ import annotations

import asyncio
from collections.abc import AsyncGenerator, Callable, Generator, Iterator
from contextlib import contextmanager, suppress
from typing import TYPE_CHECKING, Any

if TYPE_CHECKING:
    from blockether.vis._backend import Args


Invoke = Callable[[str, Any], Any]


@contextmanager
def _subscription(invoke: Invoke, args: Args) -> Iterator[Callable[[int], Any]]:
    service = "bus-subscribe"
    receipt = invoke(
        service, {"op": "open", "pattern": args["pattern"], "scope": args["scope"]}
    )["id"]

    def poll(wait_ms: int) -> Any:
        return invoke(service, {"op": "poll", "id": receipt, "wait_ms": wait_ms})[
            "signal"
        ]

    try:
        yield poll
    finally:
        # When the connection or call is gone, the host closes the receipt.
        with suppress(Exception):
            invoke(service, {"op": "close", "id": receipt})


def bus_signals(invoke: Invoke, args: Args) -> Generator[Any, None, None]:
    with _subscription(invoke, args) as poll:
        while True:
            if (signal := poll(1000)) is not None:
                yield signal


async def abus_signals(invoke: Invoke, args: Args) -> AsyncGenerator[Any, None]:
    with _subscription(invoke, args) as poll:
        while True:
            if (signal := poll(0)) is not None:
                yield signal
            else:
                await asyncio.sleep(0.05)
