"""Publish signals and subscribe to a stream of matching signals."""

from __future__ import annotations

from collections.abc import Coroutine, Generator, Mapping
from dataclasses import dataclass
from typing import NotRequired, Self, TypedDict
from uuid import uuid4

from blockether.vis._backend._streams import _AsyncStream
from blockether.vis._ops import Maker, operation
from blockether.vis._wire import AuthorValue, JSONInput, JSONValue

__all__ = ["publish", "subscribe"]


@dataclass(frozen=True, slots=True)
class Signal:
    """One signal of Vis, as a subscriber gets it.

    Attributes:
        topic: The topic that the publisher gave, for example `board.changed`.
        data: The JSON data that the publisher gave, as `json.loads` reads it.
            Each handler gets its own copy.
        scope: `global` or `session`, as the publisher gave it.
        published_at: When Vis took the signal, in Unix milliseconds.
    """

    topic: str
    data: AuthorValue
    scope: str
    published_at: int


class Subscription:
    """A closeable stream of signals that match a topic pattern.

    Use `with` and `for` in sync code, or `async with` and `async for` in aio code.
    The id identifies this handle locally. Reading the stream starts delivery.
    """

    __slots__ = ("_closed", "_source", "id", "pattern")

    def __init__(
        self,
        source: Generator[Signal, None, None] | _AsyncStream,
        pattern: str,
    ) -> None:
        self.id: str = uuid4().hex
        self.pattern: str = pattern
        self._source = source
        self._closed = False

    def __iter__(self) -> Self:
        return self

    def __next__(self) -> Signal:
        if isinstance(self._source, _AsyncStream):
            raise TypeError("use async for to read this subscription")
        if self._closed:
            raise StopIteration
        try:
            return next(self._source)
        except BaseException:
            self._closed = True
            raise

    def __aiter__(self) -> Self:
        return self

    async def __anext__(self) -> Signal:
        if not isinstance(self._source, _AsyncStream):
            raise TypeError("use for to read this subscription")
        if self._closed:
            raise StopAsyncIteration
        try:
            return await anext(self._source)
        except BaseException:
            self._closed = True
            raise

    def close(self) -> bool | Coroutine[object, object, bool]:
        """End delivery and return False if already closed. In aio, await this call."""
        if isinstance(self._source, _AsyncStream):
            return self.aclose()
        if self._closed:
            return False
        self._source.close()
        self._closed = True
        return True

    async def aclose(self) -> bool:
        """End delivery on an aio subscription."""
        if not isinstance(self._source, _AsyncStream):
            raise TypeError("use close() to close this subscription")
        if self._closed:
            return False
        await self._source.aclose()
        self._closed = True
        return True

    def __enter__(self) -> Self:
        return self

    def __exit__(self, *_exc: object) -> None:
        if isinstance(self._source, _AsyncStream):
            raise TypeError("use async with to close this subscription")
        self.close()

    async def __aenter__(self) -> Self:
        return self

    async def __aexit__(self, *_exc: object) -> None:
        await self.aclose()

    def __repr__(self) -> str:
        return f"Subscription(pattern={self.pattern!r})"


class _SignalRow(TypedDict):
    topic: str
    data: NotRequired[JSONValue]
    scope: str
    published_at: int


def _subscription(
    source: Generator[Signal, None, None] | _AsyncStream, args: Mapping[str, object]
) -> Subscription:
    return Subscription(source, str(args["pattern"]))


def _signal(raw: _SignalRow | Signal, _: Maker) -> Signal:
    if isinstance(raw, Signal):
        return raw
    return Signal(raw["topic"], raw.get("data"), raw["scope"], raw["published_at"])


@operation("events.publish")
def publish(topic: str, data: JSONInput = None, *, scope: str = "session") -> int:
    """Publish one signal and return its delivery count."""
    ...


@operation("events.subscribe", result=_signal, stream=True, stream_handle=_subscription)
def subscribe(pattern: str, *, scope: str = "session") -> Subscription:
    """Stream signals that match a topic pattern."""
    ...
