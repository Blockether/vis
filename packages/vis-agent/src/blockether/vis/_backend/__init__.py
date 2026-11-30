"""The one operation protocol behind every public SDK call.

A backend runs an operation id from ``sdk.json`` with its arguments. ``HostBackend``
runs in the engine door of an extension, ``GatewayBackend`` over HTTP, ``StdioBackend``
in a private engine process and ``testing.LocalBackend`` in memory. Each one implements
the sync and the async methods.
"""

from __future__ import annotations

from collections.abc import AsyncIterator, Iterator, Mapping
from typing import TYPE_CHECKING, Any, Protocol, runtime_checkable

if TYPE_CHECKING:
    from blockether.vis._binding import Binding

Args = Mapping[str, Any]


@runtime_checkable
class Backend(Protocol):
    """Run SDK operations. ``op`` is an operation id such as ``"Session.list"``."""

    def call(self, op: str, args: Args, binding: Binding) -> Any:
        """Run ``op`` and return its wire result."""
        ...

    async def acall(self, op: str, args: Args, binding: Binding) -> Any:
        """Run ``op`` without blocking the event loop and return its wire result."""
        ...

    def stream(self, op: str, args: Args, binding: Binding) -> Iterator[Any]:
        """Run a stream operation and yield its wire events until it ends or the caller stops."""
        ...

    def astream(self, op: str, args: Args, binding: Binding) -> AsyncIterator[Any]:
        """Async twin of ``stream``. Closing the iterator closes the stream."""
        ...

    def close(self) -> None:
        """Release the connection. A second call does nothing."""
        ...

    async def aclose(self) -> None:
        """Async twin of ``close``."""
        ...
