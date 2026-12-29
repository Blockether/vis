"""The one operation protocol behind every public SDK call.

A backend runs an operation id from ``sdk.json`` with its arguments. ``HostBackend``
runs in the engine door of an extension, ``GatewayBackend`` over HTTP and
``testing.LocalBackend`` in memory. Each one implements
the sync and the async methods.
"""

from __future__ import annotations

from collections.abc import AsyncIterator, Callable, Iterator, Mapping, Sequence
from typing import (
    TYPE_CHECKING,
    Literal,
    Protocol,
    TypeAlias,
    TypedDict,
    runtime_checkable,
)

from blockether.vis._wire import OpenObject

if TYPE_CHECKING:
    from asyncio import AbstractEventLoop

    from blockether.vis._backend._arguments import OperationArguments
    from blockether.vis._backend._streams import _Replay
    from blockether.vis._binding import Binding
    from blockether.vis._types_generated import (
        SdkOperationId,
        ViewAnchor,
        ViewSubmissionStatus,
    )
    from blockether.vis._wire import JSONValue
    from blockether.vis.testing import _Process

    OperationId: TypeAlias = (
        SdkOperationId
        | Literal[
            "Session._history_text",
            "Shell._text",
            "View._unwatch",
            "View._validated",
            "View._watch",
            "View._watch_result",
        ]
    )
    """An operation of the contract, or one that only the SDK calls."""

    class Target(TypedDict):
        """The fields that a backend reads from the entity of a method. Each entity has
        its own ones."""

        id: str
        media_type: str | None
        session_id: str | None
        space_id: str | None
        activation_id: str | None
        name: str
        extension: str
        scope: str | None
        placement: str
        engine: str
        default: JSONValue
        read: Callable[[str], bool | str | None] | None
        _is_implied: bool
        _binding_error: tuple[int, str] | None

    class Args(OperationArguments):
        """The arguments of one call. Each operation gives the names that it declares."""

        self: Target
        session: str | None
        _replay: _Replay
        _deadline: float | None
        _loop: AbstractEventLoop | None
        _record: _Process | None
        # What the SDK gives to the operations that only it calls.
        after_seq: int
        errors: Mapping[str, str]
        item_id: str | None
        node_id: str
        note: str | None
        ops: Sequence[OpenObject]
        status: ViewSubmissionStatus
        submission_id: str | None
        ref: str
        request_id: str
        sid: str
        stream: Literal["stdout", "stderr"]
        wait_ms: int
        validators: list[str]
        watch_id: str
        anchor: ViewAnchor | None
        duration_ms: int | None


WAIT_MS = 30_000
"""How long one request waits for news. The gateway answers at once when there is some."""


@runtime_checkable
class Backend(Protocol):
    """Run SDK operations. ``op`` is an operation id such as ``"Session.list"``."""

    def call(self, op: OperationId, args: Args, binding: Binding) -> object:
        """Run ``op`` and return its wire result."""
        ...

    async def acall(self, op: OperationId, args: Args, binding: Binding) -> object:
        """Run ``op`` without blocking the event loop and return its wire result."""
        ...

    def stream(self, op: OperationId, args: Args, binding: Binding) -> Iterator[object]:
        """Run a stream operation and yield its wire events until it ends or the caller stops."""
        ...

    def astream(
        self, op: OperationId, args: Args, binding: Binding
    ) -> AsyncIterator[object]:
        """Async twin of ``stream``. Closing the iterator closes the stream."""
        ...

    def close(self) -> None:
        """Release the connection. A second call does nothing."""
        ...

    async def aclose(self) -> None:
        """Async twin of ``close``."""
        ...
