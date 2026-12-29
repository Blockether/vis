"""Requests for human input."""

from __future__ import annotations

from collections.abc import Mapping
from typing import TYPE_CHECKING, TypeAlias

from blockether.vis._entities._data import field
from blockether.vis._ops import Entity, operation
from blockether.vis._wire import _LazyModule
from blockether.vis.types import JSONValue, ViewOutcome

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
else:
    _types = _LazyModule("blockether.vis._types_generated")


_Record: TypeAlias = "_types.ViewInputView"


class InputRequest(Entity[_Record]):
    """A request that waits for human input."""

    session_id: str = field("session_id", "The id of the session with the request.")
    title: str = field("title", "The title of the request.")
    nodes: list[_types.ViewComponent] = field(
        "nodes", "The UI nodes shown by the request."
    )

    @operation("InputRequest.cancel", kind="method")
    def cancel(self) -> ViewOutcome:
        """Close this request without submitting values."""
        ...

    @operation("InputRequest.reply", kind="method")
    def reply(self, values: Mapping[str, JSONValue]) -> ViewOutcome:
        """Submit values for this request."""
        ...
