"""Requests for human input."""

from __future__ import annotations

from collections.abc import Mapping
from typing import Any

from blockether.vis._entities._data import field
from blockether.vis._ops import Entity, operation
from blockether.vis.types import JSONValue, ViewOutcome


class InputRequest(Entity):
    """A request that waits for human input."""

    session_id: str = field("session_id", "The id of the session with the request.")
    title: str = field("title", "The title of the request.")
    nodes: list[Any] = field("nodes", "The UI nodes shown by the request.")

    @operation("InputRequest.cancel", kind="method")
    def cancel(self) -> ViewOutcome:
        """Close this request without submitting values."""
        ...

    @operation("InputRequest.reply", kind="method")
    def reply(self, values: Mapping[str, JSONValue]) -> ViewOutcome:
        """Submit values for this request."""
        ...
