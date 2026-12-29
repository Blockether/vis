"""Events that a program saved."""

from __future__ import annotations

from typing import cast

from blockether.vis._backend import _transport
from blockether.vis.types import Event


def read_event(value: object) -> Event:
    """Read an event that a program saved as JSON. It needs no gateway.

    A check of `type` gives `data` the typed fields of that event type.
    Raise ProtocolError when a required field is missing or a checked field or
    payload is not correct.
    """
    return cast("Event", _transport.Event.from_wire(value))
