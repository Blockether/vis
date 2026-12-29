"""Request access that an extension needs for an external program."""

from __future__ import annotations

from collections.abc import Callable
from contextvars import ContextVar
from typing import Literal

__all__ = ["request"]

_handler: ContextVar[Callable[[str, str], None] | None] = ContextVar(
    "vis_extension_access", default=None
)


def request(kind: Literal["exec", "network"], name: str) -> None:
    """Ask for access in an enabled loose extension call.

    Give an executable base name or a network host and port. Use brackets around
    an IPv6 address. Do not give paths, arguments, URLs, or credentials. The
    worker refuses the operation until the current jail has the approved grant.
    In other contexts this function does nothing.
    """
    handler = _handler.get()
    if handler is not None:
        handler(kind, name)
