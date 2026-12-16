"""The context-local binding that every SDK operation reads at call time.

The host sets a binding before it runs an extension module and before each callback.
A script sets one with ``with Client.local() as client:`` or
``async with AsyncClient.local() as client:``. Nothing reads the binding at import time.
"""

from __future__ import annotations

import contextvars
from collections.abc import Iterator
from contextlib import contextmanager
from dataclasses import dataclass, replace
from typing import TYPE_CHECKING, Any, Literal

from blockether.vis import errors

if TYPE_CHECKING:
    from blockether.vis._backend import Backend

Flavor = Literal["sync", "async", "host"]


@dataclass(frozen=True, slots=True)
class Binding:
    """One immutable binding: the backend, its flavor and the narrowing ids."""

    backend: Backend
    flavor: Flavor
    owner: str | None = None
    session_id: str | None = None
    extension: Any = None
    call: Any = None


current: contextvars.ContextVar[Binding | None] = contextvars.ContextVar(
    "blockether.vis.binding", default=None
)


def get(flavor: Literal["sync", "async"]) -> Binding:
    """Return the active binding for a call of ``flavor``, or raise a typed error."""
    binding = current.get()
    if binding is None:
        raise errors.NotBound(
            "no Vis binding: run inside an extension, or in "
            "`with Client.local() as client:` / `async with AsyncClient.local() as client:`"
        )
    if binding.flavor != "host" and binding.flavor != flavor:
        hint = "blockether.vis.aio" if binding.flavor == "async" else "blockether.vis"
        raise errors.WrongClient(f"this binding is {binding.flavor}: use {hint}")
    return binding


@contextmanager
def bind(binding: Binding) -> Iterator[Binding]:
    """Set ``binding`` for the block and reset it in ``finally``."""
    token = current.set(binding)
    try:
        yield binding
    finally:
        current.reset(token)


@contextmanager
def narrow(**changes: Any) -> Iterator[Binding]:
    """Narrow the active binding (``session_id``, ``extension``, ``call``, ``owner``) for a block."""
    binding = current.get()
    if binding is None:
        raise errors.NotBound("no Vis binding to narrow")
    with bind(replace(binding, **changes)) as narrowed:
        yield narrowed


def session_id(binding: Binding, session: Any = None) -> str:
    """Resolve ``session`` (a Session, an id or None) to an id; None means the bound session."""
    if session is None:
        if binding.session_id is None:
            raise errors.NoSession(
                "no session: pass `session=` or bind one with `client.bind(session=...)`"
            )
        return binding.session_id
    if isinstance(session, str):
        return session
    owner = getattr(session, "_backend", None)
    if owner is not None and owner is not binding.backend:
        raise errors.WrongClient("this Session belongs to another client")
    return session.id


def owner(binding: Binding) -> str:
    """Return the owner name for state, events, notify and View ownership."""
    if binding.owner is None:
        raise errors.NotBound(
            "no owner name: give `Client.local(name=...)` or run inside an extension"
        )
    return binding.owner


def call(binding: Binding) -> Any:
    """Return the callback call record, or raise ``errors.NoCall``."""
    if binding.call is None:
        raise errors.NoCall(
            "this operation needs a callback of an extension (tool, slash, hook)"
        )
    return binding.call
