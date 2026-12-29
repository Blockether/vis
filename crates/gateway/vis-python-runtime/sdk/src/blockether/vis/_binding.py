"""The context-local binding that every SDK operation reads at call time.

The host sets a binding before it runs an extension module and before each callback.
A script sets one with ``with Client.local() as client:`` or
``async with AsyncClient.local() as client:``. Nothing reads the binding at import time.
"""

from __future__ import annotations

import contextvars
from collections.abc import Callable, Generator, Mapping
from contextlib import contextmanager
from dataclasses import dataclass, replace
from typing import TYPE_CHECKING, Literal, TypedDict, Unpack, cast

from blockether.vis import errors

if TYPE_CHECKING:
    from blockether.vis import Session
    from blockether.vis._backend import Backend

Flavor = Literal["sync", "async", "host"]


class CallRecord(TypedDict):
    """What the host or a client says about the running callback. Each of them gives its
    own keys."""

    id: str
    name: str
    env: Mapping[str, str | None]
    provider: str | None
    session: Mapping[str, str]
    is_detached: bool
    has_attachment_store: bool
    _attachments: list[str]
    _tools: Mapping[str, Callable[..., object]]


@dataclass(frozen=True, slots=True)
class Binding:
    """One immutable binding: the backend, its flavor and the narrowing ids."""

    backend: Backend
    flavor: Flavor
    owner: str | None = None
    session_id: str | None = None
    extension: str | None = None
    call: CallRecord | None = None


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
def bind(binding: Binding) -> Generator[Binding, None, None]:
    """Set ``binding`` for the block and reset it in ``finally``."""
    token = current.set(binding)
    try:
        yield binding
    finally:
        current.reset(token)


class _Changes(TypedDict, total=False):
    flavor: Flavor
    owner: str | None
    session_id: str | None
    extension: str | None
    call: CallRecord | None


@contextmanager
def narrow(**changes: Unpack[_Changes]) -> Generator[Binding, None, None]:
    """Narrow the active binding (``session_id``, ``extension``, ``call``, ``owner``) for a block."""
    binding = current.get()
    if binding is None:
        raise errors.NotBound("no Vis binding to narrow")
    with bind(replace(binding, **changes)) as narrowed:
        yield narrowed


def session_id(binding: Binding, session: object = None) -> str:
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
    return cast("Session", session).id


def owner(binding: Binding) -> str:
    """Return the owner name for state, events, notify and View ownership."""
    if binding.owner is None:
        raise errors.NotBound(
            "no owner name: give `Client.local(name=...)` or run inside an extension"
        )
    return binding.owner


def call(binding: Binding) -> CallRecord:
    """Return the callback call record, or raise ``errors.NoCall``."""
    if binding.call is None:
        raise errors.NoCall(
            "this operation needs a callback of an extension (tool, slash, hook)"
        )
    return binding.call
