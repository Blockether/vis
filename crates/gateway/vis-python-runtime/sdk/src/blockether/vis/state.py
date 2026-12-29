"""Read and change data owned by the current extension or script."""

from __future__ import annotations

from collections.abc import Mapping

from blockether.vis._ops import Maker, operation
from blockether.vis._wire import AuthorValue, JSONInput

__all__ = ["get", "set", "delete", "pop", "keys", "items", "clear", "update"]


@operation("state.get")
def get(key: str, default: AuthorValue = None) -> AuthorValue:
    """Read a value, or return the default when the key is absent."""
    ...


@operation("state.set")
def set(key: str, value: JSONInput) -> None:
    """Store one JSON value."""
    ...


@operation("state.delete")
def delete(key: str) -> None:
    """Delete a key if it exists."""
    ...


@operation("state.pop")
def pop(key: str, default: AuthorValue = None) -> AuthorValue:
    """Remove and return a value, or return the default."""
    ...


@operation("state.keys")
def keys() -> list[str]:
    """Return the keys in this store."""
    ...


def _pairs(
    raw: list[tuple[str, AuthorValue]], _: Maker
) -> list[tuple[str, AuthorValue]]:
    # JSON has no tuples, so a pair arrives as a list.
    return [(key, value) for key, value in raw]


@operation("state.items", result=_pairs)
def items() -> list[tuple[str, AuthorValue]]:
    """Return the key and value pairs in this store."""
    ...


@operation("state.clear")
def clear() -> None:
    """Delete all data in this store."""
    ...


@operation("state.update")
def update(values: Mapping[str, JSONInput]) -> None:
    """Store several values in one operation."""
    ...
