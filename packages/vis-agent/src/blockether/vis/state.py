"""Read and change data owned by the current extension or script."""

from __future__ import annotations

from collections.abc import Mapping
from typing import Any

from blockether.vis._ops import operation
from blockether.vis._wire import JSONInput

__all__ = ["get", "set", "delete", "pop", "keys", "items", "clear", "update"]


@operation("state.get")
def get(key: str, default: Any = None) -> Any:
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
def pop(key: str, default: Any = None) -> Any:
    """Remove and return a value, or return the default."""
    ...


@operation("state.keys")
def keys() -> list[str]:
    """Return the keys in this store."""
    ...


@operation("state.items", result=lambda raw, _: [(k, v) for k, v in raw])
def items() -> list[tuple[str, Any]]:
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
