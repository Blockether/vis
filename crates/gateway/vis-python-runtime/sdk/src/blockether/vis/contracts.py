"""Read and validate the JSON contracts that ship with Vis."""

from __future__ import annotations

from copy import deepcopy
from typing import TypeVar, cast

from blockether.vis import _contracts
from blockether.vis._contracts import media_type, node_media_bytes, node_picture_bytes
from blockether.vis._wire import AuthorValue

__all__ = [
    "schema",
    "definition",
    "validate",
    "media_type",
    "node_picture_bytes",
    "node_media_bytes",
]
_T = TypeVar("_T")


def schema(name: str) -> dict[str, AuthorValue]:
    """Return a copy of a shipped JSON Schema."""
    return cast("dict[str, AuthorValue]", deepcopy(_contracts.schema(name)))


def definition(name: str, *path: str | int) -> AuthorValue:
    """Return a copy of the rule at `path` below a schema's `$defs`."""
    return deepcopy(_contracts.rule(name, *path))


def validate(name: str, value: _T, *, definition: str | None = None) -> _T:
    """Validate JSON data against a schema or one of its named definitions."""
    return _contracts.validate(name, definition, value)
