"""Read data fields from entity snapshots."""

from __future__ import annotations

from collections.abc import Mapping
from typing import TypeVar, cast

from blockether.vis._ops import Entity

_Value = TypeVar("_Value")
_MISSING = object()


def field(name: str, description: str, default: _Value | object = _MISSING) -> _Value:
    """Make a read-only property for a wire field. The declaration gives its type."""

    def read(entity: Entity[Mapping[str, object]]) -> object:
        if default is _MISSING:
            return entity._data[name]
        return entity._data.get(name, default)

    return cast(_Value, property(read, doc=description))
