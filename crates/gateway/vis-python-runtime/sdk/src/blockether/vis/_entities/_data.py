"""Read data fields from entity snapshots."""

from typing import Any

from blockether.vis._ops import Entity

_MISSING = object()


def field(name: str, description: str, default: Any = _MISSING) -> Any:
    """Make a read-only property for a wire field."""

    def read(entity: Entity) -> Any:
        if default is _MISSING:
            return entity._data[name]
        return entity._data.get(name, default)

    return property(read, doc=description)
