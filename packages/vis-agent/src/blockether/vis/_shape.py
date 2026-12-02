"""The shape of a map for a miss message: each key with the type of its value.

The guest runtime renders the same text for a sandbox result. The meaning of a
field belongs to the prompt of its tool, not to the error.
"""

from __future__ import annotations

from collections.abc import Mapping
from typing import Any

_SHAPE_KEYS = 40
_NESTED_KEYS = 8


def type_name(value: object) -> str:
    """The type of one value: a nested map shows its keys, a list its length."""
    if value is None:
        return "None"
    if isinstance(value, Mapping):
        keys = [str(key) for key in list(value)[:_NESTED_KEYS]]
        more = ", …" if len(value) > _NESTED_KEYS else ""
        return "{" + ", ".join(keys) + more + "}"
    for kind in (bool, str, int, float):
        if isinstance(value, kind):
            return kind.__name__
    if isinstance(value, (list, tuple)):
        kind = "tuple" if isinstance(value, tuple) else "list"
        return f"{kind}[{len(value)}]"
    return type(value).__name__


def shape_text(mapping: Mapping[Any, Any]) -> str:
    """`Shape: {key: type, ...}` for at most 40 keys."""
    items = list(dict.items(mapping)) if isinstance(mapping, dict) else list(mapping.items())
    parts = [f"{key}: {type_name(value)}" for key, value in items[:_SHAPE_KEYS]]
    if len(items) > _SHAPE_KEYS:
        parts.append(f"… {len(items) - _SHAPE_KEYS} more")
    return "Shape: {" + ", ".join(parts) + "}"
