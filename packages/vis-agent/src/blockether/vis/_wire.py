"""Immutable JSON leaves and lossless wire conversion shared by SDK records."""

from collections.abc import Mapping
from dataclasses import fields, is_dataclass
from types import MappingProxyType
from typing import Any


def freeze(value: Any) -> Any:
    """Return a read-only mapping for a dict and a tuple for a list.

    Apply the same conversion to dict values and list items. Return other values
    unchanged.
    """
    if isinstance(value, dict):
        return MappingProxyType({k: freeze(v) for k, v in value.items()})
    if isinstance(value, list):
        return tuple(freeze(v) for v in value)
    return value


def to_wire(value: Any) -> Any:
    """Convert dataclass instances to dicts without their None fields, at each level.

    Convert mappings to dicts and lists and tuples to lists. Return other values
    unchanged.
    """
    if is_dataclass(value) and not isinstance(value, type):
        return {
            f.name: to_wire(v)
            for f in fields(value)
            if (v := getattr(value, f.name)) is not None
        }
    if isinstance(value, Mapping):
        return {k: to_wire(v) for k, v in value.items()}
    if isinstance(value, (tuple, list)):
        return [to_wire(v) for v in value]
    return value
