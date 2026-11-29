"""Immutable JSON leaves and lossless wire conversion shared by SDK records."""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import fields, is_dataclass
from types import MappingProxyType
from typing import TYPE_CHECKING, TypeVar, overload

if TYPE_CHECKING:
    from _typeshed import DataclassInstance

_K = TypeVar("_K")
_V = TypeVar("_V")
_Scalar = TypeVar("_Scalar", bound=str | int | float | bool | None)


@overload
def freeze(value: dict[_K, _V]) -> MappingProxyType[_K, object]: ...


@overload
def freeze(value: list[_V]) -> tuple[object, ...]: ...


@overload
def freeze(value: _Scalar) -> _Scalar: ...


@overload
def freeze(value: object) -> object: ...


def freeze(value: object) -> object:
    """Return a read-only mapping for a dict and a tuple for a list.

    Apply the same conversion to dict values and list items. Return other values
    unchanged.
    """
    if isinstance(value, dict):
        return MappingProxyType({k: freeze(v) for k, v in value.items()})
    if isinstance(value, list):
        return tuple(freeze(v) for v in value)
    return value


@overload
def to_wire(value: Mapping[_K, object]) -> dict[_K, object]: ...


@overload
def to_wire(value: DataclassInstance) -> dict[str, object]: ...


@overload
def to_wire(value: list[_V] | tuple[object, ...]) -> list[object]: ...


@overload
def to_wire(value: _Scalar) -> _Scalar: ...


@overload
def to_wire(value: object) -> object: ...


def to_wire(value: object) -> object:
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
