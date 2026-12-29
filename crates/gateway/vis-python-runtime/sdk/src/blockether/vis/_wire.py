"""Immutable JSON leaves and lossless wire conversion shared by SDK records."""

from __future__ import annotations

import json
from collections.abc import Callable, Iterable, Mapping, Sequence
from dataclasses import fields, is_dataclass
from importlib import import_module
from types import MappingProxyType, ModuleType
from typing import TYPE_CHECKING, Any, TypeAlias, TypedDict, TypeVar, overload

if TYPE_CHECKING:
    from _typeshed import DataclassInstance

JSONValue: TypeAlias = (
    str | int | float | bool | None | list["JSONValue"] | dict[str, "JSONValue"]
)
JSONObject: TypeAlias = dict[str, JSONValue]
"""An open JSON object: a person, a project, a model or an extension names its keys."""
AuthorValue: TypeAlias = Any
"""A value whose type only the author of an extension knows: what the author stored or
built, or what a tool gives back. The author uses it without a cast. This is the only
`Any` of the SDK."""
OpenObject: TypeAlias = dict[str, AuthorValue]
"""An object whose keys depend on its kind, such as a node or an op, while the SDK reads or
changes it. The contract checks its keys."""
if TYPE_CHECKING:

    class BuiltNode(OpenObject):
        """A node that a builder of `vis.ui` gives. Its keys depend on the builder, and the
        author can change it before the view opens. For a type checker, a dict that an
        author writes is not a `BuiltNode`, so a wrong key is an error."""

else:
    BuiltNode = dict
FrozenObject: TypeAlias = Mapping[str, AuthorValue]
"""An object of the wire that `freeze` made read-only. Its lists are tuples, so it is not
the generated type of the object."""
Namespace: TypeAlias = dict[str, object]
"""The names of a module, a class or a package, with the Python value of each."""
Keywords: TypeAlias = Mapping[str, object]
"""The keyword arguments of a Python call. The function that it calls knows their types."""
AnyRecord: TypeAlias = Mapping[str, object]
"""The record of any entity. Each entity names the generated type of its own."""
JSONInput: TypeAlias = (
    str | int | float | bool | None | Sequence["JSONInput"] | Mapping[str, "JSONInput"]
)


class _SignalWire(TypedDict):
    topic: str
    data_json: str
    scope: str
    published_at: int


_DoorRequest: TypeAlias = tuple[object, Mapping[str, JSONValue]]


class _LazyModule:
    """Resolve a module when a deferred type hint first needs it."""

    def __init__(self, name: str) -> None:
        self._name = name

    def __getattr__(self, name: str) -> object:
        module: ModuleType = import_module(self._name)
        return getattr(module, name)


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


def apply(make: Callable[..., _V], args: Mapping[str, object]) -> _V:
    """Call `make` with `args`, the checked arguments of an operation, by name."""
    return make(**args)


def build(
    make: Callable[..., _V], names: Iterable[str], value: Mapping[str, object]
) -> _V:
    """Call `make` with the `names` that `value` has. The contract checked the value."""
    return make(**{name: value[name] for name in names if name in value})


def compact_json_bytes(value: object) -> bytes:
    """Encode a JSON request without escapes for UTF-8 text or extra spaces."""
    return json.dumps(
        to_wire(value),
        allow_nan=False,
        ensure_ascii=False,
        separators=(",", ":"),
        sort_keys=True,
    ).encode("utf-8")
