"""Encode and materialize public callback records without copying their classes."""

from __future__ import annotations

import math
from collections.abc import Callable, Mapping
from dataclasses import fields, is_dataclass
from types import SimpleNamespace
from typing import TypeAlias, TypeVar

from ._record_wire import _derived_names, _derived_text, add_properties, record_value
from ._vis_records import check_sequence, materialize
from ._wire import AuthorValue, OpenObject

# Declarations carry complete type schemas. Each record adds several JSON levels.
_HOST_DEPTH = 256
_RESULT_DEPTH = 64


# Share class metadata only inside one encoding. Retain the class for the
# lifetime of its identity key, including classes with unhashable metaclasses.
_Plans = dict[int, tuple[type, str | None, tuple[str, ...]]]
_Seal: TypeAlias = "Callable[[object], object]"
_Result = TypeVar("_Result")


def encode(value: object, *, seal: _Seal | None = None) -> AuthorValue:
    """Encode callback data and records. The host can also seal callable references."""
    return _encode(
        value, seal, (), {}, limit=_HOST_DEPTH if seal is not None else _RESULT_DEPTH
    )


def encode_declaration(value: object) -> AuthorValue:
    """Encode a host declaration with callback IDs and complete type schemas."""
    return _encode(value, None, (), {}, limit=_HOST_DEPTH)


def encode_plain(value: object) -> AuthorValue:
    """Encode a callback result for a gateway peer, with records as JSON objects."""
    return _encode(value, None, (), {}, limit=_RESULT_DEPTH, plain=True)


def _encode(
    value: object,
    seal: _Seal | None,
    path: tuple[int, ...],
    plans: _Plans,
    *,
    limit: int,
    plain: bool = False,
) -> AuthorValue:
    if id(value) in path:
        raise ValueError("Circular reference detected")
    if len(path) > limit:
        raise ValueError(f"callback result nesting exceeds {limit} levels")
    path = (*path, id(value))
    if seal is not None and callable(value):
        return seal(value)
    if value is None or isinstance(value, (bool, int)):
        return value
    if isinstance(value, str):
        return str(value)
    if isinstance(value, float):
        if not math.isfinite(value):
            raise ValueError("callback results require finite numbers")
        return value
    if isinstance(value, (list, tuple)):
        return [
            _encode(item, seal, path, plans, limit=limit, plain=plain) for item in value
        ]
    cls = type(value)
    name = getattr(cls, "__vis_object__", None)
    if isinstance(value, Mapping):
        if seal is None and not all(isinstance(key, str) for key in value.keys()):
            raise TypeError("callback result object keys must be strings")
        attrs = dict(value.items())
        if plain or not isinstance(name, str):
            return {
                str(key): _encode(item, seal, path, plans, limit=limit, plain=plain)
                for key, item in attrs.items()
            }
        sequence = getattr(cls, "__vis_sequence_field__", None)
        return _encoded_record(
            name,
            attrs,
            sequence,
            getattr(value, "__vis_text__", None),
            seal,
            path,
            plans,
            limit,
        )
    if is_dataclass(value) and not isinstance(value, type):
        attrs = {field.name: getattr(value, field.name) for field in fields(value)}
        if plain:
            return {
                key: _encode(item, seal, path, plans, limit=limit, plain=True)
                for key, item in attrs.items()
            }

        plan = plans.get(id(cls))
        if plan is None:
            from blockether.vis._declare import _items_field
            from blockether.vis._symbols import _annotation_name, _record_module

            module = _record_module(cls)
            sequence = _items_field(
                cls, vars(module) if module else {}, _annotation_name
            )
            plan = plans[id(cls)] = (cls, sequence, _derived_names(cls))
        _, sequence, names = plan
        if sequence is not None:
            check_sequence(sequence, attrs)
        attrs = {key: item for key, item in attrs.items() if not key.startswith("_")}
        add_properties(value, attrs, names)
        return _encoded_record(
            cls.__name__,
            attrs,
            sequence,
            _derived_text(value),
            seal,
            path,
            plans,
            limit,
        )
    if seal is not None:
        if isinstance(attrs := getattr(value, "__dict__", None), dict):
            attrs = {
                key: item for key, item in attrs.items() if not str(key).startswith("_")
            }
            return _encoded_record(
                cls.__name__, attrs, None, None, seal, path, plans, limit
            )
        return value
    raise TypeError(f"unsupported callback result type: {cls.__name__}")


def _encoded_record(
    name: str,
    attrs: OpenObject,
    sequence: str | None,
    text: str | None,
    seal: _Seal | None,
    path: tuple[int, ...],
    plans: _Plans,
    limit: int,
) -> OpenObject:
    return record_value(
        name,
        {
            str(key): _encode(item, seal, path, plans, limit=limit)
            for key, item in attrs.items()
        },
        sequence,
        text,
    )


def invoke(fn: Callable[..., _Result], args: object, kwargs: object) -> _Result:
    """Invoke a callback with the same record argument rules as the host."""
    from blockether.vis._symbols import _call_arguments

    positional, named = _call_arguments(fn, encode(args), encode(kwargs))
    return fn(*positional, **named)


def callback_result(value: object, *, fixture: bool = False) -> AuthorValue:
    """Round-trip a tool result as data and return the public record values."""
    if (
        fixture
        and not isinstance(value, (Mapping, tuple, list))
        and not is_dataclass(value)
    ):
        # A LocalBackend fixture can return an opaque sentinel to identify a call.
        return value
    return materialize(encode(value))


def tool_data(value: object, path: tuple[object, ...] = ()) -> AuthorValue:
    """One argument as JSON data.

    A dataclass instance travels as its class name and public fields, as from the
    sandbox. So does a record that a tool answered. A `types.SimpleNamespace` travels
    as a dict of its public attributes. `path` holds the containers around `value`:
    one that holds itself is refused with the text of `json`, as in the sandbox.
    """
    if is_dataclass(value) or isinstance(
        value, (Mapping, SimpleNamespace, list, tuple)
    ):
        if any(value is held for held in path):
            raise ValueError("Circular reference detected")
        path = (*path, value)
    name = getattr(type(value), "__vis_object__", None)
    if isinstance(name, str) and isinstance(value, dict):
        return {
            "__vis_object__": name,
            "__vis_attrs__": {
                key: tool_data(item, path) for key, item in value.items()
            },
        }
    if is_dataclass(value) and not isinstance(value, type):
        return {
            "__vis_object__": type(value).__name__,
            "__vis_attrs__": {
                f.name: tool_data(getattr(value, f.name), path)
                for f in fields(value)
                if not f.name.startswith("_")
            },
        }
    if isinstance(value, SimpleNamespace):
        return {
            key: tool_data(item, path)
            for key, item in vars(value).items()
            if not key.startswith("_")
        }
    if isinstance(value, Mapping):
        return {key: tool_data(item, path) for key, item in value.items()}
    if isinstance(value, (list, tuple)):
        return [tool_data(item, path) for item in value]
    return value
