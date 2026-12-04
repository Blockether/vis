"""Encode and materialize public callback records without copying their classes."""

from __future__ import annotations

import math
import sys
from collections.abc import Mapping
from dataclasses import fields, is_dataclass
from types import SimpleNamespace
from typing import Any

from ._vis_records import check_sequence, materialize


# Declarations carry complete type schemas. Each record adds several JSON levels.
_HOST_DEPTH = 256
_RESULT_DEPTH = 64


def encode(value: Any, *, seal: Any = None) -> Any:
    """Encode callback data and records. The host can also seal callable references."""
    return _encode(
        value, seal, (), limit=_HOST_DEPTH if seal is not None else _RESULT_DEPTH
    )


def encode_declaration(value: Any) -> Any:
    """Encode a host declaration with callback IDs and complete type schemas."""
    return _encode(value, None, (), limit=_HOST_DEPTH)


def encode_plain(value: Any) -> Any:
    """Encode a callback result for a gateway peer, with records as JSON objects."""
    return _encode(value, None, (), limit=_RESULT_DEPTH, plain=True)


def _encode(
    value: Any, seal: Any, path: tuple[int, ...], *, limit: int, plain: bool = False
) -> Any:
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
        return [_encode(item, seal, path, limit=limit, plain=plain) for item in value]
    cls = type(value)
    name = getattr(cls, "__vis_object__", None)
    if isinstance(value, Mapping):
        if seal is None and not all(isinstance(key, str) for key in value.keys()):
            raise TypeError("callback result object keys must be strings")
        attrs = dict(value.items())
        if plain or not isinstance(name, str):
            return {
                str(key): _encode(item, seal, path, limit=limit, plain=plain)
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
            limit,
        )
    if is_dataclass(value) and not isinstance(value, type):
        attrs = {field.name: getattr(value, field.name) for field in fields(value)}
        if plain:
            return {
                key: _encode(item, seal, path, limit=limit, plain=True)
                for key, item in attrs.items()
            }

        from blockether.vis._declare import _items_field
        from blockether.vis._symbols import (
            _annotation_name,
            _derived_names,
            _derived_text,
        )

        module = sys.modules.get(cls.__module__)
        sequence = _items_field(cls, vars(module) if module else {}, _annotation_name)
        if sequence is not None or "__vis_sequence_field__" in vars(cls):
            check_sequence(sequence, attrs)
        attrs = {key: item for key, item in attrs.items() if not key.startswith("_")}
        for field_name in _derived_names(cls):
            try:
                attrs[field_name] = getattr(value, field_name)
            except Exception:
                pass
        return _encoded_record(
            cls.__name__, attrs, sequence, _derived_text(value), seal, path, limit
        )
    if seal is not None:
        if isinstance(attrs := getattr(value, "__dict__", None), dict):
            sequence = vars(cls).get("__vis_sequence_field__")
            if "__vis_sequence_field__" in vars(cls):
                check_sequence(sequence, attrs)
            attrs = {
                key: item for key, item in attrs.items() if not str(key).startswith("_")
            }
            return _encoded_record(
                cls.__name__, attrs, sequence, None, seal, path, limit
            )
        return value
    raise TypeError(f"unsupported callback result type: {cls.__name__}")


def _encoded_record(
    name: str,
    attrs: dict,
    sequence: str | None,
    text: str | None,
    seal: Any,
    path: tuple[int, ...],
    limit: int,
) -> dict[str, Any]:
    return {
        "__vis_object__": name,
        "__vis_attrs__": {
            str(key): _encode(item, seal, path, limit=limit)
            for key, item in attrs.items()
        },
        **({"__vis_sequence_field__": sequence} if sequence is not None else {}),
        **({"__vis_text__": text} if text is not None else {}),
    }


def invoke(fn: Any, args: Any, kwargs: Any) -> Any:
    """Invoke a callback with the same record argument rules as the host."""
    from blockether.vis._symbols import _call_arguments

    positional, named = _call_arguments(fn, encode(args), encode(kwargs))
    return fn(*positional, **named)


def callback_result(value: Any, *, fixture: bool = False) -> Any:
    """Round-trip a tool result as data and return the public record values."""
    if (
        fixture
        and not isinstance(value, (Mapping, tuple, list))
        and not is_dataclass(value)
    ):
        # A LocalBackend fixture can return an opaque sentinel to identify a call.
        return value
    return materialize(encode(value))


def tool_data(value: object, path: tuple[object, ...] = ()) -> Any:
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
