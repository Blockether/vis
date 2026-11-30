"""Encode and materialize public callback records without copying their classes."""

from __future__ import annotations

import math
import sys
from collections.abc import Callable, Iterator, Mapping
from dataclasses import fields, is_dataclass
from types import SimpleNamespace
from typing import Any, Never, cast


class _Record(dict[str, Any]):
    # ONE record: the typed public fields of one object that a tool answered. It
    # IS a dict, so `json.dumps(r)`, `dict(r)`, `{**r}` and `isinstance(r, Mapping)`
    # work with no hook (Blockether/vis#462), and each field also answers by
    # attribute. Dict names keep their dict meaning: a field named `items` is
    # `r["items"]`. A record is read-only. Its class has the name that the tool
    # sent and no module binding, so it pickles and copies BY VALUE, as a call to
    # `make_record` (Blockether/vis#317). Methods never cross.
    #
    # `__vis_object__` on the class is the name on the wire. It marks a record for
    # every encoder that sends one back across a boundary.
    __slots__ = ("__vis_text__",)
    __vis_object__: str | None = None
    __vis_sequence_field__: str | None = None
    __vis_text__: str | None

    def __init__(self, *__vis_args__: Any, **__vis_kwargs__: Any) -> None:
        # A record takes its fields once. The text slot is unset only before
        # that, so a second `__init__` is a write and gets the read-only refusal.
        try:
            object.__getattribute__(self, "__vis_text__")
        except AttributeError:
            dict.__init__(self, *__vis_args__, **__vis_kwargs__)
            object.__setattr__(self, "__vis_text__", None)
        else:
            self.__vis_read_only__()

    def __dir__(self) -> list[str]:
        # `dir(r)` is how a reader finds the fields.
        return sorted({*dict.keys(self), *object.__dir__(self)})

    def __vis_missing_field__(self, __vis_name__: object) -> str:
        return (
            f"{type(self).__name__} has no field {__vis_name__!r}; "
            f"available fields: {', '.join(map(str, dict.keys(self))) or '(none)'}"
        )

    def __missing__(self, __vis_key__: str) -> Never:
        raise KeyError(self.__vis_missing_field__(__vis_key__))

    def __getitem__(self, __vis_key__: object, /) -> Any:
        if not isinstance(__vis_key__, str):
            raise TypeError(f"{type(self).__name__} field name must be a string")
        return dict.__getitem__(self, __vis_key__)

    def __getattr__(self, __vis_name__: str) -> Any:
        # Reached only after normal lookup fails: answer the field, or name the
        # real fields, so a guessed attribute corrects itself.
        if dict.__contains__(self, __vis_name__):
            return dict.__getitem__(self, __vis_name__)
        raise AttributeError(self.__vis_missing_field__(__vis_name__))

    def __vis_read_only__(self, *__vis_args__: Any, **__vis_kwargs__: Any) -> Never:
        raise TypeError(
            f"{type(self).__name__} is read-only; copy it with dict(r) to change it"
        )

    __setitem__ = __delitem__ = __ior__ = __vis_read_only__
    pop = popitem = clear = __vis_read_only__

    def update(self, /, *args: Any, **kwargs: Any) -> Never:
        return self.__vis_read_only__()

    def setdefault(self, /, *args: Any, **kwargs: Any) -> Never:
        return self.__vis_read_only__()

    def __setattr__(self, __vis_name__: str, __vis_value__: object) -> Never:
        raise AttributeError(
            f"{type(self).__name__} is read-only; copy it with dict(r) to change it"
        )

    def __delattr__(self, __vis_name__: str) -> None:
        self.__setattr__(__vis_name__, None)

    def __repr__(self) -> str:
        return (
            type(self).__name__
            + "("
            + ", ".join(
                f"{__k__}={__v__!r}"
                for __k__, __v__ in dict.items(self)
                if __v__ is not None
            )
            + ")"
        )

    def __str__(self) -> str:
        # The `str` of the extension's model, when its class defines its own
        # `__str__` (Blockether/vis#367).
        __vis_text__ = self.__vis_text__
        return repr(self) if __vis_text__ is None else __vis_text__

    def __reduce__(self) -> tuple[Callable[..., _Record], tuple[object, ...]]:
        return (
            make_record,
            (
                type(self).__vis_object__,
                dict(dict.items(self)),
                type(self).__vis_sequence_field__,
                self.__vis_text__,
            ),
        )


class _SequenceRecord(_Record):
    # A record that declares one field as its rows: iteration, `len`, `in`, an
    # integer index and a slice read that field (Blockether/vis#256). String keys
    # and the dict methods still read the fields.
    __slots__ = ()

    def __vis_rows__(self) -> list[Any] | tuple[Any, ...]:
        key = type(self).__vis_sequence_field__
        assert key is not None
        return dict.__getitem__(self, key)

    def __getitem__(self, __vis_key__: Any, /) -> Any:
        if not isinstance(__vis_key__, str):
            return self.__vis_rows__()[__vis_key__]
        return dict.__getitem__(self, __vis_key__)

    def __iter__(self) -> Iterator[Any]:
        return iter(self.__vis_rows__())

    def __reversed__(self) -> Iterator[Any]:
        return reversed(self.__vis_rows__())

    def __len__(self) -> int:
        return len(self.__vis_rows__())

    def __contains__(self, __vis_value__: object, /) -> bool:
        return __vis_value__ in self.__vis_rows__()


_record_classes: dict[tuple[str, str | None], type[_Record]] = {}


def make_record(
    __vis_name__: str,
    __vis_attrs__: Mapping[str, Any],
    __vis_sequence_field__: str | None = None,
    __vis_text__: str | None = None,
) -> _Record:
    # Build one record. One class serves every record of a name and sequence
    # field; `setdefault` keeps one class when two threads build it at once.
    __vis_shape__ = (__vis_name__, __vis_sequence_field__)
    __vis_cls__ = _record_classes.get(__vis_shape__)
    if __vis_cls__ is None:
        base = _Record if __vis_sequence_field__ is None else _SequenceRecord
        record_type = type(
            __vis_name__,
            (base,),
            {
                "__slots__": (),
                "__vis_object__": __vis_name__,
                "__vis_sequence_field__": __vis_sequence_field__,
            },
        )
        __vis_cls__ = _record_classes.setdefault(
            __vis_shape__, cast(type[_Record], record_type)
        )
    __vis_r__ = __vis_cls__(__vis_attrs__)
    object.__setattr__(__vis_r__, "__vis_text__", __vis_text__)
    return __vis_r__


def is_record(value: object) -> bool:
    """Return whether this value is a materialized callback record."""
    return isinstance(value, _Record)


def materialize(value: Any, convert: Any = None) -> Any:
    """Rebuild a callback's data and records, without importing any record class."""
    convert = materialize if convert is None else convert
    if is_record(value):
        return value
    if isinstance(value, list):
        return [convert(item) for item in value]
    if not isinstance(value, dict):
        return value
    name, attrs = value.get("__vis_object__"), value.get("__vis_attrs__")
    if not isinstance(name, str) or not isinstance(attrs, dict):
        return {key: convert(item) for key, item in value.items()}
    attrs = {key: convert(item) for key, item in attrs.items()}
    sequence = value.get("__vis_sequence_field__")
    if "__vis_sequence_field__" in value:
        _check_sequence(sequence, attrs)
    text = value.get("__vis_text__")
    return make_record(name, attrs, sequence, text if isinstance(text, str) else None)


def _check_sequence(field: Any, attrs: dict[str, Any]) -> None:
    if (
        not isinstance(field, str)
        or not field.isidentifier()
        or field.startswith("_")
        or field not in attrs
    ):
        raise ValueError("sequence field must name a public serialized field")
    if type(attrs[field]) not in (list, tuple):
        raise TypeError("sequence field must contain a built-in list or tuple")


def encode(value: Any, *, seal: Any = None) -> Any:
    """Encode callback data and records. The host can also seal callable references."""
    return _encode(value, seal, ())


def encode_plain(value: Any) -> Any:
    """Encode a callback result for a gateway peer, with records as JSON objects."""
    return _encode(value, None, (), plain=True)


def _encode(
    value: Any, seal: Any, path: tuple[int, ...], *, plain: bool = False
) -> Any:
    if id(value) in path:
        raise ValueError("Circular reference detected")
    # Host registration includes full result schemas. Each nested record adds
    # multiple containers to its schema, so it needs more room than plain JSON.
    limit = 256 if seal is not None else 64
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
        return [_encode(item, seal, path, plain=plain) for item in value]
    cls = type(value)
    name = getattr(cls, "__vis_object__", None)
    if isinstance(value, Mapping):
        if seal is None and not all(isinstance(key, str) for key in value.keys()):
            raise TypeError("callback result object keys must be strings")
        attrs = dict(value.items())
        if plain or not isinstance(name, str):
            return {
                str(key): _encode(item, seal, path, plain=plain)
                for key, item in attrs.items()
            }
        sequence = getattr(cls, "__vis_sequence_field__", None)
        return _encoded_record(
            name, attrs, sequence, getattr(value, "__vis_text__", None), seal, path
        )
    if is_dataclass(value) and not isinstance(value, type):
        attrs = {field.name: getattr(value, field.name) for field in fields(value)}
        if plain:
            return {
                key: _encode(item, seal, path, plain=True)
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
            _check_sequence(sequence, attrs)
        attrs = {key: item for key, item in attrs.items() if not key.startswith("_")}
        for field_name in _derived_names(cls):
            try:
                attrs[field_name] = getattr(value, field_name)
            except Exception:
                pass
        return _encoded_record(
            cls.__name__, attrs, sequence, _derived_text(value), seal, path
        )
    if seal is not None:
        if isinstance(attrs := getattr(value, "__dict__", None), dict):
            sequence = vars(cls).get("__vis_sequence_field__")
            if "__vis_sequence_field__" in vars(cls):
                _check_sequence(sequence, attrs)
            attrs = {
                key: item for key, item in attrs.items() if not str(key).startswith("_")
            }
            return _encoded_record(cls.__name__, attrs, sequence, None, seal, path)
        return value
    raise TypeError(f"unsupported callback result type: {cls.__name__}")


def _encoded_record(
    name: str,
    attrs: dict,
    sequence: str | None,
    text: str | None,
    seal: Any,
    path: tuple[int, ...],
) -> dict[str, Any]:
    return {
        "__vis_object__": name,
        "__vis_attrs__": {
            str(key): _encode(item, seal, path) for key, item in attrs.items()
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
