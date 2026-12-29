"""Records: the public fields of one object that a tool answered."""

from __future__ import annotations

from collections.abc import Callable, Iterator, Mapping
from typing import TYPE_CHECKING, Never, cast

from blockether.vis._wire import AuthorValue, BuiltNode

if TYPE_CHECKING:
    from typing import Protocol

    class _Printer(Protocol):
        def _pprint_dict(
            self,
            object: Mapping[str, object],
            stream: object,
            indent: int,
            allowance: int,
            context: dict[int, int],
            level: int,
        ) -> None: ...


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


def shape_text(mapping: Mapping[str, object]) -> str:
    """`Shape: {key: type, ...}` for at most 40 keys."""
    items = (
        list(dict.items(mapping)) if type(mapping) is dict else list(mapping.items())
    )
    parts = [f"{key}: {type_name(value)}" for key, value in items[:_SHAPE_KEYS]]
    if len(items) > _SHAPE_KEYS:
        parts.append(f"… {len(items) - _SHAPE_KEYS} more")
    return "Shape: {" + ", ".join(parts) + "}"


class _Record(dict[str, AuthorValue]):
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

    def __init__(self, *__vis_args__: object, **__vis_kwargs__: object) -> None:
        # A record takes its fields once. The text slot is unset only before
        # that, so a second `__init__` is a write and gets the read-only refusal.
        if hasattr(self, "__vis_text__"):
            self.__vis_read_only__()
        super().__init__(*__vis_args__, **__vis_kwargs__)
        object.__setattr__(self, "__vis_text__", None)

    def __dir__(self) -> list[str]:
        # `dir(r)` is how a reader finds the fields.
        return sorted({*dict.keys(self), *object.__dir__(self)})

    def __vis_missing_field__(self, __vis_name__: object) -> str:
        return (
            f"{type(self).__name__} has no field {__vis_name__!r}. {shape_text(self)}"
        )

    def __missing__(self, __vis_key__: str) -> Never:
        raise KeyError(self.__vis_missing_field__(__vis_key__))

    def __getitem__(self, __vis_key__: object, /) -> AuthorValue:
        if not isinstance(__vis_key__, str):
            raise TypeError(f"{type(self).__name__} field name must be a string")
        return super().__getitem__(__vis_key__)

    def __getattr__(self, __vis_name__: str) -> AuthorValue:
        # Reached only after normal lookup fails: answer the field, or name the
        # real fields, so a guessed attribute corrects itself.
        if __vis_name__ == "__vis_text__":
            raise AttributeError(__vis_name__)
        if __vis_name__ in self.keys():
            return self[__vis_name__]
        raise AttributeError(self.__vis_missing_field__(__vis_name__))

    def __vis_read_only__(
        self, *__vis_args__: object, **__vis_kwargs__: object
    ) -> Never:
        raise TypeError(
            f"{type(self).__name__} is read-only; copy it with dict(r) to change it"
        )

    __setitem__ = __delitem__ = __ior__ = __vis_read_only__
    pop = popitem = clear = __vis_read_only__

    def update(self, /, *args: object, **kwargs: object) -> Never:
        return self.__vis_read_only__()

    def setdefault(self, /, *args: object, **kwargs: object) -> Never:
        return self.__vis_read_only__()

    def __setattr__(self, __vis_name__: str, __vis_value__: object) -> Never:
        raise AttributeError(
            f"{type(self).__name__} is read-only; copy it with dict(r) to change it"
        )

    def __delattr__(self, __vis_name__: str) -> None:
        self.__setattr__(__vis_name__, None)

    def __vis_shown__(self) -> BuiltNode:
        # The fields that print: a record omits its empty ones (Blockether/vis#520).
        return {__k__: __v__ for __k__, __v__ in self.items() if __v__ is not None}

    def __repr__(self) -> str:
        # A record prints as the map it is, so `r["key"]` reads as plainly as
        # `r.key`. `type(r).__name__` still names the record.
        return repr(self.__vis_shown__())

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
                dict(self.items()),
                type(self).__vis_sequence_field__,
                self.__vis_text__,
            ),
        )


class _SequenceRecord(_Record):
    # A record that declares one field as its rows: iteration, `len`, `in`, an
    # integer index and a slice read that field (Blockether/vis#256). String keys
    # and the dict methods still read the fields.
    __slots__ = ()

    def __vis_rows__(self) -> list[AuthorValue] | tuple[AuthorValue, ...]:
        key = type(self).__vis_sequence_field__
        assert key is not None
        return super().__getitem__(key)

    def __getitem__(self, __vis_key__: object, /) -> AuthorValue:
        if not isinstance(__vis_key__, str):
            return self.__vis_rows__()[cast("int", __vis_key__)]
        return super().__getitem__(__vis_key__)

    def __iter__(self) -> Iterator[AuthorValue]:
        return iter(self.__vis_rows__())

    def __reversed__(self) -> Iterator[AuthorValue]:
        return reversed(self.__vis_rows__())

    def __len__(self) -> int:
        return len(self.__vis_rows__())

    def __contains__(self, __vis_value__: object, /) -> bool:
        return __vis_value__ in self.__vis_rows__()


def _pprint_record(
    printer: _Printer,
    record: _Record,
    stream: object,
    indent: int,
    allowance: int,
    context: dict[int, int],
    level: int,
) -> None:
    # `pprint` lays out a record over lines like the map it prints as.
    printer._pprint_dict(
        record.__vis_shown__(), stream, indent, allowance, context, level
    )


def _register_pprint() -> None:
    try:
        import pprint
    except ImportError:
        return

    dispatch = getattr(pprint.PrettyPrinter, "_dispatch", None)
    if isinstance(dispatch, dict) and hasattr(pprint.PrettyPrinter, "_pprint_dict"):
        dispatch[_Record.__repr__] = _pprint_record


_register_pprint()

_record_classes: dict[tuple[str, str | None], type[_Record]] = {}


def make_record(
    __vis_name__: str,
    __vis_attrs__: Mapping[str, object],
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


def materialize(
    value: object, convert: Callable[[object], object] | None = None
) -> AuthorValue:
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
        check_sequence(sequence, attrs)
    text = value.get("__vis_text__")
    return make_record(name, attrs, sequence, text if isinstance(text, str) else None)


def check_sequence(field: object, attrs: BuiltNode) -> None:
    """Check that `field` names a public field that holds a built-in list or tuple."""
    if (
        not isinstance(field, str)
        or not field.isidentifier()
        or field.startswith("_")
        or field not in attrs
    ):
        raise ValueError("sequence field must name a public serialized field")
    if type(attrs[field]) not in (list, tuple):
        raise TypeError("sequence field must contain a built-in list or tuple")
