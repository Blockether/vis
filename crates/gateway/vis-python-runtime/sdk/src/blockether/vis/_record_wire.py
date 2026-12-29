"""One wire representation for callback records on every Python engine."""

from __future__ import annotations

from dataclasses import fields, is_dataclass
from functools import cached_property
from inspect import getmro
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    from ._wire import OpenObject


def _is_derived_source(cls: object) -> bool:
    """Whether a result of `cls` also sends its properties and its own `str` text.

    Only dataclass models of extensions qualify. Vis SDK classes keep their wire shape.
    """
    return (
        isinstance(cls, type)
        and is_dataclass(cls)
        and not str(cls.__module__).startswith("blockether.vis")
    )


def _derived_names(cls: type) -> tuple[str, ...]:
    """The public properties that a result of `cls` sends as fields, in class order.

    `property` and `functools.cached_property` count. Declared fields keep their own value.
    """
    if not _is_derived_source(cls):
        return ()
    declared = {f.name for f in fields(cls)}
    candidates = {}
    for base in reversed(getmro(cls)):
        for name, descriptor in getattr(base, "__dict__", {}).items():
            if not name.startswith("_") and name not in declared:
                candidates[name] = descriptor
    return tuple(
        name
        for name, descriptor in candidates.items()
        if isinstance(descriptor, (property, cached_property))
    )


def add_properties(value: object, attrs: OpenObject, names: tuple[str, ...]) -> None:
    for name in names:
        try:
            attrs[name] = getattr(value, name)
        except Exception:
            pass


def _derived_text(value: object) -> str | None:
    """`str(value)` for a dataclass model whose class defines its own `__str__`.

    A failing `__str__` sends no text.
    """
    cls = type(value)
    if not _is_derived_source(cls) or getattr(cls, "__str__", None) is getattr(
        object, "__str__", None
    ):
        return None
    try:
        return str(value)
    except Exception:
        return None


def record_value(
    name: str,
    attrs: OpenObject,
    sequence: str | None = None,
    text: str | None = None,
) -> OpenObject:
    record: OpenObject = {"__vis_object__": name, "__vis_attrs__": attrs}
    if sequence is not None:
        record["__vis_sequence_field__"] = sequence
    if text is not None:
        record["__vis_text__"] = text
    return record
