"""Shared types for the UI builders."""

from __future__ import annotations

import json
from collections.abc import Callable, Iterable, Mapping, Sequence
from os import PathLike
from typing import TYPE_CHECKING, TypeAlias, TypedDict

from blockether.vis._wire import BuiltNode, JSONInput, JSONValue, _LazyModule

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types

    NodeInput: TypeAlias = BuiltNode | _types.ViewComponent
    """A node that a view takes: from a builder, or written as the contract says."""
else:
    _types = _LazyModule("blockether.vis._types_generated")
    NodeInput = dict

_MediaInput: TypeAlias = bytes | bytearray | memoryview | str | PathLike[str]

_CanvasAfter: TypeAlias = (
    str | Mapping[str, "JSONValue"] | Iterable[str | Mapping[str, "JSONValue"]] | None
)


class FieldOptions(TypedDict, total=False):
    """The options that each field of a form accepts."""

    id: str
    label: str
    description: str
    is_required: bool
    default: JSONInput
    value: JSONInput
    validate: Callable[..., object] | Sequence[Callable[..., object]]
    is_growing: bool


class InputOptions(FieldOptions, total=False):
    """The options of a field that shows a text while it is empty."""

    placeholder: str


class DatetimeOptions(InputOptions, total=False):
    """The options of `vis.ui.datetime`."""

    min: str
    max: str


class SliderOptions(InputOptions, total=False):
    """The options of `vis.ui.slider`."""

    min: float
    max: float
    step: float


class TextOptions(InputOptions, total=False):
    """The options of a text field."""

    min_length: int
    max_length: int


class PlaintextOptions(TextOptions, total=False):
    """The options of `vis.ui.plaintext`."""

    icon: str


class CanvasItemFields(TypedDict, total=False):
    """The fields that each canvas item accepts."""

    text: str | None
    meta: str | None
    tone: str | None
    badges: Sequence[str] | None
    column: float | None
    row: float | None
    shape: str | None
    color: str | None
    fill: str | None
    border: str | None
    size: str | None
    icon: str | None
    picture: _types.ViewCanvasPicture | Mapping[str, JSONValue] | None
    media: _types.ViewCanvasMedia | Mapping[str, JSONValue] | None
    caption: str | None
    progress: float | None
    animation: str | None
    parent: str | None
    edges: Sequence[_types.ViewCanvasEdge | Mapping[str, JSONValue]] | None


class CanvasCardFields(CanvasItemFields, total=False):
    """The fields of a canvas card for `vis.ui.canvas.card`."""

    kind: str | None


class CanvasItemOptions(CanvasItemFields, total=False):
    """The fields of an item that a `Canvas` adds, with its position in the order."""

    after: _CanvasAfter


class CanvasValue(dict[str, JSONInput]):
    """A builder value with a record of the original wire data."""

    def __init__(self, kind: str, value: Mapping[str, JSONInput]) -> None:
        super().__init__(value)
        self._kind = kind
        self._checked = json.dumps(value)

    @staticmethod
    def checked(value: object, kind: str) -> bool:
        return (
            type(value) is CanvasValue
            and value._kind == kind
            and json.dumps(value) == value._checked
        )


# Keep the public names for inspection and pickle.
CanvasCardFields.__module__ = "blockether.vis.ui"
CanvasItemFields.__module__ = "blockether.vis.ui"
CanvasItemOptions.__module__ = "blockether.vis.ui"
CanvasValue.__module__ = "blockether.vis.ui"
DatetimeOptions.__module__ = "blockether.vis.ui"
FieldOptions.__module__ = "blockether.vis.ui"
InputOptions.__module__ = "blockether.vis.ui"
PlaintextOptions.__module__ = "blockether.vis.ui"
SliderOptions.__module__ = "blockether.vis.ui"
TextOptions.__module__ = "blockether.vis.ui"
