"""Shared types for the UI builders."""

from __future__ import annotations

import json
from collections.abc import Iterable, Mapping, Sequence
from os import PathLike
from typing import TYPE_CHECKING, Literal, NotRequired, TypeAlias, TypedDict

from blockether.vis._wire import JSONInput, JSONValue, _LazyModule

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
else:
    _types = _LazyModule("blockether.vis._types_generated")

_MediaInput: TypeAlias = bytes | bytearray | memoryview | str | PathLike[str]

_CanvasAfter: TypeAlias = (
    str | Mapping[str, "JSONValue"] | Iterable[str | Mapping[str, "JSONValue"]] | None
)


class _EachSortKey(TypedDict):
    """The item path and value kind of a named sort key."""

    path: str
    kind: NotRequired[Literal["text", "number"]]


class _EachSort(TypedDict):
    """The local state slot and named sort keys of an `each`."""

    state: str
    keys: Mapping[str, _EachSortKey]


class _EachCopy(TypedDict):
    """The `each` and item key of a pressed template node."""

    each_id: str
    key: str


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
