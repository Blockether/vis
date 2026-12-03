"""Shared types for the UI builders."""

from __future__ import annotations

import json
from collections.abc import Iterable, Mapping, Sequence
from os import PathLike
from typing import TypeAlias, TypedDict

from blockether.vis._wire import JSONInput, JSONValue

_MediaInput: TypeAlias = bytes | bytearray | memoryview | str | PathLike[str]

_CanvasAfter: TypeAlias = (
    str | Mapping[str, "JSONValue"] | Iterable[str | Mapping[str, "JSONValue"]] | None
)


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
    picture: Mapping[str, JSONValue] | None
    media: Mapping[str, JSONValue] | None
    caption: str | None
    progress: float | None
    animation: str | None
    parent: str | None
    edges: Sequence[Mapping[str, JSONValue]] | None


class CanvasCardFields(CanvasItemFields, total=False):
    """The fields of a canvas card for `vis.ui.canvas.card`."""

    kind: str | None


class CanvasItemOptions(CanvasItemFields, total=False):
    """The fields of an item that a `Canvas` adds, with its position in the order."""

    after: _CanvasAfter


class BoardIssueFields(TypedDict, total=False):
    """The fields of a board issue for `vis.ui.board.issue` and `Board.issue`."""

    key: str | None
    rank: float | None
    kind: str | None
    priority: str | None
    assignee: str | None
    epic: str | None
    points: float | None
    labels: Iterable[object] | None
    text: str | None
    due: str | None
    is_flagged: bool | None
    subtasks_done: int | None
    subtasks_total: int | None
    updated_at: int | None


class CanvasValue(dict[str, JSONInput]):
    """A builder value with a record of the wire data that passed its check."""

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
BoardIssueFields.__module__ = "blockether.vis.ui"
CanvasValue.__module__ = "blockether.vis.ui"
