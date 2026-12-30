"""Build components for live views and input forms."""

from __future__ import annotations

import math
from collections.abc import Iterable, Mapping, Sequence
from dataclasses import dataclass
from os import PathLike
from types import EllipsisType
from typing import (
    TYPE_CHECKING,
    Final,
    Literal,
    Self,
    TypeAlias,
    TypedDict,
    TypeVar,
    Unpack,
    cast,
)

import blockether.vis as _vis
from blockether.vis._ui_generated import (
    _toggle_option,
    _ui_app,
    _ui_avatar,
    _ui_badge,
    _ui_button,
    _ui_canvas,
    _ui_canvas_card,
    _ui_canvas_edge,
    _ui_canvas_frame,
    _ui_canvas_note,
    _ui_canvas_picture,
    _ui_canvas_shape,
    _ui_canvas_text,
    _ui_card,
    _ui_chart,
    _ui_checkbox,
    _ui_code,
    _ui_collapsible,
    _ui_compare,
    _ui_datetime,
    _ui_dialog,
    _ui_diff,
    _ui_diff_preview,
    _ui_divider,
    _ui_each,
    _ui_flex,
    _ui_grid,
    _ui_heading,
    _ui_image,
    _ui_link,
    _ui_listing,
    _ui_media,
    _ui_menu,
    _ui_multiline,
    _ui_option,
    _ui_otp,
    _ui_output,
    _ui_paragraph,
    _ui_password,
    _ui_picture,
    _ui_picture_type,
    _ui_plaintext,
    _ui_progress,
    _ui_scene,
    _ui_scene_mesh,
    _ui_scene_object,
    _ui_section,
    _ui_select,
    _ui_shortcut,
    _ui_skeleton,
    _ui_slider,
    _ui_spinner,
    _ui_status,
    _ui_steps,
    _ui_table,
    _ui_table_column,
    _ui_table_group,
    _ui_table_row,
    _ui_tabs,
    _ui_tally,
    _ui_thread,
    _ui_timeline,
    _ui_toggle,
)
from blockether.vis._ui_runtime import field_bound as _ui_bound
from blockether.vis._ui_runtime import fit_items as _ui_fit
from blockether.vis._ui_types import (
    CanvasCardFields,
    CanvasItemFields,
    CanvasItemOptions,
    CanvasValue,
    DatetimeOptions,
    FieldOptions,
    InputOptions,
    NodeInput,
    PlaintextOptions,
    SliderOptions,
    TextOptions,
)
from blockether.vis._wire import (
    AuthorValue,
    BuiltNode,
    JSONInput,
    JSONObject,
    JSONValue,
    OpenObject,
    _LazyModule,
)

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
else:
    _types = _LazyModule("blockether.vis._types_generated")

__all__ = [
    "Badge",
    "BuiltNode",
    "Button",
    "Canvas",
    "CanvasCardFields",
    "CanvasCardOptions",
    "CanvasItemFields",
    "CanvasItemOptions",
    "CanvasValue",
    "Card",
    "Chart",
    "DatetimeOptions",
    "Dialog",
    "Diff",
    "FieldOptions",
    "Image",
    "Input",
    "InputOptions",
    "Link",
    "List",
    "ViewEvent",
    "ViewOptions",
    "Log",
    "LogTone",
    "Media",
    "Menu",
    "Node",
    "PlaintextOptions",
    "Progress",
    "Scene",
    "Section",
    "SliderOptions",
    "Spinner",
    "Tally",
    "Compare",
    "Status",
    "Steps",
    "Table",
    "Text",
    "TextOptions",
    "Thread",
    "Timeline",
    "Toggle",
    "plaintext",
    "password",
    "multiline",
    "select",
    "toggle",
    "checkbox",
    "slider",
    "datetime",
    "otp",
    "flex",
    "grid",
    "section",
    "collapsible",
    "dialog",
    "menu",
    "card",
    "heading",
    "paragraph",
    "divider",
    "code",
    "link",
    "spinner",
    "button",
    "status",
    "progress",
    "tally",
    "compare",
    "steps",
    "timeline",
    "badge",
    "listing",
    "chart",
    "output",
    "table",
    "app",
    "avatar",
    "each",
    "skeleton",
    "tabs",
    "diff",
    "image",
    "media",
    "picture",
    "thread",
    "scene",
    "canvas",
    "limit",
]


def _cell(value: object) -> str:
    return "" if value is None else str(value)


def _live_item(item_id: object, spec: OpenObject) -> BuiltNode:
    item = BuiltNode(id=str(item_id))
    item.update({k: v for k, v in spec.items() if v is not None})
    return item


def _node_options(
    when: JSONInput | EllipsisType,
    bind: Mapping[str, JSONInput] | None,
    hint: str | None,
    display: str | None = None,
) -> dict[str, JSONInput]:
    fields: dict[str, JSONInput] = {
        k: v
        for k, v in (("bind", bind), ("hint", hint), ("display", display))
        if v is not None
    }
    if when is not ...:
        fields["when"] = when
    return fields


def _node(type_name: str, name: str, spec: OpenObject) -> BuiltNode:
    node = BuiltNode({str(k): v for k, v in spec.items()})
    node["type"] = type_name
    node["name"] = str(name)
    return node


def _container(
    kind: str,
    children: Sequence[str | NodeInput],
    spec: OpenObject,
    *,
    id: object = None,
) -> BuiltNode:
    if children and isinstance(children[0], str):
        if id is not None:
            raise TypeError(f"vis.ui.{kind}() takes an id once")
        first, *children = children
        id = cast(str, first)
    if not children:
        raise ValueError(
            f"vis.ui.{kind}() needs at least one node. Declare its first node "
            "and add more with view.add(node, after=id)."
        )
    node = BuiltNode(type=kind, children=list(children))
    if id is not None:
        node["id"] = str(id)
    node.update(_live_fields(spec))
    if kind == "each":
        node["items"] = spec["items"]
    return node


def _live_fields(spec: OpenObject) -> BuiltNode:
    """Keep null expressions but omit absent options."""
    return BuiltNode(
        {
            str(k): v
            for k, v in spec.items()
            if (v is not ... if k == "when" else v is not None)
        }
    )


def _live_node(type_name: str, node_id: object, spec: OpenObject) -> BuiltNode:
    node = _live_fields(spec)
    node["type"] = type_name
    node["id"] = str(node_id)
    return node


_CanvasItem = TypeVar("_CanvasItem")


def _canvas_list(
    value: Iterable[_CanvasItem], argument: str, message: str | None = None
) -> list[_CanvasItem]:
    """Read a collection while naming the argument in a type error."""
    message = message or f"{argument} must be a collection"
    if not isinstance(value, (str, bytes, Mapping)):
        try:
            return list(value)
        except TypeError as error:
            raise TypeError(message) from error
    raise TypeError(message)


def _app_surfaces(surfaces: _types.ViewAppSurfaces) -> _types.ViewAppSurfaces:
    """Copy the surfaces used by SDK builders and attachments."""
    if not isinstance(surfaces, Mapping):
        raise TypeError("surfaces must be a mapping")
    return {**surfaces}


def _log_op(message: str, level: str, detail: str | None) -> _types.ViewLiveOpLog:
    """One `log` op, checked and cut to the bounds of the contract."""
    from blockether.vis import _contracts

    levels = _contracts.definition("view", "log_level")["enum"]
    if level not in levels:
        raise ValueError(f"a log level is one of {', '.join(levels)}, got {level!r}")
    if not isinstance(message, str) or not message.strip():
        raise ValueError("a log entry needs a nonblank message")
    if detail is not None and not isinstance(detail, str):
        raise TypeError("the detail of a log entry must be text")
    rule = next(
        branch["properties"]
        for branch in _contracts.definition("view", "live_op")["oneOf"]
        if branch.get("properties", {}).get("op", {}).get("const") == "log"
    )
    # The op bound is 4 times the entry bound. The host redacts secrets and then
    # cuts to the entry bound, which drops this seam with the middle, so a cut
    # here never leaves part of a labelled secret.
    op: _types.ViewLiveOpLog = {
        "op": "log",
        "level": cast("_types.ViewLogLevel", level),
        "message": _contracts.clip(message.strip(), rule["message"]["maxLength"]),
    }
    if detail is not None and detail.strip():
        op["detail"] = _contracts.clip(
            detail, rule["detail"]["maxLength"], is_detail=True
        )
    return op


def _shortcut_list(
    shortcuts: Sequence[_types.ViewShortcut | BuiltNode],
) -> list[_types.ViewShortcut | BuiltNode]:
    """Copy the shortcut list; Vis checks each shortcut on publication."""
    if not isinstance(shortcuts, (list, tuple)):
        raise TypeError("shortcuts must be a list of vis.ui.app.shortcut(...) values")
    return list(shortcuts)


def _canvas_edge(source_id: object, spec: Mapping[str, JSONInput]) -> CanvasValue:
    if "from" in spec:
        raise ValueError("use source_id, not 'from', to set the arrow source")
    edge: dict[str, JSONInput] = {"from": str(source_id)}
    edge.update({k: v for k, v in spec.items() if v is not None})
    return CanvasValue("edge", edge)


def _toggle_options(
    options: Iterable[str | Mapping[str, str]],
) -> list[Mapping[str, str]]:
    return [_toggle_option(one) if isinstance(one, str) else one for one in options]


def _check_table_columns(
    node_id: object,
    columns: Sequence[_types.ViewTableColumn | dict[str, JSONValue]] | None,
) -> None:
    for index, column in enumerate(columns or []):
        if not isinstance(column, dict):
            fix = (
                f"vis.ui.table.column({column.lower()!r}, {column!r})"
                if isinstance(column, str)
                else 'vis.ui.table.column("id", "Label")'
            )
            raise TypeError(
                f"vis.ui.table({node_id!r}): columns[{index}] is {column!r}; use {fix}"
            )


class _AppUI:
    """Build an app and the single-key shortcuts that it takes."""

    __call__: Final = staticmethod(_ui_app)
    shortcut: Final = staticmethod(_ui_shortcut)


class _SelectUI:
    """Build a select of one option, a select of many options, and their options."""

    __call__: Final = staticmethod(_ui_select)
    option: Final = staticmethod(_ui_option)


class _ToggleUI:
    """Build a segmented choice and its options."""

    __call__: Final = staticmethod(_ui_toggle)
    option: Final = staticmethod(_toggle_option)


class _LimitUI:
    """Read the limits of node fields from the view schema."""

    bound: Final = staticmethod(_ui_bound)
    fit: Final = staticmethod(_ui_fit)


class _DiffUI:
    """Build a diff and the previews of its changed files."""

    __call__: Final = staticmethod(_ui_diff)
    preview: Final = staticmethod(_ui_diff_preview)


class _TableUI:
    """Build a table and its columns, rows, and groups."""

    __call__: Final = staticmethod(_ui_table)
    column: Final = staticmethod(_ui_table_column)
    row: Final = staticmethod(_ui_table_row)
    group: Final = staticmethod(_ui_table_group)


class _PictureUI:
    """Build a picture, and read the media type of picture bytes."""

    __call__: Final = staticmethod(_ui_picture)
    type: Final = staticmethod(_ui_picture_type)


class _SceneUI:
    """Build a 3D scene and its objects and meshes."""

    __call__: Final = staticmethod(_ui_scene)
    object: Final = staticmethod(_ui_scene_object)
    mesh: Final = staticmethod(_ui_scene_mesh)


class _CanvasUI:
    """Build a canvas and its items, arrows, and pictures."""

    __call__: Final = staticmethod(_ui_canvas)
    card: Final = staticmethod(_ui_canvas_card)
    shape: Final = staticmethod(_ui_canvas_shape)
    note: Final = staticmethod(_ui_canvas_note)
    frame: Final = staticmethod(_ui_canvas_frame)
    text: Final = staticmethod(_ui_canvas_text)
    picture: Final = staticmethod(_ui_canvas_picture)
    edge: Final = staticmethod(_ui_canvas_edge)


plaintext: Final = _ui_plaintext
password: Final = _ui_password
multiline: Final = _ui_multiline
select: Final[_SelectUI] = _SelectUI()
toggle: Final[_ToggleUI] = _ToggleUI()
checkbox: Final = _ui_checkbox
slider: Final = _ui_slider
datetime: Final = _ui_datetime
otp: Final = _ui_otp
flex: Final = _ui_flex
grid: Final = _ui_grid
section: Final = _ui_section
collapsible: Final = _ui_collapsible
dialog: Final = _ui_dialog
menu: Final = _ui_menu
card: Final = _ui_card
heading: Final = _ui_heading
paragraph: Final = _ui_paragraph
divider: Final = _ui_divider
code: Final = _ui_code
link: Final = _ui_link
spinner: Final = _ui_spinner
button: Final = _ui_button
status: Final = _ui_status
progress: Final = _ui_progress
tally: Final = _ui_tally
compare: Final = _ui_compare
steps: Final = _ui_steps
timeline: Final = _ui_timeline
badge: Final = _ui_badge
listing: Final = _ui_listing
chart: Final = _ui_chart
output: Final = _ui_output
table: Final[_TableUI] = _TableUI()
app: Final[_AppUI] = _AppUI()
diff: Final[_DiffUI] = _DiffUI()
image: Final = _ui_image
media: Final = _ui_media
picture: Final[_PictureUI] = _PictureUI()
thread: Final = _ui_thread
scene: Final[_SceneUI] = _SceneUI()
canvas: Final[_CanvasUI] = _CanvasUI()
avatar: Final = _ui_avatar
each: Final = _ui_each
skeleton: Final = _ui_skeleton
tabs: Final = _ui_tabs
limit: Final[_LimitUI] = _LimitUI()


class CanvasCardOptions(CanvasItemOptions, total=False):
    """The fields of a card that `Canvas.card` adds."""

    kind: str | None


@dataclass(frozen=True)
class ViewEvent:
    """One human action on a live view.

    `value` is the new value of a changed input; a secret input gives only
    `is_set`. `values` holds every input that a submit button collected.
    A Send in an app gives `submission_id`, the id of its receipt, and `comments`:
    the replies that it collected, each with `node_id`, `thread_id`, `message_id`
    and `body`. In a full canvas thread, `message_id` identifies the comment in
    the receipt, not a message in the thread. A diff comment has the `anchor`
    of a diff line, or of a range of lines
    from `start_line` to `line`, with `start_side` when it starts on the other side.
    A pressed app shortcut gives `action`, the id that the shortcut sends, and
    `key`, the key that the person pressed. A shortcut that names a node gives an
    `activate` event of that node instead.
    An `activate` in an `each` gives the template `node_id` and `copy`, with
    `each_id` and the item `key`. A `reorder` gives `item_id` and `before_id`,
    which is None for a move to the end. Move the item in the owner's list and
    publish the new items or rows.
    A selection in a selectable table gives `item_ids`, the selected row ids.
    A draft that a person changed in a thread of an app gives `thread_id`. The event
    has no text: read the draft from `state()` of the app. A canvas draft has an
    `item_id`. On Send, each canvas comment has its `item_id` in `comments`.
    """

    type: str
    node_id: str
    seq: int
    value: AuthorValue = None
    values: Mapping[str, AuthorValue] | None = None
    is_set: bool | None = None
    submission_id: str | None = None
    comments: list[_types.ViewSubmissionComment] | None = None
    action: str | None = None
    key: str | None = None
    item_ids: list[str] | None = None
    thread_id: str | None = None
    item_id: str | None = None
    before_id: str | None = None
    copy: _types.ViewEachCopy | None = None

    @classmethod
    def _from_wire(cls, raw: _types.SdkViewEvent) -> Self:
        comments = raw.get("comments")
        item_ids = raw.get("item_ids")
        return cls(
            type=str(raw.get("type") or ""),
            node_id=str(raw.get("node_id") or ""),
            seq=int(raw.get("seq") or 0),
            value=raw.get("value"),
            values=raw.get("values"),
            is_set=raw.get("is_set"),
            submission_id=raw.get("submission_id"),
            comments=None if comments is None else list(comments),
            action=raw.get("action"),
            key=raw.get("key"),
            item_ids=None if item_ids is None else list(item_ids),
            thread_id=raw.get("thread_id"),
            item_id=raw.get("item_id"),
            before_id=raw.get("before_id"),
            copy=raw.get("copy"),
        )


class Node:
    """One node of a live view, addressed by its id."""

    def __init__(self, view: _vis.View, node_id: str, type_name: str) -> None:
        self._view = view
        self.node_id: str = str(node_id)
        self.type: str = str(type_name)

    def __repr__(self) -> str:
        return f"<vis {self.type} {self.node_id!r}>"

    def _op(
        self, name: str, fields: OpenObject | None = None, *, keep_none: bool = False
    ) -> _vis.View:
        payload: OpenObject = {**(fields or {}), "op": name, "node_id": self.node_id}
        return self._view._push(
            {k: v for k, v in payload.items() if keep_none or v is not None}
        )


class _KeyedNode(Node):
    """A node holding items the extension addresses by id: it can drop them."""

    def remove(self: Node, *item_ids: str | Iterable[str]) -> _vis.View:
        """Remove items by id. Give the ids as arguments or as one iterable."""
        # Steps and Timeline borrow this method.
        # Ids as arguments or as one iterable, because a caller with a list
        # should not have to spread it.
        ids = (
            list(item_ids[0])
            if len(item_ids) == 1 and not isinstance(item_ids[0], str)
            else list(item_ids)
        )
        return self._op("remove", {"item_ids": [str(i) for i in ids]})

    def clear(self) -> _vis.View:
        """Remove all items."""
        return self._op("clear")


class Text(Node):
    """A paragraph, heading or code block, replaced in place."""

    def set(self, text: object, **spec: JSONInput) -> _vis.View:
        """Replace the text. Use keyword arguments to change other fields that this node supports."""
        return self._op("set", {"text": str(text), **spec})


class Spinner(Node):
    """A spinner with a text, a variant and an active state."""

    def set(
        self,
        text: str | None = None,
        *,
        variant: str | None = None,
        is_active: bool | None = None,
    ) -> _vis.View:
        """Change the text, the variant or the active state. None keeps the current value."""
        return self._op(
            "set", {"text": text, "variant": variant, "is_active": is_active}
        )


class Button(Node):
    """A button that the person can press. `clicks` counts the presses."""

    def set(
        self, label: str | None = None, *, is_disabled: bool | None = None
    ) -> _vis.View:
        """Change the label or the disabled state. None keeps the current value."""
        return self._op("set", {"label": label, "is_disabled": is_disabled})

    @property
    def clicks(self) -> int:
        """How often the human pressed this button."""
        return int(self._view._node_state(self.node_id).get("clicks") or 0)


class Card(Node):
    """A titled card. A selectable card counts activations like a button."""

    def set(
        self,
        title: str | None = None,
        *,
        text: str | None = None,
        tone: LogTone | None = None,
        meta: str | None = None,
        is_selectable: bool | None = None,
    ) -> _vis.View:
        """Change the title, text, tone, meta or selectable state. None keeps the current value."""
        return self._op(
            "set",
            {
                "title": title,
                "text": text,
                "tone": tone,
                "meta": meta,
                "is_selectable": is_selectable,
            },
        )

    @property
    def clicks(self) -> int:
        """How often the human activated this card."""
        return int(self._view._node_state(self.node_id).get("clicks") or 0)


class Input(Node):
    """One input component of a live view, read and set by id.

    A secret input never shows its value: `value` is None for it, and its value
    arrives only in the `submit` event, as a `vis-secret:` handle.
    """

    def set(self, value: JSONValue) -> _vis.View:
        """Set the input value. Use None to clear it. Do not set a secret input to a value."""
        return self._op("set-value", {"value": value}, keep_none=True)

    def clear(self) -> _vis.View:
        """Clear the value of the input."""
        return self.set(None)

    @property
    def value(self) -> AuthorValue:
        """The current value, as the human or the extension last set it."""
        return self._view._node_state(self.node_id).get("value")


class Status(Node):
    """One line that tells what happens now."""

    def set(
        self,
        text: object,
        tone: LogTone | None = None,
        detail: str | None = None,
        label: str | None = None,
    ) -> _vis.View:
        """Show one line that tells what happens now, with an optional tone, detail and label."""
        return self._op(
            "set", {"text": str(text), "tone": tone, "detail": detail, "label": label}
        )


class Progress(Node):
    """A progress bar that shows a fraction, or has no known total."""

    def set(
        self,
        value: float | None = None,
        done: float | None = None,
        total: float | None = None,
        label: str | None = None,
    ) -> _vis.View:
        """Change the progress bar. Omitted arguments keep their values.

        Give `value` from 0 to 1, or `done` and `total`. When `value` is set, it
        has priority over `done` and `total`.
        """
        return self._op(
            "set", {"value": value, "done": done, "total": total, "label": label}
        )


class Tally(Node):
    """Counts as one bar of coloured shares, such as passed and failed tests."""

    def set(
        self,
        segments: Sequence[_types.ViewTallySegment | Mapping[str, JSONValue]]
        | None = None,
        *,
        total: int | None = None,
        label: str | None = None,
    ) -> _vis.View:
        """Replace the segments, the total or the label. None keeps the current value."""
        return self._op(
            "set",
            {
                "segments": None
                if segments is None
                else [dict(one) for one in segments],
                "total": total,
                "label": label,
            },
        )


class Compare(Node):
    """Labelled values one under the other, such as expected and actual values."""

    def set(
        self,
        rows: Sequence[_types.ViewCompareRow | Mapping[str, JSONValue]] | None = None,
        *,
        label: str | None = None,
    ) -> _vis.View:
        """Replace the rows or the label. None keeps the current value."""
        return self._op(
            "set",
            {
                "rows": None if rows is None else [dict(one) for one in rows],
                "label": label,
            },
        )


class Steps(Node):
    """A node that shows steps and their status. Each step has an id."""

    def set(
        self,
        step_id: str,
        label: str,
        tone: LogTone | None = None,
        detail: str | None = None,
        value: str | None = None,
    ) -> _vis.View:
        """Add or replace one step by id. Give the label in each call.

        Use the same id to change the label, tone, detail or value of the step.
        The tone shows the status.
        """
        return self._op(
            "append",
            {
                "steps": [
                    _live_item(
                        step_id,
                        {
                            "tone": tone,
                            "label": label,
                            "detail": detail,
                            "value": value,
                        },
                    )
                ]
            },
        )

    def clear(self) -> _vis.View:
        """Remove all steps."""
        return self._op("clear")

    def remove(self, *item_ids: str | Iterable[str]) -> _vis.View:
        """Remove steps by id. Give the ids as arguments or as one iterable."""
        return _KeyedNode.remove(self, *item_ids)


class Timeline(Node):
    """Bars of parallel work on one shared time scale."""

    def set(
        self,
        lane_id: str,
        label: str,
        start: int,
        end: int | None = None,
        tone: LogTone | None = None,
        detail: str | None = None,
    ) -> _vis.View:
        """Add or replace one lane by id. Times are epoch milliseconds.

        A lane without ``end`` still runs. The new lane replaces the old one, so give
        ``start`` again when you finish a lane with ``end``.
        """
        lane = _live_item(
            lane_id,
            {
                "label": label,
                "tone": tone,
                "detail": detail,
                "start": start,
                "end": end,
            },
        )
        return self._op("append", {"lanes": [lane]})

    def clear(self) -> _vis.View:
        """Remove all lanes."""
        return self._op("clear")

    def remove(self, *item_ids: str | Iterable[str]) -> _vis.View:
        """Remove lanes by id. Give the ids as arguments or as one iterable."""
        return _KeyedNode.remove(self, *item_ids)


class Badge(_KeyedNode):
    """A row of short labels, each with an optional tone."""

    def set(self, badge_id: str, label: str, tone: LogTone | None = None) -> _vis.View:
        """Add or replace one badge by id."""
        return self._op(
            "append", {"badges": [_live_item(badge_id, {"label": label, "tone": tone})]}
        )


class List(_KeyedNode):
    """A bulleted or numbered list of items."""

    def set(
        self,
        item_id: str,
        text: str,
        detail: str | None = None,
        tone: LogTone | None = None,
    ) -> _vis.View:
        """Add or replace one item by id."""
        return self._op(
            "append",
            {
                "items": [
                    _live_item(item_id, {"text": text, "detail": detail, "tone": tone})
                ]
            },
        )

    def order(self, is_ordered: bool = True) -> _vis.View:
        """Number the items, or show them as bullets again."""
        return self._op("set", {"is_ordered": bool(is_ordered)})


class Chart(_KeyedNode):
    """Bars or lines of numbers, one series for each set of values."""

    def set(
        self,
        series_id: str,
        label: str,
        values: Iterable[float],
        tone: LogTone | None = None,
    ) -> _vis.View:
        """Add or replace one series by id. ``values`` are finite numbers."""
        return self._op(
            "append",
            {
                "series": [
                    _live_item(
                        series_id,
                        {"label": label, "values": list(values), "tone": tone},
                    )
                ]
            },
        )

    def configure(
        self,
        kind: Literal["bar", "line"] | None = None,
        categories: Iterable[str] | None = None,
        label: str | None = None,
    ) -> _vis.View:
        """Change the kind (``"bar"`` or ``"line"``), the category names or the label."""
        return self._op(
            "set",
            {
                "kind": kind,
                "categories": None if categories is None else list(categories),
                "label": label,
            },
        )


LogTone: TypeAlias = Literal["idle", "running", "ok", "warn", "error"]


def _log_text(text: object) -> str:
    """Make terminal controls visible without interpreting or deleting log text."""
    from blockether.vis import _contracts

    return _contracts.log_text(text)


class Log(Node):
    """Lines of output, with an optional tone for each write."""

    def write(
        self, *lines: str | Sequence[str], tone: LogTone | None = None
    ) -> _vis.View:
        """Append complete lines, optionally styled by severity. Redact before writing.

        Each argument is one stored line, not a raw byte fragment. A tone applies only
        to this call, and omitted tones are plain. Controls are displayed literally.
        """
        given = lines[0] if len(lines) == 1 and not isinstance(lines[0], str) else lines
        return self._op(
            "append", {"lines": [_log_text(line) for line in given], "tone": tone}
        )

    def clear(self) -> _vis.View:
        """Remove all lines. The record starts again, so earlier lines do not come back."""
        return self._op("clear")


class Table(_KeyedNode):
    """Rows of cells, each row changed by id, with optional groups and selection."""

    def upsert(
        self,
        row_id: str,
        cells: Iterable[object],
        tone: LogTone | None = None,
        parent: str | None = None,
    ) -> _vis.View:
        """Add a row or replace it, by id. `parent` puts the row under a group."""
        return self._op(
            "append",
            {
                "rows": [
                    _live_item(
                        row_id,
                        {
                            "cells": [_cell(c) for c in cells],
                            "tone": tone,
                            "parent": parent,
                        },
                    )
                ]
            },
        )

    def group(
        self,
        group_id: str,
        label: str | None = None,
        tone: LogTone | None = None,
        order: int | None = None,
        is_open: bool | None = None,
    ) -> _vis.View:
        """Declare or change one table group by id.

        A row's `parent` names this id. `label` is the heading, `tone` the style
        and `order` the position. Set `is_open` to True to start with the group
        expanded. Omitted arguments keep their values. A row can name a group
        that was not declared.
        """
        return self._op(
            "append",
            {
                "groups": [
                    _live_item(
                        group_id,
                        {
                            "label": label,
                            "tone": tone,
                            "order": order,
                            "is_open": is_open,
                        },
                    )
                ]
            },
        )

    def select(self, *item_ids: str) -> _vis.View:
        """Set the selected rows of a selectable table. Give the ids of rows that exist.

        The other rows lose their selection. The selection is shared engine
        state: a surface can change it, and `View.state()` shows it.
        """
        return self._op("set", {"selected_ids": [str(item_id) for item_id in item_ids]})

    def replace(
        self, rows: Iterable[_types.ViewRow | Mapping[str, JSONValue]]
    ) -> _vis.View:
        """Make ``rows`` the whole table, in their order, in one step.

        Each row is a ``vis.ui.table.row(row_id, cells, tone=, parent=)``. Rows not
        given are dropped. A selected row that comes back stays selected, and a
        selected row that is gone loses its selection. An empty list empties the table.
        """
        if isinstance(rows, (str, dict)) or not hasattr(rows, "__iter__"):
            raise TypeError("replace takes a list of vis.ui.table.row(...) values")
        given = list(rows)
        for row in given:
            if not isinstance(row, dict) or "id" not in row:
                raise TypeError(
                    f"replace takes vis.ui.table.row(row_id, cells) values, got {row!r}"
                )
        return self._op("replace", {"rows": [dict(row) for row in given]})


class Link(_KeyedNode):
    """Links that the person can open: URLs, paths or attachments."""

    def add(
        self,
        link_id: str,
        label: object,
        target: str | PathLike[str],
        target_kind: Literal["url", "path", "attachment"] | None = None,
        tone: LogTone | None = None,
    ) -> _vis.View:
        """Add or replace one link by id.

        Set `target_kind` to "path" for a file path or to "attachment" for an
        attachment id. For a URL, set it to "url". You can omit it when the target
        starts with a scheme, such as `https:` or `mailto:`.
        """
        return self._op(
            "append",
            {
                "links": [
                    _live_item(
                        link_id,
                        {
                            "label": str(label),
                            "target": str(target),
                            "target_kind": target_kind,
                            "tone": tone,
                        },
                    )
                ]
            },
        )


class _ReplyLocation(TypedDict, total=False):
    thread_id: object
    anchor: _types.ViewAnchor | Mapping[str, JSONValue] | None
    item_id: object
    submission_id: object


class Diff(Node):
    """A unified diff that people review line by line, with threads on lines."""

    def set(
        self,
        patch: str | None = None,
        *,
        old_revision: str | None = None,
        new_revision: str | None = None,
        previews: Iterable[_types.ViewDiffPreview | Mapping[str, JSONValue]]
        | None = None,
    ) -> _vis.View:
        """Replace the patch, its revisions or its previews. Drafts of an older
        revision go stale."""
        return self._op(
            "set",
            {
                "patch": None if patch is None else str(patch),
                "old_revision": old_revision,
                "new_revision": new_revision,
                "previews": None if previews is None else list(previews),
            },
        )

    @property
    def threads(self) -> list[_types.ViewThread]:
        """The threads on the lines of this diff, as the surfaces paint them."""
        threads = self._view._node_state(self.node_id).get("threads") or []
        return cast("list[_types.ViewThread]", list(threads))

    def reply(self, body: str, **where: Unpack[_ReplyLocation]) -> JSONObject:
        """Answer in a thread of this diff. See `View.reply`."""
        return self._view.reply(self.node_id, body, **where)


class Image(Node):
    """A picture, or an old and a new picture to compare.

    It takes no op: drop it and add a new `vis.ui.image(...)` to change it.
    """


class Media(Node):
    """A sound or a video, or an old and a new version to compare.

    It takes no op: drop it and add a new `vis.ui.media(...)` to change it.
    """


class Thread(Node):
    """One conversation between people and the owner of the app."""

    @property
    def messages(self) -> list[_types.ViewMessage]:
        """The messages of this thread, oldest first."""
        return list(self._view._node_state(self.node_id).get("messages") or [])

    def reply(self, body: str, **where: Unpack[_ReplyLocation]) -> JSONObject:
        """Answer in this thread. See `View.reply`."""
        return self._view.reply(self.node_id, body, **where)


class Scene(_KeyedNode):
    """A 3D world that surfaces draw. A tick sends only what changed."""

    def set(
        self,
        *,
        background: str | None = None,
        fov: float | None = None,
        is_wrapping: bool | None = None,
        tick_ms: int | None = None,
    ) -> _vis.View:
        """Change the background, the field of view, wrapping or the tick length."""
        return self._op(
            "set",
            {
                "background": background,
                "fov": fov,
                "is_wrapping": is_wrapping,
                "tick_ms": tick_ms,
            },
        )

    def put(self, object_id: str, **changes: JSONValue) -> _vis.View:
        """Add an object, or change the given keys of one: mesh, x, y, z, rx, ry,
        rz, scale, color, is_emissive. A new object needs `mesh`."""
        return self._op("append", {"objects": [_live_item(object_id, changes)]})

    def mesh(
        self,
        mesh_id: str,
        vertices: Sequence[Sequence[float]],
        faces: Sequence[Sequence[int]],
    ) -> _vis.View:
        """Add or replace a custom mesh. See `vis.ui.scene.mesh`."""
        return self._op(
            "append", {"meshes": [_ui_scene_mesh(mesh_id, vertices, faces)]}
        )

    @property
    def objects(self) -> dict[str, _types.ViewSceneObject]:
        """The objects of this scene as the host holds them, by id."""
        held = self._view._node_state(self.node_id).get("objects") or []
        return {one["id"]: one for one in held}


class Canvas(_KeyedNode):
    """A board of items and arrows that a person pans and zooms."""

    def set(
        self,
        *,
        zoom: float | None = None,
        focus: object = None,
        flow: str | None = None,
        pattern: str | None = None,
        is_locked: bool | None = None,
        is_selectable: bool | None = None,
        label: str | None = None,
    ) -> _vis.View:
        """Move the camera or change the layout and controls.

        `zoom=0` fits the focus and `focus=""` shows the whole board.
        `is_locked=True` stops a person from moving the board. `flow` sets the
        direction of the steps. `pattern` sets the background of the board.
        """
        return self._op(
            "set",
            {
                "zoom": zoom,
                "focus": None if focus is None else str(focus),
                "flow": flow,
                "pattern": pattern,
                "is_locked": is_locked,
                "is_selectable": is_selectable,
                "label": label,
            },
        )

    def put(self, *cards: _types.ViewCanvasCard | Mapping[str, JSONInput]) -> _vis.View:
        """Add items, or replace each item that has the same ID.

        Build the items with `vis.ui.canvas.card`, `.shape`, `.note`, `.frame`,
        or `.text`.
        """
        return self._op("append", {"cards": list(cards)})

    def card(
        self, card_id: object, title: object, **spec: Unpack[CanvasCardOptions]
    ) -> _vis.View:
        """Add or replace one card. See `vis.ui.canvas.card`."""
        return self.put(_ui_canvas_card(card_id, title, **spec))

    def shape(
        self, item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
    ) -> _vis.View:
        """Add or replace a shape. See `vis.ui.canvas.shape`."""
        return self.put(_ui_canvas_shape(item_id, title, **spec))

    def note(
        self, item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
    ) -> _vis.View:
        """Add or replace a note. See `vis.ui.canvas.note`."""
        return self.put(_ui_canvas_note(item_id, title, **spec))

    def frame(
        self, item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
    ) -> _vis.View:
        """Add or replace a frame. See `vis.ui.canvas.frame`."""
        return self.put(_ui_canvas_frame(item_id, title, **spec))

    def text(
        self, item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
    ) -> _vis.View:
        """Add or replace text. See `vis.ui.canvas.text`."""
        return self.put(_ui_canvas_text(item_id, title, **spec))

    @property
    def threads(self) -> list[_types.ViewThread]:
        """The threads of the items on this canvas."""
        threads = self._view._node_state(self.node_id).get("threads") or []
        return cast("list[_types.ViewThread]", list(threads))

    def reply(
        self,
        body: str,
        *,
        thread_id: str | None = None,
        item_id: str | None = None,
        submission_id: str | None = None,
    ) -> JSONObject:
        """Answer a thread or start a thread on an item. See `View.reply`."""
        from blockether.vis import _contracts

        _contracts.check_canvas_reply(body, thread_id, item_id, submission_id)
        return self._view.reply(
            self.node_id,
            body,
            thread_id=thread_id,
            item_id=item_id,
            submission_id=submission_id,
        )

    def resolve(self, thread_id: object, *, is_resolved: bool = True) -> _vis.View:
        """Set a thread's resolved state. The thread keeps its messages and draft."""
        return self._op(
            "thread", {"thread": {"id": str(thread_id), "is_resolved": is_resolved}}
        )

    def fit(self) -> _vis.View:
        """Show the whole board."""
        return self._op("set", {"zoom": 0, "focus": ""})

    def focus(self, card_id: object, zoom: float | None = None) -> _vis.View:
        """Put one card in the centre. Without `zoom`, the scale stays."""
        return self._op("set", {"focus": str(card_id), "zoom": zoom})

    def select(self, *card_ids: object) -> _vis.View:
        """Mark cards as selected. The canvas must be selectable."""
        return self._op("set", {"selected_ids": [str(card_id) for card_id in card_ids]})

    @property
    def cards(self) -> dict[str, _types.ViewCanvasCard]:
        """The items of this canvas as the host holds them, by ID."""
        held = self._view._node_state(self.node_id).get("cards") or []
        return {one["id"]: one for one in held}

    @property
    def selected_ids(self) -> list[str]:
        """The ids of the cards that a person or the owner selected."""
        return list(self._view._node_state(self.node_id).get("selected_ids") or [])


class Toggle(Input):
    """An input that shows its options side by side."""

    def set_label(self, label: str) -> _vis.View:
        """Change the label of the toggle."""
        return self._op("set", {"label": label})


class Section(Node):
    """A section or collapsible part of a view."""

    def set(
        self, *, label: str | None = None, description: str | None = None
    ) -> _vis.View:
        """Change the label or description."""
        return self._op("set", {"label": label, "description": description})


class Dialog(Node):
    """A dialog over the view while it is open."""

    def set(
        self,
        *,
        is_open: bool | None = None,
        label: str | None = None,
        description: str | None = None,
    ) -> _vis.View:
        """Open or close the dialog, or change its label or description."""
        return self._op(
            "set", {"is_open": is_open, "label": label, "description": description}
        )


class Menu(Node):
    """A list of commands that opens from a trigger."""

    def set(self, *, label: str) -> _vis.View:
        """Change the label of the menu."""
        return self._op("set", {"label": label})


_LIVE_NODES = {
    "paragraph": Text,
    "heading": Text,
    "code": Text,
    "divider": Node,
    "spinner": Spinner,
    "button": Button,
    "status": Status,
    "progress": Progress,
    "tally": Tally,
    "compare": Compare,
    "steps": Steps,
    "timeline": Timeline,
    "badge": Badge,
    "list": List,
    "chart": Chart,
    "log": Log,
    "table": Table,
    "link": Link,
    "card": Card,
    "diff": Diff,
    "image": Image,
    "media": Media,
    "thread": Thread,
    "scene": Scene,
    "canvas": Canvas,
    "section": Section,
    "collapsible": Section,
    "dialog": Dialog,
    "menu": Menu,
    "avatar": Text,
    "each": Section,
    "skeleton": Node,
    "tabs": Section,
}
# The typed handle of each node type that is not an input. Each input type of the
# view schema has an `Input` handle. A test compares this table with the schema.


def _input_types() -> set[str]:
    """The type of each input component. The view schema owns the list."""
    from blockether.vis import _contracts

    return _contracts.input_types()


def _seconds_options(options: OpenObject) -> None:
    """Turn `flush` and `timeout` in seconds into the `*_ms` keys of the wire."""
    for name in ("flush", "timeout"):
        if f"{name}_ms" in options:
            raise TypeError(f"use {name}=<seconds>, not {name}_ms")
        seconds = options.pop(name, None)
        if seconds is None:
            continue
        if (
            (type(seconds) is not int and type(seconds) is not float)
            or not math.isfinite(seconds)
            or seconds < 0
        ):
            raise ValueError(f"{name} must be a finite nonnegative number of seconds")
        options[f"{name}_ms"] = math.ceil(seconds * 1000)


class ViewOptions(TypedDict, total=False):
    """The options of `View.open`."""

    description: str | None
    source: str | None
    session_id: str | None
    channel_ids: Sequence[str] | None
    flush: float | None
    shortcuts: Sequence[_types.ViewShortcut | BuiltNode] | None
    timeout: float | None
    settings_name: str | None
    surfaces: _types.ViewAppSurfaces | None
    icon: str | None
    scope: str | None
    is_persistent: bool | None
    agent_note: str | None
    header: Sequence[str] | None
    state: Mapping[str, JSONInput] | None
