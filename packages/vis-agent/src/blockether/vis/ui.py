"""Build components for live views and input forms."""

from __future__ import annotations

import base64
import json
import os
import re
import time
from collections.abc import Iterable, Mapping, Sequence
from dataclasses import dataclass
from os import PathLike
from pathlib import Path
from typing import (
    Any,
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
from blockether.vis._wire import JSONInput, JSONValue

__all__ = [
    "Badge",
    "Board",
    "BoardIssueFields",
    "Button",
    "Canvas",
    "CanvasCardFields",
    "CanvasCardOptions",
    "CanvasItemFields",
    "CanvasItemOptions",
    "CanvasValue",
    "Card",
    "Chart",
    "Dialog",
    "Diff",
    "Image",
    "Input",
    "Link",
    "List",
    "ViewEvent",
    "ViewOptions",
    "Log",
    "LogTone",
    "Media",
    "Menu",
    "Node",
    "Progress",
    "Scene",
    "Section",
    "Spinner",
    "Stat",
    "Tally",
    "Compare",
    "Status",
    "Steps",
    "Table",
    "Text",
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
    "stat",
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
    "diff",
    "image",
    "media",
    "picture",
    "thread",
    "scene",
    "canvas",
    "board",
    "limit",
]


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


def _cell(value: object) -> str:
    return "" if value is None else str(value)


def _live_item(item_id: object, spec: Mapping[str, object]) -> dict[str, Any]:
    item: dict[str, object] = {"id": str(item_id)}
    item.update({k: v for k, v in spec.items() if v is not None})
    return item


def _node(type_name: str, name: str, spec: Mapping[str, object]) -> dict[str, Any]:
    node = {str(k): v for k, v in spec.items()}
    node["type"] = type_name
    node["name"] = str(name)
    return node


def _ui_plaintext(name: str, **spec: object) -> dict[str, Any]:
    """Return a single-line text field. The answer is a string or None."""
    _command_icon(spec.get("icon"))
    return _node("plaintext", name, spec)


def _ui_password(name: str, **spec: object) -> dict[str, Any]:
    """Return a masked password field. A nonblank answer is a `vis-secret:` handle.

    `reveal` the handle on the trusted side, and never log it. An optional field
    without a value can give None.
    """
    return _node("password", name, spec)


def _ui_multiline(name: str, **spec: object) -> dict[str, Any]:
    """Return a multiline text field. A text answer keeps its newlines.

    An optional field without a value can give None.
    """
    return _node("multiline", name, spec)


def _ui_select(
    name: str,
    options: Iterable[str | Mapping[str, JSONValue]],
    *,
    is_multiple: bool = False,
    **spec: object,
) -> dict[str, Any]:
    """Return a select field for one or more option values.

    The answer is one option value or None. With `is_multiple=True`, it is a list in
    option order.
    """
    spec["options"] = list(options)
    if is_multiple is not False:
        spec["is_multiple"] = is_multiple
    return _node("select", name, spec)


def _ui_checkbox(name: str, **spec: object) -> dict[str, Any]:
    """Return a checkbox field. The answer is a bool.

    In Vis, `is_required=True` means that the box must be ticked.
    """
    return _node("checkbox", name, spec)


def _ui_slider(name: str, **spec: object) -> dict[str, Any]:
    """Return a slider field. In Vis, the answer is a number.

    Set `min`, `max` and `step` to change the defaults of 0, 100 and 1. The wire
    type is `range`. Outside Vis, the answer can be None.
    """
    return _node("range", name, spec)


def _ui_datetime(
    name: str, mode: Literal["date", "time", "datetime"] | None = None, **spec: object
) -> dict[str, Any]:
    """Return a date, time or date-and-time field. The answer is text or None.

    The text has no time zone. Its form is `YYYY-MM-DD` for mode "date", `HH:MM` for
    "time" and `YYYY-MM-DDTHH:MM` for "datetime", the default. `min`, `max` and
    `default` use the same form.
    """
    if mode is not None:
        spec["mode"] = mode
    return _node("datetime", name, spec)


def _ui_otp(name: str, **spec: object) -> dict[str, Any]:
    """Return a one-time code field. In Vis, a nonblank answer is a `vis-secret:` handle.

    `min_length` and `max_length` set the permitted number of digits: 6 by default,
    12 at most. The code has only digits; Vis removes spaces and hyphens from the
    input. An optional code can give None.
    """
    return _node("otp", name, spec)


def _ui_option(value: str, label: str | None = None) -> dict[str, Any]:
    """Return one option of a select: the `value` of the answer and the `label` that shows.

    Without a label, the value shows.
    """
    return {"value": value} if label is None else {"value": value, "label": label}


def _command_icon(icon: object) -> object:
    if icon is not None:
        from blockether.vis import _contracts

        icons = _contracts.definition("view", "command_icon")["enum"]
        if icon not in icons:
            raise ValueError("icon must be one of " + ", ".join(icons))
    return icon


def _ui_toggle(
    name: str,
    options: Iterable[str | Mapping[str, JSONValue]],
    *,
    is_multiple: bool = False,
    **spec: object,
) -> dict[str, Any]:
    """Choose one option, or a list of options when ``is_multiple`` is true."""
    spec["options"] = [
        _toggle_option(one) if isinstance(one, str) else one for one in options
    ]
    for one in spec["options"]:
        if isinstance(one, dict):
            _command_icon(one.get("icon"))
    spec["is_multiple"] = is_multiple
    return _node("toggle", name, spec)


def _toggle_option(
    value: str, label: str | None = None, *, icon: str | None = None
) -> dict[str, Any]:
    """An option with a value and label. An icon replaces the visible label."""
    option: dict[str, object] = {
        "value": value,
        "label": value if label is None else label,
    }
    if icon is not None:
        option["icon"] = _command_icon(icon)
    return option


def _container(
    kind: str,
    children: Sequence[str | Mapping[str, object]],
    *,
    id: object = None,
    **spec: object,
) -> dict[str, Any]:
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
    node = {"type": kind, "children": list(children)}
    if id is not None:
        node["id"] = str(id)
    node.update({key: value for key, value in spec.items() if value is not None})
    return node


def _ui_flex(
    *children: str | Mapping[str, object],
    id: str | None = None,
    direction: Literal["row", "column"] = "column",
    is_wrapping: bool | None = None,
    gap: int | None = None,
    align: str | None = None,
    justify: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """Lay out children in a row or a column. A leading string names this layout.

    ``align`` sets the cross axis. In a row, ``justify`` sets the main axis,
    and ``is_wrapping`` starts a new line when the children do not fit.
    A child with ``is_growing=True`` takes free space along the main axis.
    """
    if direction == "column" and (is_wrapping is not None or justify is not None):
        raise ValueError("Only a row takes is_wrapping or justify.")
    return _container(
        "flex",
        children,
        id=id,
        direction=direction,
        is_wrapping=is_wrapping,
        gap=gap,
        align=align,
        justify=justify,
        is_growing=is_growing,
    )


def _ui_grid(
    *children: str | Mapping[str, object],
    id: str | None = None,
    columns: int | None = None,
    min_width: int | None = None,
    gap: int | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """Lay out children in equal columns. A leading string names this layout.

    ``columns`` caps the number of columns, and ``min_width`` sets the smallest
    width of each column. A narrow surface shows fewer columns.
    """
    return _container(
        "grid",
        children,
        id=id,
        columns=columns,
        min_width=min_width,
        gap=gap,
        is_growing=is_growing,
    )


def _ui_section(
    *children: str | Mapping[str, object],
    id: str | None = None,
    label: str | None = None,
    description: str | None = None,
    icon: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """Frame children with an optional label, description and icon.

    A leading string names this section.
    """
    return _container(
        "section",
        children,
        id=id,
        label=label,
        description=description,
        icon=_command_icon(icon),
        is_growing=is_growing,
    )


def _ui_card(node_id: str, title: str, **spec: JSONInput) -> dict[str, Any]:
    """A titled card with optional ``text``, ``tone`` and one ``meta`` line.

    With ``is_selectable=True`` the human can activate it like a button, and
    ``view[node_id].clicks`` counts the activations. ``reveals="key"`` names
    another app of the same owner: an activation also shows that app.
    """
    return _live_node("card", node_id, dict(spec, title=str(title)))


def _ui_heading(
    text: str,
    live_text: str | None = None,
    *,
    is_growing: bool | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Form heading, or live ``heading(id, text, level=1..6)``."""
    growth = {} if is_growing is None else {"is_growing": is_growing}
    if live_text is not None:
        return _live_node(
            "heading",
            text,
            dict(spec, **growth, text=str(live_text), level=spec.get("level", 2)),
        )
    if spec:
        raise TypeError("live heading options require both id and text")
    return {"type": "heading", "text": str(text), **growth}


def _ui_paragraph(
    text: str,
    live_text: str | None = None,
    *,
    is_growing: bool | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Form Markdown prose, or live ``paragraph(id, text)`` with inline Markdown."""
    growth = {} if is_growing is None else {"is_growing": is_growing}
    if live_text is not None:
        return _live_node("paragraph", text, dict(spec, **growth, text=str(live_text)))
    if spec:
        raise TypeError("live paragraph options require both id and text")
    return {"type": "paragraph", "text": str(text), **growth}


def _live_node(
    type_name: str, node_id: object, spec: Mapping[str, object]
) -> dict[str, Any]:
    node = {str(k): v for k, v in spec.items() if v is not None}
    node["type"] = type_name
    node["id"] = str(node_id)
    return node


def _ui_collapsible(
    node_id: object,
    label: object,
    *children: Mapping[str, object],
    default_expanded: bool = False,
    description: str | None = None,
    icon: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """A part of the view that a person opens and closes with its label.

    Local choices stay through updates. Receipts start closed.
    """
    return _container(
        "collapsible",
        children,
        id=node_id,
        label=str(label),
        default_expanded=default_expanded,
        description=description,
        icon=_command_icon(icon),
        is_growing=is_growing,
    )


def _ui_dialog(
    node_id: object,
    title: object,
    *children: Mapping[str, object],
    is_open: bool = False,
    description: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """A dialog with ``title`` that shows its children over the view while open.

    Open or close it with ``view[node_id].set(is_open=...)``. When the person
    closes it, the host sets ``is_open`` to false and sends an ``activate`` event
    for ``node_id``. A submit button in it collects the inputs of the dialog.
    """
    return _container(
        "dialog",
        children,
        id=node_id,
        label=str(title),
        description=description,
        is_open=is_open,
        is_growing=is_growing,
    )


def _ui_menu(
    node_id: object,
    label: object,
    *items: Mapping[str, object],
    icon: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """Open a list of buttons, submenus and dividers.

    A button sends its own ``activate`` event. ``is_selected`` marks a current
    choice. With an icon, the label is only the accessible name.
    """
    return _container(
        "menu",
        items,
        id=node_id,
        label=str(label),
        icon=_command_icon(icon),
        is_growing=is_growing,
    )


def _ui_divider(node_id: object, *, is_growing: bool | None = None) -> dict[str, Any]:
    """A horizontal rule. In a menu, it separates commands."""
    return _live_node("divider", node_id, {"is_growing": is_growing})


def _ui_code(
    node_id: object,
    text: object,
    *,
    language: str | None = None,
    start_line: int | None = None,
    marks: Sequence[int] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Literal code. Whitespace is kept, and content is never executed.

    ``start_line`` numbers each line from that line number. ``marks`` holds the line
    numbers to mark, such as the line where a check failed.
    """
    return _live_node(
        "code",
        node_id,
        dict(
            spec,
            text=str(text),
            language=language,
            start_line=start_line,
            marks=None if marks is None else list(marks),
        ),
    )


def _ui_spinner(
    node_id: object,
    text: object = "Working",
    *,
    variant: str = "braille",
    is_active: bool = True,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A braille, dots, line or pulse indicator. Receipts never animate."""
    return _live_node(
        "spinner",
        node_id,
        dict(spec, text=str(text), variant=variant, is_active=is_active),
    )


def _ui_button(
    node_id: object,
    label: object,
    *,
    is_disabled: bool = False,
    variant: str | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """An operator action. Accepted presses increment ``clicks`` in ``view.state()``.

    ``variant`` is ``"primary"``, ``"secondary"`` (the default) or ``"destructive"``.
    Give one primary action per form. No callback or code crosses the wire.
    Disabled buttons and completed receipts cannot be activated.
    ``reveals="key"`` names another app of the same owner: a press also shows it.
    """
    from blockether.vis import _contracts

    _command_icon(spec.get("icon"))
    complaint = _contracts.button_variant_error(variant)
    if complaint:
        raise ValueError(f"button {node_id}: {complaint}")
    return _live_node(
        "button",
        node_id,
        dict(spec, label=str(label), is_disabled=is_disabled, variant=variant),
    )


def _ui_status(
    node_id: object, text: str | None = None, **spec: JSONInput
) -> dict[str, Any]:
    """Return a status node: one line that tells what happens now.

    Options: `text`, `tone`, `detail` and `label`.
    """
    return _live_node("status", node_id, dict(spec, text=text))


def _ui_progress(node_id: object, **spec: JSONInput) -> dict[str, Any]:
    """Return a progress bar node. Give `value` from 0 to 1, or `done` and `total`.

    Without them, the bar is indeterminate.
    """
    return _live_node("progress", node_id, spec)


def _ui_stat(
    node_id: object,
    stats: Sequence[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Return a node that shows counters. Give each counter an `id`, a `label` and a `value_text`."""
    return _live_node("stat", node_id, dict(spec, stats=stats))


def _ui_tally(
    node_id: object,
    segments: Sequence[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Return counts as one bar of coloured shares, with each count under it.

    Give each segment a `label`, a `count` and a `tone`, for example
    ``{"label": "passed", "count": 41, "tone": "ok"}``. Options: `total`, the count of
    all items, while the work runs, and `label`.
    """
    return _live_node("tally", node_id, dict(spec, segments=segments))


def _ui_compare(
    node_id: object,
    rows: Sequence[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Return labelled values one under the other, such as expected and actual values.

    Give each row a `label` and a `text`, and optionally a `tone` and a `language`.
    """
    return _live_node("compare", node_id, dict(spec, rows=rows))


def _ui_steps(
    node_id: object,
    steps: Sequence[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Return a node that shows steps and their status. Give each step an `id` and a `label`.

    The default tone is "idle".
    """
    return _live_node("steps", node_id, dict(spec, steps=steps))


def _ui_timeline(
    node_id: object,
    lanes: Sequence[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Parallel work as bars on one shared time scale, like a Gantt chart.

    Each lane is ``{'id': ..., 'label': ..., 'tone': ..., 'start': ms}`` with an
    optional ``detail`` and ``end``. Times are integer epoch milliseconds. A lane
    without ``end`` still runs, and surfaces draw it up to now. Lane ids are unique,
    and no lane ends before it starts.
    """
    from blockether.vis import _contracts

    if lanes is not None:
        try:
            lanes = _contracts.checked_lanes(lanes)
        except ValueError as error:
            raise ValueError(f"timeline {node_id}: {error}") from None
    return _live_node("timeline", node_id, dict(spec, lanes=lanes))


def _ui_badge(
    node_id: object,
    badges: Sequence[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A row of short labels, each ``{'id': ..., 'label': ...}`` with an optional ``tone``.

    Use it for the state or the kind of a thing: ``Stable``, ``Beta``, ``3 open``.
    """
    return _live_node("badge", node_id, dict(spec, badges=badges))


def _ui_listing(
    node_id: object,
    items: Sequence[Mapping[str, JSONValue]] | None = None,
    *,
    is_ordered: bool = False,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A list of items, each ``{'id': ..., 'text': ...}`` with an optional ``detail`` and ``tone``.

    ``is_ordered=True`` numbers the items. It is ``list`` on the wire; the builder is
    ``listing`` so it never shadows the builtin.
    """
    return _live_node(
        "list", node_id, dict(spec, items=items, is_ordered=bool(is_ordered))
    )


def _ui_chart(
    node_id: object,
    series: Sequence[Mapping[str, JSONValue]] | None = None,
    *,
    kind: str | None = None,
    categories: Iterable[str] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Numbers as bars or lines. ``kind`` is ``"bar"`` (the default) or ``"line"``.

    Each series is ``{'id': ..., 'label': ..., 'values': [numbers]}`` with an optional
    ``tone``. ``categories`` names the values of every series in order, such as the
    days of a week. A terminal draws the same numbers with block characters.
    """
    return _live_node(
        "chart",
        node_id,
        dict(
            spec,
            series=series,
            kind=kind,
            categories=None if categories is None else list(categories),
        ),
    )


def _ui_output(node_id: object, **spec: JSONInput) -> dict[str, Any]:
    """Durable output with an independent disclosure, collapsed by default.

    ``default_expanded=True`` opens an active log initially. Updates preserve the local
    choice, and completion starts a collapsed receipt. Hiding never clears lines.
    ``window_lines`` bounds only the hot window, not the durable record.

    ``write(..., tone="warn")`` styles complete lines with a ``LogTone``, and omitted
    tones remain plain. Seeded ``line_tones`` align one-for-one with ``lines``. Redact
    before writing. ANSI controls are visible text, never executed.
    """
    return _live_node("log", node_id, spec)


def _ui_table(
    node_id: object,
    columns: Sequence[dict[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Return a table node. Rows have ids, and cells follow the column order.

    `order` sets the row order: "insertion" (the default), "newest-first" or `{'by':
    column_id, 'dir': 'desc'}`. `is_selectable=True` lets the person select rows,
    and `selected_ids` is shared state. `groups` declares the groups that rows go
    under; see `vis.ui.table.group`.
    """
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
    return _live_node("table", node_id, dict(spec, columns=columns))


def _ui_table_column(
    column_id: object, label: str | None = None, **spec: JSONInput
) -> dict[str, Any]:
    """Return a table column. Give a nonblank `label` to use it in a table. Alignment is optional."""
    return _live_item(column_id, dict(spec, label=label))


def _ui_table_row(
    row_id: object, cells: Iterable[object], **spec: JSONInput
) -> dict[str, Any]:
    """Return one row of a table: the id that later updates use, and its cells."""
    return _live_item(row_id, dict(spec, cells=[_cell(c) for c in cells]))


def _ui_table_group(
    group_id: object, label: str | None = None, **spec: JSONInput
) -> dict[str, Any]:
    """Return a table group. Set the `parent` of a row to the group id to put the row in it.

    `label` shows instead of the id, and `tone`, `order` and `is_open` are optional.
    Rows stay in the group when its label changes, because they use the group id.
    """
    return _live_item(group_id, dict(spec, label=label))


def _ui_link(
    node_id: object,
    links: Sequence[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Return a link node. Each link has an `id`, a `label` and a `target`.

    Use `target_kind` to mark a path or an attachment.
    """
    return _live_node("link", node_id, dict(spec, links=links))


def _ui_diff(
    node_id: object,
    patch: object,
    *,
    old_revision: str | None = None,
    new_revision: str | None = None,
    children: Iterable[Mapping[str, object]] | None = None,
    previews: Iterable[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A unified diff that people review line by line in an app.

    People comment on a line and send their comments. The owner answers in the same
    thread. `old_revision` and `new_revision` name the compared versions.
    `children` is the toolbar of the diff. Give it buttons for actions, menus
    for commands and toggles for choices.
    `previews` holds a `vis.ui.diff.preview(...)` for each changed picture, sound or
    video. A surface shows each one under the header of its file.
    """
    return _live_node(
        "diff",
        node_id,
        dict(
            spec,
            patch=str(patch),
            old_revision=old_revision,
            new_revision=new_revision,
            children=None if children is None else list(children),
            previews=None if previews is None else list(previews),
        ),
    )


def _ui_diff_preview(path: object, node: Mapping[str, JSONValue]) -> dict[str, Any]:
    """The picture, sound or video of the changed file `path` of a diff.

    `node` is a `vis.ui.image(...)` or a `vis.ui.media(...)`. With `before`, it
    also holds the old version.
    """
    return {"path": str(path), "node": node}


_MediaInput: TypeAlias = bytes | bytearray | memoryview | str | PathLike[str]


def _ui_picture_type(
    data: bytes | bytearray | memoryview | Sequence[int],
) -> str | None:
    """The media type of picture bytes from the magic bytes of the contract, or None."""
    from blockether.vis import _contracts

    return _contracts.picture_type(bytes(data[:64]))


def _picture_data(data_or_path: _MediaInput, most: int) -> bytes:
    """The bytes of a picture from bytes or a file path, at most `most` of them."""
    if isinstance(data_or_path, (bytes, bytearray, memoryview)):
        data = bytes(data_or_path)
    elif isinstance(data_or_path, (str, os.PathLike)):
        path = Path(data_or_path)
        if path.stat().st_size > most:
            raise ValueError(
                f"picture {str(path)!r} has {path.stat().st_size} bytes; "
                f"an image node holds at most {most} bytes"
            )
        data = path.read_bytes()
    else:
        raise TypeError("a picture is bytes or a file path")
    if len(data) > most:
        raise ValueError(
            f"the picture has {len(data)} bytes; an image node holds at most {most} bytes"
        )
    return data


def _picture_media_type(
    data: bytes, media_type: str | None, types: Sequence[str]
) -> str:
    """The media type of `data` from its magic bytes; a named `media_type` must match."""
    found = _ui_picture_type(data)
    if media_type is not None and media_type not in types:
        raise ValueError(f"media_type must be one of {', '.join(types)}")
    if found is None:
        # The engine checks the magic bytes too, so a named type cannot help.
        raise ValueError(f"the bytes are not a picture of type {', '.join(types)}")
    if media_type is not None and found != media_type:
        raise ValueError(f"the bytes are {found}, not {media_type}")
    return found


def _ui_picture(
    data_or_path: _MediaInput, *, media_type: str | None = None
) -> dict[str, Any]:
    """One picture for `vis.ui.image(..., before=...)`, from bytes or a file path.

    The media type comes from the magic bytes; a given `media_type` must match
    them. Width and height come from the header. Vis refuses a picture that is
    too large, has too many pixels, has bytes of another type or a header without
    a size, and so does this builder, with ValueError.
    """
    from blockether.vis import _contracts

    rule = _contracts.definition("view", "picture")["properties"]
    data = _picture_data(data_or_path, rule["data"]["maxLength"] // 4 * 3)
    media_type = _picture_media_type(data, media_type, rule["media_type"]["enum"])
    return _contracts.read_picture(
        {"media_type": media_type, "data": base64.b64encode(data).decode("ascii")}
    )


def _ui_image(
    node_id: object,
    data_or_path: _MediaInput,
    *,
    alt: str,
    label: str | None = None,
    before: _MediaInput | Mapping[str, JSONValue] | None = None,
    media_type: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """A picture in an app, from bytes or a file path.

    `alt` says what it shows, for a person who cannot see it. With `before` (bytes,
    a path or a `vis.ui.picture(...)`), the surface compares the old picture with
    the new one. The media type comes from the magic bytes, and width and height
    from the header. A picture larger than the contract allows raises ValueError.
    """
    from blockether.vis import _contracts

    alt_rule = next(
        branch["properties"]["alt"]
        for branch in _contracts.definition("view", "component")["oneOf"]
        if branch["properties"].get("type", {}).get("const") == "image"
    )
    if not isinstance(alt, str) or not alt.strip() or len(alt) > alt_rule["maxLength"]:
        raise ValueError(
            f"an image needs alt text of 1 to {alt_rule['maxLength']} characters"
        )
    node: dict[str, Any] = _ui_picture(data_or_path, media_type=media_type)
    if before is not None:
        node["before"] = (
            _contracts.read_picture(dict(before))
            if isinstance(before, Mapping)
            else _ui_picture(before)
        )
    return _live_node(
        "image", node_id, dict(node, alt=alt, label=label, is_growing=is_growing)
    )


def _media_data(data_or_path: _MediaInput, most: int) -> bytes:
    """The bytes of a sound or a video from bytes or a file path, at most `most` of them."""
    if isinstance(data_or_path, (bytes, bytearray, memoryview)):
        data = bytes(data_or_path)
    elif isinstance(data_or_path, (str, os.PathLike)):
        size = Path(data_or_path).stat().st_size
        if size > most:
            raise ValueError(
                f"{str(data_or_path)!r} has {size} bytes; a media node holds at most {most} bytes"
            )
        data = Path(data_or_path).read_bytes()
    else:
        raise TypeError("media is bytes, a file path or a web address")
    if len(data) > most:
        raise ValueError(
            f"the media has {len(data)} bytes; a media node holds at most {most} bytes"
        )
    return data


def _media_source(
    source: _MediaInput, kind: str | None = None, media_type: str | None = None
) -> tuple[str, dict[str, str]]:
    """`(kind, source)` of one sound or video: a web address, bytes or a file path.

    The media type of bytes comes from their magic bytes; a given `media_type`
    must match them, and so must `kind`. Bytes that more than one kind can hold,
    such as MP4, need `kind`.
    """
    from blockether.vis import _contracts

    rule = _contracts.definition("view", "media")["properties"]
    types = rule["media_type"]["enum"]
    if media_type is not None and media_type not in types:
        raise ValueError(f"media_type must be one of {', '.join(types)}")
    if kind is None and media_type is not None:
        kind = media_type.split("/")[0]
    if isinstance(source, str) and re.match(r"https?://", source):
        if kind is None:
            raise ValueError("a media web address needs kind='audio' or kind='video'")
        found = {"url": source}
        if media_type is not None:
            found["media_type"] = media_type
        return kind, found
    data = _media_data(source, rule["data"]["maxLength"] // 4 * 3)
    if media_type is not None:
        if not _contracts.matches_magic(data, media_type, "media"):
            raise ValueError(f"the bytes are not {media_type} data")
    else:
        kinds = [kind] if kind is not None else ["audio", "video"]
        matches = [
            found for one in kinds if (found := _contracts.media_type(data, one))
        ]
        if not matches:
            raise ValueError(f"the bytes are not media of type {', '.join(types)}")
        if len({found.split("/")[0] for found in matches}) > 1:
            raise ValueError(f"the bytes can be {' or '.join(matches)}: give kind=")
        media_type = matches[0]
    if kind is not None and not media_type.startswith(kind + "/"):
        raise ValueError(f"the media type {media_type} is not of kind {kind}")
    return media_type.split("/")[0], {
        "media_type": media_type,
        "data": base64.b64encode(data).decode("ascii"),
    }


def _ui_media(
    node_id: object,
    source: _MediaInput,
    *,
    alt: str,
    kind: str | None = None,
    label: str | None = None,
    before: _MediaInput | None = None,
    media_type: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """A sound or a video in an app, from bytes, a file path or a web address.

    `alt` says what it holds, for a person who cannot play it. The media type of
    bytes comes from their magic bytes. `kind` is "audio" or "video"; bytes that
    more than one kind can hold, such as MP4, and a web address need it. With
    `before` (bytes, a path or a web address), the surface also plays the old
    version. Media larger than the contract allows raises ValueError.
    """
    from blockether.vis import _contracts

    alt_rule = next(
        branch["properties"]["alt"]
        for branch in _contracts.definition("view", "component")["oneOf"]
        if branch["properties"].get("type", {}).get("const") == "media"
    )
    if not isinstance(alt, str) or not alt.strip() or len(alt) > alt_rule["maxLength"]:
        raise ValueError(
            f"a media node needs alt text of 1 to {alt_rule['maxLength']} characters"
        )
    kind, found = _media_source(source, kind, media_type)
    node: dict[str, Any] = dict(found)
    if before is not None:
        node["before"] = _media_source(before, kind)[1]
    return _live_node(
        "media",
        node_id,
        dict(node, kind=kind, alt=alt, label=label, is_growing=is_growing),
    )


def _ui_thread(
    node_id: object,
    *,
    messages: Iterable[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """One conversation in an app: people write and send, the owner replies."""
    return _live_node("thread", node_id, dict(spec, messages=list(messages or [])))


def _ui_scene(
    node_id: object,
    width: float,
    height: float,
    *,
    objects: Iterable[Mapping[str, JSONValue]] | None = None,
    meshes: Iterable[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A 3D world in an app. Send shapes, places and colours, never code.

    Axes: x right, y up, z toward the viewer. The camera fits the rectangle from
    (0, 0) to (width, height) at z=0. `fov` is the vertical field of view in
    degrees; 0 draws orthographic. Surfaces ease objects between ticks of
    `tick_ms`. With `is_wrapping`, an object that crosses an edge eases across
    it. Build items with `ui.scene.object` and `ui.scene.mesh`. Options:
    `background`, `fov`, `is_wrapping`, `tick_ms`, `label`.
    """
    return _live_node(
        "scene",
        node_id,
        dict(
            spec,
            width=width,
            height=height,
            objects=list(objects or []),
            meshes=list(meshes or []),
        ),
    )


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


_CanvasItem = TypeVar("_CanvasItem")


def _canvas_list(value: Iterable[_CanvasItem], argument: str) -> list[_CanvasItem]:
    """Read a collection while naming the argument in a type error."""
    if not isinstance(value, (str, bytes, Mapping)):
        try:
            return list(value)
        except TypeError as error:
            raise TypeError(f"{argument} must be a collection") from error
    raise TypeError(f"{argument} must be a collection")


def _ui_canvas(
    node_id: object,
    cards: Iterable[Mapping[str, JSONValue]] | None = None,
    *,
    threads: Iterable[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A board of items with arrows that a person can pan and zoom.

    Build items with `ui.canvas.card` or a builder for another item kind.
    An item usually goes one step after the last item that it comes from.
    `flow` sets the direction of the steps. With `auto`, a wide window puts
    the steps from left to right. A narrow window puts them from top to bottom.
    `pattern` sets the background. `zoom` sets the scale. At 1 the items are
    full size. At 0 the board fits the focus. `focus` names the item in the center.
    Other options are `is_locked`, `is_selectable`, `selected_ids`, and `label`.
    Pass opening threads with `threads`. Each has an ID, `item_id`, and messages.
    """
    from blockether.vis import _contracts

    node = _live_node(
        "canvas",
        node_id,
        dict(
            spec,
            cards=[] if cards is None else _canvas_list(cards, "cards"),
            threads=None if threads is None else _canvas_list(threads, "threads"),
        ),
    )
    # Keep the IDs for the checks that use more than one item.
    cards_for_check = [
        {"id": card["id"], "title": card["title"]}
        if CanvasValue.checked(card, "card")
        else card
        for card in node["cards"]
    ]
    declaration = dict(node, cards=cards_for_check)
    if complaint := _contracts.live_node_fault(_contracts.deepcopy_json(declaration)):
        raise ValueError(complaint)
    return node


def _ui_canvas_card(
    card_id: object,
    title: object,
    *,
    after: _CanvasAfter = None,
    **spec: Unpack[CanvasCardFields],
) -> CanvasValue:
    """Build an item with a title and optional text, style, and arrows.

    Pass an item ID or a `ui.canvas.edge` value to `after`, or pass a list of
    them. Each arrow ends at this item. `column` sets the step and `row` sets
    the place in that step. `parent` names the frame that holds this item.
    `kind` sets the item kind. The default is `card`.
    Use `color`, `fill`, `border`, `size`, and `icon` to set the style.
    Build `picture` with `ui.canvas.picture`. For `media`, pass a dictionary
    with `kind`, `url`, and `alt`.
    """
    if after is not None:
        if spec.get("edges") is not None:
            raise ValueError("use after or edges, not both")
        sources = (
            [after]
            if isinstance(after, (str, Mapping))
            else _canvas_list(after, "after")
        )
        edges = []
        for index, one in enumerate(sources):
            if isinstance(one, str):
                edges.append({"from": one})
            elif isinstance(one, Mapping):
                edges.append(one if isinstance(one, dict) else dict(one))
            else:
                raise TypeError(f"after[{index}] must be an item ID or an arrow")
        if all(isinstance(edge.get("from"), str) for edge in edges):
            from blockether.vis import _contracts

            edges = list(
                {_contracts.trim_live_id(edge["from"]): edge for edge in edges}.values()
            )
        spec["edges"] = edges or None
    picture = spec.get("picture")
    has_checked_picture = CanvasValue.checked(picture, "picture")
    if isinstance(picture, Mapping):
        spec["picture"] = dict(picture)
    item: dict[str, Any] = _live_item(card_id, dict(spec, title=str(title)))
    declaration = dict(item)
    if has_checked_picture:
        declaration.pop("picture")
    edges = item.get("edges")
    if isinstance(edges, (list, tuple)):
        declaration["edges"] = [
            {"from": edge["from"]} if CanvasValue.checked(edge, "edge") else edge
            for edge in edges
        ]
    _ui_canvas(card_id, [declaration])
    return CanvasValue("card", item)


def _ui_canvas_shape(
    item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
) -> CanvasValue:
    """Build a shape. `shape` sets the outline. The default is `rectangle`."""
    return _ui_canvas_card(item_id, title, kind="shape", **spec)


def _ui_canvas_note(
    item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
) -> CanvasValue:
    """Build a note. Set its content with `text`."""
    return _ui_canvas_card(item_id, title, kind="note", **spec)


def _ui_canvas_frame(
    item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
) -> CanvasValue:
    """Build a frame. Its items use this ID as their `parent`."""
    return _ui_canvas_card(item_id, title, kind="frame", **spec)


def _ui_canvas_text(
    item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
) -> CanvasValue:
    """Build a text label. Add a second line with `text`."""
    return _ui_canvas_card(item_id, title, kind="text", **spec)


def _ui_canvas_picture(
    data_or_path: _MediaInput,
    *,
    alt: str,
    media_type: str | None = None,
    fit: str | None = None,
) -> CanvasValue:
    """Build an item picture from bytes or a file path.

    `alt` says what the picture shows. The media type and size come from the
    picture. A given `media_type` must match. `fit="contain"` keeps the whole
    picture visible. The default, `cover`, fills the area and can cut the edges.
    """
    from blockether.vis import _contracts

    picture = dict(_ui_picture(data_or_path, media_type=media_type), alt=alt)
    if fit is not None:
        picture["fit"] = fit
    return CanvasValue(
        "picture", _contracts.validate("view", "canvas_picture_declaration", picture)
    )


def _ui_canvas_edge(source_id: object, **spec: JSONInput) -> CanvasValue:
    """Build an arrow from `source_id` to the item that holds it.

    Pass the arrow to the item's `after`. Set its appearance with `label`,
    `tone`, `color`, `route`, `line`, `start_mark`, and `end_mark`. Set
    `is_active=True` to animate it. `animation` sets the type of movement.
    """
    from blockether.vis import _contracts

    if "from" in spec:
        raise ValueError("use source_id, not 'from', to set the arrow source")
    edge: dict[str, JSONInput] = {"from": str(source_id)}
    edge.update({k: v for k, v in spec.items() if v is not None})
    return CanvasValue("edge", _contracts.validate("view", "canvas_edge", edge))


def _ui_scene_object(
    object_id: object, mesh: object, **spec: JSONInput
) -> dict[str, Any]:
    """One object of a scene: a builtin or custom mesh, placed and coloured.

    Keys: x, y, z, rx, ry, rz (degrees, applied X then Y then Z), scale, color
    (`#rrggbb`) and is_emissive (lit by itself, not by the light). Builtin meshes:
    box, tetrahedron, octahedron, icosahedron, sphere and cone (apex at +y).
    """
    return _live_item(object_id, dict(spec, mesh=str(mesh)))


def _ui_scene_mesh(
    mesh_id: object, vertices: Iterable[Sequence[float]], faces: Iterable[Sequence[int]]
) -> dict[str, Any]:
    """A custom scene mesh: vertices `[x, y, z]` and triangles `[a, b, c]`.

    List the vertices of each face counterclockwise, seen from outside.
    """
    return {
        "id": str(mesh_id),
        "vertices": [[float(x), float(y), float(z)] for x, y, z in vertices],
        "faces": [[int(a), int(b), int(c)] for a, b, c in faces],
    }


def _ui_app(
    title: object,
    *nodes: Mapping[str, object],
    description: object = None,
    key: object = None,
    shortcuts: Sequence[Mapping[str, JSONValue]] | None = None,
    header: Iterable[dict[str, object]] | None = None,
    icon: str | None = None,
    surfaces: dict[str, str | bool] | None = None,
    settings_name: object = None,
    scope: str | None = None,
    is_persistent: bool | None = None,
    **options: JSONValue,
) -> dict[str, Any]:
    """An app declaration for `View.open`: a live view that stays in the session.

    An app accepts the same nodes as a form, plus `diff` and `thread`.
    `key` makes the app adoptable: its owner can open the same key again later.
    `shortcuts` is a list of `vis.ui.app.shortcut(...)` values, at most 32.
    `header` is a list of at most 8 nodes with ids that the app header shows, in
    order, next to the back and close controls: buttons, menus, toggles,
    statuses, badges, plaintext inputs and selects. The header shows compact
    controls; give an input a placeholder. A patch changes them by id.
    `icon` selects an app icon, such as `review`, `chart`, `music` or `terminal`.
    `surfaces` sets where the app shows by default, for example
    `{"inline": False, "session": "chat"}`. `inline` shows it in the chat turn
    that opened it. `session` is `sidebar`, `chat` or `off` for the session apps
    button. The person's settings can change both; an app with a `key` gets its
    own settings. `settings_name` names these settings. Give one name to the apps
    that have different keys and are one app for the person: they then share one
    pair of settings. The default is the `key`.
    `scope="global"` makes an app of no session, which people open from its
    icon in the Companion header or from `C-x b o` in the TUI. An SDK program opens one with `View.attach(...)`,
    and an extension opens one from the `open` function of its `vis.GlobalApp`.
    It needs a `key`. `is_persistent=False` lets a
    global app end at a gateway restart; by default it comes back.
    """
    request: dict[str, Any] = {str(k): v for k, v in options.items()}
    request.update(placement="attachment", title=str(title), nodes=list(nodes))
    if header is not None:
        from blockether.vis import _contracts

        header = list(header)
        for index, node in enumerate(header):
            if isinstance(node, dict) and "id" not in node:
                filled = _contracts.fill_live_node(node)
                if "id" in filled:
                    header[index] = dict(node, id=filled["id"])
        if not all(isinstance(node, dict) and node.get("id") for node in header):
            raise ValueError("each vis.ui.app header node needs an id")
        request["nodes"] = header + request["nodes"]
        request["header"] = [str(node["id"]) for node in header]
    if description is not None:
        request["description"] = str(description)
    if key is not None:
        request["key"] = str(key)
    if shortcuts is not None:
        request["shortcuts"] = _shortcut_list(shortcuts)
    if icon is not None:
        from blockether.vis import _contracts

        icons = _contracts.definition("view", "app_icon")["enum"]
        if icon not in icons:
            raise ValueError("icon must be one of " + ", ".join(icons))
        request["icon"] = icon
    if surfaces is not None:
        request["surfaces"] = _app_surfaces(surfaces)
    if settings_name is not None:
        request["settings_name"] = str(settings_name)
    request.update(_app_scope(scope, is_persistent, key))
    return request


def _app_scope(
    scope: str | None, is_persistent: bool | None, key: object
) -> dict[str, JSONValue]:
    """Check the scope keys of an app, as the engine does, before the host sees them."""
    from blockether.vis import _contracts

    scopes = _contracts.definition("view", "app_scope")["enum"]
    keys = {}
    if scope is not None:
        if scope not in scopes:
            raise ValueError("scope must be one of " + ", ".join(scopes))
        keys["scope"] = scope
    if is_persistent is not None:
        if not isinstance(is_persistent, bool):
            raise TypeError("is_persistent must be True or False")
        if scope != "global":
            raise ValueError('only an app with scope="global" takes is_persistent')
        keys["is_persistent"] = is_persistent
    if scope == "global" and (key is None or not str(key).strip()):
        raise ValueError('an app with scope="global" needs a key that names it')
    return keys


def _app_surfaces(surfaces: Mapping[str, str | bool]) -> dict[str, str | bool]:
    """Check the declared surfaces of an app before the host sees them."""
    from blockether.vis import _contracts

    rule = _contracts.definition("view", "app_surfaces")["properties"]
    places = rule["session"]["enum"]
    if not isinstance(surfaces, dict) or set(surfaces) - set(rule):
        raise TypeError(
            "surfaces must be a dict with only " + " and ".join(sorted(rule))
        )
    if "inline" in surfaces and not isinstance(surfaces["inline"], bool):
        raise TypeError("surfaces inline must be True or False")
    if "session" in surfaces and surfaces["session"] not in places:
        raise TypeError("surfaces session must be one of " + ", ".join(places))
    return dict(surfaces)


class _ShortcutField(TypedDict, total=False):
    maxLength: int


class _ShortcutRules(TypedDict):
    pattern: str
    names: tuple[str, ...]
    properties: dict[str, _ShortcutField]


def _shortcut_rules() -> _ShortcutRules:
    from blockether.vis import _contracts

    key = _contracts.definition("view", "shortcut_key")["oneOf"]
    return {
        "pattern": next(b["pattern"] for b in key if "pattern" in b),
        "names": tuple(next(b["enum"] for b in key if "enum" in b)),
        "properties": _contracts.definition("view", "shortcut")["properties"],
    }


def _ui_shortcut(
    key: object, action: object = None, *, node_id: object = None, label: object = None
) -> dict[str, Any]:
    """One app shortcut: `key` sends `action` to the owner, or presses `node_id`.

    `key` is one printable ASCII character from `!` to `~` (case-sensitive) or
    one named key, such as `Enter` or `ArrowUp`. Give exactly one of `action`
    (the id of a `shortcut` event) and `node_id` (a button or selectable card).
    `label` is the short legend text.
    """
    rules = _shortcut_rules()
    if not isinstance(key, str) or not (
        re.fullmatch(rules["pattern"], key) or key in rules["names"]
    ):
        raise ValueError(
            "vis.ui.app.shortcut key must be one printable ASCII character from ! to ~ "
            f"or one of {', '.join(rules['names'])}, got {key!r}"
        )
    if (action is None) == (node_id is None):
        raise ValueError(
            "vis.ui.app.shortcut requires exactly one of action and node_id"
        )
    shortcut = {"key": key}
    for name, value in (("action", action), ("node_id", node_id), ("label", label)):
        if value is None:
            continue
        limit = rules["properties"][name].get("maxLength")
        if (
            not isinstance(value, str)
            or not value.strip()
            or (limit is not None and len(value) > limit)
        ):
            bound = f" of at most {limit} characters" if limit else ""
            raise ValueError(f"vis.ui.app.shortcut {name} must be nonblank text{bound}")
        shortcut[name] = value
    return shortcut


def _log_op(message: str, level: str, detail: str | None) -> dict[str, str]:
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
    op = {
        "op": "log",
        "level": level,
        "message": _contracts.clip(message.strip(), rule["message"]["maxLength"]),
    }
    if detail is not None and detail.strip():
        op["detail"] = _contracts.clip(
            detail, rule["detail"]["maxLength"], is_detail=True
        )
    return op


def _agent_note_text(text: str) -> str:
    """Check the note of an app for the model before the host sees it."""
    from blockether.vis import _contracts

    if not isinstance(text, str):
        raise TypeError("an agent note must be text")
    limit = _contracts.definition("view", "live_view")["properties"]["agent_note"][
        "maxLength"
    ]
    if len(text) > limit:
        raise ValueError(
            f"an agent note holds at most {limit} characters, got {len(text)}"
        )
    return text


def _shortcut_list(
    shortcuts: Sequence[Mapping[str, object]],
) -> list[dict[str, JSONValue]]:
    """Check a list of `vis.ui.app.shortcut(...)` values before the host sees it."""
    from blockether.vis import _contracts

    if isinstance(shortcuts, (str, Mapping)) or not isinstance(
        shortcuts, (list, tuple)
    ):
        raise TypeError("shortcuts must be a list of vis.ui.app.shortcut(...) values")
    limit = _contracts.definition("view", "live_view")["properties"]["shortcuts"].get(
        "maxItems"
    )
    if limit is not None and len(shortcuts) > limit:
        raise ValueError(f"an app has at most {limit} shortcuts, got {len(shortcuts)}")
    checked, keys = [], set()
    for shortcut in shortcuts:
        if not isinstance(shortcut, Mapping):
            raise TypeError("each shortcut must be a vis.ui.app.shortcut(...) value")
        unknown = set(shortcut) - {"key", "action", "node_id", "label"}
        if unknown:
            raise ValueError(f"a shortcut has no field {sorted(unknown)[0]!r}")
        one = _ui_shortcut(
            shortcut.get("key"),
            shortcut.get("action"),
            node_id=shortcut.get("node_id"),
            label=shortcut.get("label"),
        )
        if one["key"] in keys:
            raise ValueError(f"the shortcut key {one['key']!r} is given twice")
        keys.add(one["key"])
        checked.append(one)
    return checked


def _ui_bound(node_type: str, field: str) -> int:
    """The most items (`maxItems`) or characters (`maxLength`) that Vis takes in `field`.

    The value comes from the view schema, so it changes with Vis. For example
    `vis.ui.limit.bound("diff", "threads")` is 200. Raises ValueError for a node type or
    a field that has no bound.
    """
    from blockether.vis import _contracts

    for bound in _contracts.bounds(node_type):
        if bound.field == field:
            return bound.limit
    raise ValueError(f"a {node_type} node has no bound on {field!r}")


def _ui_fit(items: Sequence[Any], node_type: str, field: str) -> tuple[list[Any], int]:
    """`(kept, left)`: the first `vis.ui.limit.bound(node_type, field)` items, and how many stay out.

    Tell the person what stays out, for example in a label: `f"{left} more not shown"`.
    """
    limit = _ui_bound(node_type, field)
    kept = list(items)
    return kept[:limit], max(0, len(kept) - limit)


def _ui_board(
    node_id: object,
    columns: Iterable[Mapping[str, JSONValue]],
    issues: Iterable[Mapping[str, JSONValue]] | None = None,
    *,
    people: Iterable[Mapping[str, JSONValue]] | None = None,
    epics: Iterable[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A board: columns of issues that people move, open and change.

    Build `columns` with `vis.ui.board.column`, `issues` with
    `vis.ui.board.issue`, `people` with `vis.ui.board.person` and `epics` with
    `vis.ui.board.epic`. `is_editable=True` lets people move, make, change and
    delete issues. `is_selectable=True` lets a person select one issue.
    `group_by` ("assignee", "epic" or "priority") puts the issues in rows. The
    board shows the issues that it gets: filter them in the app.
    """
    from blockether.vis import _contracts

    node = _live_node(
        "board",
        node_id,
        dict(
            spec,
            columns=list(columns),
            issues=list(issues or []),
            people=None if people is None else list(people),
            epics=None if epics is None else list(epics),
        ),
    )
    if complaint := _contracts.live_node_fault(_contracts.deepcopy_json(node)):
        raise ValueError(complaint)
    return node


def _ui_board_column(
    column_id: object,
    title: object,
    *,
    tone: str | None = None,
    limit: int | None = None,
    is_done: bool | None = None,
) -> dict[str, Any]:
    """One column of a board. `limit` marks a column that holds too many issues.
    `is_done=True` marks the issues in it as done."""
    return _live_item(
        column_id,
        {"title": str(title), "tone": tone, "limit": limit, "is_done": is_done},
    )


def _ui_board_person(
    person_id: object, name: object, *, color: str | None = None
) -> dict[str, Any]:
    """One person that an issue can name as its `assignee`. `color` is #rrggbb."""
    return _live_item(person_id, {"name": str(name), "color": color})


def _ui_board_epic(
    epic_id: object, title: object, *, color: str | None = None
) -> dict[str, Any]:
    """One epic that an issue can name as its `epic`. `color` is #rrggbb."""
    return _live_item(epic_id, {"title": str(title), "color": color})


def _ui_board_issue(
    issue_id: object, title: object, column: object, **spec: Unpack[BoardIssueFields]
) -> dict[str, Any]:
    """One issue in `column`.

    Optional fields: `key` (for example VIS-12), `rank`, `kind` (task, story, bug,
    epic or subtask), `priority` (highest to lowest), `assignee`, `epic`,
    `points`, `labels`, `text` (Markdown), `due` (YYYY-MM-DD), `is_flagged`,
    `subtasks_done`, `subtasks_total` and `updated_at`.
    """
    if (labels := spec.get("labels")) is not None:
        spec["labels"] = [str(one) for one in labels]
    return _live_item(issue_id, dict(spec, title=str(title), column=str(column)))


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


class _BoardUI:
    """Build a board and its columns, people, epics and issues."""

    __call__: Final = staticmethod(_ui_board)
    column: Final = staticmethod(_ui_board_column)
    person: Final = staticmethod(_ui_board_person)
    epic: Final = staticmethod(_ui_board_epic)
    issue: Final = staticmethod(_ui_board_issue)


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
stat: Final = _ui_stat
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
board: Final[_BoardUI] = _BoardUI()
limit: Final[_LimitUI] = _LimitUI()


class CanvasCardOptions(CanvasItemOptions, total=False):
    """The fields of a card that `Canvas.card` adds."""

    kind: str | None


@dataclass(frozen=True)
class ViewEvent:
    """One human action on a live view: `change`, `submit`, `activate`, `select`, `shortcut` or `draft`.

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
    A selection in a selectable table gives `item_ids`, the selected row ids.
    A draft that a person changed in a thread of an app gives `thread_id`. The event
    has no text: read the draft from `state()` of the app. A canvas draft has an
    `item_id`. On Send, each canvas comment has its `item_id` in `comments`.
    A board `move` gives `item_id`, the `column` and the `index` in that column:
    the host has moved the issue. A board `edit` gives `values`, the fields that
    the person set, and `item_id`, or no `item_id` for a new issue; `is_removed`
    asks to delete the issue. The owner makes the change, for example with
    `Board.apply(event)`.
    """

    type: str
    node_id: str
    seq: int
    value: Any = None
    values: Mapping[str, Any] | None = None
    is_set: bool | None = None
    submission_id: str | None = None
    comments: list[Mapping[str, Any]] | None = None
    action: str | None = None
    key: str | None = None
    item_ids: list[str] | None = None
    thread_id: str | None = None
    item_id: str | None = None
    column: str | None = None
    index: int | None = None
    is_removed: bool | None = None

    @classmethod
    def _from_wire(cls, raw: Mapping[str, Any]) -> Self:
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
            column=raw.get("column"),
            index=raw.get("index"),
            is_removed=raw.get("is_removed"),
        )


class Node:
    """One node of a live view, addressed by its id."""

    def __init__(self, view: _vis.View, node_id: str, type_name: str) -> None:
        self._view = view
        self.node_id: str = str(node_id)
        self.type: str = str(type_name)

    def __repr__(self) -> str:
        return f"<vis {self.type} {self.node_id!r}>"

    def _op(self, name: str, keep_none: bool = False, **payload: object) -> _vis.View:
        payload["op"] = name
        payload["node_id"] = self.node_id
        return self._view._push(
            {k: v for k, v in payload.items() if keep_none or v is not None}
        )


class _KeyedNode(Node):
    """A node holding items the extension addresses by id: it can drop them."""

    def remove(self: Node, *item_ids: str | Iterable[str]) -> _vis.View:
        """Remove items by id. Give the ids as arguments or as one iterable."""
        # Stat, Steps and Timeline borrow this method, so `self` can be any node.
        # Ids as arguments or as one iterable, because a caller with a list
        # should not have to spread it.
        ids = (
            list(item_ids[0])
            if len(item_ids) == 1 and not isinstance(item_ids[0], str)
            else list(item_ids)
        )
        return self._op("remove", item_ids=[str(i) for i in ids])

    def clear(self) -> _vis.View:
        """Remove all items."""
        return self._op("clear")


class Text(Node):
    """A paragraph, heading or code block, replaced in place."""

    def set(self, text: object, **spec: Any) -> _vis.View:
        """Replace the text. Use keyword arguments to change other fields that this node supports."""
        return self._op("set", text=str(text), **spec)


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
        return self._op("set", text=text, variant=variant, is_active=is_active)


class Button(Node):
    """A button that the person can press. `clicks` counts the presses."""

    def set(
        self, label: str | None = None, *, is_disabled: bool | None = None
    ) -> _vis.View:
        """Change the label or the disabled state. None keeps the current value."""
        return self._op("set", label=label, is_disabled=is_disabled)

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
            title=title,
            text=text,
            tone=tone,
            meta=meta,
            is_selectable=is_selectable,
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
        return self._op("set-value", value=value, keep_none=True)

    def clear(self) -> _vis.View:
        """Clear the value of the input."""
        return self.set(None)

    @property
    def value(self) -> Any:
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
        return self._op("set", text=str(text), tone=tone, detail=detail, label=label)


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
        return self._op("set", value=value, done=done, total=total, label=label)


class Tally(Node):
    """Counts as one bar of coloured shares, such as passed and failed tests."""

    def set(
        self,
        segments: Sequence[Mapping[str, JSONValue]] | None = None,
        *,
        total: int | None = None,
        label: str | None = None,
    ) -> _vis.View:
        """Replace the segments, the total or the label. None keeps the current value."""
        return self._op(
            "set",
            segments=None if segments is None else [dict(one) for one in segments],
            total=total,
            label=label,
        )


class Compare(Node):
    """Labelled values one under the other, such as expected and actual values."""

    def set(
        self,
        rows: Sequence[Mapping[str, JSONValue]] | None = None,
        *,
        label: str | None = None,
    ) -> _vis.View:
        """Replace the rows or the label. None keeps the current value."""
        return self._op(
            "set",
            rows=None if rows is None else [dict(one) for one in rows],
            label=label,
        )


class Stat(Node):
    """A node that shows counters. Each counter has an id."""

    def set(
        self, stat_id: str, value_text: object, label: str, tone: LogTone | None = None
    ) -> _vis.View:
        """Add or replace one counter by id. Give the label in each call."""
        return self._op(
            "append",
            stats=[
                _live_item(
                    stat_id,
                    {"value_text": str(value_text), "label": label, "tone": tone},
                )
            ],
        )

    def clear(self) -> _vis.View:
        """Remove all counters."""
        return self._op("clear")

    def remove(self, *item_ids: str | Iterable[str]) -> _vis.View:
        """Remove counters by id. Give the ids as arguments or as one iterable."""
        return _KeyedNode.remove(self, *item_ids)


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
            steps=[
                _live_item(
                    step_id,
                    {"tone": tone, "label": label, "detail": detail, "value": value},
                )
            ],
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
        from blockether.vis import _contracts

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
        complaint = _contracts.lanes_error([lane])
        if complaint:
            raise ValueError(f"timeline {self.node_id}: {complaint}")
        return self._op("append", lanes=[lane])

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
            "append", badges=[_live_item(badge_id, {"label": label, "tone": tone})]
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
            items=[_live_item(item_id, {"text": text, "detail": detail, "tone": tone})],
        )

    def order(self, is_ordered: bool = True) -> _vis.View:
        """Number the items, or show them as bullets again."""
        return self._op("set", is_ordered=bool(is_ordered))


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
            series=[
                _live_item(
                    series_id, {"label": label, "values": list(values), "tone": tone}
                )
            ],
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
            kind=kind,
            categories=None if categories is None else list(categories),
            label=label,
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
        from blockether.vis import _contracts

        tones = _contracts.definition("view", "tone")["enum"]
        if tone is not None and tone not in tones:
            raise ValueError(f"log tone must be {', '.join(tones)}")
        given = lines[0] if len(lines) == 1 and not isinstance(lines[0], str) else lines
        return self._op("append", lines=[_log_text(line) for line in given], tone=tone)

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
            rows=[
                _live_item(
                    row_id,
                    {
                        "cells": [_cell(c) for c in cells],
                        "tone": tone,
                        "parent": parent,
                    },
                )
            ],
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
            groups=[
                _live_item(
                    group_id,
                    {
                        "label": label,
                        "tone": tone,
                        "order": order,
                        "is_open": is_open,
                    },
                )
            ],
        )

    def select(self, *item_ids: str) -> _vis.View:
        """Set the selected rows of a selectable table. Give the ids of rows that exist.

        The other rows lose their selection. The selection is shared engine
        state: a surface can change it, and `View.state()` shows it.
        """
        return self._op("set", selected_ids=[str(item_id) for item_id in item_ids])

    def replace(self, rows: Iterable[Mapping[str, JSONValue]]) -> _vis.View:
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
        return self._op("replace", rows=[dict(row) for row in given])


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
            links=[
                _live_item(
                    link_id,
                    {
                        "label": str(label),
                        "target": str(target),
                        "target_kind": target_kind,
                        "tone": tone,
                    },
                )
            ],
        )


class _ReplyLocation(TypedDict, total=False):
    thread_id: object
    anchor: Mapping[str, JSONValue] | None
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
        previews: Iterable[Mapping[str, JSONValue]] | None = None,
    ) -> _vis.View:
        """Replace the patch, its revisions or its previews. Drafts of an older
        revision go stale."""
        return self._op(
            "set",
            patch=None if patch is None else str(patch),
            old_revision=old_revision,
            new_revision=new_revision,
            previews=None if previews is None else list(previews),
        )

    @property
    def threads(self) -> list[dict[str, Any]]:
        """The threads on the lines of this diff, as the surfaces paint them."""
        return list(self._view._node_state(self.node_id).get("threads") or [])

    def reply(self, body: str, **where: Unpack[_ReplyLocation]) -> dict[str, Any]:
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
    def messages(self) -> list[dict[str, Any]]:
        """The messages of this thread, oldest first."""
        return list(self._view._node_state(self.node_id).get("messages") or [])

    def reply(self, body: str, **where: Unpack[_ReplyLocation]) -> dict[str, Any]:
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
            background=background,
            fov=fov,
            is_wrapping=is_wrapping,
            tick_ms=tick_ms,
        )

    def put(self, object_id: str, **changes: JSONValue) -> _vis.View:
        """Add an object, or change the given keys of one: mesh, x, y, z, rx, ry,
        rz, scale, color, is_emissive. A new object needs `mesh`."""
        return self._op("append", objects=[_live_item(object_id, changes)])

    def mesh(
        self,
        mesh_id: str,
        vertices: Sequence[Sequence[float]],
        faces: Sequence[Sequence[int]],
    ) -> _vis.View:
        """Add or replace a custom mesh. See `vis.ui.scene.mesh`."""
        return self._op("append", meshes=[_ui_scene_mesh(mesh_id, vertices, faces)])

    @property
    def objects(self) -> dict[str, dict[str, Any]]:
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
        from blockether.vis import _contracts

        for key, value in (("flow", flow), ("pattern", pattern)):
            if value is not None:
                _contracts.validate("view", f"canvas_{key}", value)
        return self._op(
            "set",
            zoom=zoom,
            focus=None if focus is None else str(focus),
            flow=flow,
            pattern=pattern,
            is_locked=is_locked,
            is_selectable=is_selectable,
            label=label,
        )

    def put(self, *cards: Mapping[str, JSONInput]) -> _vis.View:
        """Add items, or replace each item that has the same ID.

        Build the items with `vis.ui.canvas.card`, `.shape`, `.note`, `.frame`,
        or `.text`.
        """
        return self._op("append", cards=list(cards))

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
    def threads(self) -> list[dict[str, Any]]:
        """The threads of the items on this canvas."""
        return list(self._view._node_state(self.node_id).get("threads") or [])

    def reply(
        self,
        body: str,
        *,
        thread_id: str | None = None,
        item_id: str | None = None,
        submission_id: str | None = None,
    ) -> dict[str, Any]:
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
            "thread", thread={"id": str(thread_id), "is_resolved": is_resolved}
        )

    def fit(self) -> _vis.View:
        """Show the whole board."""
        return self._op("set", zoom=0, focus="")

    def focus(self, card_id: object, zoom: float | None = None) -> _vis.View:
        """Put one card in the centre. Without `zoom`, the scale stays."""
        return self._op("set", focus=str(card_id), zoom=zoom)

    def select(self, *card_ids: object) -> _vis.View:
        """Mark cards as selected. The canvas must be selectable."""
        return self._op("set", selected_ids=[str(card_id) for card_id in card_ids])

    @property
    def cards(self) -> dict[str, dict[str, Any]]:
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
        return self._op("set", label=label)


class Section(Node):
    """A section or collapsible part of a view."""

    def set(
        self, *, label: str | None = None, description: str | None = None
    ) -> _vis.View:
        """Change the label or description."""
        return self._op("set", label=label, description=description)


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
        return self._op("set", is_open=is_open, label=label, description=description)


class Menu(Node):
    """A list of commands that opens from a trigger."""

    def set(self, *, label: str) -> _vis.View:
        """Change the label of the menu."""
        return self._op("set", label=label)


class Board(_KeyedNode):
    """Columns of issues that people drag from column to column.

    A person moves an issue: the host moves it and sends a `move` event. A person
    makes, changes or deletes an issue: the host sends an `edit` event, and the
    owner changes the board. `apply(event)` does that change.
    """

    def set(
        self,
        *,
        columns: Iterable[Mapping[str, JSONValue]] | None = None,
        people: Iterable[Mapping[str, JSONValue]] | None = None,
        epics: Iterable[Mapping[str, JSONValue]] | None = None,
        is_editable: bool | None = None,
        is_selectable: bool | None = None,
        label: str | None = None,
        group_by: str | None = None,
    ) -> _vis.View:
        """Change the columns, people, epics, rows or controls of the board."""
        return self._op(
            "set",
            columns=None if columns is None else list(columns),
            people=None if people is None else list(people),
            epics=None if epics is None else list(epics),
            is_editable=is_editable,
            is_selectable=is_selectable,
            label=label,
            group_by=group_by,
        )

    def put(self, *issues: Mapping[str, JSONValue]) -> _vis.View:
        """Add issues, or replace each issue that has the same ID.

        Build each issue with `vis.ui.board.issue`.
        """
        return self._op("append", issues=list(issues))

    def issue(
        self,
        issue_id: object,
        title: object,
        column: object,
        **spec: Unpack[BoardIssueFields],
    ) -> _vis.View:
        """Add or replace one issue. See `vis.ui.board.issue`."""
        return self.put(_ui_board_issue(issue_id, title, column, **spec))

    def replace(self, issues: Iterable[Mapping[str, JSONValue]]) -> _vis.View:
        """Make `issues` all the issues of the board, in their order, in one step."""
        if isinstance(issues, (str, dict)) or not hasattr(issues, "__iter__"):
            raise TypeError("replace takes a list of vis.ui.board.issue(...) values")
        return self._op("replace", issues=[dict(one) for one in issues])

    def select(self, *issue_ids: object) -> _vis.View:
        """Mark one issue as selected, or none. The board must be selectable."""
        return self._op("set", selected_ids=[str(one) for one in issue_ids])

    def move(self, issue_id: object, column: object, index: int) -> _vis.View | None:
        """Put issue `issue_id` at place `index` of `column`, 0 at the top, as a person does."""
        changed = _board_moved(self.issues, str(issue_id), str(column), int(index))
        return self.put(*changed) if changed else None

    def apply(self, event: ViewEvent, *, key_prefix: object = None) -> str | None:
        """Do the change of an `edit` event, and give the ID of the issue.

        A new issue goes to the bottom of its column. With `key_prefix`, it gets
        the next free key, for example `VIS-13`. A `move` event needs no change:
        the host moved the issue. Other events give None.
        """
        if event.type == "move":
            return event.item_id
        if event.type != "edit":
            return None
        held = self.issues
        issue: dict[str, Any]
        if event.is_removed:
            if event.item_id is None:
                raise ValueError("An edit event that removes an issue has no item_id.")
            self.remove(event.item_id)
            return event.item_id
        import uuid

        values = dict(event.values or {})
        now = int(time.time() * 1000)
        if event.item_id:
            issue = dict(held.get(event.item_id) or {"id": event.item_id})
        else:
            column = values.get("column")
            ranks = [
                one.get("rank", 0)
                for one in held.values()
                if one.get("column") == column
            ]
            issue = {
                "id": f"issue-{uuid.uuid4().hex[:12]}",
                "rank": max(ranks, default=-1) + 1,
            }
            if key_prefix:
                issue["key"] = _board_next_key(held.values(), str(key_prefix))
        for name, value in values.items():
            if value is None:
                issue.pop(name, None)
            else:
                issue[name] = value
        issue["updated_at"] = now
        self.put(issue)
        return issue["id"]

    @property
    def issues(self) -> dict[str, dict[str, Any]]:
        """The issues of this board as the host holds them, by ID."""
        held = self._view._node_state(self.node_id).get("issues") or []
        return {one["id"]: one for one in held}

    @property
    def columns(self) -> list[dict[str, Any]]:
        """The columns of this board, in their order."""
        return list(self._view._node_state(self.node_id).get("columns") or [])

    @property
    def selected_ids(self) -> list[str]:
        """The ID of the selected issue, in a list, or an empty list."""
        return list(self._view._node_state(self.node_id).get("selected_ids") or [])


def _board_moved(
    issues: Mapping[str, dict[str, Any]], issue_id: str, column: str, index: int
) -> list[dict[str, Any]]:
    """The issues that change when `issue_id` goes to place `index` of `column`, as
    the host moves it: each issue of that column gets its place as its rank."""
    if issue_id not in issues:
        raise ValueError(f"the board has no issue {issue_id!r}")
    others = sorted(
        (
            one
            for one in issues.values()
            if one.get("column") == column and one["id"] != issue_id
        ),
        key=lambda one: one.get("rank", 0),
    )
    at = min(max(index, 0), len(others))
    order = others[:at] + [dict(issues[issue_id], column=column)] + others[at:]
    ranked = [dict(one, rank=rank) for rank, one in enumerate(order)]
    return [one for one in ranked if one != issues[one["id"]]]


def _board_next_key(issues: Iterable[dict[str, Any]], prefix: str) -> str:
    """The next free key with `prefix`, for example `VIS-13` after `VIS-12`."""
    numbers = [
        int(one["key"][len(prefix) + 1 :])
        for one in issues
        if str(one.get("key", "")).startswith(prefix + "-")
        and one["key"][len(prefix) + 1 :].isdigit()
    ]
    return f"{prefix}-{max(numbers, default=0) + 1}"


_LIVE_NODES = {
    "paragraph": Text,
    "heading": Text,
    "code": Text,
    "divider": Node,
    "spinner": Spinner,
    "button": Button,
    "status": Status,
    "progress": Progress,
    "stat": Stat,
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
    "board": Board,
    "section": Section,
    "collapsible": Section,
    "dialog": Dialog,
    "menu": Menu,
}
# The typed handle of each node type that is not an input. Each input type of the
# view schema has an `Input` handle. A test compares this table with the schema.


def _input_types() -> set[str]:
    """The type of each input component. The view schema owns the list."""
    from blockether.vis import _contracts

    return _contracts.input_types()


class ViewOptions(TypedDict, total=False):
    """The options of `View.open`."""

    description: str | None
    source: str | None
    session_id: str | None
    channel_ids: Sequence[str] | None
    flush_ms: int | None
    shortcuts: Sequence[Mapping[str, object]] | None
    timeout_ms: int | None
    settings_name: str | None
    surfaces: Mapping[str, str | bool] | None
    icon: str | None
    scope: str | None
    is_persistent: bool | None
    agent_note: str | None
    header: Sequence[str] | None
