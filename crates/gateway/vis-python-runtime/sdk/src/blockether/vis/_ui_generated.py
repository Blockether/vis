"""SDK view builders for the Vis view contract."""

from __future__ import annotations

from collections.abc import Iterable, Mapping, Sequence
from types import EllipsisType
from typing import TYPE_CHECKING, Literal, Unpack

import blockether.vis as _vis
from blockether.vis import _ui_runtime as _ops
from blockether.vis._ui_types import (
    CanvasCardFields,
    CanvasItemOptions,
    CanvasValue,
    DatetimeOptions,
    FieldOptions,
    InputOptions,
    NodeInput,
    PlaintextOptions,
    SliderOptions,
    TextOptions,
    _CanvasAfter,
    _MediaInput,
)
from blockether.vis._wire import (
    BuiltNode,
    JSONInput,
    JSONValue,
    OpenObject,
    _LazyModule,
)

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
else:
    _types = _LazyModule("blockether.vis._types_generated")


def _ui_app(
    title: object,
    *nodes: NodeInput,
    description: object = None,
    key: object = None,
    shortcuts: Sequence[_types.ViewShortcut | BuiltNode] | None = None,
    header: Iterable[NodeInput] | None = None,
    icon: str | None = None,
    surfaces: _types.ViewAppSurfaces | None = None,
    settings_name: object = None,
    scope: str | None = None,
    is_persistent: bool | None = None,
    state: Mapping[str, JSONInput] | None = None,
    flush: float | None = None,
    **options: JSONValue,
) -> BuiltNode:
    """Build a declaration for a live app that stays in the session.

    An app accepts form nodes, diffs, and threads. The owner can reopen an app
    with the same `key`. Give up to 32 values from `vis.ui.app.shortcut` in
    `shortcuts`. Give up to 8 `header` nodes with IDs. The header shows them in
    order next to the back and close controls. It shows compact controls: buttons,
    menus, toggles, statuses, badges, `plaintext` inputs, and selects. Give a
    header input a placeholder. Use a patch to change a header node by ID.

    `icon` sets the app icon, such as `review`, `chart`, `music`, or `terminal`.
    `surfaces` sets where the app shows by default. For example, turn off `inline`
    and set `session` to `chat`. `inline` shows the app in the opening turn. The
    `session` setting controls where the session apps button shows the app:
    `sidebar`, `chat`, or `off`. People can change both settings. `settings_name`
    names the settings and defaults to `key`. Give apps with different keys the
    same `settings_name` to let them share the settings.

    A global app has no session. Set `scope` to `global` and give a `key`. People
    can open it from its icon in the Companion header or with `C-x b o` in the
    TUI. A program attaches the app; an extension opens its global app. By
    default, a global app comes back after a gateway restart. Set `is_persistent`
    to false to let it end at a restart.

    Pass this declaration to `View.open`. Give `shortcuts` as a list of
    `vis.ui.app.shortcut(...)` values. For `surfaces`, one example is `{"inline":
    False, "session": "chat"}`. For a global app, use `scope="global"`. An SDK
    program opens it with `View.attach(...)`. An extension opens it with
    `vis.GlobalApp.open`. Set `is_persistent=False` to let it end at a gateway
    restart. `flush` is how many seconds updates batch; the default is 0.1.
    """
    request = BuiltNode({str(k): v for k, v in options.items()})
    if flush is not None:
        request["flush"] = flush
    _vis.ui._seconds_options(request)
    request.update(
        {"placement": "attachment", "title": str(title), "nodes": list(nodes)}
    )
    _ops.prepend_header(request, header)
    if description is not None:
        request["description"] = str(description)
    if key is not None:
        request["key"] = str(key)
    if shortcuts is not None:
        request["shortcuts"] = _vis.ui._shortcut_list(shortcuts)
    if icon is not None:
        request["icon"] = icon
    if surfaces is not None:
        request["surfaces"] = _vis.ui._app_surfaces(surfaces)
    if settings_name is not None:
        request["settings_name"] = str(settings_name)
    if scope is not None:
        request["scope"] = scope
    if is_persistent is not None:
        request["is_persistent"] = is_persistent
    if state is not None:
        request["state"] = dict(state)
    return request


def _ui_shortcut(
    key: object,
    action: object = None,
    *,
    node_id: object = None,
    label: object = None,
) -> BuiltNode:
    """One app shortcut: `key` sends `action` to the owner, or presses `node_id`.

    `key` is one printable ASCII character from `!` to `~` (case-sensitive) or one
    named key, such as `Enter` or `ArrowUp`. Give exactly one of `action` (the id
    of a `shortcut` event) and `node_id` (a button or selectable card). `label` is
    the short legend text.
    """
    return BuiltNode(
        {
            k: value
            for k, value in (
                ("key", key),
                ("action", action),
                ("node_id", node_id),
                ("label", label),
            )
            if k == "key" or value is not None
        }
    )


def _ui_avatar(
    node_id: object,
    text: object,
    *,
    tone: str | None = None,
    size: str | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
) -> BuiltNode:
    """Show a person or agent as a round mark with initials. `text` is the full name."""
    return _vis.ui._live_node(
        "avatar",
        node_id,
        {
            "text": str(text),
            "tone": tone,
            "size": size,
            "when": when,
            "bind": bind,
            "hint": hint,
        },
    )


def _ui_badge(
    node_id: object,
    badges: Sequence[_types.ViewBadgeItem | Mapping[str, JSONValue]] | None = None,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Build a row of short labels. Each badge has an `id` and `label`, and can have
    a `tone`. Use badges to show the state or kind of an item, such as `Stable`,
    `Beta`, or `3 open`.

    For each badge, give a dict such as `{'id': 'beta', 'label': 'Beta'}`.
    """
    return _vis.ui._live_node(
        "badge",
        node_id,
        dict(
            spec,
            badges=badges,
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_button(
    node_id: object,
    label: object,
    *,
    is_disabled: bool = False,
    variant: str | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    on: Sequence[_types.ViewAction | Mapping[str, JSONInput]] | None = None,
    is_local: bool | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Build a button for an operator action. Accepted presses increment `clicks` in
    the view state.

    `variant` is `primary`, `secondary` (the default), or `destructive`. Give one
    primary action per form. No callback or code crosses the wire. Disabled
    buttons and completed receipts cannot be activated. `reveals` names an app key
    of the same owner. A press also shows that app.

    Read `clicks` in `view.state()`. Use `reveals="key"` to show another app.
    Set `is_local=True` to run `on` in the client without sending an event.
    """
    return _vis.ui._live_node(
        "button",
        node_id,
        dict(
            spec,
            label=str(label),
            is_disabled=is_disabled,
            variant=variant,
            when=when,
            bind=bind,
            hint=hint,
            on=None if on is None else list(on),
            is_local=is_local,
        ),
    )


def _ui_canvas(
    node_id: object,
    cards: Iterable[_types.ViewCanvasCard | Mapping[str, JSONInput]] | None = None,
    *,
    threads: Iterable[_types.ViewThread | Mapping[str, JSONValue]] | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """A board of items with arrows that a person can pan and zoom.

    Build items with `ui.canvas.card` or a builder for another item kind. An item
    usually goes one step after the last item that it comes from. `flow` sets the
    direction of the steps. With `auto`, a wide window puts the steps from left to
    right. A narrow window puts them from top to bottom. `pattern` sets the
    background. `zoom` sets the scale. At 1 the items are full size. At 0 the
    board fits the focus. `focus` names the item in the center. Other options are
    `is_locked`, `is_selectable`, `selected_ids`, and `label`. Pass opening
    threads with `threads`. Each has an ID, `item_id`, and messages.
    """
    return _vis.ui._live_node(
        "canvas",
        node_id,
        dict(
            spec,
            cards=[] if cards is None else _vis.ui._canvas_list(cards, "cards"),
            threads=None
            if threads is None
            else _vis.ui._canvas_list(threads, "threads"),
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_canvas_card(
    card_id: object,
    title: object,
    *,
    after: _CanvasAfter = None,
    **spec: Unpack[CanvasCardFields],
) -> CanvasValue:
    """Build an item with a title and optional text, style, and arrows.

    Pass an item ID or a `vis.ui.canvas.edge` value to `after`, or pass a list of
    them. Each arrow ends at this item. `column` sets the step and `row` sets the
    place in that step. `parent` names the frame that holds this item. `kind` sets
    the item kind. The default is `card`. Use `color`, `fill`, `border`, `size`,
    and `icon` to set the style. Build `picture` with `vis.ui.canvas.picture`. For
    `media`, give an object with `kind`, `url`, and `alt`.
    """
    fields = _ops.expand_edges(spec, after, "after", "edges", "from", "canvas_card")
    return _ops.canvas_item(card_id, fields, title)


def _ui_canvas_edge(source_id: object, **spec: JSONInput) -> CanvasValue:
    """Build an arrow from `source_id` to the item that holds it.

    Pass the arrow to the item's `after`. Set its appearance with `label`, `tone`,
    `color`, `route`, `line`, `start_mark`, and `end_mark`. Set `is_active` to
    true to animate the arrow. `animation` sets the type of movement.

    Use `is_active=True` to animate the arrow.
    """
    return _vis.ui._canvas_edge(source_id, spec)


def _ui_canvas_frame(
    item_id: object,
    title: object,
    **spec: Unpack[CanvasItemOptions],
) -> CanvasValue:
    """Build a frame. Its items use this ID as their `parent`."""
    return _vis.ui._ui_canvas_card(item_id, title, kind="frame", **spec)


def _ui_canvas_note(
    item_id: object,
    title: object,
    **spec: Unpack[CanvasItemOptions],
) -> CanvasValue:
    """Build a note. Set its content with `text`."""
    return _vis.ui._ui_canvas_card(item_id, title, kind="note", **spec)


def _ui_canvas_picture(
    data_or_path: _MediaInput,
    *,
    alt: str,
    media_type: str | None = None,
    fit: str | None = None,
) -> CanvasValue:
    """Build an item picture from bytes or a file path.

    `alt` says what the picture shows. The media type and size come from the
    picture. A given `media_type` must match. Setting `fit` to `contain` keeps the
    whole picture visible. The default, `cover`, fills the area and can cut the
    edges.

    Use `fit="contain"` to keep the whole picture visible.
    """
    fields = _ops.source_fields("picture", data_or_path, None, media_type)
    return _ops.canvas_value(
        "picture",
        {**fields, "alt": alt, "fit": fit},
        ["fit"],
    )


def _ui_canvas_shape(
    item_id: object,
    title: object,
    **spec: Unpack[CanvasItemOptions],
) -> CanvasValue:
    """Build a shape. `shape` sets the outline. The default is `rectangle`."""
    return _vis.ui._ui_canvas_card(item_id, title, kind="shape", **spec)


def _ui_canvas_text(
    item_id: object,
    title: object,
    **spec: Unpack[CanvasItemOptions],
) -> CanvasValue:
    """Build a text label. Add a second line with `text`."""
    return _vis.ui._ui_canvas_card(item_id, title, kind="text", **spec)


def _ui_card(
    node_id: str,
    title: str,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Build a titled card with optional `text`, `tone`, and one `meta` line. If
    `is_selectable` is true, the person can activate the card like a button. The
    live node tracks the number of activations in `clicks`. `reveals` names an app
    key of the same owner. Activation also shows that app.

    Use `is_selectable=True` to permit activation. Read `view[node_id].clicks` to
    count activations. Use `reveals="key"` to show another app.
    """
    return _vis.ui._live_node(
        "card",
        node_id,
        dict(
            spec,
            title=str(title),
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_chart(
    node_id: object,
    series: Sequence[_types.ViewChartSeries | Mapping[str, JSONValue]] | None = None,
    *,
    kind: str | None = None,
    categories: Iterable[str] | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Show numbers as bars or lines. `kind` is `bar` (the default) or `line`. Each
    series has an `id`, a `label`, and `values`, with an optional `tone`. `values`
    contains the numbers to show. `categories` names the values of every series in
    order, such as the days of a week. A terminal shows the same numbers with
    block characters.

    For each series, give a dict such as `{'id': 'sales', 'label': 'Sales',
    'values': [1, 2]}`.
    """
    return _vis.ui._live_node(
        "chart",
        node_id,
        dict(
            spec,
            series=series,
            kind=kind,
            categories=None if categories is None else list(categories),
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_checkbox(
    name: str,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: Unpack[InputOptions],
) -> BuiltNode:
    """Return a checkbox field. The answer is true or false.

    In Vis, if `is_required` is true, the box must be ticked.

    The answer is a `bool`. Use `is_required=True` to require a tick in Vis.
    """
    return _vis.ui._node(
        "checkbox", name, {**spec, **_vis.ui._node_options(when, bind, hint)}
    )


def _ui_code(
    node_id: object,
    text: object,
    *,
    language: str | None = None,
    start_line: int | None = None,
    marks: Sequence[int] | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Literal code. Whitespace is kept, and content is never executed.

    `start_line` numbers each line from that line number. `marks` holds the line
    numbers to mark, such as the line where a check failed.
    """
    return _vis.ui._live_node(
        "code",
        node_id,
        dict(
            spec,
            text=str(text),
            language=language,
            start_line=start_line,
            marks=None if marks is None else list(marks),
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_collapsible(
    node_id: object,
    label: object,
    *children: NodeInput,
    default_expanded: bool = False,
    description: str | None = None,
    icon: str | None = None,
    is_growing: bool | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
) -> BuiltNode:
    """A part of the view that a person opens and closes with its label.

    Local choices stay through updates. Receipts start closed.
    """
    return _vis.ui._container(
        "collapsible",
        children,
        {
            "label": str(label),
            "default_expanded": default_expanded,
            "description": description,
            "icon": icon,
            "is_growing": is_growing,
            "when": when,
            "bind": bind,
            "hint": hint,
        },
        id=node_id,
    )


def _ui_compare(
    node_id: object,
    rows: Sequence[_types.ViewCompareRow | Mapping[str, JSONValue]] | None = None,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Return labelled values one under the other, such as expected and actual
    values.

    Give each row a `label` and a `text`, and optionally a `tone` and a
    `language`.
    """
    return _vis.ui._live_node(
        "compare",
        node_id,
        dict(
            spec,
            rows=rows,
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_datetime(
    name: str,
    mode: Literal["date", "time", "datetime"] | None = None,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: Unpack[DatetimeOptions],
) -> BuiltNode:
    """Return a date, time or date-and-time field. The answer is text or null.

    The text has no time zone. Its form is `YYYY-MM-DD` for `mode` `date`, `HH:MM`
    for `time` and `YYYY-MM-DDTHH:MM` for `datetime`, the default. `min`, `max`
    and `default` use the same form.

    If there is no answer, Python gives `None`.
    """
    fields: OpenObject = {**spec, **_vis.ui._node_options(when, bind, hint)}
    if mode is not None:
        fields["mode"] = mode
    return _vis.ui._node("datetime", name, fields)


def _ui_dialog(
    node_id: object,
    title: object,
    *children: NodeInput,
    is_open: bool = False,
    description: str | None = None,
    is_growing: bool | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    side: Literal["center", "left", "right", "bottom"] | None = None,
) -> BuiltNode:
    """Build a dialog with a `title`. While the dialog is open, it shows its children
    over the view. Change `is_open` to open or close it. When a person closes it,
    the host sets `is_open` to false and sends an `activate` event for the node
    ID. A submit button collects the inputs of the dialog.

    Open or close it with `view[node_id].set(is_open=...)`.
    """
    return _vis.ui._container(
        "dialog",
        children,
        {
            "label": str(title),
            "is_open": is_open,
            "description": description,
            "is_growing": is_growing,
            "when": when,
            "bind": bind,
            "hint": hint,
            "side": side,
        },
        id=node_id,
    )


def _ui_diff(
    node_id: object,
    patch: object,
    *,
    old_revision: str | None = None,
    new_revision: str | None = None,
    children: Iterable[NodeInput] | None = None,
    previews: Iterable[_types.ViewDiffPreview | Mapping[str, JSONValue]] | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """A unified diff that people review line by line in an app.

    People comment on a line and send their comments. The owner answers in the
    same thread. `old_revision` and `new_revision` name the compared versions.
    `children` is the toolbar of the diff. Give it buttons for actions, menus for
    commands and toggles for choices. `previews` holds a `vis.ui.diff.preview` for
    each changed picture, sound or video. A surface shows each one under the
    header of its file.
    """
    return _vis.ui._live_node(
        "diff",
        node_id,
        dict(
            spec,
            patch=str(patch),
            old_revision=old_revision,
            new_revision=new_revision,
            children=None if children is None else list(children),
            previews=None if previews is None else list(previews),
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_diff_preview(path: object, node: NodeInput) -> BuiltNode:
    """Build a picture, sound, or video preview for the changed file at `path`. Build
    `node` with `vis.ui.image` or `vis.ui.media`. Use `before` to include the old
    version.
    """
    return BuiltNode(path=str(path), node=node)


def _ui_divider(
    node_id: object,
    *,
    is_growing: bool | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
) -> BuiltNode:
    """A horizontal rule. In a menu, it separates commands."""
    return _vis.ui._live_node(
        "divider",
        node_id,
        {"is_growing": is_growing, "when": when, "bind": bind, "hint": hint},
    )


def _ui_each(
    node_id: object,
    items: JSONInput,
    key: str,
    *children: NodeInput,
    empty: str | None = None,
    sort: _types.ViewEachSort | None = None,
    is_reorderable: bool | None = None,
    is_growing: bool | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
) -> BuiltNode:
    """Repeat the children for each item of an expression's list. `key` is a path
    into each item, like `/id`, that names the item. In the children, `$item`
    reads the item and `$index` its place. `empty` shows when the list is empty.
    `sort` names a state path and item keys for local sorting with `$sort`.
    With literal `items`, set `is_reorderable=True` to receive reorder events.
    """
    return _vis.ui._container(
        "each",
        children,
        {
            "items": items,
            "key": key,
            "empty": empty,
            "sort": sort,
            "is_reorderable": is_reorderable,
            "is_growing": is_growing,
            "when": when,
            "bind": bind,
            "hint": hint,
        },
        id=node_id,
    )


def _ui_flex(
    *children: str | NodeInput,
    id: str | None = None,
    direction: Literal["row", "column"] = "column",
    is_wrapping: bool | None = None,
    gap: _types.ViewGap | None = None,
    align: str | None = None,
    justify: str | None = None,
    is_growing: bool | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
) -> BuiltNode:
    """Lay out children in a row or a column. A leading string names this layout.

    `align` sets the cross axis. In a row, `justify` sets the main axis, and
    `is_wrapping` starts a new line when the children do not fit. If `is_growing`
    is true on a child, that child takes free space along the main axis.

    Use `is_growing=True` on a child to let it take free space.
    """
    return _vis.ui._container(
        "flex",
        children,
        {
            "direction": direction,
            "is_wrapping": is_wrapping,
            "gap": gap,
            "align": align,
            "justify": justify,
            "is_growing": is_growing,
            "when": when,
            "bind": bind,
            "hint": hint,
        },
        id=id,
    )


def _ui_grid(
    *children: str | NodeInput,
    id: str | None = None,
    columns: int | None = None,
    min_width: _types.ViewSize | None = None,
    gap: _types.ViewGap | None = None,
    is_growing: bool | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
) -> BuiltNode:
    """Lay out children in equal columns. A leading string names this layout.

    `columns` caps the number of columns, and `min_width` sets the smallest width
    of each column. A narrow surface shows fewer columns.
    """
    return _vis.ui._container(
        "grid",
        children,
        {
            "columns": columns,
            "min_width": min_width,
            "gap": gap,
            "is_growing": is_growing,
            "when": when,
            "bind": bind,
            "hint": hint,
        },
        id=id,
    )


def _ui_heading(
    text: str,
    live_text: str | None = None,
    *,
    is_growing: bool | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Build a heading for a form or a live view. A live heading has an `id` and
    `text`. The heading `level` ranges from 1 to 6.

    For a live heading, use `heading(id, text, level=2)`.
    """
    growth = _vis.ui._node_options(when, bind, hint)
    if is_growing is not None:
        growth["is_growing"] = is_growing
    if live_text is not None:
        return _vis.ui._live_node(
            "heading",
            text,
            dict(spec, **growth, text=str(live_text)),
        )
    if spec:
        raise TypeError("live heading options require both id and text")
    return BuiltNode({"type": "heading", "text": str(text), **growth})


def _ui_image(
    node_id: object,
    data_or_path: _MediaInput,
    *,
    alt: str,
    label: str | None = None,
    before: _MediaInput | _types.ViewPicture | Mapping[str, JSONValue] | None = None,
    media_type: str | None = None,
    is_growing: bool | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
) -> BuiltNode:
    """Build a picture in an app from bytes or a file path. `alt` says what it shows
    for a person who cannot see it. Set `before` to bytes, a file path, or a
    declaration from `vis.ui.picture` to compare the old picture with the new one.
    The media type comes from the magic bytes. The width and height come from the
    header. Vis refuses pictures larger than the contract permits.

    Give the result of `vis.ui.picture(...)` as `before`. An oversized picture
    raises `ValueError`.
    """
    fields = _ops.source_fields("picture", data_or_path, None, media_type)
    _ops.add_comparison(fields, "picture", "before", before)
    return _vis.ui._live_node(
        "image",
        node_id,
        {
            **fields,
            "alt": alt,
            "label": label,
            "is_growing": is_growing,
            "when": when,
            "bind": bind,
            "hint": hint,
        },
    )


def _ui_link(
    node_id: object,
    links: Sequence[_types.ViewLink | Mapping[str, JSONValue]] | None = None,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Return a link node. Each link has an `id`, a `label` and a `target`.

    Use `target_kind` to mark a path or an attachment.
    """
    return _vis.ui._live_node(
        "link",
        node_id,
        dict(
            spec,
            links=links,
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_listing(
    node_id: object,
    items: Sequence[_types.ViewListItem | Mapping[str, JSONValue]] | None = None,
    *,
    is_ordered: bool = False,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Build a list. Each item has an `id` and `text`, and can have a `detail` and
    `tone`. If `is_ordered` is true, the list shows item numbers. The wire type is
    `list`.

    For each item, give a dict such as `{'id': 'first', 'text': 'First item'}`.
    Use `is_ordered=True` to number the items. The builder is `listing` so it does
    not hide the built-in `list`.
    """
    return _vis.ui._live_node(
        "list",
        node_id,
        dict(
            spec,
            items=items,
            is_ordered=is_ordered,
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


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
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
) -> BuiltNode:
    """A sound or a video in an app, from bytes, a file path or a web address.

    `alt` says what it holds, for a person who cannot play it. The media type of
    bytes comes from their magic bytes. `kind` is "audio" or "video"; bytes that
    more than one kind can hold, such as MP4, and a web address need it. With
    `before` (bytes, a path or a web address), the surface also plays the old
    version. Media larger than the contract allows is refused.

    Oversized media raises `ValueError`.
    """
    fields = _ops.source_fields("media", source, kind, media_type)
    _ops.add_comparison(fields, "media", "before", before, "kind")
    return _vis.ui._live_node(
        "media",
        node_id,
        {
            **fields,
            "alt": alt,
            "label": label,
            "is_growing": is_growing,
            "when": when,
            "bind": bind,
            "hint": hint,
        },
    )


def _ui_menu(
    node_id: object,
    label: object,
    *items: NodeInput,
    icon: str | None = None,
    is_growing: bool | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
) -> BuiltNode:
    """Open a list of buttons, submenus and dividers.

    A button sends its own `activate` event. `is_selected` marks a current choice.
    With an icon, the label is only the accessible name.
    """
    return _vis.ui._container(
        "menu",
        items,
        {
            "label": str(label),
            "icon": icon,
            "is_growing": is_growing,
            "when": when,
            "bind": bind,
            "hint": hint,
        },
        id=node_id,
    )


def _ui_multiline(
    name: str,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: Unpack[TextOptions],
) -> BuiltNode:
    """Return a multiline text field. A text answer keeps its newlines.

    An optional field without a value can give null.

    An optional field without a value can give `None`.
    """
    return _vis.ui._node(
        "multiline", name, {**spec, **_vis.ui._node_options(when, bind, hint)}
    )


def _ui_otp(
    name: str,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: Unpack[TextOptions],
) -> BuiltNode:
    """Build a one-time code field. In Vis, a nonblank answer is a `vis-secret:`
    handle.

    `min_length` and `max_length` set the permitted number of digits: 6 by
    default, 12 at most. The code has only digits; Vis removes spaces and hyphens
    from the input. An optional code can give null.

    An optional code can give `None`.
    """
    return _vis.ui._node(
        "otp", name, {**spec, **_vis.ui._node_options(when, bind, hint)}
    )


def _ui_output(
    node_id: object,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Build durable output that can open and close independently. It starts closed
    by default. Set `default_expanded` to true to open the active log at first.
    Updates keep the local choice. A completed receipt starts closed. Hiding the
    log does not clear its lines. `window_lines` limits only the active window,
    not the durable record.

    Set `tone` (for example `warn`) to style complete lines. Lines with no tone
    stay plain. Initial `line_tones` match `lines` one for one. Redact text before
    you write it. Vis shows ANSI controls as text and does not execute them.

    Use `default_expanded=True` to open an active log at first. Use `write(...,
    tone="warn")` to style complete lines with a `LogTone`.
    """
    return _vis.ui._live_node(
        "log",
        node_id,
        dict(
            spec,
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_paragraph(
    text: str,
    live_text: str | None = None,
    *,
    is_growing: bool | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Build Markdown prose for a form or a live view. A live paragraph has an `id`
    and `text` and supports inline Markdown.

    For a live paragraph, use `paragraph(id, text)`.
    """
    growth = _vis.ui._node_options(when, bind, hint)
    if is_growing is not None:
        growth["is_growing"] = is_growing
    if live_text is not None:
        return _vis.ui._live_node(
            "paragraph", text, dict(spec, **growth, text=str(live_text))
        )
    if spec:
        raise TypeError("live paragraph options require both id and text")
    return BuiltNode({"type": "paragraph", "text": str(text), **growth})


def _ui_password(
    name: str,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: Unpack[TextOptions],
) -> BuiltNode:
    """Return a masked password field. A nonblank answer is a `vis-secret:` handle.

    `reveal` the handle on the trusted side, and never log it. An optional field
    without a value can give null.

    An optional field without a value can give `None`.
    """
    return _vis.ui._node(
        "password", name, {**spec, **_vis.ui._node_options(when, bind, hint)}
    )


def _ui_picture(
    data_or_path: _MediaInput,
    *,
    media_type: str | None = None,
) -> BuiltNode:
    """Build a picture declaration from bytes or a file path for `before` in
    `vis.ui.image`. The media type comes from the magic bytes. A given
    `media_type` must match. Width and height come from the header. Vis and this
    builder refuse pictures that exceed the byte or pixel limit, have a different
    type, or do not give their size in the header.

    Use this builder with `vis.ui.image(..., before=...)`. If this builder refuses
    the input for any of the reasons above, it raises `ValueError`.
    """
    return BuiltNode(_ops.source_fields("picture", data_or_path, None, media_type))


def _ui_picture_type(
    data: bytes | bytearray | memoryview | Sequence[int],
) -> str | None:
    """Read the media type of picture bytes from the magic bytes of the contract. The
    result is null if no type matches.

    The result is `None` if no type matches.
    """
    return _ops.probe_media("picture", data)


def _ui_plaintext(
    name: str,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: Unpack[PlaintextOptions],
) -> BuiltNode:
    """Return a single-line text field. The answer is text or null.

    The answer is a `str` or `None`.
    """
    return _vis.ui._node(
        "plaintext", name, {**spec, **_vis.ui._node_options(when, bind, hint)}
    )


def _ui_progress(
    node_id: object,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Build a progress bar. Give `value` from 0 to 1, or `done` and `total`.

    Without them, the bar is indeterminate.
    """
    return _vis.ui._live_node(
        "progress",
        node_id,
        dict(
            spec,
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_scene(
    node_id: object,
    width: float,
    height: float,
    *,
    objects: Iterable[_types.ViewSceneObject | Mapping[str, JSONValue]] | None = None,
    meshes: Iterable[_types.ViewSceneMesh | Mapping[str, JSONValue]] | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """A 3D world in an app. Send shapes, places and colours, never code.

    Axes: x right, y up, z toward the viewer. The camera fits the rectangle from
    the origin to the `width` and `height` at Z = 0. `fov` is the vertical field
    of view in degrees; 0 draws orthographic. Surfaces ease objects between ticks
    of `tick_ms`. With `is_wrapping`, an object that crosses an edge eases across
    it. Build items with `vis.ui.scene.object` and `vis.ui.scene.mesh`. Options:
    `background`, `fov`, `is_wrapping`, `tick_ms`, `label`.
    """
    return _vis.ui._live_node(
        "scene",
        node_id,
        dict(
            spec,
            width=width,
            height=height,
            objects=list(objects or []),
            meshes=list(meshes or []),
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_scene_mesh(
    mesh_id: object,
    vertices: Iterable[Sequence[float]],
    faces: Iterable[Sequence[int]],
) -> BuiltNode:
    """Build a custom scene mesh. Each vertex has three coordinates in X, Y, Z order.
    Each face is a triangle of three vertex indices. List the vertices of each
    face counterclockwise, seen from outside.
    """
    return BuiltNode(
        {
            "id": str(mesh_id),
            "vertices": [[float(x), float(y), float(z)] for x, y, z in vertices],
            "faces": [[int(a), int(b), int(c)] for a, b, c in faces],
        }
    )


def _ui_scene_object(
    object_id: object,
    mesh: object,
    **spec: JSONInput,
) -> BuiltNode:
    """Place and color an object that uses a named built-in or custom mesh. Use `x`,
    `y`, `z`, `rx`, `ry`, `rz`, `scale`, `color`, and `is_emissive`. Rotations are
    in degrees and apply in X, Y, Z order. Give a `color` in `#rrggbb` form. An
    emissive object lights itself instead of using the scene light. Built-in
    meshes include box, tetrahedron, octahedron, icosahedron, sphere, and cone
    (apex at positive Y).
    """
    return _vis.ui._live_item(object_id, dict(spec, mesh=str(mesh)))


def _ui_section(
    *children: str | NodeInput,
    id: str | None = None,
    label: str | None = None,
    description: str | None = None,
    icon: str | None = None,
    is_growing: bool | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
) -> BuiltNode:
    """Frame children with an optional label, description and icon.

    A leading string names this section.
    """
    return _vis.ui._container(
        "section",
        children,
        {
            "label": str(label),
            "description": description,
            "icon": icon,
            "is_growing": is_growing,
            "when": when,
            "bind": bind,
            "hint": hint,
        },
        id=id,
    )


def _ui_select(
    name: str,
    options: Iterable[str | Mapping[str, str]],
    *,
    is_multiple: bool = False,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    display: Literal["menu", "radio"] | None = None,
    **spec: Unpack[InputOptions],
) -> BuiltNode:
    """Build a select field for one or more option values. The answer is one option
    value or null. If `is_multiple` is true, the answer is a list in option order.

    The answer is one option value or `None`. Use `is_multiple=True` for a list of
    values in option order.
    """
    fields: OpenObject = {**spec, "options": list(options)}
    if is_multiple is not False:
        fields["is_multiple"] = is_multiple
    fields.update(_vis.ui._node_options(when, bind, hint, display))
    return _vis.ui._node("select", name, fields)


def _ui_option(value: str, label: str | None = None) -> BuiltNode:
    """Return one option of a select: the `value` of the answer and the `label` that
    shows.

    Without a label, the value shows.
    """
    option = BuiltNode(value=value)
    if label is not None:
        option["label"] = label
    return option


def _ui_skeleton(
    node_id: object,
    *,
    lines: int = 3,
    variant: Literal["text", "block"] = "text",
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
) -> BuiltNode:
    """Show a placeholder while content loads: `lines` gray text lines (3 by
    default), or one `block`.
    """
    return _vis.ui._live_node(
        "skeleton",
        node_id,
        {"lines": lines, "variant": variant, "when": when, "bind": bind, "hint": hint},
    )


def _ui_slider(
    name: str,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: Unpack[SliderOptions],
) -> BuiltNode:
    """Build a slider field with a numeric answer. Set `min`, `max`, and `step` to
    change the defaults of 0, 100, and 1. The wire type is `range`. Outside Vis
    the answer can be null.

    Outside Vis, the answer can be `None`.
    """
    return _vis.ui._node(
        "range", name, {**spec, **_vis.ui._node_options(when, bind, hint)}
    )


def _ui_spinner(
    node_id: object,
    text: object = "Working",
    *,
    variant: str = "braille",
    is_active: bool = True,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """A braille, dots, line or pulse indicator. Receipts never animate."""
    return _vis.ui._live_node(
        "spinner",
        node_id,
        dict(
            spec,
            text=str(text),
            variant=variant,
            is_active=is_active,
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_status(
    node_id: object,
    text: str | None = None,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Return a status node: one line that tells what happens now.

    Options: `text`, `tone`, `detail` and `label`.
    """
    return _vis.ui._live_node(
        "status",
        node_id,
        dict(
            spec,
            text=text,
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_steps(
    node_id: object,
    steps: Sequence[_types.ViewStep | Mapping[str, JSONValue]] | None = None,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Return a node that shows steps and their status. Give each step an `id` and a
    `label`.

    The default tone is "idle".
    """
    return _vis.ui._live_node(
        "steps",
        node_id,
        dict(
            spec,
            steps=steps,
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_table(
    node_id: object,
    columns: Sequence[_types.ViewTableColumn | dict[str, JSONValue]] | None = None,
    *,
    is_sortable: bool | None = None,
    is_reorderable: bool | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Build a table. Rows have IDs and cells follow the column order. `order` is
    `insertion` (the default), `newest-first`, or an object such as `{"by":
    "column_id", "dir": "desc"}`. Set `is_selectable` to true to let a person
    select rows. `selected_ids` is shared state. `groups` declares the groups for
    rows. See `vis.ui.table.group`.

    Set `order` to `{'by': column_id, 'dir': 'desc'}` to sort by a column in
    descending order. Use `is_selectable=True` to permit selection.
    Set `is_sortable=True` to allow a local sort by column. Set
    `is_reorderable=True` to receive reorder events; the owner moves the row.
    """
    _vis.ui._check_table_columns(node_id, columns)
    return _vis.ui._live_node(
        "table",
        node_id,
        dict(
            spec,
            columns=columns,
            is_sortable=is_sortable,
            is_reorderable=is_reorderable,
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_table_column(
    column_id: object,
    label: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Return a table column. Give a nonblank `label` to use it in a table. Alignment
    is optional.
    """
    return _vis.ui._live_item(column_id, dict(spec, label=label))


def _ui_table_group(
    group_id: object,
    label: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Return a table group. Set the `parent` of a row to the group id to put the row
    in it.

    `label` shows instead of the id, and `tone`, `order` and `is_open` are
    optional. Rows stay in the group when its label changes, because they use the
    group id.
    """
    return _vis.ui._live_item(group_id, dict(spec, label=label))


def _ui_table_row(
    row_id: object,
    cells: Iterable[object],
    **spec: JSONInput,
) -> BuiltNode:
    """Return one row of a table: the id that later updates use, and its cells."""
    return _vis.ui._live_item(
        row_id,
        dict(
            spec,
            cells=[_vis.ui._cell(cell) for cell in cells],
        ),
    )


def _ui_tabs(
    node_id: object,
    *children: NodeInput,
    state: str | None = None,
    default: str | None = None,
    is_growing: bool | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
) -> BuiltNode:
    """Show one child at a time, with a tab for each child. The tab text is the
    child's label, else its id. `default` names the first open child. `state`
    stores the open child's id at a path of the view state.
    """
    return _vis.ui._container(
        "tabs",
        children,
        {
            "state": state,
            "default": default,
            "is_growing": is_growing,
            "when": when,
            "bind": bind,
            "hint": hint,
        },
        id=node_id,
    )


def _ui_tally(
    node_id: object,
    segments: Sequence[_types.ViewTallySegment | Mapping[str, JSONValue]] | None = None,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Return counts as one bar of coloured shares, with each count under it.

    Give each segment a `label`, a `count` and a `tone`, for example `{"label":
    "passed", "count": 41, "tone": "ok"}`. Options: `total`, the count of all
    items, while the work runs, and `label`.
    """
    return _vis.ui._live_node(
        "tally",
        node_id,
        dict(
            spec,
            segments=segments,
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_thread(
    node_id: object,
    *,
    messages: Iterable[_types.ViewMessage | Mapping[str, JSONValue]] | None = None,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """One conversation in an app: people write and send, the owner replies."""
    return _vis.ui._live_node(
        "thread",
        node_id,
        dict(
            spec,
            messages=list(messages or []),
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_timeline(
    node_id: object,
    lanes: Sequence[_types.ViewLane | Mapping[str, JSONValue]] | None = None,
    *,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: JSONInput,
) -> BuiltNode:
    """Show parallel work as bars on one time scale, like a Gantt chart. Each lane
    has an `id`, `label`, `tone`, and `start`. `detail` and `end` are optional.
    Times are integer epoch milliseconds. A lane without `end` still runs, and
    surfaces draw it up to the current time. Lane IDs are unique. A lane must not
    end before it starts.

    For each lane, give a dict such as `{'id': 'a', 'label': 'Task A', 'tone':
    'ok', 'start': ms}`, where `ms` is the start time.
    """
    return _vis.ui._live_node(
        "timeline",
        node_id,
        dict(
            spec,
            lanes=None if lanes is None else list(lanes),
            when=when,
            bind=bind,
            hint=hint,
        ),
    )


def _ui_toggle(
    name: str,
    options: Iterable[str | Mapping[str, str]],
    *,
    is_multiple: bool = False,
    when: JSONInput | EllipsisType = ...,
    bind: Mapping[str, JSONInput] | None = None,
    hint: str | None = None,
    **spec: Unpack[FieldOptions],
) -> BuiltNode:
    """Choose one option, or a list of options when `is_multiple` is true."""
    fields: OpenObject = {**spec, "options": _vis.ui._toggle_options(options)}
    fields["is_multiple"] = is_multiple
    fields.update(_vis.ui._node_options(when, bind, hint))
    return _vis.ui._node("toggle", name, fields)


def _toggle_option(
    value: str,
    label: str | None = None,
    *,
    icon: str | None = None,
) -> BuiltNode:
    """An option with a value and label. An icon replaces the visible label."""
    option = BuiltNode(value=value, label=value if label is None else label)
    if icon is not None:
        option["icon"] = icon
    return option
