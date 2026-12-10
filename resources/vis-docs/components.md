# Components

Components are controls, text, and layouts you build with Python's `ui`. A [form](human-input.md)
returns values on submit. A [live view](live-views.md#collect-input-in-a-view) sends changes to `on_event`.

## How components work

Each component is a JSON object with an `id` and `type`.

```python
from blockether.vis import View, hitl, ui

field = ui.select("env", ["staging", "prod"], label="Target")
answer = hitl.ask("Deploy", field)

view = View.open("Deploy", ui.status("state", "Waiting", tone="idle"), field)
try:
    view.update(ui.status("state", "Deploying", tone="running"), field)
finally:
    view.close()
```

The engine applies the `component` schema in `contract/schema/view.json` and rejects unknown keys.
Clients style the same text, values, and state. Text and status accept [inline Markdown](live-views.md#layout-and-text).
Tones are `idle`, `running`, `ok`, `warn`, and `error`.

### Command icons

Set `icon` on buttons, menus, `plaintext` inputs, sections, collapsibles, or toggle options.
The label stays accessible when hidden. [App icons](live-views.md#apps) have their own list.

- `refresh`, `more`, `plus`, `search`, `filter`
- `list`, `grid`, `columns`, `rows`, `wrap`, `expand`, `collapse`
- `copy`, `edit`, `trash`, `sort`, `settings`

## Text

### Heading

`ui.heading(id, text, level=2)` shows a title at level 1–6. Forms accept `ui.heading(text)`.

### Paragraph

`ui.paragraph(id, text)` shows inline Markdown. Forms accept `ui.paragraph(text)`.

### Code

`ui.code(id, text, language="python")` shows literal code with whitespace intact.
Set the first line with `start_line`. List lines to highlight in `marks`.

```python
ui.code("source", text, language="python", start_line=80, marks=[82])
```

### Divider

`ui.divider(id)` separates nodes or [menu](#menu) commands.

## State

### Status

`ui.status(id, text, tone="running", detail=None)` shows a line. Change it with `view[id].set(text, tone=...)`.

### Spinner

`ui.spinner(id, text, variant="braille", is_active=True)` shows activity of unknown length.
Completed views stop animating. [Variants](live-views.md#add-spinners-and-buttons).

### Progress

`ui.progress(id, value=0.4)` shows a bar from 0 to 1. For a count, pass `done` and `total`.
Without a value, the bar shows progress of unknown length.

### Tally

`ui.tally(id, segments=[...])` shows one bar with colored segments and a count under each. Each needs `label`,
`count`, and `tone`. Pass `total` to show the uncounted part. Counts may sum to at most `total`.
Update with `view[id].set(segments, total=...)`.

```python
ui.tally("tests", segments=[{"label": "passed", "count": 41, "tone": "ok"},
                            {"label": "failed", "count": 1, "tone": "error"}], total=44)
```

### Compare

`ui.compare(id, rows=[...])` stacks 1–16 values with labels in one column. Rows need `label`
and `text`, with optional `tone` and `language`. Update with `view[id].set(rows)`.

```python
ui.compare("values", rows=[{"label": "expected", "text": ":ok", "tone": "ok"},
                           {"label": "actual", "text": ":error", "tone": "error"}])
```

### Steps

`ui.steps(id, steps=[...])` shows a checklist. Steps need `id`, `label`, `tone`, and optional
`detail`. Add or update with `view[id].set(step_id, label, tone="ok")`.

### Timeline

`ui.timeline(id, lanes=[...])` shows bars on one time axis. Each lane needs `id`, `label`, `tone`,
and `start`. Use epoch milliseconds. `detail` is optional. Omit `end` to extend the bar to the current time.
Update with `view[id].set(lane_id, label, start, end=None, tone="running")`.

### Log

`ui.output(id, label="Build log")` builds a `log` node. Append lines with `view[id].write(...)`.
[Log search](live-views.md#read-and-search-a-log) · [Line tones](live-views.md#add-severity-to-streaming-output)

## Data

### Table

`ui.table(id, columns=[...], rows=[...])` uses `ui.table.column`, `ui.table.row`, and `ui.table.group`.
Rows have IDs. With `is_selectable=True`, `selected_ids` holds the selection. Clients show `●` for
selected rows and `○` for other rows. `is_sortable=True` sorts by a header in the client.
`is_reorderable=True` lets a person move a row and sends `reorder` with `item_id` and `before_id`.

### Choose one value for each item

Table cells hold text only. To assign values, put one `ui.select` per item and the submit
button directly in one [section](#section), outside the table. Submit returns values by select
name. A nested [flex](#flex) changes the [submit scope](live-views.md#collect-input-in-a-view).

```python
ITEMS = [("item-1", "Item one"), ("item-2", "Item two"), ("item-3", "Item three"),
         ("item-4", "Item four"), ("item-5", "Item five"), ("item-6", "Item six")]

ui.section(
    "sort",
    *[ui.select(item_id, ["Work", "Personal"], label=label) for item_id, label in ITEMS],
    ui.button("save", "Save", action="submit", variant="primary"),
    ui.button("cancel", "Cancel"),
)
```

### Link

`ui.link(id, links=[...])` shows links with `id`, `label`, `target`, and `target_kind`
(`url`, `path`, or `attachment`).

### Card

`ui.card(id, title, text=None, tone=None, meta=None)` shows text and metadata below a title.
With `is_selectable=True`, read `view[id].clicks` or handle `activate` as for a button.

```python
ui.card("task-7", "T7 Fix the login timeout", text="In review", tone="warn",
         is_selectable=True)
```

Set `reveals="key"` on a selectable card or button. On activation the client shows that app from
the same owner, waiting if needed. Open it in your `activate` handler.

### Badge

`ui.badge(id, badges=[...])` shows up to 32 short labels like `3 open`. Each needs `id` and `label`.
Optional `tone` adds a mark before the label. Add or update with `view[id].set(badge_id, label, tone="ok")`.

```python
ui.badge("labels", badges=[{"id": "stable", "label": "Stable", "tone": "ok"},
                               {"id": "beta", "label": "Beta", "tone": "warn"}])
```

### Avatar

`ui.avatar(id, "Ada Lovelace", tone="ok")` shows the initials `AL` in a circle. `size` is `small`,
`medium` (the default) or `large`. Use `hint=` for the full name on hover.

### Skeleton

`ui.skeleton(id, lines=3)` shows 1 to 12 gray lines while content loads. `variant="block"` shows one
box. Replace the node with its content when the content is ready.

### List

`ui.listing(id, items=[...])` shows up to 200 items (wire type `list`). Items need `id` and `text`,
with optional `detail` and `tone`. Number them with `is_ordered=True` or `view[id].order(True)`.
Add or update with `view[id].set(item_id, text, detail=None, tone=None)`.

```python
ui.listing("todo", is_ordered=True,
               items=[{"id": "pin", "text": "Pin the release", "tone": "ok"},
                      {"id": "deploy", "text": "Deploy the playground"}])
```

### Chart

`ui.chart(id, series=[...], kind="bar", categories=[...])` draws a bar or line chart.

```python
ui.chart("load", categories=["Mon", "Tue", "Wed"],
             series=[{"id": "api", "label": "API", "values": [12, 18, 9]},
                     {"id": "web", "label": "Web", "values": [4, 7, 11]}])
```

| Setting | Rule |
|---|---|
| `kind` | `bar` (default) always shows zero. Negative bars extend left. The terminal uses block characters with a number at each bar's end. Use `line` for lines. |
| `series` | Up to 8, each with `id`, `label`, up to 64 `values`, and optional `tone`. Add or update with `view[id].set(series_id, label, values, tone=None)`. |
| `categories` | Labels values in order across series. Change categories or kind with `view[id].configure(kind="line")`. |

## Inputs

Inputs have `name`, `label`, and optional `description`, `placeholder`, `default`, `is_required`,
and `validate`. [Forms](human-input.md#fields) return values by `name`. Live inputs keep their `value`.

| Builder | Type | Value |
| --- | --- | --- |
| `ui.plaintext(name)` | `plaintext` | One line of text |
| `ui.multiline(name)` | `multiline` | Text with line breaks |
| `ui.password(name)` | `password` | A `vis-secret:` handle |
| `ui.otp(name)` | `otp` | A `vis-secret:` handle for a numeric code |
| `ui.select(name, options)` | `select` | One value, or a list with `is_multiple=True` |
| `ui.toggle(name, options)` | `toggle` | One value, or a list with `is_multiple=True` |
| `ui.checkbox(name)` | `checkbox` | `True` or `False` |
| `ui.slider(name, min=0, max=100, step=1)` | `range` | A number |
| `ui.datetime(name, mode="datetime")` | `datetime` | Text for a date, a time, or both |

### Plaintext

`ui.plaintext(name, label="Title")` takes `min_length` and `max_length`.

### Multiline

`ui.multiline(name, label="Details")` keeps line breaks.

### Password

`ui.password(name, label="Token")` masks input. Nonblank answers give opaque `vis-secret:` handles.
Live views keep the text out of display and storage. `change` gives only `is_set`.
Use [`secrets.reveal(handle)`](human-input.md#the-answer) on the trusted side.

### Otp

`ui.otp(name, label="Code")` shows one box per digit. Nonblank answers give `vis-secret:` handles.
[Length limits](human-input.md#fields).

### Select

`ui.select(name, options, label="Target")` takes strings or `ui.select.option(value, label)`.

| Selection | `value` and `default` |
|---|---|
| Single (default) | String or `None`. |
| `ui.select(name, options, is_multiple=True)` | Lists of any number of choices in `options` order. |

| Options | Display |
| --- | --- |
| Two to four short options | Companion shows one strip. |
| Six or more options | Both clients show the current option on one line. Press it to open the list. In the terminal, press **Space**. |
| Other sets | Both clients show the options as rows. |

The list opens on the current option and scrolls as needed. The terminal shows up to 8 rows.

`display="radio"` shows every option at once as radio rows, whatever the count.

| Keys | Action |
|---|---|
| Arrows, **Page Up**, **Page Down**, **Home**, **End**, letters | Move in the list. |
| **Enter** or **Space** | Choose and close without submitting. |
| **Escape** | Close without changing the value. |

### Checkbox

Tick a required checkbox to submit. For example, `ui.checkbox(name, label="I read the runbook")`.

### Range

`ui.slider(name, min=0, max=100, step=5)` shows a number on a track.

### Datetime

`ui.datetime(name, mode="date", min="2026-01-01", max="2026-12-31")` takes text without a time zone.
Use the same format for the value, `min`, `max`, and `default`.

| `mode` | Form | Example |
| --- | --- | --- |
| `date` | `YYYY-MM-DD` | `2026-03-14` |
| `time` | `HH:MM` | `09:30` |
| `datetime`, the default | `YYYY-MM-DDTHH:MM` | `2026-03-14T09:30` |

Vis rejects wrong formats and out-of-bounds values. Companion uses the device picker.
The terminal accepts typed text and shows a format hint.

### Toggle

`ui.toggle(name, options, is_multiple=False)` shows 2–8 joined buttons. With `is_multiple=True`,
it returns a list, like [Select](#select). Both accept `label`, `default`, `is_required`, and `validate`.

```python
ui.toggle("file-layout", [
    ui.toggle.option("list", "List", icon="list"),
    ui.toggle.option("grid", "Grid", icon="grid"),
], label="File layout", default="list")
```

`ui.toggle.option(value, label, icon=...)` shows a [command icon](#command-icons) instead of text.
For single choices, arrows move focus. **Space** and **Enter** select.

## Actions

### Button

`ui.button(id, label, action="activate")` adds a live view button. Only the extension runs press
handlers. Forms supply submit and cancel.

| Option | Effect |
| --- | --- |
| `action="activate"` | Default. Counts the press in `clicks` and sends `activate`. |
| `action="submit"` | Sends one `submit` event with validated inputs from the [submit scope](live-views.md#collect-input-in-a-view). |
| `is_disabled=True` | Refuses presses. Re-enable with `view[id].set(is_disabled=False)`. |
| `is_selected=True` | Marks the button as pressed or the current choice in a [menu](#menu). For joined choices, use [Toggle](#toggle). |
| `variant` | `secondary` by default. Use `variant="primary"` for the main action and `variant="destructive"` for deletion or discard. |
| `on=[...]` | Runs [client actions](live-views.md#client-state) first, such as `{"$sort": ["/order", "name"]}`. |
| `is_local=True` | Runs only `on` in the client. Your code gets no event. |

The terminal fills primary buttons. An unknown variant returns an error listing allowed values.

### Menu

`ui.menu(id, label, *items, icon=None)` opens 1–64 items in a live view body, app header,
or diff header. Enabled buttons send `activate` with their ID. Nested menus open submenus.
Dividers split commands. An `icon` hides the trigger label but keeps its accessible name.

```python
ui.menu("file-actions", "File actions",
    ui.button("rename", "Rename"),
    ui.menu("export", "Export", ui.button("csv", "CSV")),
    ui.divider("file-action-break"),
    ui.button("archive", "Archive", is_disabled=True),
)
```

## Layout

Layouts need at least one child and return no input value. IDs are required except for
flex, grid, and section in forms.

### Flex

`ui.flex(id, *children, direction="column")` stacks children. Use `direction="row"` for a row.

| Option | Values and effect |
| --- | --- |
| `gap` | Space between children. Accepts `none`, `xs`, `sm`, `md` (default), and `lg`. The terminal uses whole text cells. |
| `align` | Alignment across the layout direction. Accepts `start`, `center`, `end`, `stretch` (default), and `baseline`. |
| `justify` | Placement along a row. Accepts `start` (default), `center`, `end`, and `between`. `between` puts free space between children. |
| `is_growing=True` | Lets a child take free width in a flex row. Other parents ignore it. |
| `is_wrapping` | Defaults to `False`. Use `True` to wrap a row that won't fit. |

In terminal rows, `baseline` uses `start`. Wide rows with wrapping off show continuation marks
in the terminal and scroll sideways in Companion.

```python
ui.flex("filters",
    ui.plaintext("query", label="Search", is_growing=True),
    ui.button("find", "Find", variant="primary"),
    direction="row", is_wrapping=True, gap="sm", align="center",
)
```

### Grid

`ui.grid(id, *children, columns=None, min_width="md")` fits equal columns, down to one.
Set a column limit of 1–12 with `columns`. `gap` uses [Flex](#flex) values.

| `min_width` | Companion app | Terminal |
| --- | --- | --- |
| `xs` | `10rem` | 16 text cells |
| `sm` | `14rem` | 24 text cells |
| `md` | `18rem` | 32 text cells |
| `lg` | `24rem` | 40 text cells |

```python
ui.grid("services",
    ui.status("api", "API ready", tone="ok"),
    ui.status("worker", "Worker ready", tone="ok"),
    columns=2, min_width="sm", gap="sm",
)
```

### Section

`ui.section(id, *children, label=None, description=None, icon=None)` groups nodes under
a header with the supplied label, description, or icon.

```python
ui.section("build",
    ui.status("checks", "Checks passed", tone="ok"),
    label="Build", description="Results from the last run", icon="refresh",
)
```

### Collapsible

`ui.collapsible(id, label, *children, default_expanded=False)` folds part of a form or view.

```python
ui.collapsible("details", "Build details",
    ui.paragraph("workers", "Four workers completed the build."),
)
```

Use `default_expanded=True` to start open. Updates keep the reader's choice. Receipts start closed.
The trigger takes an optional `icon`. `description` stays under its label when closed.

### Dialog

`ui.dialog(id, title, *children, is_open=False)` overlays the view. `description` goes under the title.

```python
ui.dialog("create", "New issue",
    ui.plaintext("title", label="Title", is_required=True),
    ui.button("save", "Create", action="submit", variant="primary"),
    description="The issue starts in Backlog.",
)
```

Open with `view[id].set(is_open=True)`. On dismissal, the host sets `is_open=False` and sends
`activate` with the dialog ID.

`side="left"`, `"right"` or `"bottom"` makes the dialog a drawer from that edge. The default is
`center`. To open a dialog without your code, bind `is_open` to the
[client state](live-views.md#client-state).

### Tabs

`ui.tabs(id, *children, default=None, state=None)` shows one child at a time. Each child is a tab,
named by its `label`, else its ID. Switching tabs sends nothing to your code.

```python
ui.tabs("views",
    ui.section("summary", ui.paragraph("s", "All green"), label="Summary"),
    ui.section("logs", ui.output("log"), label="Logs"),
    default="summary")
```

### Each

`ui.each(id, items, key, *children)` repeats its children for each item of a list in the
[client state](live-views.md#client-state). See that section for IDs and limits.
`sort=` orders the copies by a state value. `is_reorderable=True` lets a person move them and
sends `reorder` to your code.

- [Extension API](extension-api.md#asking-the-human-and-showing-live-work)
