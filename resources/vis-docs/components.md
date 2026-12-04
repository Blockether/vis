# Components

Components are the controls, text, and layouts that Vis uses in forms and live views. Build them in
Python with `ui`. A form returns values on submit. A live view sends changes to `on_event`.

## When to use

- **You build a form and need the right input for a value.** Find it in [Inputs](#inputs).
- **You show work in a live view and want progress, counters, or a log.** Read [State](#state).
- **You show test results, or an expected and an actual value.** Read [Tally](#tally),
  [Compare](#compare), and [Code](#code).
- **You want rows, links, or cards that a person can select.** Read [Data](#data).
- **You want short labels, a list of points, or numbers as a chart.** Read [Badge](#badge),
  [List](#list), and [Chart](#chart).
- **You need a date or a time from a person.** Read [Datetime](#datetime).
- **You want controls side by side, a folding section, or a small form inside a view.** Read
  [Layout](#layout) and [Button](#button).

To ask a question and wait for the answer, read [Forms and user input](human-input.md). To keep a
view open while work runs, read [Live views](live-views.md).

## How components work

A component is a JSON object with an `id` and `type`:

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

The engine checks each object against the `component` schema in
`packages/vis-contract/resources/vis-contract/schema/view.json` and refuses unknown keys. Clients
draw the same text, values, and state in their own style. See how to [handle input events](live-views.md#collect-input-in-a-view).

Text and status fields accept [inline Markdown](live-views.md#layout-and-text). A `tone` is one of
`idle`, `running`, `ok`, `warn`, and `error`.

### Command icons

Buttons, menus, `plaintext` inputs, sections, collapsible sections, and toggle options accept
these names in `icon`. If an icon replaces the visible label, the label remains the accessible
name. [App icons](live-views.md#apps) use a different list.

- `refresh`, `more`, `plus`, `search`, `filter`.
- `list`, `grid`, `columns`, `rows`, `wrap`, `expand`, `collapse`.
- `copy`, `edit`, `trash`, `sort`, `settings`.

## Text

### Heading

`ui.heading(id, text, level=2)` shows a title at `level` 1 to 6. Forms also accept `ui.heading(text)`.

### Paragraph

`ui.paragraph(id, text)` shows inline Markdown. Forms also accept `ui.paragraph(text)`.

### Code

`ui.code(id, text, language="python")` preserves whitespace and does not run the code. Give
`start_line` to set the first line number. Pass a list of line numbers in `marks` to highlight those
lines. Each mark must name a line in the code.

```python
ui.code("source", text, language="clojure", start_line=80, marks=[82])
```

### Divider

`ui.divider(id)` draws a rule between nodes or between commands in a [menu](#menu).

## State

### Status

`ui.status(id, text, tone="running", detail=None)` shows a status line. Change it with
`view[id].set(text, tone=...)`.

### Spinner

`ui.spinner(id, text, variant="braille", is_active=True)` shows work with no known end. Completed
views do not animate. See the [spinner variants](live-views.md#add-spinners-and-buttons).

### Progress

`ui.progress(id, value=0.4)` shows a bar on a scale from 0 to 1. For a count, pass `done` and `total`.
With no value, the bar shows progress of unknown length.

### Stat

`ui.stat(id, stats=[...])` shows counters. Items have `id`, `label`, `value_text`, and an optional
`tone`. Companion draws each counter as a tile. The terminal and Companion put the tone's mark before
the value for `running`, `ok`, `warn`, and `error`.

```python
ui.stat("summary", stats=[{"id": "open", "label": "Open", "value_text": "3"},
                           {"id": "failed", "label": "Failed", "value_text": "1",
                            "tone": "error"}])
```

### Tally

`ui.tally(id, segments=[...])` shows one bar with colored segments and a count under each segment. A segment has `label`,
`count`, and `tone`. Pass `total` to show the part still uncounted. The counts must not add up to
more than `total`. Update with `view[id].set(segments, total=...)`.

```python
ui.tally("tests", segments=[{"label": "passed", "count": 41, "tone": "ok"},
                            {"label": "failed", "count": 1, "tone": "error"}], total=44)
```

### Compare

`ui.compare(id, rows=[...])` stacks 1 to 16 values, such as expected and actual output, with the labels in one column.
Each row has `label` and `text`, with optional `tone` and `language`. Update with `view[id].set(rows)`.

```python
ui.compare("values", rows=[{"label": "expected", "text": ":ok", "tone": "ok"},
                           {"label": "actual", "text": ":error", "tone": "error"}])
```

### Steps

`ui.steps(id, steps=[...])` shows a checklist. A step has `id`, `label`, `tone`, and optional `detail`.
Add or change a step with `view[id].set(step_id, label, tone="ok")`.

### Timeline

`ui.timeline(id, lanes=[...])` shows a bar for each lane on a shared time axis. Pass `id`, `label`,
`tone`, and `start`, plus optional `end` and `detail`. Times are epoch milliseconds. Without `end`,
a lane grows to the current time. Update with `view[id].set(lane_id, label, start, end=None, tone="running")`.

### Log

`ui.output(id, label="Build log")` shows output lines and has wire type `log`. Add lines with
`view[id].write(...)` and an optional `tone` per line. See [log windows, search, and severity](live-views.md#add-severity-to-streaming-output).

## Data

### Table

`ui.table(id, columns=[...], rows=[...])` shows rows with IDs. Build it with `ui.table.column`,
`ui.table.row`, and `ui.table.group`. With `is_selectable=True`, `selected_ids` holds the selection.
Clients mark selected rows with `●` and other rows with `○`.

### Choose one value for each item

A table cell holds only text. Use a selectable table to pick items. To pick a value for each item,
put one `ui.select` per item outside the table. Put the selects and the submit button directly in the same [section](#section).
The submit event gives each value under the name of its select:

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

A button in a nested [flex](#flex) has a different [submit scope](live-views.md#collect-input-in-a-view).

### Link

`ui.link(id, links=[...])` shows targets a person can open. Each link has `id`, `label`, `target`,
and a `target_kind` of `url`, `path`, or `attachment`.

### Card

`ui.card(id, title, text=None, tone=None, meta=None)` shows short text and metadata under a title.
With `is_selectable=True`, the card acts like a button. Read `view[id].clicks` or handle `activate`.

To show another app of the same owner, set `reveals="key"` on a selectable card or button. When
someone activates the control, the client shows the app with that key. If the app is not open yet,
the client waits for it. Open the app in your `activate` handler.

```python
ui.card("task-7", "T7 Fix the login timeout", text="In review", tone="warn",
         is_selectable=True)
```

### Badge

`ui.badge(id, badges=[...])` shows up to 32 short labels, such as `Stable`, `Beta`, or `3 open`.
Each badge has `id`, `label`, and an optional `tone` that puts a mark before the label. Add or
change a badge with `view[id].set(badge_id, label, tone="ok")`.

```python
ui.badge("labels", badges=[{"id": "stable", "label": "Stable", "tone": "ok"},
                               {"id": "beta", "label": "Beta", "tone": "warn"}])
```

### List

`ui.listing(id, items=[...])` shows up to 200 items. Each item has `id`, `text`, and optional
`detail` and `tone`. The wire type is `list`. Set `is_ordered=True` to number items, or change
numbering with `view[id].order(True)`.

Add or change an item with `view[id].set(item_id, text, detail=None, tone=None)`.

```python
ui.listing("todo", is_ordered=True,
               items=[{"id": "pin", "text": "Pin the release", "tone": "ok"},
                      {"id": "deploy", "text": "Deploy the playground"}])
```

### Chart

`ui.chart(id, series=[...], kind="bar", categories=[...])` draws bars by default. Set `kind` to `line` to draw lines.
A chart holds up to 8 series and 64 values per series. Each series has `id`, `label`, `values`,
and an optional `tone`. `categories` labels values in order across all series.

A bar chart always shows zero. Negative bars extend left of zero. The terminal uses block
characters and puts the number at the end of each bar.

Add or change a series with `view[id].set(series_id, label, values, tone=None)`. Change the kind or
categories with `view[id].configure(kind="line")`.

```python
ui.chart("load", categories=["Mon", "Tue", "Wed"],
             series=[{"id": "api", "label": "API", "values": [12, 18, 9]},
                     {"id": "web", "label": "Web", "values": [4, 7, 11]}])
```

## Inputs

Inputs have `name`, `label`, and optional `description`, `placeholder`, `default`, `is_required`,
and `validate`. A form returns values by `name`. An input in a live view keeps its `value`.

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

See the [form field rules](human-input.md#fields).

### Plaintext

`ui.plaintext(name, label="Title")` takes one line. Set length bounds with `min_length` and `max_length`.

### Multiline

`ui.multiline(name, label="Details")` takes text with line breaks.

### Password

`ui.password(name, label="Token")` builds a masked input. A nonblank answer contains an opaque
`vis-secret:` handle. A live view does
not show or store the text. A `change` event carries only `is_set`. See how to [read the secret](human-input.md#the-answer)
with `secrets.reveal(handle)` on the trusted side.

### Otp

`ui.otp(name, label="Code")` builds an input with one box per digit. A nonblank answer contains a
`vis-secret:` handle.
See the [length limits](human-input.md#fields).

### Select

`ui.select(name, options, label="Target")` takes one option by default. Give each option as a string,
or use `ui.select.option(value, label)` if the label differs. Without `is_multiple=True`, `value` and
`default` are strings or `None`. With `ui.select(name, options, is_multiple=True)`, the person can
choose any number. `value` and `default` are then lists in the order of `options`.

| Options | Display |
| --- | --- |
| Two to four short options | Companion shows one strip. |
| Six or more options | Both clients show the current option on one line. Press it to open the list. In the terminal, press **Space**. |
| Other sets | Both clients show the options as rows. |

The list opens on the current option and scrolls if not all options fit. The terminal shows at most
8 rows. Arrow keys, **Page Up**, **Page Down**, **Home**, **End**, and typed letters move in the list.
**Enter** or **Space** chooses an option and closes the list without submitting the form.
**Escape** closes the list without changing the value.

### Checkbox

`ui.checkbox(name, label="I read the runbook")` takes `True` or `False`. A person must tick a
required checkbox.

### Range

`ui.slider(name, min=0, max=100, step=5)` takes a number on a track. The wire type is `range`.

### Datetime

`ui.datetime(name, mode="date", min="2026-01-01", max="2026-12-31")` takes text without a time zone.
`mode` sets the format for the value, `min`, `max`, and `default`:

| `mode` | Form | Example |
| --- | --- | --- |
| `date` | `YYYY-MM-DD` | `2026-03-14` |
| `time` | `HH:MM` | `09:30` |
| `datetime`, the default | `YYYY-MM-DDTHH:MM` | `2026-03-14T09:30` |

Vis refuses the wrong format or a value outside the bounds. Companion uses the device's date or
time control. The terminal takes typed text and shows the format as a hint.

### Toggle

`ui.toggle(name, options, is_multiple=False)` keeps two to eight options visible as joined buttons.
With `is_multiple=True`, the value is a list, as for [Select](#select). Both inputs accept `label`,
`default`, `is_required`, and `validate`.

An option from `ui.toggle.option(value, label, icon=...)` shows the [command icon](#command-icons)
in place of the label. For a single choice, arrow keys move focus without changing the value.
Press **Space** or **Enter** to select the focused option.

```python
ui.toggle("file-layout", [
    ui.toggle.option("list", "List", icon="list"),
    ui.toggle.option("grid", "Grid", icon="grid"),
], label="File layout", default="list")
```

## Actions

### Button

`ui.button(id, label, action="activate")` adds a button to a live view. A form has its own submit
and cancel buttons. The extension handles the press, so no code goes to the client.

| Option | Effect |
| --- | --- |
| `action="activate"` | Default. Counts the press in `clicks` and sends `activate`. |
| `action="submit"` | Sends one `submit` event with validated inputs from the [submit scope](live-views.md#collect-input-in-a-view). |
| `is_disabled=True` | Refuses presses. Re-enable with `view[id].set(is_disabled=False)`. |
| `is_selected=True` | Marks the button as pressed or the current choice in a [menu](#menu). For joined choices, use [Toggle](#toggle). |
| `variant` | `secondary` by default. Use `variant="primary"` for the main action and `variant="destructive"` for deletion or discard. |

The terminal fills a primary button. For an unknown variant, Vis returns an error with allowed values.

### Menu

`ui.menu(id, label, *items, icon=None)` opens a list of 1 to 64 items. A button sends `activate` with
its own ID unless disabled. A nested menu opens a submenu, and a divider separates commands.
An `icon` replaces the trigger label on screen but keeps its accessible name.

Menus work in the body of a live view, an app header, or a diff header.

```python
ui.menu("file-actions", "File actions",
    ui.button("rename", "Rename"),
    ui.menu("export", "Export", ui.button("csv", "CSV")),
    ui.divider("file-action-break"),
    ui.button("archive", "Archive", is_disabled=True),
)
```

## Layout

A layout needs at least one child and returns no input value. Give every layout an ID in a live
view. In a form, a flex, grid, or section can omit its ID.

### Flex

`ui.flex(id, *children, direction="column")` stacks children. Set `direction="row"` to put them side
by side. In a row, `is_wrapping=True` starts a new line when the next child does not fit. The default
is `False`.

| Option | Values and effect |
| --- | --- |
| `gap` | Space between children. Accepts `none`, `xs`, `sm`, `md` (default), and `lg`. The terminal uses whole text cells. |
| `align` | Alignment across the layout direction. Accepts `start`, `center`, `end`, `stretch` (default), and `baseline`. |
| `justify` | Placement along a row. Accepts `start` (default), `center`, `end`, and `between`. `between` puts free space between children. |
| `is_growing=True` | Lets a child take free width in a flex row. Other parents ignore it. |

In a terminal row, `baseline` works like `start`. If a row is too wide and wrapping is off, the
terminal marks continuation rows. Companion lets you scroll sideways.

```python
ui.flex("filters",
    ui.plaintext("query", label="Search", is_growing=True),
    ui.button("find", "Find", variant="primary"),
    direction="row", is_wrapping=True, gap="sm", align="center",
)
```

### Grid

`ui.grid(id, *children, columns=None, min_width="md")` uses equal columns. As the available width
decreases, fewer columns fit, but at least one stays visible. Set `columns` to a limit from 1 to 12.
`gap` takes the same values as [Flex](#flex). `min_width` sets the minimum column width and defaults
to `md`.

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

`ui.section(id, *children, label=None, description=None, icon=None)` groups nodes under a header.
The header shows any label, description, or icon you supply.

```python
ui.section("build",
    ui.status("checks", "Checks passed", tone="ok"),
    label="Build", description="Results from the last run", icon="refresh",
)
```

### Collapsible

`ui.collapsible(id, label, *children, default_expanded=False)` lets a person hide or show part of
a form or view. Set `default_expanded=True` to start open. Updates keep the person's choice.
In a completed receipt, the section starts closed. A closed section still shows its `description`
under the trigger label. The trigger accepts an optional `icon`.

```python
ui.collapsible("details", "Build details",
    ui.paragraph("workers", "Four workers completed the build."),
)
```

### Dialog

`ui.dialog(id, title, *children, is_open=False)` puts children over the live view when open.
`description` adds text under the title. Open with `view[id].set(is_open=True)`. When the person
closes the dialog, the host sets `is_open` to `False` and sends `activate` with the dialog's ID.

```python
ui.dialog("create", "New issue",
    ui.plaintext("title", label="Title", is_required=True),
    ui.button("save", "Create", action="submit", variant="primary"),
    description="The issue starts in Backlog.",
)
```

## See also

- To open a view, update it, and handle events, read [Live views](live-views.md).
- To collect an answer with these controls, read [Forms and user input](human-input.md).
- To call forms and views from an extension, read [Extension API](extension-api.md#asking-the-human-and-showing-live-work).
