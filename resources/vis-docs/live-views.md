# Live views

A live view shows work as it runs. Use `View.open(...)` to update logs and controls in place
without sending chat messages. Watch or stop an inline view in the terminal or Companion.

- [Tool status](extension-api.md#activity-presentation)
- [Forms that wait for an answer](human-input.md)
- [List, read, and interrupt views from code](sessions-api.md#watch-live-views)

## Before you start

Open an inline view from a registered tool or user command with a calling session.
Use any extension callback, including registration, for a [panel view](#choose-a-placement).
External jobs can keep running after you stop a view.

## In the terminal

[![Vis live view showing CI run 42, one of three jobs complete and a job status table](assets/screenshots/live-running.png)](assets/screenshots/live-running.png)

**F3** opens **Live view controls** to expand sections, select rows, and press buttons.
**Escape** opens the [stop confirmation](#interruption).

[![Vis live view stop confirmation with an optional note for the agent](assets/screenshots/live-stop.png)](assets/screenshots/live-stop.png)

## Watch a CI run

Sign in to GitHub CLI in the target repository. Put this example in a trusted extension,
register `watch_run` with `ext.tool`, and pass a numeric Actions `run_id` to get a receipt.

```python
import json
import time
from concurrent.futures import wait

from blockether.vis import Shell, View, ui

TONES = {"": "running", "success": "ok", "skipped": "idle"}  # anything else is an error


def poll(run_id):
    if type(run_id) is not int or run_id <= 0:
        raise ValueError("Choose a positive integer run ID")
    result = Shell(f"gh run view {run_id} --json jobs,status,conclusion,url", timeout=60).wait()
    if result.exit != 0:
        raise RuntimeError("Could not read the GitHub Actions run")
    return json.loads(result.out)


def watch_run(run_id: int) -> dict:
    """Watch a GitHub Actions run; stopping the view does not cancel the run."""
    run = poll(run_id)
    with View.open(
        f"CI · run {run_id} · {len(run['jobs'])} jobs",
        ui.status("run", "Watching", tone="running"),
        ui.progress("progress"),
        ui.table("jobs", columns=[ui.table.column("job", "Job"),
                                   ui.table.column("state", "Status")]),
        ui.link("links", links=[{"id": "run", "label": "This run", "target": run["url"]}]),
    ) as view:
        seen = {}
        counts = None
        while True:
            if view.is_interrupted:
                return view.close(summary="Stopped watching before the run completed")
            for job in run["jobs"]:
                state = job["conclusion"] or job["status"]
                if seen.get(job["databaseId"]) != state:
                    seen[job["databaseId"]] = state
                    view["jobs"].upsert(str(job["databaseId"]), [job["name"], state],
                                        tone=TONES.get(job["conclusion"], "error"))
            completed = sum(1 for j in run["jobs"] if j["status"] == "completed")
            total = len(run["jobs"])
            if total and (completed, total) != counts:
                view["progress"].set(done=completed, total=total)
                counts = (completed, total)
            if run["status"] == "completed":
                break
            deadline = time.monotonic() + 5
            while (remaining := deadline - time.monotonic()) > 0:
                watch = view.changed()
                done, _ = wait([watch], timeout=remaining)
                if not done:
                    watch.cancel()
                    break
                if watch.result() == "closed":
                    return view.close(summary="Stopped watching before the run completed")
                view.events()
            run = poll(run_id)
        view["run"].set(run["conclusion"], tone=TONES.get(run["conclusion"], "error"))
        return view.close(summary=f"Run result: {run['conclusion']}")
```

GitHub can return a run before its job list is ready. Omit `total` until jobs appear
(`total=0` is invalid). Then set `done` and `total`. Update `total` if GitHub adds jobs.
[Typed results and errors](https://github.com/Blockether/vis/blob/main/tools/testenv/loose-extensions/gh.py).

## Monitor a fixed build set

One synchronous tool watches fixed build IDs in one view, two reads at a time, without `bash`.
CI still starts deployments, schedules dependencies, and cancels jobs.

Implement `read_once(build, *, deadline, stop)` in your CI client. For the given environment
and build ID, return `"running"`, `"succeeded"`, or `"failed"`.

| Reader rule | What to do |
|---|---|
| IDs | Use fixed IDs. Aliases like `latest` can change. |
| Deadline | Use a client with bounded operations. Honor the absolute `time.monotonic()` deadline for connections, reads, retries, and pagination. A socket read timeout covers only part of a request. |
| Cleanup | Stop on the `threading.Event` named `stop`. Close responses, sockets, and per-request clients with `finally` or `with`. |
| Access | Make read requests only. Keep auth in trusted extension config and omit credentials and raw exception messages from results. |
| View updates | Call Vis and update the view only on the tool's calling thread. |

```python
# monitor.py
import math
import time
from concurrent.futures import FIRST_COMPLETED, ThreadPoolExecutor, wait
from dataclasses import asdict, dataclass
from threading import Event

from blockether.vis import View, errors, ui


@dataclass(frozen=True)
class Build:
    environment: str
    build_id: str


def watch_builds(builds, read_once, *, timeout_s=600.0, poll_s=5.0):
    """Observe a fixed set; return after all locally owned readers have stopped."""
    builds = tuple(builds)
    if not builds or len(set(builds)) != len(builds):
        raise ValueError("Choose a nonempty set of distinct environment/build pairs")
    if any(not b.environment.strip() or not b.build_id.strip() for b in builds):
        raise ValueError("Environment and build ID must be explicit")
    if any(not math.isfinite(n) or n <= 0 for n in (timeout_s, poll_s)):
        raise ValueError("Timeout and poll interval must be finite and positive")
    last = [{**asdict(b), "state": "unobserved", "read_error": None} for b in builds]
    due = [0.0] * len(builds)
    pending = {}
    stop = Event()
    deadline = time.monotonic() + timeout_s
    outcome = "completed"
    with View.open(
        "Watch builds",
        ui.status("status", "Watching pinned builds", tone="running"),
        ui.table("builds", columns=[ui.table.column("environment", "Environment"),
                                    ui.table.column("build", "Build"),
                                    ui.table.column("state", "Last observation")]),
    ) as view:
        pool = ThreadPoolExecutor(max_workers=2, thread_name_prefix="ci-reader")
        watch = None
        try:
            for i, row in enumerate(last):
                view["builds"].upsert(str(i), [row["environment"], row["build_id"],
                                              row["state"]])
            while True:
                if view.is_interrupted:
                    outcome = "interrupted"
                    break
                # Never call result() on an unfinished future or use ordered map().
                for future in [f for f in pending if f.done()]:
                    i = pending.pop(future)
                    try:
                        state = future.result()
                        if state not in {"running", "succeeded", "failed"}:
                            raise ValueError("Unknown build state")
                        last[i]["state"] = state
                    except Exception as error:
                        # A read error is not a failed CI build or a successful read.
                        last[i]["read_error"] = type(error).__name__
                    due[i] = time.monotonic() + poll_s
                    row = last[i]
                    view["builds"].upsert(str(i), [row["environment"], row["build_id"],
                                                  row["read_error"] or row["state"]])
                if any(row["state"] == "failed" for row in last):
                    outcome = "failed"
                    break
                if any(row["read_error"] for row in last):
                    outcome = "observation_error"
                    break
                if all(row["state"] == "succeeded" for row in last):
                    break
                now = time.monotonic()
                if now >= deadline:
                    outcome = "timeout"
                    break
                for i, build in enumerate(builds):
                    if len(pending) == 2:
                        break
                    if (i not in pending.values() and due[i] <= now
                            and last[i]["state"] != "succeeded"):
                        pending[pool.submit(read_once, build,
                                            deadline=min(deadline, now + 5.0),
                                            stop=stop)] = i
                if watch is None:
                    watch = view.changed()
                done, _ = wait([watch, *pending], return_when=FIRST_COMPLETED,
                               timeout=min(0.1, max(0.0, deadline - time.monotonic())))
                if watch in done:
                    if watch.result() == "closed":
                        outcome = "interrupted"
                        break
                    view.events()
                    watch = None
        except errors.ViewClosed:
            # Stop can race with any view update, not just the explicit flag read.
            outcome = "interrupted"
        except BaseException:
            outcome = "failed"
            raise
        finally:
            if watch is not None:
                watch.cancel()
            stop.set()
            try:
                reason = "failed" if outcome == "observation_error" else outcome
                receipt = view.close(reason=reason, summary=f"Monitor: {outcome}")
            finally:
                pool.shutdown(wait=True, cancel_futures=True)
        if receipt["reason"] == "interrupted":
            outcome = "interrupted"  # a concurrent human Stop takes precedence
    return {"outcome": outcome, "observations": last, "view": receipt}
```

Put `monitor.py` and the CI client in the extension's [project environment](extension-development.md#prepare-the-project-environment).
Register the typed wrapper to supply the reader.

```python
# .vis/extensions/ci_monitor.py
from blockether.vis import Extension, activity
from monitor import Build, watch_builds
from my_ci import read_build  # your bounded, read-only adapter described above


def watch(builds: list[Build], timeout_s: float = 600.0) -> dict:
    """Watch these exact builds together. Stop watching never cancels remote jobs."""
    return watch_builds(builds, read_build, timeout_s=timeout_s)


def present(*, phase, args, kwargs, result, error):
    if phase == "start":
        summary = "Watching the selected build set"
    elif phase == "failure":
        summary = f"Monitoring could not finish: {type(error).__name__}"
    else:
        summary = f"{result['outcome']}: {len(result['observations'])} builds"
    return activity.ActivityPresentation("Watch builds", summary)


ext = Extension("ci-monitor", alias="ci", description="Read only from pinned CI builds.")
ext.tool(watch, name="watch_builds", activity=activity.Activity(label="Watch builds", render=present))
```

A failed build or read closes the view. The tool waits for bounded cleanup and keeps the last
observations. `unobserved` means no state was read. Python can't stop a running thread.
`Future.cancel()` can't stop a running request and `shutdown(wait=False)` leaves it running.

The open view suspends block wall time. Request deadlines and tool timeout still apply.
The model runs one tool at a time. Stop from the UI or an independent SDK client.
Monitoring ends on tool return or worker or gateway restart.

Test success, fast failure beside a slow read, request errors, timeout, and stops during waits
and updates. Check that every owned thread and response is released. The [recipe tests](https://github.com/Blockether/vis-python-runtime/blob/main/sdk/tests/test_monitor_recipe.py)
use controlled readers and `LiveRecorder` without CI or credentials.

## Nodes

Declare each node once with an ID. Call its methods on `view[id]`.

| Builder | Shows | Methods on `view[id]` |
| --- | --- | --- |
| `ui.status(id, text, tone=…, detail=…)` | Status text with an optional detail line | `.set(text, tone=, detail=, label=)` |
| `ui.progress(id, total=…)` | A bar | `.set(value=, done=, total=)` |
| `ui.steps(id, steps=[…])` | A checklist | `.set(step_id, label, tone=, detail=, value=)`, `.remove(*ids)`, `.clear()` |
| `ui.timeline(id, lanes=[…])` | Bars on one shared time axis | `.set(lane_id, label, start, end=, tone=, detail=)`, `.remove(*ids)`, `.clear()` |
| `ui.badge(id, badges=[…])` | A row of short labels | `.set(badge_id, label, tone=)`, `.remove(*ids)`, `.clear()` |
| `ui.listing(id, items=[…], is_ordered=False)` | A list of points with bullets or numbers | `.set(item_id, text, detail=, tone=)`, `.order(is_ordered)`, `.remove(*ids)`, `.clear()` |
| `ui.chart(id, series=[…], kind="bar", categories=[…])` | Numbers as bars or lines | `.set(series_id, label, values, tone=)`, `.configure(kind=, categories=, label=)`, `.remove(*ids)`, `.clear()` |
| `ui.output(id, label=…, default_expanded=False)` | Retained lines that collapse on their own | `.write(*lines, tone=)`, `.clear()` |
| `ui.table(id, columns=[ui.table.column(…)], groups=[ui.table.group(…)])` | Rows with IDs, which can fold into groups | `.upsert(row_id, cells, tone=, parent=)`, `.group(group_id, label=, tone=, order=, is_open=)`, `.replace(rows)`, `.select(*row_ids)`, `.remove(*ids)`, `.clear()` |
| `ui.link(id, links=[…])` | Links that a person can open | `.add(link_id, label, target, target_kind=, tone=)` |
| `ui.paragraph(id, text)` | A paragraph with inline formatting | `.set(text)` |
| `ui.heading(id, text, level=2)` | A heading at level 1 to 6 | `.set(text, level=)` |
| `ui.divider(id)` | A rule between nodes or a separator in a menu | None. Use `view.add(...)` or `view.drop(id)`. |
| `ui.code(id, text, language=None)` | Literal code that keeps its whitespace | `.set(text, language=)` |
| `ui.spinner(id, text="Working", variant="braille")` | An activity indicator | `.set(text=, variant=, is_active=)` |
| `ui.button(id, label, is_disabled=False, variant=None)` | An action for the person. `variant` is `primary`, `secondary`, or `destructive`. `is_selected=True` marks the button as pressed. | `.set(label=, is_disabled=)` |
| `ui.flex(id, *nodes)` and `ui.grid(id, *nodes)` | A [layout](components.md#layout) | No handle. Change the children by ID. |
| `ui.section(id, *nodes)` | A framed part of the view | `.set(label=, description=)` |
| `ui.collapsible(id, label, *nodes)` | A part that a person can show or hide | `.set(label=, description=)` |
| `ui.dialog(id, title, *nodes)` | A window over the view | `.set(label=, description=, is_open=)` |
| `ui.menu(id, label, *items)` | A list of commands | `.set(label=)` |
| `ui.tabs(id, *nodes, state=None, default=None)` | One child at a time, with a tab for each child | No handle. Change the children by ID. |
| `ui.each(id, items, key, *nodes, empty=None)` | The children once for each item of a list in the [client state](#client-state) | No handle. Change the state or the children. |
| `ui.avatar(id, text, tone=None, size=None)` | The initials of a person or agent in a circle. `size` is `small`, `medium` or `large`. | `.set(text=, tone=)` |
| `ui.skeleton(id, lines=3, variant="text")` | A gray placeholder while content loads. `variant` is `text` or `block`. | None. Replace it with the content. |
| `ui.toggle(name, options)` | Joined choices | `.value`, `.set(value)`, `.set_label(label)` |
| `ui.scene(id, width, height, objects=[ui.scene.object(…)])` | A 3D world, which [each client draws](#draw-a-3d-scene) | `.put(object_id, **changes)`, `.mesh(mesh_id, vertices, faces)`, `.set(background=, fov=, is_wrapping=, tick_ms=)`, `.remove(*ids)`, `.clear()` |
| `ui.canvas(id, cards=[ui.canvas.card(…)])` | A [board with items and arrows](#draw-a-board-on-a-canvas) | `.card(id, title, **keys)`, `.shape(…)`, `.note(…)`, `.frame(…)`, `.text(…)`, `.put(*cards)`, `.focus(id, zoom=)`, `.fit()`, `.select(*ids)`, `.set(…)`, `.remove(*ids)`, `.clear()` |

```python
view["state"].set("Polling", detail="Waiting for jobs")
view["state"].set("Running")             # Keeps the detail.
view["state"].set("Complete", detail="")  # Clears the detail.
```

`ui.output(...)` builds a `log` node. Python's `logging` writes to the engine log.
Omit `detail` to keep a status detail or pass `detail=""` to clear it.

Updates add or change items by ID. Log lines lack IDs, so writes append. `.clear()` removes
visible and saved lines. With one node of a type, use `view.status(...)`, `view.progress(...)`,
`view.write(...)`, or `view.row(...)`. [Change the node tree](#layout-and-text).

### Read and search a log

Logs open independently and start collapsed. Use `default_expanded=True` to open an active log.
Patches keep the reader's choice. Completed receipts start collapsed and keep the output.

Opening a log loads from line 1 in both clients, including output from before attach.
`window_lines` limits the tail for the model or on attach. A single line shows loading or read
errors. Search can still read the saved record.

| Client | Search controls |
|---|---|
| Companion | Expand the log, enter a query, and select **Search**. Press `/` in output to focus search. **Clear search** or **Escape** in the field restores output. Without a reader, the app says it searches loaded lines only. Failed requests show an error. |
| Terminal | Expand the log and choose **Search log** with **F3** or the pointer. An empty query browses the record. **Enter** opens the full wrapped line. **Escape** cancels a read. |

Search matches literal text regardless of case, even beyond `window_lines` and in closed views.
Results keep original line numbers starting at 1, in pages of 200. They stay fixed until you
select **Refresh results**. Clearing the log removes its lines from search.

The [Sessions API](sessions-api.md#watch-live-views) reads logs by node ID with `query`, `from`,
and `limit`. An empty query matches all lines. `from` counts matches from 0. Pages are capped
at the default log window size and include `lines`, `line_numbers`, `matched`, and `total`.
Styled pages add `line_tones` per line (`null` for plain text).

### Add severity to streaming output

`view["log"].write(..., tone="error")` styles one batch. `ui.LogTone` accepts `"idle"`, `"running"`,
`"ok"`, `"warn"`, and `"error"`. Omit `tone` for plain text.

```python
from blockether.vis import View, ui

with View.open("Build output", ui.output("log", label="Build log")) as view:
    view["log"].write("10:42:00 INFO $ npm test")
    view["log"].write("10:42:01 WARN cache unavailable", tone="warn")
    view["log"].write("10:42:02 ERROR compiler failed", tone="error")
    view["log"].write("    at compile (src/build.ts:42:7)")
```

Put severity in the text too. Both clients use theme colors. Companion search keeps color.
Plain stderr, Markdown receipts, terminal search, and full-line dialogs use plain text.
Completed receipts keep styles and line numbers.

Decode and join fragments, then redact secrets before seeding `lines` or appending one complete
line per `write` argument. Append only new lines. The engine can miss secrets.
Styles keep text intact for redaction, search, and copy. HTML and URLs stay literal.

| Wire behavior | Rule |
|---|---|
| `tone` | Only log `append` accepts it. CSS, arbitrary colors, HTML, and terminal commands are invalid. |
| `line_tones` | A snapshot can carry a tone or `null` per line. Merges and older pages keep tones. `window_lines`, retention, and search paging work the same. |
| Controls | Except for tab and newline, C0 and C1 display as `\uXXXX`, such as `\u001b` for Escape. ANSI motion and colors, OSC links, and clipboard escapes stay inert. |

Use `ui.code(..., language=...)` for a separate code snippet.

### Add spinners and buttons

Spinner variants are `braille`, `dots`, `line`, and `pulse`. Set `is_active=False` to stop the
spinner and keep its text. Completed receipts show a still spinner. Companion respects reduced motion.

```python
import concurrent.futures

from blockether.vis import View, ui

with View.open(
    "Review",
    ui.heading("title", "Build review", level=1),
    ui.paragraph("intro", "Read the output before continuing."),
    ui.code("example", "print('ready')", language="python"),
    ui.spinner("waiting", "Waiting for review", variant="dots"),
    ui.collapsible("details", "Build details",
                       ui.output("tests", label="Test output"),
                       ui.output("build", label="Build output")),
    ui.divider("review-actions"),
    ui.button("continue", "Continue"),
) as view:
    view["tests"].write("Tests passed")
    while not view.is_interrupted:
        state = view.state()
        if not state:
            break
        pressed = next(n for n in state["nodes"] if n["id"] == "continue")
        if pressed["clicks"]:
            view["continue"].set(is_disabled=True)
            view["waiting"].set("Review accepted", is_active=False)
            break
        watch = view.changed()
        concurrent.futures.wait([watch])
        if watch.result() == "closed":
            break
        view.events()
```

An accepted press adds 1 to `clicks` in `view.state()` and completes `view.changed()`.
Disabled buttons and completed receipts reject presses. If a request goes unconfirmed,
check state before retrying an action with consequences.

Forms take `ui.heading(text)` and `ui.paragraph(text)`. Live nodes take ID and text as two positional arguments.

### Group, select, and replace table rows

Rows with `parent="tests"` share a group. Both clients show the group name and row count.
Keep names stable. Groups start collapsed unless first declared with `is_open=True`.

```python
view["chats"].replace([ui.table.row(chat.id, [chat.title, chat.category])
                       for chat in chats if chat.category == category])
```

| Setting or call | Behavior |
|---|---|
| `order` | `order="insertion"` by default. Also accepts `"newest-first"` or a map such as `{"by": "duration", "dir": "desc"}`. |
| `is_sortable` | `True` lets a person sort by a column header. The sort stays in the client. |
| `is_reorderable` | `True` lets a person move a row. Your code gets a `reorder` event and calls `.replace(rows)` in the new order. |
| `ui.table.group("tests", label="Tests", tone="error", order=0)` | Sets name, color, and order. To update, call `view["jobs"].group("tests", tone="error")`. Groups merge by ID and supplied keys. Renames keep open or closed state. |
| Undeclared groups | Use their IDs as names and follow declared groups in first row arrival order. Empty groups stay hidden. |
| `is_selectable=True` | Read selection in `view.state()`. |
| `.replace(rows)` | Replaces rows and keeps surviving selections. Pass `[]` to empty the table. More than `max_rows` is invalid. |
| `.clear()` then `.upsert(...)` | Drops all selection. |

### Draw a 3D scene

A `scene` draws a small 3D world from shapes, positions, rotations, and colors sent by Python.
Clients render it without executing your code.

```python
from blockether.vis import View, ui

field = ui.scene(
    "field", 48, 24,
    label="Field",
    fov=30,
    is_wrapping=True,
    tick_ms=100,
    objects=[ui.scene.object("ship", "cone", x=24, y=12, scale=1.2, color="#7dd3fc")],
)
app = View.attach(ui.app("Asteroids", field, key="asteroids"))

app["field"].put("rock-1", mesh="icosahedron", x=10, y=6, scale=2, color="#a8a29e")
app["field"].put("ship", x=25, rz=-45)  # Sends only the changed keys.
app["field"].remove("rock-1")
```

| Setting | Rule |
|---|---|
| Axes and camera | x points right, y up, z toward you. The camera frames `(0, 0)` to `(width, height)` at `z=0`. |
| `fov` | Vertical field of view, 0–120 degrees. Default 40. Use 0 for orthographic. |
| `rx`, `ry`, `rz` | Rotate in degrees in x, y, then z order. |
| Meshes | `box`, `tetrahedron`, `octahedron`, `icosahedron`, `sphere`, and `cone` (points along +y). Add custom meshes with `ui.scene.mesh(mesh_id, vertices, faces)` or `.mesh(...)`. List face corners counterclockwise from outside. |
| Lighting | One light shades each face. `is_emissive=True` shows color without shading. |
| Limits | 32 custom meshes and 512 objects. |
| `.put(object_id, **changes)` | Adds objects or changes supplied keys. New objects need `mesh`. Read objects by ID in `.objects`. |
| `.set(...)` | Changes `background`, `fov`, `is_wrapping`, or `tick_ms`. With `is_wrapping=True`, motion continues across opposite edges. |

Send one update per tick. Companion uses WebGL and moves objects over `tick_ms`. Use a new ID
to skip the transition. The terminal uses true color with two pixels per `▀`.

### Draw a board on a canvas

A canvas groups items in frames and links them with arrows. Give each item a unique ID.

```python
from blockether.vis import View, ui

board = ui.canvas(
    "board",
    [
        ui.canvas.frame("release", "Release", color="blue"),
        ui.canvas.card("build", "Build", parent="release", icon="code", progress=0.6),
        ui.canvas.frame("checks", "Checks", parent="release", border="dashed"),
        ui.canvas.shape(
            "ready", "Ready?", parent="checks", shape="diamond", color="teal",
            after=ui.canvas.edge("build", label="Artifact", route="elbow", end_mark="triangle"),
        ),
        ui.canvas.note("notes", "Release notes", color="yellow", text="List the **changes**."),
    ],
    flow="right",
    pattern="grid",
    is_selectable=True,
)
app = View.attach(ui.app("Release", board, key="release"))
canvas = app["board"]
canvas.text("approval", "Approval required", parent="checks")
```

The terminal does not show a canvas. A locked board blocks pan and zoom. Companion renders
item `text` as session Markdown.

### Add a picture or recording to a canvas

`ui.canvas.picture` takes a PNG path or image bytes and nonempty `alt` text. Recordings take
HTTP or HTTPS URLs. Companion loads them on playback.

```python
canvas.card(
    "preview", "Preview", parent="release",
    picture=ui.canvas.picture("release.png", alt="The release board on a phone", fit="contain"),
    caption="Figure 1. The board on a phone.",
)
canvas.card(
    "demo", "Demo", after="preview",
    media={"kind": "video", "url": "https://example.com/release.mp4", "alt": "A release walkthrough"},
)
```

Use `kind="audio"` for sound. `fit="contain"` shows the whole picture. The default `cover` fills
the area and can crop. Pictures count toward the view's byte limit.

### Move or update a canvas

In Companion, drag to pan. Pinch or use **Ctrl** or **Command** with the wheel to zoom.
Controls zoom, fit, or show full size. Double-click an item to center it at full size.

| Method | Effect |
|---|---|
| `.focus(item_id, zoom=)`, `.fit()` | Center an item or fit the board. `zoom` ranges from 0 to 4. Use 1 for full size or 0 to fit the focus. After panning, the person's view stays put until **Fit** or a change to `zoom` or `focus`. |
| `.set(is_locked=True)` | Lock the board. |
| `.select(*ids)` | Change selection with `is_selectable=True`. Read `.selected_ids`. |
| `.card(id, title, **keys)`, other item methods, `.put(*cards)` | Add or replace whole items by ID. Read them by ID in `.cards`. |
| `.remove(*ids)`, `.clear()` | Remove items by ID or clear all. |

### Comment on a canvas item

Open the board as an app. Use an item's comment control to start a thread, or open a thread
to reply. **Send** posts drafts to the session.

```python
canvas.reply("Check the size before release.", item_id="build")

for receipt in app.submissions("delivered"):
    for comment in receipt.get("comments", []):
        if comment["node_id"] != "board" or comment.get("item_id") not in canvas.cards:
            continue
        thread = next((t for t in canvas.threads if t["id"] == comment["thread_id"]), None)
        if thread is not None and len(thread["messages"]) < 50:
            target = {"thread_id": thread["id"]}
        else:
            target = {"item_id": comment["item_id"]}
        canvas.reply("I will check this.", submission_id=receipt["id"], **target)
```

Owners read `canvas.threads` and reply by `thread_id`. If full or gone, start a thread on the
same `item_id`. Give items and threads distinct IDs.

| Action | Effect |
|---|---|
| `canvas.resolve(thread_id)` | Resolve a thread. Pass `is_resolved=False` to reopen. Both keep messages and draft. A `thread` patch with just `id` and `is_resolved` changes only resolution. |
| `canvas.remove(thread_id)` | Delete a thread. Deleting its item also deletes the thread. Replacing the item keeps it. |

### Canvas options

| Limit | Maximum |
|---|---|
| Items and threads per board | 200 items and 100 threads |
| Incoming arrows and badges per item | 16 arrows and 8 badges |
| Messages per thread | 50. Full threads reject new comments. |

Save a blank reply to include the thread's messages in your next session message without a note.
If the thread fills after you save a reply, **Send** keeps it only in the receipt. Answer in a
new thread on the same item.

| Max characters | Fields |
|---|---|
| 200 | IDs, board label, item titles, and author names |
| 80 | Item details and arrow labels |
| 40 | Badge text |
| 2,000 | Item text and media URLs |
| 300 | Captions and alternative text |
| 4,000 | Drafts and messages |

| Option | Values and effect |
|---|---|
| `flow` | `right` puts the steps from left to right, and `down` puts them from top to bottom. `auto`, the default, uses `down` on windows narrower than 560 pixels and `right` otherwise. |
| `pattern` | `dots`, `grid`, `lines`, or `plain`. The default is `dots`. |
| `column`, `row` | Set an item's step with `column` and its place in that step with `row`. An item without a fixed step goes one step after the last item that it comes from. |
| `parent` | Names the frame that holds an item. Frames can nest to a depth of 4. An item with an unknown parent or a parent that is not a frame stays on the board. |
| `kind`, `shape` | The item kinds are `card`, `shape`, `note`, `frame`, and `text`. A `shape` item uses `rectangle`, `rounded`, `pill`, `ellipse`, `diamond`, `hexagon`, `parallelogram`, `cylinder`, or `document`. |
| `color`, `fill`, `border` | Choose `gray`, `red`, `orange`, `yellow`, `green`, `teal`, `blue`, `purple`, or `pink`. Set `fill` to `none`, `soft`, or `solid`. Set `border` to `solid`, `dashed`, `dotted`, `double`, `thick`, or `none`. |
| `size`, `icon`, `animation` | Use `small`, `medium`, or `large`. Use an app icon name such as `code`, `checklist`, or `image`. Choose `pulse`, `glow`, `bounce`, or `shake` for movement. |
| `text`, `meta`, `tone`, `badges` | Add text with inline formatting, a detail line, a status, or up to 8 badges. |
| `caption`, `progress` | Put a line below the item with `caption`. Set `progress` from 0 to 1 to show how much work is done. |

`after` takes an item ID, `ui.canvas.edge(source_id, **keys)`, or a list of both. The arrow points
to the item with `after` once the source exists.

| Arrow option | Values and effect |
|---|---|
| `label`, `tone`, `color` | Add a label or set the color. |
| `route` | `curve`, `straight`, or `elbow`. The default is `elbow`. An elbow uses right angles and tries to avoid items and other arrows. It may use a direct line if it cannot find a route. |
| `line` | Uses the same values as `border`. `none` orders the items without drawing an arrow. |
| `start_mark`, `end_mark` | `none`, `arrow`, `triangle`, `circle`, `diamond`, or `bar`. The defaults are `none` at the start and `arrow` at the end. |
| `is_active`, `animation` | Set `is_active=True` to animate the arrow. Choose `flow`, `dash`, `dot`, or `pulse`. The default is `flow`. |

## Layout and text

Nested [layouts](components.md#layout) use their parent's space. `view.add(node)` appends at
the top level. Use `after=` with a node ID to insert after it, including inside its container.

```python
view.add(ui.flex("builds", ui.status("linux", "Queued")))
view.add(ui.status("macos", "Queued"), after="linux")  # Inside builds.
view.add(ui.status("summary", "Watching"), after="builds")  # Beside builds.
```

Wait for the first child before adding a container. Vis rejects empty ones.
`view.drop(id)` removes a node and its children. A [divider](components.md#divider) stays in the
receipt until dropped. Its wire form is `{"id": "section-break", "type": "divider"}`.

Display text takes inline Markdown (code, bold, italics, and links). Status wraps and is
justified in its column. Each node type has its own Markdown output. Use code and logs for
literal text. Logs display control escapes.

If a word before `:` or `=` contains `token`, `password`, `secret`, `cookie`, or `otp`,
Vis redacts the value, even in your own text. `Tokens: 5` becomes `Tokens: [REDACTED]`.
Use `5 tokens left`.

## Client state

A view can keep `state`, a JSON map that each client holds for itself. Expressions read it,
and button presses change it, without a round trip to your code. Use it for tabs, filters, and
rows that open and close. Your code never sees this state: put data that you need in node fields.

```python
view = ui.app(
    "Jobs",
    ui.button("only-failed", "Only failed", on=[{"$toggle": "/failed"}],
              bind={"label": {"$if": [{"$state": "/failed"}, "Show all", "Only failed"]}}),
    ui.each("jobs", {"$state": "/jobs"}, "/id",
            ui.paragraph("name", "-", bind={"text": {"$item": "/name"}},
                         when={"$or": [{"$not": {"$state": "/failed"}},
                                       {"$eq": [{"$item": "/tone"}, "error"]}]})),
    state={"failed": False, "jobs": [{"id": "a", "name": "build", "tone": "ok"}]},
)
```

Every node takes three more fields:

- `when`: an expression. A false value hides the node and its children.
- `bind`: a map from a field name to an expression. The client computes the field. Allowed names:
  `label`, `text`, `title`, `description`, `detail`, `meta`, `tone`, `variant`, `is_disabled`,
  `is_open`, `is_selected`, `is_active`, `done`, `total`, and `value` on a progress. A result
  of the wrong type keeps the field's own value.
- `hint`: a tooltip of at most 200 characters.

A button also takes `on`: 1 to 8 actions that run on a press, in order, before the press goes to
your code. `{"$set": ["/path", expr]}` writes a value. `{"$toggle": "/path"}` flips a value.
`{"$sort": ["/order", "name"]}` writes the sort of a `ui.each`: `{"by": "name", "dir": "asc"}`,
and `desc` when the list already sorts up by `name`. With `is_local=True` the press stays in the
client and your code gets no event. An action that would grow the state over 64 KiB or 16 levels, or write
below a value that is not a map, changes nothing.

An expression is a JSON value, or a map with one operator:

| Operator | Result |
| --- | --- |
| `{"$state": "/a/b"}` | The value at a path of the state, or null |
| `{"$item": "/name"}`, `{"$index": true}` | The current item and its place, only inside `ui.each` |
| `{"$lit": value}` | `value` as it is. Use it for a list. |
| `{"$not": e}`, `{"$and": [...]}`, `{"$or": [...]}` | Logic. Null, false, 0, `""` and `[]` are false. |
| `{"$eq": [a, b]}`, `$ne`, `$lt`, `$lte`, `$gt`, `$gte` | A comparison |
| `{"$if": [cond, then, else]}` | One of two values |
| `{"$text": [...]}` | The parts joined as text, at most 20,000 characters |
| `{"$count": e}` | The length of a list, map or text |
| `{"$contains": [hay, needle]}` | True when the list holds the value, or the text holds the text without case |

`ui.each` makes one copy of its children for each item. `key` is a path in the item, like `/id`.
A copy of child `name` gets the ID `jobs/<key>/name`. A press on a copy sends the template ID
`name` and `copy={"each_id": "jobs", "key": "<key>"}`. Only buttons and cards act in a copy; the
gateway refuses form inputs there. `ui.each` shows at most 500 items, and one `ui.each` cannot sit
inside another.

`sort={"state": "/order", "keys": {"name": {"path": "/name"}, "size": {"path": "/size",
"kind": "number"}}}` sorts the copies by the value at `/order`: null for the source order, or
`{"by": "name", "dir": "asc"}`. The sort is stable, and items without the key go last. `$index`
keeps the source place. A table takes `is_sortable=True` to sort by a header in the client.

`is_reorderable=True` lets a person drag a copy, or move it with the keyboard. It needs a literal
list: `items={"$lit": [...]}`. The move does not change the view. Your code gets a `reorder` event
with `item_id` and `before_id` (null for the end), and publishes the new order with `set` on
`items`. A table with `is_reorderable=True` works the same way, and your code replaces `rows`.
A move against an old `seq` is refused.

`ui.tabs` keeps the open tab in the client. Give `state="/tab"` to keep it in the state, so that
other nodes can read it. `default` names the child that opens first.

The gateway checks each expression when the view opens and after each update. It refuses an
unknown operator, more than 16 nested or 256 operators, a path with more than 8 parts, a state
over 64 KiB, and a `$state` path that the declared state does not have. Declare each key in
`state` with a start value.

## Updating

| Method | Behavior |
|---|---|
| `watch = view.changed()` | Returns a handle for the next unread state change, public event, or close. The result is `"changed"`, `"event"`, or `"closed"`. A stop returns `"closed"`. After the wait, read `view.state()` or drain `view.events()`. |
| Await `view.changed()` with `aio.View`, or call `concurrent.futures.wait([watch], timeout=seconds)` in sync code | A synchronous timeout does not cancel the handle. Wait again on the same handle. |
| `watch.cancel()` and `watch.result()` | Cancel a handle you no longer need. The view stays open. `watch.result()` does not wait, so read it after the watch completes. |
| `with view.batch(): ...` | Sends multiple node changes as one patch. |
| `View.open(..., flush_ms=…)` | Vis sends the first update at once and batches later updates within `flush_ms`. The default is 100 ms. A read or `view.close(...)` flushes pending updates. |

Waiting publishes no update or activity. Poll external services on their own interval.
The CI example keeps its five-second deadline even if a view event comes first.

The open view suspends the calling block's wall-time limit. Set request and task deadlines,
then close when work ends. The view can't keep its tool running across restarts.

## Interruption

Stop at any time with **Escape** in the terminal or **Interrupt** in Companion. You can add a note.
In the terminal, confirm with **Escape** or **Enter**. **Backspace** on an empty line keeps it running.

| API | Behavior |
|---|---|
| `view.is_interrupted` | True if the view ended without the extension closing it. At most one host call per batch interval. |
| `view.is_from_human`, `view.note` | True for a human stop. The note is text or `None`. Vis adds the stop and note to the agent step's output and blocks another live view from that step. |
| `errors.ViewClosed` | Updates after close raise this error with the note, even if you skip the interrupt check. |
| `view.close(reason="interrupted", summary="Stopped monitoring")` | Stops your view. Threads and remote jobs can keep running. |
| [Sessions API](sessions-api.md#watch-live-views) | Use `interrupt` to stop from another client. `cancel` is a separate action. The producer checks `view.is_interrupted` or catches `errors.ViewClosed` and releases resources. |

## Closing

`view.close(reason=…, summary=…, error=…, artifact_id=…, selection_snapshots=…, model_result=…)`
returns `is_completed`, `reason`, `is_from_human`, `note`, final state, and `summary`.
Vis caps state for the model. Clients and artifacts keep nested layouts and the current log window.

| Option or case | Result |
|---|---|
| `model_result` | Sends a string to the model in place of state. Clients and artifacts keep full state. A concurrent human stop takes precedence and returns the interruption result. |
| `selection_snapshots` | Saves selectable row states in the artifact after the extension exits. Limit 500 snapshots and 1 MiB. |
| Closing twice | Returns the first result. |
| Context manager exits on exception | Closes with `failed`. |

## Choose a placement

| `placement` | Where it shows | How long it stays |
| --- | --- | --- |
| `inline` (default) | In the transcript, under the step that opened it | Until its tool call or block ends |
| `session` | In the side panel of one session | Until the owner closes it |
| `attachment` | In the transcript and the attachments of the session, as an app | Until your code closes or archives it, also after a gateway restart |

```python
from blockether.vis import Session, View, ui

BOARD = {}


def handle(event):
    if event.type == "activate" and event.node_id == "refresh":
        BOARD["view"]["state"].set("Refreshing", tone="running")


def open_board(session_id):
    BOARD["view"] = View.open(
        "Release board",
        ui.status("state", "Idle", tone="idle"),
        ui.button("refresh", "Refresh"),
        placement="session",
        key="release-board",
        session=Session.get(session_id),
        on_event=handle,
    )
```

Open a panel view from a tool, command, or registration callback. Set `session=` to pick the
session. Extension threads can update, read, and close the panel's tool view. Companion hides
**Interrupt**.

Use a persistent `key`. The same extension opening the same key replaces the panel view.
After restart Vis marks the saved state stale. Reopen the key on load or Vis closes it.

For `attachment`, use [`View.attach(ui.app(...))`](#apps).

## Collect input in a view

Both clients show each [input's](components.md#inputs) current `value` while the view is open.

```python
from blockether.vis import aio, ui


async def choose_target() -> str | None:
    """Show a deploy form in a live view and return the chosen target."""
    async with await aio.View.open(
        "Deploy",
        ui.section("target",
                       ui.select("env", ["staging", "prod"], label="Target", is_required=True),
                       ui.multiline("notes", label="Notes"),
                       ui.button("deploy", "Deploy", action="submit")),
        ui.status("state", "Waiting for a target", tone="idle"),
    ) as view:
        while not view.is_interrupted:
            change = await view.changed()
            for event in await view.events():
                if event.type == "submit" and event.node_id == "deploy":
                    await view["state"].set(f"Deploying to {event.values['env']}", tone="running")
                    return event.values["env"]
            if change == "closed":
                break
    return None
```

Actions produce `ui.ViewEvent` values.

| `type` | When | Fields |
| --- | --- | --- |
| `change` | A person changes an input | `node_id` and `value`. A secret input gives only `is_set`. |
| `activate` | A person presses a button or a selectable card, or closes a dialog | `node_id` |
| `submit` | A person presses a button with `action="submit"` | `node_id` and a flat `values` map for the inputs in the button's scope |
| `select` | A person selects rows in a selectable table | `node_id` and `item_ids`, the IDs of the selected rows |

| API | Behavior |
|---|---|
| `view.values()` | Current values by ID, excluding secrets. |
| `view.events()` | Drains events without waiting. Use [`view.changed()`](#updating) to wait. |
| `view.on_event(callback)` | Use a synchronous callback. `callback(event)` runs on the thread that calls `view.events()`. An awaitable return raises an error. |
| `View.open(..., on_event=callback)` on a panel | Gets events from the host. The callback runs in the view's session and can call `session.send` or `Session.create`. |
| `view[id].value`, `view[id].set(value)` | Read or change one input. |

A submit collects inputs from the button's nearest flex, grid, section, collapsible, or dialog.
With no such parent it uses the whole view. Vis checks required inputs and validators first.
Invalid values show errors at the inputs and keep the view open. `password` and `otp` submit
`vis-secret:` handles. Transcripts, saved views, and logs omit the secret text.

Pass `validate=` as with `hitl.ask`.

```python
ui.plaintext("port", label="Port",
                 validate=lambda v: None if v.isdigit() else "Use digits only.")
```

| Validator rule | What to do |
|---|---|
| Arguments and return | Take the value, or the value and all scoped values. Return `None` if valid or an error message. Your process validates before Vis accepts the submit. |
| Pull mode | `view.changed()` can run pending validators while waiting. `view.events()` can run them too. Validation stays out of public events. |
| Open without `on_event` | Keep a readiness wait active or drain events to answer validator requests. After 5 seconds without a reply, Vis rejects the submit. The button shows “The app did not answer. Try again.” |
| Add, drop, restart | Pass `validate=` to the builder and add with `view.add(...)`. `view.drop(...)` removes input and validator. Reopen the same key after restart to restore the validator. |

## Side panel

| Client | Controls |
|---|---|
| Terminal | **Ctrl+X b p** opens the panel or moves focus between it and the transcript. Docks right if chat still has 60 columns, otherwise covers chat. [Panel keys](keyboard-shortcuts.md). |
| Companion desktop or tablet | Docks right. Drag the edge to resize. |
| Companion phone | Tap the panel icon next to **Settings** for a full page. |

Each extension with panel views gets a tab.

## Apps

An app is a live view that stays open after your code returns and keeps its state across
gateway restarts. Open it from the transcript or session attachments to comment, fill a form,
or send work.

### Use an app

| Client | Controls |
|---|---|
| Companion | Tap the app row or open **Artifacts** from the session header. Apps appear first. |

The terminal does not show apps. **Send** posts saved drafts as messages with input values.
Vis keeps the newest 50 receipts per app and reuses a saved receipt on retry after a network error.

Each draft change emits one `draft` with `node_id` and `thread_id`. Get the text separately with `app.state()`.

### Declare an app

```python
from blockether.vis import View, ui

app = View.attach(ui.app(
    "Review the search change",
    ui.diff("change", patch, old_revision="abc1234", new_revision="def5678"),
    ui.thread("general", label="Questions"),
    key="search-review",
))
```

### Set the app icon and header

Set `icon` for the menu and header, for example `icon="review"`. The default is `app`.
Companion uses an image. The terminal uses a plain text mark. Reopen the same key to change
the icon and keep state.

- `app`, `review`, `code`, `terminal`, `files`, `search`, `git`, `branch`
- `checklist`, `chart`, `dashboard`, `activity`, `calendar`, `clock`, `mail`, `chat`
- `users`, `globe`, `database`, `cloud`, `server`, `shield`, `lock`, `key`
- `settings`, `tools`, `rocket`, `flask`, `music`, `image`, `book`, `lightning`

The header shows the icon, title, and a dot. Green means connected. Red means closed, archived,
or waiting for the owner.

Pass up to eight controls with `header=[search, create]`. Each needs an ID. Use buttons, menus,
toggles, status, badges, `plaintext`, or `select`. Controls are smaller than in the body.
Inputs show placeholders and keep accessible labels. Icon buttons show only the icon.
The terminal puts header nodes at the top.

### App builders

| Builder | Result and options |
|---|---|
| `ui.app(title, *nodes, header=None, description=None, key=None, icon=None)` | Accepts live view [components](components.md), `ui.diff`, and `ui.thread`. |
| `ui.diff(node_id, patch)` | Unified diff with line comments. Set `old_revision` and `new_revision` to name versions. Use `children=[...]` for buttons, [menus](components.md#menu) for commands, and [toggles](components.md#toggle) for visible choices. |
| `previews=[ui.diff.preview(path, node)]` | Adds a `ui.image` or `ui.media` below the diff header for `path`. Preview bytes count toward the view limit. The preview adds no node to the count. Update with `set(previews=[...])` on the diff. |
| `ui.thread(node_id)` | One conversation. |
| `ui.image(node_id, data_or_path, alt=..., label=None, before=None)` | PNG, JPEG, GIF, or WebP from bytes or a file. Vis detects type and size from bytes. `before` compares old and new. Limit 2 MiB per picture. Drop and add the node to replace it. |
| `ui.media(node_id, source, alt=..., kind=None, label=None, before=None)` | Plays bytes, a file, or a URL. Audio takes MP3, MP4, AAC, WAV, Ogg, FLAC, or WebM. Video takes MP4, WebM, or Ogg. Vis detects type from bytes. For MP4 bytes and URLs, pass `kind="audio"` or `kind="video"`. `before` plays the old version too. Limit 8 MiB per audio or video and 16 MiB per app. |

`View.attach(...)` opens an app and returns a `View` with `app.id`. If the extension already has
the same `key` open in that session, it returns the existing app with state intact. Patch it to
make changes.
In `py3`, run `from blockether.vis import ui` and call `attach(ui.app(...))`.

### Answer a Send

Each **Send** emits one `submit` with the receipt ID in `event.submission_id`. Each reply in
`event.comments` has `node_id`, `thread_id`, `message_id`, and `body`. Diff comments add `anchor`.
For a full canvas thread, `message_id` names the receipt's copy.

```python
from blockether.vis import aio


async def answer_sends(app: aio.View):
    """Answer Sends in their first comment threads until the app closes."""
    while True:
        if await app.changed() == "closed":
            break
        for event in await app.events():
            if event.type != "submit" or event.submission_id is None:
                continue
            await app.set_status(event.submission_id, "processing", note="Reading your comments")
            if not event.comments:
                await app.set_status(event.submission_id, "answered")
                continue
            first = event.comments[0]
            await app.reply(first["node_id"], "Thanks. I changed it.",
                      thread_id=first["thread_id"], submission_id=event.submission_id)
```

An agent can leave a `py3` app open without waiting. On submit, Vis sends the session the app,
receipt, and calls to read it, without comments. If the agent is busy, Vis queues the message.

| Stage | Meaning |
| --- | --- |
| `accepted` | Vis saved the Send. |
| `delivered` | Your code read the event, or the agent's session got the message. |
| `processing` | Your code is processing the Send. |
| `answered` | Your code answered. |
| `failed` | Your code could not answer. `note` tells people why. |

| Method | Effect |
|---|---|
| `app.reply(node_id, body, *, thread_id=None, anchor=None, submission_id=None)` | Replies in a thread. For a diff, `anchor` (`{"path", "side", "line"}`) starts a thread on that line. Pass `submission_id` to mark the receipt `answered`. |
| `app.set_status(submission_id, status, *, note=None)` | Moves the receipt forward only. `note` takes up to 500 characters. |
| `app.submissions(status=None)` | Lists receipts oldest first. Use `app.submissions(status="accepted")` for unread Sends, including after a restart. |
| `app.submission(submission_id)`, `app.thread(node_id, thread_id=None)` | Read one receipt or thread. |

### Add shortcuts to an app

Companion with a hardware keyboard supports one-key shortcuts and shows a legend.

```python
from blockether.vis import View, ui

app = View.attach(ui.app(
    "Triage the failures",
    ui.table("failures", columns=[ui.table.column("test", "Test"),
                                      ui.table.column("error", "Error")]),
    ui.button("rerun", label="Run again"),
    key="triage",
    shortcuts=[
        ui.app.shortcut("r", node_id="rerun", label="Run again"),
        ui.app.shortcut("n", "next-failure", label="Next failure"),
    ],
))
```

| Setting | Rule |
|---|---|
| `ui.app.shortcut(key, action=None, *, node_id=None, label=None)` | Pass exactly one of `action` and `node_id`. |
| `node_id` | Presses a button or selectable card and emits `activate`. Remove its shortcut first in the same patch before removing the node. |
| `action` | Emits `shortcut` with `event.action` and `event.key`. |
| `key` | One printable character from `!` to `~`, or `Enter`, `Space`, `Backspace`, `Delete`, `ArrowUp`, `ArrowDown`, `ArrowLeft`, `ArrowRight`, `Home`, `End`, `PageUp`, or `PageDown`. Case matters. `R` is Shift+r. Esc and Tab are reserved. |
| Limits | 32 distinct shortcut keys per app. `label` takes up to 40 characters. |
| `app.set_shortcuts([...])` | Replaces the list. Clear it with `app.set_shortcuts([])`. |


### Get the events of an app

| Mode | How to read events |
|---|---|
| Extension callback | `View.attach(app_declaration, on_event=callback)` calls `callback(event)` on change, submit, activate, select, shortcut, move, or edit, like `View.open(..., on_event=...)`. It runs in the app's session even after the tool returns. |
| `aio.View` | `await app.changed()`, then `await app.events()`. |
| Sandbox | `wait(app.changed())`, then `app.events()`. |
| Sync | `app.run(callback)` serves events until close, a `False` return, or Ctrl+C. Returns the event count. |

```python
def on_key(event):
    """Show the next failure for each press of n."""
    if event.type == "shortcut" and event.action == "next-failure":
        show_next_failure(app)

app.run(on_key)
```

### Tell the model what people see

App events go only to the code that opened the app. Use a note to share app or HTML page
state with the model.

```python
app.set_agent_note("Card 3 of 7 is open. Cards 1 and 2 are done.")
```

`app.set_agent_note(text)` replaces the note. Pass an empty string to clear it. Vis trims the
text and caps it at 4000 characters. Closed and archived apps omit notes.

The model reads `session["apps"]` entries with `id`, `kind` (`app` or `page`), `title`, and
`agent_note`. Vis sends updates on each user message or the next model step during a long
turn. [Set a note from HTML](#set-the-note-from-an-html-page).

### Write to the app log

The **Log** panel shows what ran and why it failed. Log completed, slow, and failed steps.

```python
app.log("Checks ran in 840 ms: 0 errors, 2 warnings")
app.log("The AI review failed", level="error", detail=trace)
```

`app.log(message, level="info", detail=None)` adds a timestamped entry. App logs require `ui.app`.
Levels are `debug`, `info`, `warn`, and `error`. Use `detail` for extra text such as a stack trace.
Vis keeps the newest 200 entries, trims messages, and drops blank details.

Messages over 2000 characters end in `…`. Details over 16000 keep the start and end with
`…` on its own line. If `on_event` raises, the SDK logs an `error` with the stack trace and keeps serving events.

### Set the note from an HTML page

Call `window.vis.setAgentNote(text)` in attached HTML. Check for the function first. Companion
runs it. The terminal opens the system viewer without `window.vis`.

```xml
<script>
  function showCard(number) {
    document.getElementById("card").textContent = "Card " + number;
    if (window.vis) {
      window.vis.setAgentNote("Card " + number + " of 7 is open.");
    }
  }
</script>
```

| Input or limit | Behavior |
|---|---|
| Nonstring | `TypeError` |
| Over 4000 characters | `RangeError` |
| Rapid calls | Companion waits briefly and saves them together. |
| Pages per session | Vis keeps notes from the 8 most recently updated pages. |

### Run an app from your own program

Use the same Python SDK `ui` components and `View` handle as an extension.

```python
from blockether.vis import Client, Session, View, ui


def run_app(url, token, session_id, handle_event):
    with Client.gateway(url, token=token, name="release-bot"):
        session = Session.get(session_id)
        app = View.attach(
            ui.app("Release checklist", ui.button("refresh", "Refresh"), key="release"),
            session=session,
        )
        app.run(handle_event)
```

The client name identifies the owner. Only the owner can change the app. Reopen with the
same `key` after restart to keep state. `on_event=callback` runs in the background until close.
The SDK handles errors internally, writes them to the [app log](#write-to-the-app-log), and keeps the app running.

In an `Agent(extensions=[...])` tool, `View.attach(ui.app(...))` uses the calling session and
extension name. [Run an app over HTTP](sessions-api.md#run-an-app-from-a-program).

### After a gateway restart

Vis saves app state. Until its owner listens again, presses, selections, input changes, and
shortcuts fail with `disconnected` and leave state intact. People can still save comments and
**Send**. Sends wait for the owner.

| Owner | Reconnect |
|---|---|
| Any | Reopen the same `key` as the same owner to get waiting Sends and new events. Other past events stay out of the queue. |
| Extension | Reopen on load. Extensions have no separate start hook. Declare a [session app](extension-api.md#session-apps) to show it before the extension runs. |
| Extension with [`on_reload`](#after-a-reload-of-your-extension) | Clients hide the disconnected label. Opening the app starts the session's Python sandbox and calls the hook. |
| Program with `on_event` | Waits for the gateway and reopens a keyed app automatically. Without a key, Vis logs an error and stops delivering events. |

### After a reload of your extension

`/reload` restarts the extension worker and leaves its apps open but disconnected.
Pass `on_reload` to reconnect before anyone opens the app.

```python
from blockether.vis import View, ui


def open_board():
    return View.attach(
        ui.app("Board", *nodes(), key="board"),
        on_event=on_event,
        on_reload=reopen,
    )

def reopen(app):
    open_board()
```

`on_reload` applies to one app. Without it, reopen the key, for example on the next tool call.
Use `on_reload=reopen if DEV else None` to reconnect only in development.

| Hook rule | Behavior |
|---|---|
| Function | Use a module-level function in the extension file or an importable module. A lambda or nested function raises `TypeError`. Vis saves the function name and finds it in the new code after the old worker exits. |
| Call | Vis calls the new function once per app disconnected by reload, in its session. The `app` dict has `key`, `view_id`, `session_id`, `session_root`, and `project_root`. |
| State | Read saved data first. Old globals are gone. Reopen the same `key` and pass `on_reload` again. |
| Scope | Requires a key and a Vis-loaded extension. SDK programs and `py3` raise `TypeError`. Vis skips closed apps. |
| Gateway restart | The Python sandbox is stopped. Opening the app starts it and calls the hook. The extension can reopen the app on its next call. |
| Active turn | Vis skips sandbox startup for the hook. Reopen the key to reconnect. |
| Hook failure | A missing function or other failure goes to the gateway log. The app stays disconnected. |

### Keep app data apart from its picture

Vis saves what people see and send. Save app data separately, for example in extension
[`state`](extension-api.md#durable-state). Write when data changes to avoid storing a picture
on every tick. On restart, load data and redraw the reopened app.

Vis replaces large app records with the latest view state and keeps all log lines.
The Asteroids example starts a new game with only the saved best score.

### Keep and end an app

- Use `View.list(placement="attachment", session=session)` and `View.get(view_id, session=session)`
  to read apps. [Sessions API](sessions-api.md#watch-live-views).
- In a later `py3` block, pass a row from `list_attachments()` to `attach(row)`.
- `app.close()` leaves the app readable and disables comments and Send.
- `app.archive()` ends it and moves it to the session's archive.
- Close or archive apps you no longer need. They keep the extension active even while the session is idle.

## Stay inside the limits

Use the node schema bounds that Vis checks.

`ui.limit.bound(node_type, field)` returns an item or character limit. For example,
`ui.limit.bound("diff", "threads")` returns 200. Unknown types or fields raise `ValueError`.
`ui.limit.fit(items, node_type, field)` returns `(kept, left)`. Show how many items were left out.

```python
threads, left = ui.limit.fit(all_threads, "diff", "threads")
label = f"{left} more not shown" if left else None
```

Vis replaces invalid nodes with error cards and keeps the others. A card names the node,
field, and rule without the value. It shows up to five problems and counts the rest.

`node diff /threads - the array has 201 items, the maximum is 200 (maxItems)`.

| Invalid node or field | Rule |
|---|---|
| `level` of `"3"` or key `is-disabled` | Vis does not convert values. It rejects unknown keys such as a key in kebab case. |
| `select` | Options must have distinct values. |
| `password` or `otp` with `default` | Secret inputs cannot have a default. |
| Node with a `validate` list | Pass `validate=` to the SDK builder instead. The SDK keeps the function and your extension runs it. |
| Container child that is not a map or has no ID | Vis shows the card on the container. |

Vis warns for each card, even outside apps. Apps also get an [`error` log](#write-to-the-app-log).
Vis drops shortcuts to cards and keeps the rest. Vis and the SDK each warn once per dropped shortcut.

The SDK checks views before sending. Vis rejects invalid views in full. The SDK raises
`RuntimeError` with the same error text.

| Invalid view | Rule |
|---|---|
| Title or nodes | The title must be present and nonblank. The view needs nodes. |
| Keys | Unknown and reserved keys such as `id` and `seq` are invalid. |
| Values | Use the correct type, finite numbers (excluding `NaN`), and a known `placement`. |
| Top-level nodes | Each must be a map with a unique ID. |
| Limits | Stay within the schema's node count and picture byte limit. |
| Shortcuts | Require `placement="attachment"`, unique keys, and existing, pressable targets. |

Vis rejects invalid patches in full. State stays intact and the SDK raises `RuntimeError` without an error card.

| Invalid patch | Rule |
|---|---|
| Op or key | Follow the schema for the node type. For example, `heading` has no `clear` op and `divider` rejects a `set` of `text`. |
| Target | Use an existing node. A missing `remove-node` target succeeds without a change. |
| `add-node` | `after` must name an existing node. |
| Node after an op | The changed node and the container after `add-node` or `remove-node` must be valid. Removing an only child fails. The first invalid op rejects the patch even if a later op would fix it. |
| View after final op | Follow view rules. For example, `add-node` can't leave two nodes with the same ID. |

## Testing a view

Bind `testing.LocalBackend` before opening the view to test updates and the receipt without a gateway.
Use `testing.assert_tree` to compare nested values.

```python
from blockether.vis import View, testing, ui

with testing.LocalBackend() as backend, backend.bind(session_id="view-test"):
    with View.open("Build", ui.status("status", "Queued")) as view:
        view["status"].set("Done", tone="ok")
        status = view.state()["nodes"][0]
        assert status["text"] == "Done"
        receipt = view.close(summary="Build complete")
        assert receipt["summary"] == "Build complete"
```

`testing.LiveRecorder` simulates button presses and table selection. `ops()` returns recorded
operations. Test a field's limit with one item too many.

```python
from blockether.vis import testing

for field, keyword, limit in testing.bounds("diff"):
    print(field, keyword, limit)
```

Save `recorder.view_json()` to check a view without Vis.

```bash
python -m blockether.vis.live_check view.json
```

The command prints one line for view faults and one per node with an error card.

| Exit code | Meaning |
|---|---|
| 0 | Valid view |
| 1 | Invalid view |
| 2 | Unreadable file, empty input, or invalid JSON |

- [Extending Vis](extending.md)
- [Components](components.md)
