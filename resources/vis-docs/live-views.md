# Live views

A live view shows a long operation as it runs, without a new chat message for each update.
For example, a CI tool can update a job table and a progress bar as jobs finish. Your extension
opens the view with `View.open(...)` and updates its logs and controls in the same place. You can
watch the view in the terminal or the Companion app, and stop an inline view from either app.

## When to use

- **Your tool waits for a CI run or a deployment that takes minutes.** Show the jobs as they
  finish, as [Watch a CI run](#watch-a-ci-run) does.
- **You want one dashboard for several builds.** Keep them in [one
  view](#monitor-a-fixed-build-set), not in one message for each update.
- **Errors get lost in a long log.** [Give each line a
  severity](#add-severity-to-streaming-output), so that failures stand out.
- **The person who watches must act or stop.** Add [buttons](#add-spinners-and-buttons), and handle
  the [interruption](#interruption) when the person stops the view.
- **Your extension needs a view that stays open between tool calls, such as a board.** Open it in
  the [side panel](#choose-a-placement).
- **People must review a change or answer you after your code returns.** Attach an [app](#apps).
- **You must know why your app failed or what it did.** Write to the [app
  log](#write-to-the-app-log).
- **Vis shows an error card in place of a node.** [Stay inside the
  limits](#stay-inside-the-limits), and [test the view](#testing-a-view) at its limits.
- **People must act in an app with single keys.** Add [shortcuts](#add-shortcuts-to-an-app).
- **Your program must show a moving 3D world, such as a game.** Draw a [scene](#draw-a-3d-scene).
- **You need to show the steps of a plan, with notes and pictures.** Draw a
  [board on a canvas](#draw-a-board-on-a-canvas).
- **People must plan work as issues in columns and move them.** Show a [board of
  issues](#track-issues-on-a-board).
- **The model must know what people do in an app or an HTML page.** Give it a
  [note](#tell-the-model-what-people-see).
- **Your own program, not an extension, must own an app.** [Run it from your
  program](#run-an-app-from-your-own-program).
- **The person must fill in values while the work runs.** [Collect input in the
  view](#collect-input-in-a-view).
- **Your own program must list, read, or interrupt live views.** Read [Sessions
  API](sessions-api.md#watch-live-views).

For the normal status of a tool, use [Activity
presentation](extension-api.md#activity-presentation). To ask a question and wait for the answer,
use a [form](human-input.md).

## Before you start

Open an inline view from a registered tool or a user command with a calling session, not during
registration. Open a [panel view](#choose-a-placement) from any extension callback, including
registration. If you stop a view, the external job can keep running.

## In the terminal

[![Vis live view showing CI run 42, one of three jobs complete and a job status table](assets/screenshots/live-running.png)](assets/screenshots/live-running.png)

Press **F3** to open **Live view controls**. Choose a control to expand a section, select a row,
or press a button.
Press Escape to [open the stop confirmation](#interruption).

[![Vis live view stop confirmation with an optional note for the agent](assets/screenshots/live-stop.png)](assets/screenshots/live-stop.png)

## Watch a CI run

You need the GitHub CLI, a signed-in account, and a working directory in the target repository.
Put the example in a trusted extension module. Register `watch_run` with `ext.tool` and call it
with the numeric Actions `run_id`. The function returns the view's receipt, not a GitHub run object.
For typed results and error handling, see the [GitHub extension](https://github.com/Blockether/vis/blob/main/.vis/extensions/gh.py).

```python
import json
import time
from concurrent.futures import wait

from blockether.vis import Bash, View, ui

TONES = {"": "running", "success": "ok", "skipped": "idle"}  # anything else is an error


def poll(run_id):
    if type(run_id) is not int or run_id <= 0:
        raise ValueError("Choose a positive integer run ID")
    result = Bash(f"gh run view {run_id} --json jobs,status,conclusion,url", timeout=60).wait()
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

GitHub can return a run before its job list is available. While the count is unknown, omit `total`, because
`total=0` is invalid. When jobs appear, set `done` and `total`. Update `total` if GitHub adds jobs.

## Monitor a fixed build set

If you know which builds to watch, use one synchronous tool and one view. The tool keeps each
build's last observation and reads at most two at a time. It does not start deployments,
schedule dependencies, or cancel remote jobs. The model does not need `bash`.

Implement `read_once(build, *, deadline, stop)` in your CI client. Vis does not supply this function.
Return `"running"`, `"succeeded"`, or `"failed"` for the specified environment and build ID.
Follow these rules in the reader:

- Use fixed IDs, not an alias such as "latest".
- Honor the absolute `time.monotonic()` deadline across connections, reads, retries, and pagination.
  Stop when the `threading.Event` named `stop` is set.
- Close responses, sockets, and per-request clients in `finally` or `with`.
- Make only read requests. Keep authentication in the trusted extension's configuration.
  Do not return credentials or raw exception messages.
- Do not call Vis from reader threads. Only the tool's calling thread owns and updates the view.

A socket read timeout does not bound the whole request. Python cannot force a running thread to
stop, so use a client with bounded operations and test its cleanup.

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

Put `monitor.py` and your CI client in the extension's [project environment](extension-development.md#prepare-the-project-environment).
Register the typed wrapper, not the function that takes the reader callback:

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

If a read reports a failed build or a request fails, the tool closes the view. It waits for the
remaining readers to finish their bounded cleanup before it returns.
`Future.cancel()` cannot kill a running request. Do not use `shutdown(wait=False)`, which leaves
work running after the return. The last observations do not change during cleanup. `unobserved`
means that the tool did not read a state, not that the build is running or successful.

The open view suspends the calling block's normal wall-time limit, not the request deadlines or
this tool's timeout. The model cannot call a second tool while the first call runs. Stop the
view from the UI or an independent SDK client. Monitoring ends when the tool returns and does
not resume after a worker or gateway restart.

Test success, a fast failure beside a slow read, request errors, and the overall timeout.
Test a stop during a wait and during an update. Check that the tool releases every thread
and response it owns. The [recipe tests](https://github.com/Blockether/vis/blob/main/packages/vis-agent/tests/test_monitor_recipe.py)
run the examples with controlled readers and `LiveRecorder`, not your CI service or credentials.

## Nodes

Declare each node once with an ID. `view[id]` gives you the methods for that node type:

| Builder | Shows | Verbs on `view[id]` |
| --- | --- | --- |
| `ui.status(id, text, tone=…, detail=…)` | Status text with an optional detail line | `.set(text, tone=, detail=, label=)` |
| `ui.progress(id, total=…)` | A bar | `.set(value=, done=, total=)` |
| `ui.stat(id, stats=[…])` | A strip of counters | `.set(stat_id, value_text, label, tone=)`, `.remove(*ids)`, `.clear()` |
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
| `ui.toggle(name, options)` | Joined choices | `.value`, `.set(value)`, `.set_label(label)` |
| `ui.scene(id, width, height, objects=[ui.scene.object(…)])` | A 3D world, which [each client draws](#draw-a-3d-scene) | `.put(object_id, **changes)`, `.mesh(mesh_id, vertices, faces)`, `.set(background=, fov=, is_wrapping=, tick_ms=)`, `.remove(*ids)`, `.clear()` |
| `ui.canvas(id, cards=[ui.canvas.card(…)])` | A [board with items and arrows](#draw-a-board-on-a-canvas) | `.card(id, title, **keys)`, `.shape(…)`, `.note(…)`, `.frame(…)`, `.text(…)`, `.put(*cards)`, `.focus(id, zoom=)`, `.fit()`, `.select(*ids)`, `.set(…)`, `.remove(*ids)`, `.clear()` |
| `ui.board(id, columns, issues)` | Columns of [issues that people move and change](#track-issues-on-a-board) | `.issue(id, title, column, **keys)`, `.put(*issues)`, `.move(id, column, index)`, `.apply(event)`, `.replace(issues)`, `.select(id)`, `.set(…)`, `.remove(*ids)`, `.clear()` |

`ui.output(...)` builds a `log` node. Python's `logging` writes to the engine log instead.

To keep a status detail, omit `detail`. To remove the line, pass `detail=""`:

```python
view["state"].set("Polling", detail="Waiting for jobs")
view["state"].set("Running")             # Keeps the detail.
view["state"].set("Complete", detail="")  # Clears the detail.
```

An update by ID adds an item or changes it in place. Log lines have no IDs, so each write appends.
`.clear()` removes the visible and saved lines.

With exactly one node of a type, you can call its method on the view. For example, call
`view.status(...)`, `view.progress(...)`, `view.write(...)`, or `view.row(...)`. To change the structure of an open
view, see [Layout and text](#layout-and-text).

### Read and search a log

Each log starts collapsed and opens or closes independently. Use `default_expanded=True` to open an active log by default. Patches
keep the reader's choice, but a completed receipt starts collapsed with its output intact.

When you open a log, both clients read back to the first line, including output from before they
attached. `window_lines` limits only the tail the model reads and the tail a client gets at attach.
One line reports a load in progress or a failed read. You can still search the saved record.

Expand the log. In the Companion app, enter a query and select **Search**. In the terminal, choose
**Search log** with **F3** or the pointer.

Search matches literal text without regard to case, even outside `window_lines` or in closed views.
Results use the original line numbers, start at 1, and come in pages of 200. The results stay the
same as new output arrives. Select **Refresh results** to run the search again. Search cannot find
lines after your code clears them.

- In the Companion app, press `/` from the output to focus search. Use **Clear search** or press
  Escape in the field to restore the output. If no log reader is available, the app searches only
  the loaded lines and says so. If a search request fails, the app shows an error.
- In the terminal, use an empty query to browse the record. Press Enter to open a full wrapped
  line, or Escape to cancel a read in progress.

The [Sessions API](sessions-api.md#watch-live-views) reads a log by node ID with `query`, `from`, and
`limit`. `from` is a match offset that starts at 0. An empty query matches all lines. The gateway
caps each page at the default log window size.

Pages contain `lines`, `line_numbers`, `matched`, and `total`. Styled pages also contain
`line_tones`, one per line. `null` means plain text.

### Add severity to streaming output

Set a tone with `view["log"].write(..., tone="error")`. A tone applies only to the lines in that
call. `ui.LogTone` accepts `"idle"`, `"running"`, `"ok"`, `"warn"`, and `"error"`. Omit `tone`
for plain text.

```python
from blockether.vis import View, ui

with View.open("Build output", ui.output("log", label="Build log")) as view:
    view["log"].write("10:42:00 INFO $ npm test")
    view["log"].write("10:42:01 WARN cache unavailable", tone="warn")
    view["log"].write("10:42:02 ERROR compiler failed", tone="error")
    view["log"].write("    at compile (src/build.ts:42:7)")
```

Keep severity in the text so that people do not need color to spot an error. Both clients use
their theme colors. Plain stderr, Markdown receipts, and the terminal search and full-line dialogs
show the text without color. Companion search results keep their colors. Completed receipts keep
the style and original line numbers.

Redact secrets before you call `write` or seed `lines`. The engine's redaction can miss secrets.
Styles do not split, hide, or replace text for redaction, search, or copy. HTML and URLs stay literal.

Use tones, not ANSI. Vis displays C0 and C1 controls except tab and newline as `\uXXXX` text.
For example, Escape shows as `\u001b`. Vis does not run cursor moves, OSC links, clipboard escapes,
or color escapes.

Pass one complete record line per `write` argument. Decode and join fragments before you redact
and append them. Append only new lines instead of clearing the log and resending it.

Vis keeps each batch's tone when it merges updates or loads earlier pages. Tones do not affect
`window_lines`, retention, or search pages. Use `ui.code(..., language=...)` for a separate snippet
in a known language, not for a mixed log.

On the wire, only a log `append` op accepts `tone`. Log snapshots can hold `line_tones`, one tone
or `null` per line. In Clojure, use `:tone` on a log append and `:line-tones` on a seeded log node.
The tone values do not accept CSS, arbitrary colors, HTML, or terminal commands.

### Add spinners and buttons

Choose `braille`, `dots`, `line`, or `pulse`. Set `is_active=False` to stop the spinner without
removing its text. Completed receipts do not animate. The Companion app respects reduced motion.

An accepted press increments the node's `clicks` by 1 and completes `view.changed()`. Read the
count with `view.state()`. Disabled buttons and completed receipts reject presses. If a network
request goes unconfirmed, check the state before you repeat an action with consequences.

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

Call `ui.heading(text)` or `ui.paragraph(text)` with one argument for a form decoration.
Pass an ID and text as two positional arguments for a live node.

### Group, select, and replace table rows

Set `order="insertion"` (the default), `"newest-first"`, or a map such as
`{"by": "duration", "dir": "desc"}`. Rows with the same `parent="tests"` share a group. Both clients
show the group name and row count. Keep the name stable and let Vis count.

Groups start collapsed unless you set `is_open=True` when they first appear. To name, color, or
sort a group, declare `ui.table.group("tests", label="Tests", tone="error", order=0)` in the table.
During the run, use `view["jobs"].group("tests", tone="error")`. Declarations merge by ID and update
only the supplied keys. Even a rename keeps the reader's choice to open or close the group.

Vis hides empty groups. Undeclared groups use their IDs as names and follow the declared groups,
in order of first row arrival.

Set `is_selectable=True` to allow row selection, then read the selection with `view.state()`.
Use `.replace(rows)` to set all rows at once and keep the selection on rows that remain.
Calling `.clear()` and then `.upsert(...)` loses the whole selection.

```python
view["chats"].replace([ui.table.row(chat.id, [chat.title, chat.category])
                       for chat in chats if chat.category == category])
```

To empty the table, pass an empty list. Vis rejects a list with more than `max_rows` rows.

### Draw a 3D scene

A `scene` node draws a small 3D world, such as a game board. Your Python code sends shapes,
positions, rotations, and colors. Neither client runs your code.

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

The scene uses these coordinates and limits:

- x points right, y points up, and z points toward you. The camera frames `(0, 0)` to
  `(width, height)` at `z=0`.
- `fov` sets the vertical field of view from 0 to 120 degrees. The default is 40. Use 0 for an
  orthographic view.
- `rx`, `ry`, and `rz` rotate an object in degrees, in x, y, then z order.
- Built-in meshes are `box`, `tetrahedron`, `octahedron`, `icosahedron`, `sphere`, and `cone`.
  The cone points along +y. Add a mesh with `ui.scene.mesh(mesh_id, vertices, faces)` or `.mesh(...)`.
  List each face's corners counterclockwise as seen from outside.
- One light shades each face. Set `is_emissive=True` to show the object's color without shading.
- A scene holds up to 32 custom meshes and 512 objects.

`.put(object_id, **changes)` adds an object or updates only the supplied keys. A new object needs
`mesh`. `.objects` gives you the current objects by ID. `.set(...)` changes `background`, `fov`,
`is_wrapping`, or `tick_ms`.

Send one update per tick. The Companion app draws with WebGL and moves each object to its new
position over `tick_ms`. With `is_wrapping=True`, motion continues smoothly across opposite edges.
To move an object without the transition, give it a new ID.

The terminal draws the same scene in true color, two pixels per `▀` character.

### Draw a board on a canvas

To show a release plan, put the build and its checks in a frame. Draw arrows between steps that
depend on each other. Give each item a unique ID so you can update it or point an arrow at it.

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

Open the app in the Companion app. The **Checks** frame appears inside **Release**, and the
**Artifact** arrow connects **Build** to **Ready?**.

In a terminal app, press `F4` to switch between list and map. You can also press `m` outside a
text field if the app does not use that key. For a board in a live view, open its transcript entry
before you press `F4`.

- To move the map, use the arrow keys or `h`, `j`, `k`, and `l`. Hold `Shift` with an arrow key
  to move one screen. Drag or turn the wheel to move. Hold `Shift` while you turn the wheel to
  move sideways, or swipe sideways on a touchpad.
- To zoom, press `+` or `-`. Hold `Ctrl` and turn the wheel to zoom at the pointer. Press `0` or
  `Home` to fit the board. Press `End` to return to the owner's view. If the titles do not fit,
  the overview shows dots.
- To focus an item, press `Tab` or `Shift+Tab`. In an app, press `Enter` to select the item or
  open its comment editor. To comment on a selectable item, press `Shift+Enter` if your terminal
  sends that key. Use the list to read all threads.
- If the owner locks the board, you cannot pan or zoom.

The Companion app and the terminal list render an item's `text` as Markdown, like a session
message. The terminal map shows a preview. Zoom in for more text, or use the list for formatting.

### Add a picture or recording to a canvas

Replace `release.png` with your PNG path, or pass image bytes to `ui.canvas.picture`. Describe the
image in `alt`, which cannot be blank. For a recording, supply an HTTP or HTTPS URL. The Companion
app loads the recording when you start playback.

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

Replace the sample URL with your recording's address. Set `kind="audio"` in `media` for sound.
Use `fit="contain"` to show the whole picture. The default, `cover`, fills the area and can crop
the edges. Canvas pictures count toward the view's picture byte limit.

### Move or update a canvas

In the Companion app, drag to move and pinch to zoom. With a mouse, hold Ctrl or Command and turn
the wheel. Use the controls to zoom in or out, show items at full size, or fit the board.
Double-click an item to center it at full size.

Call `.focus(item_id, zoom=)` to center an item, or `.fit()` to show the whole board. `zoom` ranges
from 0 to 4. Use 1 for full size or 0 to fit the focus. If a person moves the board, their view stays
in place until they press **Fit** or you send a different `zoom` or `focus`.

Call `.set(is_locked=True)` to lock the board. With `is_selectable=True`, read `.selected_ids` and
change the selection with `.select(*ids)`.

Add items with `.card(id, title, **keys)`, another item method, or `.put(*cards)`. If you add an
item with an existing ID, Vis replaces the whole item. Use `.remove(*ids)` to remove items and `.clear()` to remove them all.
Read `.cards` for the current items by ID.

### Comment on a canvas item

Open the board as an app. Use an item's comment control to start a thread, or open a thread to
reply. Write your comment. Press **Send** to send the drafts to the session.

As the owner, reply with `thread_id` from the receipt. If the thread is full or gone, use `item_id`
to start a new one on the same item. Read the threads with `canvas.threads`.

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

Resolve a thread with `canvas.resolve(thread_id)`. Pass `is_resolved=False` to reopen it. Both calls
keep the messages and draft. A `thread` patch with only `id` and `is_resolved` changes only resolution.

Give every item and thread a distinct ID. Call `canvas.remove(thread_id)` to remove a thread.
Deleting an item removes its threads. Replacing an item keeps them.

### Canvas options

A board holds 200 items and 100 threads at most. Each item takes up to 16 incoming arrows and 8
badges. A thread holds up to 50 messages. When a thread is full, you cannot save a new comment in it. Save a blank reply to include the
thread's messages in your next session message without a note.

If the thread fills after you save a reply, Send gives the reply to the app in its receipt.
The reply does not appear in the full thread. Answer in a new thread on the same item.

Canvas fields have these character limits:

| Characters | Fields |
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

Pass an item ID, `ui.canvas.edge(source_id, **keys)`, or a list of both to `after`. The arrow points
to the item with `after`. If the source is missing, the arrow appears when the source arrives.

| Arrow option | Values and effect |
|---|---|
| `label`, `tone`, `color` | Add a label or set the color. |
| `route` | `curve`, `straight`, or `elbow`. The default is `elbow`. An elbow uses right angles and tries to avoid items and other arrows. It may use a direct line if it cannot find a route. |
| `line` | Uses the same values as `border`. `none` orders the items without drawing an arrow. |
| `start_mark`, `end_mark` | `none`, `arrow`, `triangle`, `circle`, `diamond`, or `bar`. The defaults are `none` at the start and `arrow` at the end. |
| `is_active`, `animation` | Set `is_active=True` to animate the arrow. Choose `flow`, `dash`, `dot`, or `pulse`. The default is `flow`. |

### Track issues on a board

A board shows issues in columns. With `is_editable=True`, you can drag an issue to a new column or
position, or open it to edit. On a phone, hold the issue before you drag. You can also create and
delete issues.

```python
from blockether.vis import View, ui

board = ui.board(
    "sprint",
    [
        ui.board.column("todo", "To do"),
        ui.board.column("doing", "In progress", limit=3),
        ui.board.column("done", "Done", is_done=True),
    ],
    [
        ui.board.issue("i1", "Add the sign-in page", "todo", key="WEB-1", kind="story",
                       priority="high", assignee="ada", points=3, labels=["web"]),
        ui.board.issue("i2", "Fix the token refresh", "doing", key="WEB-2", kind="bug",
                       is_flagged=True),
    ],
    people=[ui.board.person("ada", "Ada Lovelace", color="#7c3aed")],
    is_editable=True,
)


def on_event(event):
    # A move is already done. An edit asks you to make the change.
    app["sprint"].apply(event, key_prefix="WEB")


app = View.attach(ui.app("Sprint", board), on_event=on_event)
```

The host moves an issue on drop and sends `move` with `item_id`, `column`, and `index`. On `edit`,
your code makes the change so it can assign a key or save the issue. `Board.apply(event)` handles
both events. An `edit` without `item_id` requests a new issue. With `is_removed`, delete `item_id`.

A column warns when its issue count exceeds `limit`. Clients sort by `rank`, then by order in
`issues`. The default rank is 0. After a move, each issue in the target column gets its position as its rank.

## Layout and text

Use [Layout](components.md#layout) to arrange nodes in rows, columns, or grids, or to frame related
nodes. Nested layouts use the space inside their parent.

`view.add(node)` appends a top-level node. With `after=`, it inserts a sibling after the named node:

```python
view.add(ui.flex("builds", ui.status("linux", "Queued")))
view.add(ui.status("macos", "Queued"), after="linux")  # Inside builds.
view.add(ui.status("summary", "Watching"), after="builds")  # Beside builds.
```

To add a child, pass an existing child's ID in `after=`. If the first child is not ready, wait to
add the container. Vis rejects empty containers. `view.drop(id)` removes a node and its children.

A [divider](components.md#divider) stays in the completed receipt unless you remove it with
`view.drop(id)`. The wire node is `{"id": "section-break", "type": "divider"}`.

Display text accepts inline Markdown, such as `` `code` ``, `**bold**`, `_italic_`, and links. Status text
wraps and is justified in its column. There is no general Markdown node. Each node type has its
own Markdown output. Vis does not run code blocks or log lines. Log controls show as visible
escapes and the rest of the output stays literal.

Vis redacts text that looks like a labeled credential, even in your own text. If a word before
`:` or `=` contains `token`, `password`, `secret`, `cookie`, or `otp`, Vis replaces the value with
`[REDACTED]`. For example, `Tokens: 5` becomes `Tokens: [REDACTED]`. Change the label to show the
value, as in `5 tokens left`.

## Updating

Use these methods to wait for input and send updates:

| Method | Behavior |
|---|---|
| `watch = view.changed()` | Returns a handle for the next unread state change, public event, or close. The result is `"changed"`, `"event"`, or `"closed"`. A stop returns `"closed"`. After the wait, read `view.state()` or drain `view.events()`. |
| Await `view.changed()` with `aio.View`, or call `concurrent.futures.wait([watch], timeout=seconds)` in sync code | A synchronous timeout does not cancel the handle. Wait again on the same handle. |
| `watch.cancel()` and `watch.result()` | Cancel a handle you no longer need. The view stays open. `watch.result()` does not wait, so read it after the watch completes. |
| `with view.batch(): ...` | Sends multiple node changes as one patch. |
| `View.open(..., flush_ms=…)` | Vis sends the first update at once and batches later updates within `flush_ms`. The default is 100 ms. A read or `view.close(...)` flushes pending updates. |

Waiting on a handle does not publish an update or an activity. Keep a separate poll interval for external
services. The CI example holds its five-second deadline even if a view event arrives early.

An open view suspends the calling block's normal wall-time limit. Set deadlines for external
requests and the whole task. Close the view when work ends. A view is not a durable worker.

## Interruption

Stop a view at any time with `Escape` in the terminal or **Interrupt** in the Companion app.
You can add a note. In the terminal, confirm with `Escape` or `Enter`, or press `Backspace` on
an empty line to continue the view.

- `view.is_interrupted` is true if the view ended without the extension closing it. The check
  makes at most one host call per batch interval.
- `view.is_from_human` is true if a person stopped the view. `view.note` holds their note or `None`.
- After a person stops a view, the agent step that opened it cannot open another live view.
  Vis adds the stop and note to that step's output for the agent.
- An update after the view ends raises `errors.ViewClosed` with the note, even if you skip the check.
- To stop your own view, call `view.close(reason="interrupted", summary="Stopped monitoring")`.
  The call does not kill threads or cancel remote jobs.
- From another client, use the [Sessions API](sessions-api.md#watch-live-views) action `interrupt`,
  not `cancel`. The producer still needs to check `view.is_interrupted` or catch `errors.ViewClosed`
  and release its resources.

## Closing

`view.close(reason=…, summary=…, error=…, artifact_id=…, selection_snapshots=…, model_result=…)`
returns `is_completed`, `reason`, `is_from_human`, `note`, the final state, and `summary`. Vis caps
the size of the model's view. Clients and saved artifacts keep the nested layout and current log window.

- `model_result` gives the model a string instead. Clients and the artifact still get the full
  state. If a person stops the view at the same time, the call returns the interruption result.
- A second close returns the first result. A context manager closes the view on exit with `failed`
  if an exception occurs.
- `selection_snapshots` saves extra states for selectable rows in the artifact. People can inspect
  them after the extension exits. The limit is 500 snapshots and 1 MiB.

## Choose a placement

`placement` controls where the view appears and when it closes.

| Placement | Where it shows | How long it stays |
| --- | --- | --- |
| `inline` (default) | In the transcript, under the step that opened it | Until its tool call or block ends |
| `session` | In the side panel of one session | Until the owner closes it |
| `attachment` | In the transcript and the attachments of the session, as an app | Until your code closes or archives it, also after a gateway restart |

Use a `key` for a persistent panel view. If the same extension opens the same key with `View.open`,
the new view replaces the old one.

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

- Open a panel view from a callback, such as a tool call, command, or registration. After that,
  extension threads can change, read, and close it.
- Use `session=` to pick the panel view's session.
- Vis saves the last state. After a gateway restart, the panel shows that state as stale.
  Reopen the view with the same key when the extension loads, or Vis closes it.
- A panel view is a tool, not a run. The Companion app does not show **Interrupt** for it.
  The extension closes the view.

For `attachment`, use `View.attach(ui.app(...))`. See [Apps](#apps).

## Collect input in a view

A live view takes the same [inputs](components.md#inputs) as a form. Each input keeps its `value`
while the view is open. Both clients show the same value.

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

User actions produce `ui.ViewEvent` values:

| `type` | When | Fields |
| --- | --- | --- |
| `change` | A person changes an input | `node_id` and `value`. A secret input gives only `is_set`. |
| `activate` | A person presses a button or a selectable card, or closes a dialog | `node_id` |
| `submit` | A person presses a button with `action="submit"` | `node_id` and a flat `values` map for the inputs in the button's scope |
| `select` | A person selects rows in a selectable table | `node_id` and `item_ids`, the IDs of the selected rows |

- `view.values()` returns current values by ID and omits secrets.
- `view.events()` drains new events without waiting. To wait, use `view.changed()` as described
  in [Updating](#updating).
- `view.on_event(callback)` runs `callback(event)` on the thread that calls `view.events()`.
  Use a synchronous `callback`. An awaitable return value causes an error.
- On a panel view, `View.open(..., on_event=callback)` gets events from the host. The extension
  callback runs in the view's session, so it can call `session.send` or `Session.create`.
- `view[id].value` reads an input. `view[id].set(value)` changes it.

A submit collects inputs in the nearest flex, grid, section, collapsible, or dialog that contains
the button. Without such a parent, it collects inputs from the whole view. Vis checks required inputs
and runs validators before it sends the event. An invalid value shows an error at the input and
leaves the view open. `password` and `otp` values stay out of transcripts, saved views, and logs.
The `submit` event provides a `vis-secret:` handle instead.

To check an input in your code, pass `validate=` as you would with `hitl.ask`:

```python
ui.plaintext("port", label="Port",
                 validate=lambda v: None if v.isdigit() else "Use digits only.")
```

Your validator takes the value, or the value and all values in the submit scope. Return `None`
for a valid value or return an error message. The validator runs in your process before Vis accepts
the submit.

In pull mode, `view.changed()` can run pending validators while it waits. `view.events()` can run
them too. Validation does not appear in public events.

If you add a validator to an open view without `on_event`, keep a readiness wait active or drain
events to answer requests.
If your code takes more than 5 seconds to reply, Vis rejects the submit. The button shows "The app did not answer. Try again."

To add an input with its validator, pass `validate=` to the builder and add the input with
`view.add(...)`. `view.drop(...)` removes both. After a restart, reopen the same key to restore
the validator.

## Side panel

Open the side panel where you use Vis:

- **Terminal.** Press Ctrl+X b p to open the panel or switch focus between it and the transcript.
  The panel docks on the right if the chat still has 60 columns. Otherwise, it covers the chat.
  See [Keyboard shortcuts](keyboard-shortcuts.md) for panel keys.
- **Companion app on a desktop or tablet.** The panel docks on the right. Drag its edge to resize it.
- **Companion app on a phone.** Tap the panel icon next to **Settings** to open it as a full page.

Each extension gets its own tab when several extensions have views in the panel.

## Apps

An app is a live view that stays open after your code returns. People can open it from the
transcript or the session's attachments. For example, they can comment on a diff or fill in a form
and send their work to you. Vis saves the app's state across gateway restarts.

### Use an app

- **Terminal.** Click the app row in the transcript, or press Ctrl+X a i and open the app there.
  Select a line and press Enter to write a comment. Press Ctrl+S to save it, then s to send. See the
  [app key list](keyboard-shortcuts.md#use-an-app).
- **Companion app.** Tap the app row in the transcript or open **Artifacts** from the session
  header. The sheet lists apps first.

Saved comments are drafts that both clients show, so you can start on one client and send from
the other. A Send posts the drafts as messages and includes input values. Vis keeps the newest 50
receipts per app. After a network error, Vis reuses the original receipt on retry only if it still
has that receipt.

Each draft change emits one `draft` event with `node_id` and `thread_id`, but no text. Read the text
from `app.state()`.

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

Set an `icon` such as `icon="review"` to identify the app in its menu and header. The Companion
app shows a picture. The terminal uses a text mark that needs no special font. The default is `app`.
To change the icon without losing state, reopen the same key with the new icon.

Choose one of these icon names:

- `app`, `review`, `code`, `terminal`, `files`, `search`, `git`, `branch`.
- `checklist`, `chart`, `dashboard`, `activity`, `calendar`, `clock`, `mail`, `chat`.
- `users`, `globe`, `database`, `cloud`, `server`, `shield`, `lock`, `key`.
- `settings`, `tools`, `rocket`, `flask`, `music`, `image`, `book`, `lightning`.

The header shows the icon, title, and a dot. The dot is green when connected and red when the app
is closed, archived, or waiting for its owner.

Pass up to eight controls with `header=[search, create]`. Each needs an ID and must be a button,
menu, toggle, status, badge, `plaintext` input, or `select` input. Header controls are smaller than
body controls. An input keeps its label as its accessible name and shows its placeholder if it has
one. An icon button shows its icon instead of its label. The terminal shows header nodes at the top.

### App builders

Use these builders and calls to open an app and show its content:

- `ui.app(title, *nodes, header=None, description=None, key=None, icon=None)` declares an app.
  It accepts live view [components](components.md), `ui.diff`, and `ui.thread`.
- `ui.diff(node_id, patch)` shows a unified diff with comments on individual lines.
  `old_revision` and `new_revision` name the compared versions.
- `children=[...]` adds buttons, [menus](components.md#menu), or [toggles](components.md#toggle)
  to the diff header. Use a menu for commands and a toggle for choices that should stay visible.
- `previews=[ui.diff.preview(path, node)]` puts a preview under the file header for `path` in the diff.
  Pass a `ui.image` or `ui.media` as `node`. A preview does not count as a view node, but its bytes
  count toward the view's limits. Call `set(previews=[...])` on the diff to change previews.
- `ui.thread(node_id)` shows one conversation.
- `ui.image(node_id, data_or_path, alt=..., label=None, before=None)` shows a PNG, JPEG, GIF, or
  WebP from bytes or a file. Vis reads the type and size from the bytes. Pass `before` to compare
  old and new pictures. The limit is 2 MiB per picture. To change one, drop the node and add a new one.
- `ui.media(node_id, source, alt=..., kind=None, label=None, before=None)` plays bytes, a file, or
  a web address. The supported formats are MP3, MP4, AAC, WAV, Ogg, FLAC, and WebM for audio,
  and MP4, WebM, and Ogg for video. Vis reads the type from bytes. For MP4 bytes and
  web addresses, pass `kind="audio"`
  or `kind="video"`. Pass `before` to play the old version too. The limits are 8 MiB per sound or
  video and 16 MiB per app.
- `View.attach(...)` opens an app and returns a `View` handle with `app.id`. If your extension
  already has an open app with that `key` in the same session, `View.attach` returns it with its
  state intact. Patch the app to change it.
- In `py3`, run `from blockether.vis import ui` and call `attach(ui.app(...))`.

### Answer a Send

Each Send emits one `submit` event. `event.submission_id` identifies the receipt. `event.comments`
contains the replies, each with `node_id`, `thread_id`, `message_id`, and `body`. A diff comment also
has `anchor`. For a full canvas thread, `message_id` identifies the comment in the receipt, not a
message in the thread.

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

The agent can leave an app open in `py3` without a wait loop. On submit, Vis sends the session a
short message with the app, receipt, and calls to read it, but not the comments. If the agent is
busy, Vis queues the message.

People see one of these receipt stages:

| Stage | Meaning |
| --- | --- |
| `accepted` | Vis saved the Send. |
| `delivered` | Your code read the event, or the agent's session got the message. |
| `processing` | Your code is processing the Send. |
| `answered` | Your code answered. |
| `failed` | Your code could not answer. `note` tells people why. |

- `app.reply(node_id, body, *, thread_id=None, anchor=None, submission_id=None)` replies in a thread.
  On a diff, `anchor` (`{"path", "side", "line"}`) starts a thread on that line. With
  `submission_id`, the reply advances that receipt to `answered`.
- `app.set_status(submission_id, status, *, note=None)` advances a receipt. It cannot move it back.
  `note` takes up to 500 characters.
- `app.submissions(status=None)` lists receipts oldest first. Use `app.submissions(status="accepted")`
  to find unread Sends, for example after a gateway restart.
- `app.submission(submission_id)` reads one receipt. `app.thread(node_id, thread_id=None)` reads one thread.

### Add shortcuts to an app

Shortcuts let people act with one key in the terminal or on a hardware keyboard in the Companion
app. The client shows the shortcut legend.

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

- `ui.app.shortcut(key, action=None, *, node_id=None, label=None)` declares a shortcut. Pass exactly
  one of `action` and `node_id`.
- `node_id` acts like a click on a button or selectable card and emits `activate` for that node.
- `action` emits `shortcut`, with its ID in `event.action` and the key in `event.key`.
- `key` takes one printable character from `!` to `~`, or `Enter`, `Space`, `Backspace`, `Delete`,
  `ArrowUp`, `ArrowDown`, `ArrowLeft`, `ArrowRight`, `Home`, `End`, `PageUp`, or `PageDown`.
  Letters are case-sensitive, so `R` is Shift+r. The client reserves Esc and Tab.
- An app takes up to 32 shortcuts with distinct keys. `label` takes up to 40 characters.
- `app.set_shortcuts([...])` replaces the list. `app.set_shortcuts([])` clears it.
- When you remove a node a shortcut presses, remove the shortcut first in the same patch.

If you do not declare shortcuts, the terminal assigns digits to tabs and letters from labels to
other buttons. The app's hint bar shows the keys. If you declare any shortcuts, the terminal
assigns none. See the [keys reserved by the terminal](keyboard-shortcuts.md#use-an-app).

### Get the events of an app

Choose how your code reads events:

- `View.attach(app_declaration, on_event=callback)` calls `callback(event)` on each change, submit,
  activate, select, shortcut, move, or edit, like `View.open(..., on_event=...)`. In an extension,
  the callback runs in the app's session, even after the tool returns.
- With `aio.View`, use `await app.changed()`, then `await app.events()`. In a sandbox block, use
  `wait(app.changed())`, then `app.events()`.
- In synchronous code, `app.run(callback)` serves events until the app closes, the callback returns
  `False`, or you press Ctrl+C. It returns the number of events served.

```python
def on_key(event):
    """Show the next failure for each press of n."""
    if event.type == "shortcut" and event.action == "next-failure":
        show_next_failure(app)

app.run(on_key)
```

### Tell the model what people see

App events go to the code that opened the app, not to the model. The model cannot see what you do
in an HTML page either. Use a short note to share the current state.

```python
app.set_agent_note("Card 3 of 7 is open. Cards 1 and 2 are done.")
```

Call `app.set_agent_note(text)` with the current state, not a history. Each call replaces the note.
Pass an empty string to remove it. Vis trims the note and limits it to 4000 characters. Closed and
archived apps do not report notes.

The model reads `session["apps"]`. Each entry has `id`, `kind` (`app` or `page`), `title`, and
`agent_note`. Vis sends the latest notes with each new user message. During a long turn, the
model sees a changed note at its next step. An HTML page [sets its own note](#set-the-note-from-an-html-page).

### Write to the app log

The app's **Log** panel shows what the app did and why it failed. Log each step that ends, takes
a long time, or fails.

```python
app.log("Checks ran in 840 ms: 0 errors, 2 warnings")
app.log("The AI review failed", level="error", detail=trace)
```

`app.log(message, level="info", detail=None)` writes an entry with a timestamp. Choose `debug`,
`info`, `warn`, or `error`. Use `detail` for extra text, such as a stack trace. Vis keeps the
newest 200 entries, trims messages, and drops blank details.

Vis truncates messages longer than 2000 characters and adds `…`. For details over 16000
characters, Vis keeps the start and end with `…` on a line between them. If `on_event` raises,
the SDK logs an `error` with the stack trace. The error does not propagate, and events continue.
Only a view built with `ui.app` has an app log.

### Set the note from an HTML page

To share the state of an attached HTML page, call `window.vis.setAgentNote(text)` in the page.
Only the Companion app runs the script. The terminal opens the page in the system viewer without
`window.vis`, so check for the function first:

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

`window.vis.setAgentNote` accepts strings up to 4000 characters. A non-string raises `TypeError`.
A longer string raises `RangeError`. The Companion app waits briefly before saving, so calls in
quick succession result in one save. For each session, Vis keeps notes from the 8 pages that updated their notes most recently.

### Run an app from your own program

Your program can own an app through the Python SDK. Use the same `ui` components and `View` handle
as in an extension.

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

The client name identifies your program. Only the owner can change the app. With `key`, a restarted
program can reopen the same app with its state intact.

`on_event=callback` runs on a background thread until the app closes. Callback errors go to the
[app log](#write-to-the-app-log) without interrupting the app or propagating to your program.

Inside an `Agent(extensions=[...])` tool, `View.attach(ui.app(...))` opens the app in the calling
session under the extension's name. To do the same over HTTP, see [Run an app from a program](sessions-api.md#run-an-app-from-a-program).

### After a gateway restart

Clients show extension and program apps as disconnected until their owners listen again. Vis keeps
the app's state. While disconnected, presses, selections, input changes, and shortcuts fail with
`disconnected` without changing the app. You can still save comments and Send. Sends wait for the owner.

- To reconnect, reopen the same `key` as the same owner. The owner gets the waiting Sends and new
  events, not old events.
- An extension has no separate start hook. Reopen its apps by key when it loads. To show one
  before the extension runs in a session, declare a [session app](extension-api.md#session-apps).
- The clients do not label an app disconnected if it can reconnect through its
  [`on_reload` hook](#after-a-reload-of-your-extension). When you open it, Vis starts the session's
  Python sandbox and calls the hook.
- A program with `on_event` waits for the gateway and reopens a keyed app automatically. If the
  app has no key, Vis logs an error and stops delivering its events.



### After a reload of your extension

`/reload` restarts the extension worker. Its apps stay open but show as disconnected, as after a
gateway restart. To reconnect an app without waiting for someone to open it, pass `on_reload`:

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

`on_reload` applies to one app, like `on_event`. Without the hook, the app stays disconnected until
the extension reopens its key, for example on the next tool call. To reconnect only in development,
pass `on_reload=reopen if DEV else None`.

- Use a module-level function in the extension file or an importable module. A lambda or nested
  function raises `TypeError`. The old process exits, so Vis saves the function name and finds it
  in the new code.
- Vis runs the new function once per app that the reload disconnected, in that app's session.
  The `app` dict holds `key`, `view_id`, `session_id`, `workspace_root`, and `project_root`.
- Read your data first because the old worker's globals are gone. Reopen the same `key` and pass
  `on_reload` again.
- The hook needs a `key` and an extension that Vis loads. In an SDK program or `py3`, the hook
  raises `TypeError`. Vis skips an app that a person closed.
- After a gateway restart, the session's Python sandbox is not running. Vis starts it and calls
  the hook when someone opens the app, or your extension can reopen the app on its next call.
- While a session turn runs, Vis does not start the sandbox for the hook. The app stays
  disconnected until the extension opens its key again.
- If the hook fails, Vis writes to the gateway log and leaves the app disconnected. For example,
  the saved function name might be absent from the new code.

### Keep app data apart from its picture

Vis saves what people see and send, not your app's data. To make data survive a restart, keep it
in your own store, such as extension [`state`](extension-api.md#durable-state). Write data when it
changes, not on each tick, or a game can fill the store with pictures. After a restart, load your
data, redraw the view, and update the app you reopened.

When the app record grows large, Vis replaces it with the latest view state. A log node keeps
every line. The Asteroids example app saves only the best score, so a restart starts a
new game with that score.

### Keep and end an app

- To read apps from a program, use `View.list(placement="attachment", session=session)` and
  `View.get(view_id, session=session)`. See [Sessions API](sessions-api.md#watch-live-views).
- In a later `py3` block, use `attach(row)` with the app row from `list_attachments()`.
- `app.close()` ends the app. People can read it but cannot comment or send.
- `app.archive()` ends the app and moves it to the session's archived list.
- An open app keeps its extension active even while the session is idle. Close or archive an
  app when you no longer need it.

## Stay inside the limits

Vis checks each view against its node schemas. Read limits from the schema so your code stays in
sync with Vis:

- `ui.limit.bound(node_type, field)` returns a field's item or character limit. For a `diff` node,
  `ui.limit.bound("diff", "threads")` returns 200. An unknown type or field raises `ValueError`.
- `ui.limit.fit(items, node_type, field)` returns the items that fit and the count of items
  that do not, as `(kept, left)`. Tell the reader what you left out.

```python
threads, left = ui.limit.fit(all_threads, "diff", "threads")
label = f"{left} more not shown" if left else None
```

If a node breaks its rules, Vis keeps the other nodes and shows an error card in its place.
For example, `node diff /threads - the array has 201 items, the maximum is 200 (maxItems)` names
the node, field, and rule without showing the field's value. A card shows up to five problems,
then counts the rest.

| Invalid node or field | Rule |
|---|---|
| `level` of `"3"` or key `is-disabled` | Vis does not convert values. It rejects unknown keys such as a key in kebab case. |
| `select` | Options must have distinct values. |
| `password` or `otp` with `default` | Secret inputs cannot have a default. |
| Node with a `validate` list | Pass `validate=` to the SDK builder instead. The SDK keeps the function and your extension runs it. |
| Container child that is not a map or has no ID | Vis shows the card on the container. |

Vis logs a warning for each card, even outside an app. An app also gets an `error` in its
[app log](#write-to-the-app-log). Vis drops shortcuts that point to an error card. Vis and the SDK
each log one warning per dropped shortcut. Other shortcuts keep working.

The SDK checks the view before sending it. If the view itself is invalid, Vis refuses the whole
view and the SDK raises `RuntimeError` with the same error text. A view is invalid when:

- Its title is missing or blank, or it has no nodes.
- A view key is unknown or reserved for Vis, such as `id` or `seq`.
- A view value has the wrong type, contains a nonfinite number such as `NaN`, or uses an unknown
  `placement`.
- A top-level node is not a map or has no ID, or two nodes share an ID.
- The view exceeds the schema's node count or picture byte limit.
- The view has `shortcuts` but its `placement` is not `attachment`.
- Two shortcuts share a key, or a shortcut points to a missing node or one you cannot press.

Vis also refuses the whole patch in these cases:

- An op breaks the schema, or the node type rejects the op or one of its keys. For example, a
  `heading` has no `clear` op, and a `divider` does not accept a `set` of `text`.
- An op targets a missing node. The exception is `remove-node`, which succeeds without a change.
- An `add-node` names a missing `after` node.
- An op leaves a node invalid. Vis checks the changed node and checks its container after
  `add-node` or `remove-node`. For example, you cannot remove a container's only child. The first
  invalid op rejects the patch, even if a later op would fix it.
- The view fails a view rule after the last op. For example, `add-node` gives two nodes the same ID.

If Vis rejects a patch, the view stays unchanged and the SDK raises `RuntimeError`. A patch does
not produce an error card.

## Testing a view

Use `testing.LocalBackend` to test updates and the receipt without a gateway. Bind the SDK before
you open the view. Check the node tree with `testing.assert_tree`:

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

Use `testing.LiveRecorder` to simulate button presses or table selection. `ops()` returns recorded
operations, and `testing.assert_tree` compares nested values. To test a field's limit, give it one
too many items:

```python
from blockether.vis import testing

for field, keyword, limit in testing.bounds("diff"):
    print(field, keyword, limit)
```

To check a saved view without Vis, write `recorder.view_json()` to a file and run:

```bash
python -m blockether.vis.live_check view.json
```

The command prints a line for view faults and a line per node with an error card. It exits with
0 for a valid view or 1 for an invalid view. It exits with 2 if the file cannot be read, the
input is empty, or the input is not JSON.

## See also

- To write the extension that opens a view, read [Extending Vis](extending.md).
- To ask questions with the same components, read [Forms and user input](human-input.md).
- To look up a component and its builder, read [Components](components.md).
- To use an app in the terminal, read [Keyboard shortcuts](keyboard-shortcuts.md#use-an-app).
- To list, read, and interrupt live views from a program, read [Sessions API](sessions-api.md#watch-live-views).
