# Python sandbox

The CPython sandbox runs the agent's Python code and tools and starts Bash commands. It has its own
[packages](#packages). Turn on the [process jail](jail.md) to limit access.

## Running Python

Install Python 3.12 or newer on the gateway machine. Vis uses that Python; it does not ship CPython.
See [which Python Vis uses](configuration.md#python-interpreter) to choose one and check it with
`vis-agent doctor`.

Each session has its own state. Trusted extensions use a separate namespace. The agent finds
functions such as `grep`, `ls`, and `bash` with `apropos` and reads their docs with `doc`.

### Unbalanced quotes and brackets

Vis tries to repair unmatched quotes or brackets, literal f-string braces, and invalid backslash
escapes. If the code parses, Vis runs it, marks it repaired, and prints the original error and each
fix first. Otherwise, it skips the block and reports Python's error and the first bad character and
line.

### File edits and formatting

Writes take effect immediately, even if the block later fails. Vis leaves Python and Clojure
files as written. Call `py.check()` to check Python files. Use `py.format`
to change layout.

### Project language tools

Use the project language prefix for checks, tests, formatters and REPLs.

```python
print(await py.repl_status())
result = await py.run_tests(paths="tests/test_parser.py", keyword="adds")
print(result.is_passed)
```

Use named arguments. Pick `py` for Python, `js` for JavaScript and TypeScript,
`rs` for Rust or `clj` for Clojure. See `await doc("py.run_tests")` for pytest options.

One `check` call covers types and lint together:

- `js.check` runs the TypeScript compiler, Oxlint or ESLint, Biome and the `typecheck`
  and `lint` scripts of `package.json`. The linter gets the arguments of the `lint`
  script. Without that script, a project that has both linters uses Oxlint. A script
  that can change files does not run. `lint=False` checks only types.
- `rs.check` runs Clippy, which also does the work of `cargo check`. It covers tests,
  examples and benches. `package` takes one crate or a list. It builds in `checks` inside
  the Cargo target directory, so it does not wait for a build or a test run.
- `py.check` runs Ruff and the type checker of the project: Pyright, mypy or ty.
  Without a type checker only Ruff runs.
- `clj.check` runs clj-kondo and the Clojure compiler.

The first line of the result names what ran, for example `Checked by tsc + npm run lint`.
Errors come first, then warnings. Repeats of one finding share a row. A warning
`check/coverage` names a check that the project expects and that did not run.

`run_tests(coverage=True)` also measures coverage, in each language. The result shows the share of
lines that ran and the files with the largest gaps: lines that never ran, and lines that ran in
part. `result.coverage` has all files. If there is no coverage, the tests still run and the result
says why.

The result also names the source files that the run did not measure. The share leaves them out, so a
high share does not mean that all files have tests. With `paths` or `keyword`, the result says that
only the selected tests count.

- `py` needs coverage.py, and Vis can install it.
- Vitest needs `@vitest/coverage-v8` or `@vitest/coverage-istanbul` in the project. Jest, Bun and
  Node measure on their own. Bun counts no branches.
- Rust needs the rustup component `llvm-tools`. Vis installs it when the session may write to the
  folder of rustup. The first run builds the packages of the workspace once more. Before Rust 1.91,
  it also builds the dependencies again. Only a nightly Rust counts branches. A stable one shows
  the parts of a line that never ran.

`format` writes the files you name in `paths`. Without `paths`, `rs.format(dry=True)`,
`py.format(dry=True)` and `clj.format(dry=True)` check the whole project, like
`cargo fmt --check`. `rs.format` also shows the lines that would change.

Use `paths` to select tests and `keyword` to filter their names. For Rust, choose a
target root such as `src/lib.rs` or `tests/parser.rs` from the `test_paths` in
`await rs.workspace()`. Give paths relative to `cwd`, all from one
package. A keyword alone still lets Cargo build the package's default test targets.
`is_passed` reports the test verdict. Vis does not track file changes during the run.

At a Python project root, the first `await py.repl_eval(code="import parser")`
starts the REPL without installing packages. After stopping it, call
`await py.repl_start()` to start it again.
After editing a loaded Python module, call `await py.repl_refresh(modules="parser")`.
For Clojure, call `await clj.repl_refresh(namespaces=["app.parser"])`.
List dependencies first. The REPL keeps its state, so existing bindings may still
refer to old code.

For Rust, `await rs.repl_refresh(restart=True)` discards the live
bindings. Each Rust REPL builds its own dependencies. Project checks and tests share
the project's Cargo target directory.

## Sandbox state after a restart

Import a library or define a helper once. Blocks and turns share a namespace while the worker
is alive. The gateway keeps up to eight idle workers. After 30 idle minutes, a worker expires.
See [resource limits](gateway-service.md#resource-limits) to change the timeout.

A gateway restart, `/reload`, or eviction starts a fresh worker on the next call. Vis restores
each variable that `pickle` can save, such as numbers, collections, dates and paths. It also restores
imports, plain functions, dataclasses, namedtuples and simple classes. Open files, running tasks,
generators, lambdas and decorated functions live only in the worker. If a name is not defined, set it
again. One pickled value can have 1 MiB, and all of them 4 MiB. Vis does not save a larger value. If
not all values fit, the ones that you set last stay.

## Experiment with extension declarations

Use `py3` to try declarations or inspect types from the bundled `blockether.vis`, with no
`vis-agent` install.

```python
import inspect

from blockether.vis import Extension, activity

print(inspect.signature(activity.ActivityProgress))
print(activity.ActivityProgress("Inspect SDK", value=1, total=2).to_wire())

ext = Extension("greeting-example", description="Greet one person.", alias="greet")


@ext.tool
async def greet(name: str) -> str:
    """Greet one person."""
    return "Hello, " + name


print(inspect.signature(greet))
```

Imports keep the same file, process, and network limits. A `py3` declaration is a test without
registration or host or client bindings. [Load the extension](extending.md) to test host operations
in its own process. For another interpreter, use the [Python SDK](python-sdk.md).

## Reading tool results

Python gets the full result. The next model request sees only what you print, so save large results
and print the fields you need.

Read the session ID with `ctx["session"]["id"]` and the current block with `ctx["scope"]`. Tool result maps support keys and attributes at any depth. For example, `r["status"]` and
`r.status` read the same field. `apropos(pattern)` returns `(type, name, body)` records with
attribute access, indexing, and `doc(row)`. Printing shows one row per symbol.

Extension results expose read-only public fields. A `PageList` result has `r.results`,
`r["results"]`, and `r.total` without the original methods.

| To | Use |
| --- | --- |
| Read fields | `r.get("total")`, `r.keys()`, `r.items()`, `r.values()` |
| Encode nested records as JSON | `json.dumps(r)` with optional `default=` |
| Make a mutable dictionary | `dict(r)`, `r \| other`, `r.copy()` |
| Compare fields across record classes or with a dictionary | Equality |
| Read a field named like a dictionary method | `r["items"]`. `r.items` is the method. |
| Find valid fields | **Model schemas** in `doc(tool)`, or the error for a missing field, e.g. `KeyError` for `r["methods"]` or `AttributeError` for `r.methods` |
| Read a [field-backed sequence](extension-api.md#field-backed-sequences) | Iteration, `len(r)`, `r[0]`, and `x in r` use rows. Empty sequences are false. `json.dump(r, file)` then writes `{}`. Use `file.write(json.dumps(r))`. |
| Iterate other records | Iteration yields field names. |

| [Session lookup](extension-api.md#find-and-read-sessions) | Result |
| --- | --- |
| `read_session()` | Index of turns, iterations, blocks and logs |
| `read_session(turn=N)` or `from_turn=A, to_turn=B` | The same for those turns |
| `read_session(search="words")` | Matching lines with their turn, iteration and block |
| `await x.read()` | The whole text of a handle: `request`, `answer`, `code`, `stdout`, `error`, a log |
| `list_sessions(search=...)` | Other sessions |

Pass a copied session reference directly, for example
`read_session("vis_session_id#<uuid>", turn=1)`. Agents and subagents can read saved sessions on this gateway.

## Host Tasks

Calling a Task-enabled function starts work on the host. Save and await it to read the result, which
you can read again. Check `doc(name)` for return types. Bash gives a [process handle](#bash-results).

Host Tasks belong to the session and can outlast their block or turn. Ordinary Python coroutines
stay in their block. In any block, even after folding, `asyncio.all_tasks()` lists running host
Tasks, host Tasks with unread results, and current Python Tasks.

A Task notice shows an ID such as `t3` at the start of its default name. If you rename it, keep the
handle or search by its new name.

```python
[t] = [t for t in asyncio.all_tasks() if t.get_name().split(" ", 1)[0] == "t3"]
result = await t
```

| To | Use |
| --- | --- |
| Check whether a Task ended | `done()`. Read `result()` or `exception()` only after it ends. |
| Read subagent state without waiting | `child.record()` |
| Request cancellation | `task.cancel()` or **Background**. Await the result or `asyncio.CancelledError`. For Bash, use `await sh.cancel()`. |
| Stop the active block | **Stop** interrupts the block and requests cancellation of owned Tasks it awaits. Background and observed Tasks keep running. Stopping a live view can return a normal result. |
| Watch with a timeout | `await asyncio.wait(tasks, timeout=seconds)` returns `(done, pending)` without cancelling. `concurrent.futures.wait(tasks, timeout=seconds)` also blocks the caller's thread. |
| Set a time limit | `await asyncio.wait_for(task, seconds)` requests cancellation of owned Tasks on timeout. It raises `TimeoutError` if cancellation ends the Task, or returns its result if it finishes. Observed Tasks raise `TimeoutError` without cancellation. |
| Protect a Task from cancellation of its wait | `asyncio.shield(task)`. Direct cancellation still works. |

Python-only reloads keep host Tasks. Policy changes that retire the worker, session closure, and
worker loss can cancel them. `asyncio.create_task(task)` returns the same Task. `asyncio.gather`,
`asyncio.as_completed`, and `asyncio.TaskGroup` accept host Tasks.

For Council, put `watch = council.changed()` in the wait with `return_when=asyncio.FIRST_COMPLETED`. Reuse it if a child finishes first. Cancel it with `watch.cancel()` when done. An open request
completes the watch at once. Pass its cursor as `after` on the next watch. A ping to this session
also completes it: the batch lists it in `pings`, and the next model call does not show it again.

Awaiting a detachable Task can return the Task itself. Answer the open request and await it again.
The Task and its live views can keep running.

### Bash results

On macOS and Linux, `bash` waits up to 10 seconds and returns a shell task.
On Windows use `powershell` and `powershell.wait`. A running task has `returncode=None`.
Set `wait=0` to return at once or `wait=None` to wait without a time limit.

**Send now** ends the wait, not the command. This also applies to `sh.wait()` and
`bash.wait()` in either mode. If tasks are pending, leave the block to read the
message. Wait on the same tasks later.

```python
print(await bash("git status --short"))

sh = await bash("cargo test")
print("\n".join(line for line in sh.stdout.splitlines() if "FAILED" in line))
```

A print shows the whole stdout, as `grep` and `show` print their text. After it comes
`[stderr]`, if the command wrote any. The last line says how the command ended, if it failed,
still runs or wrote nothing. When a command works, the print keeps 20 lines of stderr and names
the rest. To show less, filter the text, as in the second example.

```python
sh = await bash("python -m pytest", wait=0)
done, pending = await bash.wait([sh], timeout=2)
if pending:
    print(sh.stdout[-2000:])
    await sh.wait()
```

Pass 1 to 64 tasks. The default mode waits for the first exit. Use `mode="all"` for all exits.
A wait timeout leaves the command running. A command timeout such as
`await bash("make", timeout=60)` stops it after 60 seconds.

| To | Use |
| --- | --- |
| Read the output | `sh.stdout` and `sh.stderr` are the whole text so far, also while the command runs. Over 16 MB, each keeps its first 4 MB and last 12 MB and says how much it leaves out. |
| Find a long log | Over 1 MiB of output, a print of `sh` names the size and the file of the whole log. |
| Read current state | `await sh.snapshot()` returns a dict without the output. Live reads omit `timed_out` and `timeout_ms`. |
| Read the last 50 lines | `sh.stdout.splitlines()[-50:]` |
| Read a long text in parts | `sh.stdout[8000:16000]`. When Vis cuts a print, it gives the character where the cut starts and how many characters are left out. |
| Stop the command | `await sh.cancel()` |
| Give the command input | `stdin="text"` or `stdin=b"bytes"`. The pipe closes after those bytes by default. Use `stdin_open=True` and `await sh.send(text, eof=True)` to write later. |
| Run on a terminal | `tty=True` gives a terminal of 40 rows by 120 columns. Type with `await sh.send(text)`. |
| Pass words to the command | `args=["a b", "$HOME"]`. Bash gets them as `"$@"`, PowerShell as single-quoted literals. |
| Check for terminal input | On Linux with `tty=True`, read `(await sh.snapshot())["waiting_for_input"]`. On macOS it is false. |
| Read an idle-process note | `(await sh.snapshot())["note"]` needs no output and less than one second of process-tree CPU over at least 30 seconds. |

`subprocess.run` returns a `CompletedProcess` if the command exits before **Send now** or the 10-second limit.
If it keeps running, you get a shell task. Call `await sh.wait()` to finish it.
Pass `timeout=None` to block until exit. A numeric `timeout` stops the process and raises
`TimeoutExpired` on expiry. With `shell=False`, pass a list of literal arguments.

Use `await doc("bash")` and `await doc("bash.wait")` for the signatures.

With `stdin_open=True`, `await sh.send(text)` writes exactly the text you give it.
Include `\n` for a newline. Use `await sh.send("", eof=True)` to close the pipe.
Another send fails once the pipe is closed.

`ctx["shells"]` includes every active shell by ID at the start of each block, even in its
first 30 seconds. `uptime_ms` and `idle_ms` are milliseconds, rounded down to 30-second steps.
`new_bytes` counts the output bytes that the agent has not read. A shell snapshot reports exact `idle_ms`.

The prompt shows shells after 30 seconds. It lists the 16 newest qualifying shells and
counts the rest. `ctx["shells"]` has no `_more` key. When a long shell exits, Vis reports
its ID and exit code when known.
The prompt reports idle time at 30, 60, 120, 300, 600 and 1800 seconds.

`await bash.list()` returns task IDs. Use `await bash.list(status="running", summary=True, limit=5)`
for up to five records with `id`, `status`, `started_at` and `exit`. Vis filters by `status`
(`running` or `finished`) before skipping `offset` matches (default 0). If set, `limit` must
be a positive integer.
Use `sh = await bash.get("t307")` to recover a task in this session, with its output.
`await bash.remove("t307")` deletes a finished task and its log. It refuses live tasks.

## What the sandbox may do

The [jail](jail.md) defaults to off. Then code has your account's file and network access, and
`ctx["access"]["jailed"]` is `false`. Host functions always check permissions. Jail rules
also cover imports.

| Capability | Policy |
| --- | --- |
| Filesystem | The jail limits I/O to allowed roots. |
| `subprocess`, `os.system`, `os.popen` | The gateway runs them under the same policy as the shell. They raise if shell access is off. |
| `ctypes` and foreign libraries | The jail refuses them. |
| HTTP clients | The jail routes them through gateway policy and network filters. |
| Raw sockets | The jail checks socket access. |
| Threads | Always limited per process. A new thread at the limit raises `RuntimeError`. |
| Wall-clock time | Blocks always have a timeout, except while a live view is open. |

## Packages

Missing packages raise `ModuleNotFoundError` on import. Install packages explicitly.

Extension packages use their own environment. Their dependencies are not added to `py3`.
See [project environments](configuration.md#python-extension-environment) for the Python REPL and
pytest. To run Python with session tools and no model, use
[`client.routes.post_session_run`](sessions-api.md#operations).

### Editable projects

A locked uv project can install its package and local dependencies as editable. Its `.pth` files or
import hooks point to the checkout. After editing Python, run `/reload` to refresh imports and tools
without sync or restart. Sync after dependency or packaging changes.
[Editable-project guide](extension-development.md)

Imports can stay stale until reload, and running calls can keep old bindings. Native libraries don't
reload. Keep sources inside allowed roots. Installation grants no access. Check the import with
`print(package.__file__)`.

## Attachments

`attach(...)` adds a file to the reply and returns its descriptor. An existing name gets a new
version. The functions need no import.

```python
await attach(report.encode("utf-8"), filename="IMPLEMENTATION-search.md", kind="doc",
             media_type="text/markdown")
```

- The source is a path, bytes, a Matplotlib figure or a Pillow image. Bytes, figures and images
  can have 786,000 bytes. Save a larger one to a file and attach the path.
- The options are `filename`, `kind`, `media_type`, `label` (a caption) and `audience` (`both`,
  `user` or `model`).

Find or use attachments by name or ID with `await list_attachments()`, `await get_attachment(...)`,
`await read_attachment(...)` and `await show_attachment(...)`.

### Open an app

`app.open` shows an app that stays open after the block. A session has no Vis SDK, so give the view as
a map. [App components and Send](live-views.md#apps)

```python
opened = await app.open({
    "title": "Review", "placement": "attachment",
    "nodes": [{"id": "go", "type": "button", "label": "Go"}],
})
view_id, seen = opened["view_id"], {"after": opened["events_cursor"], "after_seq": opened["view"]["seq"]}
await app.operation(view_id, "watch", seen)
page = await app.operation(view_id, "events", {"after": seen["after"]})
```

`watch` returns when the person or the view changes, on a new message, or after 30 seconds. `events`
returns the new events and the next `cursor`. `patch` changes the app and `close` ends it. A later
block can use the same `view_id`.

### Visualize in Companion

Use `await visualize(html, name="hours")` to show an interactive preview in chat.
The gateway provides this tool to the session. It needs no MCP server.

```python
chart = """<label>Hours <input type="range" min="1" max="8" value="3"
  oninput="this.nextElementSibling.value = this.value * 60 + ' min'">
  <output>180 min</output></label>"""
await visualize(chart, name="hours")
```

Pass HTML as text. Keep CSS, scripts and data in the fragment. The frame blocks
external resources. Use the expand icon for a larger view with fresh state.
The optional name defaults to `preview`. Use letters, digits, hyphens or
underscores, up to 80 UTF-8 bytes. Reuse a name to add a version.

For a design comparison, put two or more named sections at the top level.
Companion adds arrows, a counter and a menu. Switching keeps each section's state.

```html
<section data-variant="Compact">Scan · 49 ms</section>
<section data-variant="Detailed">Scan · 2 checks · 49 ms</section>
```

## Runtime locations

The runtime package holds the session peer and Python sources. The interpreter is installed
separately. Set its path under [Python interpreter](configuration.md#python-interpreter).

## TLS compatibility

In user or project YAML, `runtime_settings.python.tls_strict` defaults to `true`. Setting it to
`false` disables strict X.509 validation in the sandbox and trusted extensions. Trust and hostname checks stay on.
[Risks and reload steps](configuration.md#python-tls-validation)

## Diagnosing an unresponsive session

`read_session(turn=N)` shows each block's Bash processes; `await block.shells[0].output.read()`
shows output that reached the gateway before the timeout.
If Python unwinds safely after an interrupt, the session can keep changes made before the
interrupt. [Log locations and retention](logging.md)

[Batch tool calls and keep results in Python](context-management.md)
