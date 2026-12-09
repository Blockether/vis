# Python sandbox

The CPython sandbox runs the agent's Python code and tools and starts Bash commands. It has its own
[packages](#packages). Turn on the [process jail](jail.md) to limit access.

## Running Python

Each session has its own Python state. Trusted extensions use a separate namespace. The agent finds
functions such as `grep`, `ls`, and `bash` with `apropos` and reads their docs with `doc`.

### Unbalanced quotes and brackets

Vis tries to repair unmatched quotes or brackets, literal f-string braces, and invalid backslash
escapes. If the code parses, Vis runs it, marks it repaired, and prints the original error and each
fix first. Otherwise, it skips the block and reports Python's error and the first bad character and
line.

### File edits and formatting

Language extensions use Python to check and repair files after each block, even on exceptions. The
agent sees fixes in its next context. Writes take effect immediately without rollback. Formatters
change layout only.

## Sandbox state after a restart

Helpers and variables last across turns. The worker stops after 30 idle seconds
(`VIS_ENV_IDLE_TTL_MS` on the gateway), a setting change that needs a fresh worker (such as
`/reload`), a turn in another session, or a gateway restart. See
[resource limits](gateway-service.md#resource-limits).

| Saved after each block | Limit or format |
| --- | --- |
| Functions, classes, imports | Source |
| Pickleable values | 1 MiB each, 4 MiB total |
| Larger `bytes` and `str` values | 32 MiB each, 128 MiB total. Files beside the snapshot disappear when you delete the session. |

Vis restores state silently before the next block. Using a lost name reports why it was lost.
Recreate open files, sockets, other handles, generators, running processes, and values above the
limits.

`defs()` lists names without values and shows variable types, sizes, and save status. Use `del name`
to remove one from the snapshot and free its memory.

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
def greet(name: str) -> str:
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

Maps, including `session`, support keys and attributes at any depth. For example, `r["status"]` and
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
| `read_session()` | Turn previews |
| `read_session(turn=N)` | Final answer and steps for turn `N` |
| `read_session(view="blocks", turn=..., iteration=...)` | Saved code, stdout, and errors, including folded steps |
| `read_session(view="logs")` | Bash command logs |
| `list_sessions(search=...)` | Other sessions |

Pass a copied session reference directly, for example
`read_session("vis_session_id#<uuid>", turn=1)`. By default, `introspection` is enabled. Agents and
subagents can read saved sessions on this gateway. With it disabled, a managed subagent
can still read its immediate parent by passing the parent's session ID.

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
| Request cancellation | `task.cancel()` or **Background**. Await the result or `asyncio.CancelledError`. For Bash, call `wait` with a timeout. |
| Stop the active block | **Stop** interrupts the block and requests cancellation of owned Tasks it awaits. Background and observed Tasks keep running. Stopping a live view can return a normal result. |
| Watch with a timeout | `await asyncio.wait(tasks, timeout=seconds)` returns `(done, pending)` without cancelling. `concurrent.futures.wait(tasks, timeout=seconds)` also blocks the caller's thread. |
| Set a time limit | `await asyncio.wait_for(task, seconds)` requests cancellation of owned Tasks on timeout. It raises `TimeoutError` if cancellation ends the Task, or returns its result if it finishes. Observed Tasks raise `TimeoutError` without cancellation. |
| Protect a Task from cancellation of its wait | `asyncio.shield(task)`. Direct cancellation still works. |

Python-only reloads keep host Tasks. Policy changes that retire the worker, session closure, and
worker loss can cancel them. `asyncio.create_task(task)` returns the same Task. `asyncio.gather`,
`asyncio.as_completed`, and `asyncio.TaskGroup` accept host Tasks.

For Council, put `watch = council.changed()` in the wait with `return_when=asyncio.FIRST_COMPLETED`. Reuse it if a child finishes first. Cancel it with `watch.cancel()` when done. An open request
completes the watch at once. Pass its cursor as `after` on the next watch.

Awaiting a detachable Task can return the Task itself. Answer the open request and await it again.
The Task and its live views can keep running.

### Bash results

`bash` returns the handle right away by default. Give `wait` seconds for the command to exit. If it
keeps running, `sh.exit` is `None`.

```python
sh = await bash("git status --short", wait=10)
print(sh.exit, sh.out)
```

A Bash handle cannot be awaited. Use `wait(sh, timeout=seconds)`. It requires a timeout and leaves
the command running when the wait expires.

```python
sh = await bash("python -m pytest")
done, pending = wait(sh, timeout=2)
snapshot = sh.snapshot()
print(sh in pending, snapshot.status, snapshot.out)
```

| To | Use |
| --- | --- |
| Read current state without waiting | `sh.snapshot()`. Live reads omit `timed_out` and `timeout_secs`. |
| Read the last 50 lines or stop the command | `sh.logs(-50)` or `sh.cancel()` |
| Give the command input | `stdin="text"` or `stdin=b"bytes"`. The command reads it, then end of input. Without `stdin`, input is empty. |
| Run on a terminal | `is_tty=True` gives a real terminal of 40 rows by 120 columns. Type with `sh.type("text")`; a command without it cannot take typed input. |
| Pass words to the command | `args=["a b", "$HOME"]`. Bash gets them as `"$@"`, PowerShell as single-quoted literals. They are not expanded. |
| Check for terminal input | On Linux with `is_tty=True`, read `snapshot.waiting_for_input`. On macOS it's false. |
| Read an idle-process note | `snapshot.note` needs no output and less than one second of process-tree CPU over at least 30 seconds. |

`doc("bash")` lists all controls.

`session["shells"]` lists shells still running after 30 seconds. Vis updates it before each model
iteration. `uptime_s` and `idle_s` are rounded down to 30-second steps; `new_bytes` counts output
past the last read offset. A shell snapshot reports `idle_s` in whole seconds. The view keeps the
16 newest shells and shows older IDs and log paths under `_more`. When a long shell exits, Vis
removes it and reports its exit code, log path, and up to 20 lines of output (2 KB).

## What the sandbox may do

The [jail](jail.md) defaults to off. Then code has your account's file and network access, and
`session["access"]["is_jailed"]` is `false`. Host functions always check permissions. Jail rules
also cover imports.

| Capability | Policy |
| --- | --- |
| Filesystem | The jail limits I/O to allowed roots. |
| `subprocess`, `os.system`, `os.popen` | The jail refuses them. Use `bash(...)` under its process policy. |
| `ctypes` and foreign libraries | The jail refuses them. |
| HTTP clients | The jail routes them through gateway policy and network filters. |
| Raw sockets | The jail checks socket access. |
| Threads | Always limited per process. A new thread at the limit raises `RuntimeError`. |
| Wall-clock time | Blocks always have a timeout, except while a live view is open. |
| Open files and sockets | `VIS_PY_MAX_OPEN_FILES` applies with or without the jail. A full table prevents `bash` from starting processes. |

## Packages

Missing packages raise `ModuleNotFoundError` on import. Install packages explicitly.

### Where each kind of code gets its packages

| Code | Environment |
| --- | --- |
| `py3` and extensions without a declared uv project | `~/.vis/python/packages`, shared across projects on the gateway |
| Extension package or declared uv project | Its own uv environment, prepared at load. There is no shared fallback, and its dependencies stay out of `py3`. |

### Install shared packages

In a terminal, run `vis-agent python --shared -m pip install <package>` to install or
`vis-agent python --shared -m <module>` to run a shared tool from any directory. After an update,
run `/reload` to rebuild workers. Sandbox limits still apply. A blocked native operation may need an
extension.

### Run programs with `vis-agent python`

Use it like `python` from a terminal. Put Vis options first, as in
`vis-agent python --no-network script.py --help`.

| Input or behavior | Details |
| --- | --- |
| Program | `-c CODE`, `-m MODULE`, a script path, or `-` for stdin. Runs as `__main__`. |
| Arguments | Remaining arguments, including `--help` and `-v`, go to `sys.argv`. Interpreter flags such as `-u` and `-X` are unsupported. |
| Python version | `vis-agent python --version` |
| Exit | Returns the program's exit status. Uncaught errors print a traceback to stderr. |
| Tools | Runs without tool functions or automatic imports. Use [`client.routes.post_session_run`](sessions-api.md#operations) for a block with session tools and no model. |
| `vis-agent python uv sync --project PATH` | Uses standard uv to prepare the project environment, usually `.venv`. Shared packages stay as they are. |
| `vis-agent python -m <module>` in the project | Uses embedded Python with the project environment. A missing or incompatible environment raises an error. |
| `vis-agent python uv run --project PATH --no-sync python -m <module>` | Uses the project's interpreter. |
| `vis-agent python -m pip install` | Installs in the CLI's environment. Call pip this way even when a uv environment has no pip. |
| `sys.executable` | Child processes import the same packages. In a project they use its interpreter. Installed console scripts also run directly. |

[Environment selection and source paths](configuration.md#python-import-roots)

### Editable projects

A locked uv project can install its package and local dependencies as editable. Its `.pth` files or
import hooks point to the checkout. After editing Python, run `/reload` to refresh imports and tools
without sync or restart. Sync after dependency or packaging changes.
[Editable-project guide](extension-development.md)

Imports can stay stale until reload, and running calls can keep old bindings. Native libraries don't
reload. Keep sources inside allowed roots. Installation grants no access. Check the import with
`print(package.__file__)`.

## Attachments

`attach(...)` returns a file descriptor and adds a new version for an existing name. Attachment
functions need no import. Find or use attachments by name or ID with `list_attachments()`,
`get_attachment(...)`, `read_attachment(...)`, and `show_attachment(...)`.

```python
attach(report.encode("utf-8"), filename="IMPLEMENTATION-search.md", kind="doc",
       media_type="text/markdown")
```

For an app that stays open after the block, use `from blockether.vis import ui` and
`attach(ui.app(...))`. To wait in the block, call `wait(app.changed())`, then `app.events()`.
[App components and Send](live-views.md#apps)

## Runtime locations

| Setting | Location |
| --- | --- |
| Native binary and release bundle | `vis-agent-python/` beside the executable |
| `VIS_PYTHON_NATIVE_PATH` | Override the native library |
| `VIS_PYTHON_HOME` | Override the interpreter tree |

Normal installs need neither override.

## TLS compatibility

In user or project YAML, `runtime_settings.python.tls_strict` defaults to `true`. Setting it to
`false` disables strict X.509 validation in the sandbox, trusted extensions, and `vis-agent python`. Trust and hostname checks stay on.
[Risks and reload steps](configuration.md#python-tls-validation)

## Diagnosing an unresponsive worker

Before stopping a stuck worker, Vis spends up to 500 ms saving diagnostics to
`~/.vis/logs/YYYY-MM-DD/pyext-*/` (worker's UTC start date). It stops the worker even if collection
fails. [Log locations and retention](logging.md)

| File or limit | Detail |
| --- | --- |
| [`hang.json`](logging.md#when-a-sandbox-worker-stops-answering) | Path in the gateway warning. Reports stack capture success, failure, or timeout. |
| `python-stacks.log` | When supported, captures Python frames even if native code holds the GIL. Shows function definition lines and bytecode offsets, so look up the current source separately. |
| Privacy | Only your OS account can read the files. Paths and function names may appear. Python source, arguments, return values, and locals are omitted. |

Review and redact diagnostics before attaching them manually to a bug report.

[Batch tool calls and keep results in Python](context-management.md)
