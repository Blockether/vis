# Python sandbox

Vis runs the agent's Python code and tools in a CPython sandbox. The sandbox also starts Bash
commands. It has its own packages, so an import that works in your project may fail in the sandbox.

## When to use

- **The agent cannot import a package that your project has.**
  [Install the package in the sandbox](#packages).
- **You want to try an extension declaration before you save a file.**
  [Experiment in the sandbox](#experiment-with-extension-declarations).
- **You need to know what the code of the agent can read, write, or connect to.** Read
  [What the sandbox may do](#what-the-sandbox-may-do).
- **Python HTTPS requests fail a strict certificate check.** Read
  [TLS compatibility](#tls-compatibility).
- **The Python worker does not respond.** Find the
  [hang evidence](#diagnosing-an-unresponsive-worker).
- **A helper or a variable from an earlier turn is gone.** Read
  [Sandbox state after a restart](#sandbox-state-after-a-restart).
- **A tool is still running after the turn ends.** Read [Host Tasks](#host-tasks).
- **The agent must give you a file or a report.** Read [Attachments](#attachments).

To limit what the commands of the agent can reach, turn on the [process jail](jail.md).

## Running Python

Each session has its own Python state. Trusted extensions use a separate namespace from the
sandbox. Tools such as `grep`, `ls`, and `bash` are Python functions. The agent finds tools with
`apropos` and reads their documentation with `doc`.

### Unbalanced quotes and brackets

If Python rejects a block because of unmatched quotes or brackets, Vis tries to repair it. Vis
also tries to repair literal braces in f-strings and invalid backslash escapes. If the repaired
code parses, Vis runs it and marks the block as repaired. The agent sees the original error and
each fix at the start of the output.

If the code still does not parse, Vis does not run it. The error includes Python's message and
points to the first bad quote, bracket, or escape and its line.

### File edits and formatting

Language extensions check changed files after each block, even if the block raises an exception.
They can repair invalid files and report fixes in the agent's next context. They do not intercept
writes or roll back the block.

The Clojure extension checks and repairs files in Python, without a JVM. The Clojure and Python
formatters change layout, not program structure.

## Sandbox state after a restart

Helpers and variables stay available across turns. The sandbox process stops only in these cases:

- The session is idle for 30 minutes. To change the timeout, set `VIS_ENV_IDLE_TTL_MS` on the gateway.
- You change a setting that needs a fresh sandbox, for example with `/reload`.
- The gateway frees memory for other sessions. See [Resource limits](gateway-service.md#resource-limits).
- The gateway restarts.

After each block, Vis saves a snapshot with:

- Source for helper functions, classes, and each `import`.
- Variables that Python can pickle, up to 1 MiB per value and 4 MiB in total.
- Larger `bytes` and `str` values, up to 32 MiB per value and 128 MiB in total. Vis stores these in
  files next to the snapshot and deletes them when you delete the session.

Vis restores the snapshot before the next block. The output shows no restart notice. If a block
uses a name that Vis could not restore, the error explains why. Open files, sockets, other handles, generators,
running processes, and other values above the limits do not survive. Create them again when needed.

`defs()` lists helpers and variables without their values. For variables, it shows the type, size,
and whether Vis saved them. Use `del name` to remove a helper or variable from the snapshot and release its memory.

## Experiment with extension declarations

Use `py3` to inspect SDK types or try a tool declaration. The sandbox already has the shared
`blockether.vis` package, so you do not need to install `vis-agent`.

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

### What the sandbox does not provide

Declaring a tool in `py3` does not install it. The current turn cannot stand in for an extension
host or a client binding. Imports do not change filesystem, process, or network restrictions.

To register tools or test host operations, [load the extension](extending.md). Trusted extensions
run in a separate process with their own host bindings. To connect a script from its own
interpreter, use the [Python SDK](python-sdk.md).

## Reading tool results

Python gets the complete tool result. The next model request gets only what the agent prints.
The agent can keep a large result in a variable and print the few fields it needs.

Result maps support both key and attribute access at every depth. For example, `r["status"]` and
`r.status` read the same field, and `r["transcript"]["turns"]` is the same as `r.transcript.turns`.
`session` works the same way.

`apropos(pattern)` returns a list of `(type, name, body)` records. When printed, the list shows
one compact row per symbol. The rows still support attribute access, indexing, and `doc(row)`.

Extension tools return read-only records of public fields, not the original Python objects.
For example, a `PageList` result has `r.results`, `r["results"]`, and `r.total`, but none of the
original methods.

Records support these dictionary operations:

- `r.get("total")`, `r.keys()`, `r.items()`, and `r.values()` read fields.
- `json.dumps(r)` serializes fields, including nested records, and accepts your own `default=`.
- `dict(r)`, `r | other`, and `r.copy()` return mutable dictionaries.
- Equality compares fields, even across record classes or against a plain dictionary.

Dictionary methods take precedence over attributes. If a result has an `items` field, `r.items`
is the method and `r["items"]` is the field. Missing fields list the valid names in the error.
For example, `r["methods"]` raises `KeyError` and `r.methods` raises `AttributeError`. The
**Model schemas** in `doc(tool)` list the same names.

If an extension declares a [backing field](extension-api.md#field-backed-sequences), iteration,
`len(r)`, and `r[0]` read its rows. `x in r` tests the rows. A record with no rows is false, and
`json.dump(r, file)` writes `{}` for that record. Use `file.write(json.dumps(r))` instead. A
record without a backing field iterates over its field names like a dictionary.

`read_session()` prints turn previews. Use `read_session(turn=N)` for the final answer and steps of turn `N`.
For saved code, stdout, and errors, including folded steps, pass `view="blocks"` with `turn` and
`iteration`. Use `list_sessions(search=...)` to find other sessions. See [Find and read
sessions](extension-api.md#find-and-read-sessions) for arguments and result fields.

## Host Tasks

A Task-enabled function starts work on the host as soon as you call it. Save the Task, then await
it for the result. You can read the result again from the same Task. Bash returns a [process
handle](#bash-results) instead. Check `doc(name)` to see whether a function returns a Task or
a value.

Host Tasks belong to the session and can outlast a block or turn. Ordinary Python coroutines stay
in their block. In any block, even after a fold, `asyncio.all_tasks()` lists running host Tasks,
host Tasks with unread results, and current Python Tasks.

Use `done()` to check a Task without reading its result. Call `result()` or `exception()` only
after the Task ends. For a subagent, `child.record()` returns its current state without waiting.

A Task notice shows an ID such as `t3`, not a Python variable. If you did not save the Task, match its ID at
the start of its default name:

```python
[t] = [t for t in asyncio.all_tasks() if t.get_name().split(" ", 1)[0] == "t3"]
result = await t
```

If you rename the Task, keep the handle or search for the new name.

Call `task.cancel()` to request cancellation, or use **Background**. Await the Task for its
result or `asyncio.CancelledError`. For Bash, use `wait` with a timeout.

**Stop** interrupts the active block and requests cancellation of owned Tasks that it awaits.
Background Tasks and Tasks that the block only observes stay active. A reload that only changes
Python keeps host Tasks. A policy change that retires the worker, session closure, or worker loss
can cancel them. Stopping a live view can return a normal result instead.

`await asyncio.wait(tasks, timeout=seconds)` returns `(done, pending)` without cancelling Tasks.
`concurrent.futures.wait(tasks, timeout=seconds)` does the same but blocks the calling thread.

To detect an open Council request, save `watch = council.changed()`. Include `watch` in the wait
with `return_when=asyncio.FIRST_COMPLETED`. If a child finishes first, reuse the pending watch.
Call `watch.cancel()` when you no longer need it.

The watch completes at once if a request is already open. Pass the completion's cursor as `after`
on the next watch. A direct await of a detachable Task can return the Task itself. Answer the open
request, then await the same Task again. The Task and its live views can continue in the meantime.

If `await asyncio.wait_for(task, seconds)` times out on a Task you own, it requests cancellation.
If cancellation ends the Task, the call raises `TimeoutError`. If the Task returns a result
instead, you get that result. For a Task you only observe, a timeout raises `TimeoutError` without
cancelling the Task. Use `wait` to watch a Task without requesting cancellation.

`asyncio.shield(task)` protects the Task if you cancel the wait, not if you cancel the Task
directly. `asyncio.create_task(task)` returns the same Task. `asyncio.gather`,
`asyncio.as_completed`, and `asyncio.TaskGroup` also accept host Tasks.

### Bash results

`bash` starts a command and returns its handle at once by default. Set `wait` in seconds to give
the command time to exit before you get the handle. If it is still running, `sh.exit` is `None`.

```python
sh = await bash("git status --short", wait=10)
print(sh.exit, sh.out)
```

A Bash handle is not awaitable. To wait for a handle, call `wait(sh, timeout=seconds)`. You must
give a timeout. The command keeps running if the wait expires.

```python
sh = await bash("python -m pytest")
done, pending = wait(sh, timeout=2)
snapshot = sh.snapshot()
print(sh in pending, snapshot.status, snapshot.out)
```

Use `sh.snapshot()` to get the current state without waiting. Live reads omit `timed_out` and
`timeout_secs`. Read the last 50 lines with `sh.logs(-50)` or stop the command with `sh.cancel()`.
For all controls, see `doc("bash")`.

On Linux, if you start a command with `stdin="tty"`, `snapshot.waiting_for_input` reports whether
the process waits for terminal input. On macOS, the field is false. Vis adds `snapshot.note` only if there is no output. To get the note, the process tree must use
less than one second of CPU time over at least 30 seconds.

## What the sandbox may do

The [process jail](jail.md) is off by default. With it off, sandbox code can reach the same files
and hosts as your account, and `session["access"]["is_jailed"]` is `false`. With it on, Vis checks
filesystem, process, and network operations, including calls from imported libraries.

| Capability | Policy with the jail enabled |
| --- | --- |
| Filesystem IO | Confined to the allowed workspace roots |
| Start of a process (`subprocess`, `os.system`, `os.popen`) | Vis refuses these calls. Use `bash(...)`, which checks the process policy |
| `ctypes` and foreign libraries | Refused |
| HTTP clients | Sent through the gateway policy and the network filters |
| Raw sockets | Guarded at the socket level |
| Threads | Vis limits threads per process even without the jail. At the limit, a new thread raises `RuntimeError` |
| Wall-clock time | Even without the jail, each block has a timeout. It does not apply while a live view is open |
| Open files and sockets | `VIS_PY_MAX_OPEN_FILES` sets the limit even without the jail. If the file table fills, `bash` cannot start processes |

Host functions always apply their own permission checks, with or without the jail. To turn the jail
on and to read the complete policy, go to [Process jail and network policy](jail.md).

## Packages

Imports do not install packages. A missing import raises `ModuleNotFoundError`.

### Where each kind of code gets its packages

| Code | Packages |
| --- | --- |
| `py3` | The shared packages in `~/.vis/python/packages`, which you install explicitly |
| An extension without a declared uv project | The same shared directory. Every project on the gateway shares it |
| An extension package or a declared uv project | Its own uv environment, which Vis prepares when it loads the extension. No fallback to shared packages |

The dependencies of an extension with its own environment do not become available in
`py3`.

### Install shared packages

Use a terminal, not a sandbox block:

- `vis-agent python --shared -m pip install <package>` installs a shared sandbox package.
- `vis-agent python --shared -m <module>` runs a shared tool, even from a project directory.

After an update, run `/reload` to rebuild the session workers. Shared packages still have the
sandbox restrictions. A package that needs a blocked native operation may work only in an extension.

### Run programs with `vis-agent python`

Run `vis-agent python` from a terminal as you would `python`. Pass `-c CODE`, `-m MODULE`, a
script path, or `-` for standard input. Vis runs the program as `__main__` and passes the
remaining arguments in `sys.argv`, including `--help` or `-v`. Put Vis options first, as in
`vis-agent python --no-network script.py --help`.

An uncaught error prints its traceback to stderr. The command returns the program's exit status.
Unlike `py3`, the command has no tool functions or automatic imports. Use `vis-agent python --version`
for the Python version. Other interpreter options, such as `-u` or `-X`, are not supported.

To call session tools from a program, use `client.routes.post_session_run`. The block runs with
the session's tools and no model. See [Session operations](sessions-api.md#operations).

Use the command that matches the environment you want:

- `vis-agent python uv sync --project PATH` runs upstream uv to prepare the project environment,
  normally `.venv`. It does not update shared packages.
- From the project, `vis-agent python -m <module>` uses that environment with the embedded Python.
  If the environment is missing or incompatible, Vis reports an error instead of using shared packages.
- `vis-agent python uv run --project PATH --no-sync python -m <module>` uses the project's interpreter.

See [Python import roots](configuration.md#python-import-roots) for environment selection and
explicit source paths. `vis-agent python -m pip install` installs where the CLI runs. A child
started with `sys.executable` imports the same packages. In a project, that child uses the project
interpreter. Installed console scripts also run on their own. A uv environment does not have pip,
so invoke `pip` with `vis-agent python -m pip`.

### Editable projects

A locked uv project can install its package and local dependencies as editable. Their `.pth`
files or backend import hooks point imports at the source checkout. After a Python source edit,
run `/reload` to refresh editable imports and extension tools without a sync or gateway restart.
After a dependency or packaging change, sync again. See the [editable-project guide](extension-development.md).

An imported module can keep old code until reload, and a running call can keep old bindings.
Native extension libraries do not reload. Keep editable source paths inside the allowed sandbox
roots. Installing a package gives it no extra access. Import the package and run
`print(package.__file__)` to check that it resolves to the checkout.

## Attachments

Attachment functions need no import. `attach(...)` stores a file and returns its descriptor. A
file with the same name becomes a new version. Use `list_attachments()`, `get_attachment(...)`,
`read_attachment(...)`, and `show_attachment(...)` to find or use attachments by name or ID.

To attach a Markdown report held in `report`:

```python
attach(report.encode("utf-8"), filename="IMPLEMENTATION-search.md", kind="doc",
       media_type="text/markdown")
```

To open an app that people can use after the block ends, import its builders with
`from blockether.vis import ui` and call `attach(ui.app(...))`. To wait for input in the block,
use `wait(app.changed())`, then call `app.events()`. Read [Apps](live-views.md#apps) to choose
components and handle a Send.

## Runtime locations

| Runtime | Location |
| --- | --- |
| JVM | Git-pinned `vis-python-runtime` bridge, with the platform archive cached under `~/.vis/python/runtime/<version>/<platform>/` |
| Native binary and release bundle | `vis-agent-python/` next to the executable |

`VIS_PYTHON_NATIVE_PATH` selects a different copy of the library, and `VIS_PYTHON_HOME` a
different interpreter tree. A normal installation needs neither.

## TLS compatibility

Set `runtime_settings.python.tls_strict` in user or project YAML. The default is `true`. If you set it to `false`,
Vis disables strict X.509 validation in the sandbox, trusted Python extensions, and
`vis-agent python`. Certificate trust and hostname checks stay on. Before you change the setting,
read [TLS validation](configuration.md#python-tls-validation) for the risks and reload steps.

## Diagnosing an unresponsive worker

Before stopping an unresponsive Python worker, Vis tries to save diagnostics in
`~/.vis/logs/YYYY-MM-DD/pyext-*/`. The date is the worker's UTC start date. Collection adds at most
500 ms. A failed collection does not prevent the stop. See [Logs and diagnostics](logging.md)
for locations and retention.

The gateway warning gives the path to `hang.json`. See [the worker report fields](logging.md#when-a-sandbox-worker-stops-answering).
For Python, the report also records whether the stack capture succeeded, failed, or timed out.
If the runtime supports the capture, `python-stacks.log` has Python frames even when native code
holds the GIL. A frame gives the function's definition line and bytecode offset, not the current
source line.

The files are private to your OS account. They omit Python source, arguments, return values, and
local variables. Stack frames can still expose paths and function names. Review and redact the
files before attaching them to a bug report. Do not upload them automatically.

## See also

- To batch tool calls and keep results in Python, read [Context management](context-management.md).
- To limit what sandbox code and commands can reach, read [Process jail and network policy](jail.md).
- To import your own modules, read [Python import roots](configuration.md#python-import-roots).
