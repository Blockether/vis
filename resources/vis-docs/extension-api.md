# Extension API

`Extension` registers Python tools, commands, and callbacks with Vis. Callbacks use the same
SDK as scripts [connected to Vis](python-sdk.md).

## When to use

- **Your extension must add a tool.** Read [Registration](#registration) and [Tools](#tools).
- **A package needs one declaration for Python and other runtimes.** [Bind Python handlers](#bind-python-handlers).
- **People need to change your extension's behavior.** Add [Settings](#settings).
- **Your tool must read a file or run a command.** Read [Filesystem and processes](#filesystem-and-processes).
- **Your tool needs a person to approve work.** Read [Asking the human and showing live work](#asking-the-human-and-showing-live-work).
- **Your program must check a Vis record before it uses it.** Read [Read and validate contracts](#read-and-validate-contracts).

To connect a Python program to Vis, read [Python SDK basics](python-sdk.md).

## Build metadata

Vis sets these globals in extension entry files and in `py3`:

| Global | Meaning |
|---|---|
| `VIS_VERSION` | Loaded Vis version. A source build can report `dev`. |
| `VIS_SHA_RELEASE` | Build commit, or `None` if unknown. A local build can include `-dirty`. |
| `VIS_PYTHON_RUNTIME_VERSION` | Embedded Python runtime library version, not CPython's version. |
| `VIS_PYTHON_SDK_VERSION` | SDK version bundled with the engine. A pip install does not change it. |

## Registration

Vis looks for one module-level `Extension` at load time. A package can expose the object through
an entry point in `vis.extensions`, such as `my_package.extension:ext`. See [Errors](#errors)
if Vis doesn't find the declaration or finds more than one.

```python
import logging
from blockether.vis import Extension

log = logging.getLogger(__name__)
ext = Extension("vis-inventory", description="Look up parts.", alias="inventory")

@ext.tool
def quantity(part: str) -> int:
    """Return the count for a part."""
    log.info("Looking up %s", part)
    return {"gear": 12}.get(part, 0)
```

`Extension(name, *, description, ...)` also accepts `version`, `prompt`, `env`, `activation`,
`kind`, `prompt_audience`, and `ctx`. Registration does not run callbacks at import time.
Use `ext.network_filter` to declare a network filter. To declare a provider with `ext.provider(...)`,
read [Provider extensions](provider-extensions.md).

### Bind Python handlers

For a version 2 [extension package](extension-packages.md#package-manifest), put the tool ID,
parameter rows, result schema, and help text in `vis-extension.json`. The same file provides
these values to Python, other runtimes, and Extension Center. Do not copy the declarations into Python.

For example, declare a tool with ID `quantity` and a required string parameter
named `part`. Set `result` to `{"type": "integer"}`. Bind the handler in `extension.py`:

```python
from blockether.vis import Extension

ext = Extension()

@ext.tool
def quantity(part: str) -> int:
    return {"gear": 12}.get(part, 0)
```

Name the function after the tool ID. Use `@ext.tool(name="quantity")` to bind a function with a different name. Bind each declared callback once. Vis reports a missing, duplicate, or
unknown binding when the package loads.

Python callers pass required arguments by position in declaration order. Pass optional arguments by name.
An optional parameter must have a JSON `default` that matches its Python default. A JSON array can match a Python list or tuple. Vis rejects positional-only and
variadic parameters in this mode.

Use the canonical name in the Python handler. Callers can pass one name from `aliases` instead
of the canonical name.

Keep record classes and their annotations in Python. Vis checks the result data against `result`
and keeps the record that a caller receives.

For typed help, give an object schema a `title` and list
its `properties`. Add `x-vis-sequence-field` with the name of the property that holds the items
if the record acts as a sequence. Use the same result schema for validation and help. Do not write
a separate tool `contract`.

Use these bindings for other rows:

| Row | Python binding |
|---|---|
| Group | `ext.expose(obj, name="group")`. Each method ID names a method on `obj` |
| Slash command, hook, or automation | `@ext.slash("name")`, `@ext.hook("id")`, or `@ext.automation("key")` |
| Keybinding or network filter | `@ext.keybinding("key")` or `@ext.network_filter(id="id")` |
| Provider callback | `@ext.provider("id", callback="get_token_fn")` |
| Setting | `ext.setting("id")`. Pass declared callbacks as `on_change`, `read`, or `write` |
| App and app action | `@ext.app(key="key")` and `@ext.app_action("id")`. Use a declared app action for `on_reload` |
| Prompt, activation, or context callback | `@ext.callback("prompt")`, `@ext.callback("activation")`, or `@ext.callback("context")` |

For custom Activity output, use `Activity(render=render)` with `@ext.tool` or `@ext.method`.
Put the presenter, label, and `show_start` in JSON. Put environment names in `env` in JSON.
Vis resolves these names before it runs `extension.py`.

Use `Extension(prompt="...")` or set `ext.prompt` to add text for Python sessions. Vis puts that
text after the common `prompt` from `vis-extension.json`.

To read help outside Vis, load the same JSON as a package resource. Pass the parsed data to
`Catalog(Extension(declaration=data))`. No tools run. A version 1 package or a script without a
package descriptor still declares its tools in Python.

### Provider authoring records

The `providers` records describe callbacks for model services you register with `ext.provider`.
These differ from the `types` records that the SDK builds from gateway responses.

| Names | Purpose |
|---|---|
| `providers.ProviderPreset`, `providers.ProviderAPIStyle` | Endpoint, request format, and default models. |
| `providers.ProviderCredential`, `providers.ProviderStatus`, `providers.ProviderError` | Credentials, status, and errors. |
| `providers.ProviderModel` | Name, capabilities, and metadata. |
| `providers.ProviderLimits`, `providers.ProviderLimit`, `providers.ProviderLimitWindow` | Usage report, limit row, and reset window. |
| `providers.ProviderLimitKind`, `providers.ProviderLimitPrecision`, `providers.ProviderLimitScope`, `providers.ProviderLimitSource`, `providers.ProviderLimitStatus` | Values in usage reports and limit rows. |
| `providers.ProviderWindowKind`, `providers.ProviderWindowUnit` | Values in reset windows. |

### Editor types

[Install `vis-agent`](python-sdk.md#install-the-sdk) in your editor's Python environment. Match
the SDK to the engine. For a beta, pin the exact `VIS_PYTHON_SDK_VERSION`. For a source build, run `uv pip install "$(bin/sdk-source)"` from the Vis checkout.

After a Vis upgrade, run `uv lock --upgrade-package vis-agent`, then `uv sync`. Run
`vis-agent doctor` to check for a version mismatch.

## Settings

`ext.setting(name, *, label, default, ...)` returns a `Setting`. `Setting.get()` reads the value in
a bound call. `types.Setting` is the record the gateway returns.

```python
include_details = ext.setting("include_details", label="Include details", default=False)

@ext.tool
def report() -> str:
    """Read the inventory report."""
    return "12 gears in stock" if include_details.get() else "Inventory available"
```

| Option | Meaning |
| --- | --- |
| `type="choice"` and `choices` | List of allowed choices. |
| `scopes` | Where a person can set the value. |
| `description` | Help text. |
| `parent` | Group for related settings. |
| `is_secret=True` | Marks a secret value. |
| `on_change` | Callback that receives the old value, new value, and scope. |

To change settings through the gateway, use the [Configuration API](configuration-api.md).

## Tools

`@ext.tool` exports a function. `ext.expose(obj, name=...)` exports a namespace of methods.
Set metadata for individual exported methods with `@ext.method(...)`.

| Option | Effect |
| --- | --- |
| `name` | Changes the exported name. |
| `is_hidden=True` | Hides the tool from the normal catalog. |
| `detachable=False` | Keeps the tool attached to the call. |
| `tag` | Describes the effect. See [when to tag a tool](extension-design.md#choose-a-useful-tool-boundary). |

## Tool contracts

Annotate each argument and the return value. Use a dataclass for a record, and specify the item
types in lists and dictionaries. Read how to [write a tool docstring](extension-design.md#describe-structure-once).

### Catalog records

`types.Catalog(ext)` reads declarations without calling the tools. See the [catalog example](extension-design.md#typed-catalog-and-generated-help)
for lookups and tests.

| Names | Purpose |
| --- | --- |
| `types.ToolSpec`, `types.NamespaceSpec`, `types.HelpDocument` | Tools, namespaces, and help. |
| `types.FieldSpec`, `types.ParameterSpec`, `types.TypeSpec` | Fields, parameters, and types. |
| `types.ToolTag` | Identifies an observation or mutation. |
| `types.JSONInput`, `types.JSONValue` | Data that can convert to JSON and data that is already JSON, respectively. |

### Compact model schemas

In the sandbox, `tool.contract` holds the full argument and return metadata. `doc()` shows the
signature, defaults, tag, and description. Its **Model schemas** section shows shared schemas once
and stops at 2,048 characters. Read `parameters` and `returns` in `tool.contract` for the full types.

### Supported types and unresolved annotations

Contracts describe dataclasses, unions, named literals, tuples, and common containers.
`tuple[T, ...]` has one item type and `variadic: true`. A fixed-length tuple keeps each item type.
Vis describes a recursive record by reference.

`Name (opaque)` means Vis knows the class but not its fields. `Name (unresolved)` means Vis could
not resolve the annotation safely. Define result classes and any classes named in forward references at module level. Add `from __future__ import annotations` to package modules that export tools.

### Defaults and introspection

`doc()` shows the published arguments and result. Resolve secrets and do work in the callback,
not in signature defaults. See [how Vis displays defaults](extension-design.md#document-default-behavior).

### Field-backed sequences

Mark one list or tuple field with `types.Items`. In the sandbox, iteration, indexing, slices, and
`len()` use that field. Callers can still read the other fields by name.

```python
from dataclasses import dataclass
from typing import Annotated
from blockether.vis.types import Items

@dataclass
class Stock:
    parts: Annotated[list[str], Items]
    warehouse: str

@ext.tool
def stock() -> Stock:
    """List the parts at the main warehouse."""
    return Stock(parts=["gear", "shaft"], warehouse="main")
```

### Activity presentation

Set `activity=activity.Activity(...)` on `@ext.tool` or `@ext.method`. Give the operation a label.
The `render` callback can return an `activity.ActivityPresentation` with a headline, summary, and
content. Call `activity.publish` to replace the presentation during the call. Neither changes the
tool's return value.

| Records | What you build |
| --- | --- |
| `activity.Activity`, `activity.ActivityPresentation`, `activity.ActivitySection`, `activity.ActivityBlock` | Declarations, presentations, and blocks. |
| `activity.ActivityText`, `activity.ActivityHeading`, `activity.ActivityMarkdown`, `activity.ActivityCode`, `activity.ActivityDiff`, `activity.ActivityTable` | Text and structured output. |
| `activity.ActivityFile`, `activity.ActivityImage`, `activity.ActivityVideo`, `activity.ActivityAudio` | Files and media. |
| `activity.ActivityProgress`, `activity.ActivityTerminal`, `activity.ActivityTerminalLine`, `activity.ActivityTally`, `activity.ActivityTallySegment` | Progress, terminal output, and counts. |
| `activity.ActivityCompare`, `activity.ActivityCompareRow`, `activity.ActivitySteps`, `activity.ActivityStep`, `activity.ActivityBadge`, `activity.ActivityBadgeItem` | Comparisons, steps, and badges. |

An Activity block looks like the [component](components.md) with the same name in each client.
For a test run, put counts in `ActivityTally` and each failed test in an `ActivitySection`.
`trail` shows up to 8 outer test names in dim text before the headline. Use `ActivityCompare` for
expected and actual values. Set `start_line` and `marks` on `ActivityCode` to number and mark lines.

```python
from blockether.vis import activity

activity.ActivityPresentation(
    "Run tests",
    "1 failed, 41 passed",
    (activity.ActivityTally((activity.ActivityTallySegment("passed", 41, "ok"),
                             activity.ActivityTallySegment("failed", 1, "error"))),),
    (activity.ActivitySection(
        "restores its files",
        "test_runtime.py:82 · Expected: result.status == \"ok\"",
        (activity.ActivityCompare((
            activity.ActivityCompareRow("expected", "\"ok\"", "ok", "python"),
            activity.ActivityCompareRow("actual", "\"error\"", "error", "python"))),),
        trail=("runtime-test", "runs a turn")),),
)
```

Receipt records are `activity.ActivityReceipt`, `activity.ActivityArgumentGroup`, `activity.ActivityCounts`,
`activity.ActivityDiffLine`, `activity.ActivityEvidence`, `activity.ActivityGroup`,
`activity.ActivityProjection`, `activity.ActivityResource`, and `activity.ActivityRow`.

### Link receipts for one operation

Pass the same resource ID when several tools report on one operation. Read their receipts through
the [Sessions API](sessions-api.md#read-activity-history).

### Report checks and outside effects

Show the result and evidence of each check or change in the Activity.
See [how to choose what an Activity shows](extension-design.md#design-the-activity-with-the-tool).

## Prompts and discovery

`prompt` tells the agent when to use a tool but does not make it available. An activation callback
controls when the extension applies. `ctx` adds session context. Keep credentials out of prompts
and context that the model sees.

## Slash commands

`@ext.slash(name, description=..., usage=..., saveable=False)` registers the command. When someone
runs it, Vis passes the argument text to the callback.
Return text, `slash.ok(text, body=None, data=None)`, or `slash.error(text, body=None, data=None)`.

```python
from blockether.vis import slash

@ext.slash("stock", description="Show the inventory count.", usage="PART")
def stock_command(args: str):
    return slash.ok(f"Count: {quantity(args.strip())}")
```

## Automations

`@ext.automation(key, triggers=..., name=..., description=..., session="temporary", push=True, enabled=True)`
registers the callback. When the automation runs, Vis calls it in the run's session. A model call
from the callback can cost money. See the
[automation trigger and target rules](automations.md).

## Key bindings

| Target | Declaration |
| --- | --- |
| Slash command | `ext.keybinding(key, command=..., label=..., group=...)` |
| Terminal action | Pass `action` instead of `command`. |
| Python callback | `@ext.keybinding(key, label=..., group=...)` |

To list or run bindings from a script, use the [Sessions API](sessions-api.md#read-the-key-bindings).

## Session apps

`@ext.app(placement="session", key=..., title=...)` adds an app to each eligible session. Optional
fields are `icon`, `surfaces`, and `roles`. Open the view with `View.open` in the callback. See the
[view lifecycle and component options](live-views.md).

## Global apps

`@ext.app(placement="global", key=..., title=...)` adds an app outside a session. Open its view
with `View.open(..., placement="global", key=...)`. The callback has no default session.

## Signals between processes

`events.publish(topic, data=None, *, scope="session")` delivers a JSON value to subscribers.
`events.subscribe(pattern, *, scope="session")` returns a `types.Subscription` that yields `events.Signal` records.
The subscription holds its ID and topic pattern and has a `close()` method.
Close the iterator when you stop listening.

Match the scope on both calls. Use `scope="global"` to send across sessions. The gateway keeps
signals in memory and does not replay them.

Join words with `.`. A pattern's `*` matches one word, and a final `#` matches zero or more.
A topic or pattern allows up to 200 characters. The data must fit in 64 KiB of UTF-8 JSON.

```python
from contextlib import closing
from blockether.vis import events

with closing(events.subscribe("inventory.*", scope="global")) as signals:
    for signal in signals:
        print(signal.topic, signal.data)
        break
```

From another bound process with the same owner, call `events.publish("inventory.changed", {"part": "gear"}, scope="global")`.
The reader exits after the first match.

## Op hooks

Register `@ext.hook(when="before", op=...)` or `@ext.hook(when="after", op=...)` with one operation or
sequence. Use `py3`, a session tool name, a door handle name, or the `fs_access` gate. The callback
receives a record with `op` and `args`. An after hook with `is_async=True` does not delay the result.

A `py3` after hook runs when the whole block returns and sees writes already on disk. A child
process can still write after the hook runs. If the block is cancelled, Vis skips the after hook.

Return `hooks.block(reason, hint=...)` from a before hook to refuse the operation. Use
`hooks.repair(source, notes=...)` to supply replacement source and a list of reasons. Both
replies need an active callback.

### Ask before a path is used

Register a before hook with `op="fs_access"`. The arguments are `operation` and `path`.
`operation` is `file-read` or `file-write`, not a tool name.

Vis asks the gate before reads through `show`, `grep`, `ls`, `attach`, or a filesystem API route,
and before writes through tools such as `edit`. The gate does not see `open(path, "w")` inside a
Python block. Sandbox roots still limit those writes.

### Add environment variables to a tool call

A before hook can return `hooks.env(variables)` to add variables to the call. Read them with
`context.call_env()`. Set a value to `None` to remove an inherited variable.

## Durable state

The gateway stores JSON values under your owner name across restarts. Extensions and scripts
have separate state. The basic calls are `state.get(key, default=None)` and `state.set(key, value)`.

| Operation | Result |
|---|---|
| `state.get` | Read a value. Return the default only if the key is absent. |
| `state.set` | Add or replace one value. |
| `state.update` | Add or replace keys from a mapping. |
| `state.delete` | Remove a key. |
| `state.pop` | Remove and return a value, or return the default. |
| `state.keys` | List the keys. |
| `state.items` | List the key and value pairs. |
| `state.clear` | Remove all keys for the owner. |

## Logging and notifications

Vis installs a handler on extension workers for logs from `logging.getLogger(__name__)`.
To show a message to a person, use `notify.info`, `notify.success`, `notify.warn`, or `notify.error`.
Each takes `text` and optional `title`, `duration_ms`, `notice_id`, and `scope`. Reuse a `notice_id`
to replace the message. Use `scope="global"` for all open sessions.

## Asking the human and showing live work

| Call | Behavior |
| --- | --- |
| `hitl.ask(title, *nodes, **options)` | Waits for a [form answer](human-input.md). |
| `View.open(title, *nodes, on_event=...)` | Opens a [live view](live-views.md) without waiting for a form answer. |
| `view.update(*nodes)` | Replaces the view's contents. |
| `view.close()` | Closes the view when work ends. |

`hitl.Answer` is also available as `types.Answer`. See [The answer](human-input.md#the-answer)
for submission status, field values, and how to reveal secrets.

### Component lookup

`ui` builds nodes for forms and live views. `ui.limit` reports bounds. The [component reference](components.md)
lists the common builders and their fields. The SDK also exports these builders:

| Kind | Builders |
| --- | --- |
| Output and media | `ui.diff`, `ui.image`, `ui.media`, `ui.picture` |
| Apps and interactive layouts | `ui.app`, `ui.thread`, `ui.scene`, `ui.canvas`, `ui.board` |

## Environment

Vis resolves required variables from `Extension(..., env=[...])` at load time.

| Call | Result |
| --- | --- |
| `context.env(name, default=None)` | Environment variable or the default. |
| `context.provider()` | Provider of the current call, if any. |
| `context.is_detached()` | Whether the callback has detached from its turn. |
| `context.routes()` | Low-level `Routes` of the current client binding. |
| `aio.context.routes()` | Async routes for an async callback. |

Prefer named SDK operations to low-level routes when available. Keep secrets out of logs, tool
results, and notifications. The SDK provides these secret operations:

| Call | Effect |
| --- | --- |
| `secrets.reveal(handle)` | Reads a secret returned by a form. |
| `secrets.forget(handle)` | Removes a secret's cached value. |
| `secrets.write_file(path, text)` | Writes a private file on the machine that calls it. |

## Session root

`context.session_root()` returns the root folder of the session as a `pathlib.Path`.
`context.vc_files()` returns the files that version control sees, or `None` if the backend cannot
read local Git data. Use `fs` for the root of an explicit session.

## Project root

`context.project_root()` returns the path of the project that owns the extension. If the session
root holds several repositories, the project root can differ from `context.session_root()`.

## Python environment

`python.environment()` and `python.dependency_sync()` report the project's Python environment and
dependency sync settings. `python.runtime()` gives you commands for Python and `uv`. Build the
shared environment's argument lists with `runtime.python(*args, shared=True)` or `runtime.uv(*args, shared=True)`.

## Find and read sessions

`Session.current()` returns the session bound to the callback. `Session.list` searches or lists
sessions. `Session.get` returns a handle for an ID. The [Sessions API](sessions-api.md) reads session
and turn records.

## Create and control sessions

`Session.create(provider=..., model=..., group=...)` creates a session. On its handle, `Session.run`
sends a request and waits for the result. A turn can cost model tokens. Some operations need owner
or gateway permissions that the extension doesn't have.

## Call other session tools

| Call | Effect |
| --- | --- |
| `tools.inventory.quantity("gear")` | Calls a tool the session already has. |
| `tools.get("inventory")` | Gets a namespace by name at runtime. |
| `tools.call("inventory.quantity", ("gear",), {})` | Calls a tool by exact name. |
| `tools.bash(command, wait=seconds)` | Calls the session's `bash` tool and returns an SDK Future. |

Use `handle.result(timeout=seconds)` to wait for the SDK Future. A sandbox handle uses
[`wait`](python-sandbox.md#bash-results) instead.

## Attachments

`types.AttachmentFigure` and `types.AttachmentImage` describe source types. `Attachment.publish(source, ...)`
publishes output from the current callback. `Attachment.upload(content, filename=..., media_type=..., session=...)`
stages bytes for a later turn. The [Sessions API](sessions-api.md#read-the-files-of-a-turn) lists and reads a turn's files.

## Filesystem and processes

File paths are relative to the session root. Pass `session=` to use a different session.
Check the session's access policy before you write or remove files. The engine enforces it.

| Operation | Result |
|---|---|
| `fs.read`, `fs.read_text` | Read bytes or text. `fs.read_text` defaults to UTF-8. |
| `fs.write` | Write bytes or text. Pass `append=True` to append. |
| `fs.list` | List directory entries. |
| `fs.copy`, `fs.move` | Copy or move a file. |
| `fs.remove`, `fs.mkdir` | Remove a path or create a directory. |
| `fs.stat`, `fs.exists` | Read metadata or check for a path. |

`Bash(command, ...)` starts a process. Set `is_jailed=True` to apply the session's jail. Set the
constructor's timeout to limit the process itself. A timeout on `Bash.wait` only stops the wait.

| Call | Effect |
| --- | --- |
| `Bash.wait(timeout=...)` | Waits for a `types.BashResult`. |
| `Bash.poll()` | Checks for a result without waiting. |
| `Bash.logs(offset=...)` | Returns a `types.BashLogPage`. |
| `Bash.type(text)` | Sends input and returns a `types.BashStatus`. |
| `Bash.stop()` | Stops the process and returns a `types.BashStatus`. |
| `Bash.list()` and `Bash.attach(id)` | Find or reuse a handle. |

```python
from blockether.vis import Bash

shell = Bash("git status --short", is_jailed=True)
result = shell.wait(timeout=15)
print(result.out)
```

With `AsyncClient`, use `aio.Bash` and await the handle's operations:

```python
from blockether.vis import aio

async def read_status():
    shell = aio.Bash("git status --short", is_jailed=True)
    result = await shell.wait(timeout=15)
    print(result.out)
```

### Toolchain grants

Declare fixed paths in `vis-extension.json`. If a path depends on the host, call
`ext.grant(path, mode="read", reason=...)` when the extension loads. Vis accepts new paths at load
time only for an installed package that you approved with `--trust`. Vis checks the path and its
mode, and adds accepted grants to the extension's jailed child processes, not the model's shell.
Use `mode="read_write"` only if a tool must write there. See [process jail rules](jail.md).

To give a package worker access to session files, add a row to `grants` in `vis-extension.json`.
For example, use `{"path":"${root}","mode":"read","reason":"Read project reports."}`.
Review the request before you install the package with `--trust`. If you already installed the
package, install it again with `--trust` to approve the request.

The approved worker starts in the session root. It can read that folder and the session's
configured filesystem roots. Use `read_write` only if the worker must change project files. Session
jail restrictions still apply. The grant does not apply to workers outside a session.

### Background work and reload

`context.run_in_thread(fn, *args)` passes the current Vis binding to a worker thread. An `asyncio`
task inherits the binding when you start it. Do not use the binding after the callback returns.
Reload can restart workers, so store durable data apart from running tasks.

## Async operations

Import `aio` for async calls and use `async for` for streams. UI builders and declaration decorators
do not need `await`. `AsyncAgent` runs an embedded agent with the async API.

```python
from blockether.vis import aio

@ext.tool
async def has_inventory() -> bool:
    """Check whether the inventory file exists."""
    return await aio.fs.exists("inventory.json")
```

## Test without a gateway

| Test helper | Purpose |
| --- | --- |
| `testing.LocalBackend` | Binds tests to in-memory state. You must select it. |
| `testing.LiveRecorder` | Captures live view operations and simulates events. |
| `testing.assert_tree` | Compares node trees. |
| `testing.bounds` | Reads node limits. |
| `testing.assert_catalog` | Checks exported tool names and tags. |

## Read and validate contracts

The `contracts` module works offline, without a client or async variants.

| Function | Result |
|---|---|
| `contracts.schema(name)` | A copy of a shipped JSON schema. |
| `contracts.definition(name, *path)` | A copy of the rule at a path below the schema's `$defs`. |
| `contracts.validate(name, value, *, definition=None)` | The original value after validation. Invalid data raises `ValueError`. |
| `contracts.media_type(data, kind)` | A media type for the supplied bytes, or `None` when they do not match. |
| `contracts.node_picture_bytes(node)` | The image size limit in bytes for that node. |
| `contracts.node_media_bytes(node)` | The audio or video size limit in bytes for that node. |

## Errors

Catch `errors.VisError` to handle all SDK errors. Catch a specific error if your program can recover from it.

| Error | What to check |
|---|---|
| `errors.NotSupported` | Check whether the backend supports the operation. |
| `errors.NotBound` | Enter a client context or run inside a Vis callback. |
| `errors.NoSession` | Pass a session or bind one to the client. |
| `errors.ViewClosed` | The view closed during a node operation. |
| `errors.NoCall` | Run the operation in a tool, slash command, or hook callback. |
| `errors.WrongClient` | Use the owning client and its sync or async API. |
| `errors.PermissionDenied` | Check the gateway's policy for this operation. |
| `errors.ExtensionNotFound` | Add one `Extension` to the module or expose an entry point. |
| `errors.AmbiguousExtension` | Keep only one declaration in the module. |
| `errors.TransportError` | Check the connection and confirm that the client is still open. |
| `errors.VisTimeout` | Check whether remote work continues after the deadline. |
| `errors.ProtocolError` | Check SDK and engine compatibility and the peer's reply. |
| `errors.GatewayError` | Read `status` and `code` for the reason. |
| `errors.StructuredOutputError` | Read `errors` on the exception for validation details. |
| `errors.InstallError` | Check engine availability and access to the release download. |

## See also

- To build and install your first extension, read [Extending Vis](extending.md).
- To connect a script and bind a session, read [Python SDK basics](python-sdk.md).
- To find session operations and result types, read [Sessions API](sessions-api.md).
