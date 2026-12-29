# Extension API

`Extension` registers Python tools, commands, and callbacks with Vis. Callbacks and
[connected scripts](python-sdk.md) share the SDK. Start with [Extending Vis](extending.md).

## Build metadata

Vis sets these globals in entry files and `py3`.

| Global | Meaning |
|---|---|
| `VIS_VERSION` | Loaded Vis version. Source builds use the workspace version. |
| `VIS_SHA_RELEASE` | Build commit, or `None` if unknown. A local build can include `-dirty`. |
| `VIS_PYTHON_RUNTIME_VERSION` | Embedded Python runtime library version. For CPython itself, read its own version. |
| `VIS_PYTHON_SDK_VERSION` | SDK version bundled with the engine, regardless of pip installs. |

## Registration

Vis loads one module-level `Extension`. Packages can expose it through `vis.extensions`, for example
`my_package.extension:ext`. See [load errors](#errors).

```python
import logging
from blockether.vis import Extension

log = logging.getLogger(__name__)
ext = Extension("vis-inventory", description="Look up parts.", alias="inventory")

@ext.tool
async def quantity(part: str) -> int:
    """Return the count for a part."""
    log.info("Looking up %s", part)
    return {"gear": 12}.get(part, 0)
```

`Extension(name, *, description, ...)` takes `version`, `prompt`, `permissions`, `activation`, `kind`,
`prompt_audience`, and `ctx`. `permissions` has the shape of
[`permissions` in `vis-extension.json`](extension-packages.md#permissions):
`{"files": [...], "env": [...], "executables": {...}}`. Callbacks stay idle at import. Declare filters with `ext.network_filter` and
[providers](provider-extensions.md) with `ext.provider(...)`.

### Bind Python handlers

In [version 2 packages](extension-packages.md#package-manifest), Python, other runtimes, and Extension
Center share tool IDs, parameters, result schemas, and help in `vis-extension.json`. For `quantity`, declare
required string `part` and `result` of `{"type": "integer"}`. Bind it in `extension.py`.

```python
from blockether.vis import Extension

ext = Extension()

@ext.tool
async def quantity(part: str) -> int:
    return {"gear": 12}.get(part, 0)
```

| Binding | Rule |
| --- | --- |
| Function | Define each tool with `async def`. Loading refuses a plain `def`. |
| Function name | Match the tool ID or set `@ext.tool(name="quantity")`. Bind each callback once. Loading reports missing, duplicate, or unknown bindings. |
| Arguments | Pass required ones by position in declaration order and optional ones by name. Vis rejects positional-only and variadic parameters. |
| Defaults and aliases | Match each optional Python default in JSON `default`. An array can match a list or tuple. Use canonical names in the handler. Callers can substitute one name from `aliases`. |
| Results and typed help | Keep Python record classes and annotations. Vis validates against `result` and returns the record. Set the object schema's `title` and `properties`. For a sequence, set `x-vis-sequence-field` to the items property. The result schema supplies validation and help. Leave out a separate tool `contract`. |
| Activity and environment | Use `Activity(render=render)` with `@ext.tool` or `@ext.method`. Set presenter, label, `show_start`, and `env` in JSON. Vis resolves environment names before running `extension.py`. |
| Prompt | The fixed `prompt` lives in `vis-extension.json`. For text that changes per session, bind a `context` callback that returns text or `None`. |
| Help outside Vis | Read and parse the JSON package resource. Pass the data to `Catalog(Extension(declaration=data))`. It reads declarations without running tools. |
| Version 1 or script without a manifest | Declare tools in Python. |

| Row | Python binding |
|---|---|
| Group | `ext.expose(obj, name="group")`. Each method ID names a method on `obj` |
| Slash command, hook, or automation | `@ext.slash("name")`, `@ext.hook("id")`, or `@ext.automation("key")` |
| Keybinding or network filter | `@ext.keybinding("key")` or `@ext.network_filter(id="id")` |
| Provider callback | `@ext.provider("id", callback="get_token_fn")` |
| Setting | `ext.setting("id")`. Pass declared callbacks as `on_change`, `read`, or `write` |
| App and app action | `@ext.app(key="key")` and `@ext.app_action("id")`. Use a declared app action for `on_reload` |
| Activation or context callback | `@ext.callback("activation")` or `@ext.callback("context")` |

### Provider authoring records

`providers` describes model service callbacks for `ext.provider`. Gateway responses use `types`.

| Names | Purpose |
|---|---|
| `providers.ProviderPreset`, `providers.ProviderAPIStyle` | Endpoint, request format, and default models. |
| `providers.ProviderCredential`, `providers.ProviderStatus`, `providers.ProviderError` | Credentials, status, and errors. |
| `providers.ProviderModel` | Name, capabilities, and metadata. |
| `providers.ProviderLimits`, `providers.ProviderLimit`, `providers.ProviderLimitWindow` | Usage report, limit row, and reset window. |
| `providers.ProviderLimitKind`, `providers.ProviderLimitPrecision`, `providers.ProviderLimitScope`, `providers.ProviderLimitSource`, `providers.ProviderLimitStatus` | Values in usage reports and limit rows. |
| `providers.ProviderWindowKind`, `providers.ProviderWindowUnit` | Values in reset windows. |

### Editor types

[Install `vis-agent`](python-sdk.md#install-the-sdk) in your editor's Python environment. Match the engine
SDK. Pin the exact `VIS_PYTHON_SDK_VERSION` for betas. For source builds, run
`uv pip install "$(tools/sdk-source)"` from the Vis checkout.

After an upgrade, run `uv lock --upgrade-package vis-agent`, then `uv sync`. Check for a mismatch with
`vis-agent doctor`.

## Settings

`ext.setting(name, *, label, default, ...)` returns a `Setting`. Use `Setting.get()` in a bound call.
Gateway records use `types.Setting`.

```python
include_details = ext.setting("include_details", label="Include details", default=False)

@ext.tool
async def report() -> str:
    """Read the inventory report."""
    return "12 gears in stock" if include_details.get() else "Inventory available"
```

| Option | Meaning |
| --- | --- |
| `type="choice"` and `choices` | Allowed choices. |
| `scopes` | Where people can set the value. |
| `description` | Help text. |
| `parent` | Group for related settings. |
| `is_secret=True` | Marks a secret value. A project extension cannot have one. |
| `on_change` | Receives the old value, new value, and scope. |

Vis leaves out a setting that it cannot read. The settings page names it under the extension.

[Change settings through the gateway](configuration-api.md).

## Tools

`@ext.tool` exports a function. `ext.expose(obj, name=...)` exports a namespace. Set method metadata with
`@ext.method(...)`.

| Option | Effect |
| --- | --- |
| `name` | Changes the exported name. |
| `is_hidden=True` | Hides the tool from the normal catalog. |
| `detachable=False` | Keeps the tool attached to the call. |
| `tag` | [Describes the effect](extension-design.md#choose-a-useful-tool-boundary). |

### Reserved tool names

These names belong to Vis. An extension with one of them does not load, and a client cannot register
one. The message names your tool and the name that it collides with. Rename the tool.

| Names | Purpose |
| --- | --- |
| `ls`, `show`, `edit`, `grep` | Files. |
| `bash`, `bash_operation`, `bash_wait` | The shell. On Windows: `powershell`, `powershell_operation`, `powershell_wait`. |
| `attach`, `visualize`, `list_attachments`, `get_attachment`, `read_attachment`, `show_attachment` | Attachments. |
| `doc`, `apropos` | Help. |
| `ask_form`, `app.open`, `app.operation`, `view.media` | Forms, apps and views. |
| `council.run`, `council.cancel`, `council.changed`, `council.ask`, `council.answer`, `council.result`, `council.record`, `council.publish`, `council.read`, `council.threads`, `council.get`, `council.members` | The Council. |
| `task.wait`, `task.operation` | Tasks. |
| `update_goal`, `fold_session`, `read_session`, `read_text`, `secrets.list`, `secrets.get` | The session. |
| `gather`, `ctx`, `py3` | The session language. |

- `app` is not free, because of `app.open`. `edit.lines` is not free, because of `edit`. `app.close`
  is free.
- `.`, `/`, `-` and `_` are the same character here: `task_wait` is `task.wait`.
- The keywords and the built-in names of the session language are reserved too, such as `print`,
  `open` and `list`.
- Two extensions cannot have the same tool name. The second one does not load.
- A client can register a tool before an extension with the same tool name loads. Then the
  extension does not load. When the client is gone, reload the extensions.

A tool of an installed extension has the alias before its name: `inventory/edit` is free. A group
has its own name in that place. A tool of an extension file has no alias, so `edit` is not free there.

### Name durations `timeout`

A model or a person types tool parameters. Take a duration in seconds as a float, and name it
`timeout`. A parameter name may not end in `_ms`, `_s`, `_sec`, `_secs` or `_seconds`.

- The Rust SDK refuses such a name when it writes the manifest.
- The gateway still loads a client extension with such a name, and shows the session a warning.

Wire and stored values differ: a duration there is integer milliseconds named `<name>_ms`.

## Tool contracts

Annotate inputs and returns. Use dataclasses for records and specify list and dictionary item types.
[Tool docstrings](extension-design.md#describe-structure-once)

### Catalog records

`types.Catalog(ext)`
[reads declarations and builds help](extension-design.md#typed-catalog-and-generated-help) without running
tools.

| Names | Purpose |
| --- | --- |
| `types.ToolSpec`, `types.NamespaceSpec`, `types.HelpDocument` | Tools, namespaces, and help. |
| `types.FieldSpec`, `types.ParameterSpec`, `types.TypeSpec` | Fields, parameters, and types. |
| `types.ToolTag` | Identifies an observation or mutation. |
| `types.JSONInput` | Data that can convert to JSON. |
| `types.JSONValue` | Data already in JSON form. |

### Compact model schemas

In the sandbox, `tool.contract` keeps full metadata in `parameters` and `returns`. `doc()` shows the
signature, defaults, tag, and description. **Model schemas** shows each shared schema once, up to 2,048
characters total.

### Supported types and unresolved annotations

| Type or display | Meaning or fix |
| --- | --- |
| Dataclasses, unions, named literals, tuples, common containers | Supported. Recursive records use references. |
| `tuple[T, ...]` | One item type and `variadic: true`. Fixed tuples keep each item type. |
| `Name (opaque)` | Known class without field details. |
| `Name (unresolved)` | Vis couldn't safely resolve the annotation. Define result and forward-referenced classes at module level. |

Vis loads entries as if they start with `from __future__ import annotations`. Add it to tool-defining
packages and helpers. Vis resolves annotations without evaluating expressions, including deferred
annotations in Python 3.14. For cross-module decorators, check decorator metadata if resolution fails.

### Defaults and introspection

`doc()` shows published inputs and results. Signature defaults are public. Resolve credentials and do work
in the callback. Inspection skips custom `repr()` and factories. Opaque defaults and values beyond the
inspection limit show as `...`. Omit the argument for the real default. `Ellipsis` passes a value.
[Document defaults](extension-design.md#document-default-behavior).

### Field-backed sequences

Mark one list or tuple field with `types.Items`. Sandbox iteration, indexing, slices, and `len()` use it.
Other fields stay available by name.

```python
from dataclasses import dataclass
from typing import Annotated
from blockether.vis.types import Items

@dataclass
class Stock:
    parts: Annotated[list[str], Items]
    warehouse: str

@ext.tool
async def stock() -> Stock:
    """List the parts at the main warehouse."""
    return Stock(parts=["gear", "shaft"], warehouse="main")
```

### Activity presentation

Set `activity=activity.Activity(...)` on `@ext.tool` or `@ext.method` and label the operation. `render` can
return an `activity.ActivityPresentation` with a headline, summary, and content. `activity.publish` replaces
it during the call. The tool result stays intact.

| Records | What you build |
| --- | --- |
| `activity.Activity`, `activity.ActivityPresentation`, `activity.ActivitySection`, `activity.ActivityBlock` | Declarations, presentations, and blocks. |
| `activity.ActivityText`, `activity.ActivityHeading`, `activity.ActivityMarkdown`, `activity.ActivityCode`, `activity.ActivityDiff`, `activity.ActivityTable` | Text and structured output. |
| `activity.ActivityFile`, `activity.ActivityImage`, `activity.ActivityVideo`, `activity.ActivityAudio` | Files and media. |
| `activity.ActivityProgress`, `activity.ActivityShell`, `activity.ActivityShellLine`, `activity.ActivityTally`, `activity.ActivityTallySegment` | Progress, shell output, and counts. |
| `activity.ActivityCompare`, `activity.ActivityCompareRow`, `activity.ActivitySteps`, `activity.ActivityStep`, `activity.ActivityBadge`, `activity.ActivityBadgeItem` | Comparisons, steps, and badges. |

| Use | Record or option |
| --- | --- |
| Match the display in each client | Use a block with the same name as its [component](components.md). |
| Show test results | Use `ActivityTally` for counts, `ActivitySection` for each failure, and `ActivityCompare` for expected and actual values. |
| Show outer test names | `trail` shows up to 8, dimmed before the headline. |
| Number and mark lines | Set `start_line` and `marks` on `ActivityCode`. |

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

Receipt records include `activity.ActivityReceipt`, `activity.ActivityArgumentGroup`,
`activity.ActivityCounts`, `activity.ActivityDiffLine`, `activity.ActivityEvidence`,
`activity.ActivityGroup`, `activity.ActivityProjection`, `activity.ActivityResource`, and
`activity.ActivityRow`.

### Link receipts for one operation

Reuse the resource ID across tools.

### Report checks and outside effects

Show results and evidence in the [Activity](extension-design.md#design-the-activity-with-the-tool).

## Prompts and discovery

`prompt` is fixed text that tells the agent when to use a tool. An extension with tools or groups must have
one. Tool availability depends on registration and the `activation` callback, which controls when the
extension applies. The `context` callback (`ctx=` in a script) returns text for this session, up to 16 KiB,
or `None`. Vis adds that text after the prompt. Keep credentials out of prompts and context text. `apropos()` searches only the public name and first docstring sentence.
It shows that sentence as a preview.

The call context contains `session.id` only for calls bound to a session. It does not grant file access.
The SDK accessors are `CallContext::session_id()` and `(vis/session-id)`.
Hook arguments are separate from this context.
The host calls the context callback when it builds the session prompt, only for the prompt's audience.

## Slash commands

`@ext.slash(name, description=..., usage=..., saveable=False)` passes argument text to the callback. Return
text, `slash.ok(text, body=None, data=None)`, or `slash.error(text, body=None, data=None)`.

```python
from blockether.vis import slash

@ext.slash("stock", description="Show the inventory count.", usage="PART")
async def stock_command(args: str):
    return slash.ok(f"Count: {await quantity(args.strip())}")
```

## Automations

`@ext.automation(key, triggers=..., name=..., description=..., session="temporary", push=True, enabled=True)`
runs the callback in the run's session. Model calls can cost money. [Triggers and targets](automations.md)

## Key bindings

| Target | Declaration |
| --- | --- |
| Slash command | `ext.keybinding(key, command=..., label=..., group=...)` |
| Terminal action | Pass `action` and omit `command`. |
| Python callback | `@ext.keybinding(key, label=..., group=...)` |

[List or run bindings from a script](sessions-api.md#read-the-key-bindings).

## Session apps

`@ext.app(placement="session", key=..., title=...)` adds an app to eligible sessions. Optional fields are
`icon`, `surfaces`, and `roles`. Call [`View.open`](live-views.md) in the callback.

## Global apps

Use `@ext.app(placement="global", key=..., title=...)` for apps outside a session. Open them with
`View.open(..., placement="global", key=...)`. The callback has no default session.

## Signals between processes

| Call or field | Behavior |
| --- | --- |
| `events.publish(topic, data=None, *, scope="session")` | Sends JSON to subscribers. |
| `events.subscribe(pattern, *, scope="session")` | Returns a `types.Subscription` with an ID and pattern. It yields `events.Signal` records. Call `close()` when done. |
| Scope | Match both calls. Use `scope="global"` across sessions. Signals stay in gateway memory without replay. |
| Topics and patterns | Join words with `.`. A pattern's `*` matches one word. A final `#` matches zero or more. Limit 200 characters. |
| Data | Up to 64 KiB of UTF-8 JSON. |

```python
from contextlib import closing
from blockether.vis import events

with closing(events.subscribe("inventory.*", scope="global")) as signals:
    for signal in signals:
        print(signal.topic, signal.data)
        break
```

From another bound process with the same owner, call
`events.publish("inventory.changed", {"part": "gear"}, scope="global")`. The reader exits on the first
match.

## Op hooks

| Option or return | Behavior |
| --- | --- |
| `@ext.hook(when="before", op=...)` or `@ext.hook(when="after", op=...)` | One or more operations: `py3`, a session tool, a door handle, or `fs_access`. The callback gets `op` and `args`. |
| `is_async=True` | Lets the result return without waiting for the after hook. |
| `py3` after hook | Runs when the block returns and sees disk writes. Child processes can still write afterward. Cancellation skips it. |
| `hooks.block(reason, hint=...)` | Return from an active before hook to refuse the operation. |
| `hooks.repair(source, notes=...)` | Supply replacement source and a list of reasons in an active callback. |

### Ask before a path is used

A before hook with `op="fs_access"` gets `path` and `operation` (`file-read` or `file-write`). It gates
reads through `show`, `grep`, `ls`, `attach`, and filesystem API routes, and writes through tools like
`edit`. Python's `open(path, "w")` bypasses the gate. Sandbox roots still apply.

### Add environment variables to a tool call

Return `hooks.env(variables)` from a before hook. Read them with `context.call_env()`. Set a value to `None`
to remove it from the inherited environment.

## Durable state

The gateway keeps JSON by owner across restarts. Extensions and scripts have separate state. Use
`state.get(key, default=None)` and `state.set(key, value)`.

| Operation | Result |
|---|---|
| `state.get` | Read a value. Return the default only if the key is absent. |
| `state.set` | Add or replace one value. |
| `state.update` | Add or replace keys from a mapping. |
| `state.delete` | Remove a key. |
| `state.pop` | Remove and return a value, or return the default. |
| `state.keys` | List keys. |
| `state.items` | List key-value pairs. |
| `state.clear` | Remove all keys for the owner. |

## Logging and notifications

Vis installs a worker handler for `logging.getLogger(__name__)`. `notify.info`, `notify.success`,
`notify.warn`, and `notify.error` take `text` and optional `title`, `duration` in seconds, `notice_id`, and `scope`.
Reuse `notice_id` to replace a message. Use `scope="global"` for all open sessions.

## Asking the human and showing live work

| Call | Behavior |
| --- | --- |
| `hitl.ask(title, *nodes, **options)` | Waits for a [form answer](human-input.md). |
| `View.open(title, *nodes, on_event=...)` | Opens a [live view](live-views.md) without waiting for a form answer. |
| `view.update(*nodes)` | Replaces the view's contents. |
| `view.close()` | Closes the view when work ends. |

`hitl.Answer` is also `types.Answer`. [Status, values, and secrets](human-input.md#the-answer)

### Component lookup

`ui` builds form and view nodes. `ui.limit` reports bounds. [Common builders and fields](components.md)

| Kind | Builders |
| --- | --- |
| Output and media | `ui.diff`, `ui.image`, `ui.media`, `ui.picture` |
| Apps and interactive layouts | `ui.app`, `ui.thread`, `ui.scene`, `ui.canvas` |

## Environment

Vis resolves required `Extension(..., permissions={"env": [...]})` variables at load.

| Call | Result |
| --- | --- |
| `context.env(name, default=None)` | Environment variable or the default. |
| `context.provider()` | Current call's provider, if any. |
| `context.is_detached()` | Whether the callback has detached from its turn. |
| `context.routes()` | Low-level `Routes` of the current client binding. |
| `aio.context.routes()` | Async routes for an async callback. |

Prefer named SDK operations. Keep secrets out of logs, results, and notifications.

| Call | Effect |
| --- | --- |
| `secrets.reveal(handle)` | Reads a secret returned by a form. |
| `secrets.forget(handle)` | Removes a secret's cached value. |
| `secrets.write_file(path, text)` | Writes a private file on the machine that calls it. |

## Session root

`context.session_root()` returns a `pathlib.Path`. `context.vc_files()` lists Git-visible files or
returns `None` without local Git data. Use `fs` to pick a session.

## Project root

`context.project_root()` returns the extension's project path. It can differ from `context.session_root()`
with several repositories.

## Python environment

`python.environment()` reports the project environment. `python.dependency_sync()` reports sync settings.
`python.runtime()` gives Python and uv commands for the project.

## Find and read sessions

`Session.current()` gets the bound session. `Session.list` lists or searches. `Session.get` gets a handle by
ID. `Session.get(id).history()` returns the same index as `read_session`; `text.read()` reads a
whole text. [Read session and turn records](sessions-api.md#read-the-history-of-a-session).

## Create and control sessions

Use `Session.create(provider=..., model=..., group=...)`, then `Session.run` on the handle to send a request
and wait. Turns can cost model tokens. Some operations need owner or gateway permissions beyond the
extension's.

## Call other session tools

| Call | Effect |
| --- | --- |
| `tools.inventory.quantity("gear")` | Calls a tool the session already has. |
| `tools.get("inventory")` | Gets a namespace by name at runtime. |
| `tools.call("inventory.quantity", ("gear",), {})` | Calls a tool by exact name. |

To run a command, use [`Shell`](#filesystem-and-processes).

## Attachments

Sources use `types.AttachmentFigure` and `types.AttachmentImage`. Publish callback output with
`Attachment.publish(source, ...)`. Stage bytes for a later turn with
`Attachment.upload(content, filename=..., media_type=..., session=...)`.
[List and read turn files](sessions-api.md#read-the-files-of-a-turn).

## Filesystem and processes

Paths start at the session root. Pass `session=` to pick another session. Check its access policy
before writing or deleting. The engine enforces it.

| Operation | Result |
|---|---|
| `fs.read`, `fs.read_text` | Read bytes or text. `fs.read_text` defaults to UTF-8. |
| `fs.write` | Write bytes or text. Pass `append=True` to append. |
| `fs.list` | List directory entries. |
| `fs.copy`, `fs.move` | Copy or move a file. |
| `fs.remove`, `fs.mkdir` | Remove a path or create a directory. |
| `fs.stat`, `fs.exists` | Read metadata or check for a path. |

`Shell(command, ...)` starts a process using Bash on Unix and PowerShell 7 on Windows. Set `is_jailed=True` for the session jail. The constructor timeout
limits the process. A `Shell.wait` timeout ends only the wait.

| Call | Effect |
| --- | --- |
| `Shell.wait(timeout=...)` | Waits for a `types.ShellResult`. |
| `Shell.poll()` | Checks for a result without waiting. |
| `Shell.stdout`, `Shell.stderr` | The whole text of that stream so far, also while the process runs. |
| `Shell.type(text)` | Sends input and returns a `types.ShellStatus`. |
| `Shell.stop()` | Stops the process and returns a `types.ShellStatus`. |
| `Shell.list()` and `Shell.attach(id)` | Find or reuse a handle. |

```python
from blockether.vis import Shell

shell = Shell("git status --short", is_jailed=True)
result = shell.wait(timeout=15)
print(result.exit, result.stdout, result.stderr)
```

`types.ShellResult` has the exit and the whole text of both streams. The two streams are never mixed. Add
`2>&1` to the command when you need one text in the order it came. A terminal (`is_tty=True`) has one
stream, so all its text is in `stdout`. Over 16 MB, a stream keeps its first 4 MB and last 12 MB.

With `AsyncClient`, use `aio.Shell`. Await its operations, and `await shell.stdout`.

```python
from blockether.vis import aio

async def read_status():
    shell = aio.Shell("git status --short", is_jailed=True)
    result = await shell.wait(timeout=15)
    print(result.stdout)
```

### Toolchain grants

| Grant | How it works |
| --- | --- |
| Fixed path | Declare it in `permissions.files` of `vis-extension.json`. [Permissions](extension-packages.md#permissions) |
| Host-specific path | At load, call `ext.grant(path, mode="read", reason=...)`. Only installed packages can add these paths. Vis checks path and mode. Grants apply only to the extension's jailed child processes. Use `mode="read_write"` only where the tool writes. [Process jail](jail.md) |
| Worker session files | Add to `permissions.files` in `vis-extension.json`, for example `{"path":"${root}","mode":"read","reason":"Read project reports."}`. Review permissions before installing. Reinstall after changing the manifest. |
| Loose extension call | `access.request("exec", "git")` checks a declared executable. It does not queue a request. [Loose extension access](extension-packages.md#access-for-a-loose-extension) |
| Approved worker | Starts in the session root and can read it and the session's configured roots. Use `read_write` only for changes to project files. Session jail rules still apply. The grant covers workers in a session only. |

### Background work and reload

`context.run_in_thread(fn, *args)` passes the binding to a thread. `asyncio` tasks inherit it at start. Use
it only during the callback. Store durable data outside tasks because reload can restart workers.

## Async operations

Import `aio` and use `async for` for streams. UI builders and declarations are synchronous. `AsyncAgent`
runs an embedded agent with the async API.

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
| `testing.LocalBackend` | Binds tests to in-memory state when you select it. |
| `testing.LiveRecorder` | Captures live view operations and simulates events. |
| `testing.assert_tree` | Compares node trees. |
| `testing.bounds` | Reads node limits. |
| `testing.assert_catalog` | Checks exported tool names and tags. |

## Read and validate contracts

`contracts` works offline with synchronous calls and no client.

| Function | Result |
|---|---|
| `contracts.schema(name)` | A copy of a shipped JSON schema. |
| `contracts.definition(name, *path)` | A copy of the rule at a path below the schema's `$defs`. |
| `contracts.validate(name, value, *, definition=None)` | The original value after validation. Invalid data raises `ValueError`. |
| `contracts.media_type(data, kind)` | The media type of matching bytes, or `None` if they don't match. |
| `contracts.node_picture_bytes(node)` | Image size limit in bytes for the node. |
| `contracts.node_media_bytes(node)` | Audio or video size limit in bytes for the node. |

## Errors

Catch `errors.VisError` for all SDK errors. Use a specific error when you can recover.

| Error | What to check |
|---|---|
| `errors.NotSupported` | Check whether the backend supports the operation. |
| `errors.NotBound` | Enter a client context or run inside a Vis callback. |
| `errors.NoSession` | Pass a session or bind one to the client. |
| `errors.ViewClosed` | The view closed during a node operation. |
| `errors.NoCall` | Run the operation in a tool, slash command, or hook callback. |
| `errors.WrongClient` | Use the owning client and its sync or async API. |
| `errors.PermissionDenied` | Check the gateway's policy for the operation. |
| `errors.ExtensionNotFound` | Add one `Extension` to the module or expose an entry point. |
| `errors.AmbiguousExtension` | Keep one declaration in the module. |
| `errors.TransportError` | Check the connection and that the client is still open. |
| `errors.VisTimeout` | Check whether remote work continues after the deadline. |
| `errors.ProtocolError` | Check SDK and engine compatibility and the peer's reply. |
| `errors.GatewayError` | Read `status` and `code` for the reason. |
| `errors.StructuredOutputError` | Read `errors` on the exception for validation details. |
| `errors.InstallError` | Check engine availability and access to the release download. |
