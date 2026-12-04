# Extension API

Declare tools, commands, and callbacks with one `Extension` object. Use the same Python API
inside a callback that you use in a script connected to Vis.

## When to use

- **Your extension must add a tool.** Read [Registration](#registration) and [Tools](#tools).
- **People need to change your extension's behavior.** Add [Settings](#settings).
- **Your tool must read a file or run a command.** Read [Filesystem and processes](#filesystem-and-processes).
- **Your tool needs a person to approve work.** Read [Asking the human and showing live work](#asking-the-human-and-showing-live-work).
- **Your program must check a Vis record before it uses it.** Read [Read and validate contracts](#read-and-validate-contracts).

To connect a Python program to Vis, read [Python SDK basics](python-sdk.md).

## Build metadata

Vis sets these globals in extension entry files and in `py3`:

| Global | Meaning |
|---|---|
| `VIS_VERSION` | Version of the loaded Vis build. |
| `VIS_SHA_RELEASE` | Commit of the build, or `None` if unavailable. A local build can include `-dirty`. |
| `VIS_PYTHON_RUNTIME_VERSION` | Version of the embedded Python runtime library, not the CPython version. |
| `VIS_PYTHON_SDK_VERSION` | Version of the SDK that the engine bundles. |

The version can be `dev` in a source build. Installing a different version with pip does not change the bundled SDK.

## Registration

Put one `Extension` at module level. Vis finds it when it loads the module.
`errors.ExtensionNotFound` means the module has no declaration. `errors.AmbiguousExtension` means it has more than one.
A package can also expose the object as an entry point in `vis.extensions`, such as `my_package.extension:ext`.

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

`Extension(name, *, description, ...)` also accepts `version`, `prompt`, `env`, `activation`, `kind`,
`prompt_audience`, and `ctx`. Declarations do not run your callback at import time.
For a provider or network filter, use `ext.provider(...)` or `ext.network_filter`.
Read [Provider extensions](provider-extensions.md) for the provider contract.

### Provider authoring records

Import `providers` to declare custom model services with `ext.provider`. Its records describe
provider callbacks. They are separate from the `types` records read from the gateway.

| Names | Purpose |
|---|---|
| `providers.ProviderPreset`, `providers.ProviderAPIStyle` | Endpoint, request format, and default models. |
| `providers.ProviderCredential`, `providers.ProviderStatus`, `providers.ProviderError` | Credential, status, and error records. |
| `providers.ProviderModel` | Model name, capabilities, and metadata. |
| `providers.ProviderLimits`, `providers.ProviderLimit`, `providers.ProviderLimitWindow` | Usage report, limit row, and reset window. |
| `providers.ProviderLimitKind`, `providers.ProviderLimitPrecision`, `providers.ProviderLimitScope`, `providers.ProviderLimitSource`, `providers.ProviderLimitStatus` | Usage report and limit row values. |
| `providers.ProviderWindowKind`, `providers.ProviderWindowUnit` | Reset window values. |

### Editor types

Install `vis-agent` in your editor's Python environment. Match the SDK version to the engine version.
Use [Python SDK basics](python-sdk.md#install-the-sdk) to set up the environment.
For a beta, pin the exact `VIS_PYTHON_SDK_VERSION` in your development environment.
For a source build, install `packages/vis-agent` from the same checkout.

After a Vis upgrade, run `uv lock --upgrade-package vis-agent` and `uv sync` to update the editor types.
Use `vis-agent doctor` to check for a version mismatch.

## Settings

Use `ext.setting(name, *, label, default, ...)` and keep the returned `Setting`.
`Setting.get()` reads the current value in a bound call. `types.Setting` is the gateway record, not the declaration.

```python
include_details = ext.setting("include_details", label="Include details", default=False)

@ext.tool
def report() -> str:
    """Read the inventory report."""
    return "12 gears in stock" if include_details.get() else "Inventory available"
```

For a choice, pass `type="choice"` and `choices`. The `scopes` option limits where a person can set the value.
Use `description` for help and `parent` to group related settings. Pass `is_secret=True` for a secret value.
If you supply `on_change`, it receives the old value, the new value, and the scope.
See [Configuration API](configuration-api.md) for settings that a script manages through the gateway.

## Tools

`@ext.tool` exports a function. Use `name` to change its exported name.
Use `is_hidden=True` to hide it from the normal catalog. Use `detachable=False` to keep it attached to the call.
Use `tag` to tell Vis if the tool observes state or changes it. A tag does not give permission.

For a namespace of methods, use `ext.expose(obj, name=...)`. Place `@ext.method(...)` on the exported methods
whose metadata you need to change.

## Tool contracts

Use type annotations on each argument and on the return value. Use a docstring to say what a caller gets.
A dataclass can describe a record. Use typed item fields instead of untyped lists or dictionaries.

### Catalog records

`types.Catalog(ext)` reads an extension's tool declarations without calling the tools.
`types.ToolSpec`, `types.NamespaceSpec`, and `types.HelpDocument` describe tools, groups, and help.
`types.FieldSpec`, `types.ParameterSpec`, and `types.TypeSpec` describe values and their fields.
`types.ToolTag` identifies an observation or a mutation. `types.JSONInput` describes data that
can convert to JSON. `types.JSONValue` describes data that is already JSON.

### Compact model schemas

In the sandbox, use `tool.contract` to read the full argument and return metadata.
`doc()` shows the signature, parameter defaults, effect tag, and description. It shows each shared record schema once.
The generated **Model schemas** section has a limit of 2,048 characters. The limit does not change the contract.
Use the `parameters` and `returns` fields of `tool.contract` for types that do not fit in the display.

### Supported types and unresolved annotations

The tool contract describes dataclasses, unions, named literals, tuples, and common containers.
`tuple[T, ...]` has one item type and `variadic: true`. A fixed-length tuple keeps each item type.
A recursive record uses a reference. `Name (opaque)` means Vis knows the class but not its fields.
`Name (unresolved)` means Vis could not resolve the annotation safely.

For a result class or forward reference, define the class at module level.
Add `from __future__ import annotations` to package modules that export tools.

### Defaults and introspection

A signature default is the value a caller gets when it leaves out that argument.
Do not read a secret or perform work in a signature default. Resolve the value in the callback.
Check the published catalog with `doc()` to verify the arguments and result.

### Field-backed sequences

Mark one list or tuple field with `types.Items`. Iteration, indexing, slices, and `len()` then use that field
when a caller reads the result in the Python sandbox. The other fields stay available by name.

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

Set `activity=activity.Activity(...)` on `@ext.tool` or `@ext.method`.
Use a label to describe the operation. A `render` callback can return an `activity.ActivityPresentation`
with a headline, a summary, and content. To replace the presentation while the tool runs, call `activity.publish`.
The tool result stays separate from the presentation.

**Author a presentation.** `activity.Activity`, `activity.ActivityPresentation`, `activity.ActivitySection`,
`activity.ActivityBlock`, `activity.ActivityText`, `activity.ActivityHeading`,
`activity.ActivityMarkdown`, `activity.ActivityCode`, `activity.ActivityDiff`,
`activity.ActivityTable`, `activity.ActivityFile`, `activity.ActivityImage`,
`activity.ActivityVideo`, `activity.ActivityAudio`, `activity.ActivityProgress`,
`activity.ActivityTerminal`, `activity.ActivityTerminalLine`, `activity.ActivityTally`,
`activity.ActivityTallySegment`, `activity.ActivityCompare`, `activity.ActivityCompareRow`,
`activity.ActivitySteps`, `activity.ActivityStep`, `activity.ActivityBadge`,
`activity.ActivityBadgeItem`.

An Activity block and the [component](components.md) of the same name look the same in each
client. A test run is a good example. Show the counts as `ActivityTally`, and give each failing test
its own `ActivitySection`. Put the outer test names in `trail`, which shows them dim before the
headline, at most 8 names. Show the expected and actual values as `ActivityCompare`. Give
`ActivityCode` a `start_line` and `marks` to show line numbers and to mark the failing line.

```python
from blockether.vis import activity

activity.ActivityPresentation(
    "Run tests",
    "1 failed, 41 passed",
    (activity.ActivityTally((activity.ActivityTallySegment("passed", 41, "ok"),
                             activity.ActivityTallySegment("failed", 1, "error"))),),
    (activity.ActivitySection(
        "restores its files",
        "runtime_test.clj:82 · Expected: (= :ok (:status result))",
        (activity.ActivityCompare((
            activity.ActivityCompareRow("expected", ":ok", "ok", "clojure"),
            activity.ActivityCompareRow("actual", ":error", "error", "clojure"))),),
        trail=("runtime-test", "runs a turn")),),
)
```

**Read a receipt.** `activity.ActivityReceipt`, `activity.ActivityArgumentGroup`, `activity.ActivityCounts`,
`activity.ActivityDiffLine`, `activity.ActivityEvidence`, `activity.ActivityGroup`,
`activity.ActivityProjection`, `activity.ActivityResource`, `activity.ActivityRow`.

### Link receipts for one operation

Pass the same resource ID when several tools report on one operation. A program can read receipts later with
the [Sessions API](sessions-api.md#read-activity-history).

### Report checks and outside effects

State what you checked and what you changed. Put outcomes and evidence in the presentation, not only in logs.
Use [Extension design](extension-design.md#design-the-activity-with-the-tool) to choose the content.

## Prompts and discovery

Use `prompt` to tell the agent when to use your tools. A prompt does not make a tool available by itself.
Use an activation callback to decide when the extension applies. Use `ctx` to contribute session context.
Do not put credentials in prompts or in context that the model sees.

## Slash commands

Use `@ext.slash(name, description=..., usage=..., saveable=False)`. The callback receives the argument text.
Return text or use `slash.ok(text, body=None, data=None)` and `slash.error(text, body=None, data=None)`.

```python
from blockether.vis import slash

@ext.slash("stock", description="Show the inventory count.", usage="PART")
def stock_command(args: str):
    return slash.ok(f"Count: {quantity(args.strip())}")
```

## Automations

Use `@ext.automation(key, triggers=..., name=..., description=..., session="temporary", push=True, enabled=True)`.
Vis calls the function in the session of the run. If a callback calls a model, the model call can cost money.
See [Automations](automations.md) for trigger and target rules.

## Key bindings

Use `ext.keybinding(key, command=..., label=..., group=...)` to bind a slash command.
For a terminal action, pass `action` instead of `command`.
For a Python callback, use `@ext.keybinding(key, label=..., group=...)`.
Use [Sessions API](sessions-api.md#read-the-key-bindings) to list and run bindings from a script.

## Session apps

Use `@ext.app(placement="session", key=..., title=...)` to add an app to each eligible session.
You can also pass `icon`, `surfaces`, or `roles`. In the callback, create the view with `View.open`.
See [Live views](live-views.md) for the view lifecycle and component options.

## Global apps

Use `@ext.app(placement="global", key=..., title=...)` for an app outside a session.
Open the callback's view with `View.open(..., placement="global", key=...)`.
A global callback does not have a default session.

## Signals between processes

`types.Subscription` has the subscription ID, topic pattern, and a `close()` method.

`events.publish(topic, data=None, *, scope="session")` delivers a JSON value to subscribers.
`events.subscribe(pattern, *, scope="session")` gives an iterator of `events.Signal` records.
Use the same scope on both sides. `scope="global"` selects messages across sessions.
Close the iterator when your program stops listening.

Join topic words with `.`. In a pattern, `*` matches one word and a final `#` matches zero or more words.
A topic or pattern can have at most 200 characters. Its data must fit in 64 KiB of UTF-8 JSON.
The gateway keeps signals in memory and does not replay them.

```python
from contextlib import closing
from blockether.vis import events

with closing(events.subscribe("inventory.*", scope="global")) as signals:
    for signal in signals:
        print(signal.topic, signal.data)
        break
```

From another bound process with the same owner, call `events.publish("inventory.changed", {"part": "gear"}, scope="global")`.
The reader exits after the first matching signal.

## Op hooks

Use `@ext.hook(when="before", op=...)` or `@ext.hook(when="after", op=...)`.
Use one operation name or a sequence of names. An operation is `py3`, the name of a tool of the
session, the name of a handle of a door, or the gate `fs_access`. `py3` runs when the whole block
returns. An after hook with `is_async=True` does not delay the result. A hook receives the
operation record with `op` and `args`.

A `py3` after hook runs after the whole block, and it sees the writes that are on disk when it
runs. A child process that the block started can still write after that moment. A cancelled block
runs no after hook.

Return `hooks.block(reason, hint=...)` from a before hook to refuse the operation.
Use `hooks.repair(source, notes=...)` to supply replacement source with a list of reasons.
These replies need an active callback.

### Ask before a path is used

Register a before hook with `op="fs_access"` to refuse a path. Its arguments are `operation` and
`path`. `operation` is `file-read` or `file-write`, never a tool name.

Vis asks this gate for every file read and file write. The reader is a tool such as `show`, `grep`,
`ls` or `attach`, or a route of the filesystem API. The writer is a tool such as `edit`. An
`open(path, "w")` inside a Python block stays bounded by the sandbox roots, and the gate does not
see it.

### Add environment variables to a tool call

Return `hooks.env(variables)` from a before hook to add environment variables to that call.
Use `context.call_env()` to read them. A `None` value removes an inherited variable.

## Durable state

Use `state.get(key, default=None)` and `state.set(key, value)` to store JSON values under your owner name.
The gateway keeps the values across restarts. Extension state and script state are separate.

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

Use `logging.getLogger(__name__)` for diagnostics. Vis installs a logging handler for extension workers.
Use `notify.info`, `notify.success`, `notify.warn`, or `notify.error` for a message a person must see.
Each takes `text`, with optional `title`, `duration_ms`, `notice_id`, and `scope`.
Reuse a `notice_id` to replace a notification. Use `scope="global"` for all open sessions.

## Asking the human and showing live work

Use `hitl.ask(title, *nodes, **options)` to ask a question and wait for the person's response.
The `hitl.Answer`, also available as `types.Answer`, is false when the person did not submit.
Read the values with `answer.values`. For passwords, use a secret field and read its value with `answer.reveal(name)`.

Use `View.open(title, *nodes, on_event=...)` to open a view without waiting for a form answer.
Use `view.update(*nodes)` to replace its contents. Close the view with `view.close()` when the work ends.
Use `ui` to build nodes and `ui.limit` to read their limits. See [Components](components.md) for fields.

### Component lookup

Build components with `ui` and pass the results to `hitl.ask` or `View.open`.
[Components](components.md) describes the accepted fields and their limits.

**Text and layout.** `ui.heading`, `ui.paragraph`, `ui.plaintext`, `ui.code`, `ui.link`, `ui.divider`, `ui.flex`,
`ui.grid`, `ui.section`, `ui.collapsible`, `ui.dialog`, `ui.menu`, `ui.card`.

**Input and actions.** `ui.button`, `ui.password`, `ui.multiline`, `ui.select`, `ui.toggle`, `ui.checkbox`,
`ui.slider`, `ui.datetime`, `ui.otp`.

**Status and data.** `ui.status`, `ui.progress`, `ui.stat`, `ui.steps`, `ui.timeline`, `ui.badge`, `ui.listing`,
`ui.chart`, `ui.output`, `ui.table`, `ui.diff`, `ui.spinner`, `ui.tally`, `ui.compare`.

**Media.** `ui.image`, `ui.media`, `ui.picture`.

**Apps and interactive layouts.** `ui.app`, `ui.thread`, `ui.scene`, `ui.canvas`, `ui.board`, `ui.limit`.

## Environment

List required variables in `Extension(..., env=[...])`. Vis resolves them when it loads the extension.
Read an environment variable with `context.env(name, default=None)`.
`context.provider()` reports the provider for the current call, if there is one.
`context.is_detached()` tells a callback if it has detached from its turn.

Use `secrets.reveal(handle)` to read the secret that a form returned. Use `secrets.forget(handle)` to remove
its cached value. Use `secrets.write_file(path, text)` to write a private file on the machine that calls it.
Do not copy secret values into logs, tool results, or notifications.

`context.routes()` gives you the low-level `Routes` of the current client binding.
Use `aio.context.routes()` to get async routes in an async callback. Prefer a named SDK operation when available.

## Workspace root

`context.workspace_root()` returns the current workspace as a `pathlib.Path`.
`context.workspace_files()` returns the files that Git sees in that workspace. It returns `None` if the backend cannot read local Git data.
Use `fs` for files in the workspace of an explicit session.

## Project root

`context.project_root()` returns the path of the project that owns the extension. It can differ from
`context.workspace_root()` in a workspace that includes more than one repository.

## Python environment

`python.environment()` reports the project's Python environment setting.
`python.dependency_sync()` reports its dependency sync setting.
`python.runtime()` gives you the commands for Python and `uv`. Use `runtime.python(*args, shared=True)`
or `runtime.uv(*args, shared=True)` to build the argument list for the shared environment.

## Find and read sessions

`Session.current()` finds the session bound to the callback. `Session.list` searches or lists sessions.
`Session.get` gets a handle for an ID. Read [Sessions API](sessions-api.md) to inspect the session and its turns.

## Create and control sessions

Use `Session.create(provider=..., model=..., group=...)` to create a session.
Use `Session.run` on the handle to send a request and wait for the result. A turn can cost model tokens.
Some operations need owner or gateway permissions that an extension does not have.

## Call other session tools

Call `tools.inventory.quantity("gear")` to use a tool that the session already has.
For a namespace known only at runtime, use `tools.get("inventory")`.
For an exact tool name, use `tools.call("inventory.quantity", ("gear",), {})`.
`tools.bash(command, wait=seconds)` calls the session's `bash` tool and returns an SDK Future.
Use `handle.result(timeout=seconds)` to wait for the SDK Future. The sandbox handle uses
[`wait`](python-sandbox.md#bash-results) instead.

## Attachments

`types.AttachmentFigure` and `types.AttachmentImage` describe attachment source types.

Use `Attachment.publish(source, ...)` to publish output from the current callback.
Use `Attachment.upload(content, filename=..., media_type=..., session=...)` to stage bytes for a later turn.
Read the [Sessions API](sessions-api.md#read-the-files-of-a-turn) to list and read the files of a turn.

## Filesystem and processes

File operations accept a path relative to the session workspace. Pass `session=` to select a different session.
The engine checks the session's access policy. Review the policy before you write or remove a file.

| Operation | Result |
|---|---|
| `fs.read`, `fs.read_text` | Read bytes or text. `fs.read_text` uses UTF-8 by default. |
| `fs.write` | Write bytes or text. Pass `append=True` to append. |
| `fs.list` | List directory entries. |
| `fs.copy`, `fs.move` | Copy or move a file. |
| `fs.remove`, `fs.mkdir` | Remove a path or create a directory. |
| `fs.stat`, `fs.exists` | Read path metadata or check whether a path exists. |

`Bash(command, ...)` starts the process. Set `is_jailed=True` to apply the session's jail to the process.
Use `Bash.wait(timeout=...)` to get a `types.BashResult`, or `Bash.poll()` to check for one without waiting.
A timeout on `Bash.wait` does not stop the process. Set the constructor's timeout to limit the command itself.

Use `Bash.logs(offset=...)` to read a `types.BashLogPage`. Use `Bash.type(text)` to send input.
Use `Bash.stop()` to stop the process. Both `Bash.type()` and `Bash.stop()` return a `types.BashStatus`.
Use `Bash.list()` and `Bash.attach(id)` to find or reuse a handle.

```python
from blockether.vis import Bash

shell = Bash("git status --short", is_jailed=True)
result = shell.wait(timeout=15)
print(result.out)
```

In a program with `AsyncClient`, use `aio.Bash`. Await the handle's operations:

```python
from blockether.vis import aio

async def read_status():
    shell = aio.Bash("git status --short", is_jailed=True)
    result = await shell.wait(timeout=15)
    print(result.out)
```

### Toolchain grants

Use `ext.grant(path, mode="read", reason=...)` to request access to a host path for jailed child processes.
Use `mode="read_write"` only when the tool must write to the path. See [Jail](jail.md) for the approval rules.

### Background work and reload

Use `context.run_in_thread(fn, *args)` when a worker thread must inherit the current Vis binding.
An `asyncio` task inherits that binding when you start it. Do not use a callback's bound context after the callback ends.
Reload can restart workers. Save durable data separately from a running task.

## Async operations

Import `aio` for async twins in an async callback. Use `async for` for streams.
Ordinary UI builders and declaration decorators do not need `await`.
Use `AsyncAgent` to run an embedded agent with the async API.

```python
from blockether.vis import aio

@ext.tool
async def has_inventory() -> bool:
    """Check whether the inventory file exists."""
    return await aio.fs.exists("inventory.json")
```

## Test without a gateway

Use `testing.LocalBackend` to bind a test to in-memory state. It is not selected automatically.
Use `testing.LiveRecorder` to capture live view operations and simulate events.
Use `testing.assert_tree` to compare node trees, `testing.bounds` to read node limits, and
`testing.assert_catalog` to check exported tool names and tags.

## Read and validate contracts

The `contracts` module works offline. Its functions do not need a client or an async variant.

| Function | Result |
|---|---|
| `contracts.schema(name)` | A copy of a shipped JSON schema. |
| `contracts.definition(name, *path)` | A copy of the rule at a path below the schema's `$defs`. |
| `contracts.validate(name, value, *, definition=None)` | The original value after validation. Invalid data raises `ValueError`. |
| `contracts.media_type(data, kind)` | A media type for the supplied bytes, or `None` when they do not match. |
| `contracts.node_picture_bytes(node)` | The image size limit in bytes for that node. |
| `contracts.node_media_bytes(node)` | The audio or video size limit in bytes for that node. |

## Errors

Catch `errors.VisError` to handle all SDK errors. Catch a specific error when your program can fix it.

| Error | What to check |
|---|---|
| `errors.NotSupported` | Check whether this operation is available on the selected backend. |
| `errors.NotBound` | Enter a client context or run inside a Vis callback. |
| `errors.NoSession` | Pass a session or bind one to the client. |
| `errors.ViewClosed` | A node operation raced with the close of its view. |
| `errors.NoCall` | Run the operation in a tool, slash command, or hook callback. |
| `errors.WrongClient` | Use the owning client and its sync or async API. |
| `errors.PermissionDenied` | Check the gateway's policy for this operation. |
| `errors.ExtensionNotFound` | Add one `Extension` to the module or expose an entry point. |
| `errors.AmbiguousExtension` | Keep only one declaration in the module. |
| `errors.TransportError` | Check the connection and confirm that the client is still open. |
| `errors.VisTimeout` | The deadline expired. Check whether the remote work is still running. |
| `errors.ProtocolError` | Check SDK and engine compatibility and the peer's reply. |
| `errors.GatewayError` | Read `status` and `code` to find why the gateway refused the request. |
| `errors.StructuredOutputError` | Read `errors` on the exception to inspect the failed validation. |
| `errors.InstallError` | Check engine availability and access to the release download. |

## See also

- To build and install your first extension, read [Extending Vis](extending.md).
- To connect a script and bind a session, read [Python SDK basics](python-sdk.md).
- To find session operations and result types, read [Sessions API](sessions-api.md).
