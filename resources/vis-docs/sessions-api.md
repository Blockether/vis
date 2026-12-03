# Sessions API

Your program creates [sessions](sessions.md), sends messages, and follows the work of the agent.

A typed SDK call can return an entity, such as a `Session`. A generated `client.routes` method sends one gateway request and returns its wire result.

The examples use the [Python SDK](python-sdk.md). To call the gateway from another language, use
the [OpenAPI document](index.md#build-in-any-language).

## When to use

- **Your client needs a live voice lease or admission receipts.** Use [live voice sessions](#live-voice-sessions).
- **Your program must start work and wait for the answer.** [Create a session](#create-a-session).
  Then [send a message and wait](#send-a-message-and-wait).
- **Your program must show progress while Vis works.** [Follow progress](#follow-progress).
- **Your program must show running Tasks or stop one Task.** [Track Tasks](#track-tasks).
- **A turn waits for a person.** [Answer a form](#answer-a-form).
- **A session must stop using some tools, or use them again.**
  [Change the tools of a session](#change-the-tools-of-a-session).
- **Your terminal client must know the keys that extensions add.**
  [Read the key bindings](#read-the-key-bindings).
- **A session must use a cheaper or stronger model.**
  [Choose the model of a session](#choose-the-model-of-a-session).
- **A session must work in another directory.**
  [Change the directory of a session](#change-the-directory-of-a-session).
- **Your program must stop work or change waiting messages.**
  [Queue and cancel messages](#queue-and-cancel-messages).
- **Your program must find, copy, or sort saved sessions.**
  [Find a saved session](#find-a-saved-session), [fork a session](#fork-a-session), or
  [organize sessions into groups](#organize-sessions-into-groups).
- **Your program needs a checked answer in a fixed shape.**
  [Run a task and read a typed answer](#run-a-task-and-read-a-typed-answer).
- **Your program needs the files that the agent made.**
  [Read the files of a turn](#read-the-files-of-a-turn).
- **Your program must keep a record of the work.** [Export a session](#export-a-session) or
  [read Activity history](#read-activity-history).
- **A session must move to another gateway, or you need a full backup.**
  [Save and restore a session snapshot](#save-and-restore-a-session-snapshot).
- **Your program must own an app that people use in the session.**
  [Run an app from a program](#run-an-app-from-a-program).

To learn what a session is and how to use it in the terminal or the app, read
[Sessions](sessions.md).

## Before you start

[Install the SDK](python-sdk.md#install-the-sdk) and set `VIS_GATEWAY_URL` and `VIS_GATEWAY_TOKEN`.
Set `VIS_PROJECT_ROOT` if you need to select a project when you create a session.

```python
import os
from blockether.vis import Client, Model, Session, aio

with Client.gateway(os.environ["VIS_GATEWAY_URL"], token=os.environ["VIS_GATEWAY_TOKEN"]) as client:
    for session in Session.list(limit=5)["sessions"]:
        print(session.id)
```

Use the other examples inside the client context. Use `Session.get(session_id)` to get the
handle for a saved session. A refused gateway request raises `errors.GatewayError`.
For the async API, use `AsyncClient` and `await aio.Session.get(session_id)`.

## Live voice sessions

For desktop and native mobile testing workflows, read [Use hands-free voice](sessions.md#use-hands-free-voice).
The gateway permits one English-only local voice session.

### Check readiness and start

Readiness describes the gateway engines, not the client microphone or echo performance.
The profile lists `companion_ios_test` and `companion_android_test` for native mobile testing. Its `mobile_qualified` field remains false.
Native clients require explicit test consent and platform echo cancellation. They stop on backgrounding or audio route changes.

The SDK supports HTTP lifecycle calls, not WebSocket media. Starting a session does not acquire a microphone.
A media client must connect before the one-use ticket expires after 15 seconds.
Do not print or persist that ticket.

```python
from uuid import uuid4

capabilities = client.routes.get_voice_live_capabilities()
if capabilities["available"]:
    voice = client.routes.post_session_voice_live(session.id, body={
        "schema": 1,
        "client_id": str(uuid4()),
        "language": "en",
        "privacy": "local_speech",
        "muted": True,
    })
    voice_id = voice["voice_session_id"]
```

### Read receipts and end the lease

After a connection failure, read the snapshot to reconcile uncertain admission.
Use its receipts and ordinary turn state. Do not submit the same speech again automatically.

Older confirmed receipts can coexist with an unknown latest admission.
A missing receipt does not prove failure. Check ordinary session history before repeating the request.
Ending the lease stops capture and speech. It does not cancel admitted tasks.

The gateway retains live snapshots for five minutes after close. Confirmed admission receipts also remain in session storage.
After live state is lost, the snapshot restores those receipts in a closed state.
Reading it never restores audio, replays speech or admits a request.

```python
snapshot = client.routes.get_session_voice_live(session.id, voice_id)
receipts = snapshot["receipts"]
client.routes.delete_session_voice_live(session.id, voice_id)
```

### Media reference

The shared `voice.json` contract defines binary frames, controls, epochs and playback positions.
Use 24 kHz mono PCM16 frames of at most 20 milliseconds.
Keep media outside durable session events. Never submit a client transcript as a voice control.

`client.routes.get_session_voice_live_media(session.id, voice_id)` raises `ValueError` before network I/O.
The SDK has no WebSocket transport. Use a dedicated media client for this experimental protocol.

Capture generations reject stale input. Output epochs reject stale speech after interruption.
A playback receipt gives only the played position of a speech segment. A played position is a conservative render estimate, not proof of hearing.
Only committed conversation records are eligible for synthesis. Provisional text, hidden reasoning and tool logs are not speech sources.

A `conversation` block shares its `text` between display and speech. Its `phase` distinguishes `progress` from the final `answer`.
A `visual` block holds screen-only Markdown, including diagrams and code. A `silence` block requires the reason `user_requested`.
Each conversation record contains at most 400 characters. The final reply requires an answer record or explicit silence.

Complete records arrive in `content.block.started`, followed by `content.block.completed`.
Durable iterations expose `presentation_content`, including an empty array when no valid records exist.
Stable block identities prevent duplicate display and speech when streamed records also occur in the final reply.

An `output.interrupted` event has `abort` set to `requested` or `acknowledged`. Acknowledgement follows native completion or confirms that no synthesis call was active.
It does not confirm when a device played its last sample.

Native cancellation is cooperative. Before its first audio callback, Pocket can complete latent generation for the current text chunk.

The agent state `waiting_for_input` covers approvals and ordinary questions. Answer them through the authenticated interface, not voice.
A `task.cancellation` event reports `requested`, with a message and an optional `turn_id`.
Neither cancellation nor this event undoes completed actions.

## Operations

Omit `runtime_id` in `Session.create()` to use the runtime configured on the gateway.
The session keeps its runtime after creation. A retry with the same idempotency key returns the first session.
When you send a direct HTTP request with an ID other than `python`, first check that
`client.routes.get_capabilities()` reports `session_runtime_selection: true`.
Its runtime catalog is a `types.RuntimeList` response.

| Task | Typed call | Generated method |
|---|---|---|
| Create a session | `Session.create(...)` | `client.routes.post_sessions(body=...)` |
| List session runtimes as `types.RuntimeDescriptor` records | `Session.list_runtimes()` | `client.routes.get_runtimes()` |
| Read the session runtime | `session.read().runtime_id` | Read `runtime_id` from `client.routes.get_session(session_id)` |
| List models with prices and limits | `Model.list(...)` | `client.routes.get_models()` |
| Read the limits of a provider | `Model.limits(provider)` | `client.routes.get_provider_limits(provider_id)` |
| Read the model of a session | `session.model()` | `client.routes.get_session_model(session_id)` |
| Pin or clear the model of a session | `session.select_model(provider, model)` | `client.routes.patch_session_model(session_id, body=...)` |
| Read the directory of a session | No typed call | `client.routes.get_session_workspace(session_id)` |
| Change the directory of a session | No typed call | `client.routes.patch_session_workspace_root(session_id, body=...)` |
| Read a session | `session.read()` | `client.routes.get_session(session_id)` |
| Send a message | `session.send(request)` | `client.routes.get_session_seq(session_id)`, then `client.routes.post_session_turns(session_id, body=...)` |
| Send a message and wait for a checked answer | `session.run(request, ...)` | No generated method |
| Read a turn | `turn.read()`, `turn.wait()` | `client.routes.get_session_turn(session_id, turn_id)` |
| Follow events | `session.events(cursor=...)` | `client.routes.get_session_events_since(session_id, query=...)` |
| List Tasks | No typed call | `client.routes.get_session_tasks(session_id)` |
| Read one Task | No typed call | `client.routes.get_session_task(session_id, task_id)` |
| Request Task cancellation | No typed call | `client.routes.post_session_task_cancel(session_id, task_id)` |
| List open forms | `hitl.pending(session=session)` | `client.routes.get_session_views_input(session_id)` |
| Answer a form or interrupt a view | `request.reply(...)`, `view.action(...)` | `client.routes.post_session_view(session_id, view_id, body=...)` |
| List turns or queued messages | `session.turns(...)` | `client.routes.get_session_turns(session_id, query=...)` |
| Change a queued message | No typed call | `client.routes.patch_session_turn(session_id, turn_id, body=...)` |
| Run one sandbox block with no model, as `vis-agent mcp serve` does | No typed call | `client.routes.post_session_run(session_id, body={"code": ...})` |
| Remove a queued message | No typed call | `client.routes.delete_session_turn(session_id, turn_id)` |
| List the files that the agent attached | `Attachment.list(...)` | `client.routes.get_session_artifacts(session_id)` |
| Download one file | `attachment.read()`, `Attachment.get(...)` | `client.routes.get_session_iteration_attachments(session_id, iteration_id, index)` |
| Cancel a turn | `turn.cancel()` | `client.routes.post_session_turn_cancel(session_id, turn_id)` |
| Cancel the running turn without its ID | No typed call | `client.routes.post_session_cancel_current(session_id, body=...)` |
| Start the oldest queued message | No typed call | `client.routes.post_session_drain_queue(session_id)` |
| Resume a paused queue | No typed call | `client.routes.post_session_resume_queue(session_id)` |
| Search sessions | `Session.list(search, ...)` | `client.routes.get_sessions_search(query=...)` |
| List sessions | `Session.list(...)` | `client.routes.get_sessions(query=...)` |
| Inspect the record of a session | `Session.get(session_id).inspect(...)` | `client.routes.get_session_inspect(session_id, query=...)` |
| List the turns that a fork can keep | No typed call | `client.routes.get_session_forks(session_id)` |
| Fork a session | `session.fork(...)` | `client.routes.post_session_forks(session_id, body=...)` |
| List groups | `Group.list(...)` | `client.routes.get_session_groups(query=...)` |
| Create a group | `Group.ensure(...)`, `Group.create(...)` | `client.routes.post_session_groups(body=...)` |
| Change or archive a group | `group.update(...)` | `client.routes.patch_session_group(group_id, body=...)` |
| Delete a group | `group.delete(...)` | `client.routes.delete_session_group(group_id, query=...)` |
| Move a session to a group | `session.assign_group(...)`, `Session.create(group=...)` | `client.routes.put_session_group(session_id, body=...)` |
| Rename, star, or archive a session | `session.update(...)` | `client.routes.patch_session(session_id, body=...)` |
| Archive many sessions | No typed call | `client.routes.post_sessions_archive(body=...)` |
| Delete a session | `session.delete()` | `client.routes.delete_session(session_id)` |
| Export a transcript | `session.transcript(format=...)` | `client.routes.get_session_transcript(session_id)`, `client.routes.get_session_transcript_md(session_id)`, `client.routes.get_session_transcript_html(session_id)` |
| Save a snapshot | `client.routes.get_session_snapshot(session.id).content` | `client.routes.get_session_snapshot(session_id)` |
| Read the manifest of a snapshot | `Session.snapshot_manifest(data)` | No generated method |
| Restore a snapshot | `Session.restore(data, ...)` | `client.routes.post_sessions_import(query=..., content=...)` |
| List live views | `View.list(session=session)` | `client.routes.get_session_views_live(session_id)` |
| Read one live view or app | `View.get(view_id, session=session)` | `client.routes.get_session_views_live_view(session_id, view_id)` |
| Read a page of a log node | No typed call | `client.routes.get_session_views_live_log(session_id, view_id, node_id, query=...)` |
| Open or adopt a global app | `View.open(..., placement="global")` | `client.routes.post_apps(body=...)` |
| List the global apps | `View.list(scope="global")` | `client.routes.get_apps(query=...)` |
| Read one global app | `client.routes.get_app(view_id)` | `client.routes.get_app(view_id)` |
| Press a button in a global app | `view.action(action)` | `client.routes.post_app_actions(view_id, body=...)` |
| Read one page of Activity history | No typed call | `client.routes.get_session_activity(session_id, activity_id, query=...)` |
| Export the full Activity history | No typed call | `client.routes.get_session_activity_export(session_id, activity_id, query=...)` |

## Create a session

```python
from blockether.vis import Session

session = Session.create()
print(session.id)
```

To select a project, use `Session.options(project)` to build the body for `client.routes.post_sessions(body=...)`.
Use that route call also when you need `sources`, `extensions`, `tools`, or `idempotency_key`.
Use one idempotency key per session that you want to create.

```python
options = Session.options(os.environ["VIS_PROJECT_ROOT"])
row = client.routes.post_sessions(body={**options, "sources": ["project"], "extensions": ["-spel"]})
```

The project root must be an absolute path on the gateway machine.

| Option | Effect |
|---|---|
| `sources` | The configuration tiers that the session reads: `global`, `project`, both, or none. [Leave out global or project configuration](configuration.md#leave-out-global-or-project-configuration) describes each tier |
| `extensions` | Keeps the named extensions, or turns off each `-name` entry. An empty list turns off every optional extension |
| `tools` | Keeps only the named tools of the extensions that they name, or turns off each `-name` entry. A `*` matches any part of a name, as in `py.repl_*`. [Choose single tools](configuration.md#choose-single-tools) describes the rules |
| `idempotency_key` | For 10 minutes, the same key returns the session that the first request made, also while that request still runs. A key has 1 to 200 characters |

A failed request does not keep its key, so a retry creates the session.

The gateway refuses these values with 400: an unknown tier, an unknown extension, and an unknown
tool. It also refuses an empty `tools` list and a `tools` list that mixes the two forms. A `root`
that is not an existing directory gets 400 with the type `not-a-directory`, and the gateway creates
no session.

## Change the tools of a session

```python
session = Session.get(session_id)
session.update(tools=["-py.repl_start", "-py.repl_stop"])
```

For an `Agent`, call `agent.session.update(tools=[...])`.

The new list replaces the saved list. An idle session gets the new tools at once, and a busy
session gets them at its next step. Resumed sessions keep the new list. To
turn every tool on again, send `["*"]`.

The gateway refuses an unknown tool, or a list that mixes the two forms, with 400. The old list
then stays. An archived session refuses the change with 409.

## Read the key bindings

The extensions of a session can give terminal keys to slash commands and terminal verbs.
[Key bindings](extension-api.md#key-bindings) explains how an extension declares them.

```python
from blockether.vis import keybindings

for binding in keybindings.list(session=session):
    print(binding)
```

`client.routes.get_session_keybindings(session.id)` returns the raw result.

The bindings come in extension order, then declaration order. Each binding has `key` and
`extension`. It also has `command` with `label` and `group`, or it has `action`. A function binding
has `run` set to true, with `label` and `group`.

### Run a key binding

Run a function binding when your program must do what its key does, without a terminal.

```python
from blockether.vis import keybindings

result = keybindings.run("deploy", "D", group="Extensions", session=session)
print(result)
```

`client.routes.post_session_keybindings_run(session.id, body=...)` sends the same request.

In the result, `status` is `ok` or `error`. `title` and `body` are present when the function
returns them.

## Choose the model of a session

A model request can cost money. Read `pricing` before you choose a model for many turns.

```python
models = Model.list(is_available=True)
priced = [model for model in models if model.pricing]
cheap = min(priced, key=lambda model: model.pricing["input"])
session.select_model(cheap.provider, cheap.name)
print(session.model())
```

`Model.list()` returns `Model` records. `provider` keeps only the models of one provider, and
`is_available=True` keeps the models of providers that are signed in.

`Model.limits(provider)` reads a new limits report. A failed read gives an error report, not an exception.

`session.select_model(provider, model)` pins the model of the next turns, and `session.reset_model()` removes
the pin. `session.model()` returns a `SessionModel` with `provider`, `model`, `is_pinned`,
`default_provider`, and `default_model`.

The models have the order of the model pickers in the TUI and the app. Each model has these
fields:

| Field | Value |
|---|---|
| `provider`, `name`, `label` | The identity of the model |
| `is_reasoning`, `is_tool_call`, `is_image_input` | Examples of the capabilities |
| `context`, `input_limit`, `output_limit` | The token limits |
| `billing` | `metered`, `subscription`, or `local` |
| `pricing` | US dollars for each million tokens: `input`, `output`, `cache_read`, and `cache_write`. `None` in Python and `null` in JSON when Vis has no price for the model |
| `limits` | The limits report of the provider |

A running or queued turn keeps its model. The gateway refuses a provider that it does not serve
with 400 and the code `unknown-provider`. An archived session refuses the change with 409.

## Change the directory of a session

```python
workspace = client.routes.get_session_workspace(session.id)["workspace"]
print(workspace["root"])
moved = client.routes.patch_session_workspace_root(session.id, body={"path": "/Users/me/projects/api"})
print(moved["workspace"]["root"])
```

The `workspace` object has the `root` of the
session and the `git` state of that directory. The change does the same as `/cd` in a
conversation. For its effects, read
[Change the directory of a session](sessions.md#change-the-directory-of-a-session).

## Send a message and wait

```python
turn = session.send("Summarize TODO.md without changing files.")
result = turn.wait(timeout=300)
print(result["status"], result["content"])
```

`send()` returns a `Turn` handle when the gateway accepts the message. `turn.wait()` reads the
turn until it has a final status.

When the time ends first, `wait()` raises `VisTimeout`. The turn continues to run. Wait again, or
call `turn.cancel()`.

`send()` also takes `provider` and `model` to select a configured alternative for this message.
Without an `idempotency_key`, each call sends a new message.

When the gateway accepts the message, the model has not finished yet. The final statuses are
`completed`, `failed`, `cancelled`, `suspended`, and `error`. A failed status is data, not an
exception or an HTTP error. Check the status before you use `content`.

A message can also be a slash command, for example `/rename Release notes`. To retry after a
network failure without a second message, send the same `idempotency_key` again.

### Run a task and read a typed answer

```python
from pydantic import BaseModel


class Summary(BaseModel):
    title: str
    open_items: list[str]


summary = session.run("Summarize TODO.md without changing files.", response_model=Summary)
print(summary.open_items)
```

`run()` sends the message and waits for the turn, as `Agent.run()` does. Without `response_model`,
it returns the turn as a dictionary. With a Pydantic model, it checks the final answer and returns
an instance of the model.

An answer that does not match starts a correction turn, and each correction turn costs model
tokens. `max_corrections` sets the number of correction turns, 2 by default. When no answer
matches, `run()` raises `StructuredOutputError` with each attempt.
[Handle invalid answers](python-sdk.md#handle-invalid-answers) has the details.

### Read the files of a turn

```python
from blockether.vis import Attachment

turn = session.send("Write the specification and attach it as SPEC.md.")
turn.wait(timeout=600)
files = Attachment.list(turns=turn.id, session=session)
for item in files:
    print(item.filename, item.version)
if files:
    spec = files[0].read().decode("utf-8")
```

Use `Attachment.get` to select an attachment. Use `Attachment.read` to download its bytes.
`Attachment.show` displays an attachment where Vis supports display.
Use `Session.artifacts` to read the session's artifact records. `Attachment.upload` stages a file
for a later turn. `Attachment.publish` reports output from an active callback.

When the agent attaches a filename again, the list has each version. A file that you uploaded with
a message is not in the list.

### Continue a conversation with an Agent

An `Agent` from [Python SDK](python-sdk.md#let-your-program-own-a-private-agent) has the same
calls. Use `send()` and not `run()` when you want a turn handle for progress, a wait, or a
cancel:

```python
with Agent(project=".") as agent:
    first = agent.run("Explain the test setup without changing files.")
    if first["status"] == "completed":
        turn = agent.send("Which test should I run first?")
        result = turn.wait(timeout=300)
        print(result["status"], result["content"])
```

`agent.session` is the session of the agent, with its ID and its transcript. A local agent
discards its history when it closes, so export the history first if you must keep it. For example,
inside the context, `agent.session.transcript(format="markdown").content` returns bytes that you
can save to a file.

By default, requests use the configured provider and model of the engine. Both `run()` and
`send()` accept `provider`, `model`, and the other `Session.send()` options, such as
`idempotency_key`.

## Follow progress

Pass the session and the turn from `Session.send`. Close the stream when you stop reading.

```python
# progress.py
from contextlib import closing


def watch_turn(session, turn):
    terminal = {"turn.completed", "turn.failed", "turn.cancelled", "turn.suspended"}
    with closing(session.events(cursor=turn.cursor, idle_timeout=30)) as events:
        for event in events:
            print(event.type)
            if event.turn_id == turn.id and event.type in terminal:
                break
    return turn.wait(timeout=300)
```

`Session.events` can replay events after a cursor. `Session.run` waits for the result without an event loop in your script.

The stream follows the whole session and does not end with a turn. Stop when a `turn.completed`,
`turn.failed`, or `turn.cancelled` event has the ID of your turn. A closed stream does not cancel
work.

### Stop following events

Use `idle_timeout` to stop following events after a period with no events. The turn can still run.
With `AsyncClient`, pass the `aio.Session` and the turn returned by `await session.send(...)`.
Cancel the task to stop following events when the application no longer needs them.

```python
# follow_async.py
from contextlib import aclosing

TERMINAL = {"turn.completed", "turn.failed", "turn.cancelled", "turn.suspended"}


async def follow(session, turn, seconds=60):
    async with aclosing(session.events(cursor=turn.cursor, idle_timeout=seconds)) as events:
        async for event in events:
            if event.turn_id == turn.id and event.type in TERMINAL:
                return event.type
    return None
```

### Read Activity and view receipts

`event.activity` is an Activity receipt with immutable rows, outcome counts, and evidence. It
always holds the whole receipt. Its
`groups` property groups invocations by operation, and `argument_groups` groups calls with
identical arguments. These two properties leave `rows` and serialization unchanged.

A row with a persistent `handle_id` can represent several calls in `children`. Read the head for
the latest outcome. Then expand the children to see each call with its own state and evidence. The
handle is scoped to its extension and its Python form, so it is not an identifier for the whole
session. For a Python extension example, read
[Link receipts for one operation](extension-api.md#link-receipts-for-one-operation).

A receipt can be one page of history. Check `history` before you treat the receipt as complete.

`event.view` decodes view lifecycle events. The records describe input forms, live interfaces,
patches, and closure results. Use `types.Event.from_wire` to read a saved event offline.
For a close event, `event.view.result` holds the receipt. Call `result.to_wire()` to get JSON data.

```python
# view_receipt.py
from blockether.vis.types import Event

event = Event.from_wire(
    {
        "type": "view.close",
        "session_id": "build-session",
        "seq": 10,
        "kind": "live",
        "view_id": "build-one",
        "result": {
            "view_id": "build-one",
            "is_completed": True,
            "reason": "completed",
            "is_from_human": False,
            "view": {
                "title": "Build",
                "nodes": [{"id": "status", "type": "status", "text": "Done", "tone": "ok"}],
            },
        },
    }
)
assert event.view is not None
result = event.view.result
```

To create an interface, read [Forms and user input](human-input.md) or [Live views](live-views.md).

## Track Tasks

List the session's Tasks to find an operation that your program needs to monitor or stop. A list
contains running Tasks and finished Tasks whose results the agent has not acknowledged. An
acknowledged Task leaves the list, but you can still read its final state by ID. The session
keeps up to 128 acknowledged Tasks. After a receipt is removed, a read by ID returns 404.

```python
for row in client.routes.get_session_tasks(session_id)["tasks"]:
    print(row["id"], row["name"], row["state"])

# Use the ID of the Task that you want to stop.
row = client.routes.get_session_task(session_id, task_id)["task"]
if row["state"] == "running":
    result = client.routes.post_session_task_cancel(session_id, task_id)
    print(result["requested"])
```

A request for an unknown Task raises `errors.GatewayError` with status 404.

The list returns `tasks`. A read returns `task`. Each row has an `id`, a `name`, a `kind`, and a
`state`. The `kind` is `tool`, `bash`, `mcp`, or `subagent`. The `state` is `running`, `done`,
`failed`, or `cancelled`. The `view_ids` list names live views for the Task.

The optional `label` shows what runs, for display: the Bash command on one line, or the full tool name.

If `requested` is true, the gateway accepted the stop request with reason `person`. That answer
does not mean that the Task has stopped.

### Follow Task events

Use the [session event stream](#follow-progress) to keep a list of running Tasks current. On each
`subscription.ready` frame with `tasks`, replace the list for that session with the running rows
in `tasks`. Save `tasks_seq` for that session. Ignore Task events with `seq` less than or equal
to `tasks_seq`. Use `cursor` as usual for replay of other session events.

Read `tasks`, `tasks_seq`, and `task` from `event.data`. Read `seq` from `event.seq`.

Each Task event carries the current row in `task`. Apply these events in `seq` order:

| Event | Update to a running list |
|---|---|
| `task.started` | Add the row |
| `task.updated` | Replace the row |
| `task.ended` | Remove the row |

A stop request sets `cancel_reason` on a `task.updated` row that is still `running`.
Use `task.ended` to read the final state.

## Answer a form

Do not answer credential or permission forms automatically. A person must decide them.

A turn can stop and wait for a person, for example when an extension asks for a value. The
question is an input form:

```python
from blockether.vis import View, hitl

for request in hitl.pending(session=session):
    print(request.id, request.title)
    if request.title == "Select environment":
        request.reply({"env": "staging"})
```

`hitl.pending` returns `InputRequest` handles. `InputRequest.reply` submits values for one request.
`InputRequest.cancel` closes a form without submitting values.
Do not reply automatically to credentials or permission requests.

The values are keyed by the field `name`, as in [The answer](human-input.md#the-answer).

## Queue and cancel messages

A message that you send while a turn runs waits in a queue. Queued messages run in the order that
you sent them. The queue stays after a gateway restart.

```python
for queued in session.turns(status="queued"):
    print(queued["turn_id"], queued["request"])
```

Without `status="queued"`, the answer contains every turn with its full content. These calls
change the queue or stop work:

- `client.routes.patch_session_turn(session_id, turn_id, body={"request": "New text"})` changes a queued message.
- `client.routes.delete_session_turn(session_id, turn_id)` removes a queued message.
- `turn.cancel()` or `client.routes.post_session_turn_cancel(session_id, turn_id)` cancels a turn.
- `client.routes.post_session_cancel_current(session_id, body={"idempotency_key": key})` cancels the running turn when
  your program lost its turn ID. The key must be the `idempotency_key` of the message that started
  the turn.
- `client.routes.post_session_resume_queue(session_id)` resumes a queue that a failed turn paused. It starts the next
  queued message.
- `client.routes.post_session_drain_queue(session_id)` starts the oldest queued message when no turn runs.

The gateway refuses a change to a turn that is no longer queued with 409.

## Find a saved session

```python
cursor = None
while True:
    page = Session.list("release notes", limit=20, cursor=cursor)
    for row in page["sessions"]:
        print(row.id)
    if not page["has_more"]:
        break
    cursor = page["next_cursor"]
```

The first argument is the `q` parameter of the table below, and `cursor` is its `after`
parameter. The other parameters are keyword arguments.
`client.routes.get_sessions_search(query=...)` sends the same request. The rows have the same
fields as the rows of `Session.list()` without a search.

The answer lists session rows in order of recent
activity, the most recent first. With an empty `q`, the answer lists your recent sessions. With
words in `q`, it lists the sessions whose title or conversation text matches. Each of those rows
also has a `match` object. It tells where the words matched and gives short text around each
match.

| Parameter | Effect |
|---|---|
| `q` | The search words |
| `project_id` | Restricts the results to one saved project |
| `root` | Restricts the results to one project directory. An empty `root` selects sessions without a project |
| `group_ids` | Selects any group in a comma-separated list. An empty value selects no groups |
| `archived` | `exclude` lists active sessions, `include` lists all sessions, and `only` lists archived sessions. The default is `exclude` |
| `limit` | The page size, from 1 to 1000. The default is 50 |
| `after` | The `next_cursor` value of the previous page |

Without `project_id`, `root`, and `group_ids`, the search includes every project and group. These
scopes apply before the gateway calculates `total`, the page window, and its cursor. `total` is
the number of sessions in all pages. When `has_more` is false, there are no more pages.

### List recent sessions

```python
# session_events.py
from contextlib import closing

from blockether.vis import Session


def recent_session_ids():
    page = Session.list(limit=20, include_empty=True)
    return [session.id for session in page["sessions"]]


def print_events(session, seconds=30):
    with closing(session.events(idle_timeout=seconds)) as events:
        for event in events:
            print(event.type)
```

Call `recent_session_ids()` inside a connected client. Pass a saved `Session` to `print_events()`.
With `AsyncClient`, use `await aio.Session.list(limit=20, include_empty=True)`.
Use `Session.list(limit=20)` when you do not need to include empty sessions.

The answer lists one page of active sessions in the order of the app. By default, the list leaves
out a session that has no title, no turns, and no running turn. A session that you created and did
not use yet is such a session. To find it, add `include_empty=true`.

| Parameter | Effect |
|---|---|
| `limit` | The page size. Without `limit` and without a scope, the page has 20 sessions |
| `after` | The `next_cursor` value of the previous page |
| `root` | Restricts the list to one project directory |
| `project_id` | Restricts the list to one saved project |
| `include_empty` | `true` also lists the sessions with no title, no turns, and no running turn. The default is `false`. Another value gets 400 with the type `invalid-request` |

`total`, `next_cursor`, and `has_more` count the same sessions as the page.

### Inspect the record of a session

```python
found = Session.get(session_id).inspect(search="release notes")
for match in found["matches"]:
    print(match["turn"], match["text"])
turn = Session.get(session_id).inspect(turn=2)["turn"]
print(turn["answer"])
```

The answer is the session view that `Session.inspect` returns in an extension.
[Find and read sessions](extension-api.md#find-and-read-sessions) describes each view and its
fields.

| Parameter | Effect |
|---|---|
| `view` | `index`, `blocks`, `diagnosis`, `usage`, `council`, `events`, or `full`. The default is `index` |
| `turn`, `iteration`, `block` | Select one turn, one iteration of the turn, and one block of the iteration. Positions start at 1 |
| `offset`, `limit` | Select the next part of a long answer, of block output, or of a list |
| `search` | Words to find in the views `index` and `blocks`. The answer then has `matches` |

The call needs no `introspection` setting. A parameter that the view does not accept gets 400 with
the type `invalid-request`.

## Fork a session

```python
points = client.routes.get_session_forks(session.id)["turns"]
fork = session.fork(through_turn_id=points[0]["turn_id"])
print(fork.id)
```

`client.routes.get_session_forks()` lists the turns, and `fork()` returns the handle of the new session.

The turns come oldest first, each with `turn_id` and `request`. The fork keeps the turns through
`through_turn_id`. Without `through_turn_id`, the fork keeps all turns.
[What a fork keeps](sessions.md#what-a-fork-keeps) describes the copy.

The gateway refuses a session without turns, or a turn of another session, with 409.

## Organize sessions into groups

A group belongs to one project. Name the project with `root` or `project_id`.

```python
from blockether.vis import Group, Session

group = Group.ensure("Release apps", root=os.environ["VIS_PROJECT_ROOT"])
session.assign_group(group)
new_session = Session.create(group=group)
```

`Group.ensure` returns the group with that name or creates it. `Group.create` always creates a group.
Use `Group.list` to list groups and `Group.get` to get a handle by ID.
`Group.update` can set the name, color, or archive state. `Group.delete` keeps the sessions unless you pass `delete_sessions=True`.
`Group.council` gives you the Council for the group.

`Session.group` reads the group. `Session.assign_group` moves a session to a group or removes it when you pass `None`.

The gateway refuses a second group with the same name in a project with 409. In a list of groups,
`archived` is `exclude`, `include`, or `only`. The group with the newest activity comes first, and
a new group counts as new activity.

## Rename, star, archive, or delete a session

```python
session.update(title="Release notes for 3.2")
session.update(is_favorite=True)
session.update(archived=True)
```

`session.delete()` deletes the session.

Send one field in each request. The gateway refuses to archive a session while a turn runs. A
delete is permanent.

## Archive many sessions

```python
scope = {"root": "/srv/projects/shop", "loose": True}
preview = client.routes.post_sessions_archive(body={**scope, "dry_run": True})
result = client.routes.post_sessions_archive(body=scope)
print(len(result["archived"]), "archived,", len(result["working"]), "still working")
```

Use the count of the dry run to ask for confirmation.

Name the sessions with `root`, `project_id`, or `ids`. A blank `root` names the sessions outside a
project. With `loose` set to true, sessions in a group stay. The gateway does not archive a session
that is still working, and it lists that session under `working`.

With `dry_run` set to true, nothing changes, and `archived` lists the sessions that a real request
archives.

## Export a session

Vis does not remove private data from an export. Before you share one, read
[Export a session](sessions.md#export-a-session).

```python
from pathlib import Path

Path("session.md").write_bytes(session.transcript(format="markdown").content)
```

`format` is `json`, `markdown`, or `html`, and the default is `json`. The answer keeps the bytes
and the headers of the gateway.

## Save and restore a session snapshot

A snapshot is one `.vissnap` file with a session, the child sessions that it manages, and their
Council messages. Use it to move a session to another gateway or to keep a full backup.

A snapshot holds the whole conversation, also its private data. Keep it as safe as the session.

```python
from pathlib import Path

Path("release.vissnap").write_bytes(client.routes.get_session_snapshot(session.id).content)

data = Path("release.vissnap").read_bytes()
info = Session.snapshot_manifest(data)
print(info["root_session_id"], info["counts"])
restored = Session.restore(data, root=os.environ["VIS_PROJECT_ROOT"], key="release-1")
print(restored.id)
```

The snapshot route returns the snapshot bytes. `Session.snapshot_manifest()` reads the manifest without a gateway
request. The manifest has `vis_version`, `created_at`, `root_session_id`, `sessions`, `counts`,
and `sizes`. `Session.snapshot_manifest()` raises `ValueError` when the bytes are not a snapshot.

`Session.restore()` creates a new session tree and returns the handle of its root session. `root`
sets the project folder, and `group_id` sets the session group.

A refused request raises `errors.GatewayError` with the status and the code of the table below.

A second restore with the same `key` returns the first session and creates nothing. Without a key,
each restore creates a new tree.

A restore changes these things:

- Each restored session gets a new ID. `imported_from` names the source session, the SHA-256 of
  the snapshot, and the key.
- Your own permissions apply, not the permissions in the snapshot.
- A turn that ran at export time comes back as interrupted. Send a new message to continue the
  work.
- A Council question that waited for an answer comes back as interrupted.

A snapshot does not hold the prompt cache, the workspace files, or provider credentials. It also
does not hold sessions and messages outside the session tree. Restore the workspace files
separately.

The **Session snapshot limit** setting, `session_snapshot_limit`, sets the largest snapshot that
the machine exports or restores. The choices are `256_mib`, `512_mib`, and `1_gib`. The default is
`1_gib`.

| Status | Code | Meaning |
|---|---|---|
| 400 | `invalid-snapshot` | The file is not a Vis session snapshot, or it is damaged. |
| 400 | `unsupported-version` | A newer version of Vis made the snapshot. Update Vis on this machine. |
| 409 | `snapshot-incomplete` | The export cannot read an attachment of the session. |
| 413 | `snapshot-too-large` | The snapshot is larger than the size limit. |

## Watch live views

```python
from blockether.vis import View

for view in View.list(session=session):
    print(view.id, view.title)
```

`View.list` returns handles. `View.get` reads one view by ID.
`client.routes.get_session_views_live(session.id)` returns the raw view records under `views`.

A list is a copy of the views at one moment. `placement` keeps
only the `inline`, `panel`, or `attachment` views, and
[Choose a placement](live-views.md#choose-a-placement) explains each one. Without `placement`,
you get every view of the session except the archived apps. With `archived` set to true, you get
only the archived [apps](live-views.md#apps).

A panel view also has `placement`, `key`, `extension`, and `is_stale`. `is_stale` is true for the
saved state of a view after a gateway restart, until its extension loads again. A stale app also
has `is_reconnectable` true when the `connect` action can connect it again.

### Change an input or press a button

A program can send the actions of a person who uses a view in the terminal or the app.

```python
view = View.get(view_id, session=session)
view.action({"action": "change", "node_id": "env", "value": "staging"})
view.action({"action": "activate", "node_id": "refresh"})
```

`View.action` sends an action name or a mapping. A closed or disconnected app can return status 409.

| Action | Effect |
|---|---|
| `change` | Sets the `value` of one input |
| `activate` | Presses a button or a selectable card |
| `submit` | Presses a submit button. [Collect input in a view](live-views.md#collect-input-in-a-view) lists the `values` that it sends |
| `shortcut` | Presses a shortcut. An accepted press answers the `shortcut` id. A key without a shortcut answers `is_accepted` false and `reason` `unbound` |
| `connect` | Connects a stale app with `is_reconnectable` true again, as the clients do when a person opens the app. Vis calls the [`on_reload` hook](live-views.md#after-a-reload-of-your-extension) of the app. A refusal returns 409 with `reason` `disconnected` |

### Run an app from a program

Your program can own an [app](live-views.md#run-an-app-from-your-own-program) in a session. It
opens the app, patches it, and reads its events. Only the owner that opened an app can change it.

```python
from blockether.vis import View, ui

app = View.attach(
    ui.app("Release checklist", ui.button("ship", label="Ship"), key="release"),
    session=session,
    on_event=print,
)
```

`View.attach` returns a `View`. The client binding identifies the owner.
To open nodes without an app declaration, use `View.open`. Use `View.update` to replace the nodes
and `View.close` to close the view. `client.routes.post_session_apps(session.id, body=...)` sends a raw envelope.

### Run a global app from a program

A global app belongs to no session. People open it from its icon in the Companion header, or from
the `C-x b o` apps list in the TUI. Use it for a program that serves every session, for example a build monitor.
Only a program opens a global app, and the app needs a `key`.

```python
from blockether.vis import View, ui

app = View.open("Build lights", ui.button("refresh", label="Refresh"), placement="global", key="lights", on_event=print)
```

Use `View.list(scope="global")` to list the global views. For a raw app record, use `client.routes.get_app(view_id)`.
Save durable app data in your own store. Open the same key with that data after a restart.

### Read a log page

```python
page = client.routes.get_session_views_live_log(
    session_id, view_id, "build/log", query={"query": "error", "from": 0, "limit": 100}
)
for number, line in zip(page["line_numbers"], page["lines"]):
    print(number, line)
```

The method sends the node ID as the `node` query parameter.

The answer has `lines`, `line_numbers`, `matched`, and `total`.

### Interrupt a view

```python
View.get(view_id, session=session).action({"action": "interrupt", "note": "Stop monitoring"})
```

`client.routes.post_session_view(session.id, view_id, body=...)` sends the same action as raw JSON.

## Read Activity history

```python
after, revision = 0, None
while after is not None:
    query = {"after": after, "limit": 32}
    if revision is not None:
        query["revision"] = revision
    page = client.routes.get_session_activity(session_id, activity_id, query=query)
    for row in page["rows"]:
        print(row)
    revision = page["history"]["revision"]
    after = page["history"]["next_after"]
```

The `revision` keeps all pages on the same version of the history.

The gateway refuses a page of a changed history with 409. Read the history again from the first
page.

### Export Activity history

```python
response = client.routes.get_session_activity_export(session_id, activity_id, query={"revision": revision})
print(response.content.decode())
```

An incomplete export raises `ProtocolError`.

After an incomplete export, read the history again and retry.

## Session operation names

- `Session.read` returns a new `Session` handle with current fields. `Session.update` changes fields and returns the updated handle.
- `Session.goal` starts a goal. `Session.cancel` cancels active work.
- `Session.turns` lists turns. `Session.inspect` reads a view of the stored record.
- `Session.fork` makes a new session from a saved turn. `Session.delete` deletes a session.
- `Session.transcript` returns a `types.Response` with the transcript bytes in `content`.
- `Session.export` returns snapshot bytes for `Session.restore`. `Session.snapshot_manifest` reads their manifest offline.
- `Session.turn` reads a turn by ID. `types.final_answer(record)` reads the final text, or returns `None`.
- `Session.send` returns `types.Turn`. With `AsyncClient`, `await aio.Session.send(...)` returns `types.AsyncTurn`.
- `Session.model` reads the selected model. `Session.select_model` pins it. `Session.reset_model` clears the pin.

## View handles and records

Builders have lowercase names. The capitalized names in `ui` identify handles returned by
`View.node(id)` or `View.add(builder)`. A handle belongs to its view, and its operations raise
`errors.ViewClosed` after the view closes. Read [Live views](live-views.md#nodes) for node methods.

| Purpose | Names |
|---|---|
| Manage the view | `View.add`, `View.node`, `View.drop`, `View.batch`, `View.flush`, `View.close` |
| Read changes | `View.changed`, `View.events`, `View.on_event`, `View.values`, `View.state`, `View.result` |
| Read interruption information | `View.is_interrupted`, `View.is_from_human`, `View.reason`, `View.note` |
| Update a single node of each type | `View.status`, `View.progress`, `View.step`, `View.write`, `View.row`, `View.group`, `View.link`, `View.stat` |
| Run and manage an app | `View.run`, `View.archive`, `View.log`, `View.set_agent_note`, `View.set_shortcuts` |
| Read and answer app submissions | `View.submission`, `View.submissions`, `View.set_status`, `View.thread`, `View.reply` |
| Base handle and text | `ui.Node`, `ui.Text`, `ui.Badge`, `ui.Status`, `ui.Log`, `ui.Link`, `ui.List` |
| Indicators and tables | `ui.Progress`, `ui.Spinner`, `ui.Stat`, `ui.Steps`, `ui.Table`, `ui.Chart`, `ui.Timeline`, `ui.Tally`, `ui.Compare` |
| Controls and containers | `ui.Button`, `ui.Input`, `ui.Toggle`, `ui.Menu`, `ui.Dialog`, `ui.Section` |
| Reviews and media | `ui.Diff`, `ui.Thread`, `ui.Image`, `ui.Media` |
| Boards, canvases, and scenes | `ui.Board`, `ui.Canvas`, `ui.Card`, `ui.Scene` |
| View options and events | `ui.ViewOptions`, `ui.ViewEvent`, `ui.LogTone` |
| Board and canvas records | `ui.BoardIssueFields`, `ui.CanvasValue`, `ui.CanvasCardFields`, `ui.CanvasCardOptions`, `ui.CanvasItemFields`, `ui.CanvasItemOptions` |

## SDK records

The [OpenAPI document](index.md#build-in-any-language) gives the fields of each gateway response.
The SDK also has these records. Import them from `blockether.vis.types` for annotations.

| Purpose | Names |
|---|---|
| Managed work | `types.CouncilWatch`, `types.Subagent`, `types.SubagentRecord`, `types.SubagentTask` |
| Streams and their options | `types.JobEvent`, `types.StreamOptions`, `types.SessionStreamOptions`, `types.Signal` |
| Requests and sessions | `types.Query`, `types.SessionOptions`, `types.SessionModel`, `types.SlashResult` |
| Host and gateway | `types.GatewayProxy`, `types.PythonRuntime`, `types.ActivityReceipt` |
| Speech and sound | `types.SpeechAudio`, `types.Transcript`, `types.SoundPreset`, `types.SoundSettings` |
| Structured answer errors | `types.OutputAttempt`, `types.OutputProblem` |
| View journal events | `types.ViewJournalEvent`, `types.InputViewRecord`, `types.LiveViewRecord`, `types.InputResult`, `types.LiveResult`, `types.LivePatch`, `types.ViewSnapshot` |

## See also

- To learn what a session keeps and how to use it in the terminal and the apps, read
  [Sessions](sessions.md).
- To install the SDK, connect a client, and handle gateway errors, read [Python SDK](python-sdk.md).
- To build the views that your program watches, read [Live views](live-views.md).
- To build a client in another language, read [Build in any language](index.md#build-in-any-language).
