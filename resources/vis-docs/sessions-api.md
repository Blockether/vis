# Sessions API

The Sessions API gives your program access to the [sessions](sessions.md) you use in Vis. Start a
turn, follow its progress, or pick up a saved conversation.

The [Python SDK](python-sdk.md) offers typed calls that return objects such as `Session` handles.
Each generated `client.routes` method sends one gateway request and returns its wire result. For
other languages, use the [OpenAPI document](index.md#build-in-any-language).

## When to use

- **Your client needs a live voice lease or admission receipts.** Use [live voice sessions](#live-voice-sessions).
- **Your program must start work and wait for the answer.** [Create a session](#create-a-session).
  Then [send a message and wait](#send-a-message-and-wait).
- **Your program must show progress while Vis works.** [Follow progress](#follow-progress).
- **Your client must show the live state of open sessions.** [Attach to live sessions](#attach-to-live-sessions).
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

[Install the SDK](python-sdk.md#install-the-sdk). Set `VIS_GATEWAY_URL` and `VIS_GATEWAY_TOKEN`. Set
`VIS_PROJECT_ROOT` if you want to create a session in a specific project.

```python
import os
from blockether.vis import Client, Model, Session, aio

with Client.gateway(os.environ["VIS_GATEWAY_URL"], token=os.environ["VIS_GATEWAY_TOKEN"]) as client:
    for session in Session.list(limit=5)["sessions"]:
        print(session.id)
```

Run the examples inside the client context. Get a saved session with `Session.get(session_id)` or,
with `AsyncClient`, use `await aio.Session.get(session_id)`. The SDK raises `errors.GatewayError`
when the gateway refuses a request.

## Live voice sessions

The gateway supports one local voice session in English. For desktop and native mobile tests, see
[Use hands-free voice](sessions.md#use-hands-free-voice).

### Check readiness and start

Readiness checks the gateway engines, not the microphone or echo cancellation performance. The
profile lists `companion_ios_test` and `companion_android_test`, but `mobile_qualified` remains
false. Native tests require explicit consent and platform echo cancellation. Native clients stop
when they move to the background or the audio route changes.

Use the SDK for HTTP calls that manage the lease, not for WebSocket media. Starting a session does
not acquire a microphone. Connect the media client within 15 seconds, before the one-use ticket
expires. Do not print or save the ticket.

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

If the connection drops, check the snapshot's receipts and the ordinary turn state. Older confirmed
receipts do not tell you whether the gateway accepted the latest request. A missing receipt does not
prove that the request failed. Check session history before you repeat a request. Never resend the
same speech automatically.

```python
snapshot = client.routes.get_session_voice_live(session.id, voice_id)
receipts = snapshot["receipts"]
client.routes.delete_session_voice_live(session.id, voice_id)
```

Ending the lease stops capture and speech, but admitted tasks continue. The gateway keeps live
snapshots for five minutes after close and stores confirmed receipts with the session. If the
gateway loses live state, the snapshot shows those receipts in a closed state. Reading it does not
restore audio, replay speech, or admit a request.

### Media reference

The shared `voice.json` contract defines binary frames, controls, epochs, and playback positions.
Use 24 kHz mono PCM16 frames of at most 20 milliseconds. Keep media out of durable session events.
Do not send a client transcript as a voice control.

`client.routes.get_session_voice_live_media(session.id, voice_id)` raises `ValueError` before
network I/O. Use a dedicated media client for the experimental WebSocket protocol.

Capture generations reject stale input. Output epochs reject stale speech after an interruption. A
playback receipt reports a conservative estimate of how much of a speech segment played. It does not
prove what the person heard. Only committed conversation records can go to synthesis. Vis does not
speak provisional text, hidden reasoning, or tool logs.

| Block | Content |
|---|---|
| `conversation` | The same `text` for display and speech. The `phase` is `progress` or the final `answer`. |
| `visual` | Markdown for the screen only, including diagrams and code. |
| `silence` | Silence with reason `user_requested`. |

A conversation record has at most 400 characters. The final reply needs an answer record or explicit
silence.

Complete records arrive in `content.block.started` and then `content.block.completed`. Durable
iterations report `presentation_content`, an empty array if no valid records exist. Stable block IDs
prevent duplicate display and speech if a stream record also appears in the final reply.

In `output.interrupted`, `abort` is `requested` or `acknowledged`. An acknowledgement means native
cancellation completed or no synthesis call was active. It does not say when the device played its
last sample. Native cancellation is cooperative. Pocket can finish latent generation for the current
text chunk before its first audio callback.

The agent reports `waiting_for_input` for approvals and ordinary questions. Answer through the
authenticated interface, not by voice. A `task.cancellation` event reports `requested`, with a
message and an optional `turn_id`. Cancellation does not undo completed actions.

## Operations

`Session.create()` uses the gateway's configured runtime unless you pass `runtime_id`. You cannot
change the runtime after creation. Before you send a direct HTTP request with a `runtime_id` other
than `python`, check `client.routes.get_capabilities()` for `session_runtime_selection: true`. The
runtime catalog
returns `types.RuntimeList`.

| Task | Typed call | Generated method |
|---|---|---|
| Create a session | `Session.create(...)` | `client.routes.post_sessions(body=...)` |
| List session runtimes as `types.RuntimeDescriptor` records | `Session.list_runtimes()` | `client.routes.get_runtimes()` |
| Read the session runtime | `session.read().runtime_id` | Read `runtime_id` from `client.routes.get_session(session_id)` |
| List models with prices and limits | `Model.list(...)` | `client.routes.get_models()` |
| Read the limits of a provider | `Model.limits(provider)` | `client.routes.get_provider_limits(provider_id)` |
| Read the model of a session | `session.model()` | `client.routes.get_session_model(session_id)` |
| Pin or clear the model of a session | `session.select_model(provider, model)` | `client.routes.patch_session_model(session_id, body=...)` |
| Read the directory of a session | No typed call | Read `root` from `client.routes.get_session(session_id)` |
| Change the directory of a session | No typed call | `client.routes.patch_session(session_id, body={"root": ...})` |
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
| Save a snapshot | `session.export()` | `client.routes.get_session_snapshot(session_id)` and its `.content` |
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

Pass an absolute path on the gateway machine to `Session.options(project)` to select a project. Use
the same `client.routes.post_sessions(body=...)` call to set `sources`, `extensions`, `tools`, or
`idempotency_key`.

```python
options = Session.options(os.environ["VIS_PROJECT_ROOT"])
row = client.routes.post_sessions(body={**options, "sources": ["project"], "extensions": ["-spel"]})
```

| Option | Effect |
|---|---|
| `sources` | The configuration tiers that the session reads: `global`, `project`, both, or none. [Leave out global or project configuration](configuration.md#leave-out-global-or-project-configuration) describes each tier |
| `extensions` | Keeps the named extensions, or turns off each `-name` entry. An empty list turns off every optional extension |
| `tools` | Keeps only the named tools of the extensions that they name, or turns off each `-name` entry. A `*` matches any part of a name, as in `py.repl_*`. [Choose single tools](configuration.md#choose-single-tools) describes the rules |
| `idempotency_key` | For 10 minutes, the same key returns the session that the first request made, also while that request still runs. A key has 1 to 200 characters |

Use a new key for each session. If a request fails, the gateway does not keep its key, so a retry
can create the session.

The gateway returns 400 for an unknown tier, extension, or tool. The gateway also returns 400 for an
empty `tools` list or one that mixes names with `-name` entries. If `root` is not an existing
directory, the
gateway returns 400 with `not-a-directory` and does not create a session.

## Change the tools of a session

```python
session = Session.get(session_id)
session.update(tools=["-py.repl_start", "-py.repl_stop"])
```

For an `Agent`, use `agent.session.update(tools=[...])`. The list replaces the saved list and
applies at once in an idle session or at the next step in a busy one. The list survives a resume. To
turn every tool back on, send `["*"]`.

An unknown tool or a list that mixes the two forms returns 400 and leaves the old list in place. An
archived session returns 409.

## Read the key bindings

Extensions can bind keys to slash commands and terminal verbs. See
[how extensions declare bindings](extension-api.md#key-bindings).

```python
from blockether.vis import keybindings

for binding in keybindings.list(session=session):
    print(binding)
```

`client.routes.get_session_keybindings(session.id)` returns the raw result. The list follows
extension order, then declaration order. Each binding has `key` and `extension`. A command binding
has `command`, `label`, and `group`, and a terminal verb has `action`. A function binding sets `run`
to true and has a `label` and `group`.

### Run a key binding

To run a function binding without a terminal, call it by extension, key, and group:

```python
from blockether.vis import keybindings

result = keybindings.run("deploy", "D", group="Extensions", session=session)
print(result)
```

`client.routes.post_session_keybindings_run(session.id, body=...)` sends the same request. The
result has `status` set to `ok` or `error`, plus `title` and `body` if the function returns them.

## Choose the model of a session

Model requests can cost money. Check `pricing` before you pin a model for later turns.

```python
models = Model.list(is_available=True)
priced = [model for model in models if model.pricing]
cheap = min(priced, key=lambda model: model.pricing["input"])
session.select_model(cheap.provider, cheap.name)
print(session.model())
```

`Model.list()` returns `Model` records in the same order as the TUI and app pickers. `provider`
filters by provider. With `is_available=True`, the list only shows providers that are signed in.
`Model.limits(provider)` fetches a fresh limits report and returns an error report if the read
fails.

`session.select_model(provider, model)` sets the model for new turns. Running and queued turns keep
their models. Call `session.reset_model()` to clear the pin. `session.model()` returns a
`SessionModel` with `provider`, `model`, `is_pinned`, `default_provider`, and `default_model`.

The model records have these fields:

| Field | Value |
|---|---|
| `provider`, `name`, `label` | The identity of the model |
| `is_reasoning`, `is_tool_call`, `is_image_input` | Examples of the capabilities |
| `context`, `input_limit`, `output_limit` | The token limits |
| `billing` | `metered`, `subscription`, or `local` |
| `pricing` | US dollars for each million tokens: `input`, `output`, `cache_read`, and `cache_write`. `None` in Python and `null` in JSON when Vis has no price for the model |
| `limits` | The limits report of the provider |

The gateway returns 400 with `unknown-provider` if it does not serve the provider. The gateway
returns 409 if you try to change the model pin of an archived session.

## Change the directory of a session

```python
print(client.routes.get_session(session.id).get("root"))
moved = client.routes.patch_session(session.id, body={"root": "/Users/me/projects/api"})
print(moved["root"])
```

The session row has no `root` when the session has no directory. The new root must be an existing
directory, or the gateway returns 400. The session moves to the project of the new root. The change
works like [`/cd` in chat](sessions.md#change-the-directory-of-a-session).

`GET /v1/sessions/:sid/vc` returns the version-control state of the directory.

## Send a message and wait

```python
turn = session.send("Summarize TODO.md without changing files.")
result = turn.wait(timeout=300)
print(result["status"], result["content"])
```

`send()` returns a `Turn` when the gateway accepts the message, before the model finishes.
`turn.wait()` reads the turn until it reaches `completed`, `failed`, `cancelled`, `suspended`, or
`error`. Failure is a status, not an exception or an HTTP error. Check `status` before you use
`content`.

If the wait times out, `wait()` raises `VisTimeout` and the turn keeps running. Wait again or call
`turn.cancel()`.

Send a prompt or a slash command such as `/rename Release notes`. To use a different configured
model for one message, pass `provider` and `model`. To retry after a network failure without sending
a second message, reuse the `idempotency_key`. Without a key, each call sends a new message.

### Run a task and read a typed answer

```python
from pydantic import BaseModel


class Summary(BaseModel):
    title: str
    open_items: list[str]


summary = session.run("Summarize TODO.md without changing files.", response_model=Summary)
print(summary.open_items)
```

Like `Agent.run()`, `run()` sends a message and waits. The default result is the turn as a
dictionary. With `response_model`, the SDK checks the final answer and returns an instance of the
Pydantic model.

An answer that fails validation starts a correction turn, which costs model tokens.
`max_corrections` defaults to 2. If no answer matches, `run()` raises `StructuredOutputError` with
every attempt. See [how to handle invalid answers](python-sdk.md#handle-invalid-answers).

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

`Attachment.list` keeps each version of a repeated filename and omits files that you uploaded with
the message. Use `Attachment.get` to select one file. `Attachment.read` downloads its bytes, and
`Attachment.show` displays it where Vis supports display.

`Session.artifacts` reads artifact records. `Attachment.upload` stages a file for a later turn.
`Attachment.publish` reports output from an active callback.

### Continue a conversation with an Agent

A [private `Agent`](python-sdk.md#let-your-program-own-a-private-agent) supports the same calls. Use
`send()` instead of `run()` if you need a handle to follow, wait for, or cancel the turn.

```python
with Agent(project=".") as agent:
    first = agent.run("Explain the test setup without changing files.")
    if first["status"] == "completed":
        turn = agent.send("Which test should I run first?")
        result = turn.wait(timeout=300)
        print(result["status"], result["content"])
```

`agent.session` has the session ID and transcript. A local agent discards its history when it
closes. To keep it, save the bytes from `agent.session.transcript(format="markdown").content` before
the context closes.

Both calls use the engine's configured provider and model by default. `run()` and `send()` accept
`Session.send()` options such as `provider`, `model`, and `idempotency_key`.

## Follow progress

Pass the session and the handle from `Session.send`. The stream stays open after a turn ends. Stop
when a `turn.completed`, `turn.failed`, or `turn.cancelled` event matches your turn ID. Close the
stream
when you stop reading. Closing it does not cancel work.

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

`Session.events` follows the raw event log of one session. If you only need the result, use
`Session.run` without an event loop in your script.

### Read the raw event log over HTTP

Use `GET /v1/events?sids=<sid>:<cursor>` for one session. The cursor is a nonnegative integer and
defaults to `0` when you give only the session ID. An integer `Last-Event-ID` header takes
precedence. `replay=full` is the only replay option.

The gateway sends `subscription.ready`, then all stored events after the cursor, then live events.
If the cursor is outside the stored range, `subscription.ready` gives the current head as `cursor`.
Next comes `event.elided` with `event_type` set to `replay`, `reason` set to `replay_unavailable`,
and `seq` set to the head. The gateway also sends this gap marker if a stored event is unreadable.
On a gap, read the stored state that your program needs.

For a one-shot turn, read `GET /v1/sessions/:sid/seq` before you submit the turn. Follow events
from that sequence number. If you see a gap, read the stored turn row.

### Stop following events

Use `idle_timeout` to stop the stream after a period with no events. The turn can keep running. With
`AsyncClient`, pass the `aio.Session` and the turn from `await session.send(...)`. Cancel the task
when your application no longer needs events.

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

`event.activity` holds the full Activity receipt for the event. A receipt includes immutable rows,
outcome counts, and evidence. Check `history` to see whether the receipt covers only one page. The
`groups` property groups calls by operation. `argument_groups` groups them by identical arguments.
Neither property changes `rows` or serialization.

A row with a persistent `handle_id` can hold several calls in `children`. Read the head for the
latest outcome. Expand its children for each call's state and evidence. The ID is specific to the
extension and its Python form, not the whole session. For an extension example, read
[Link receipts for one operation](extension-api.md#link-receipts-for-one-operation).

`event.view` decodes events for forms, live views, patches, and closures. Read a saved event offline
with `types.Event.from_wire`. On close, `event.view.result` holds the receipt. Call
`result.to_wire()` for JSON data.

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

The Task list includes running Tasks and finished Tasks that the agent has not acknowledged. Once
the agent acknowledges a finished Task, the Task leaves the list. You can still read its final state
by ID. The session keeps up to 128 acknowledged Tasks. An
unknown ID, including a receipt the session no longer keeps, raises `errors.GatewayError` with
status 404.

```python
for row in client.routes.get_session_tasks(session_id)["tasks"]:
    print(row["id"], row["name"], row["state"])

# Use the ID of the Task that you want to stop.
row = client.routes.get_session_task(session_id, task_id)["task"]
if row["state"] == "running":
    result = client.routes.post_session_task_cancel(session_id, task_id)
    print(result["requested"])
```

The list returns `tasks`. A read returns `task`. Each row has an `id`, a `name`, a `kind`, a
`state`, and `view_ids` for the Task's live views. The `kind` is `tool`, `bash`, `mcp`, or
`subagent`. The `state` is `running`, `done`, `failed`, or `cancelled`. The optional `label`
displays the Bash command on one line or the full tool name.

If `requested` is true, the gateway accepted a stop request with reason `person`. The Task may still
be running.

### Follow Task events

To follow the full Task list, read `tasks` and `tasks_seq` from `session.detail` on the
[attachment stream](#attach-to-live-sessions). Replace the list at `tasks_seq` and ignore older
Task events. Apply each later `task` row in `seq` order:

| Event | Update to a running list |
|---|---|
| `task.started` | Add the row |
| `task.updated` | Replace the row |
| `task.ended` | Remove the row |

A stop request sets `cancel_reason` in `task.updated` while the Task is still `running`. Read the
final state from `task.ended`.

For polling, use `GET /v1/sessions/:sid/events-since?tasks=true&cursor=-1` to read a Task baseline.
The baseline record gives `tasks` and `tasks_seq`. Use the response's `cursor` to poll for Task
ends. Without `tasks=true`, the route reads all stored event types and requires a nonnegative
cursor.

## Attach to live sessions

The terminal and Companion use one server-sent event stream per client. Open `GET /v1/attach` and
wait for `stream.ready`. The frame gives `stream_id`, `epoch`, `server_time_ms`, and `max_sessions`.
The gateway allows 32 sessions per stream. The stream requires gateway protocol 24. A gateway
rejects an incompatible client with `426`.

| Query field | Value |
|---|---|
| `fleet` | Set to `true` to receive machine-wide updates such as session status. The default is `false`. |
| `app_patches` | Set to `elided` to omit the payload of a large app patch. |
| `app_opens` | Set to `summary` to receive only the summary of a large app. |

### Change the sessions on the stream

Send `POST /v1/attach/:stream_id` with the ID from `stream.ready`. Authenticate the request and
keep the ID secret. The ID is valid only while the stream stays open. If the opener has a client
ID, the control request must use that client ID.

| Field | Value |
|---|---|
| `detach` | Session IDs to remove. The gateway applies these first. |
| `attach` | Objects with `session_id` and a positive `attach_id`. Put the open session first. |
| `after`, `epoch` | Optional pair in each `attach` object. Send them only if you have a complete snapshot and have applied live events through `after`. |

Use a new `attach_id` greater than every ID already used on this stream. Sending the current ID
again for the same attached session does nothing. Omit a list if you have no changes for it. Keep
the body at or below 64 KiB. Do not list a session twice in `attach` or in both lists. The gateway
validates the request before it applies the changes.

| Status | Result |
|---|---|
| `200` | `attached` lists session and attach ID pairs. `detached` and `missing` list session IDs. |
| `400` | The request is invalid. |
| `404` | The stream is closed or unknown. Open a new stream. |
| `409` | The request exceeds `max_sessions` from `stream.ready`. |

### Apply the snapshot and live events

`session.attached` gives the snapshot at `seq` before the gateway sends later live events. `turn`
is `null` if no turn runs. Otherwise `turn.frames` holds the state of the open iteration. Apply
those frames without sounds, notifications, or navigation. Keep earlier iterations that you
already have. After the first render, read missing earlier iterations from
`GET /v1/sessions/:sid/turns/:tid/trace`.

If `turn.is_truncated` is true, the snapshot omits some data. A large turn start can omit parts of
the request. Read the stored turn for the full request. A long text field keeps its newest text
until `iteration.completed` supplies the full text.

The gateway sets `reset:false` only when `epoch` matches and `after` is in the stored range. The
missed events must be readable and fit the limits of 512 events and 2 MiB. The whole encoded
snapshot must also fit in 1 MiB. `missed` gives events in order and excludes turn stream frames
such as content deltas. Apply `missed` as live events before you apply the open iteration.

On `reset:true`, `missed` is absent. Clear the live state, apply the snapshot, and start separate
reads for session metadata, queue, transcript tail, views, forms, and the open app. Use each
record's revision to merge the answer with live updates. On a live `event.elided` with reason
`frame_size`, read the affected record, such as the stored turn or view.

Drop live frames for a detached session or one waiting for its snapshot, except `session.deleted`.
Accept `session.attached` and `session.detail` only for the current `attach_id`. After the snapshot,
ignore live session events at or below the last applied `seq`. Do not apply this rule to fleet
events or attachment frames.

`session.detail` arrives separately with the goal, Tasks, and team. Live events can arrive before
it. Use `tasks_seq` and the team clocks to keep newer updates.

After a disconnect, open a new stream and attach the sessions you still need. Put the open session
first and send `after` and `epoch` for sessions with complete state. Keep those values in memory.

Companion keeps the open session and up to seven recent sessions attached. It detaches a recent
session after five minutes idle. The terminal keeps the current tab and recent open tabs attached,
up to `max_sessions`. Both clients use fleet events for other sessions.

## Answer a form

Leave credential and permission forms to a person. For other forms, such as a request to select an
environment, use the field `name` as the key. [The answer](human-input.md#the-answer) lists the
value types.

```python
from blockether.vis import View, hitl

for request in hitl.pending(session=session):
    print(request.id, request.title)
    if request.title == "Select environment":
        request.reply({"env": "staging"})
```

`hitl.pending` returns `InputRequest` handles. `InputRequest.reply` submits values for one form.
`InputRequest.cancel` closes it without an answer.

## Queue and cancel messages

Messages sent during a turn wait in send order. The queue survives a gateway restart.

```python
for queued in session.turns(status="queued"):
    print(queued["turn_id"], queued["request"])
```

Without `status="queued"`, the result includes every turn and its full content. To change the queue
or stop work, use these calls:

- `client.routes.patch_session_turn(session_id, turn_id, body={"request": "New text"})` edits a
  queued message.
- `client.routes.delete_session_turn(session_id, turn_id)` removes a queued message.
- `turn.cancel()` or `client.routes.post_session_turn_cancel(session_id, turn_id)` cancels a turn.
- `client.routes.post_session_cancel_current(session_id, body={"idempotency_key": key})` cancels a
  running turn if you lost its ID. Use the `idempotency_key` from the message that started the turn.
- `client.routes.post_session_resume_queue(session_id)` resumes a queue after a failed turn and
  starts the next message.
- `client.routes.post_session_drain_queue(session_id)` starts the oldest queued message when the
  session is idle.

If a turn is no longer queued, the gateway returns 409 when you try to edit or remove its queued
message.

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

The SDK sends the first argument of `Session.list()` as `q` and `cursor` as `after`. Pass the other
filters as
keywords. `client.routes.get_sessions_search(query=...)` sends the same request.

Results list the most recently active sessions first. An empty `q` lists recent sessions. Search
words match the title or conversation and add a `match` object with the match locations and
excerpts. The other fields match the rows of `Session.list()` without a search.

| Parameter | Effect |
|---|---|
| `q` | The search words |
| `project_id` | Restricts the results to one saved project |
| `root` | Restricts the results to one project directory. An empty `root` selects sessions without a project |
| `group_ids` | Selects any group in a comma-separated list. An empty value selects no groups |
| `archived` | `exclude` lists active sessions, `include` lists all sessions, and `only` lists archived sessions. The default is `exclude` |
| `limit` | The page size, from 1 to 1000. The default is 50 |
| `after` | The `next_cursor` value of the previous page |

Omit `project_id`, `root`, and `group_ids` to search all projects and groups. The gateway applies
scopes before it counts results or sets page boundaries and cursors. `total` counts sessions across
all pages. `has_more` is false on the last page.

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

Call `recent_session_ids()` inside a connected client and pass a saved `Session` to
`print_events()`. With `AsyncClient`, call `await aio.Session.list(limit=20, include_empty=True)`.

Each page follows the app's order for active sessions. `Session.list(limit=20)` skips empty sessions
by default. To find a new, unused session, set `include_empty=true`.

| Parameter | Effect |
|---|---|
| `limit` | The page size. Without `limit` and without a scope, the page has 20 sessions |
| `after` | The `next_cursor` value of the previous page |
| `root` | Restricts the list to one project directory |
| `project_id` | Restricts the list to one saved project |
| `include_empty` | `true` also lists the sessions with no title, no turns, and no running turn. The default is `false`. Another value gets 400 with the type `invalid-request` |

`total`, `next_cursor`, and `has_more` use the same filters as the page.

### Inspect the record of a session

```python
found = Session.get(session_id).inspect(search="release notes")
for match in found["matches"]:
    print(match["turn"], match["text"])
turn = Session.get(session_id).inspect(turn=2)["turn"]
print(turn["answer"])
```

The result matches `Session.inspect` in an extension.
[Find and read sessions](extension-api.md#find-and-read-sessions) describes the views and fields.

| Parameter | Effect |
|---|---|
| `view` | `index`, `blocks`, `diagnosis`, `usage`, `council`, `events`, `full`, or `logs`. The default is `index` |
| `turn`, `iteration`, `block` | Select one turn, one iteration of the turn, and one block of the iteration. Positions start at 1 |
| `log` | With `view="logs"`, the `log` name of one file from the list. Pass it in the `query` of `client.routes.get_session_inspect()` |
| `offset`, `limit` | Select the next part of a long answer, of block output, or of a list. With `log`, they count bytes |
| `search` | Words to find in the views `index` and `blocks`. The answer then has `matches` |

You do not need `introspection`. A parameter that the view does not accept returns 400
`invalid-request`.

`view="logs"` reads the [log files](logging.md#find-the-right-file) of the session, not the
database. Without `log`, `logs` lists the Bash command logs and routing logs, newest first, with
`log`, `kind`, `bytes`, and `modified_at`. A page has 50 files by default and 200 at most. With
`log`, the answer has `log.text` from byte `offset`, 16 KB by default and 64 KB at most.
`log.next_offset` is the start of the next page, or `null` at the end. Log maintenance deletes old
files, so a file in an earlier list can be gone.

## Fork a session

```python
points = client.routes.get_session_forks(session.id)["turns"]
fork = session.fork(through_turn_id=points[0]["turn_id"])
print(fork.id)
```

`client.routes.get_session_forks()` lists turns oldest first, with `turn_id` and `request` for each
one. The new session includes turns up to and including `through_turn_id`, or all turns if you omit
it. `fork()` returns the new handle. Read [What a fork keeps](sessions.md#what-a-fork-keeps) before
you choose a turn.

The gateway returns 409 if the session has no turns or the turn belongs to another session.

## Organize sessions into groups

A group belongs to one project. Select the project with `root` or `project_id`.

```python
from blockether.vis import Group, Session

group = Group.ensure("Release apps", root=os.environ["VIS_PROJECT_ROOT"])
session.assign_group(group)
new_session = Session.create(group=group)
```

`Group.ensure` gets a group by name or creates it. `Group.create` always creates one. The gateway
returns 409 for a duplicate name in the project.

Use `Group.list` to list groups and `Group.get` to find one by ID. The `archived` filter accepts
`exclude`, `include`, or `only`. The list shows the most recently active group first. A new group
counts as active.

`Group.update` sets the name, color, or archive state. `Group.delete` keeps sessions unless you pass
`delete_sessions=True`. `Group.council` returns the group's Council.

`Session.group` reads the group. `Session.assign_group` moves the session, or removes it from its
group if you pass `None`.

## Rename, star, archive, or delete a session

Send one field per request. You cannot archive a session while a turn runs.

```python
session.update(title="Release notes for 3.2")
session.update(is_favorite=True)
session.update(archived=True)
```

`session.delete()` permanently deletes the session.

## Archive many sessions

Select sessions by `root`, `project_id`, or `ids`. A blank `root` selects sessions outside a
project. With `loose` true, the gateway skips sessions in groups. It also skips busy sessions and
lists them under `working`.

With `dry_run` set to true, the gateway changes nothing. The response lists the sessions it would archive
under `archived`. Use that count to ask for confirmation.

```python
scope = {"root": "/srv/projects/shop", "loose": True}
preview = client.routes.post_sessions_archive(body={**scope, "dry_run": True})
result = client.routes.post_sessions_archive(body=scope)
print(len(result["archived"]), "archived,", len(result["working"]), "still working")
```

## Export a session

Before you share an export, read [Export a session](sessions.md#export-a-session) for what Vis
includes and what to check for private data.

```python
from pathlib import Path

Path("session.md").write_bytes(session.transcript(format="markdown").content)
```

`format` accepts `json`, `markdown`, or `html`. The default is `json`. The response keeps the
gateway's bytes and headers.

## Save and restore a session snapshot

A `.vissnap` file holds a session, its managed child sessions, and their Council messages. Use it to
back up the tree or move it to another gateway. Protect it like the session itself because it
contains the whole conversation, including private data.

```python
from pathlib import Path

Path("release.vissnap").write_bytes(client.routes.get_session_snapshot(session.id).content)

data = Path("release.vissnap").read_bytes()
info = Session.snapshot_manifest(data)
print(info["root_session_id"], info["counts"])
restored = Session.restore(data, root=os.environ["VIS_PROJECT_ROOT"], key="release-1")
print(restored.id)
```

The snapshot route returns the file bytes. `Session.snapshot_manifest()` reads `vis_version`,
`created_at`, `root_session_id`, `sessions`, `counts`, and `sizes` without a gateway request. If the
bytes are not a snapshot, the call raises `ValueError`.

`Session.restore()` creates a session tree and returns its root handle. Set the project folder with
`root` and the group with `group_id`. Reuse a `key` to get the first restored session without making
another tree. Without a key, every restore creates a tree.

A restore changes the session tree:

- Each session gets a new ID. `imported_from` records the source session, the snapshot's SHA-256,
  and the key.
- Your permissions replace the permissions from the snapshot.
- A turn that ran at export time comes back as interrupted. Send a new message to continue.
- A Council question that waited for an answer comes back as interrupted.

The snapshot leaves out the prompt cache, the files in the session root, provider credentials,
and sessions and messages outside the tree. Restore those files separately.

The **Session snapshot limit** setting, `session_snapshot_limit`, caps exports and restores. Choose
`256_mib`, `512_mib`, or `1_gib`. The default is `1_gib`.

A refusal raises `errors.GatewayError` with a status and a code:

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

`View.list` returns handles at one point in time. `View.get` reads one by ID.
`client.routes.get_session_views_live(session.id)` returns raw records under `views`.

The `placement` filter accepts `inline`, `panel`, or `attachment`. Without it, you get all views
except archived apps. With `archived` true, you get only archived [apps](live-views.md#apps). To
compare placements, read [Choose a placement](live-views.md#choose-a-placement).

A panel view also has `placement`, `key`, `extension`, and `is_stale`. After a gateway restart,
`is_stale` stays true until the extension loads again. A stale app with `is_reconnectable` true can
reconnect through `connect`.

### Change an input or press a button

```python
view = View.get(view_id, session=session)
view.action({"action": "change", "node_id": "env", "value": "staging"})
view.action({"action": "activate", "node_id": "refresh"})
```

`View.action` accepts an action name or a mapping. A closed or disconnected app can return 409.

| Action | Effect |
|---|---|
| `change` | Sets the `value` of one input |
| `activate` | Presses a button or a selectable card |
| `submit` | Presses a submit button. [Collect input in a view](live-views.md#collect-input-in-a-view) lists the `values` that it sends |
| `shortcut` | Presses a shortcut. An accepted press answers the `shortcut` id. A key without a shortcut answers `is_accepted` false and `reason` `unbound` |
| `connect` | Connects a stale app with `is_reconnectable` true again, as the clients do when a person opens the app. Vis calls the [`on_reload` hook](live-views.md#after-a-reload-of-your-extension) of the app. A refusal returns 409 with `reason` `disconnected` |

### Run an app from a program

Your program can open an [app in a session](live-views.md#run-an-app-from-your-own-program) and read
its events. Only the owner can change it. The client binding identifies the owner.

```python
from blockether.vis import View, ui

app = View.attach(
    ui.app("Release checklist", ui.button("ship", label="Ship"), key="release"),
    session=session,
    on_event=print,
)
```

`View.attach` returns a `View`. To open nodes without an app declaration, use `View.open`. Replace
nodes with `View.update` and close the view with `View.close`. For a raw envelope, call
`client.routes.post_session_apps(session.id, body=...)`.

### Run a global app from a program

A global app belongs to no session. Use one for a tool such as a build monitor that serves every
session. People open it from its icon in the Companion header or from the `C-x b o` apps list in the
TUI. Only a program can open a global app, and it must supply a `key`.

```python
from blockether.vis import View, ui

app = View.open("Build lights", ui.button("refresh", label="Refresh"), placement="global", key="lights", on_event=print)
```

List global views with `View.list(scope="global")`. Read a raw record with
`client.routes.get_app(view_id)`. Keep durable data in your own store. After a restart, open the
same key with that data.

### Read a log page

```python
page = client.routes.get_session_views_live_log(
    session_id, view_id, "build/log", query={"query": "error", "from": 0, "limit": 100}
)
for number, line in zip(page["line_numbers"], page["lines"]):
    print(number, line)
```

The method sends the node ID in the `node` query parameter. The result has `lines`, `line_numbers`,
`matched`, and
`total`.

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

Use `revision` to keep pages on the same version. A changed history returns 409. Start again from
the first page.

### Export Activity history

```python
response = client.routes.get_session_activity_export(session_id, activity_id, query={"revision": revision})
print(response.content.decode())
```

An incomplete export raises `ProtocolError`. Read the history again, then retry the export.

## Session operation names

- `Session.read` returns a new handle with current fields. `Session.update` returns the updated
  handle.
- `Session.goal` starts a goal. `Session.cancel` cancels active work.
- `Session.turns` lists turns. `Session.inspect` reads a view of the stored record.
- `Session.fork` copies the conversation through a saved turn. `Session.delete` deletes the session.
- `Session.transcript` returns `types.Response` with transcript bytes in `content`.
- `Session.export` returns bytes for `Session.restore`. `Session.snapshot_manifest` reads the
  manifest offline.
- `Session.turn` reads a turn by ID. `types.final_answer(record)` returns the final text or `None`.
- `Session.send` returns `types.Turn`. With `AsyncClient`, `await aio.Session.send(...)` returns
  `types.AsyncTurn`.
- `Session.model` reads the selected model. `Session.select_model` pins it. `Session.reset_model`
  clears the pin.

## View handles and records

Builders have lowercase names. The capitalized names in `ui` are handles that `View.node(id)` or
`View.add(builder)` returns. Each handle belongs to one view. Its methods raise `errors.ViewClosed`
after that view closes. For node methods, read [Nodes](live-views.md#nodes).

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

Import these SDK types from `blockether.vis.types` for annotations. For gateway response fields,
read the [OpenAPI document](index.md#build-in-any-language).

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

- To work with saved sessions in Vis, read [Sessions](sessions.md).
- To connect a client and handle gateway errors, read [Python SDK](python-sdk.md).
- To build the views your program watches, read [Live views](live-views.md).
- To generate a client in another language, read
  [Build in any language](index.md#build-in-any-language).
