# Sessions API

Create, run, and reopen [Vis sessions](sessions.md) from your code.

Typed [Python SDK](python-sdk.md) calls return objects such as `Session` handles. Each generated `client.routes` method returns the wire result of one gateway request. For other languages, use [OpenAPI](index.md#build-in-any-language).

## Before you start

[Install the SDK](python-sdk.md#install-the-sdk). Set `VIS_GATEWAY_URL` and `VIS_GATEWAY_TOKEN`. Set `VIS_PROJECT_ROOT` to create a session in a specific project.

```python
import os
from blockether.vis import Client, Model, Session, aio

with Client.gateway(os.environ["VIS_GATEWAY_URL"], token=os.environ["VIS_GATEWAY_TOKEN"]) as client:
    for session in Session.list(limit=5)["sessions"]:
        print(session.id)
```

Run the examples inside the client context. Get a saved session with `Session.get(session_id)` or `await aio.Session.get(session_id)` with `AsyncClient`. Gateway refusals raise `errors.GatewayError`.

## Call session tools

Connect once and select an idle session owned by the gateway owner. Selecting another session leaves earlier tool handles unchanged.

```py
from blockether import vis

with vis.create_client(url=url, token=token) as client:
    tools = client.session(sid).tools
    matches = tools.grep(query="marker")
    text = tools.show(path="README.md")
```

Use `vis.create_async_client(url=url, token=token)` with
`async with` and await each tool call. Both constructors take a gateway URL.
Supply the token when the gateway requires one. Select the session before using tools.
Start the browser with
`tools.browser.start(engine="webkit")` before listing background tabs.
For extension tools, pass the name, arguments and options to
`tools.call("board.read", ["42"], {"preview": True})`.

## Live voice sessions

The gateway supports one live local voice session. The `language` hint guides recognition but does not force the reply language. [Desktop and native mobile setup](sessions.md#use-hands-free-voice).

### Check readiness and start

Use the SDK for the lease and a dedicated WebSocket client for media. The start call leaves microphone access to that client. Connect within 15 seconds. Keep the one-use ticket out of output and storage.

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

To use provider engines, pick ids from `capabilities["engines"]["asr"]["providers"]` and `["tts"]["providers"]`, send them as `asr_engine` and `tts_engine`, and set `privacy` to `provider_speech`. A failed provider transcription falls back to local recognition, or ends the utterance with `utterance.rejected` and reason `transcription_failed`; the session stays open.

Readiness checks gateway engines only. Test the microphone and echo cancellation on device. The profile lists `companion_ios_test` and `companion_android_test` with `mobile_qualified` false. [Native test requirements](sessions.md#test-voice-on-a-phone).

### Read receipts and end the lease

```python
snapshot = client.routes.get_session_voice_live(session.id, voice_id)
receipts = snapshot["receipts"]
client.routes.delete_session_voice_live(session.id, voice_id)
```

On disconnect, check receipts, turn state, and session history before retrying. Older or missing receipts leave the latest request's state unknown. Resend speech only at the user's request.

Closing the lease stops capture and playback. Admitted tasks continue. Live snapshots last five minutes after close. If live state is lost, the read returns a closed snapshot with confirmed receipts from session history. Reading leaves audio stopped, skips replay, and admits no requests.

### Media reference

The shared `voice.json` defines binary frames, controls, epochs, and playback positions. `client.routes.get_session_voice_live_media(session.id, voice_id)` raises `ValueError` before network I/O. Use a media client for the experimental WebSocket protocol.

| Media rule | Detail |
|---|---|
| Input | Send the microphone without pauses: mono 24 kHz PCM16 frames up to 20 milliseconds, stream ID 0, sample offsets from the start of the capture generation. The gateway finds speech with FireRedVAD. It opens and ends each utterance and stops playback when the user speaks over it. Keep media out of durable events and client transcripts out of voice controls. Capture generations reject stale input. |
| Output | Epochs reject stale speech after interruption. Playback receipts give conservative estimates of what played. Only committed conversation goes to synthesis. Vis skips provisional text, hidden reasoning, and tool logs. |
| Record size | Up to 400 characters for `conversation`. A final reply needs an answer or explicit silence. |

| Block | Content |
|---|---|
| `conversation` | The same `text` for display and speech. The `phase` is `progress` or the final `answer`. |
| `visual` | Markdown for the screen only, including diagrams and code. |
| `silence` | Silence with reason `user_requested`. |

Complete records arrive in the `presentation_content` of a step, in `step.updated` and in stored steps. Stable block IDs prevent duplicate display and speech when the final reply repeats a record.

| Event or state | Meaning |
|---|---|
| `output.interrupted` | `abort` is `requested` or `acknowledged`. An acknowledgement means native cancellation completed or synthesis was idle. It gives no last-sample time. Native cancellation is cooperative. Pocket can finish latent generation for the current text chunk before its first audio callback. |
| `utterance.started` | The gateway heard speech and opened the utterance with this ID. Its transcripts and admission follow. |
| `waiting_for_input` | Approval or question. Answer in the authenticated interface. |
| `task.cancellation` | `requested` with a message and optional `turn_id`. Completed actions stay in place. |

## Operations

**Review** shows Git changes under the session root. For example, an interactive
client can send `{"action":"read","scope":"staged"}` to `POST /v1/sessions/:sid/review`.

| Scope | Comparison |
|---|---|
| `head` (default) | **Uncommitted** compares the working tree with HEAD. It includes new, untracked files. |
| `unstaged` | Compares the working tree with the index. It includes new, untracked files. |
| `staged` | Compares the index with HEAD. |

Use `"full":true` for full files or `"action":"refresh"` to read again. A comparison
can show up to 1,000 files and 8 MiB of changes. Resolve merge conflicts first.
Review skips ignored new files and submodules. It includes edits from shells,
other sessions and your editor. It keeps no journal and assigns no author.

Companion reads changes when you open **Review**. While the panel is visible,
it reads again when a turn ends in this session. Use **Refresh** to see edits
made between turns. Tool calls never wait for Review.

While you edit a comment, Companion waits to show the new diff. It matches each
saved comment to the same lines in the same file, using nearby lines to tell
copies apart. If the match is missing or unclear, **Unplaced** keeps the note
below the diff. **Add to prompt** uses the updated line numbers or quotes the
original fragment for an unplaced note. You choose when to send the prompt.
Agent requests return HTTP 403.

`Session.create()` uses the gateway runtime by default. Choose `runtime_id` at creation. Before sending `runtime_id` over HTTP, check `client.routes.get_capabilities()` for `session_runtime_selection: true`. The catalog returns `types.RuntimeList`.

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
| Cancel the running turn without its ID | `session.cancel()` | `client.routes.post_session_cancel_current(session_id, body={})` |
| Start the oldest queued message | No typed call | `client.routes.post_session_drain_queue(session_id)` |
| Resume a paused queue | No typed call | `client.routes.post_session_resume_queue(session_id)` |
| Search sessions | `Session.list(search, ...)` | `client.routes.get_sessions_search(query=...)` |
| List sessions | `Session.list(...)` | `client.routes.get_sessions(query=...)` |
| Read the history of a session | `Session.get(session_id).history(...)` | `client.routes.get_session_history(session_id, query=...)` |
| List the turns that a fork can keep | No typed call | `client.routes.get_session_forks(session_id)` |
| Fork a session | `session.fork(...)` | `client.routes.post_session_forks(session_id, body=...)` |
| List Private Spaces | `Space.list(...)` | `client.routes.get_spaces(query=...)` |
| Create a Private Space | `Space.ensure(...)`, `Space.create(...)` | `client.routes.post_spaces(body=...)` |
| Change or archive a Private Space | `space.update(...)` | `client.routes.patch_space(space_id, body=...)` |
| Delete a Private Space | `space.delete(...)` | `client.routes.delete_space(space_id, query=...)` |
| Add a session to a Private Space | `session.add_space(...)`, `Session.create(spaces=[...])` | `client.routes.put_session_space(session_id, space_id)` |
| Take a session out of a Private Space | `session.remove_space(...)` | `client.routes.delete_session_space(session_id, space_id)` |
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
| Open or adopt a global app | `View.open(..., placement="global")` | `client.routes.post_live_views(body=...)` |
| List the global apps | `View.list(scope="global")` | `client.routes.get_live_views(query=...)` |
| Read one global app | `client.routes.get_live_view(view_id)` | `client.routes.get_live_view(view_id)` |
| Press a button in a global app | `view.action(action)` | `client.routes.post_live_view_actions(view_id, body=...)` |

## Create a session

```python
from blockether.vis import Session

session = Session.create()
print(session.id)
```

Pass an absolute gateway path to `Session.options(project)`. Set these options in `client.routes.post_sessions(body=...)`.

```python
options = Session.options(os.environ["VIS_PROJECT_ROOT"])
row = client.routes.post_sessions(body={**options, "sources": ["project"], "extensions": ["-spel"]})
```

| Option | Effect |
|---|---|
| `sources` | The configuration tiers that the session reads: `global`, `project`, both, or none. [Leave out global or project configuration](configuration.md#leave-out-global-or-project-configuration) describes each tier |
| `extensions` | Keeps the named plugins, or turns off each `-name` entry. An empty list turns off every optional plugin |
| `project_id`, `space_ids` | File the new session at creation. `space_ids` lists its Private Spaces. |
| `idempotency_key` | For 10 minutes, the same key returns the session that the first request made, also while that request still runs. A key has 1 to 200 characters |

Use a fresh key for each new session. Failed requests release their keys for retry. Send `?include=resume` to `POST /v1/sessions` for the root, queue and replay cursor in the same reply.

| Error | Fix |
|---|---|
| 400 for unknown tier or plugin | Use known names. |
| 400 `not-a-directory` | Set `root` to an existing directory. No session was created. |

## Read the key bindings

Plugins can [bind keys](plugin-api.md#key-bindings) to slash commands, terminal verbs, and functions.

```python
from blockether.vis import keybindings

for binding in keybindings.list(session=session):
    print(binding)
```

`client.routes.get_session_keybindings(session.id)` gives raw records in plugin, then declaration order.

| Binding | Fields |
|---|---|
| All | `key`, `extension` |
| Command | `command`, `label`, `group` |
| Terminal verb | `action` |
| Function | `run` true, `label`, `group` |

### Run a key binding

Call a function binding by plugin, key, and group, without a terminal.

```python
from blockether.vis import keybindings

result = keybindings.run("deploy", "D", group="Plugins", session=session)
print(result)
```

`client.routes.post_session_keybindings_run(session.id, body=...)` sends the same request. The result gives `status` (`ok` or `error`) and any `title` and `body` returned.

## Choose the model of a session

Check `pricing` before pinning a model.

```python
models = Model.list(is_available=True)
priced = [model for model in models if model.pricing]
cheap = min(priced, key=lambda model: model.pricing["input"])
session.select_model(cheap.provider, cheap.name)
print(session.model())
```

| Call | Behavior |
|---|---|
| `Model.list()` | `Model` records in app picker order. Filter with `provider`. `is_available=True` limits results to signed-in providers. |
| `Model.limits(provider)` | Fresh limits report or an error report if the read fails. |
| `session.select_model(provider, model)` | Pin for new turns. Running and queued turns keep their models. |
| `session.reset_model()` | Clear the pin. |
| `session.model()` | `SessionModel` with `provider`, `model`, `is_pinned`, `default_provider`, and `default_model`. |

| Field | Value |
|---|---|
| `provider`, `name`, `label` | The identity of the model |
| `is_reasoning_supported`, `is_tools_supported`, `is_vision_supported` | Examples of the capabilities |
| `context`, `input_limit`, `output_limit` | The token limits |
| `billing` | `metered`, `subscription`, or `local` |
| `pricing` | US dollars for each million tokens: `input`, `output`, `cache_read`, and `cache_write`. `None` in Python and `null` in JSON when Vis has no price for the model |
| `limits` | The limits report of the provider |

An unsupported provider returns 400 `unknown-provider`. Changing the pin on an archived session returns 409.

## Change the directory of a session

```python
print(client.routes.get_session(session.id).get("root"))
moved = client.routes.patch_session(session.id, body={"root": "/Users/me/projects/api"})
print(moved["root"])
```

A session without a directory has no `root`. The new root must be an existing directory, or the
gateway returns 400. The session moves to the project of the new root. The change works like
[`/cd`](sessions.md#change-the-directory-of-a-session).

## Send a message and wait

```python
turn = session.send("Summarize TODO.md without changing files.")
result = turn.wait(timeout=300)
print(result["status"], result["content"])
```

Send a prompt or slash command such as `/rename Release notes`. Pass `provider` and `model` for a one-turn override. Reuse `idempotency_key` to retry a network failure. Without one, each call sends a new message.

| Call | Result |
|---|---|
| `send()` | `Turn` as soon as the gateway accepts the message. |
| `turn.wait()` | Polls until `completed`, `failed`, `cancelled`, `suspended`, or `error`. Check `status` before reading `content`. Turn failure is reported in `status` only. |
| `wait()` timeout | Raises `VisTimeout`. The turn keeps running. Wait again or call `turn.cancel()`. |

Over HTTP, read `GET /v1/sessions/:sid/turns/:tid?wait_ms=30000` to wait for the turn. `wait_ms` accepts `0` through `30000`. At the limit, the gateway returns the current turn even if it is still running. [Read its steps](#follow-the-steps-of-a-turn) to see the work. Use the `seq` from `POST /v1/sessions/:sid/turns` as the starting cursor when you replay its session events.

### Run a task and read a typed answer

```python
from pydantic import BaseModel


class Summary(BaseModel):
    title: str
    open_items: list[str]


summary = session.run("Summarize TODO.md without changing files.", response_model=Summary)
print(summary.open_items)
```

Like `Agent.run()`, `run()` sends a message and waits. It returns a turn dictionary by default. Pass `response_model` to validate the answer and get a Pydantic instance.

Invalid answers trigger correction turns that cost model tokens. `max_corrections` defaults to 2. If validation still fails, `StructuredOutputError` holds every attempt. [Handle invalid answers](python-sdk.md#handle-invalid-answers).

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

| Call | Result |
|---|---|
| `Attachment.list` | Every version of a filename, excluding uploads from your message. |
| `Attachment.get`, `Attachment.read`, `Attachment.show` | Pick one file, read its bytes, or display it where supported. |
| `Session.artifacts` | Artifact records. |
| `Attachment.upload` | Stage a file for a later turn. |
| `Attachment.publish` | Report output from an active callback. |

### Continue a conversation with an Agent

A [local `Agent`](python-sdk.md#run-a-local-agent) uses the engine's default provider and model. Both `run()` and `send()` accept `Session.send()` options, including `provider`, `model`, and `idempotency_key`. Use `send()` for a handle you can follow, wait for, or cancel.

```python
with Agent(project=".") as agent:
    first = agent.run("Explain the test setup without changing files.")
    if first["status"] == "completed":
        turn = agent.send("Which test should I run first?")
        result = turn.wait(timeout=300)
        print(result["status"], result["content"])
```

`agent.session` has the ID and transcript. A local agent drops history on close. To keep it, save `agent.session.transcript(format="markdown").content` before then.

## Follow progress

`Session.events` follows one session's raw event log. Close it when a terminal event matches your turn ID. It stays open after a turn ends, and closing it leaves work running. Use `Session.run` if you only need the result.

```python
# progress.py
from contextlib import closing


def watch_turn(session, turn):
    terminal = {"turn.completed", "turn.failed", "turn.cancelled", "turn.interrupted"}
    with closing(session.events(cursor=turn.cursor, idle_timeout=30)) as events:
        for event in events:
            print(event.type)
            if event.turn_id == turn.id and event.type in terminal:
                break
    return turn.wait(timeout=300)
```

### Read the raw event log over HTTP

Use `GET /v1/events?sids=<sid>:<cursor>`. The cursor is a nonnegative integer and defaults to `0`. An integer `Last-Event-ID` wins. `replay=full` is the only replay option.

| Sequence | Event |
|---|---|
| Normal | `subscription.ready`, stored events after the cursor, then live events. |
| Cursor out of range | `subscription.ready` with the current head as `cursor`, then `event.elided` with `event_type: replay`, `reason: replay_unavailable`, and `seq` at the head. |
| Unreadable stored event | The same gap marker. |

On a gap, read the stored state you need. For one turn, use `seq` from `POST /v1/sessions/:sid/turns` as the replay cursor. Read the stored turn on a gap.

### Stop following events

`idle_timeout` ends the stream after inactivity. The turn can keep running. With `AsyncClient`, pass the `aio.Session` and turn from `await session.send(...)`. Cancel the reader task when done.

```python
# follow_async.py
from contextlib import aclosing

TERMINAL = {"turn.completed", "turn.failed", "turn.cancelled", "turn.interrupted"}


async def follow(session, turn, seconds=60):
    async with aclosing(session.events(cursor=turn.cursor, idle_timeout=seconds)) as events:
        async for event in events:
            if event.turn_id == turn.id and event.type in TERMINAL:
                return event.type
    return None
```

### Read Activity and view receipts

| Where | What to read |
|---|---|
| `event.activity` | Full receipt with immutable rows, outcome counts, and evidence. `groups` groups by operation and `argument_groups` by identical arguments. Both leave `rows` and serialization intact. |
| Row with persistent `handle_id` | The head gives the latest outcome. Expand `children` for states and evidence per call. The ID is scoped to the plugin and Python form. [Link receipts](plugin-api.md#link-receipts-for-one-operation) |
| `event.view` | Decoded form, live view, patch, or close event. `types.read_event` reads a saved event offline and returns a `types.Event`. On close, `event.view.result` gives the receipt and `result.to_wire()` gives JSON data. |

```python
# view_receipt.py
from blockether.vis.types import read_event

event = read_event(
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

[Forms and user input](human-input.md) · [Live views](live-views.md).

## Track Tasks

The list has the shells of the session: each command that the agent, a plugin or an SDK client runs. A finished shell stays in the list until its agent has read the end. After that, read it by ID. An unknown ID raises `errors.GatewayError` with 404.

```python
for row in client.routes.get_session_tasks(session_id)["tasks"]:
    print(row["id"], row["name"], row["state"])

# Use the ID of the Task that you want to stop.
row = client.routes.get_session_task(session_id, task_id)["task"]
if row["state"] == "running":
    result = client.routes.post_session_task_cancel(session_id, task_id)
    print(result["requested"])
```

| Field | Value |
|---|---|
| `tasks`, `task` | List and single read, respectively |
| `id`, `name`, `view_ids` | Task ID, name, live view IDs |
| `kind` | `shell` in the list. An event can also have `subagent`. |
| `state` | `running`, `done`, `failed`, or `cancelled` |
| `label` | Optional one-line Bash command or full tool name |
| `requested` | True if the gateway accepted a stop with reason `person`. The Task may still run. |

### Follow Task events

On the [attachment stream](#attach-to-live-sessions), replace the list with `tasks` at `tasks_seq` from `session.detail`. Ignore older events and apply later `task` rows in `seq` order.

| Event | Update to a running list |
|---|---|
| `task.started` | Add the row |
| `task.updated` | Replace the row |
| `task.ended` | Remove the row. Ignore an ID that you do not have. |

A shell sends `task.started` when it has run for 3 seconds. A shell that ends sooner sends no event, unless a list named it. The list names each running shell at once.

When a person, the turn or the end of the session stops a Task, `task.updated` gives the `cancel_reason` while the state is still `running`. A stop by the agent has no reason. Read the final state from `task.ended`.

To poll, use `GET /v1/sessions/:sid/events-since?tasks=true&cursor=-1` for `tasks` and `tasks_seq`. Use the response `cursor` for Task ends. Omit `tasks=true` to read all stored event types with a nonnegative cursor.

## Follow the steps of a turn

A turn is a list of steps. A step has the model's text and its tool calls, the blocks. Live events, attach and reads use the same shape, `types.Step`. `TurnTranscript` holds the steps of one turn and tells you what to read:

```python
from blockether.vis.transcript import TurnTranscript

held = TurnTranscript(turn.id)
for event in session.events(cursor=turn.cursor):
    if stale := held.apply(event):
        positions = ",".join(map(str, stale))
        held.read(client.routes.get_session_turn_steps(
            session.id, turn.id, query={"positions": positions}))
    if event.turn_id == turn.id and event.type.startswith("turn."):
        if event.type != "turn.progress" and event.type != "turn.started":
            break
print(held.steps)
```

A step ID is `<turn id>:<position>` and a block ID is `<step id>:<index>`. The `status` is `running`, `done`, `failed`, `cancelled` or `interrupted`. Only `running` is open. `interrupted` means that the gateway stopped before the work ended. The gateway sets the status. Do not infer it. `revision` rises with each change of the step.

A `cancelled` or `interrupted` block with neither `started_at` nor `duration_ms` never ran. Show it as not run, without a timer. `turn.cancelled` means that a person stopped the turn, or a leader stopped its subagent. `turn.interrupted` means that the gateway stopped before the turn ended.

| Event | Content | Client |
|---|---|---|
| `step.updated` | The whole step, and `previous`: the revision of the step before it | Replace the held step when the new revision is higher |
| `block.updated` | One whole block | Apply when `base_revision` is the held revision |
| `step.text` | Text of `thinking` or `assistant_prose` from `offset`, in UTF-16 units, to its end | Apply when `base_revision` is the held revision |
| `turn.completed`, `turn.failed`, `turn.cancelled`, `turn.interrupted` | `steps`: the revision of every step | Read each step that differs |

Skip a `block.updated` or `step.text` whose `revision` is not higher than the held one. In every other case of a different revision or status, read the step. In a live `block.updated`, `block.activity.rows` can have only the changed rows. Then `row_ids` lists every row ID in order. Take the other rows from the held block. `turn.progress` says what the turn does now, such as a provider retry. It never changes a step.

`GET /v1/sessions/:sid/turns/:tid/steps` returns the steps of a live or stored turn. `positions`, such as `1,2`, selects steps. `revisions` always lists every step. An unknown turn returns 404. A read replaces the held step unless a newer event arrived first.

## Attach to live sessions

Companion uses one SSE stream per client. Open `GET /v1/attach` and wait for `stream.ready` with `stream_id`, `epoch`, `server_time_ms`, and `max_sessions`. A stream allows 32 sessions and requires gateway protocol 26. Incompatible clients get `426`.

| Query field | Value |
|---|---|
| `fleet` | Set to `true` to receive machine-wide updates such as session status. The default is `false`. |
| `app_patches` | Set to `elided` to omit the payload of a large app patch. |
| `app_opens` | Set to `summary` to receive only the summary of a large app. |

### Change the sessions on the stream

Authenticate `POST /v1/attach/:stream_id`. Keep `stream_id` secret and use it while the stream stays open. Use the same client ID if the opener used one.

| Field | Value |
|---|---|
| `detach` | Session IDs to remove. The gateway applies these first. |
| `attach` | Objects with `session_id` and a positive `attach_id`. Put the open session first. |
| `after`, `epoch` | Optional pair in each `attach` object. Send them only if you have a complete snapshot and have applied live events through `after`. |

Use an `attach_id` above every ID used on the stream. Reusing the current ID for that session does nothing. Omit unused lists. Send at most 64 KiB, with each session in at most one entry across the lists. The gateway validates before applying changes.

| Status | Result |
|---|---|
| `200` | `attached` lists session and attach ID pairs. `detached` and `missing` list session IDs. |
| `400` | The request is invalid. |
| `404` | The stream is closed or unknown. Open a new stream. |
| `409` | The request exceeds `max_sessions` from `stream.ready`. |

### Apply the snapshot and live events

Apply `session.attached` at `seq` before later events. `turn` is `null` when no turn runs. Otherwise it has `start`, the start of the turn, `steps`, the revision of every step, and `open_step`. Apply it without sounds, notifications, or navigation. Drop held steps that are not in `steps`, even when the held revision is higher, and [read each step](#follow-the-steps-of-a-turn) that differs. Read `open_step` too when it is absent and a step runs. With `is_start_truncated: true` the gateway cut text from `start`: keep the full request that you hold, or read the turn. If you held a running turn and `turn` is `null` or another turn, read your own turn once. `TurnTranscript.attach` returns `None` then.

| Signal | Action |
|---|---|
| `reset:false` | Matching `epoch`, `after` in range, readable missed events within 512 events and 2 MiB, and an encoded snapshot within 1 MiB. Apply ordered `missed` events as live events before `turn`. `missed` skips the step, block, text and progress events of turns. `turn` covers them. |
| `reset:true` | No `missed`. Clear live state and apply the snapshot. Read session metadata, queue, transcript tail, views and forms with `GET /v1/sessions/:sid?include=queued,transcript,live_views,input_views`. Read the open app separately. Merge by revision. |
| `event.elided` with `frame_size` | Fetch the affected record. With `turn_id` and `step_id`, read that step. |
| `session.detail` | Goal, Tasks, and team. It arrives separately, possibly after live events. Preserve newer updates with `tasks_seq` and team clocks. |

The session read also accepts `model`, `slashes` and `keybindings`. The model section is `model_settings` in the reply. The gateway returns 404 if the session does not exist. A reply with included sections gives `attach.epoch` and `attach.cursor`. The read captures the cursor before fetching sections. A creation reply starts replay at cursor `0`. Replay after that cursor only in the same epoch. Events after the cursor can overlap the sections you just read.

Drop live frames for detached sessions or sessions awaiting a snapshot, except `session.deleted`. Accept `session.attached` and `session.detail` only for the current `attach_id`. After the snapshot, skip live session events at or below your last `seq`. Fleet and attachment frames skip that check.

On disconnect, open a new stream. Attach the sessions you still need, open session first. Keep `after` and `epoch` in memory and send them for sessions with complete state.

| Client | Attached sessions |
|---|---|
| Companion | Open session and up to seven recent ones. Recent sessions detach after five minutes idle. |
| Terminal | Current tab and recent open tabs, up to `max_sessions`. |
| Both | Fleet events cover other sessions. |

## Answer a form

Leave credentials and permissions to a person. For other forms, use the field `name` as the key. [Value types](human-input.md#the-answer).

```python
from blockether.vis import View, hitl

for request in hitl.pending(session=session):
    print(request.id, request.title)
    if request.title == "Select environment":
        request.reply({"env": "staging"})
```

`hitl.pending` returns `InputRequest` handles. Use `InputRequest.reply` to submit one form or `InputRequest.cancel` to close it without answering.

## Queue and cancel messages

Messages wait in send order across gateway restarts.

```python
for queued in session.turns(status="queued"):
    print(queued["turn_id"], queued["request"])
```

Omit `status="queued"` for all turns and full content. Editing or removing a message after it leaves the queue returns 409.

| Action | Call |
|---|---|
| Edit the request | `client.routes.patch_session_turn(session_id, turn_id, body={"request": "New text"})` |
| Remove a queued message | `client.routes.delete_session_turn(session_id, turn_id)` |
| Cancel a turn | `turn.cancel()` or `client.routes.post_session_turn_cancel(session_id, turn_id)` |
| Cancel the running turn without its ID | `session.cancel()`, or `session.cancel(idempotency_key=key)` with the key of the message that started it. The second one stops no other turn. |
| Resume after failure and start the next message | `client.routes.post_session_resume_queue(session_id)` |
| Start the oldest message while idle | `client.routes.post_session_drain_queue(session_id)` |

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

`Session.list()` sends its first argument as `q` and `cursor` as `after`. Pass other filters as keywords. `client.routes.get_sessions_search(query=...)` sends the same request.

| Parameter | Effect |
|---|---|
| `q` | Words matching title or conversation. Empty lists recent sessions. |
| `project_id` | Restricts the results to one saved project |
| `root` | Restricts the results to one project directory. An empty `root` selects sessions without a project |
| `space_ids` | Selects any Private Space in a comma-separated list of space IDs. An empty value selects no spaces |
| `archived` | `exclude` lists active sessions, `include` lists all sessions, and `only` lists archived sessions. The default is `exclude` |
| `limit` | The page size, from 1 to 1000. The default is 50 |
| `after` | The `next_cursor` value of the previous page |

Most recently active sessions come first. `match` adds locations and excerpts to normal list fields. Omit `project_id`, `root`, and `space_ids` for all projects and Private Spaces. Filters apply before counting and setting page boundaries and cursors. `total` spans all pages and `has_more` is false on the last.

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

Call `recent_session_ids()` inside the client context. Pass a saved `Session` to `print_events()`. With `AsyncClient`, call `await aio.Session.list(limit=20, include_empty=True)`.

Pages follow the global `session_order` setting, and each page names it in `order`. `recent` (the default) puts starred sessions first, then drafts and running sessions, then the newest activity. `created` sorts by creation time and `name` by title without case, untitled last; both keep starred sessions first and do not move a row when its session gets a message. `total`, `next_cursor`, and `has_more` use the same filters.

| Parameter | Effect |
|---|---|
| `limit` | The page size. Without `limit` and without a scope, the page has 20 sessions |
| `after` | The `next_cursor` value of the previous page |
| `root` | Restricts the list to one project directory |
| `project_id` | Restricts the list to one saved project |
| `include_empty` | `true` also lists the sessions with no title, no turns, and no running turn. The default is `false`. Another value gets 400 with the type `invalid-request` |

### Read the history of a session

```python
history = Session.get(session_id).history()
print(history)                      # a short index of turns
last = history.turns[-1]
answer = last.answer.read()         # the whole text
for match in Session.get(session_id).history(search="release notes"):
    print(match.turn, match.text)
```

`history()` returns the same index as [`read_session`](python-sandbox.md) in the sandbox:
turns, iterations, and blocks. `request`, `answer`, `code`, `stdout`, `error`, and shell
`output` are text handles with `chars` and `preview`. `read()` returns the whole text. With the
async client, `await text.read()`.

| Parameter | Effect |
|---|---|
| `turn` | One turn. Positions start at 1 |
| `from_turn`, `to_turn` | A range of turns |
| `search` | Words to find. The answer is a list of matches with `turn`, `iteration`, `block`, `part`, `line`, `text`, and a `source` handle |

Other parameters return 400 `invalid-request`. A block lists the `shells` it started, with
`state`, `exit`, and `output`. An iteration lists its routing failures in `routing`. Logs are in
[`~/.vis/logs`](logging.md#find-the-right-file).

## Fork a session

```python
points = client.routes.get_session_forks(session.id)["turns"]
fork = session.fork(through_turn_id=points[0]["turn_id"])
print(fork.id)
```

`client.routes.get_session_forks()` lists `turn_id` and `request` oldest first. `fork()` returns a new handle. The copy keeps turns through `through_turn_id`, or all turns if you omit it. 409 means the session has no turns or the turn belongs to another session. [What a fork keeps](sessions.md#what-a-fork-keeps).

## Organize sessions into Private Spaces

In the SDK and HTTP API, a [Private Space](sessions.md#organize-sessions-into-private-spaces)
is local. Use `Space`, `space_ids`, and the `/v1/spaces` routes. Its ID is not a shared
space ID. A space does not belong to a project. A session can be in
several spaces.

```python
from blockether.vis import Session, Space

space = Space.ensure("Release apps")
session.add_space(space)
new_session = Session.create(spaces=[space])
```

| Call | Behavior |
|---|---|
| `Space.ensure` | Find the first space with this name or create one. |
| `Space.create` | Always create. Two spaces can have the same name. |
| `Space.get`, `Space.list` | Read by ID or list most recently active first. New spaces count as active. `archived` accepts `exclude`, `include`, or `only`. |
| `Space.update` | Change name, color, or archive state. |
| `Space.delete` | Keep sessions unless `delete_sessions=True`. Sessions in another space are always kept. |
| `Space.council` | Read the Private Space’s Council. |
| `Session.spaces()` | Read the Private Spaces of the session. Use `Session.read().space_ids` to read just their IDs. |
| `Session.add_space` | Add the session to a space. Its project and other spaces do not change. |
| `Session.remove_space` | Take the session out of a space. |

## Rename, star, archive, or delete a session

Send one field per request. Wait for the turn to end before archiving.

```python
session.update(title="Release notes for 3.2")
session.update(is_favorite=True)
session.update(archived=True)
```

`session.delete()` is permanent.

## Archive many sessions

| Option | Effect |
|---|---|
| `root`, `project_id`, or `ids` | Select sessions. Blank `root` selects sessions outside projects. Busy sessions are skipped and listed in `working`. |
| `loose` true | Skip sessions in Private Spaces. |
| `dry_run` true | List candidates under `archived` without changes. Use the count to ask for confirmation. |

```python
scope = {"root": "/srv/projects/shop", "loose": True}
preview = client.routes.post_sessions_archive(body={**scope, "dry_run": True})
result = client.routes.post_sessions_archive(body=scope)
print(len(result["archived"]), "archived,", len(result["working"]), "still working")
```

## Export a session

```python
from pathlib import Path

Path("session.md").write_bytes(session.transcript(format="markdown").content)
```

`format` accepts `json` (default), `markdown`, or `html`. The response keeps gateway bytes and headers. [Check exports before sharing](sessions.md#export-a-session).

## Save and restore a session snapshot

A `.vissnap` backs up or moves a session, its managed children, and their Council messages. It contains the full conversation and can hold private data.

```python
from pathlib import Path

Path("release.vissnap").write_bytes(client.routes.get_session_snapshot(session.id).content)

data = Path("release.vissnap").read_bytes()
info = Session.snapshot_manifest(data)
print(info["root_session_id"], info["counts"])
restored = Session.restore(data, root=os.environ["VIS_PROJECT_ROOT"], key="release-1")
print(restored.id)
```

| Call | Result |
|---|---|
| `client.routes.get_session_snapshot(session.id)` | Snapshot file bytes in `.content`. |
| `Session.snapshot_manifest(data)` | Offline read of `vis_version`, `created_at`, `root_session_id`, `sessions`, `counts`, and `sizes`. Invalid bytes raise `ValueError`. |
| `Session.restore()` | New session tree and root handle. `root` sets the project folder and `space_id` sets the Private Space. Reusing a `key` returns the first restore. Without one, each call creates a tree. |

| On restore | Result |
|---|---|
| Session IDs | New IDs. `imported_from` records the source session, snapshot SHA-256, and key. |
| Permissions | Your current permissions apply. |
| Running turns | Restore as interrupted. Send a new message to continue. |
| Waiting Council questions | Restore as interrupted. |
| Data outside the snapshot | Prompt cache, session root files, provider credentials, and sessions and messages outside the tree. Restore those files separately. |

**Session snapshot limit** (`session_snapshot_limit`) caps exports and restores. Choose `256_mib`, `512_mib`, or `1_gib` (default).

Refusals raise `errors.GatewayError` with a status and code.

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

`View.list` returns current handles. `View.get` reads one by ID. `client.routes.get_session_views_live(session.id)` returns raw `views`.

| Filter or field | Meaning |
|---|---|
| [`placement`](live-views.md#choose-a-placement) | `inline`, `panel`, or `attachment`. Default includes all except archived apps. |
| `archived` true | Only archived [apps](live-views.md#apps). |
| Panel fields | `placement`, `key`, `extension`, and `is_stale`. After a gateway restart, `is_stale` stays true until the plugin reloads. Use `connect` on a stale app if `is_reconnectable` is true. |

### Change an input or press a button

```python
view = View.get(view_id, session=session)
view.action({"action": "change", "node_id": "env", "value": "staging"})
view.action({"action": "activate", "node_id": "refresh"})
```

`View.action` takes an action name or mapping. A closed or disconnected app can return 409.

| Action | Effect |
|---|---|
| `change` | Sets the `value` of one input |
| `activate` | Presses a button or a selectable card |
| `submit` | Presses a submit button. [Collect input in a view](live-views.md#collect-input-in-a-view) lists the `values` that it sends |
| `shortcut` | Presses a shortcut. An accepted press answers the `shortcut` id. A key without a shortcut answers `is_accepted` false and `reason` `unbound` |
| `connect` | Connects a stale app with `is_reconnectable` true again, as the clients do when a person opens the app. Vis calls the [`on_reload` hook](live-views.md#after-a-reload-of-your-plugin) of the app. A refusal returns 409 with `reason` `disconnected` |

### Run an app from a program

Open a [session app](live-views.md#run-an-app-from-your-own-program) to read events. The client binding identifies the owner. Only the owner can change the app.

```python
from blockether.vis import View, ui

app = View.attach(
    ui.app("Release checklist", ui.button("ship", label="Ship"), key="release"),
    session=session,
    on_event=print,
)
```

`View.attach` returns a `View`. Use `View.open` for nodes without an app declaration, `View.update` to replace them, and `View.close` to close. For a raw envelope, use `client.routes.post_session_view_launch(session.id, body=...)`.

### Run a global app from a program

A global app belongs to no session. Only a program can open one, and `key` is required. Users access it from the Companion header icon.

```python
from blockether.vis import View, ui

app = View.open("Build lights", ui.button("refresh", label="Refresh"), placement="global", key="lights", on_event=print)
```

Use `View.list(scope="global")` or read a raw record with `client.routes.get_live_view(view_id)`. Keep durable data in your own store. Reopen with the same key and data after restart.

### Read a log page

```python
page = client.routes.get_session_views_live_log(
    session_id, view_id, "build/log", query={"query": "error", "from": 0, "limit": 100}
)
for number, line in zip(page["line_numbers"], page["lines"]):
    print(number, line)
```

The `node` query parameter carries the node ID. The result has `lines`, `line_numbers`, `matched`, and `total`.

### Interrupt a view

```python
View.get(view_id, session=session).action({"action": "interrupt", "note": "Stop monitoring"})
```

`client.routes.post_session_view(session.id, view_id, body=...)` sends the action as raw JSON.

## Session operation names

| Method | Result |
|---|---|
| `Session.read`, `Session.update` | New handle with current or updated fields. |
| `Session.goal` | Start a goal. |
| `Session.cancel` | Stop the turn that runs now, whoever started it. With `idempotency_key=...`, stop only the turn of that message: while another turn runs, the call raises `GatewayError` with status 409. |
| `Session.control_goal`, `Session.goals` | [Pause or clear the goal, or list the goals](project-instructions-api.md#pause-resume-or-clear-a-goal). |
| `Session.turns`, `Session.history` | List turns or read the history index with text handles. |
| `Session.fork`, `Session.delete` | Copy through a saved turn or delete the session. |
| `Session.transcript` | `types.Response` with bytes in `content`. |
| `Session.export`, `Session.snapshot_manifest` | Bytes for `Session.restore` or an offline manifest. |
| `Session.turn` | Turn by ID. `types.final_answer(record)` gives final text or `None`. |
| `Session.send` | `types.Turn`. With `AsyncClient`, `await aio.Session.send(...)` gives `types.AsyncTurn`. |
| `Session.model`, `Session.select_model`, `Session.reset_model` | Read, pin, or clear the selected model. |

## View handles and records

Builders are lowercase. `View.node(id)` and `View.add(builder)` return capitalized `ui` handles. A handle belongs to one view. Calls after it closes raise `errors.ViewClosed`. [Node methods](live-views.md#nodes).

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
| Result of a builder | `ui.BuiltNode`. A helper that returns a node has this type: `def total(count: int) -> ui.BuiltNode:` |
| View options and events | `ui.ViewOptions`, `ui.ViewEvent`, `ui.LogTone` |
| Options of a form field | `ui.FieldOptions`, `ui.InputOptions`, `ui.TextOptions`, `ui.PlaintextOptions`, `ui.SliderOptions`, `ui.DatetimeOptions` |
| Board and canvas records | `ui.BoardIssueFields`, `ui.CanvasValue`, `ui.CanvasCardFields`, `ui.CanvasCardOptions`, `ui.CanvasItemFields`, `ui.CanvasItemOptions` |

## SDK records

Import these types from `blockether.vis.types` for annotations. [Gateway response fields](index.md#build-in-any-language).

| Purpose | Names |
|---|---|
| Managed work | `types.CouncilWatch`, `types.Subagent`, `types.SubagentRecord`, `types.SubagentTask` |
| Streams and their options | `types.JobEvent`, `types.StreamOptions`, `types.SessionStreamOptions`, `types.Signal` |
| Requests and sessions | `types.Query`, `types.SessionOptions`, `types.SessionModel`, `types.SlashResult` |
| Options of a call | `types.SessionSendOptions`, `types.SessionRunOptions`, `types.SessionGoalOptions`, `types.SessionUpdateFields`, `types.HitlAskOptions` |
| Parts of a turn request | `types.TurnRequestFile`, `types.TurnComment`, `types.TurnFeatures` |
| Host and gateway | `types.GatewayProxy`, `types.PythonRuntime`, `types.ActivityReceipt` |
| Speech and sound | `types.SpeechAudio`, `types.Transcript`, `types.SoundPreset`, `types.SoundSettings` |
| Structured answer errors | `types.OutputAttempt`, `types.OutputProblem` |
| View journal events | `types.ViewJournalEvent`, `types.InputViewRecord`, `types.LiveViewRecord`, `types.InputResult`, `types.LiveResult`, `types.LivePatch`, `types.ViewSnapshot` |
