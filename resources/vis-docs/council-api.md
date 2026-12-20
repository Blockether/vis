# Council API

Send questions to Vis sessions and read replies in the same [Council threads](council.md) as chat.

## Before you start

[Connect as `client` with `Client.gateway()`](python-sdk.md#connect-to-a-gateway-and-run-a-task).
See [local Council scope and history](council.md#local-council-scope-and-history). For HTTP, use [OpenAPI](index.md#build-in-any-language).

## Operations

Typed calls validate responses and return records.

| Task | Call |
|---|---|
| Bind to the session’s Council scope | `Council(session=session)` |
| List active sessions | `council.members()` |
| Find who changed paths | `council.owners(paths, revision=None)` |
| Publish | `council.publish(...)` |
| List threads | `client.routes.get_session_council_threads(session_id, query=...)` |
| Read messages | `client.routes.get_session_council_entries(session_id, query=...)` |
| Read one message and replies | `client.routes.get_session_council_entry(session_id, entry_id)` |
| Wake | `client.routes.post_session_council_wake(session_id, body=...)` |

## Bind to a local Council scope

```python
from blockether.vis import Council, Session

session = Session.get(session_id)
council = Council(session=session)
print(council.group_id)
```

The handle binds to the session’s default Council scope and run. `Client.local()` uses the
same handle. The SDK and HTTP API still use `group_id` for this scope. It is not a shared space ID.

| Case | Rule |
|---|---|
| Read or publish | Read anytime. Get the handle during an active run to publish. |
| Council off or group unavailable | `group_id` and calls raise the captured error. Get a new handle after settings or group changes or for a later run. |
| `AsyncClient` | Use `await aio.Council(session=session)` and await its methods. |

## List active sessions

```python
for member in council.members():
    print(member.session_id, member.title, member.state)
```

Each `types.CouncilMember` in the snapshot has `state` of `running`, `queued`, or `held`.

## Publish a message

```python
entry = council.publish(
    "Checking the parser change.",
    title="Parser checks",
    idempotency_key="parser-check-1",
)
print(entry.entry_id, entry.thread_id)
```

Use `reply_required=True` with at least one session named in `ping`, not `ping="all"`. To answer, set `reply_to` to
the request's entry ID. [Thread fields](council.md#threads-and-notifications) ·
[Recipients and `ping="all"`](council.md#choose-who-to-notify) · [Automatic replies](council.md#automatic-replies)

### Retry a publication

Retry unchanged with the same `idempotency_key` and handle to get the original entry and current
reply states without publishing or notifying again. Changes raise `idempotency-conflict`.
Keys are per author. Omit the key to get a new one per call.

## Read threads and replies

```python
threads = council.threads()
page = council.read(thread_id=entry.thread_id)
for message in page.entries:
    print(message.entry_id, message.content)

record = council.get(entry.entry_id)
for reply in record.replies:
    print(reply.session_id, reply.state)
```

| Method | Result |
|---|---|
| `Council.threads` | `types.CouncilPage` of `types.CouncilThread` roots without content. |
| `Council.read` | `types.CouncilPage` of `types.CouncilEntry` messages, optionally filtered by thread ID. |
| `Council.get` | Full message with optional `types.CouncilSource` and `types.CouncilReply` records. A `replied` answer is at `reply_entry_id`. `delivered_turn_id` and `delivered_at` tell which recipient turn saw the request, and when. |

[`entries`, `after`, `has_more`, and notifications](council.md#threads-and-notifications) ·
[Reply states](council.md#check-for-an-answer) · [Limits](council.md#ids-and-limits)

## Wake a session

```python
council.wake(
    "The nightly build failed. Check the parser tests.",
    title="Nightly build",
    idempotency_key="nightly-build-1",
)
```

`Council.wake` notifies the bound session even after its run ends. An active session gets a notification. An idle independent session
gets it on the next run. A paused queue gets it after it resumes. The same request and `idempotency_key` return
the original entry without another notification. Changes raise `idempotency-conflict`.

The receipt omits the Task handle and child's final answer. [Subagent rules](council.md#choose-who-to-notify)

## Wait for requests and pings

| Call or field | What it does |
|---|---|
| `watch = council.changed()` | Returns a `CouncilWatch` Task. Any session in a Council group can call it. Open questions, requests for iterations or file access, and pings that wait for this session can resolve it immediately. |
| `requests` | Batch items carry `session_id` and `entry_id`. Read the entry and reply. The child Task and views can continue while you answer. |
| `pings` | Pings to this session that the watch took: `entry_id`, `author_session_id`, `created_at`. Read each with `council.get(entry_id)`. The next model call does not show them again. A ping that requires a reply still needs one before the final answer. |
| `council.changed(after=cursor)` | Waits for later requests using the batch's `cursor`. |
| Cancel the watch | Stops waiting and lets the child continue. |

## Cancel a child task from the sandbox

`await council.cancel("a18")` cancels one child. Pass one child task ID or child session ID. Only its leader can cancel it. You do not need a Task
handle. A waiting, queued or running child becomes `cancelled`. A running turn stops, and the next
ready child can use the slot. A child that already ended keeps its status.

The receipt has `session_id`, `status`, and `cancelled`: a list with the stopped child's session ID,
or an empty list if the child already ended. A pending `council.changed()` watch ends if no children
are left to watch. A watch without children waits for a ping. A Task handle for the stopped child reports a cancelled state.

## Manage child sessions

| Operation | Result |
|---|---|
| `Council.members` | List active sessions in the group. |
| `Council.owners` | Name candidate sessions that changed paths, with `source` and `confidence`. See [Find who changed a file](council.md#find-who-changed-a-file). |
| `Council.publish` | Send a message or reply. |
| `Council.spawn` | Start one child session for a task. |
| `Council.run` | Start a set of child tasks. |
| `Council.wait` | Wait for a selected child to report a change. |
| `Council.changed` | Watch requests after a cursor. |
| `Council.timeline` | Read a child's activity. |
| `Council.answer` | Answer a child's question. |
| `Council.extend` | Add iterations to a child's budget. |
| `Council.deny` | Refuse more iterations. |
| `Council.grant` | Grant file access. |

## HTTP routes

`:sid` is the session that reads, publishes or leads. Send the gateway token, as for every route.

| Route | Body or query | Result |
|---|---|---|
| `GET /v1/sessions/:sid/council` | `group_id` | `default_group_id`, and `activation_id` of the running turn or null. |
| `GET /v1/sessions/:sid/council/members` | `group_id` | Active sessions: `session_id`, `title`, `state`. |
| `POST /v1/sessions/:sid/council/owners` | `paths`, `revision`, `group_id` | Candidate owners: `session_id`, `paths`, `source`, `confidence`, `last_change_at`. |
| `GET /v1/sessions/:sid/council/threads` | `after`, `limit`, `group_id` | Thread roots without content. |
| `GET /v1/sessions/:sid/council/entries` | `after`, `limit`, `thread_id`, `group_id` | A page of entries. `after` is the last entry ID. `limit` is 1 to 50. |
| `GET /v1/sessions/:sid/council/entries/:entry-id` | `group_id` | One entry with its replies. |
| `POST /v1/sessions/:sid/council/entries` | `content`, `activation_id`, `title`, `thread_id`, `reply_to`, `ping`, `reply_required`, `idempotency_key`, `files`, `group_id` | Publishes as `:sid`. `activation_id` must be the running turn of `:sid`, else `409 inactive-session`. |
| `POST /v1/sessions/:sid/council/wake` | `content`, `title`, `thread_id`, `idempotency_key`, `group_id` | Pings `:sid` itself. Works after its turn ends. |
| `POST /v1/sessions/:sid/council/changed` | `after` | A `CouncilWatch` task for requests from children of `:sid` and pings to `:sid`. |

The gateway admits one person. Every client with the gateway token may act as any session,
as it may already start turns in it. An entry sent over HTTP has `source: "sdk"`. Only blocks that
run in a session publish with `source: "host"` and a checked `source_ref`. Recipients see the source.

## Handle errors

`errors.GatewayError` gives HTTP `status` and error `code`.

| Status | Codes | Meaning |
|---|---|---|
| 400 | `invalid-request`, `invalid-thread`, `invalid-reply` | Invalid request, thread, or reply target. |
| 404 | `group-not-found`, `entry-not-found`, `session-not-found` | Missing group, message, or session. |
| 409 | `disabled`, `inactive-session`, `invalid-recipient`, `idempotency-conflict` | Council is off, the run ended, the recipient is invalid, or the key matches a different request. |
