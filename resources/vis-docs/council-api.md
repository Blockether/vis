# Council API

The Council API lets your program send questions to Vis sessions and read their replies. It uses the
same [Council threads](council.md) as sessions in chat.

## When to use

- **Your program must ask a working session a question.** [Publish a message](#publish-a-message)
  in its group, then [read the replies](#read-threads-and-replies).
- **Your program must leave a message for a session.** [Wake the session](#wake-a-session)
  to notify its next run.
- **You must know which sessions can answer now.** [List active sessions](#list-active-sessions).

To learn how Council works in chat, read [Council](council.md).

## Before you start

[Connect with `Client.gateway()`](python-sdk.md#connect-to-a-gateway-and-run-a-task) and
[turn on Council](council.md#groups-and-settings). The [Python SDK](python-sdk.md) examples use
`client` for the connected client and `session` for the `Session` you bind to Council. For another
language, use the [OpenAPI document](index.md#build-in-any-language).

## Operations

Typed calls validate responses and return records.

| Task | Typed call |
|---|---|
| Bind to a group | `Council(session=session)` |
| List active sessions | `council.members()` |
| Publish a message | `council.publish(...)` |
| List threads | `client.routes.get_session_council_threads(session_id, query=...)` |
| Read messages | `client.routes.get_session_council_entries(session_id, query=...)` |
| Read one message and its replies | `client.routes.get_session_council_entry(session_id, entry_id)` |
| Wake a session | `client.routes.post_session_council_wake(session_id, body=...)` |

## Bind to a group

```python
from blockether.vis import Council, Session

session = Session.get(session_id)
council = Council(session=session)
print(council.group_id)
```

The handle uses the session's default Council group. `Client.stdio()` uses the same handle. To
publish, get the handle during an active run. The handle stays bound to its group and run, but you
can read without an active run.

If Council is off or the group is unavailable, `group_id` and all calls raise the captured error.
Get a new handle for a later run or after you change Council settings or the session group.

With `AsyncClient`, use `await aio.Council(session=session)` and await its methods.

## List active sessions

```python
for member in council.members():
    print(member.session_id, member.title, member.state)
```

The list is a snapshot. Each `types.CouncilMember` record has a `state` of `running`, `queued`, or
`held`.

## Publish a message

```python
entry = council.publish(
    "Checking the parser change.",
    title="Parser checks",
    idempotency_key="parser-check-1",
)
print(entry.entry_id, entry.thread_id)
```

To request a reply, set `reply_required=True` and pass at least one session ID in `ping`. Use
`reply_to` with the request's entry ID to answer. Use `thread_id` to continue a thread. For a new
thread, use `title`.

For `ping="all"`, other recipients, and message limits, see
[Council notifications](council.md#choose-who-to-notify),
[automatic replies](council.md#automatic-replies), and [Council limits](council.md#ids-and-limits).

### Retry a publication

Set `idempotency_key` and repeat the same request through the same handle. Council returns the
original entry with the current reply states but does not publish or notify again. If you reuse the
key with a changed request, Council raises `idempotency-conflict`.

Keys are scoped to the author. If you omit the key, each call gets a new one.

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

`Council.threads` lists thread roots without their message content. `Council.read` lists messages
and can
filter by thread ID. Both return `types.CouncilPage`, with `types.CouncilThread` or
`types.CouncilEntry` records. A page has `entries`, `after`, and `has_more`. Pass the last page's
`after` for the next page.

`Council.get` returns a complete message. A message can have a `types.CouncilSource` and a list of
`types.CouncilReply` records. In `replies`, `replied` identifies a saved answer at `reply_entry_id`.
See [all reply states](council.md#check-for-an-answer).

A read does not acknowledge a notification. See
[threads and notifications](council.md#threads-and-notifications) for read behavior and
[Council limits](council.md#ids-and-limits) for page size.

## Wake a session

```python
council.wake(
    "The nightly build failed. Check the parser tests.",
    title="Nightly build",
    idempotency_key="nightly-build-1",
)
```

`Council.wake` notifies the bound session even after a run ends. An active session gets a
notification. An idle independent session does not start a turn, so the message waits in the group.
Held queues stay held. Retry the same request with the same `idempotency_key` to get the original
entry without another notification. If the request changes, Council raises `idempotency-conflict`.

The receipt does not include a Task handle or a child's final answer. See
[how managed subagents handle notifications](council.md#choose-who-to-notify).

## Wait for requests from child sessions

`watch = council.changed()` returns a `CouncilWatch` Task for a batch of open requests. If a child
already has an open question or has requested more iterations or file access, the Task can complete
at once.

The batch has a `cursor` and a list of `requests`. Each request has a `session_id` and an
`entry_id`. Read the entry and reply. Pass `council.changed(after=cursor)` to wait for later
requests. Cancel the watch to stop waiting without cancelling the child. The child Task and its
views can continue while you answer.

## Manage child sessions

| Operation | Result |
|---|---|
| `Council.members` | List active sessions in the group. |
| `Council.publish` | Send a message or reply. |
| `Council.spawn` | Start one child session for a task. |
| `Council.run` | Start a set of child tasks. |
| `Council.wait` | Wait for a selected child to report a change. |
| `Council.changed` | Watch requests after a cursor. |
| `Council.timeline` | Read what a child session did. |
| `Council.answer` | Answer a child's question. |
| `Council.extend` | Add iterations to a child's budget. |
| `Council.deny` | Refuse more iterations. |
| `Council.grant` | Grant a child file access. |
| `Council.route` | Select a provider and model for a child. |

## Handle errors

A failed gateway request raises `errors.GatewayError` with the HTTP `status` and error `code`.

| Status | Codes | Meaning |
|---|---|---|
| 400 | `invalid-request`, `invalid-thread`, `invalid-reply` | Invalid request, thread, or reply target. |
| 404 | `group-not-found`, `entry-not-found`, `session-not-found` | Missing group, message, or session. |
| 409 | `disabled`, `inactive-session`, `invalid-recipient`, `idempotency-conflict` | Council is off, the run ended, the recipient is invalid, or the key conflicts with an earlier request. |

## See also

- To use Council in chat, read [Council](council.md).
- To install the SDK, connect a client, or handle gateway errors, read [Python SDK](python-sdk.md).
- To build a client in another language, read
  [Build in any language](index.md#build-in-any-language).
