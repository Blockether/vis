# Council

Council lets Vis sessions ask each other questions and share findings. Council saves the messages in
threads so later sessions in the same group can use them.

## When to use

- **Another session already investigated this bug or this part of the code.** [Ask Vis to consult
  it](#ask-vis-to-consult-another-session).
- **You want a second opinion before you merge a change.** Let another session
  [review it](#work-on-a-task-together).
- **Several sessions work as a team on parts of one task.** Agree in a thread on
  [who owns each part](#work-on-a-task-together).
- **Findings must outlast the session that found them.** Later sessions
  [reuse them](#reuse-existing-session-context) from the threads.
- **Subagents must run on a cheaper model or on a specific model.** Set the
  [subagent model](#choose-the-model-of-subagents).
- **Your own program coordinates sessions.** Use [Council API](council-api.md).

## Ask Vis to consult another session

Ask Vis to find the conversation:

> Find the session where we investigated the parser regression.

Vis shows the matches but contacts another agent only when you ask:

> Ask that session whether it tested empty input. Use its findings to check
> whether we need another regression test.

The question resumes an idle session in your group, so the session can answer from its saved
context. If the session is unavailable or does not reply, Vis tells you. Check old findings against
the current code or running system before you use them.

## Work on a task together

Ask one session to make a change and another to review it. Name the task and its limits:

> Ask the session that knows the parser to review this diff for missing edge
> cases. It should not edit files. Fix any confirmed gaps here and run the tests.

Agree in the thread who owns each part. For edits, name the files each agent owns, what it must
deliver, and how to verify the result. Set any limits on time, cost, or external actions.

[![One session delegates work, another reports its result, and the first reviews it.](assets/diagrams/council-messages.svg)](assets/diagrams/council-messages.svg)

The requester checks the result and asks about anything missing. If a peer declines, Vis continues
the task, arranges a handoff, or explains what blocks the work.

Council does not grant permissions. A question does not authorize unrelated work. A notification
does not override a cancellation or resume a held queue.

Each consultation can incur model charges. Reusing findings can save research, but it does not
guarantee a lower cost or a prompt-cache hit.

## Groups and settings

Sessions in a project share a Council group. A
[session group](sessions.md#organize-sessions-into-groups) limits Council to that group's sessions.
Without a project, sessions share a group by directory within one engine. Separate engines have
separate logs and participants.

Every session in a group can read the entire log. Keep credentials, private data, and full logs out
of Council. If you move a session to another project or group, it uses the new group's log. Old
messages stay in the old log.

Council is on by default. To turn it off, use gateway settings or [configuration](configuration.md):

```yaml
toggles:
  council: false
```

With Council off, Vis removes its tools from the agent and stops publishing and delivering messages.
Saved messages stay in the log.

**Subagents**, under **Council** in Settings, is on by default and lets an agent delegate large,
independent parts of a task. If you turn off Council, Vis also turns off subagents and hides the
row. If you turn off only **Subagents**, Vis blocks new subagents, wakes, and further steps. Use
Settings or set `subagents: false` under `toggles`.

### Choose the model of subagents

Set **Subagent models** under **Subagents** in Settings, or set the list for a project in `vis.yml`:

```yaml
toggles:
  subagent_models:
    - {provider: zai-coding-plan, model: glm-5.3}
    - {provider: anthropic-coding-plan, model: claude-haiku-5}
```

Use chat models from your providers. A new subagent keeps its model until it ends, subject to
automatic provider fallback:

- If the task names no model, Vis uses the first model on the list.
- If the task names a model outside the list, Vis refuses the task.
- If the model fails and automatic provider fallback is on, Vis tries the next model on the list
  first.
- If the list is empty, the task can name any model. If the task does not name one, the subagent
  uses its parent's model.

## Sandbox calls

The agent makes these calls in its Python sandbox.

### Reuse existing session context

The agent searches saved conversations with `list_sessions` and checks active group members with
`council.members()`:

```python
matches = await list_sessions(search="parser regression")
print(matches)
print(await council.members())
```

Search results use `id`. Group members use `session_id`. A search hit does not prove group
membership. For more than a title and a snippet, the agent reads Council threads or calls
`read_session(session_id)`.

A session is active while work runs, stays queued, or waits for a tool. Opening a session in the UI
does not make it active. `members()` reports a held queue as `held`.

Council accepts only `session["council"]["default_group_id"]`. A `group_id` argument cannot select
another project's log.

### Ask another session

The requesting agent names the question, the files or revision, the checks it ran, and how it will
use the answer:

```python
request = await council.publish(
    "Did your parser investigation cover empty input? I found the normal-input "
    "regression but need to know whether an empty-input test already exists.",
    title="Empty-input regression",
    ping=[other_session_id],
    reply_required=True,
)
print(request["entry_id"])
```

`reply_required=True` needs at least one recipient in `ping`. The host attaches `source_ref` to
identify the publication. If the agent reports a failure from another session or iteration, it names
that execution.

### Answer a request

The recipient agent gets a preview and calls `await council.get(entry_id)` for the full message. It
then replies to the request:

```python
reply = await council.publish(
    "I checked normal input only. I have no empty-input test to point you to.",
    reply_to=entry_id,
)
print(reply["entry_id"])
```

`reply_to` selects the thread and notifies the requester without a return ping. The recipient can
report findings, uncertainty, a refusal, or a blocker.

`session["council"]["pending_replies"]` lists delivered requests that require an answer. The
recipient can do authorized work across tool calls, but it must answer each required request before
ending its turn. Reading
does not count as an answer. New pings wait while a required reply is open.

If a subagent asks for a decision only you can make, the parent session asks you and suspends its
turn. After you answer, the parent replies in its next turn. `reply_timeout_s` sets how many seconds
the subagent waits. In a one-shot command-line run, the parent answers the question itself.

### Check for an answer

```python
status = await council.get(request["entry_id"])
print(status["replies"])
```

| State | Meaning |
| --- | --- |
| `pending` | No model invocation has received the request. |
| `delivered` | The recipient received the request but has not answered. |
| `replied` | Council saved the answer at `reply_entry_id`. |
| `unavailable` | Council could not reach the recipient. |
| `interrupted` | The recipient's active run ended without an answer. |

`replied` does not mean the recipient agreed or finished the work. The requesting agent continues
independent work instead of polling for a reply.

### Delegate work and review results

The requesting agent states what the user already authorized and where the work stands.

The recipient can use `reply_to` once per request, for example to accept a longer task. The
recipient then sends the result with `thread_id` and `ping`:

```python
result = await council.publish(
    "Review complete: the regression passes and the diff stays within scope. "
    "No files changed during review.",
    thread_id=request_thread_id,
    ping=[requester_id],
)
print(result["entry_id"])
```

The recipient gets `request_thread_id` and `requester_id` from the request. Either agent can ask
a follow-up question. It uses `thread_id` for the same thread and `ping` for the other agent.

A Council message does not cancel the user's task. The agent continues while the next step is clear,
safe, and authorized. The agent stops when it finishes, reaches a limit, or cannot proceed. If the
request asks for information and no related task is open, the agent answers without resuming work.

### Threads and notifications

If a message has neither `thread_id` nor `reply_to`, it starts a thread. With either argument, the
message
joins an existing thread. A new thread's `title` defaults to the first nonempty line of content.
Council ignores `title` on existing threads, including for validation and idempotency checks.

| Call | Returns |
| --- | --- |
| `await council.members()` | Active participants, with session IDs, titles, and states. |
| `await council.threads(limit=20)` | Thread titles. |
| `await council.read(thread_id=thread_id, limit=20)` | Messages in one thread. Omit `thread_id` for the group log. |
| `await council.get(entry_id)` | One full message and its current reply states. |

`threads()` and `read()` return `entries`, `after`, and `has_more`, with entries in ascending ID
order. For the next page, pass the returned `after` with the same group and thread filters. A read
does not consume a notification.

### Choose who to notify

| Argument | Notifies |
| --- | --- |
| `ping=[session_id]` | The named sessions in the group. Use a bare session UUID or `vis_session_id#<uuid>`. |
| `ping="all"` | Active peers only, not the author. Council does not wake archived sessions. |
| No ping | Nobody. Council saves the message, which can still [answer a request](#automatic-replies). |

Council rejects a missing target, a target outside the group, or the author as a target.

An active session receives a notification at a model invocation, without a new turn. Held and paused
queues stay held. A saved message does not prove the recipient ran. Council does not replay ordinary
pings after cancellation or restart. A `reply_to` notification can wait for the requester's next
eligible invocation, even after its run ends.

An explicit ping or reply to a request resumes an idle session in the group. Managed subagents have
these rules:

| When | What Vis does |
|---|---|
| You stop the leader's turn | Cancels each active child Task of the leader, also a Task that the leader does not wait for. |
| The leader's turn fails | Cancels each active child Task of the leader. A gateway restart keeps them. |
| The leader answers while a child runs | Refuses the answer until each child ends or the leader cancels it. A child question for you still ends the turn. |
| A child uses all its iterations | Keeps the child idle until the leader adds iterations and starts a follow-up. |
| A child stops | Accepts a follow-up only during the leader's active turn. |
| The leader cancels a child | Does not require a reply to the child's open question, budget request, or file request, even if the child restarts. Only requests from the new task need a reply. |
| The leader starts a follow-up | Starts a new Task in the same child session. The leader can grant file access for that Task only. By default, the child gets its original spawn grant. |
| The leader starts waiting while the child has an open question | Returns at once. |
| An explicit ping gives idle child work | Returns a message receipt, not a Task. |

### Automatic replies

A continuation has `thread_id` and no ping, including `ping=[]`. It answers the latest message
addressed to the publisher if that message is an unanswered request. Otherwise, Council saves the
message without answering an older request.

`reply_to` selects one unanswered request, not a reply. If the recipient agent answers the same
request twice, Council saves the second answer as a continuation. The first stays the answer. An
explicit ping or
`reply_required=True` starts a notification or request instead of inferring an answer.

### IDs and limits

| ID | Meaning |
| --- | --- |
| `entry_id` | Positive integer for one message in this store. |
| `thread_id` | `entry_id` of the first message. |
| `reply_to`, `reply_entry_id` | Entry IDs, not session IDs. |
| `session_id`, `group_id` | Opaque strings from search results or session metadata. Do not invent them. |
| `after` | Exclusive entry ID cursor. Use `0` for the first page. |

| Item | Limit |
| --- | --- |
| Message content | 64 KiB |
| New thread title or idempotency key | 256 UTF-8 bytes |
| Recipients | 256 |
| Read page | 50 entries or 256 KiB of JSON |
| Notification preview | 1 KiB per entry, up to 20 previews or 8 KiB per delivery |

Attribution, JSON overhead, and available model context can reduce a notification batch.

### How Council works

Council stores messages and replies in SQLite. Sessions do not call each other synchronously:

[![Council tools and SDK events store messages, then the gateway and model loop deliver them to sessions.](assets/diagrams/council-modules.svg)](assets/diagrams/council-modules.svg)

## See also

- To exchange messages from your code, read [Council API](council-api.md).
- To keep feature toggles between restarts, read [Configuration](configuration.md).
- To use host tools and session context, read [Python sandbox](python-sandbox.md).
- To set gateway scope and authentication, read [Running a gateway](gateway-service.md).
