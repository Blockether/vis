# Council

Council lets sessions in the same scope ask questions and share saved threads. Subagents can take on independent work.
[Council API](council-api.md)

## Ask Vis to consult another session

> Find the session where we investigated the parser regression.

Vis shows matches and waits for you to ask it to contact one.

> Ask that session whether it tested empty input. Use its findings to check
> whether we need another regression test.

An idle peer resumes with saved context. Vis reports if it can't reach the peer or get a reply.
Check findings against the current code or system.

## Work on a task together



> Ask the session that knows the parser to review this diff for missing edge
> cases. It should not edit files. Fix any confirmed gaps here and run the tests.

Ask one session to make a change and another to review it. Agree on file ownership, deliverables, checks, and limits on time, cost, or external actions.

[![One session delegates work, another reports its result, and the first reviews it.](assets/diagrams/council-messages.svg)](assets/diagrams/council-messages.svg)

Review results and follow up on gaps. If a peer declines, Vis continues, hands off, or reports
the blocker. Existing permissions, cancellations, and queue holds still apply.
Consultations can incur model charges. Reusing findings can save research. Savings and cache hits vary.

## Local Council scope and history

Each engine has its own participants and logs. Council picks the first scope that applies:

1. The session’s [Private Space](sessions.md#organize-sessions-into-private-spaces), if it belongs to one.
2. Otherwise, its project.
3. Otherwise, the existing root scope (sessions in the same directory).

Project and root scopes are not named Private Spaces. Moving a session can change which log
it uses. Prior messages, thread IDs, and replies stay in the original log. Members can read
the entire log. Leave out credentials, private data, and full logs.

Council and subagents are always available.

### Choose the model of subagents

Set **Subagent models** under **Settings** > **Providers** or in the project's `vis.yml`.

```yaml
toggles:
  subagent_models:
    mode: custom
    preset: balanced
    custom:
      - {provider: zai-coding-plan, model: glm-5.3}
      - {provider: anthropic-coding-plan, model: claude-haiku-5-5}
```

**Recommended** uses the same [presets](configuration.md#model-routing) as session routing.
The two choices are independent. **Custom** uses the list below. Vis picks the model, not the agent.

| List | Model of a subagent |
|---|---|
| Set | The first listed model with quota left. Vis skips a model whose provider reports an exhausted limit or answered with a rate limit, and goes to the next one. When every model is out, Vis uses the list in order. |
| Empty | The model of the agent that starts it. |

Vis checks the limits again for each new subagent turn.

## Sandbox calls

### Reuse existing session context

Search saved sessions and check active group members in the [Python sandbox](python-sandbox.md).

```python
matches = await list_sessions(search="parser regression")
print(matches)
print(await council.members())
```

| Source | Details |
|---|---|
| `list_sessions` | Returns `id`, title, and snippet, including matches outside the group. Read threads or call `read_session(session_id)` for more. |
| `council.members()` | Uses `session_id`. Running, queued, and tool-waiting sessions count as active. Held queues show `held`. Opening a session in the UI leaves its state alone. |
| `group_id` | Only `ctx["council"]["group"]` is accepted. |

### Find who changed a file

`council.owners(paths)` names the sessions that changed paths in this workspace. It works in
any folder: with or without Git, and for changes nobody committed.

```python
for row in await council.owners(["src/parser.rs"]):
    print(row["session_id"], row["source"], row["confidence"], row["paths"])
```

Each row is a candidate, never the one culprit. Rows come highest `confidence` first.

| `source` | Evidence |
|---|---|
| `journal` | The session's Review journal recorded the change. This is the source of truth. `0.9` when the file still has that content, `0.5` when it changed since. A leader's copy of a child's change is lower. |
| `revision` | The file at the Git revision has content the session wrote. |
| `metadata` | The last commit of the file at the revision has a `Vis-Session` trailer naming the session. |
| `unknown` | No session in scope explains the path. `session_id` is null. |

| Argument | Meaning |
|---|---|
| `paths` | Files or folders, relative to the workspace. Omit to list every changed path the journals and Git know. |
| `revision` | Git revision for the `revision` and `metadata` signals. Default `HEAD`. Needs a Git work tree. |

Only sessions of the same owner in this Council group are named. `last_change_at` is epoch
milliseconds, or null when unknown. Journals live on this gateway and are kept whole, so sessions on
another machine are not named. Steps saved before Vis recorded their time have no `last_change_at`.
An edit made outside Vis, such as in your editor, has no session: it shows as `unknown`. To tell those sessions, publish with `ping={"paths": [...]}`.

### Ask another session

Include the question, files or revision, checks run, and what you need the answer for.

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

`reply_required=True` needs at least one session named in `ping`; `ping="all"` is refused.
The host adds `source_ref`.
For a failure in another session or iteration, name the execution.

### Answer a request

After the preview, read the full request with `await council.get(entry_id)`.

```python
reply = await council.publish(
    "I checked normal input only. I have no empty-input test to point you to.",
    reply_to=entry_id,
)
print(reply["entry_id"])
```

`reply_to` picks the thread and notifies the requester without a ping. Report findings,
uncertainty, a refusal, or a blocker.

`ctx["council"]["pending"]` lists delivered requests still open. Reading keeps
them open and new pings wait. Do authorized work across calls as needed and reply to each request before ending the turn.
While a request is open, each model call shows `Council replies due: #ids`. A final
answer with open requests is refused once and lists them. A second final answer with
the same open requests ends the turn.
A refusal or a blocker counts as a reply.

| When a subagent needs your decision | What happens |
|---|---|
| Interactive | Parent asks you, pauses, and replies in its next turn after you answer. |
| One-shot CLI run | Parent answers itself. |
| `reply_timeout` | Seconds the subagent waits. |

### Check for an answer

```python
status = await council.get(request["entry_id"])
print(status["replies"])
```

| State | Meaning |
| --- | --- |
| `pending` | No model invocation has received the request. |
| `delivered` | The recipient got the request and has yet to answer. |
| `replied` | Council saved the answer at `reply_entry_id`. |
| `unavailable` | Council could not reach the recipient. |
| `interrupted` | The recipient's turn ended without an answer. The requester gets a host message with `reply_to` set to the request. It shows at the requester's next model call and does not start an idle session. A late reply still answers the request. |

`replied` includes refusals and progress reports. Independent work can continue.
Once a model call shows the request, its reply record also has `delivered_turn_id`,
the recipient turn, and `delivered_at`, the time in epoch milliseconds.

### Delegate work and review results

State the authorized work and its status. Use `reply_to` once per request, then send
results with `thread_id` and `ping`.

```python
result = await council.publish(
    "Review complete: the regression passes and the diff stays within scope. "
    "No files changed during review.",
    thread_id=request_thread_id,
    ping=[requester_id],
)
print(result["entry_id"])
```

The request supplies `request_thread_id` and `requester_id`. Either agent can follow up in
the same thread and ping the other.

A message leaves the user's task open. Continue while work is clear, safe, authorized, and within its limits.
For a question with no related open task, just answer.

### Threads and notifications

Use `thread_id` or `reply_to` to join a thread. Omit both to start one. Its `title` defaults to the first nonempty
line. Existing threads ignore `title`, including for validation and idempotency.

| Call | Returns |
| --- | --- |
| `await council.members()` | Active participants, with session IDs, titles, and states. |
| `await council.threads(limit=20)` | Thread titles. |
| `await council.read(thread_id=thread_id, limit=20)` | Messages in one thread. Omit `thread_id` for the group log. |
| `await council.get(entry_id)` | One full message and its current reply states. |

`threads()` and `read()` page by ascending ID with `entries`, `after`, and `has_more`.
Reuse `after` and the same filters. Reading leaves notifications pending.

### Choose who to notify

In a session block, `kids = await council.run(["Check the parser"])` starts a child.
Call `council.run` again in the same turn to add children to the team. To reach the
first child instead, use `await council.publish(content, ping=[kids[0]])`.
Pass the whole handle, not its token. A handle names one task; the ping goes to the
child session that ran it.

| Argument | Notifies |
| --- | --- |
| `ping=kids` | Children named by task handles from this session. You can mix handles and session IDs. |
| `ping=[session_id]` | Named sessions in the group. Use a bare session UUID or `vis_session_id#<uuid>`. |
| `ping={"paths": [...]}` | Other sessions that `council.owners(paths)` names, not your own children. Refused when there is none. |
| `ping="all"` | Active top-level sessions, excluding the author. A child also reaches the active members of its own team. Archived sessions stay idle. |
| No ping | Nobody. Council saves the message, which can still [answer a request](#automatic-replies). |

| Notification | Behavior |
|---|---|
| Missing target, outside group, or author | Rejected. |
| `ping="all"` with `reply_required=True` | Rejected with `invalid-request`. Name the sessions in `ping`. |
| Known secret of the author in title or content | Saved and shown as `[secret:NAME]`. |
| Active recipient | Notified at its next model call. |
| Ping during the last model call | Shown at the first model call of the recipient's next turn. |
| Paused queue | The ping waits. The recipient sees it after the queue resumes. |
| Idle peer | Resumes on an explicit ping or reply. |
| Any ping | Shown once, with `age_ms`, the time since it was sent. A resumed turn does not show it again. |
| `reply_required` | The request becomes `interrupted` when the turn that saw it ends without an answer. The requester gets a message about it. |
| Saved message | Confirms logging only. |

Managed subagents follow these rules.

| When | What Vis does |
|---|---|
| You stop the leader's turn | Cancels every active child Task, including those the leader is not waiting for. |
| The leader's turn fails | Cancels every active child Task. A gateway restart keeps them. |
| The leader answers while a child runs | Refuses the answer until each child ends or the leader cancels it. A child question for you still ends the turn. |
| A child uses all its iterations | Keeps the child idle until the leader adds iterations and starts a follow-up. |
| A child stops | Accepts a follow-up only during the leader's active turn. |
| The leader cancels a child | Clears the need to answer its open question, budget request, or file request, even if the child restarts. Only requests from the new task need a reply. |
| The leader pings a finished, failed or stopped child | Starts a new Task in the same child session, with its context. In a session block, the receipt's `tasks` holds that Task; await it for the answer. `files` grants file access for that Task only. By default, the child gets its original spawn grant. |
| The leader starts waiting while the child has an open question | Returns at once. |

### Automatic replies

| Send with | What Council does |
|---|---|
| `thread_id` and no ping or `ping=[]` | Answers the latest message addressed to you if it's an unanswered request. Otherwise saves a continuation and leaves older requests open. |
| `reply_to` | Selects an unanswered request. A second answer to it becomes a continuation and the first stays the reply. |
| Explicit ping or `reply_required=True` | Starts a notification or request and skips automatic replies. |

### IDs and limits

| ID | Meaning |
| --- | --- |
| `entry_id` | Positive integer for one message in this store. |
| `thread_id` | `entry_id` of the first message. |
| `reply_to`, `reply_entry_id` | Entry IDs. |
| `session_id`, `group_id` | Opaque strings. Use the values from search results or session metadata. |
| `after` | Exclusive entry ID cursor. Use `0` for the first page. |

| Item | Limit |
| --- | --- |
| Message content | 64 KiB |
| New thread title or idempotency key | 256 UTF-8 bytes |
| Recipients | 256 |
| Read page | 50 entries or 256 KiB of JSON |
| Notification preview | 1 KiB per entry, up to 20 previews or 8 KiB per delivery |

Attribution, JSON overhead, and model context can shrink batches.

### How Council works

Council stores messages and replies in SQLite. The gateway and model loop deliver them asynchronously.

[![Council tools and SDK events store messages, then the gateway and model loop deliver them to sessions.](assets/diagrams/council-modules.svg)](assets/diagrams/council-modules.svg)
