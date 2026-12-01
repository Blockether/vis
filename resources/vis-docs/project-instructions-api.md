# Project instructions API

Your program runs prompt templates, skills, and goals with the same commands that you type in a
session.

The examples use the [Python SDK](python-sdk.md). To call the gateway from another language, use
the [OpenAPI document](index.md#build-in-any-language).

## When to use

- **Your program must run a saved prompt template or a skill.**
  [Run a prompt template or a skill](#run-a-prompt-template-or-a-skill).
- **A script must show the commands that a session accepts.**
  [List slash commands](#list-slash-commands).
- **A batch job must continue until a result is verified.** [Set a goal](#set-a-goal).
- **A dashboard must show the progress of a goal.** [Read the goal state](#read-the-goal-state).
- **A program must stop or continue a goal.**
  [Pause, resume or cancel a goal](#pause-resume-or-cancel-a-goal).

To learn how project rules, prompt templates, skills, and goals work, read
[Project instructions](project-instructions.md).

## Before you start

Connect with `Client.gateway()` as in
[Connect to a gateway and run a task](python-sdk.md#connect-to-a-gateway-and-run-a-task). The
examples use `client` and `session`, a `Session` from `Session.get(session_id)`.

Your program does not send `AGENTS.md` or the system prompt files. Vis adds them to every message,
as [Project rules: AGENTS.md](project-instructions.md#project-rules-agents-md) explains.

## Operations

A typed call checks the answer and returns a record. A generated method returns the JSON answer of
one request.

| Task | Typed call | Generated method |
|---|---|---|
| List slash commands | No typed call | `client.routes.get_session_slashes(session_id, query=...)` |
| Run a prompt template or a skill | `session.send(request)` | `client.routes.post_session_turns(session_id, body=...)` |
| Set a goal | `session.goal(objective, ...)` | `client.routes.post_session_turns(session_id, body=...)` |
| Read the goal state | `session.read()` | `client.routes.get_session(session_id)` |
| Pause, resume or cancel a goal | `session.send(request)` | `client.routes.post_session_turns(session_id, body=...)` |

## List slash commands

```python
commands = client.routes.get_session_slashes(session.id, query={"channel": "tui"})["commands"]
for command in commands:
    print(command["name"], command["doc"])
```

The list has the commands of the extensions, the commands of the channel, and the prompt templates
of the project. The `channel` is `web` or `tui`, and the default is `web`. Skills are not in the
list. Each skill has the command `/skill:<name>`, as [Skills](skills.md) explains.

A command with `saveable` set to true is prompt content, such as `/goal`. A client can keep that
command in its prompt history. Other commands do not have the field.

## Run a prompt template or a skill

```python
review = session.send("/review error handling")
print(review.wait(timeout=600)["status"])

checklist = session.send("/skill:release-checklist Prepare the 2.4.0 release")
```

A template sends its file as the message, with `$ARGUMENTS` replaced by the text after the name. A
slash command of an extension wins over a template with the same name. A skill command loads the
skill and gives it the task after the name.

## Set a goal

```python
turn = session.goal("Implement the parser fix and run its regression tests", iteration_budget=30)
result = turn.wait(timeout=3600)
print(result["status"])
```

`goal()` sends a `/goal` command and returns the same `Turn` as `send()`. `iteration_budget` limits
the model iterations of the goal. Follow the work with `turn.wait()` or the event stream in
[Follow progress](sessions-api.md#follow-progress).

A new goal replaces the current goal. Without a budget, the goal has no limit of its own. To
follow the work, read [Follow progress](sessions-api.md#follow-progress).
[Explicit goals](project-instructions.md#explicit-goals-goal) explains how a goal runs and ends.

## Read the goal state

```python
goal = session.read().goal_state
if goal:
    print(goal["status"], goal["iterations_used"], goal["iteration_budget"])
```

The `Session` from `session.read()` has `goal_state`. If the session has no goal, the value is `None`.

The event stream also sends `goal` in the `subscription.ready` event, also when the session is
idle. The goal has no reason text. The final reply of the turn gives the evidence or the blocker.

| Field | Value |
|---|---|
| `status` | `active`, `paused`, `blocked`, `budget_limited`, `complete`, `cancelled`, or `cleared`. The apps show `budget_limited` as "iteration-limit reached" and show no goal for `cleared` |
| `iteration_budget` | A positive integer, or `None` in Python and `null` in JSON |
| `iterations_used` | Zero or more |
| `tokens_used` | The measured input, output, and cached input. It is for statistics and does not limit the work |
| `time_used_ms` | The active time up to `updated_at` |

While the goal is active, the elapsed time is `time_used_ms + max(0, now - updated_at)`
milliseconds.

## Pause, resume, or cancel a goal

```python
session.send("/goal --pause").wait(timeout=60)
session.send("/goal --resume")
session.send("/goal --cancel")
session.send("/goal --clear")
```

To stop the work at once, cancel the running turn as in
[Queue and cancel messages](sessions-api.md#queue-and-cancel-messages).

These commands wait in the normal message queue. `--clear` forgets the goal. Its status becomes
`cleared`, and the model no longer sees it.

## See also

- To learn how project rules, prompt templates, skills, and goals work, read
  [Project instructions](project-instructions.md).
- To install the SDK, connect a client, and handle gateway errors, read [Python SDK](python-sdk.md).
- To build a client in another language, read [Build in any language](index.md#build-in-any-language).
