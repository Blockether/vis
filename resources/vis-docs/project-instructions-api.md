# Project instructions API

The Project instructions API lets your program run prompt templates, skills, and goals with the same
commands you type in a Vis session.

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

[Connect with `Client.gateway()`](python-sdk.md#connect-to-a-gateway-and-run-a-task). The
[Python SDK](python-sdk.md) examples use `client` and a `session` from `Session.get(session_id)`.
For another language, use the [OpenAPI document](index.md#build-in-any-language).

Do not send `AGENTS.md` or the system prompt files yourself. Vis loads them for each turn as
described in [Project rules](project-instructions.md#project-rules-agents-md) and
[System prompt files](project-instructions.md#system-prompt-files).

## Operations

Typed calls validate responses and return records. Generated methods return parsed JSON from one
request.

| Task | Typed call | Generated method |
|---|---|---|
| List slash commands | No typed call | `client.routes.get_session_slashes(session_id, query=...)` |
| Run a prompt template or a skill | `session.send(request)` | `client.routes.post_session_turns(session_id, body=...)` |
| Set a goal | `session.goal(objective, ...)` | `client.routes.post_session_turns(session_id, body=...)` |
| Read the goal state | `session.read()` | `client.routes.get_session(session_id)` |
| Pause, resume, or cancel a goal | `session.send(request)` | `client.routes.post_session_turns(session_id, body=...)` |

## List slash commands

```python
commands = client.routes.get_session_slashes(session.id, query={"channel": "tui"})["commands"]
for command in commands:
    print(command["name"], command["doc"])
```

The list includes commands from extensions, commands for the channel, and project prompt templates.
The `channel` is `web` by default, or `tui`. The list does not include skills. Use `/skill:<name>`
for a [skill](skills.md).

A command with `saveable` set to true contains prompt text, such as `/goal`. Your client can keep it
in its prompt history. Other commands omit `saveable`.

## Run a prompt template or a skill

```python
review = session.send("/review error handling")
print(review.wait(timeout=600)["status"])

checklist = session.send("/skill:release-checklist Prepare the 2.4.0 release")
```

Vis uses the text after the command name as the
[template argument](project-instructions.md#prompt-templates-name) or [the skill's task](skills.md).
A template cannot override an extension command with the same name.

## Set a goal

```python
turn = session.goal("Implement the parser fix and run its regression tests", iteration_budget=30)
result = turn.wait(timeout=3600)
print(result["status"])
```

`goal()` sends `/goal` and returns a `Turn` like `send()` does. `iteration_budget` limits model
iterations. Use `turn.wait()` or [follow the event stream](sessions-api.md#follow-progress).

See [how Vis runs a goal](project-instructions.md#explicit-goals-goal) and
[what happens without an iteration budget](project-instructions.md#iteration-budget).

## Read the goal state

```python
goal = session.read().goal_state
if goal:
    print(goal["status"], goal["iterations_used"], goal["iteration_budget"])
```

`session.read()` returns a `Session` with `goal_state`. If the session has no goal, `goal_state` is
`None`.

The raw log includes `goal` in `subscription.ready`. The [attachment stream](sessions-api.md#attach-to-live-sessions)
sends `goal` in `session.detail`. Both include it when the session is idle. The goal has no reason
text. Read the turn's final reply for the evidence or blocker.

| Field | Value |
|---|---|
| `status` | `active`, `paused`, `blocked`, `budget_limited`, `complete`, `cancelled`, or `cleared`. The apps show `budget_limited` as "iteration-limit reached" and hide `cleared` goals. |
| `iteration_budget` | A positive integer, or `None` in Python and `null` in JSON. |
| `iterations_used` | Zero or more. |
| `tokens_used` | Measured input, output, and cached input tokens. Vis records these counts but does not use them to limit work. |
| `time_used_ms` | Active time up to `updated_at`. |

While the goal is active, elapsed time in milliseconds is `time_used_ms + max(0, now - updated_at)`.

## Pause, resume, or cancel a goal

These commands wait in the normal message queue. To stop work at once,
[cancel the running turn](sessions-api.md#queue-and-cancel-messages).

```python
session.send("/goal --pause").wait(timeout=60)
session.send("/goal --resume")
session.send("/goal --cancel")
session.send("/goal --clear")
```

`--clear` sets the status to `cleared`. See
[what Vis forgets](project-instructions.md#forget-a-goal).

## See also

- To tell Vis how to work in your project, read [Project instructions](project-instructions.md).
- To install the SDK, connect a client, or handle gateway errors, read [Python SDK](python-sdk.md).
- To build a client in another language, read
  [Build in any language](index.md#build-in-any-language).
