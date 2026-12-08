# Project instructions API

Run prompt templates, skills, and goals with the same commands you type in Vis.

## Before you start

Connect `client` with [`Client.gateway()`](python-sdk.md#connect-to-a-gateway-and-run-a-task) and set `session = Session.get(session_id)`. For other languages, use [OpenAPI](index.md#build-in-any-language).

Let Vis load [`AGENTS.md`](project-instructions.md#project-rules-agents-md) and [system prompts](project-instructions.md#system-prompt-files) each turn.

## Operations

Typed calls validate responses and return records. Generated methods return JSON from one request.

| Task | Typed call | Generated method |
|---|---|---|
| List slash commands | — | `client.routes.get_session_slashes(session_id, query=...)` |
| Run a template or skill | `session.send(request)` | `client.routes.post_session_turns(session_id, body=...)` |
| Set a goal | `session.goal(objective, ...)` | `client.routes.post_session_turns(session_id, body=...)` |
| Read goal state | `session.read()` | `client.routes.get_session(session_id)` |
| Pause, resume, or cancel a goal | `session.send(request)` | `client.routes.post_session_turns(session_id, body=...)` |

## List slash commands

```python
commands = client.routes.get_session_slashes(session.id, query={"channel": "tui"})["commands"]
for command in commands:
    print(command["name"], command["doc"])
```

| Field | Meaning |
|---|---|
| `channel` | `web` (default) or `tui`. The list includes channel and extension commands and project templates. Use `/skill:<name>` for [skills](skills.md), which are absent from this list. |
| `saveable` | True for commands with prompt text, such as `/goal`. Keep these in prompt history. Other commands omit the field. |

## Run a prompt template or a skill

```python
review = session.send("/review error handling")
print(review.wait(timeout=600)["status"])

checklist = session.send("/skill:release-checklist Prepare the 2.4.0 release")
```

Text after the command name is the [template argument](project-instructions.md#prompt-templates-name) or [skill task](skills.md). Extensions win over matching templates.

## Set a goal

```python
turn = session.goal("Implement the parser fix and run its regression tests", iteration_budget=30)
result = turn.wait(timeout=3600)
print(result["status"])
```

`goal()` sends `/goal` and returns a `Turn` like `send()`. Use `turn.wait()` or [follow events](sessions-api.md#follow-progress). See [iteration budget](project-instructions.md#iteration-budget) for the limit and default.

## Read the goal state

```python
goal = session.read().goal_state
if goal:
    print(goal["status"], goal["iterations_used"], goal["iteration_budget"])
```

`session.read()` returns a `Session`. Its `goal_state` is `None` when the session has no goal. Even when idle, `goal` arrives in the raw log's `subscription.ready` and the [attachment stream's `session.detail`](sessions-api.md#attach-to-live-sessions). Read the turn's final reply for evidence or a blocker. The goal has no reason text.

| Field | Value |
|---|---|
| `status` | [Goal states](project-instructions.md#goal-states). Apps show `budget_limited` as "iteration-limit reached" and hide `cleared`. |
| `iteration_budget` | Positive integer, `None` in Python, or `null` in JSON. |
| `iterations_used` | Zero or more. |
| `tokens_used` | Measured input, output, and cached input tokens. These counts set no limit. |
| `time_used_ms` | Active time through `updated_at`. While active, elapsed milliseconds are `time_used_ms + max(0, now - updated_at)`. |

## Pause, resume, or cancel a goal

These commands wait in the queue. To stop now, [cancel the running turn](sessions-api.md#queue-and-cancel-messages).

```python
session.send("/goal --pause").wait(timeout=60)
session.send("/goal --resume")
session.send("/goal --cancel")
session.send("/goal --clear")
```

`--clear` sets `cleared` and [forgets the goal](project-instructions.md#forget-a-goal).
