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
| Pause or clear a goal | `session.control_goal(action)` | `client.routes.post_session_goal(session_id, body=...)` |
| List earlier goals | `session.goals()` | `client.routes.get_session_goals(session_id)` |

## List slash commands

```python
commands = client.routes.get_session_slashes(session.id, query={"channel": "web"})["commands"]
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
| `status` | [Goal states](project-instructions.md#goal-states). Apps show `budget_limited` as "iteration-limit reached". |
| `iteration_budget` | Positive integer, `None` in Python, or `null` in JSON. |
| `iterations_used` | Zero or more. |
| `tokens_used` | Measured input, output, and cached input tokens. These counts set no limit. |
| `time_used_ms` | Active time through `updated_at`. While active, elapsed milliseconds are `time_used_ms + max(0, now - updated_at)`. |

## Pause, resume, or clear a goal

```python
session.control_goal("pause")
session.send("/goal resume")
session.control_goal("clear")
```

`control_goal()` works at once and returns the goal. A running turn stops before its next model call. A session without a goal, or a pause of an ended goal, raises an error with status 409. Resume starts work, so it is a message and returns a `Turn`.

These calls work from outside Vis. A block or an extension cannot change your goal.

## List earlier goals

```python
for goal in session.goals():
    print(goal["status"], goal["objective"])
```

`goals()` returns the latest 50 goals, oldest first. The last one is the present goal. A fork starts without earlier goals.
