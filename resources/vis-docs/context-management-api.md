# Context management API

Your program reads the context budget, the usage, and the cache health of a session. The answers
have the same values that the model and the session diagnostics show.

The examples use the [Python SDK](python-sdk.md). To call the gateway from another language, use
the [OpenAPI document](index.md#build-in-any-language).

## When to use

- **A dashboard must show how full the context of a session is.**
  [Read the context of a session](#read-the-context-of-a-session) and compare the measured input
  with the budgets.
- **You must know what a long session costs.**
  [Read usage and cache health](#read-usage-and-cache-health).
- **A long session must continue with less context.** [Fold settled work](#fold-settled-work).

To learn how Vis keeps the context small, read [Context management](context-management.md).

## Before you start

Connect with `Client.gateway()` as in
[Connect to a gateway and run a task](python-sdk.md#connect-to-a-gateway-and-run-a-task). The
examples use `client` and `session`, a `Session` from `Session.get(session_id)`.

## Operations

A generated method returns the JSON answer of one request.

| Task | Typed call | Generated method |
|---|---|---|
| Read the context of a session | No typed call | `client.routes.get_session_context(session_id)` |
| Read usage and cache health | No typed call | `client.routes.get_session_usage(session_id)` |
| Fold settled work | `session.send(request)` | `client.routes.post_session_turns(session_id, body=...)` |

## Read the context of a session

```python
context = client.routes.get_session_context(session.id)
budget = context["utilization"]
print(budget["latest_measured_input_tokens"], budget["auto_compress_above"], budget["model_input_limit"])
```

The answer is the read-only `session` object that the model sees in its sandbox. It has the
`utilization`, the `workspace`, the `access` rules, the `routing`, and the `council` state of the
session. For the budget values, read
[Reference: folds and context budget](context-management.md#reference-folds-and-context-budget).

## Read usage and cache health

The gateway reads every step of the session for this answer. Do not request it in a fast loop.

```python
usage = client.routes.get_session_usage(session.id)["usage"]
if usage:
    print(usage["input_tokens"], usage["output_tokens"], usage["cost_usd"])
    print(usage["cache_read_share_percent"], usage["health"]["budget_state"])
```

`usage` is `None` until the session has a turn.

`usage` has these values for the whole session:

- `turn_count`, `iteration_count`, `tool_call_count`, and `fold_count`.
- `input_tokens`, split into `input_regular_tokens`, `input_cache_read_tokens`, and
  `input_cache_write_tokens`.
- `output_tokens` and `output_reasoning_tokens`.
- `cost_usd` and `duration_ms`.
- `cache_read_share_percent` and `reusable_prefix_coverage_percent`, the reuse of the prompt cache.

`health` describes the latest request. Its `budget_state` is `within-budget`, `fold-reminder`,
`over-budget`, `input-limit`, or `budget-unreported`.

## Fold settled work

```python
turn = session.send("Fold the finished research before you start the implementation.")
turn.wait(timeout=300)
print(client.routes.get_session_usage(session.id)["usage"]["fold_count"])
```

Only the agent folds its context, with `fold_session`. Your program asks for a fold in a message.
The saved history keeps every step. To learn what a fold keeps, read
[Folding settled work](context-management.md#folding-settled-work).

## See also

- For folds, budgets, and the helpers that keep the context small, read
  [Context management](context-management.md).
- To install the SDK, connect a client, and handle gateway errors, read [Python SDK](python-sdk.md).
- To build a client in another language, read [Build in any language](index.md#build-in-any-language).
