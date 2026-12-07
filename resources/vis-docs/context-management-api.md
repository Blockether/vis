# Context management API

Your program can read a Vis session's context budget, token usage, cost, and cache health. The
gateway returns the context snapshot with field names such as `session_utilization`. The Python
sandbox exposes that field as `utilization`.

## When to use

- **A dashboard must show how full the context of a session is.**
  [Read the context of a session](#read-the-context-of-a-session) and compare the measured input
  with the budgets.
- **You must know what a long session costs.**
  [Read usage and cache health](#read-usage-and-cache-health).
- **A long session must continue with less context.** [Fold settled work](#fold-settled-work).

To learn how Vis keeps the context small, read [Context management](context-management.md).

## Before you start

Use the [Python SDK](python-sdk.md) to [connect with `Client.gateway()`](python-sdk.md#connect-to-a-gateway-and-run-a-task).
Name the connected client `client`. In that client, set `session = Session.get(session_id)`.
For other languages, see the [OpenAPI document](index.md#build-in-any-language).

## Operations

Each generated method returns the JSON response to one request.

| Task | Typed call | Generated method |
|---|---|---|
| Read the context of a session | No typed call | `client.routes.get_session_context(session_id)` |
| Read usage and cache health | No typed call | `client.routes.get_session_usage(session_id)` |
| Fold settled work | `session.send(request)` | `client.routes.post_session_turns(session_id, body=...)` |

## Read the context of a session

Before you run the example, replace `context["utilization"]` with `context["session_utilization"]`.
The gateway response uses the prefixed key.

```python
context = client.routes.get_session_context(session.id)
budget = context["utilization"]
print(budget["latest_measured_input_tokens"], budget["auto_compress_above"], budget["model_input_limit"])
```

The response is a read-only context snapshot. It also includes `session_root`,
`session_vc`, `session_access`, `session_routing`, and `session_council`. See
[Folds and context budget](context-management.md#reference-folds-and-context-budget) for the budget values.

## Read usage and cache health

Do not poll this route in a fast loop. The gateway reads every step on each request.

```python
usage = client.routes.get_session_usage(session.id)["usage"]
if usage:
    print(usage["input_tokens"], usage["output_tokens"], usage["cost_usd"])
    print(usage["cache_read_share_percent"], usage["health"]["budget_state"])
```

`usage` is `None` if the session has neither turns nor extension children. Otherwise, it holds session totals:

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

Send a message to request the fold. Only the agent can call `fold_session`. The fold leaves the
saved steps intact. See [Folding settled work](context-management.md#folding-settled-work) for what
stays in context.

## See also

- To understand folds and context budgets, read [Context management](context-management.md).
- To install the SDK, connect to a gateway, or handle gateway errors, read [Python SDK](python-sdk.md).
- To build a client in another language, read [Build in any language](index.md#build-in-any-language).
