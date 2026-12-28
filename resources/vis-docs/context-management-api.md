# Context management API

Read a session's context budget, token usage, cost, and cache health.

## Before you start

Connect `client` with [`Client.gateway()`](python-sdk.md#connect-to-a-gateway-and-run-a-task) and set `session = Session.get(session_id)`. For other languages, use [OpenAPI](index.md#build-in-any-language).

## Operations

Each generated method returns JSON from one request.

| Task | Typed call | Generated method |
|---|---|---|
| Read context | — | `client.routes.get_session_context(session_id)` |
| Read usage | — | `client.routes.get_session_usage(session_id)` |
| Request a fold | `session.send(request)` | `client.routes.post_session_turns(session_id, body=...)` |

## Read the context of a session

After the provider reports input usage, the gateway returns `session_utilization`. Inside a running sandbox block, read `ctx["budget"]`.

```python
context = client.routes.get_session_context(session.id)
budget = context["session_utilization"]
print(budget["latest_measured_input_tokens"], budget["auto_compress_above"], budget["model_input_limit"])
```

The read-only snapshot includes [`session_utilization`](context-management.md#reference-folds-and-context-budget), `session_root`, `session_vc`, `session_access`, and `session_council`.

A fact that the gateway does not know has no key: before the first measured request there is no `session_utilization`.
`session_shells` has the 16 newest shell tasks that run for 30 seconds or longer, by task ID. `session_more_shells` has the `count` and the first `ids` of the others.

## Read usage and cache health

Poll sparingly. Each request reads every step.

```python
usage = client.routes.get_session_usage(session.id)["usage"]
if usage:
    print(usage["input_tokens"], usage["output_tokens"], usage["cost_usd"])
    print(usage["cache_read_share_percent"], usage["health"]["budget_state"])
```

`usage` is `None` until the session has turns or extension children.

| Fields | Meaning |
|---|---|
| `turn_count`, `iteration_count`, `tool_call_count`, `fold_count` | Session totals |
| `input_tokens` | Total of `input_regular_tokens`, `input_cache_read_tokens`, and `input_cache_write_tokens` |
| `output_tokens`, `output_reasoning_tokens` | Output totals |
| `cost_usd`, `duration_ms` | Total cost and time |
| `cache_read_share_percent`, `reusable_prefix_coverage_percent` | Prompt cache reuse |
| `health` | Latest request health. Its `budget_state` is `within-budget`, `fold-reminder`, `over-budget`, `input-limit`, or `budget-unreported`. |

## Fold settled work

```python
turn = session.send("Fold the finished research before you start the implementation.")
turn.wait(timeout=300)
print(client.routes.get_session_usage(session.id)["usage"]["fold_count"])
```

Only the agent can call `fold_session`. [What a fold keeps](context-management.md#folding-settled-work).
