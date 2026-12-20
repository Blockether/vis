# Configuration API

The Configuration API reads and changes [settings](configuration.md) for a gateway, project,
Private Space, or session. Connect the Python SDK with `Client.gateway()` to get `client` in these examples.
[Python setup](python-sdk.md#connect-to-a-gateway-and-run-a-task) or [OpenAPI](index.md#build-in-any-language).

## Operations

| Task | Method |
|---|---|
| Read the settings of a target | `client.routes.get_settings(query=...)` |
| Read one setting | `client.routes.get_setting(setting_id, query=...)` |
| Change one setting | `client.routes.post_settings(body=...)` |
| Change many settings at once | `client.routes.patch_settings(body=...)` |
| Read or save the machine name | `machine.name()`, `machine.set_name(name)` |
| Read, save, or lock the agent name | `client.agent.get()`, `client.agent.set(name, locked=...)` |
| Reload extensions | `client.routes.post_extensions_reload(body=...)` |

## How settings requests work

Methods take a Python `dict` as `body` or `query` and send and return JSON. Failures raise
`GatewayError` with the HTTP status.

| Field | Meaning |
| --- | --- |
| `scope`, `target_id` | Defaults to `global`, even with a session open. Include `target_id` for `project`, `group`, or `session`. For a Private Space, use `group` and its local group ID. |
| `groups`, `revision` | The catalog contains setting groups and a hash of saved values. |
| `toggles` | Setting rows in each group. Each has `scopes`, `scope`, `source`, `is_override`, and either `enabled` (boolean) or `value`. |
| `children`, `parent` | Rows nest to any depth. `children` follows display order. `parent` holds the parent row's `id`. |
| `context_session_id` | On reads, marks rows controlled by a narrower scope for a known session within the target. |
| `overridden_by` | The deciding `scope` and its `enabled` or `value`. Clients lock marked rows only for the open session. The API accepts writes. |

Single-setting reads and writes omit `children`. Keep cached children when replacing a row.

An extension group's `extension` has these fields. A `failed` extension that never loaded has no rows.

| Field | Values |
| --- | --- |
| `name` | Extension name |
| `origin` | `built_in`, `global`, or `project` |
| `status` | `loaded`, `stale`, or `failed` |
| `path` | Present for `global` or `project` extensions |
| `error` | Present for `stale` or `failed` extensions |

| Status | Meaning |
|---|---|
| `400` | A value, scope, or batch is invalid. A batch error names the setting `id`. Access errors also include `field_errors`. |
| `404` | The target or setting ID does not exist, or a batch names an unknown context session. |
| `409` | The batch `revision` is stale, or the gateway rejected a change to a fixed agent name. If the revision is stale, read the catalog again. |

## Read settings

```python
catalog = client.routes.get_settings(query={"scope": "session", "target_id": session_id})
def show(rows, depth=0):
    for row in rows:
        value = row.get("enabled", row.get("value"))
        print("  " * depth + row["id"], value, row["source"])
        show(row.get("children", []), depth + 1)

for group in catalog["groups"]:
    show(group["toggles"])

print(client.routes.get_setting("agent_name")["value"])
```

On reconnect, read the resolved `agent_name` from `client.routes.get_session(session_id)`.

## Change one setting

```python
client.routes.post_settings(body={"id": "agent_name", "action": "value", "value": "Ada"})
client.routes.post_settings(
    body={"scope": "session", "target_id": session_id, "id": "refusal_fallback", "action": "toggle"}
)
```

`action` accepts `value` (include `value` even if false), `toggle`, `cycle`, or `inherit`
(remove only the scoped key, leaving the parent map). Vis returns the updated row.

`agent_name` is a `string` in `general`. Invalid names return 400 and leave the saved name
in place. [Name rules](configuration.md#agent-name).

## Change many settings

```python
catalog = client.routes.get_settings(query={"scope": "session", "target_id": session_id})
client.routes.patch_settings(
    body={
        "scope": "session",
        "target_id": session_id,
        "revision": catalog["revision"],
        "changes": [
            {"id": "refusal_fallback", "action": "value", "value": False},
            {"id": "provider_fallback", "action": "inherit"},
        ],
    }
)
```

Send 1 to 256 changes for one target, each with a unique `id` and `value` or `inherit` action.
Optional `channel` and `context_session_id` work as in reads, except that an unknown session
fails the batch.

Vis applies the whole batch only if `revision` still matches. Success returns the full
catalog with the new `revision`.

## Name the machine

```python
from blockether.vis import machine

machine.set_name("Studio Mac")
print(machine.name())
machine.clear_name()
```

`machine.name()` reads `machine_name` with `get_setting`. `machine.set_name()` and
`machine.clear_name()` use `post_settings`. All three return the current name or `None`.
[`VIS_MACHINE_NAME` precedence](configuration.md#machine-name).

## Keep one agent name

```python
client.agent.set("Acme", locked=True)
print(client.agent.get())
client.agent.set("Acme", locked=False)
```

| `locked` | Result |
| --- | --- |
| `True` | Save and lock the name |
| `False` | Save and unlock the name |
| Omitted | Rename without changing the lock. Raises `GatewayError` (409) if locked. |

Each call returns the current name. `VIS_AGENT_NAME` makes every write return 409.
[Environment and YAML settings](configuration.md#one-fixed-name).

## Reload extensions

```python
result = client.routes.post_extensions_reload(body={"scope": "project", "target_id": project_id})
for scope in result["scopes"]:
    print(scope["scope"], scope["dirs"], scope["loaded"], scope["failed"], scope["extensions"])
```

A global reload covers only machine extensions. Catalog reads run no extension code.

The response totals `loaded` and `failed`. Each entry in `scopes` gives the `scope`
(`global` or `project`), scanned `dirs`, counts, and loaded `extensions` by name.

## Set names from Python

`blockether.vis.machine` also provides `machine.agent_name` to read the name and
`machine.set_agent_name(name, locked=True)` to set it and block session overrides.
For the machine name in async code, use `await aio.machine.name()`.

## Install the engine from Python

| Call | Result |
| --- | --- |
| `machine.ensure_installed()` | Get a compatible launcher path, downloading the engine if needed. |
| `machine.install(force=True)` | Replace the download and get the launcher path. |
| `await aio.machine.ensure_installed()` or `await aio.machine.install(force=True)` | Use with `AsyncClient` or an event loop. |

`VIS_NO_AUTO_INSTALL=1` stops automatic downloads. Explicit `machine.install()` still works.
