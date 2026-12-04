# Configuration API

The Configuration API lets your program read and change the settings you see in the UI. You can
target the gateway, a project, a group, or a session.

The examples use the [Python SDK](python-sdk.md). For another language, use the
[OpenAPI document](index.md#build-in-any-language).

## When to use

- **A setup script must turn on features for a new project.** [Change one
  setting](#change-one-setting) for that project.
- **Several settings must change together or not at all.** [Change many
  settings](#change-many-settings) in one batch with a revision check.
- **You must know which value applies to a session, and why.** [Read settings](#read-settings) with
  a context session.
- **A deployment script must give its gateway a name that people know.** [Name the
  machine](#name-the-machine).
- **Nobody must rename the agent that you serve under your own name.** [Keep one agent
  name](#keep-one-agent-name).
- **You edited an extension, and the gateway must load the new code.** [Reload
  extensions](#reload-extensions).

- **A Python script must prepare a Vis install.** [Install the engine from Python](#install-the-engine-from-python).

For the settings and the configuration files, read [Configuration](configuration.md).

## Before you start

Use `Client.gateway()` to connect to the gateway. The examples call the client `client`. For setup,
see [Connect to a gateway and run a task](python-sdk.md#connect-to-a-gateway-and-run-a-task).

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

Route methods send and return JSON. Pass `body` or `query` as a Python `dict`. On failure the SDK
raises `GatewayError` with the HTTP status.

Use `scope` and `target_id` to choose a target. `scope` accepts `global`, `project`, `group`, or
`session`. Only `global` does not need `target_id`. If you omit `scope`, the request uses global
settings, not the session you have open.

The catalog contains `groups` and a `revision`, which is a hash of saved values. Each group lists
its setting rows under `toggles`. Rows include `scopes`, `scope`, `source`, and `is_override`. A
boolean row carries `enabled`, and other types carry `value`.

Rows can nest at any depth. `children` lists child rows in display order, and a child's `parent`
holds its parent's `id`. A read or write of one setting returns the row without `children`. Keep
cached children when you replace the row.

To see which rows a more specific scope controls for a session, pass `context_session_id` in a read.
Vis adds `overridden_by` with the deciding `scope` and the `enabled` or `value` it supplies. Unknown
sessions and sessions outside the target leave rows unmarked. Clients lock marked rows only for the
open session. Vis still accepts writes to them.

The `extension` field describes an extension group:

| Field | Values |
| --- | --- |
| `name` | Extension name |
| `origin` | `built_in`, `global`, or `project` |
| `status` | `loaded`, `stale`, or `failed` |
| `path` | Present for `global` or `project` extensions |
| `error` | Present for `stale` or `failed` extensions |

The group has no rows if the extension has never loaded and its status is `failed`.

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

Use `client.routes.get_session(session_id)` to get a session's resolved `agent_name`. A client reads
the current name there when it reconnects.

## Change one setting

```python
client.routes.post_settings(body={"id": "agent_name", "action": "value", "value": "Ada"})
client.routes.post_settings(
    body={"scope": "session", "target_id": session_id, "id": "refusal_fallback", "action": "toggle"}
)
```

`action` accepts `value`, `toggle`, `cycle`, or `inherit`. With the `value` action, include `value`
even if it is false. Use `inherit` to remove one key in the selected scope without removing its
parent map. The response is the updated row.

The `general` group holds `agent_name` as a `string` row. If a name breaks the
[name rules](configuration.md#coding-agent-name), Vis returns status 400 and keeps the saved name.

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

A batch contains 1 to 256 changes for one target. Give each change a unique `id` and use `value` or
`inherit` as its action. The optional `channel` works as in a read. So does `context_session_id`,
except that the batch rejects an unknown session.

Vis uses `revision` to check for changes since you read the catalog. It applies the whole batch or
changes nothing. A successful response contains the full catalog and its new `revision`.

## Name the machine

```python
from blockether.vis import machine

machine.set_name("Studio Mac")
print(machine.name())
machine.clear_name()
```

`machine.name()` reads `machine_name` with `get_setting`. `machine.set_name()` saves the name,
and `machine.clear_name()` removes it. Both use `post_settings`. All three calls return the name
in effect or `None` if the machine has no name. See [Machine name](configuration.md#machine-name)
for when `VIS_MACHINE_NAME` takes priority.

## Keep one agent name

```python
client.agent.set("Acme", locked=True)
print(client.agent.get())
client.agent.set("Acme", locked=False)
```

`locked=True` saves the name and locks it. `locked=False` saves the name and unlocks it. Omit
`locked` to rename without changing the lock. A rename without `locked` raises `GatewayError` with
status 409 if the name is locked.

Each call returns the name in effect. If `VIS_AGENT_NAME` fixes the name, every write returns
status 409. For environment and YAML settings, read [One fixed name](configuration.md#one-fixed-name).

## Reload extensions

```python
result = client.routes.post_extensions_reload(body={"scope": "project", "target_id": project_id})
for scope in result["scopes"]:
    print(scope["scope"], scope["dirs"], scope["loaded"], scope["failed"], scope["extensions"])
```

A global target reloads only machine extensions. A catalog read does not run extension code.

The response has overall `loaded` and `failed` counts. The `scopes` list contains one entry for
each scope that Vis scanned. Each entry has a `scope` of `global` or `project`, the scanned `dirs`,
and the `loaded` and `failed` counts for that scope. Its `extensions` list names the loaded extensions.

## Set names from Python

The [machine name functions](#name-the-machine) and the agent name functions are in
`blockether.vis.machine`. Use `machine.agent_name` to read the agent name. Use
`machine.set_agent_name(name, locked=True)` to set it and block session overrides.

In async code, use `await aio.machine.name()`.

## Install the engine from Python

Use `machine.ensure_installed()` to get a compatible launcher path. It downloads the engine if
necessary. To replace the downloaded copy and get the launcher path, use
`machine.install(force=True)`.

Set `VIS_NO_AUTO_INSTALL=1` to stop automatic downloads without blocking an explicit
`machine.install()`. With `AsyncClient` or an event loop, use `await aio.machine.ensure_installed()`
or `await aio.machine.install(force=True)`.

## See also

- To choose a setting or scope, read [Configuration](configuration.md).
- To install the SDK, connect a client, or handle gateway errors, read the
  [Python SDK](python-sdk.md).
- To build a client in another language, read
  [Build in any language](index.md#build-in-any-language).
