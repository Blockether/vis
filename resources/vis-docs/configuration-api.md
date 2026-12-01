# Configuration API

Read and change Vis settings from your own program. A program changes the same settings as the
Settings views, for the gateway, a project, a group, or one session.

The examples use the [Python SDK](python-sdk.md). To call the gateway from another language, use
the [OpenAPI document](index.md#build-in-any-language).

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

Connect with `Client.gateway()` as [Connect to a gateway and run a
task](python-sdk.md#connect-to-a-gateway-and-run-a-task) shows. The examples call that `client`.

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

Each method sends and receives the JSON of its route. Give a body or a query as a Python `dict`. A
failed request raises `GatewayError` with the status of the answer.

A request names its target with `scope` and `target_id`. The `scope` is `global`, `project`,
`group`, or `session`, and each scope except `global` needs a `target_id`. Without a `scope`, a
request uses the global settings, never the session that you see.

The catalog of a target has `groups` and a `revision`, a hash of its saved values. Each group has
`toggles`, which are the setting rows. A row has `scopes`, `scope`, `source`, and `is_override`. A
boolean row has `enabled`, and each other row has `value`.

A row can have `children`, the rows that belong under it, in display order. A child row has
`parent` with the `id` of its parent row, and rows nest at any depth. The row of a one-setting read
or write has no `children`, so keep the cached children when you replace a row.

To mark the rows that a more specific scope decides for a session, add `context_session_id` to a
read. A marked row has `overridden_by` with the deciding `scope` and its `enabled` or `value`. An
unknown session, or a session outside the target, marks no rows. Vis accepts a write to a marked
row. Clients lock the row only for the open session.

An extension group has `extension` with `name`, `origin`, and `status`. The `origin` is `built_in`,
`global`, or `project`. The `status` is `loaded`, `stale`, or `failed`. A `global` or `project`
extension also has `path`, and a `stale` or `failed` extension has `error`. A failed extension that
never loaded has a group with no rows.

| Status | Meaning |
|---|---|
| `400` | A value, a scope, or a batch is not valid. A batch error names the setting `id`. Access errors also list `field_errors`. |
| `404` | The target, the context session, or the setting ID does not exist. |
| `409` | The `revision` of a batch is stale. Read the catalog again. A change to a fixed agent name also gets this status. |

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

`client.routes.get_session(session_id)` also returns the resolved `agent_name` of a session. A client that
connects again reads the current name there.

## Change one setting

```python
client.routes.post_settings(body={"id": "agent_name", "action": "value", "value": "Ada"})
client.routes.post_settings(
    body={"scope": "session", "target_id": session_id, "id": "refusal_fallback", "action": "toggle"}
)
```

The `action` is `value`, `toggle`, `cycle`, or `inherit`. A `value` action needs `value`, also for
a false value. `inherit` removes one key at this scope, not a parent map. The answer is the changed
row.

The agent name is a `string` row in the `general` group. A name that breaks the [name
rules](configuration.md#coding-agent-name) gets status 400, and the saved name does not change.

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

A batch holds 1 to 256 changes for one target, and Vis applies all of them or none. Each change has
a unique `id` and the action `value` or `inherit`. The optional `channel` and `context_session_id`
work as in a read. The answer is the full catalog with its new `revision`.

## Name the machine

```python
from blockether.vis import machine

machine.set_name("Studio Mac")
print(machine.name())
machine.clear_name()
```

`machine.name()` returns the name in effect, or `None` for a machine without a name.
`machine.clear_name()` removes the saved name. Each call returns the name in effect after the
change. Both calls use `get_setting` and `post_settings` with the setting `machine_name`.

When `VIS_MACHINE_NAME` is set on the gateway, that variable gives the name in effect. Read
[Machine name](configuration.md#machine-name).

## Keep one agent name

```python
client.agent.set("Acme", locked=True)
print(client.agent.get())
client.agent.set("Acme", locked=False)
```

`locked=True` saves the name and locks it. `locked=False` saves the name and removes the lock.
Without `locked`, the call is a rename, and the lock does not change. The gateway refuses the
rename of a locked name with `GatewayError`, status 409.

Each call returns the name in effect.

When `VIS_AGENT_NAME` is set on the gateway, that variable gives the name in effect, and the
gateway refuses each change with 409. Read [One fixed name](configuration.md#one-fixed-name).

## Reload extensions

```python
result = client.routes.post_extensions_reload(body={"scope": "project", "target_id": project_id})
for scope in result["scopes"]:
    print(scope["scope"], scope["dirs"], scope["loaded"], scope["failed"], scope["extensions"])
```

A global target reloads only machine extensions. A read of the catalog never runs extension code.

The answer has the totals `loaded` and `failed`, and a `scopes` list with one entry for each scanned
scope. An entry has `scope`, which is `global` or `project`, the scanned `dirs`, and `loaded` and
`failed` for that scope. Its `extensions` list names the loaded extensions.

## Set names from Python

`machine.name`, `machine.set_name`, and `machine.clear_name` read or change the machine name.
Use `machine.agent_name` to read the agent name. Use `machine.set_agent_name(name, locked=True)`
to set it and prevent session overrides.

For async code, use `await aio.machine.name()`.

## Install the engine from Python

`machine.ensure_installed()` gives you the path of a compatible launcher. It downloads the engine when necessary.
Use `machine.install(force=True)` to replace the downloaded copy. Both calls give you a launcher path.

`VIS_NO_AUTO_INSTALL=1` stops automatic downloads. It does not stop an explicit `machine.install()`.
With `AsyncClient` or an event loop, use `await aio.machine.ensure_installed()` or `await aio.machine.install(force=True)`.

## See also

- To learn each setting, configuration file, and scope, read [Configuration](configuration.md).
- To install the SDK, connect a client, and handle gateway errors, read [Python
  SDK](python-sdk.md).
- To build a client in another language, read [Build in any language](index.md#build-in-any-language).
