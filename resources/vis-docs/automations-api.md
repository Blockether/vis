# Automations API

The Automations API lets your program create, change, and run [automations](automations.md) on a Vis
gateway. Each `client.routes` call sends one request and returns parsed JSON.

## When to use

- **A script must create the same automations on several gateways.** [Create an
  automation](#create-an-automation).
- **A deployment must pause a schedule and resume it later.** [Change or pause an
  automation](#change-or-pause-an-automation).
- **Your monitoring must find failed runs.** [Read runs](#read-runs) and filter them by status.
- **A test must start a run now or send a webhook.** [Start a run](#start-a-run) or [send a
  webhook](#send-a-webhook).

To learn what an automation does and how to create one in the app, read
[Automations](automations.md).

## Before you start

[Install the Python SDK](python-sdk.md#install-the-sdk). Set `VIS_GATEWAY_URL` and
`VIS_GATEWAY_TOKEN` as in
[Connect to a gateway and run a task](python-sdk.md#connect-to-a-gateway-and-run-a-task). For
another language, use the [OpenAPI document](index.md#build-in-any-language).

```python
import os

from blockether.vis import Client

with Client.gateway(os.environ["VIS_GATEWAY_URL"], token=os.environ["VIS_GATEWAY_TOKEN"]) as client:
    listing = client.routes.get_automations()
    print("Automations:", len(listing["automations"]))
```

Run the `client` examples inside the `with` block.

## Operations

Pass the body or query as a `dict`.

| Task | Method |
|---|---|
| List automations | `client.routes.get_automations()` |
| Read one automation | `client.routes.get_automation(automation_id)` |
| Create an automation | `client.routes.post_automations(body=...)` |
| Change, pause, or resume an automation | `client.routes.patch_automation(automation_id, body=...)` |
| Start a run now | `client.routes.post_automation_run(automation_id)` |
| Create a secret | `client.routes.post_automation_secrets(automation_id, body=...)` |
| List runs | `client.routes.get_automation_runs(query=...)` |
| Read one run | `client.routes.get_automation_run(run_id)` |
| Delete an automation | `client.routes.delete_automation(automation_id)` |
| Send a webhook | [Any HTTP library](#send-a-webhook) |

## List and read automations

```python
listing = client.routes.get_automations()
for automation in listing["automations"]:
    print(automation["id"], automation["name"], automation["enabled"], automation["next_run_at"])

automation = client.routes.get_automation(automation_id)
print(automation["webhook"], automation["secrets"], automation["last_run"])
```

The list response has an `automations` field. Each automation has the
[fields you set](automations.md#how-automations-work) and the fields in the table. A field without a
value is `None`.

| Field | Value |
|---|---|
| `next_run_at` | Next scheduled time, if any, in milliseconds since 1970 UTC. |
| `webhook` | The `path` of the webhook address when the automation has a webhook trigger. |
| `secrets` | Whether the `webhook` and `callback` secrets exist. Does not contain the secrets. |
| `last_run` | Newest run, if any. |
| `owner` | Declaring extension, with `extension`, `key`, and `root`. The `root` is the project folder or an empty string for a global extension. |

## Create an automation

```python
automation = client.routes.post_automations(
    body={
        "name": "Morning review list",
        "triggers": [{"kind": "cron", "expression": "0 8 * * 1-5", "timezone": "Europe/Warsaw"}],
        "prompt": "List the open pull requests that wait for a review. If there are none, answer [SILENT].",
        "target": {"mode": "temporary", "root": "/srv/projects/shop"},
        "delivery": {
            "push": True,
            "callback": {
                "url": "http://10.0.0.5:9000/vis-results",
                "events": ["run.completed", "run.failed"],
            },
        },
    }
)
automation_id = automation["id"]
```

The body requires `name`, `triggers`, `prompt`, and `target`. If you omit `enabled` or `push`, Vis
uses `True`. The response contains the new automation and its `id`.

## Change or pause an automation

For an automation with an `owner`, you can change only `enabled`. To change other fields, edit the
extension. A request to change another field raises `GatewayError` with status `409` and code
`extension-owned`.

```python
client.routes.patch_automation(automation_id, body={"enabled": False})  # pause
client.routes.patch_automation(automation_id, body={"enabled": True})  # resume
client.routes.patch_automation(
    automation_id,
    body={"triggers": [{"kind": "cron", "expression": "30 7 * * 1-5", "timezone": "Europe/Warsaw"}]},
)
```

Vis changes only the fields in the request and returns the updated automation. Send the full value
for each `triggers`, `target`, or `delivery` field you change, since Vis replaces those fields
rather than merging them.

## Start a run

```python
run = client.routes.post_automation_run(automation_id)
print(run["id"], run["status"])
```

Vis returns the new run with trigger `manual`. Manual and webhook runs share a queue. See
[trigger and queue rules](automations.md#triggers).

## Create a secret

Choose `webhook` or `callback` for `kind`. A new secret replaces the old one at once. Store the
`secret` from the response, since Vis does not return it again.

```python
created = client.routes.post_automation_secrets(automation_id, body={"kind": "webhook"})
webhook_secret = created["secret"]
```

## Read runs

```python
runs = client.routes.get_automation_runs(query={"automation_id": automation_id, "status": "failed", "limit": 20})
for run in runs["runs"]:
    print(run["id"], run["trigger"], run["status"], run["error"])

run = client.routes.get_automation_run(run_id)
print(run["answer"])
```

The list starts with the newest run. Filter by `automation_id`, `status`, and `session_id`. Set
`limit` from 1 to 200. The default is 50. A run has the same fields as callback
[`data`](automations.md#receive-callbacks).

## Delete an automation

Vis deletes the automation and its runs. To stop an extension automation without deleting its runs,
pause it. See
[what happens when the extension loads again](automations.md#automations-from-extensions).

```python
deleted = client.routes.delete_automation(automation_id)
print(deleted["is_deleted"])
```

## Handle errors

```python
from blockether.vis.errors import GatewayError

try:
    client.routes.get_automation("0b8e5d7c-1f2a-4c3b-8d9e-5a6f7b8c9d0e")
except GatewayError as error:
    print(error.status, error.code)  # 404 not-found
```

When the gateway rejects a request, the SDK raises `GatewayError` with the HTTP `status` and error
`code`, not the gateway message. A connection
failure raises `TransportError`.

| Status | `code` | Meaning |
|---|---|---|
| `400` | `invalid-automation` | Invalid body. The gateway's `message` names the problem. |
| `401` | `unauthorized` | Missing or invalid token. |
| `404` | `not-found` | Missing automation or run. |
| `409` | `automation-limit` | The gateway already has 256 automations. |
| `409` | `extension-owned` | An extension owns the automation. You can change only `enabled`. |

## Send a webhook

The webhook route is public and does not use a gateway token. Authenticate with the trigger's
configured method. This `generic` example signs the request with the Python standard library:

```python
import hashlib
import hmac
import json
import os
import time
import urllib.request

secret = os.environ["VIS_WEBHOOK_SECRET"].encode()
url = "https://gateway.example.com/v1/hooks/" + os.environ["VIS_AUTOMATION_ID"]
body = json.dumps({"type": "deploy", "environment": "production"}).encode()
timestamp = str(int(time.time()))
signature = hmac.new(secret, timestamp.encode() + b"." + body, hashlib.sha256).hexdigest()
request = urllib.request.Request(
    url,
    data=body,
    method="POST",
    headers={
        "content-type": "application/json",
        "X-Webhook-Timestamp": timestamp,
        "X-Webhook-Signature-V2": signature,
    },
)
with urllib.request.urlopen(request, timeout=10) as response:
    print(response.status, json.load(response))
```

See [how to check the response](automations.md#check-a-delivery).

## See also

- To choose triggers, targets, callbacks, or webhook signatures, read [Automations](automations.md).
- To declare an automation in an extension, read [Extension API](extension-api.md#automations).
- To install the SDK, connect a client, or handle gateway errors, read [Python SDK](python-sdk.md).
- To build a client in another language, read
  [Build in any language](index.md#build-in-any-language).
