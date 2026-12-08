# Automations API

Create, change, and run gateway [automations](automations.md) from code.

## Before you start

[Install the Python SDK](python-sdk.md#install-the-sdk). Set `VIS_GATEWAY_URL` and
`VIS_GATEWAY_TOKEN` to [connect](python-sdk.md#connect-to-a-gateway-and-run-a-task). Use [OpenAPI](index.md#build-in-any-language) for other languages.

```python
import os

from blockether.vis import Client

with Client.gateway(os.environ["VIS_GATEWAY_URL"], token=os.environ["VIS_GATEWAY_TOKEN"]) as client:
    listing = client.routes.get_automations()
    print("Automations:", len(listing["automations"]))
```

Run the remaining `client` examples inside the `with` block.

## Operations

Pass body or query as a `dict`. Each `client.routes` call sends one request and returns parsed JSON.

| Task | Method |
|---|---|
| List automations | `client.routes.get_automations()` |
| Read an automation | `client.routes.get_automation(automation_id)` |
| Create | `client.routes.post_automations(body=...)` |
| Change, pause, or resume | `client.routes.patch_automation(automation_id, body=...)` |
| Start a run | `client.routes.post_automation_run(automation_id)` |
| Create a secret | `client.routes.post_automation_secrets(automation_id, body=...)` |
| List runs | `client.routes.get_automation_runs(query=...)` |
| Read one run | `client.routes.get_automation_run(run_id)` |
| Delete | `client.routes.delete_automation(automation_id)` |
| Send a webhook | [Any HTTP library](#send-a-webhook) |

## List and read automations

```python
listing = client.routes.get_automations()
for automation in listing["automations"]:
    print(automation["id"], automation["name"], automation["enabled"], automation["next_run_at"])

automation = client.routes.get_automation(automation_id)
print(automation["webhook"], automation["secrets"], automation["last_run"])
```

The list returns `automations` with the [fields you set](automations.md#how-automations-work) and
the fields below. Missing values are `None`.

| Field | Value |
|---|---|
| `next_run_at` | Next scheduled time in milliseconds since 1970 UTC. |
| `webhook` | Webhook `path` if configured. |
| `secrets` | Whether `webhook` and `callback` secrets exist. Omits their values. |
| `last_run` | Newest run. |
| `owner` | Declaring `extension`, its `key`, and its `root`. `root` is the project folder or empty for a global extension. |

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

| Body | Fields |
|---|---|
| Required | `name`, `triggers`, `prompt`, `target` |
| Default to `True` | `enabled`, `delivery.push` |

The call returns the new automation with its `id`.

## Change or pause an automation

```python
client.routes.patch_automation(automation_id, body={"enabled": False})  # pause
client.routes.patch_automation(automation_id, body={"enabled": True})  # resume
client.routes.patch_automation(
    automation_id,
    body={"triggers": [{"kind": "cron", "expression": "30 7 * * 1-5", "timezone": "Europe/Warsaw"}]},
)
```

Vis changes only sent fields and returns the updated automation. Vis replaces `triggers`,
`target`, and `delivery` in full. Send the whole field.

## Start a run

```python
run = client.routes.post_automation_run(automation_id)
print(run["id"], run["status"])
```

Returns a new `manual` run. [Queue rules](automations.md#triggers)

## Create a secret

Set `kind` to `webhook` or `callback`. Save `secret` from the response. It appears once
and replaces the old one immediately.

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

| List rule | Value |
|---|---|
| Order | Newest first |
| Filters | `automation_id`, `status`, `session_id` |
| `limit` | 1 to 200, default 50 |
| Run fields | Same as callback [`data`](automations.md#receive-callbacks) |

## Delete an automation

```python
deleted = client.routes.delete_automation(automation_id)
print(deleted["is_deleted"])
```

Deletion includes runs. Pause an [extension automation](automations.md#automations-from-extensions)
to keep its runs.

## Handle errors

```python
from blockether.vis.errors import GatewayError

try:
    client.routes.get_automation("0b8e5d7c-1f2a-4c3b-8d9e-5a6f7b8c9d0e")
except GatewayError as error:
    print(error.status, error.code)  # 404 not-found
```

`GatewayError` exposes HTTP `status` and error `code` without the gateway message. Connection failures raise `TransportError`.

| Status | `code` | Meaning |
|---|---|---|
| `400` | `invalid-automation` | Invalid body. The gateway's `message` names the problem. |
| `401` | `unauthorized` | Missing or invalid token. |
| `404` | `not-found` | Missing automation or run. |
| `409` | `automation-limit` | Gateway has 256 automations. |
| `409` | `extension-owned` | You can change only `enabled`. Edit the extension to change other fields. |

## Send a webhook

The public route uses the trigger's authentication without a gateway token. Sign `generic`
requests with the Python standard library.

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

[Webhook responses](automations.md#check-a-delivery)
