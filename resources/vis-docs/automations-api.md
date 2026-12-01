# Automations API

Create, change, and run [automations](automations.md) from your own program.

Each `client.routes` method sends one gateway request and returns the parsed JSON answer.

The examples use the [Python SDK](python-sdk.md). To call the gateway from another language, use
the [OpenAPI document](index.md#build-in-any-language).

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

[Install the SDK](python-sdk.md#install-the-sdk). Then set `VIS_GATEWAY_URL` and
`VIS_GATEWAY_TOKEN` as in [Connect to a gateway and run a
task](python-sdk.md#connect-to-a-gateway-and-run-a-task).

```python
import os

from blockether.vis import Client

with Client.gateway(os.environ["VIS_GATEWAY_URL"], token=os.environ["VIS_GATEWAY_TOKEN"]) as client:
    listing = client.routes.get_automations()
    print("Automations:", len(listing["automations"]))
```

The next examples are calls on this `client` inside the `with` block.

## Operations

`client.routes` has one method for each automation route of the gateway. Give a body or a query as
a `dict`.

| Task | Method |
|---|---|
| List automations | `client.routes.get_automations()` |
| Read one automation | `client.routes.get_automation(automation_id)` |
| Create an automation | `client.routes.post_automations(body=...)` |
| Change, pause or resume an automation | `client.routes.patch_automation(automation_id, body=...)` |
| Start a run now | `client.routes.post_automation_run(automation_id)` |
| Create a secret | `client.routes.post_automation_secrets(automation_id, body=...)` |
| List runs | `client.routes.get_automation_runs(query=...)` |
| Read one run | `client.routes.get_automation_run(run_id)` |
| Delete an automation | `client.routes.delete_automation(automation_id)` |
| Send a webhook | Any HTTP library, as in [Send a webhook](#send-a-webhook) |

## List and read automations

```python
listing = client.routes.get_automations()
for automation in listing["automations"]:
    print(automation["id"], automation["name"], automation["enabled"], automation["next_run_at"])

automation = client.routes.get_automation(automation_id)
print(automation["webhook"], automation["secrets"], automation["last_run"])
```

A field without a value is `None`.

The list contains `automations`. Each automation has the [parts](automations.md#how-automations-work)
that you set and these fields:

| Field | Value |
|---|---|
| `next_run_at` | The next scheduled time in milliseconds since 1970 UTC, when a schedule has one. |
| `webhook` | The `path` of the webhook address, for an automation with a webhook trigger. |
| `secrets` | Whether a `webhook` secret and a `callback` secret exist. It never contains a secret. |
| `last_run` | The newest run, when the automation has one. |
| `owner` | The extension that declares the automation, with `extension`, `key`, and `root`. The `root` is the project folder, or an empty text for a global extension. |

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

`enabled` and `push` are `True` when you do not send them.

The body needs `name`, `triggers`, `prompt`, and `target`. The answer is the new automation with
its `id`.

## Change or pause an automation

```python
client.routes.patch_automation(automation_id, body={"enabled": False})  # pause
client.routes.patch_automation(automation_id, body={"enabled": True})  # resume
client.routes.patch_automation(
    automation_id,
    body={"triggers": [{"kind": "cron", "expression": "30 7 * * 1-5", "timezone": "Europe/Warsaw"}]},
)
```

For an automation with an `owner`, any field other than `enabled` raises `GatewayError` with the
status `409` and the code `extension-owned`.

The body changes only the fields that it names. Vis replaces `triggers`, `target`, and `delivery` as
a whole, so send the full new value. The answer is the changed automation. To change an automation
with an `owner`, change the extension.

## Start a run

```python
run = client.routes.post_automation_run(automation_id)
print(run["id"], run["status"])
```

The answer is the new run with the trigger `manual`. A manual run waits in the same queue as a
webhook run.

## Create a secret

```python
created = client.routes.post_automation_secrets(automation_id, body={"kind": "webhook"})
webhook_secret = created["secret"]
```

The `kind` is `webhook` or `callback`. The answer is the only copy of the secret, so store it at
once. A new secret replaces the old secret immediately.

## Read runs

```python
runs = client.routes.get_automation_runs(query={"automation_id": automation_id, "status": "failed", "limit": 20})
for run in runs["runs"]:
    print(run["id"], run["trigger"], run["status"], run["error"])

run = client.routes.get_automation_run(run_id)
print(run["answer"])
```

The list starts with the newest run. Filter it by `automation_id`, `status`, and `session_id`.
`limit` is from 1 to 200, and the default is 50. A run has the fields of the `data` object in
[Receive callbacks](automations.md#receive-callbacks).

## Delete an automation

```python
deleted = client.routes.delete_automation(automation_id)
print(deleted["is_deleted"])
```

Vis deletes the automation and its runs. An automation with an `owner` comes back when its
extension loads again. To stop its runs, pause it.

## Handle errors

```python
from blockether.vis.errors import GatewayError

try:
    client.routes.get_automation("0b8e5d7c-1f2a-4c3b-8d9e-5a6f7b8c9d0e")
except GatewayError as error:
    print(error.status, error.code)  # 404 not-found
```

A failed request raises `GatewayError` with the HTTP `status` and the error `code`. The exception
does not contain the message of the gateway. A connection failure raises `TransportError`.

| Status | `code` | Meaning |
|---|---|---|
| `400` | `invalid-automation` | The body is not valid. The `message` names the problem. |
| `401` | `unauthorized` | The token is missing or not correct. |
| `404` | `not-found` | The automation or the run does not exist. |
| `409` | `automation-limit` | The gateway already has 256 automations. |
| `409` | `extension-owned` | An extension owns the automation. You can change only `enabled`. |

## Send a webhook

The webhook route is public, because the signature replaces the gateway token. This example sends a
`generic` request with the standard library:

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

[Check a delivery](automations.md#check-a-delivery) explains the answer.

## See also

- For triggers, targets, callbacks, and webhook signatures, read [Automations](automations.md).
- To declare an automation in an extension, read [Extension API](extension-api.md#automations).
- To install the SDK, connect a client, and handle gateway errors, read [Python SDK](python-sdk.md).
- To build a client in another language, read [Build in any language](index.md#build-in-any-language).
