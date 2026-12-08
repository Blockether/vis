# Automations

An automation runs a saved prompt without a chat message or extra setup. Schedule a daily
check, set a reminder, or start a review from a webhook.
[Automations API](automations-api.md) · [Follow a session](sessions.md)

## How automations work

| Field | What it sets |
|---|---|
| `name` | Name in lists and notifications, up to 128 characters. |
| `triggers` | One to eight [triggers](#triggers). |
| `prompt` | Task for each run, up to 16384 bytes. Webhooks can [fill in values](#use-the-payload-in-the-prompt). |
| `target` | [Session](#targets) for the run. |
| `delivery` | [Where results go](#runs-and-results). |
| `model` | Optional fixed `provider` and `model`. By default, Vis picks as for any turn. |
| `deliver_only` | Optional. Sends the prompt as the answer without calling a model, for example to forward webhook text to your phone. |
| `enabled` | Whether triggers start runs. On by default. |

### Triggers

| Trigger | When it starts | Example |
|---|---|---|
| `cron` | Five fields for minute, hour, day of month, month, and day of week. Uses the gateway's time zone unless you set `timezone`. | `{"kind": "cron", "expression": "0 8 * * 1-5", "timezone": "Europe/Warsaw"}` |
| `every` | At a fixed interval from creation, from 60 seconds to one year. | `{"kind": "every", "seconds": 3600}` |
| `once` | At one time, in milliseconds since 1970 UTC. | `{"kind": "once", "at": 1767254400000}` |
| `webhook` | On a [signed request](#start-a-run-from-a-webhook). One webhook trigger per automation. | `{"kind": "webhook", "signature": "github"}` |

Cron also takes `@hourly`, `@daily`, `@weekly`, `@monthly`, and `@yearly`. When clocks change,
it runs at the end of a gap or the first repeated time.

Vis skips schedules missed during downtime, except `once` runs up to one day late.
Each automation runs one task at a time. If a run is active, Vis skips scheduled starts with `overlap`.
Manual and webhook runs share 8 queue slots. Once full, new runs get `queue_full`.

### Targets

| `mode` | What a run does |
|---|---|
| `session` | Adds a turn to `session_id`. If missing, fails with `The target session does not exist.` |
| `new` | Keeps a new session per run. Set its project folder with `root` and sidebar group with `group_id`. |
| `temporary` | Deletes the new session after the run and keeps the answer in the run record. |
| `persistent` | Reuses the first run's session. If deleted, the next run creates another. Set its project folder with `root`. |

A run that asks for input fails with `The run asked for input. An automation cannot answer questions.`

### Runs and results

Except with `temporary`, answers appear as session turns. Find the last 200 runs under
[**Runs**](#manage-automations) or [read them from code](automations-api.md#read-runs).

| Delivery | Behavior |
|---|---|
| Push | On by default. The phone app notifies you for each run Vis doesn't skip. |
| [Callback](#receive-callbacks) | Sends run events to your address. |
| Answer starts with `[SILENT]` | Keeps the answer and suppresses push and callbacks for a completed run. Failures still report. Ask for this prefix when nothing changes. |

| Status | Meaning |
|---|---|
| `queued` | Waiting. |
| `running` | Started. |
| `completed` | Finished with an answer. |
| `failed` | Stopped with an error. |
| `cancelled` | Its turn was cancelled. |
| `skipped` | Never started. Reason is `overlap` or `queue_full`. |
| `unknown` | Gateway stopped before the run finished. |

## Keep automations running

Schedules and webhooks need a running gateway. If your computer sleeps,
[run it on a server](gateway-service.md).

## Create an automation

Use the app or [API](automations-api.md#create-an-automation). The TUI only manages existing
automations. Chat has no automation controls.

1. In **Settings**, open the machine and select **+** under **Automations**.
2. Set the trigger, time, task, target, and delivery, one step at a time.
3. Check **Review** and select **Create automation**.

To edit, open the automation and select **Edit**, then **Change** on the step in **Review**.

### Add payload filters in the app

Open **Payload filters → Add filter** on a webhook trigger. Enter a dot path such as
`pull_request.base.ref`, choose a test, and enter a value.

| Test | Value |
|---|---|
| **Equals** | Reads `12`, `true`, `false`, and `null` as JSON. Quote text, as in `"12"`. |
| **Contains** | Text to find. |
| **Is one of** | Comma-separated values, such as `main, develop`. Same JSON rules as **Equals**. |

Use the trash button to remove a filter. [Matching rules](#filter-events)

## Manage automations

In the TUI palette, open **Automations**. In the app, open the machine in **Settings**.
**Automations** appears if the machine answers the automations request. Select an automation.

| Control | Effect |
|---|---|
| **Details** | Shows automation settings. The app shows triggers, next run, target, delivery, webhook address, and recent runs. |
| **Run now** | Starts a manual run. |
| **Pause** or **Resume** | Stops or restarts triggers. |
| **Runs** | Shows recent runs. |
| **Delete** | Deletes the automation and its runs. |
| **Create webhook secret** or **Create callback secret** | Available with a webhook or callback, respectively. |
| **Replace webhook secret** or **Replace callback secret** | Invalidates the old secret at once. Update the other service right away. |

[Extension automations](#automations-from-extensions) have no **Edit** control.

## Manage automations from the command line

`vis-agent automations` starts the local gateway if needed. Use a full ID or unique prefix from `list`.

```bash
vis-agent automations list                     # automations, their state and next run
vis-agent automations show 9f2c1a44            # the parts of one automation
vis-agent automations create morning-review.json
vis-agent automations run 9f2c1a44             # start a run now
vis-agent automations pause 9f2c1a44           # stop the triggers
vis-agent automations resume 9f2c1a44
vis-agent automations delete 9f2c1a44          # also deletes its runs
```

`create` reads one [JSON automation](automations-api.md#create-an-automation) from a file or stdin with `-`.

| Matches by `name` among automations without an owner | Result |
|---|---|
| None | Creates one and prints `Created <ID>`. |
| One | Updates it and prints `Updated <ID>`. |
| Two or more | Stops and lists matches. |

Use `--json` with `list` or `show` for gateway JSON. Errors go to stderr with exit status 2.

## Automations from extensions

An [extension automation](extension-api.md#automations) runs a Python function without a
provider request or tokens, for example to sync every hour. Its description is the task. The declaration picks a
`temporary` or `persistent` session in the project folder.

Add only trusted projects. Vis loads their extensions in the background on add. After startup,
it loads global and project extensions in the background, including archived projects.
Vis registers each declared automation when its extension loads.

The app and TUI show **From extension**, its name, and the automation key. Edit the extension
to change it. The usual run, pause, resume, and delete controls still apply.

| Change | Effect |
|---|---|
| Pause | Stays paused across loads. |
| Delete | Deletes the automation and runs. The next load adds it again. Pause to stop runs. |
| Remove the declaration | Deletes the automation at the next load. |
| Remove the extension or delete its project | Deletes its automations and runs. |
| Extension file fails to load | Keeps automations and runs. |
| Archive the project | Automations keep running. Pause to stop runs. |
| Move the project | Automations move with it. |

| Function result | Run result |
|---|---|
| `None` | Completes without an answer or notification, as with `[SILENT]`. |
| Text or `slash.ok(...)` | Completes with that answer. |
| `slash.error(...)` or exception | Fails with the error text. |
| Question or form | Fails at once. |
| Over 180 minutes | Fails and starts the next queued run. |

## Receive callbacks

Add an `http` or `https` delivery URL. Vis sends a JSON `POST` per run event.

```json
{
  "type": "run.completed",
  "timestamp": 1767254460000,
  "data": {
    "id": "6f1c2a90-4b7e-4d2f-9a51-3c8e0b7d4e21",
    "automation_id": "0b8e5d7c-1f2a-4c3b-8d9e-5a6f7b8c9d0e",
    "automation_name": "Morning review list",
    "trigger": "cron",
    "status": "completed",
    "reason": null,
    "scheduled_at": 1767254400000,
    "created_at": 1767254400000,
    "started_at": 1767254400150,
    "finished_at": 1767254460000,
    "session_id": "c3d4e5f6-0718-4a9b-8c7d-6e5f4a3b2c1d",
    "turn_id": "9a8b7c6d-5e4f-4a3b-9c2d-1e0f9a8b7c6d",
    "answer": "Three pull requests wait for a review.",
    "error": null,
    "is_silent": false
  }
}
```

| Option | Behavior |
|---|---|
| `events` | Filters `type`. By default, sends all five: `run.completed`, `run.failed`, `run.cancelled`, `run.skipped`, `run.unknown`. |
| [Callback secret](#manage-automations) | Unsigned by default. Signed requests use [Standard Webhooks](https://www.standardwebhooks.com/) headers `webhook-id`, `webhook-timestamp`, and `webhook-signature`. Verify against the original body. |

```python
import base64
import hashlib
import hmac


def is_from_vis(secret: str, headers: dict[str, str], body: bytes) -> bool:
    """Check the Standard Webhooks signature of one Vis callback."""
    key = base64.b64decode(secret.removeprefix("whsec_"))
    signed = f"{headers['webhook-id']}.{headers['webhook-timestamp']}.".encode() + body
    digest = hmac.new(key, signed, hashlib.sha256).digest()
    expected = "v1," + base64.b64encode(digest).decode()
    return any(hmac.compare_digest(expected, item) for item in headers["webhook-signature"].split())
```

Return `2xx` within 10 seconds. Vis retries failures after 30 seconds, 2 minutes, 10 minutes,
1 hour, and 6 hours. Retry attempts share a `webhook-id`. Use it to drop repeats.

## Start a run from a webhook

The sender must reach the gateway. If it can't reach your laptop, [use a server](gateway-service.md).

1. [Create an automation](#create-an-automation) with a **Webhook** trigger. Pick the sender's
   signature and events, such as `pull_request`. Narrow them with [payload filters](#add-payload-filters-in-the-app).
2. Select [**Create webhook secret**](#manage-automations) and copy the secret. Vis shows it once.
3. Copy **Webhook address** from the app. It adds `/v1/hooks/<automation-id>` to the gateway address.
4. Set the address, `application/json` content type, and secret in the sender.

### Signatures

| `signature` | What Vis checks | Senders |
|---|---|---|
| `github` | `X-Hub-Signature-256` with `sha256=` and a hex HMAC-SHA256 of the body. Uses the whole secret. | GitHub |
| `standard` | Standard Webhooks headers `webhook-id`, `webhook-timestamp`, and `webhook-signature`. Decodes base64 after `whsec_` for the key. | Standard Webhooks senders |
| `generic` | `X-Webhook-Timestamp` and `X-Webhook-Signature-V2` with a hex HMAC-SHA256 of `<timestamp>.<body>`. Uses the whole secret. | Scripts |
| `token` | Secret in `X-Gitlab-Token`, `X-Webhook-Token`, or `Authorization: Bearer`. | GitLab and senders without signatures |

For `standard` and `generic`, send timestamps in seconds within 300 seconds of the gateway clock.
[Signing example](automations-api.md#send-a-webhook)

### Filter events

```json
{
  "kind": "webhook",
  "signature": "github",
  "events": ["pull_request.opened", "pull_request.synchronize"],
  "filters": [
    {"field": "pull_request.base.ref", "equals": "main"},
    {"field": "pull_request.draft", "equals": false}
  ]
}
```

| Key | Match rules |
|---|---|
| `events` | Empty accepts any event. Vis checks `X-GitHub-Event`, `X-Gitlab-Event`, or `X-Webhook-Event`. With no header, it reads `type`, `event_type`, or `object_kind` from the body. Match just the name or append `action` after a dot, as in `pull_request.opened`. |
| `filters` | All must pass. Test each `field` with `equals`, `contains`, or `in`. Paths can reach array items, as in `commits.0.id`. |

### Use the payload in the prompt

```text
Review pull request {pull_request.number}: {pull_request.title}. The diff is at {pull_request.diff_url}.
```

Use `{dot.path}` for a field or `{__raw__}` for the body. Missing paths stay as written.
Values stop at 4000 bytes. The agent treats them as untrusted prompt data. They fill only the prompt, with no control over
target, model, or tool.

### Check a delivery

| Answer | Meaning |
|---|---|
| `202` and `"status": "accepted"` | Queued the run named by `run_id`. |
| `202` and `"status": "ignored"` | No run. `reason` is `disabled`, `event`, or `filter`. |
| `200` and `"status": "duplicate"` | Already received. |
| `401` | Missing secret or invalid signature or timestamp. |
| `404` | Missing automation or webhook trigger. |
| `413` | Body exceeds 1 MiB. |
| `429` | More than 30 valid requests for this automation in one minute. Failed signature checks are excluded. |

Vis drops repeats by delivery ID from `X-GitHub-Delivery`, `webhook-id`, `X-Gitlab-Event-UUID`,
`Idempotency-Key`, or `X-Request-Id`.

## Limits

| Limit | Value |
|---|---|
| Automations per gateway | 256 |
| Triggers per automation | 8 |
| Prompt size | 16384 bytes |
| Shortest `every` interval | 60 seconds |
| Runs kept per automation | 200 |
| Concurrent runs | 4 |
| Queued runs per automation | 8 |
| Webhook body | 1 MiB |
| Webhook requests per automation | 30 per minute |
| Webhook timestamp window | 300 seconds |
| Payload value in a prompt | 4000 bytes |
| Callback attempts | 6 with a 10-second timeout each |
| Extension run | 180 minutes |
