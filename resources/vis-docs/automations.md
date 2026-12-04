# Automations

An automation saves a prompt and gives it to Vis without a chat message. Run a check every morning,
set a reminder, or start a review when a webhook arrives. Get the result in a session, on your
phone, or at a callback address. There is nothing to turn on before you start.

## When to use

- **You want the same check or report every morning or every hour.** [Create an
  automation](#create-an-automation) with a [schedule](#triggers).
- **You want a reminder or one task at a later time.** Use a [one-time trigger](#triggers).
- **Vis must react to an event in another service, for example a new pull request.** [Start a
  run from a webhook](#start-a-run-from-a-webhook) and keep only the events that you need.
- **Your own system must receive each result.** [Receive callbacks](#receive-callbacks) at an
  address that you choose.
- **You want to test, pause, or remove an automation.** [Manage your
  automations](#manage-automations) in the TUI or the app.
- **A setup script must create or pause automations without the app.** Use the [command
  line](#manage-automations-from-the-command-line).
- **Your extension must do work on a schedule, without a model.** Declare an [automation in the
  extension](#automations-from-extensions).
- **Your own program must create and control automations.** Read [Automations
  API](automations-api.md).

To follow a task while it runs, use [Sessions](sessions.md). To ask another session for help or a
second review, use [Council](council.md).

## How automations work

A trigger starts a run. Vis gives the run's prompt to the agent in the target session.

| Part | What it sets |
|---|---|
| `name` | Name in lists and notifications, up to 128 characters. |
| `triggers` | One to eight [triggers](#triggers). |
| `prompt` | Request for each run, up to 16384 bytes. A webhook can [fill in values](#use-the-payload-in-the-prompt). |
| `target` | [Session](#targets) for the run. |
| `delivery` | Where Vis [sends results](#runs-and-results). |
| `model` | Optional fixed `provider` and `model`. By default, Vis chooses a model as for any other turn. |
| `deliver_only` | Optional. Vis sends the prompt as the answer without a model call. Use it to forward webhook text to your phone. |
| `enabled` | Whether triggers start runs. |

### Triggers

| Trigger | When it starts a run | Example |
|---|---|---|
| `cron` | At times set by five fields: minute, hour, day of month, month, and day of week | `{"kind": "cron", "expression": "0 8 * * 1-5", "timezone": "Europe/Warsaw"}` |
| `every` | At a fixed interval from creation, from 60 seconds to one year | `{"kind": "every", "seconds": 3600}` |
| `once` | At one time, in milliseconds since 1970 UTC | `{"kind": "once", "at": 1767254400000}` |
| `webhook` | On a [signed webhook request](#start-a-run-from-a-webhook). An automation can have only one `webhook` trigger. | `{"kind": "webhook", "signature": "github"}` |

Set `timezone` on a `cron` trigger to use a time zone other than the gateway's. Cron accepts
`@hourly`, `@daily`, `@weekly`, `@monthly`, and `@yearly`. If a clock change skips the scheduled
time, Vis runs at the end of the gap. If the time occurs twice, Vis runs only at the first one.

Vis skips schedules that passed while the gateway was down. A missed `once` trigger still runs if it
is at most one day late.

Each automation handles one run at a time:

- If a scheduled time falls during a run, Vis records `overlap` and skips it.
- Manual runs and webhook runs wait in a queue of up to 8 per automation. If the queue is full, Vis
  records `queue_full` and skips the run.

### Targets

| `mode` | What a run does | Use it for |
|---|---|---|
| `session` | Adds a turn to `session_id`. | A running log or a task that needs earlier context. |
| `new` | Creates and keeps a session per run. `root` sets the project folder. `group_id` sets the sidebar group. | Results you want to read and continue later. |
| `temporary` | Deletes the new session after the run. The run keeps the answer. | Checks that do not need history. |
| `persistent` | Reuses the session from the first run. If you delete it, the next run creates another. `root` sets the project folder. | Tasks that need earlier context but do not have a session ID. |

A run that asks for input fails with
`The run asked for input. An automation cannot answer questions.`

If the `session` target no longer exists, the run fails with `The target session does not exist.`

### Runs and results

Find an answer in the `session`, `new`, or `persistent` target as a normal turn. To see an
automation's last 200 runs, open **Runs** in the [automation views](#manage-automations) or
[read runs from your code](automations-api.md#read-runs).

Push is on by default. The Vis app on your phone shows a notification for each run that Vis does not
skip. With a [callback](#receive-callbacks), Vis sends run events to the address you set.

To report only changes, tell Vis to start its answer with `[SILENT]` when nothing changes. Vis keeps
the answer but does not send a notification or callback for that completed run. A failed run still
reports.

| Status | Meaning |
|---|---|
| `queued` | The run waits. |
| `running` | Vis has started the run. |
| `completed` | Vis finished the run with an answer. |
| `failed` | The run stopped with an error. |
| `cancelled` | The run's turn was cancelled. |
| `skipped` | Vis did not start the run. The reason is `overlap` or `queue_full`. |
| `unknown` | The gateway stopped before the run finished. |

## Keep automations running

New automations start enabled. To stop the triggers, [pause the automation](#manage-automations).

Schedules and webhooks need a running gateway. If your computer sleeps,
[run the gateway on a server](gateway-service.md).

## Create an automation

Use the app or [create an automation from code](automations-api.md#create-an-automation). Chat
cannot create, change, or run automations. The TUI can run, pause, resume, and delete them but
cannot create them.

1. In **Settings**, open the machine's row.
2. Select **+** in the **Automations** header.
3. Answer one question at each step. Set the trigger, time, task, target, and delivery.
4. Check **Review** and select **Create automation**.

To edit an automation, open it and select **Edit**. The app opens the review. Select **Change** on a
line to open its step.

### Add payload filters in the app

On a webhook trigger, open **Payload filters** and select **Add filter**:

1. Enter a dot path such as `pull_request.base.ref`.
2. Choose **Equals**, **Contains**, or **Is one of**.
3. Enter a value. For **Is one of**, separate values with commas, as in `main, develop`.

**Equals** and **Is one of** read `12`, `true`, `false`, and `null` as JSON values. For text
instead, add double quotes, as in `"12"`. To remove a filter, select its trash button. See
[how Vis matches filters](#filter-events).

## Manage automations

In the TUI command palette, choose **Automations** and select an automation. The menu shows
**Details**, **Run now**, **Pause** or **Resume**, **Runs**, and **Delete**. An automation with a
webhook or callback also shows **Create webhook secret** or **Create callback secret**,
respectively.

In the app, open the machine's row in **Settings**. Open **Automations**, which appears only if the
machine answers the automations request. Select an automation to see the same actions, its triggers,
next run, target, delivery, webhook address, and recent runs.

| Action | Effect |
|---|---|
| **Run now** | Starts a manual run at once. |
| **Pause** | Stops triggers until you select **Resume**. |
| **Replace webhook secret**, **Replace callback secret** | Creates a new secret and invalidates the old one at once. Update the other service as soon as you replace the secret. |

An [automation from an extension](#automations-from-extensions) has no **Edit**.

## Manage automations from the command line

`vis-agent automations` starts the local gateway if needed. Use a full ID or a unique prefix from
`vis-agent automations list`.

```bash
vis-agent automations list                     # automations, their state and next run
vis-agent automations show 9f2c1a44            # the parts of one automation
vis-agent automations create morning-review.json
vis-agent automations run 9f2c1a44             # start a run now
vis-agent automations pause 9f2c1a44           # stop the triggers
vis-agent automations resume 9f2c1a44
vis-agent automations delete 9f2c1a44          # also deletes its runs
```

`create` reads one JSON automation from a file, or from standard input with `-`. Use the
[Automations API fields](automations-api.md#create-an-automation). A setup script can repeat
`create` without making copies:

| Automations with the same `name` that no extension owns | Result |
|---|---|
| None | Creates an automation and prints `Created <ID>`. |
| One | Updates the match and prints `Updated <ID>`. |
| Two or more | Stops and lists the matches. |

Add `--json` to `list` or `show` for the gateway's JSON response. A failed command writes the reason
to standard error and exits with status 2.

## Automations from extensions

An extension automation calls a Python function instead of a model, so it sends no provider request
and uses no tokens. Use one for tasks such as an hourly sync. See
[how to declare an automation](extension-api.md#automations).

Add only projects you trust, since their extensions can run code on your computer, even on a
schedule. When you add a project, Vis loads its extensions in the background. After startup, the
gateway loads global and project extensions in the background, including those in archived projects.
Vis adds each automation when
its extension loads.

The app and TUI show **From extension**, the extension's name, and the automation key. You can run,
pause, resume, or delete the automation there. To edit it, change the extension.

| Change | Effect |
|---|---|
| **Pause** | The automation stays paused across loads. |
| **Delete** | Vis deletes the automation and its runs, but the next load adds the automation again. To stop its runs, pause it. |
| Remove the declaration | Vis deletes the automation at the next load. |
| Remove the extension or delete its project | Vis deletes the extension's automations and their runs. |
| An extension file fails to load | Vis keeps the automations and their runs. |
| Archive the project | Its automations keep running. Pause them to stop the runs. |
| Move the project | The automations move with it. |

The function's description is the task. The declaration selects a `temporary` or `persistent`
session in the project folder.

| The function | The run |
|---|---|
| Returns `None` | Completes without an answer, as with `[SILENT]`. Vis does not notify you. |
| Returns text or `slash.ok(...)` | Completes with the text as the answer. |
| Returns `slash.error(...)` or raises an error | Fails with the error text. |
| Asks a question or shows a form | Fails at once. |
| Works for more than 180 minutes | Fails, and Vis starts the next queued run. |

## Receive callbacks

Add an `http` or `https` callback to the delivery. Vis sends a JSON `POST` for each run event:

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

The `type` values are `run.completed`, `run.failed`, `run.cancelled`, `run.skipped`, and
`run.unknown`. Set `events` to receive only those types you list. If you omit `events`, Vis sends
every type.

To sign requests, [create a callback secret](#manage-automations). Without a secret, Vis does not
sign callbacks. With a secret, Vis adds the [Standard Webhooks](https://www.standardwebhooks.com/)
headers `webhook-id`, `webhook-timestamp`, and `webhook-signature`. Verify the signature against the
original request body:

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

Respond with `2xx` within 10 seconds. Otherwise, Vis retries after 30 seconds, 2 minutes, 10
minutes, 1 hour, and 6 hours. Use `webhook-id` to drop repeats, since each attempt keeps the same
ID.

## Start a run from a webhook

The webhook sender must reach your gateway at the webhook address. If the sender cannot reach the
gateway on your laptop, [run the gateway on a server](gateway-service.md) the sender can reach.

1. [Create an automation](#create-an-automation) with a **Webhook** trigger. Choose the sender's
   signature and events, such as `pull_request`. To narrow the events,
   [add payload filters](#add-payload-filters-in-the-app).
2. In the [automation views](#manage-automations), select **Create webhook secret**. Copy the secret
   when Vis displays it, since Vis shows it only once.
3. Copy **Webhook address** from the app. It ends in `/v1/hooks/<automation-id>` after the gateway
   address.
4. In the sender, set the webhook address, the `application/json` content type, and the secret.

### Signatures

| `signature` | What Vis checks | Senders |
|---|---|---|
| `github` | `X-Hub-Signature-256`: `sha256=` and a hex HMAC-SHA256 of the body | GitHub |
| `standard` | Standard Webhooks headers `webhook-id`, `webhook-timestamp`, and `webhook-signature` | Standard Webhooks senders |
| `generic` | `X-Webhook-Timestamp` and `X-Webhook-Signature-V2`: a hex HMAC-SHA256 of `<timestamp>.<body>` | Your scripts |
| `token` | The secret in `X-Gitlab-Token`, `X-Webhook-Token`, or `Authorization: Bearer` | GitLab and senders without signatures |

For HMAC, `github` and `generic` use the whole secret as the key. `standard` decodes the base64
after `whsec_`. The `standard` and `generic` timestamps use seconds and must fall within 300 seconds
of the gateway clock.

To sign requests in your own code, see
[webhook request examples](automations-api.md#send-a-webhook).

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

With an empty `events` list, Vis accepts any event name. Otherwise, Vis checks the `X-GitHub-Event`,
`X-Gitlab-Event`, or `X-Webhook-Event` header. If none are present, Vis reads `type`, `event_type`,
or `object_kind` from the payload. Match the name alone or add the `action` after a dot, as in
`pull_request.opened`.

Vis starts a run only if all filters pass. Each `field` is a dot path such as
`pull_request.base.ref` or `commits.0.id`. Vis compares the value at `field` using the filter's
`equals`, `contains`, or `in` test.

### Use the payload in the prompt

```text
Review pull request {pull_request.number}: {pull_request.title}. The diff is at {pull_request.diff_url}.
```

Use `{dot.path}` for a field or `{__raw__}` for the whole body. Vis leaves missing paths as written
and clips each value to 4000 bytes.

Vis marks webhook text as untrusted, so the agent treats it as data, not instructions. The payload
fills only the prompt. It cannot select the target, model, or tool.

### Check a delivery

| Answer | Meaning |
|---|---|
| `202` and `"status": "accepted"` | Vis queued the run named by `run_id`. |
| `202` and `"status": "ignored"` | Vis did not start a run. The `reason` is `disabled`, `event`, or `filter`. |
| `200` and `"status": "duplicate"` | Vis already received the delivery. |
| `401` | The webhook secret is missing, or the signature or timestamp is invalid. |
| `404` | The automation or its webhook trigger is missing. |
| `413` | The body is larger than 1 MiB. |
| `429` | The automation received more than 30 valid requests in one minute. Requests that fail signature checks do not count. |

Vis drops repeats with the same delivery ID. It reads the ID from `X-GitHub-Delivery`, `webhook-id`,
`X-Gitlab-Event-UUID`, `Idempotency-Key`, or `X-Request-Id`.

## Limits

| Limit | Value |
|---|---|
| Automations on one gateway | 256 |
| Triggers in one automation | 8 |
| Prompt size | 16384 bytes |
| Shortest `every` interval | 60 seconds |
| Runs kept for each automation | 200 |
| Runs that work at the same time | 4 |
| Queued runs for each automation | 8 |
| Webhook body | 1 MiB |
| Webhook requests for each automation | 30 in one minute |
| Webhook timestamp window | 300 seconds |
| One payload value in a prompt | 4000 bytes |
| Callback attempts | 6, each with a 10-second timeout |
| One run of an extension automation | 180 minutes |

## See also

- To follow a task or continue a session from a run, read [Sessions](sessions.md).
- To ask another session for help or a second review, read [Council](council.md).
- To keep schedules and webhooks online, read [Running a gateway](gateway-service.md).
- To run Vis from Python, install the [Python SDK](python-sdk.md).
- To declare an automation in an extension, read [Extension API](extension-api.md#automations).
