# Forms and user input

`hitl.ask` opens a form in the TUI or Companion and pauses Python until it gets an answer.

## Before you start

Bind a session with an available TUI or Companion client. Call from an extension tool or gateway script.
For local tests, bind `testing.LocalBackend` and set `answer_with` first.

## Ask and handle cancellation

Call your own `deploy` function only after the user submits.

```python
import logging
from blockether.vis import hitl, ui

log = logging.getLogger(__name__)
answer = hitl.ask(
    "Deploy",
    ui.select("env", ["staging", "prod"], label="Target", is_required=True),
    ui.multiline("notes", label="Release notes"),
    ui.password("token", label="Deploy token"),
    description="Pick a target",
    timeout_ms=120000,
)

if answer:
    deploy(answer["env"], answer.reveal("token"))
else:
    log.info("Deploy skipped: %s", answer.reason)
```

The TUI masks the token. Forms from tools show the tool name.

[![Terminal form with Target, Release notes, and a masked token](assets/screenshots/ask.png)](assets/screenshots/ask.png)

| Option | Meaning |
|---|---|
| `description` | Markdown under the title. |
| `submit_label`, `cancel_label` | Button labels. |
| `is_cancellable` | `False` hides Cancel. |
| `timeout_ms` | 5 minutes by default. `0` waits for submit or cancel. |

Use snake_case keys. Errors give the correct spelling for camelCase or kebab-case
and name unknown keys.

## The answer

| Attribute or type | Meaning |
|---|---|
| `Answer` | Truthy on submit. |
| `answer.values` | All values including defaults. Read one with `answer["env"]`. |
| `answer.reason` | If the answer is false, `cancelled`, `timeout`, `undeliverable`, or another host reason. |
| `password` and `otp` | Return opaque `vis-secret:` handles. Only handles reach transcripts, logs, and the model. |
| `answer.reveal(name)` or `secrets.reveal(handle)` | Reads the secret in the current process. Keep the value out of output and logs. |
| `secrets.forget(handle)` | Deletes the stored secret. |

| Situation | What Vis does |
|---|---|
| No client can show the form | Logs an error and returns `undeliverable` at once. |
| Extension automation | Returns `undeliverable` at once. |
| Subagent asks | Names it in the leader's form and returns the answer to the subagent's call. |

## Fields

| Key | Meaning |
|---|---|
| `name` or `id` | Key in `answer.values`. |
| `label`, `description` | Label above the input, optional description below the label. |
| `placeholder`, `default`, `is_required`, `min_length`, `max_length`, `validate` | Common keys. A required field rejects blank submissions from forms and HTTP. |
| `options` for `select` | Use a string or `{"value": ..., "label": ...}` if the label differs. Vis rejects values outside the options. |

| `type` | Answers with | Notes |
|---|---|---|
| `plaintext` | String | Default. |
| `password` | Secret handle | [Masks input](components.md#password) with dots. |
| `multiline` | String | |
| `select` | One value or a list in option order with `is_multiple=True` | List can be empty unless required. |
| `toggle` | One value or a list with `is_multiple=True` | [Joined options](components.md#toggle) stay visible. |
| `checkbox` | `true` or `false` | [Required checkbox](components.md#checkbox) must be ticked. |
| `range` | Number | [Defaults](components.md#inputs) set `min`, `max`, and `step`. Vis rejects out-of-range values. |
| `datetime` | String | [Formats](components.md#datetime) apply to the value, `min`, and `max`. |
| `otp` | Secret handle | Digits only, one box per digit. Set `min_length` and `max_length`. Defaults to 6 digits, up to 12. |

## Layout

[Flex](components.md#flex) puts fields side by side, [Grid](components.md#grid) makes equal
columns, and [Section](components.md#section) groups fields under a title.

```python
form = ui.section(
    ui.paragraph("Staging does not send on-call alerts."),
    ui.flex(
        ui.select("env", [ui.select.option("staging", "Staging"), ui.select.option("prod")],
                      label="Environment", is_required=True),
        ui.slider("canary", label="Canary %", min=0, max=100, step=5, default=10),
        direction="row", is_wrapping=True, gap="sm",
    ),
    ui.checkbox("ack", label="I read the runbook", is_required=True),
    ui.password("token", label="Deploy token", is_required=True),
    label="Target",
)

answer = hitl.ask("Deploy", form, submit_label="Deploy")
```

| Form or view behavior | Rule |
|---|---|
| `answer.values` | Maps unique field names to values regardless of [layout](components.md#layout). |
| Keys | Layouts reject `default`, `options`, and `validate`. Fields reject `children` and `direction`. |
| Headings and paragraphs | Outside the focus order and answer. |
| Form | Has its own submit button. Can show [status, tables, or cards](components.md) above inputs. Rejects `dialog` or `menu` at any depth. |
| [Live view](live-views.md) | Supports dialogs and menus, shows progress, and can [collect input](live-views.md#collect-input-in-a-view). |

## Validation

Set `validate` to one function or a list. On submit, Vis runs validators in order and shows the first error per field.
Pass the coerced value as the first positional parameter and optionally all answers as the second.
Import `re` and supply `is_free` to return `None` for an available slug or an error string.

```python
def a_slug(text):
    if not re.fullmatch(r"[a-z][a-z0-9-]*", text):
        return "lowercase, digits and dashes"


answer = hitl.ask(
    "Sign up",
    ui.plaintext("slug", label="Project", validate=[a_slug, is_free]),
    ui.password("pass", label="Password",
                 validate=lambda text: "at least 12 characters" if len(text) < 12 else None),
    ui.password("again", label="Repeat it",
                 validate=lambda text, values:
                     None if text == values["pass"] else "the two do not match"),
)
```

| Result or case | What Vis does |
|---|---|
| `None` or `True` | Accepts the value. |
| Error string | Shows it in the form. |
| Wrong signature or non-function such as a regex string | Rejects the request at build time. |
| `False` | Shows `is not valid`. |
| Exception | Shows `could not be validated: <exception>`. |
| Blank answer | Skips validation. Set `is_required` to reject it. |
