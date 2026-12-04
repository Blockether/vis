# Forms and user input

A form asks the user for a choice, a password or token, or a confirmation before your Python code
continues.
`hitl.ask` shows the form in the terminal or Companion and waits for an answer.

## When to use

- **A tool is about to do something that needs the approval of a person**, such as a deployment.
  [Ask for confirmation](#ask-and-handle-cancellation) and stop if the person cancels.
- **The tool needs a token or a one-time code that must not appear in the conversation.** A
  `password` or `otp` field returns [a handle, not the value](#the-answer).
- **Only a person can make the choice**, such as the environment for a deployment. Offer the
  options as [fields](#fields).
- **The input must be valid before the tool continues.** Add [validation](#validation) that
  refuses a bad value with a message.

To show progress and ask no question, use a [live view](live-views.md). A live view can also
[collect input](live-views.md#collect-input-in-a-view) while work runs.

## Before you start

Bind a session with an available TUI or Companion client. Call `hitl.ask` from an extension tool
or a script connected to a gateway. To test without a gateway, bind `testing.LocalBackend` and
supply an answer with `answer_with` before you call the tool.

## Ask and handle cancellation

In a tool with its own `deploy` function, call `hitl.ask` before you deploy. Proceed only if the
person submits the form:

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

The terminal opens the form with the token masked. For a tool call, the form also names the tool.

[![Vis terminal form with Target, Release notes and a masked Deploy token field](assets/screenshots/ask.png)](assets/screenshots/ask.png)

| Option | Meaning |
| --- | --- |
| `description` | Markdown under the title. |
| `submit_label`, `cancel_label` | Button labels. |
| `is_cancellable` | `False` removes the cancel button. |
| `timeout_ms` | Defaults to 5 minutes. `0` waits until the person submits or cancels. |

Use snake_case strings for keys, such as `timeout_ms`. If you use camelCase or kebab-case, Vis gives the correct
spelling in the error. An unknown key appears by name in the error.

## The answer

An `Answer` is truthy if the person submits the form. Otherwise, check `answer.reason`:

| Attribute | Meaning |
| --- | --- |
| `answer.values` | All field values, including defaults. `answer["env"]` reads one field. |
| `answer.reason` | `cancelled`, `timeout`, `undeliverable`, or another reason from the host, when the answer is false. |
| `answer.reveal(name)` | Resolves a secret handle in the current process. |

A `password` or `otp` field returns an opaque `vis-secret:` handle. The transcript, logs, and model
get only the handle. Read the value with `answer.reveal(name)` or `secrets.reveal(handle)`.
`secrets.forget(handle)` removes the value. Do not print or log the value.

| Situation | What Vis does |
| --- | --- |
| No client can show the form | Logs an error and returns `undeliverable` immediately. |
| Extension automation run | Returns `undeliverable` immediately because the session cannot ask a person. |
| Subagent asks | Shows the form in the leader's session, where the person watches. Names the subagent and sends the answer back to its call. |

## Fields

`name` is the key in `answer.values`, and `id` is an alias for `name`. The form shows `label` above
the input and the optional `description` under the label.

| `type` | Answers with | Notes |
| --- | --- | --- |
| `plaintext` | String | Default type. |
| `password` | Secret handle | [Masks text](components.md#password) with dots. |
| `multiline` | String | |
| `select` | One value or a list in option order with `is_multiple=True` | A list can be empty unless required. |
| `toggle` | One value or a list with `is_multiple=True` | [Joined options](components.md#toggle) stay visible. |
| `checkbox` | `true` or `false` | [Required checkbox](components.md#checkbox) must be ticked. |
| `range` | Number | [Range defaults](components.md#inputs) set `min`, `max`, and `step`. Vis refuses values outside the bounds. |
| `datetime` | String | [Datetime formats](components.md#datetime) apply to the value, `min`, and `max`. |
| `otp` | Secret handle | Digits only, one box per digit. Use `min_length` and `max_length`. The default length is 6, with a maximum of 12. |

Common keys include `placeholder`, `default`, `is_required`, `min_length`, `max_length`, and
`validate`. `select` takes `options`. Use a string when the label matches the value, or `{"value": ..., "label": ...}` when they differ. Vis refuses undeclared options.

On submit, the engine refuses a blank `is_required` field in an answer from a form or an HTTP request.

## Layout

Use [Flex](components.md#flex) to put fields side by side, [Grid](components.md#grid) for equal
columns, or [Section](components.md#section) to add a title and frame around related fields. These [layouts](components.md#layout)
work in forms and views:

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

`answer.values` maps each field name to its value, regardless of layout. Field names must be unique. Layouts reject input
keys such as `default`, `options`, and `validate`. Fields reject layout keys such as `children`
and `direction`. Headings and paragraphs do not receive focus or appear in the answer.

A form has its own submit button and can show [components](components.md) such as a status, table,
or card above the inputs. `hitl.ask` refuses a `dialog` or `menu` at any depth. Use a
[live view](live-views.md) for either component.

## Validation

Set `validate` to a function or a list of functions. On submit, the engine runs each field's
validators in order and stops at that field's first error. The form shows the error for each
invalid field.

Give the validator one positional parameter for the coerced value. To compare fields, give it a
second positional parameter for the map of all answers. Return `None` or `True` to accept, or a
message string to reject.

In the example, import `re` and supply `is_free`. Have `is_free` return `None` for an available slug
and an error message otherwise:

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

| Case | Result |
| --- | --- |
| Wrong signature or a non-function such as a regex string | Vis refuses the request at build time. |
| Validator returns `False` | The field shows `is not valid`. |
| Validator raises an exception | The field shows `could not be validated: <exception>`. |
| Blank answer | Vis skips validation. Use `is_required` to reject a blank. |

## See also

- To write an extension that calls `hitl.ask`, read [Extending Vis](extending.md).
- To show progress during work, read [Live views](live-views.md).
- To look up builders and component options, read [Components](components.md).
