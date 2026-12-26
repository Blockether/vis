# Extending Vis

Python extensions add tools, slash commands, and integrations. Runtimes with discovery load files
without `vis-extension.json`. Use a [package](extension-packages.md) for dependencies or releases.

## Choose what you need

| To | Use |
| --- | --- |
| Let Vis call Python or a service | `@ext.tool`, for example to run tests with the right options |
| Type a command like `/hello` in chat | [`@ext.slash`](extension-api.md#slash-commands) |
| Run scheduled Python without a model | [`@ext.automation`](extension-api.md#automations) |
| Tell Vis when to use a tool | A short [`prompt`](extension-api.md#prompts-and-discovery) |
| Give instructions without code | A [`SKILL.md`](skills.md) or [`AGENTS.md`](project-instructions.md#project-rules-agents-md) |
| Check a call or its result | [`@ext.hook`](extension-api.md#op-hooks). A before hook can block it. An after hook can guide the next step, with no way to undo the call. |
| Check a rule after each edit | [An edit hook](extension-design.md#check-code-complexity-after-edits) |
| Set variables for a tool's processes | [`hooks.env`](extension-api.md#add-environment-variables-to-a-tool-call) in a before hook |
| Ask for input or show progress | [`hitl.ask`](human-input.md) or [`View.open`](live-views.md) inside a tool |
| Add an LLM service with custom sign-in | [`@ext.provider`](provider-extensions.md) |

Prompts and skills guide Vis. They can't register tools, run code, or grant permission.

## Your first extension

This greeting tool uses the standard library and bundled SDK. You can skip pip, uv, the manifest,
and a virtual environment.

An extension runs with your rights: the [process jail](jail.md) is off by default. Review its code before
you load it. With the jail on, a discovered file can read only its own directory.
[Review requests for more access](extension-packages.md#approve-access-for-a-loose-extension).

### 1. Create the entry file

Save `.vis/extensions/greeting_tools.py` in your project. Create `.vis/extensions/` if needed. Pick
a filename that differs from imported packages.

```python
# .vis/extensions/greeting_tools.py
from __future__ import annotations

from blockether.vis import Extension, activity

ext = Extension("greeting", description="Generate greetings without sending messages.")


def greeting_activity(*, phase, result, **_):
    if phase != "success":
        return None
    return activity.ActivityPresentation(
        "Greet person", f"{len(result)} characters",
        (activity.ActivityText(result[:1000]),),
    )


@ext.tool(activity=activity.Activity(label="Greet person", show_start=False, render=greeting_activity))
async def hello(name: str, *, uppercase: bool = False) -> str:
    """Greet one person without sending a message."""
    if not name.strip():
        raise ValueError("name must not be blank")
    text = f"Hello, {name.strip()}!"
    return text.upper() if uppercase else text
```

`Extension("greeting", ...)` names the extension. `@ext.tool` makes `hello` public. Use sentence
case for the Activity label. [`show_start=False`](extension-api.md#activity-presentation) shows only
the result.

### 2. Load it

Start Vis in the project or run `/reload`. The tool is available next turn. If loading fails, run
`vis-agent doctor` and check [troubleshooting](extension-troubleshooting.md).

### 3. Discover and call it

Ask Vis to use `hello` to greet Ada normally and in uppercase. Vis can find and call it in `py3`.

```python
print(apropos(r"^hello$"))
print(doc("hello"))
print(await hello("Ada"))
print(await hello("Ada", uppercase=True))
```

The calls print `Hello, Ada!` and `HELLO, ADA!`.

| Lookup | Result |
| --- | --- |
| `apropos()` | Matches public names and first docstring sentences |
| `doc()` | Docstring plus signature, types, and defaults |
| `hello.contract` | Tool details as structured data |

If `doc()` shows `...`, [omit the argument](extension-design.md#document-default-behavior) to use
its real default. Passing `Ellipsis` sets that value.

### 4. Check an edit

Change the greeting, run `/reload`, then call the tool next turn. Check the result and
`doc("hello")`.
[Fix stale code](extension-troubleshooting.md#old-code-or-documentation-after-an-edit) if reload
fails.

## Ask Vis to build an extension

Give Vis the task, inputs, result, and allowed side effects.

```text
Build a project-local Vis extension that lists this project's open GitHub issues.
Read doc("extending") first. Reuse the existing authenticated gh CLI.
Return typed issue summaries; do not create or modify issues.
Choose the smallest suitable layout. Test the implementation and a registered
call, explain omitted arguments, and tell me which reload steps remain.
Do not publish or install it globally.
```

Vis checks for an existing tool or skill first. It uses one file for small jobs and packages for
shared code. Expect typed inputs and results, documented effects and errors, Python tests before a
registered call, and a report of test gaps and any reload steps.

## Continue by task

| Task | Guide | `doc(name)` |
| --- | --- | --- |
| Design tools, typed results, and tests | [Extension design](extension-design.md) | `doc("extension-design")` |
| Install, reload, remove, or share | [Extension packages](extension-packages.md) | `doc("extension-packages")` |
| Connect an editable uv project | [Extension development](extension-development.md) | `doc("extension-development")` |
| Look up declarations, defaults, callbacks, and host operations | [Extension API](extension-api.md) | `doc("extension-api")` |
| Fix missing tools, stale results, or import errors | [Troubleshooting](extension-troubleshooting.md) | `doc("extension-troubleshooting")` |
