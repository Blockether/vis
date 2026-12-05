# Extending Vis

A Python extension is a plugin that adds custom tools, slash commands, or integrations to Vis.
Start with one file and one tool. Vis loads loose files without `vis-extension.json` when the
runtime supports discovery. To install dependencies or share a release, use an
[extension package](extension-packages.md).

## When to use

- **Vis rebuilds the same steps in every session.** Turn the steps into a tool with one clear
  result, such as a test run with the right options. [Your first
  extension](#your-first-extension) takes one file.
- **A rule must be checked every time.** Put the check in code, such as a [hook that runs after
  each edit](extension-design.md#check-code-complexity-after-edits).
- **You want a command that you run yourself from the chat.** Add a [slash
  command](extension-api.md#slash-commands).
- **You do not want to write the code.** [Ask Vis to build the
  extension](#ask-vis-to-build-an-extension) from a description of the task.

If Vis needs only instructions and no code, write a [skill](skills.md) or add the rule to
[`AGENTS.md`](project-instructions.md#project-rules-agents-md).

## Choose what you need

| Goal | Use | Read next |
| --- | --- | --- |
| Let the agent call Python or an external service | `@ext.tool` | [Your first extension](#your-first-extension) |
| Add a command you type, such as `/hello` | `@ext.slash` | [Slash commands](extension-api.md#slash-commands) |
| Run Python on a schedule without a model | `@ext.automation` | [Automations](extension-api.md#automations) |
| Tell Vis when to use a tool | The extension's short `prompt` | [Prompts and discovery](extension-api.md#prompts-and-discovery) |
| Write a procedure without Python | A skill in `SKILL.md` | [Skills](skills.md) |
| Check a call or its result | `@ext.hook` | [Op hooks](extension-api.md#op-hooks) |
| Add environment variables to the tool's processes | `hooks.env` in a before `@ext.hook` | [Environment variables](extension-api.md#add-environment-variables-to-a-tool-call) |
| Ask for input or show progress | `hitl.ask` or `View.open` inside a tool | [Forms](human-input.md) and [Live views](live-views.md) |
| Add an LLM service with custom authentication | `@ext.provider` | [Provider extensions](provider-extensions.md) |

Prompts and skills tell Vis how to use tools. Neither registers a callable, runs a procedure, or
authorizes side effects. A before hook can refuse a call. An after hook can use the result to
inform the next step, but cannot undo completed work.

## Your first extension

Create a tool that greets someone without sending a message. You need Vis and a project. The tool
uses the Python standard library and the bundled SDK, so you need no pip install, uv, manifest, or
separate virtual environment.

**Review an extension before you load it.** Vis runs discovered files in a jail with read-only
access to the directory that holds the file. To allow more access, [review the extension's
requests](extension-packages.md#approve-access-for-a-loose-extension).

### 1. Create the entry file

Create `.vis/extensions/` in your project if needed. Save this file as
`.vis/extensions/greeting_tools.py`:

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
def hello(name: str, *, uppercase: bool = False) -> str:
    """Greet one person without sending a message."""
    if not name.strip():
        raise ValueError("name must not be blank")
    text = f"Hello, {name.strip()}!"
    return text.upper() if uppercase else text
```

`Extension("greeting", ...)` names the extension. `@ext.tool` makes `hello` public. Use an entry
filename
that does not match an imported package. Write the Activity label in sentence case. With
`show_start=False`, Vis shows only the final result. See
[Activity presentation](extension-api.md#activity-presentation) for summaries and tests.

### 2. Load it

Start Vis in the project or type `/reload` in an open session. Vis makes the tool available on the
next turn. If the load fails, run `vis-agent doctor` and follow
[Extension troubleshooting](extension-troubleshooting.md).

### 3. Discover and call it

Ask Vis: "Use the hello tool to greet Ada, first normally and then in uppercase." In `py3`, Vis
inspects and calls the tool:

```python
print(apropos(r"^hello$"))
print(doc("hello"))
print(await hello("Ada"))
print(await hello("Ada", uppercase=True))
```

The last two lines print `Hello, Ada!` and `HELLO, ADA!`. `apropos()` matches public names and
first docstring sentences. `doc()` shows the signature, types, and defaults alongside the
docstring, so you do not need to repeat them there. `hello.contract` gives the same information as
structured data.

If `doc()` shows `...` for a default, omit the argument to use the real value. Do not pass
`Ellipsis`. See [how to document defaults](extension-design.md#document-default-behavior).

### 4. Check an edit

1. Change the greeting text.
2. Run `/reload`.
3. On the next turn, ask for another greeting.
4. Check the new result and `doc("hello")`.

If reload fails,
[fix the stale extension](extension-troubleshooting.md#old-code-or-documentation-after-an-edit)
before testing the edit. Even if `/reload` succeeds, ask Vis to call the tool on the next turn.
Check the result.

## Ask Vis to build an extension

Give Vis the task, the inputs, the expected result, and the side effects you allow:

```text
Build a project-local Vis extension that lists this project's open GitHub issues.
Read doc("extending") first. Reuse the existing authenticated gh CLI.
Return typed issue summaries; do not create or modify issues.
Choose the smallest suitable layout. Test the implementation and a registered
call, explain omitted arguments, and tell me which reload steps remain.
Do not publish or install it globally.
```

Vis first checks for a tool or skill that already does the job. For a small integration, it starts
with one file. It uses a package for reusable or shared code. Expect typed inputs and results and a
docstring that explains effects and failures. Vis runs the Python tests before it calls the
registered tool. It tells you what it could not test and which reload steps remain.

## Continue by task

| Task | Guide on the site | Guide through `doc(name)` |
| --- | --- | --- |
| Design tools, typed results, and tests | [Extension design](extension-design.md) | `doc("extension-design")` |
| Install, reload, remove, or share a package | [Installing and sharing extensions](extension-packages.md) | `doc("extension-packages")` |
| Connect an editable uv project | [Using an existing Python project](extension-development.md) | `doc("extension-development")` |
| Look up declarations, defaults, callbacks, and host operations | [Extension API](extension-api.md) | `doc("extension-api")` |
| Diagnose missing tools, stale results, or import errors | [Extension troubleshooting](extension-troubleshooting.md) | `doc("extension-troubleshooting")` |

## See also

- To test and improve your tools, read [Extension design](extension-design.md).
- To choose a layout or share your tools, read
  [Installing and sharing extensions](extension-packages.md).
