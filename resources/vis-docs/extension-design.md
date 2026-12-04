# Extension design

An extension turns a task your project repeats into a tool Vis can call and test. Start with the
[one-file tutorial](extending.md), or study the [tested greeter package](https://github.com/Blockether/vis/tree/main/packages/vis-agent/examples/greeter).

## When to use

- **The agent repeats the same sequence of calls to get one answer.** [Choose a tool
  boundary](#choose-a-useful-tool-boundary) that returns that answer directly.
- **The agent calls your tool with the wrong arguments or misreads its result.** [Describe
  structure once](#describe-structure-once) and [document default
  behavior](#document-default-behavior).
- **The extension grows and needs tests.** [Keep the entrypoint small](#keep-the-entrypoint-small)
  and [test both boundaries](#test-both-boundaries).
- **People cannot see what a tool did.** [Design its Activity](#design-the-activity-with-the-tool),
  as in the [CI report](#show-a-ci-report-without-hiding-failures).
- **A team rule must be measured after every edit.** Build a [check that runs after each
  edit](#check-code-complexity-after-edits).
- **Other Python programs need the same tool descriptions and help.** Use a [typed
  catalog](#typed-catalog-and-generated-help).

## Choose a useful tool boundary

Return one result per operation. Give callers Python values rather than CLI output or JSON text to
parse. Return a string for text or a frozen dataclass for fields with distinct meanings.

Separate reads from mutations. Vis uses tags in its turn summary, but tags do not grant permission
or enforce policy. Tag the tool by what it does:

- `tag="mutation"` for a state change. On a namespace method, write `@ext.method(tag="mutation")`.
- `tag="verification"` for a check.
- `tag="external"` for a call that reaches people or systems outside the session.

Validate domain constraints in the tool and raise an exception that names the problem. Type
annotations do not validate calls. Read how to [report checks and changes](extension-api.md#report-checks-and-outside-effects).

## Describe structure once

Check the signature in `doc("tool.name")` and the resolved types in the registered tool's `.contract`.
Compare them with an actual call. Don't copy the signature, declared defaults, or return schema into prose. Vis uses
the registered metadata to build `doc()`.

Give every public callable a nonblank docstring. Start with what the tool does. The first sentence
is the preview in `apropos()`, which searches only that sentence and the tool name. Choose names
that callers would search for.

Use the docstring for facts that types can't express:

- When to call the tool and what must already be true.
- Units, limits, contextual defaults, and what an empty or missing result means.
- Side effects, safety constraints, and external services.
- What can fail and whether a retry is safe.

Describe each parameter or result field with `Annotated[T, "meaning"]`. Define result classes at
module level so Vis can resolve their names. Vis loads the extension file as if it starts with
`from __future__ import annotations`. Add the import in packages or helper modules that define tools.

The greeter package keeps its logic in `src/vis_greeter/__init__.py`, which needs no Vis dependency:

```python
"""Ordinary Python code, usable and testable without a Vis session."""

from __future__ import annotations

from dataclasses import dataclass
from typing import Annotated


@dataclass(frozen=True)
class Greeting:
    """The generated greeting, without any external side effects."""

    text: Annotated[str, "Greeting text, ready to display."]
    characters: Annotated[int, "Number of Unicode code points in text, not bytes."]


class Greeter:
    def hello(
        self,
        name: Annotated[str, "Nonblank name of the recipient."],
        *,
        uppercase: bool = False,
    ) -> Greeting:
        """Greet one person. Requires a nonblank name; raises ValueError otherwise.

        Preserves capitalization unless uppercase is requested.
        Does not send a message or modify stored state.
        """
        if not name.strip():
            raise ValueError("name must not be blank")
        text = f"Hello, {name.strip()}!"
        if uppercase:
            text = text.upper()
        return Greeting(text, len(text))
```

## Document default behavior

Say what happens when the caller leaves an argument out. For example, "Omit `repo` to use the current
project's repository." If the default is `None`, say whether that means automatic selection,
no limit, or absence. Test both omission and an explicit override.

Vis shows opaque defaults and values beyond its inspection limit as `...`. Omit the argument to
use the actual default. Do not pass `Ellipsis`. Inspection never runs a custom `repr()` or a factory.

Resolve credentials inside the tool, since declared defaults are public metadata. See
[Defaults and introspection](extension-api.md#defaults-and-introspection).

## Keep the entrypoint small

Put reusable logic in an importable package and registration in `extension.py`. Keep domain code
independent of the entrypoint. Leave `sys.path` alone. Do not start a login, a network request, or background work during registration.

If you install the extension as a package, add the [package manifest](extension-packages.md#package-manifest).
The greeter entrypoint connects the package to Vis:

```python
"""Vis entrypoint. The business logic lives in vis_greeter, not in this file."""

from blockether.vis import Extension, activity
from vis_greeter import Greeter


def greeting_activity(*, phase, result, **_):
    """Show the greeting and its character count, not the result object's repr."""
    if phase != "success":
        return None
    return activity.ActivityPresentation(
        "Greet person",
        f"{result.characters} characters",
        (activity.ActivityText(result.text[:1000]),),
    )


ext = Extension(
    name="vis-greeter",
    description="Typed greeting tools and an optional greeting procedure.",
    alias="greet",
)


Greeter.hello = ext.method(
    activity=activity.Activity(
        label="Greet person", show_start=False, render=greeting_activity
    )
)(Greeter.hello)

ext.expose(Greeter(), name="greet")
```

`ext.expose(Greeter(), name="greet")` exports `greet.hello(...)`. The public name comes from `name`,
not `Extension.alias`. Set import roots in [`pyproject.toml`](extension-packages.md#package-manifest)
or use an [editable project](extension-development.md). Don't use both for the same source.

## Design the Activity with the tool

Declare an Activity where you register each callable, including each public namespace method.
The greeter decorates `Greeter.hello` in the entrypoint so its logic stays independent of Vis.

Write for someone who doesn't know the Python names or result types:

- Use English and sentence case for labels, such as "Greet person" or "Run tests". Keep the case of proper names, acronyms, code, paths, and returned content.
- Put the target, count, or outcome in the summary.
- Put selected evidence in the expandable detail, not a dump of the return value.

Use `show_start=False` for fast reads, patches, or greetings. For slow work, network requests, or
user input, keep `show_start=True` so you can show progress. Vis still shows the final result,
failure, or cancellation if you hide the start.

Check that a presentation error leaves the tool result intact. Vis supplies execution state and
errors, but doesn't render a generic result. Read the [Activity API](extension-api.md#activity-presentation)
for limits and learn how to [link receipts](extension-api.md#link-receipts-for-one-operation).

## Give each kind of instruction one owner

| Information | Owner |
| --- | --- |
| Parameter names, kinds, required or default status, and result structure | Registered signature and resolved types |
| Preconditions, units, default behavior, side effects, and failures | `Annotated` descriptions and docstring |
| When to use the extension and how to find its tools | Short extension `prompt` |
| A procedure that spans tools | Skill with a clear trigger in its description |
| Project-wide rules | Project instructions, not each tool's prompt |

Refer to `doc("greet.hello")` in the skill instead of copying the API. Keep references and templates
beside `SKILL.md`. Installing or reading a skill neither runs its procedure nor grants permission.
See [Prompts and discovery](extension-api.md#prompts-and-discovery) and [Bundled skills](extension-packages.md#bundled-skills).

## Test both boundaries

### Test the Python implementation

With the SDK and pytest installed in your test environment, run the tests from the copied `greeter/` directory:

```bash
python -m pip install vis-agent pytest
python -m pytest tests
```

Cover normal results, omissions, overrides, invalid inputs, and side effects. These tests run
without a gateway. Installing the SDK does not install an extension into Vis.

Use `testing.LocalBackend` for calls such as `state.set` and `Bash(...)`. Before `hitl.ask`, supply
an answer with `backend.answer_with({...})`. For view tests, see [Testing a view](live-views.md#testing-a-view).

### Test the registered tool

1. [Install the local package](extension-packages.md#install-a-package). Start Vis in the target project or run `/reload`.
2. On the next turn, find the tool with `apropos(r"^greet\.")`. Check the inputs, defaults, and fields with `doc("greet.hello")` and `greet.hello.contract`.
3. Call `await greet.hello("Ada")` and `await greet.hello("Ada", uppercase=True)`. Check `.text`. Registration alone does not test a call.
4. After an edit, reload and call again. If Vis kept the last working version and marked it stale, fix the load error and retry.

Make a representative call with your actual dependencies. In the shared Vis environment, run
`vis-agent python -m pytest`, not `vis-agent python pytest`.

## Show a CI report without hiding failures

A CI reader can put failed test counts in the Activity summary instead of a raw return value.
This reader uses an existing local report and doesn't check its age. After you [install it](#install-the-report-reader), ask Vis:

> Read the CI report at `/workspace/ci-report.json` and show the passed and failed counts.

The **Read CI report** Activity shows **42 passed · 1 failed** with the source path in its detail.
The agent gets a frozen `CIReport` with all three fields. A successful read does not mean the tests passed. If both counts are zero, the summary says **No tests reported**.

A missing file, invalid JSON, or invalid count fails the call. The Activity shows the error type
and message, or a labeled excerpt if the message is long.

### Install the report reader

1. Adapt your CI output to match this UTF-8 JSON. Counts must be nonnegative integers, not booleans.

```json
{"passed": 42, "failed": 1}
```

2. Load the code only if you trust it. Extensions run in host CPython, outside the agent's sandbox.
3. Save the file as `.vis/extensions/ci_report.py` and [reload extensions](extending.md#2-load-it).

```python
# ci_report.py
from __future__ import annotations

import json
from dataclasses import dataclass
from pathlib import Path
from typing import Annotated

from blockether.vis import Extension, activity


@dataclass(frozen=True)
class CIReport:
    """Counts from a local report, not evidence of a new test run."""

    path: Annotated[str, "Absolute path of the report that was read."]
    passed: Annotated[int, "Number of passing tests in the report."]
    failed: Annotated[int, "Number of failing tests in the report."]


def read_ci_report(
    path: Annotated[str, "Absolute path to a UTF-8 JSON test summary."],
) -> CIReport:
    """Read a local CI summary without running tests or contacting a service.

    The file must contain a JSON object with nonnegative integer passed and
    failed counts. Zero counts mean no tests were reported, not a passing suite.
    Extra fields are ignored. Relative paths and invalid counts raise ValueError;
    file, encoding and JSON errors propagate. Does not modify the file.
    """
    file = Path(path)
    if not file.is_absolute():
        raise ValueError("path must be absolute")
    data = json.loads(file.read_text(encoding="utf-8"))
    if not isinstance(data, dict):
        raise ValueError("report must be a JSON object")
    for name in ("passed", "failed"):
        value = data.get(name)
        if type(value) is not int or value < 0:
            raise ValueError(f"{name} must be a nonnegative integer")
    return CIReport(str(file), data["passed"], data["failed"])


def present_report(*, phase, result=None, error=None, **_):
    if phase == "start":
        return activity.ActivityPresentation(
            headline="Read CI report", summary="Reading local test results"
        )
    if phase == "failure":
        detail = f"{type(error).__name__}: {error}"
        if len(detail) > 1000:
            detail = detail[:1000] + "\n[Error excerpt]"
        return activity.ActivityPresentation(
            headline="Read CI report",
            summary="Could not read test results",
            content=(activity.ActivityText(detail),),
        )
    summary = (
        f"{result.passed} passed · {result.failed} failed"
        if result.passed or result.failed
        else "No tests reported"
    )
    return activity.ActivityPresentation(
        headline="Read CI report",
        summary=summary,
        content=(activity.ActivityText(f"Source: {result.path}"),),
    )


ext = Extension(
    "ci-report-example",
    description="Read local CI summaries with a human-readable Activity.",
    alias="ci",
)
ext.tool(read_ci_report, activity=activity.Activity(
    label="Read CI report", show_start=False, render=present_report
))
```

### Call the report reader

The agent discovers `read_ci_report` and calls it directly:

```python
report = read_ci_report("/workspace/ci-report.json")
print(report)
```

The quick read uses `show_start=False`, but the callback handles `start`. If you adapt the tool for
slow work, set `show_start=True` and test the running, success, failure, and empty states before you publish.

## Check code complexity after edits

A skill can remind Vis to check complexity. A hook runs the check after the edit. You choose the
files, the metric, and the limit.

This check measures nesting, not cyclomatic complexity. It counts the deepest chain of `if`, loop,
`try`, `with`, and `match` statements in each file. A function, class, or lambda resets the depth.
Python's syntax tree treats `elif` as another nested `if`. Comprehensions and boolean expressions
add no depth. The example uses a limit of three.

### See the cycle of edit, check, and fix

After you [install the check](#install-the-check), ask Vis:

> Update the order-processing code. Show the nesting check, simplify any reported
> nesting, then show the check again. Run the normal tests before finishing.

1. The hook scans `src/**/*.py` after the edit and gives Vis the findings on its next model request.
2. Vis calls `check_nesting()`. Expand **Check code nesting** to see the scope, limit, and each finding's file and line.
3. Vis simplifies the code and calls the check again. The next Activity shows the updated result. The earlier finding stays in the session history.

The hook reports without an Activity and doesn't require a fix. The tool runs a fresh scan with
`show_start=False`, so you can ask for a result before an edit too.

**Before the fix.** Select the image to see the finding in one of four files.

[![Expanded Check code nesting Activity. Four files checked. In `src/orders.py` at line 18, nesting 4 exceeds the limit of 3.](assets/screenshots/nesting-finding.png)](assets/screenshots/nesting-finding.png)

**After the fix.** The same four files have no findings.

[![Expanded Check code nesting Activity after the fix. Four files checked, zero findings, and No nesting findings.](assets/screenshots/nesting-clear.png)](assets/screenshots/nesting-clear.png)

A successful Activity means the scan returned a report. A report can contain read or parse errors.
**No Python files found** does not mean the check passed.

### Know what this checks

- The `py3` hook runs at the end of the block, even if a normal Python error follows a write. It covers `Path.write_text()` and `with open(..., "w")`. Each scan replaces the report.
- The hook does not run on each write, after the interpreter is killed, or for edits outside Vis. Wait for background work to finish before you rely on the report.
- An after hook cannot refuse or undo an edit. Enforce a rule in the tool itself or refuse the operation with `hooks.block(reason)` in a `before` hook. Use sandbox policy for access controls, and repeat acceptance checks in CI. See [Op hooks](extension-api.md#op-hooks) for error behavior.

### Install the check

Use a small project with a `src/` directory. Keep only files you want to scan under `src/`, including
linked files. The check needs Python 3.11 or later and the SDK Vis supplies, but no other packages.
Review the code before you let it run on the host.

Save the file as `.vis/extensions/code_quality.py` and run `/reload`:

```python
# code_quality.py
import ast
from pathlib import Path

from blockether.vis import Extension, activity, state

PROJECT = Path(__file__).resolve().parents[2]
SOURCE = PROJECT / "src"
LIMIT = 3
REPORT_KEY = f"nesting:{PROJECT}"
SCOPES = (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef, ast.Lambda)
BRANCHES = (
    ast.If,
    ast.For,
    ast.AsyncFor,
    ast.While,
    ast.Try,
    ast.TryStar,
    ast.With,
    ast.AsyncWith,
    ast.Match,
)


def deepest(node, depth=0):
    """Return the greatest control-flow depth and its first source line."""
    if isinstance(node, SCOPES):
        depth = 0
    if isinstance(node, BRANCHES):
        depth += 1
    best = (depth, getattr(node, "lineno", 1))
    for child in ast.iter_child_nodes(node):
        candidate = deepest(child, depth)
        if candidate[0] > best[0]:
            best = candidate
    return best


def scan():
    findings = []
    checked = 0
    try:
        if not SOURCE.is_dir():
            raise OSError("Expected a readable src/ directory.")
        for path in sorted(SOURCE.rglob("*.py")):
            label = str(path.relative_to(PROJECT))
            try:
                depth, line = deepest(ast.parse(path.read_bytes(), filename=label))
            except (OSError, SyntaxError, ValueError, RecursionError) as error:
                findings.append(f"{label}: could not check: {error}")
                continue
            checked += 1
            if depth > LIMIT:
                findings.append(f"{label}:{line}: nesting {depth} exceeds {LIMIT}")
    except OSError as error:
        findings.append(f"Could not scan src/: {error}")
    return {"checked": checked, "limit": LIMIT, "findings": findings}


def check_nesting() -> dict:
    """Scan this project's src/**/*.py and return checked, limit and findings.

    Uses the nesting metric and limit defined in this extension. Parse and read
    errors are findings; zero checked files is not evidence of a passing check.
    Stores the fresh report for the next model request. Does not modify source
    files, run tests or guarantee overall code quality.
    """
    report = scan()
    state.set(REPORT_KEY, report)
    return report


def present_nesting(*, phase, result=None, error=None, **_):
    headline = "Check code nesting"
    if phase == "start":
        return activity.ActivityPresentation(headline, "Scanning src/**/*.py")
    if phase == "failure":
        detail = f"{type(error).__name__}: {error}"
        if len(detail) > 1000:
            detail = detail[:1000] + "\n[Error excerpt]"
        return activity.ActivityPresentation(
            headline, "Could not check code nesting", (activity.ActivityText(detail),)
        )
    checked, findings = result["checked"], result["findings"]
    files = "file" if checked == 1 else "files"
    issues = "finding" if len(findings) == 1 else "findings"
    summary = f"{checked} {files} checked · {len(findings)} {issues}"
    if not checked and not findings:
        summary = "No Python files found"
    detail = "\n".join(findings) or (
        "No nesting findings." if checked else "Add Python source files under src/."
    )
    if len(detail) > 6000:
        detail = (
            detail[:6000] + "\n[Excerpt; full findings are in the returned report.]"
        )
    return activity.ActivityPresentation(
        headline,
        summary,
        (
            activity.ActivityText(f"Scope: src/**/*.py · Nesting limit: {result['limit']}"),
            activity.ActivityText(detail),
        ),
    )


def after_edit(call):
    check_nesting()


def context(env):
    return {
        "code_quality": state.get(
            REPORT_KEY, {"findings": ["Nesting has not been checked yet."]}
        )
    }


ext = Extension(
    "project-nesting",
    description="Report excessive Python control-flow nesting after edits.",
    alias="quality",
    ctx=context,
)
ext.tool(check_nesting, activity=activity.Activity(
    label="Check code nesting", show_start=False, render=present_nesting
))
ext.hook(when="after", op="py3")(after_edit)
```

The scan reads the current files, not the tool call's text, so it accounts for new files, deletions,
and multiple writes in one block. For a large project, narrow the scope or use your existing analyzer.

### Use the findings

`state` stores the report per project. The context callback adds it to `session["code_quality"]` on
the next model request. Vis ignores the after hook's return value:

```python
{
    "checked": 4,
    "limit": 3,
    "findings": ["src/orders.py:18: nesting 4 exceeds 3"],
}
```

For a fresh report, ask Vis to run `check_nesting()`. The agent calls the tool in its Python sandbox:

```python
print(check_nesting())
```

If `checked` is above zero and `findings` is empty, the scanned files passed the nesting check. The repository tests run
this extension through the SDK and the host.

## Typed catalog and generated help

Use `types.Catalog(ext)` when Python callers need the same descriptions and help as Vis. You can
register tools without a catalog. In this tested example, Vis, Python callers, and an optional CLI
call the same read and write methods:

```python
# counter.py
from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
from typing import Annotated

from blockether.vis import Extension, activity, testing, types

ext = Extension("counter-example", description="A counter with generated tool help.", alias="counter")


@dataclass(frozen=True, slots=True)
class Count:
    """The nonnegative count stored in a caller-owned file."""

    value: Annotated[int, "Number of completed items."]


class CounterError(RuntimeError):
    """The file could not be read or written; no success result is returned."""


def present_count(*, phase, result=None, error=None, **_):
    if phase == "failure":
        return activity.ActivityPresentation("Counter", str(error))
    if phase == "start":
        return activity.ActivityPresentation("Counter", "Accessing the count file")
    return activity.ActivityPresentation("Counter", f"{result.value} completed items")


class Counter:
    @ext.method(activity=activity.Activity(label="Read counter", show_start=False, render=present_count))
    def read(self, path: Annotated[str, "Caller-owned UTF-8 count file."]) -> Count:
        """Read a count; a missing file means zero. Does not create files.

        Raises TypeError for a non-string path, ValueError for a blank path,
        and CounterError for unreadable or invalid stored data.
        """
        self._validate_path(path)
        try:
            value = int(Path(path).read_text(encoding="utf-8"))
            if value < 0:
                raise ValueError("Stored count must be nonnegative")
            return Count(value)
        except FileNotFoundError:
            return Count(0)
        except (OSError, ValueError) as error:
            raise CounterError("Cannot read count") from error

    @ext.method(tag="mutation", activity=activity.Activity(label="Write counter", show_start=False, render=present_count))
    def write(self, path: str, *, value: Annotated[int, "Nonnegative completed-item count."]) -> Count:
        """Replace the caller-owned file's count; its parent directory must exist.

        Validate before IO: wrong types raise TypeError; blank paths and negative
        counts raise ValueError. Write failures raise CounterError. No retries.
        """
        self._validate_path(path)
        if type(value) is not int:
            raise TypeError("value must be an integer")
        if value < 0:
            raise ValueError("value must be nonnegative")
        try:
            Path(path).write_text(str(value) + "\n", encoding="utf-8")
        except OSError as error:
            raise CounterError("Cannot write count") from error
        return Count(value)

    def _validate_path(self, path):
        if not isinstance(path, str):
            raise TypeError("path must be a string")
        if not path.strip():
            raise ValueError("path must not be blank")


ext.expose(Counter(), name="counter")
catalog = types.Catalog(ext)
```

| Call | Result |
| --- | --- |
| `spec()` | Typed top-level entries |
| `spec("counter.write")` | One `ToolSpec` |
| `help("counter.write")` | `HelpDocument(tool, text)` |

A namespace's `members` keep full public names, including nested members. The catalog omits hidden
tools. A name of the wrong type raises `TypeError`. An unknown or hidden name raises `ValueError`.
A lookup doesn't check configuration, authenticate, create files, or run tools.

`ParameterSpec` stores the parameter kind, whether it's required, `has_default`, and `default_is_none`,
but not the default value. `TypeSpec` describes fields, containers, literals, and `Annotated`
descriptions at every depth. Records and nested collections use frozen dataclasses and tuples.
Lookups ignore mutable runtime state, so rebuild the catalog when declarations change.

Compare `catalog.spec("counter.write")` and `catalog.help("counter.write")` with `doc("counter.write")`
in Vis. Check that the catalog matches the registered names:

```python
testing.assert_catalog(
    catalog,
    names=["counter.read", "counter.write"],
    mutations=["counter.write"],
)
```

`assert_catalog` checks names, mutation tags, generated help, and unresolved types, including on
decorated methods and nested fields. It accepts opaque data or `Any` and doesn't validate runtime values.

In integration tests, get the names from registration or `apropos()`. Call the registered tools to
test keyword-only arguments, rejection before I/O, operational errors, and immutable results. The
repository tests exercise `spec`, `help`, `doc`, discovery, and invocation through the host.

For long-running work, follow the [synchronous monitoring recipe](live-views.md#monitor-a-fixed-build-set)
and its cancellation tests. Don't start readers during catalog inspection or report cancellation as
success. Return typed data even when the Activity presents the result to people.

## See also

- To check declarations, contracts, or callbacks, read [Extension API](extension-api.md).
- To set up editable imports and dependencies, read [Using an existing Python project](extension-development.md).
- To distribute your extension, read [Installing and sharing extensions](extension-packages.md).
