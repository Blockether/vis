# Extension design

An extension gives Vis a tool for work you repeat. Start with the [one-file tutorial](extending.md) or the
[tested greeter](https://github.com/Blockether/vis/tree/main/crates/gateway/vis-python-runtime/sdk/examples/greeter).

## Choose a useful tool boundary

Return one result per operation. Use Python values in place of CLI output or JSON. Use strings for text and
frozen dataclasses for records. Separate reads from changes.

| Tag | What it marks |
| --- | --- |
| `tag="mutation"` | A state change. On a namespace method, use `@ext.method(tag="mutation")`. |
| `tag="verification"` | A check. |
| `tag="external"` | A call to people or systems outside the session. |

Tags feed turn summaries. Policy enforces permissions separately. Check domain rules in the tool and raise
an exception that names the problem. Annotations alone skip runtime validation.
[Report checks and changes](extension-api.md#report-checks-and-outside-effects).

## Describe structure once

Compare `doc("tool.name")`, the resolved `.contract`, and an actual call. Keep the signature, defaults, and
return schema in the declaration. Vis uses them to build `doc()`.

Give every public callable a nonblank docstring. [Discovery](extension-api.md#prompts-and-discovery) uses
the name and first sentence. Say what the tool does in words people search for. Cover when to call it,
preconditions, units, limits, contextual defaults, empty or missing results, side effects, safety, outside
services, errors, and safe retries.

Use `Annotated[T, "meaning"]` for parameters and result fields. Follow the
[annotation rules](extension-api.md#supported-types-and-unresolved-annotations).

The greeter's `src/vis_greeter/__init__.py` needs no Vis dependency.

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
    async def hello(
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

Say what omission does. For example, “Omit `repo` to use the current project's repository.” Explain whether
`None` means automatic, unlimited, or absent. Test omission and an override. See
[how Vis displays defaults](extension-api.md#defaults-and-introspection).

## Keep the entrypoint small

Put logic in an importable package and registration in `extension.py`. Keep domain code independent of the
entrypoint. Leave `sys.path` alone. Start logins, network requests, and background work after registration.
Use a [manifest](extension-packages.md#package-manifest) for installed packages.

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

`ext.expose(Greeter(), name="greet")` exports `greet.hello(...)`. The public name comes from `name`.
`Extension.alias` adds no prefix. Set
[import roots in `pyproject.toml`](extension-packages.md#package-manifest) or use an
[editable project](extension-development.md). Pick one per source tree.

## Design the Activity with the tool

Declare an Activity for each callable at registration, including public namespace methods. The example
decorates `Greeter.hello` in the entrypoint.

| Field or option | What to use |
| --- | --- |
| Label | Plain English in sentence case, such as “Greet person” or “Run tests”. Keep the case of names, acronyms, code, paths, and returned content. |
| Summary | Target, count, or outcome. Keep Python names and types out of the reader's way. |
| Expandable detail | Evidence people need. Put the full return value in the tool result. |
| `show_start=False` | Fast reads, patches, or greetings. Vis still shows results, failures, and cancellations. |
| `show_start=True` | Progress for slow work, network calls, or user input. |

Vis shows execution state and errors. Supply your own result text in the presenter. Test that presenter
errors preserve the return value. [Activity API](extension-api.md#activity-presentation) ·
[Link receipts](extension-api.md#link-receipts-for-one-operation)

## Give each kind of instruction one owner

| Information | Owner |
| --- | --- |
| Parameter names, kinds, required or default status, and result structure | Registered signature and resolved types |
| Preconditions, units, default behavior, side effects, and failures | `Annotated` descriptions and docstring |
| When to use the extension and how to find tools | Short extension `prompt` |
| A procedure that spans tools | Skill with a clear trigger in its description |
| Project-wide rules | Project instructions |

Link to `doc("greet.hello")` from the skill. Put references and templates beside `SKILL.md`.
[Prompts](extension-api.md#prompts-and-discovery) · [Bundled skills](extension-packages.md#bundled-skills)

## Test both boundaries

### Test the Python implementation

Install the SDK and pytest. Run from the copied `greeter/` directory.

```bash
python -m pip install vis-agent pytest
python -m pytest tests
```

Test normal results, omission, overrides, bad inputs, and side effects without a gateway. Install the
extension into Vis separately. Use `testing.LocalBackend` for `state.set` or `Shell(...)`. Set
`backend.answer_with({...})` before `hitl.ask`. [Testing a view](live-views.md#testing-a-view)

### Test the registered tool

1. [Install the package](extension-packages.md#install-a-package). Open the target project or run `/reload`.
2. Next turn, find `apropos(r"^greet\.")`. Check inputs, defaults, and fields in `doc("greet.hello")` and
   `greet.hello.contract`.
3. Call `await greet.hello("Ada")` and `await greet.hello("Ada", uppercase=True)`. Check `.text`.
4. Edit, reload, and call again.
   [Fix stale loads](extension-troubleshooting.md#old-code-or-documentation-after-an-edit) before retrying.

Test with the project interpreter, for example `uv run python -m pytest`. Call the registered tool
to check its dependencies in Vis.

## Show a CI report without hiding failures

The CI reader returns typed counts from a local report of any age. [Install it](#install-the-report-reader),
then ask Vis.

> Read the CI report at `/project/ci-report.json` and show the passed and failed counts.

| Report | What you get |
| --- | --- |
| 42 passed, 1 failed | **Read CI report** shows **42 passed · 1 failed** and the path in its detail. The successful read returns a frozen `CIReport` with all three fields. |
| Both counts zero | **No tests reported** |
| Missing file, bad JSON, or invalid count | Failed call. Activity shows the error type and message, with a labeled excerpt for a long message. |

### Install the report reader

1. Write UTF-8 JSON with nonnegative integer counts. Booleans are invalid.

```json
{"passed": 42, "failed": 1}
```

2. Review code before loading it. Extensions run in host CPython outside the agent's sandbox.
3. Save as `.vis/extensions/ci_report.py` and [reload](extending.md#2-load-it).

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


async def read_ci_report(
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

Vis discovers and calls `read_ci_report`.

```python
report = read_ci_report("/project/ci-report.json")
print(report)
```

The callback handles `start` even with `show_start=False`. For slow work, set `show_start=True` and test
running, success, failure, and empty states.

## Check code complexity after edits

A skill can remind Vis to check a rule. A hook checks it after edits. Choose the files, measure, and limit.

| Nesting rule | Example behavior |
| --- | --- |
| Depth limit | Three. Count the deepest chain of `if`, loop, `try`, `with`, and `match` statements per file. |
| Reset | A function, class, or lambda starts at zero. |
| Other expressions | Python counts `elif` as a nested `if`. Comprehensions and boolean expressions add no depth. Cyclomatic complexity measures something else. |

### See the cycle of edit, check, and fix

[Install the check](#install-the-check) and ask Vis.

> Update the order-processing code. Show the nesting check, simplify any reported
> nesting, then show the check again. Run the normal tests before finishing.

1. The hook scans `src/**/*.py` after edits and sends findings on the next model request. The hook opens no
   Activity and leaves fixes up to you.
2. Run `check_nesting()` for a fresh scan before or after edits. Expand **Check code nesting** for scope,
   limit, file, and line. The tool uses `show_start=False`.
3. Fix the code and check again. The next Activity shows the new result. Session history keeps the first
   finding.

[![Before the fix. Four files checked. In src/orders.py at line 18, nesting 4 exceeds the limit of 3.](assets/screenshots/nesting-finding.png)](assets/screenshots/nesting-finding.png)

[![After the fix. Four files checked, zero findings, and No nesting findings.](assets/screenshots/nesting-clear.png)](assets/screenshots/nesting-clear.png)

A successful Activity means the scan returned a report. It can contain read or parse errors. **No Python
files found** means the scan had nothing to check.

### Know what this checks

| Case | What happens |
| --- | --- |
| End of a `py3` block | The hook scans disk and replaces the report, even after a normal Python error. It sees `Path.write_text()`, `with open(..., "w")`, new files, deletions, and multiple writes. |
| Individual writes, edits outside Vis, or a killed interpreter | No hook run for those events. Wait for background work before using the report. |
| Rule enforcement | An after hook can't refuse or undo edits. Enforce rules in the tool or call `hooks.block(reason)` in a `before` hook. Use sandbox policy for access and repeat acceptance checks in CI. [Op hooks](extension-api.md#op-hooks) |

### Install the check

Use a small project with `src/`. Keep only files you want scanned there, including linked files. The check
needs only Python 3.11 or later and the bundled SDK. Review the code before running it on the host. Save as
`.vis/extensions/code_quality.py` and run `/reload`.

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


async def check_nesting() -> dict:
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


async def after_edit(call):
    await check_nesting()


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

For large projects, scan fewer files or use your own analyzer.

### Use the findings

`state` keeps the report per project. The context callback adds it to `ctx["extensions"]["project-nesting"]["code_quality"]` at the start of the next
turn. Vis ignores the after hook's return value.

```python
{
    "checked": 4,
    "limit": 3,
    "findings": ["src/orders.py:18: nesting 4 exceeds 3"],
}
```

Run `check_nesting()` in the sandbox to scan again.

```python
print(check_nesting())
```

The files pass if `checked` is above zero and `findings` is empty. Repo tests run the extension through the
SDK and host.

## Typed catalog and generated help

`types.Catalog(ext)` gives Python callers Vis help. Registration works by itself. Vis, Python, and the
optional CLI share the example's read and write methods.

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
    async def read(self, path: Annotated[str, "Caller-owned UTF-8 count file."]) -> Count:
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
    async def write(self, path: str, *, value: Annotated[int, "Nonnegative completed-item count."]) -> Count:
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

| Call or record | What to expect |
| --- | --- |
| `spec()` | Typed top-level entries. |
| `spec("counter.write")` | One `ToolSpec`. |
| `help("counter.write")` | `HelpDocument(tool, text)`. |
| Namespace `members` | Full public names, including nested members. |
| Wrong name type | `TypeError`. |
| Unknown or hidden name | `ValueError`. Hidden tools stay out of the catalog. |
| Lookup | Skips config checks, authentication, file creation, and tool calls. Ignores mutable runtime state. Rebuild after declaration changes. |
| `ParameterSpec` | Kind, required status, `has_default`, and `default_is_none`. Omits the default value. |
| `TypeSpec` | Fields, containers, literals, and nested `Annotated` descriptions. Records and nested collections use frozen dataclasses and tuples. |

Compare `catalog.spec("counter.write")` and `catalog.help("counter.write")` with `doc("counter.write")` and
the registered names in Vis.

```python
testing.assert_catalog(
    catalog,
    names=["counter.read", "counter.write"],
    mutations=["counter.write"],
)
```

`assert_catalog` checks names, mutation tags, generated help, and unresolved types, including on decorated
methods and nested fields. It accepts opaque data and `Any`. Test runtime validation with calls.

Get names from registration or `apropos()`. Test keyword-only arguments, rejection before I/O, operational
errors, and immutable results. Repo tests cover `spec`, `help`, `doc`, discovery, and invocation through the
host.

For long runs, use the [synchronous monitoring recipe](live-views.md#monitor-a-fixed-build-set) and its
cancellation tests. Keep readers idle during catalog inspection. Report cancellation and return typed data
even with an Activity.
