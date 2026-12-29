"""The summary a tool result prints as.

A tool answers a large mapping or a long list: counters, every field, every row,
and the tail of the runner's own log. Printed, that spends a page of the
model's context on a few facts. A result therefore PRINTS as a few lines. The
value itself is untouched: `print` reads the summary, while keys,
`json.dumps`, comparison, iteration and a checkpoint still see every field, so
code must be written against the fields and not against a print.

Language results keep SDK text outside the mapping. It prints until a field
changes. Renderers build the summary when the value prints. Either way a print
shows what the value holds now.
"""

from __future__ import annotations

import json
from reprlib import recursive_repr

from session_contract import GuestDict, GuestList

TYPE_CHECKING = False
if TYPE_CHECKING:
    from collections.abc import Callable, Collection, Iterable, Mapping
    from typing import TypeAlias, TypeGuard

    from blockether.vis._wire import JSONObject, JSONValue
    from session_contract import GuestValue

    Renderers: TypeAlias = Mapping[str, Callable[[GuestValue], str | None]]
    """The printer of each tool. It raises when an answer has another shape."""

SEPARATOR = " · "
MAX_LINES = 20
MAX_LINE = 200
# The end of the line that stands for the middle of a very long output.
LEFT_OUT = "MB left out of the middle …"
PREVIEW_LIMIT = 120


def fingerprint(value: object) -> int:
    """Hash JSON-shaped data in place, so an edit shows without a kept copy.

    Valid in this process only: string hashes are salted. A container met again
    counts by its first position, so a cycle ends.
    """
    mark = 0
    seen: dict[int, int] = {}
    stack = [value]
    while stack:
        item = stack.pop()
        if isinstance(item, (dict, list, tuple)):
            if id(item) in seen:
                token = ("seen", seen[id(item)])
            else:
                seen[id(item)] = len(seen)
                if isinstance(item, dict):
                    token = tuple(item)
                    stack.extend(item.values())
                else:
                    token = len(item)
                    stack.extend(item)
        elif isinstance(item, int):
            # hash(-1) == hash(-2), so the sign is hashed apart.
            token = (item < 0, abs(item))
        elif isinstance(item, float):
            token = repr(item)
        elif item is None or isinstance(item, (str, bytes)):
            token = item
        else:
            token = id(item)
        mark = hash((mark, type(item), token))
    return mark


class LanguageResult(GuestDict):
    """Flat fields with dot access; print the SDK's text until a field changes."""

    __slots__ = ("_tool", "_mark", "_display")

    def __init__(
        self, mapping: JSONObject, tool: str, display: str, is_edited: bool = False
    ) -> None:
        super().__init__(mapping)
        self._display = display
        self._tool = tool
        # No mark: the text was already stale when this copy was made.
        self._mark = None if is_edited else fingerprint(self)

    def __getattr__(self, key: str) -> JSONValue:
        if not key.startswith("_") and key in self:
            return self[key]
        raise AttributeError(key)

    def _is_edited(self) -> bool:
        return self._mark is None or self._mark != fingerprint(self)

    @recursive_repr("{...}")
    def __repr__(self) -> str:
        if not self._is_edited():
            return self._display
        return summary(dict(self), self._tool, LANGUAGE_RENDERERS)

    # typeshed names `self` in another way in the wrapper.
    __str__ = __repr__  # pyright: ignore[reportAssignmentType]

    def __reduce__(self) -> tuple[object, ...]:
        # Register the empty result before restoring fields that can refer to it.
        return (
            LanguageResult,
            ({}, self._tool, self._display),
            (dict(self), self._is_edited()),
        )

    def __setstate__(self, state: tuple[JSONObject, bool]) -> None:
        fields, edited = state
        self.__init__(fields, self._tool, self._display, edited)


class Printed(GuestDict):
    # ONE tool result whose printed form is its summary. It IS the whole mapping,
    # so `r["passed"]`, `json.dumps(r)` and `r == {...}` behave as before; only a
    # print reads differently. The tool, not the text, is kept, so a print sees
    # the fields as they are then; a copy, a pickle and a checkpoint rebuild it
    # from the same two parts.
    __slots__ = ("_tool",)

    def __init__(self, mapping: JSONObject, tool: str) -> None:
        super().__init__(mapping)
        self._tool = tool

    def __repr__(self) -> str:
        return summary(self, self._tool)

    def __str__(self) -> str:
        # A standalone print has room for details. Containers use the short repr.
        return summary(self, DETAILS.get(self._tool, self._tool))

    def __reduce__(self) -> tuple[object, ...]:
        return Printed, (dict(self), self._tool)


class Data(bytes):
    # ONE attachment read. It IS the bytes, so `.decode()`, slicing, length and
    # `==` behave as for any bytes; only a print reads differently: the text,
    # held to the line budget, or the size of binary data, never a dump.
    __slots__ = ()

    def __repr__(self) -> str:
        return data_summary(self)

    __str__ = __repr__

    def __reduce__(self) -> tuple[object, ...]:
        return Data, (bytes(self),)


class Rows(GuestList):
    # ONE tool result that is a list of rows and prints as one line per row. It
    # IS the whole list, so indexing, iteration, `json.dumps` and comparison
    # behave as before; only a print reads differently.
    __slots__ = ("_tool",)

    def __init__(self, rows: Iterable[JSONValue], tool: str) -> None:
        super().__init__(rows)
        self._tool = tool

    def __repr__(self) -> str:
        return summary(self, self._tool)

    __str__ = __repr__

    def __reduce__(self) -> tuple[object, ...]:
        return Rows, (list(self), self._tool)


def summary(
    value: JSONObject | list[JSONValue], tool: str, own: Renderers | None = None
) -> str:
    """The text one result prints as, or the ordinary repr when nothing fits."""
    text = render(tool, value, own)
    if text is not None:
        return text
    return dict.__repr__(value) if isinstance(value, dict) else list.__repr__(value)


def name(tool: str) -> str:
    """The renderer name of a tool ID: its last dotted segment."""
    return tool.lower().rsplit(".", 1)[-1]


def render(tool: str, value: JSONValue, own: Renderers | None = None) -> str | None:
    """The summary text for one value of `tool`, or None when nothing fits.

    `own` holds renderers for this kind of result; they come first.

    A print never raises: a value whose shape a renderer does not expect prints
    as the ordinary repr it had before the summary existed. An MCP result is
    known by its `op`, so a server tool named like a Vis verb keeps its print.
    """
    op = value.get("op") if isinstance(value, dict) else None
    renderer = (
        (own or {}).get(name(tool))
        or EXACT.get(tool)
        or (OPS.get(op) if isinstance(op, str) else None)
        or RENDERERS.get(name(tool))
    )
    if renderer is None:
        return None
    try:
        text = renderer(value)
    except (AttributeError, IndexError, KeyError, TypeError, ValueError):
        return None
    return None if text is None else clipped(text)


def clipped(text: str) -> str:
    """Hold a summary to the line and column budget; the head always survives."""
    lines = text.splitlines()
    kept = [
        line if len(line) <= MAX_LINE else line[: MAX_LINE - 1] + "…"
        for line in lines[:MAX_LINES]
    ]
    if len(lines) > MAX_LINES:
        kept.append(f"… {len(lines) - MAX_LINES} more lines")
    return "\n".join(kept)


LANGUAGE_FIELDS = {
    "check": ("files", "diagnostics"),
    "check_syntax": ("files", "diagnostics"),
    "lint_code": ("files", "diagnostics"),
    "run_tests": ("total", "passed"),
    "build": ("is_built", "artifacts"),
    "format": ("changed", "unchanged"),
    "format_code": ("changed", "unchanged"),
    "workspace": ("root", "packages"),
}


def language_result(tool: str, value: JSONValue) -> bool:
    """Recognize SDK text only on language tool answers."""
    if not isinstance(value, dict) or not isinstance(value.get("text"), str):
        return False
    operation = name(tool)
    if operation.startswith("repl_"):
        fields = (
            ("id", "value", "is_running")
            if operation == "repl_eval"
            else ("id", "state")
        )
    else:
        fields = LANGUAGE_FIELDS.get(operation)
    return fields is not None and (
        bool(text_of(value.get("language"))) or all(key in value for key in fields)
    )


def result(tool: str, value: JSONValue) -> JSONValue:
    """`value` with a printed summary when its tool and fields support one."""
    if isinstance(value, (LanguageResult, Printed, Rows)) or not isinstance(
        value, (dict, list)
    ):
        return value
    if isinstance(value, dict) and language_result(tool, value):
        fields = value.copy()
        display = text_of(fields.pop("text"))
        return LanguageResult(fields, tool, display)
    if render(tool, value) is None:
        return value
    return wrap_result(tool, value)


def count(value: object) -> int | None:
    return value if type(value) is int and value >= 0 else None


def text_of(value: object) -> str:
    return value if isinstance(value, str) else ""


def one_line(value: object) -> str:
    # A message may carry the runner's whole traceback. The summary keeps its
    # first line, bounded, because the field still holds all of it.
    lines = text_of(value).strip().splitlines()
    line = lines[0].strip() if lines else ""
    return line if len(line) <= MAX_LINE else line[: MAX_LINE - 1] + "…"


def duration(value: object) -> str:
    milliseconds = count(value)
    if milliseconds is None:
        return ""
    return f"{milliseconds}ms" if milliseconds < 1000 else f"{milliseconds / 1000:.2f}s"


def noun(total: int, one: str, many: str) -> str:
    return f"{total} {one if total == 1 else many}"


def site(path: object, line: object, column: object = None) -> str:
    # A finding the tool could not place has line 0 and an empty path: show what
    # is known instead of a meaningless `:0`.
    where = text_of(path)
    number = count(line)
    if number:
        where = f"{where}:{number}" if where else str(number)
        if count(column):
            where = f"{where}:{column}"
    return where


def bounded(lines: list[str], field: str) -> list[str]:
    if len(lines) <= MAX_LINES:
        return lines
    return lines[:MAX_LINES] + [f'… {len(lines) - MAX_LINES} more in result["{field}"]']


def places(row: JSONObject, with_column: bool) -> list[str]:
    """Every place one finding was reported, the first one included."""
    found = [
        site(
            row.get("path"), row.get("line"), row.get("column") if with_column else None
        )
    ]
    also = row.get("also")
    for extra in also if isinstance(also, list) else ():
        if isinstance(extra, dict):
            found.append(
                site(
                    extra.get("path"),
                    extra.get("line"),
                    extra.get("column") if with_column else None,
                )
            )
    return [place for place in found if place]


def repeated(head: str, row: JSONObject, found: list[str]) -> str:
    times = count(row.get("count")) or len(found)
    return f"{head} ×{times}" if times > 1 else head


def finding(row: JSONObject) -> str:
    head = (
        " ".join(
            part
            for part in (
                text_of(row.get("level")),
                text_of(row.get("rule")),
                one_line(row.get("message")),
            )
            if part
        )
        or "finding"
    )
    found = places(row, with_column=True)
    head = repeated(head, row, found)
    return f"{head}: {', '.join(found)}" if found else head


def findings(rows: object) -> list[str]:
    return (
        [finding(row) for row in rows if isinstance(row, dict)]
        if isinstance(rows, list)
        else []
    )


def reported(rows: object) -> int:
    total = 0
    for row in rows if isinstance(rows, list) else ():
        if isinstance(row, dict):
            total += count(row.get("count")) or 1
    return total


def failure(row: JSONObject) -> str:
    name = one_line(row.get("test")) or "test"
    found = places(row, with_column=False)
    head = repeated(f"✗ {name}", row, found)
    if found:
        head = f"{head} {', '.join(found)}"
    message = one_line(row.get("message"))
    return f"{head}: {message}" if message else head


def coverage(value: JSONObject) -> str:
    covered = count(value.get("covered")) or 0
    total = count(value.get("total")) or 0
    unit = text_of(value.get("unit")) or "lines"
    parts = [f"{round(covered * 100 / total)}% of {total} {unit}"] if total else []
    gaps = 0
    files = value.get("files")
    for row in files if isinstance(files, list) else ():
        if isinstance(row, dict) and isinstance(found := row.get("gaps"), list):
            gaps += len(found)
    line = "coverage " + SEPARATOR.join(parts) if parts else "coverage"
    return f"{line} · {noun(gaps, 'gap', 'gaps')}" if gaps else line


def tests(value: JSONObject) -> str | None:
    total, passed = count(value.get("total")), count(value.get("passed"))
    if total is None or passed is None:
        return None
    failed, skipped = count(value.get("failed")) or 0, count(value.get("skipped")) or 0
    parts = [f"{passed} passed"]
    if failed:
        parts.append(f"{failed} failed")
    if skipped:
        parts.append(f"{skipped} skipped")
    clock = duration(value.get("duration_ms"))
    if clock:
        parts.append(clock)
    lines = [SEPARATOR.join(parts)]
    failures = value.get("failures")
    if isinstance(failures, list) and failures:
        lines.extend(
            bounded(
                [failure(row) for row in failures if isinstance(row, dict)], "failures"
            )
        )
    covered = value.get("coverage")
    if isinstance(covered, dict):
        lines.append(coverage(covered))
    return "\n".join(lines)


def lint(value: JSONObject) -> str | None:
    files = count(value.get("files"))
    if files is None:
        return None
    errors, warnings = (
        count(value.get("errors")) or 0,
        count(value.get("warnings")) or 0,
    )
    parts = [noun(files, "file", "files")]
    if errors:
        parts.append(noun(errors, "error", "errors"))
    if warnings:
        parts.append(noun(warnings, "warning", "warnings"))
    if not errors and not warnings:
        parts.append("clean")
    lines = findings(value.get("diagnostics"))
    return "\n".join([SEPARATOR.join(parts), *bounded(lines, "diagnostics")])


def syntax(value: JSONObject) -> str | None:
    files = count(value.get("files"))
    if files is None:
        return None
    total = reported(value.get("diagnostics"))
    parts = [noun(files, "file", "files")]
    parts.append(noun(total, "error", "errors") if total else "clean")
    lines = findings(value.get("diagnostics"))
    return "\n".join([SEPARATOR.join(parts), *bounded(lines, "diagnostics")])


def formatted(value: JSONObject) -> str | None:
    changed, unchanged = value.get("changed"), value.get("unchanged")
    source = text_of(value.get("source"))
    if not isinstance(changed, list) or not isinstance(unchanged, list):
        if not source:
            return None
        changed, unchanged = [], []
    parts = []
    if changed or unchanged:
        parts.append(f"{len(changed)} changed")
        parts.append(f"{len(unchanged)} unchanged")
    if source:
        parts.append(noun(len(source.splitlines()), "line", "lines") + " formatted")
    if value.get("is_written") is True:
        parts.append("written")
    added, removed = (
        count(value.get("lines_added")) or 0,
        count(value.get("lines_removed")) or 0,
    )
    if added or removed:
        parts.append(f"+{added} -{removed} lines")
    if not parts:
        return None
    lines = [SEPARATOR.join(parts)]
    if changed:
        names = [text_of(name) for name in changed if text_of(name)]
        if names:
            lines.append("changed: " + ", ".join(names))
    return "\n".join(lines)


def edited_check(value: JSONObject) -> str | None:
    """A check whose counters may no longer match its findings."""
    text = lint(value)
    if text is None or count(value.get("errors")) or count(value.get("warnings")):
        return text
    total = reported(value.get("diagnostics"))
    if total:
        state = noun(total, "finding", "findings")
    elif value.get("is_clean") is False:
        state = "not clean"
    else:
        return text
    # The head comes first, so this replaces its state and no finding.
    return text.replace("clean", state, 1)


def edited_format(value: JSONObject) -> str | None:
    text = formatted(value)
    if text is None and value.get("changed") == value.get("unchanged") == []:
        return "0 changed · 0 unchanged"
    return text


def edited_build(value: JSONObject) -> str | None:
    """A build: its state and counts, then its findings and its artifacts."""
    built, artifacts = value.get("is_built"), value.get("artifacts")
    if not isinstance(built, bool) and not isinstance(artifacts, list):
        return None
    state = "build"
    if isinstance(built, bool):
        state = "built" if built else "✗ not built"
    made = rows_of(artifacts)
    errors, warnings = count(value.get("errors")), count(value.get("warnings"))
    head = line_of(
        state,
        one_line(value.get("target")),
        noun(len(made), "artifact", "artifacts") if made else "",
        noun(errors, "error", "errors") if errors else "",
        noun(warnings, "warning", "warnings") if warnings else "",
        duration(value.get("duration_ms")),
    )
    lines = findings(value.get("diagnostics"))
    lines.extend(
        line_of(
            one_line(row.get("path")),
            one_line(row.get("kind")),
            size(row.get("size_bytes")),
        )
        for row in made
    )
    room = MAX_LINES - 2
    if len(lines) > room + 1:
        rest = len(lines) - room
        lines = lines[:room] + [f"… {rest} more diagnostics and artifacts in result"]
    return "\n".join([head, *lines])


def rows_of(value: object) -> list[JSONObject]:
    """The mappings of a list answer; anything else is no row at all."""
    return (
        [row for row in value if isinstance(row, dict)]
        if isinstance(value, list)
        else []
    )


def line_of(*parts: str) -> str:
    return SEPARATOR.join(part for part in parts if part)


def shown(value: object) -> str:
    """One line for a plain value, so a summary can name it without a dump."""
    return one_line(value) if isinstance(value, str) else one_line(repr(value))


def listing(found: Iterable[str], field: str) -> str | None:
    """A list answer: one line per row, the tail named."""
    lines = [line for line in found if line]
    if not lines:
        return None
    room = MAX_LINES - 1
    if len(lines) > room:
        lines = lines[:room] + [f'… {len(lines) - room} more in result["{field}"]']
    return "\n".join(lines)


def size(value: object) -> str:
    total = count(value)
    if total is None:
        return ""
    for unit, scale in (("GB", 1 << 30), ("MB", 1 << 20), ("KB", 1 << 10)):
        if total >= scale:
            whole, rest = divmod(total, scale)
            return f"{whole} {unit}" if not rest else f"{total / scale:.1f} {unit}"
    return f"{total} B"


def resource(value: JSONObject) -> str:
    """One search hit: its name and what it is."""
    body = one_line(value.get("body")) or text_of(value.get("kind"))
    return line_of(text_of(value.get("name")), body)


def apropos(value: JSONValue) -> str | None:
    return listing([resource(row) for row in rows_of(value)], "resources")


def member(value: JSONObject) -> str:
    return line_of(
        short_id(value.get("session_id")),
        text_of(value.get("state")),
        text_of(value.get("title")),
    )


def members(value: JSONValue) -> str | None:
    return listing([member(row) for row in rows_of(value)], "members")


def reason(value: object) -> str:
    """A fault is a mapping of its own; its message is what a summary shows."""
    return one_line(value) or one_line(
        value.get("message") if isinstance(value, dict) else ""
    )


def record_lines(value: JSONObject) -> list[str]:
    spent = ""
    used = count(value.get("iterations_used"))
    if used is not None:
        spent = f"{used} iterations"
    head = line_of(
        text_of(value.get("session_id")), text_of(value.get("status")), spent
    )
    lines = [head] if head else []
    for key in ("result", "answer"):
        text = one_line(value.get(key))
        if text:
            lines.append(f"{key}: {text}")
    question = one_line(value.get("question"))
    if question:
        lines.append(f"? {question}")
    for key, mark in (("error", "✗"), ("warning", "!")):
        text = reason(value.get(key))
        if text:
            lines.append(f"{mark} {text}")
    return lines


def records(value: JSONValue) -> str | None:
    return listing(
        [line for row in rows_of(value) for line in record_lines(row)], "records"
    )


def published(value: JSONObject) -> str | None:
    entry = count(value.get("entry_id"))
    if entry is None:
        return None
    ping = value.get("ping")
    targets = len(ping) if isinstance(ping, list) else 0
    tasks = value.get("tasks")
    lines = [
        line_of(
            f"published #{entry}",
            f"thread {count(value.get('thread_id'))}"
            if count(value.get("thread_id"))
            else "",
            "pinged all" if ping == "all" else (f"pinged {targets}" if targets else ""),
            "reply required" if value.get("reply_required") is True else "",
            noun(len(tasks), "task", "tasks")
            if isinstance(tasks, list) and tasks
            else "",
        )
    ]
    title = one_line(value.get("title"))
    if title:
        lines.append(title)
    return "\n".join(lines)


def short_id(value: object) -> str:
    key = text_of(value)
    if len(key) == 36 and key.count("-") == 4:
        return key[:8]
    return key


def agent_id(value: JSONObject) -> str:
    key = text_of(value.get("id"))
    return key.upper() if key.startswith("a") and key[1:].isdigit() else short_id(key)


def preview(text: object) -> str:
    first, _, tail = text_of(text).strip().partition("\n")
    first = first.strip().removeprefix("- ")
    if len(first) <= PREVIEW_LIMIT and not tail:
        return first
    if len(first) >= PREVIEW_LIMIT:
        prefix = first[:PREVIEW_LIMIT]
        end = prefix.rfind(". ")
        if end >= PREVIEW_LIMIT // 3:
            return prefix[:end] + "…"
        first = prefix.rpartition(" ")[0] or prefix[:-1]
    return first.rstrip() + "…"


def agent_summary(value: JSONObject, detailed: bool = False) -> str:
    state = text_of(value.get("status"))
    label = agent_id(value) or short_id(value.get("session_id"))
    mark = {"completed": "✓", "failed": "✗", "cancelled": "×"}.get(state)
    head = f"{mark} {label}" if mark else label
    note = (
        reason(value.get("error"))
        or text_of(value.get("question"))
        or text_of(value.get("answer"))
        or text_of(value.get("result"))
        or reason(value.get("warning"))
        or text_of(value.get("title"))
    )
    if not detailed:
        return line_of(head, "" if state == "completed" else state, preview(note))
    used = count(value.get("iterations_used"))
    heading = line_of(
        head, state, noun(used, "iteration", "iterations") if used is not None else ""
    )
    return clipped(heading + ("\n" + note.strip() if note else ""))


def is_agent(value: object) -> TypeGuard[JSONObject]:
    return (
        isinstance(value, dict)
        and isinstance(value.get("status"), str)
        and ("session_id" in value or agent_id(value).removeprefix("A").isdigit())
    )


def task_line(index: object, outcome: JSONObject, detailed: bool = False) -> str:
    state = text_of(outcome.get("state")) or "done"
    held = outcome.get("value")
    if held is None:
        held = outcome.get("snapshot")
    message = one_line(outcome.get("message")) or reason(outcome.get("error"))
    if is_agent(held) and not message and state in ("done", "running"):
        return agent_summary(held, detailed)
    head = f"#{index} {state}" if index is not None else state
    return line_of(head, message or (shown(held) if held is not None else ""))


def council_entry(row: JSONObject) -> str:
    author = short_id(row.get("author_session_id"))
    if "entry_id" not in row:
        return line_of(f"Thread {row['thread_id']}", preview(row.get("title")), author)
    return line_of(
        f"#{row['entry_id']}",
        author,
        preview(row.get("title")),
        preview(row.get("content")),
    )


def council_page(value: JSONObject) -> str:
    rows = rows_of(value["entries"])
    text = listing([council_entry(row) for row in rows], "entries") or "No entries"
    if value.get("has_more"):
        text += f"\n… more with after={value['after']}"
    return text


def wrapped_rows(rows: list[JSONValue], tool: str, item_tool: str) -> Rows:
    return Rows(
        [Printed(row, item_tool) if isinstance(row, dict) else row for row in rows],
        tool,
    )


def outcome_row(row: JSONValue) -> JSONValue:
    if not isinstance(row, dict):
        return row
    result = Printed(row, "task.operation")
    for field in ("value", "snapshot"):
        if isinstance(part := row.get(field), dict) and is_agent(part):
            result[field] = Printed(part, "agent_result")
    return result


def wrap_result(tool: str, value: JSONObject | list[JSONValue]) -> JSONValue:
    # A list comprehension keeps the rows but discards the outer list's renderer.
    if tool == "task.operation":
        return outcome_row(value)
    if tool in ("council.run", "council.members") and isinstance(value, list):
        return wrapped_rows(
            value, tool, "child_handle" if tool == "council.run" else "member_row"
        )
    if isinstance(value, list):
        return Rows(value, tool)
    result = Printed(value, tool)
    if tool == "task.wait" and isinstance(rows := value.get("outcomes"), list):
        result["outcomes"] = Rows([outcome_row(row) for row in rows], "outcome_rows")
    if tool in ("council.read", "council.threads") and isinstance(
        rows := value.get("entries"), list
    ):
        result["entries"] = wrapped_rows(rows, "entry_rows", "council.get")
    if tool == "council.publish" and isinstance(rows := value.get("tasks"), list):
        result["tasks"] = wrapped_rows(rows, "council.run", "child_handle")
    return result


def waited(value: JSONObject) -> str | None:
    """The answer of a task wait: what ended, and what still runs."""
    done = value.get("done")
    if not isinstance(done, list):
        return None
    running = value.get("pending")
    running = running if isinstance(running, list) else []
    pending = [index for index in running if not isinstance(index, bool)]
    lines = [
        line_of(
            noun(len(done), "done", "done"),
            noun(len(pending), "running", "running"),
        )
    ]
    lines.extend(
        task_line(index, outcome)
        for index, outcome in zip(done, rows_of(value.get("outcomes")))
    )
    lines.extend(f"#{index} running" for index in pending)
    if len(lines) > MAX_LINES:
        gone = len(lines) - MAX_LINES
        lines = lines[:MAX_LINES] + [f"… {gone} more tasks"]
    return "\n".join(lines)


def attachment(value: JSONObject, media: bool) -> str:
    """One stored attachment: what it is called and how big it is."""
    parts = [text_of(value.get("id")), text_of(value.get("filename"))]
    if media:
        parts.append(text_of(value.get("media_type")))
    return line_of(*parts, size(value.get("size")))


def stored(value: JSONValue) -> str | None:
    """The attachments of a session, one line each."""
    return listing(
        [
            attachment(row, False)
            for row in rows_of(value)
            if text_of(row.get("id")) or text_of(row.get("filename"))
        ],
        "attachments",
    )


def one_attachment(value: JSONValue) -> str | None:
    if not isinstance(value, dict) or not (
        text_of(value.get("id")) or text_of(value.get("filename"))
    ):
        return None
    return attachment(value, True)


def repl_eval(value: JSONObject) -> str:
    """What a block answered: the fault, else the value, else the output."""
    lines = []
    error = text_of(value.get("error")).strip()
    if error:
        head, *rest = error.splitlines()
        lines.append("✗ " + head.strip())
        lines.extend("  " + line.rstrip() for line in rest if line.strip())
        lines = bounded(lines, "error")
    for key in ("value", "output"):
        text = text_of(value.get(key)).strip("\n")
        if text:
            lines.extend(bounded(text.splitlines(), key))
    repairs = value.get("repairs")
    if isinstance(repairs, list) and repairs:
        lines.append(
            "↳ repaired: "
            + SEPARATOR.join(one_line(item) for item in repairs if one_line(item))
        )
    if lines:
        return "\n".join(lines)
    return line_of("finished", duration(value.get("duration_ms"))) or "finished"


def repl_session(value: JSONObject) -> str | None:
    """One repl: its language, its id, its known state and where it runs."""
    if not text_of(value.get("id")):
        return None
    state = text_of(value.get("state")) or text_of(value.get("detail"))
    running = value.get("is_running")
    if not state and isinstance(running, bool):
        state = "running" if running else "stopped"
    head = line_of(
        text_of(value.get("language")),
        text_of(value.get("id")),
        state,
        text_of(value.get("directory")),
    )
    return head or None


def shell_head(facts: JSONObject) -> str:
    """One line for a shell task: how it ended, or that it still runs."""
    state = text_of(facts.get("status"))
    code = facts.get("exit")
    clock = duration(facts.get("duration_ms"))
    note = one_line(facts.get("note"))
    if facts.get("timed_out") is True:
        return line_of("✗ timed out", clock, note)
    if state == "failed":
        return line_of("✗ failed", note, clock)
    if state == "stopped":
        return line_of("✗ stopped", clock, note)
    if isinstance(code, int):
        return line_of("✓ exit 0" if code == 0 else f"✗ exit {code}", clock)
    pid = count(facts.get("pid"))
    return line_of("⟳ running", f"pid {pid}" if pid else "", note, clock)


def stream(text: object, field: str, room: int) -> list[str]:
    """The lines of one stream of output, its tail named."""
    lines = text_of(text).splitlines()
    if len(lines) <= room:
        return lines
    cut = next((n for n, line in enumerate(lines) if line.endswith(LEFT_OUT)), None)
    if cut is not None:
        # The end of a very long output says how the command finished.
        return [lines[cut], *lines[max(cut + 1, len(lines) - room) :]]
    return lines[:room] + [f"… {len(lines) - room} more lines in {field}"]


def shell(facts: JSONObject) -> str:
    """One shell task: its state first, then the output that matters first.

    A failing task shows stderr before stdout, so the reason it failed is the
    line that survives when the budget cuts the rest.
    """
    head = shell_head(facts)
    first, second = (
        ("stderr", "stdout") if head.startswith("✗") else ("stdout", "stderr")
    )
    # The note of a long output ends with the path of its log. Do not cut it.
    note = "" if facts.get("status") == "failed" else text_of(facts.get("note"))
    if note in clipped(head):
        note = ""
    lines = [head]
    for key in (first, second):
        room = max(2, MAX_LINES - 1 - len(lines) - bool(note))
        lines.extend(stream(facts.get(key), f".{key}", room))
    head, *rest = clipped("\n".join(lines)).splitlines()
    return "\n".join([head, *filter(None, [note]), *rest])


def shell_print(facts: JSONObject) -> str:
    """A printed shell task: its whole output, as `grep` and `show` print theirs.

    stdout comes first and unchanged, so a character of the print is the same
    character of `.stdout`. stderr follows when there is any. The state comes last,
    and only when the output does not already say that the command worked: a cut in
    the middle of a long print keeps the end.
    """
    head = shell_head(facts)
    has_worked = head.startswith("✓")
    out = text_of(facts.get("stdout")).rstrip("\n")
    err = text_of(facts.get("stderr")).rstrip("\n")
    if has_worked:
        # Progress and warnings. The whole text is the reason only after a failure.
        err = "\n".join(stream(err, ".stderr", MAX_LINES))
    parts = [out] if out.strip() else []
    if err.strip():
        parts.append(f"[stderr]\n{err}")
    note = text_of(facts.get("note"))
    if note and one_line(note) not in head:
        parts.append(note)
    if not parts or not has_worked:
        parts.append(head)
    return "\n".join(parts)


def shell_wait(done: Collection[JSONObject], pending: Collection[JSONObject]) -> str:
    """Several shell tasks: how many ended, and one line each, without output."""
    lines = [
        line_of(
            noun(len(done), "done", "done"),
            noun(len(pending), "running", "running"),
        )
    ]
    lines.extend(shell_head(facts) for facts in list(done) + list(pending))
    if len(lines) > MAX_LINES:
        gone = len(lines) - MAX_LINES
        lines = lines[:MAX_LINES] + [f"… {gone} more tasks"]
    return "\n".join(lines)


def data_summary(data: bytes) -> str:
    """A text read prints as its text; binary data prints as its size."""
    try:
        text = bytes(data).decode("utf-8")
    except UnicodeDecodeError:
        text = None
    if text is None or "\x00" in text:
        return f"<{size(len(data))} binary data>"
    lines = text.splitlines()
    if len(lines) > MAX_LINES:
        rest = len(lines) - (MAX_LINES - 1)
        return clipped("\n".join(lines[: MAX_LINES - 1])) + (
            f"\n… {rest} more lines, {size(len(data))}; .decode() reads all"
        )
    return clipped(text)


def mcp_block(block: JSONValue) -> str:
    """One MCP content block: its text, or what it is and how big."""
    if not isinstance(block, dict):
        return shown(block)
    if block.get("type") == "text":
        return text_of(block.get("text"))
    inner = block.get("resource")
    if not isinstance(inner, dict):
        inner = {}
    if isinstance(text := inner.get("text"), str):
        return text
    data = block.get("data") or inner.get("blob")
    parts = [
        text_of(block.get("type")),
        text_of(block.get("mimeType") or inner.get("mimeType")),
        text_of(block.get("uri") or inner.get("uri")),
        size(len(data) * 3 // 4) if isinstance(data, str) else "",
    ]
    return "[" + line_of(*parts) + "]"


def bounded_text(text: str, field: str) -> str:
    """Text held to the line budget, the tail named by its field."""
    lines = text.strip().splitlines()
    if len(lines) > MAX_LINES:
        rest = len(lines) - (MAX_LINES - 1)
        lines = lines[: MAX_LINES - 1] + [f'… {rest} more lines in result["{field}"]']
    return "\n".join(lines)


def mcp_call(value: JSONObject) -> str:
    """An MCP tool answer: the text of its content, an error marked."""
    blocks = value.get("content")
    blocks = blocks if isinstance(blocks, list) else []
    text = "\n".join(part for part in map(mcp_block, blocks) if part)
    field = "content"
    if not text.strip() and "structured_content" in value:
        text = json.dumps(value["structured_content"], ensure_ascii=False)
        field = "structured_content"
    text = bounded_text(text, field) or "(no content)"
    return f"error: {text}" if value.get("is_error") is True else text


def mcp_prompt(value: JSONObject) -> str:
    """An MCP prompt: its messages as text, after its description."""
    body = bounded_text(text_of(value.get("text")), "text")
    head = one_line(value.get("description"))
    return "\n".join(part for part in (head, body) if part)


OPS: Renderers = {"mcp/call": mcp_call, "mcp/prompt": mcp_prompt}


DETAILS = {"task.operation": "task_detail", "agent_result": "agent_detail"}


# Match full IDs so unrelated tools called run, read or get keep their own output.
EXACT: Renderers = {
    "task.operation": lambda row: task_line(None, row),
    "task.wait": waited,
    "task_detail": lambda row: task_line(None, row, detailed=True),
    "agent_result": agent_summary,
    "agent_detail": lambda row: agent_summary(row, detailed=True),
    "council.run": lambda rows: (
        line_of(*(agent_id(row) for row in rows)) or "No agents"
    ),
    "council.changed": lambda _: "Watching Council",
    "council.read": council_page,
    "council.threads": council_page,
    "council.get": council_entry,
    "child_handle": lambda row: agent_id(row) or "Task",
    "member_row": member,
    "entry_rows": lambda rows: listing([council_entry(row) for row in rows], "entries"),
    "outcome_rows": lambda rows: listing([repr(row) for row in rows], "outcomes"),
}


# Only edited language results use these: other tools may share the short names.
LANGUAGE_RENDERERS: Renderers = {
    "check": edited_check,
    "lint_code": edited_check,
    "format": edited_format,
    "format_code": edited_format,
    "build": edited_build,
}


RENDERERS: Renderers = {
    "run_tests": tests,
    "lint_code": lint,
    "check_syntax": syntax,
    "format_code": formatted,
    "repl_eval": repl_eval,
    "repl_start": repl_session,
    "repl_status": repl_session,
    "repl_connect": repl_session,
    "repl_stop": repl_session,
    "apropos": apropos,
    "members": members,
    "record": records,
    "publish": published,
    "list_attachments": stored,
    "attachments": stored,
    "get_attachment": one_attachment,
    "attachment": one_attachment,
}
