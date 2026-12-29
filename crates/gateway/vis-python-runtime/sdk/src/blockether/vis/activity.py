"""Immutable Activity receipts, counts, grouping and evidence.

For reading event data, see the
[Sessions API guide](https://vis.blockether.com/sessions-api.html#read-activity-and-view-receipts).
For authoring tool presentations, see the
[Activity presentation guide](https://vis.blockether.com/extension-api.html#activity-presentation).
"""

from __future__ import annotations

import inspect
import math
from collections.abc import Callable, Iterable, Mapping
from dataclasses import Field, dataclass, field, fields
from typing import TYPE_CHECKING, ClassVar, Literal, Self, TypeAlias, cast

from blockether.vis._contracts import (
    activity_text_bytes,
    definition,
    valid_handle_id,
    validate,
)

from ._ops import operation
from ._wire import (
    AuthorValue,
    FrozenObject,
    OpenObject,
    _LazyModule,
    apply,
    freeze,
    to_wire,
)

if TYPE_CHECKING:
    from . import _types_generated as _types
    from ._backend import Args
    from ._contracts import SchemaNode
else:
    _types = _LazyModule("blockether.vis._types_generated")

__all__ = [
    "Activity",
    "ActivityBlock",
    "ActivityReceipt",
    "ActivityText",
    "ActivityHeading",
    "ActivityMarkdown",
    "ActivityCode",
    "ActivityDiff",
    "ActivityTable",
    "ActivityFile",
    "ActivityImage",
    "ActivityVideo",
    "ActivityAudio",
    "ActivityProgress",
    "ActivityShellLine",
    "ActivityShell",
    "ActivityTallySegment",
    "ActivityTally",
    "ActivityCompareRow",
    "ActivityCompare",
    "ActivityStep",
    "ActivitySteps",
    "ActivityBadgeItem",
    "ActivityBadge",
    "ActivitySection",
    "ActivityPresentation",
    "publish",
    "ActivityArgumentGroup",
    "ActivityCounts",
    "ActivityDiffLine",
    "ActivityEvidence",
    "ActivityGroup",
    "ActivityProjection",
    "ActivityResource",
    "ActivityRow",
]


def __dir__() -> list[str]:
    """List the Activity records available to readers."""
    return sorted(__all__)


@dataclass(frozen=True, slots=True)
class ActivityResource:
    """A typed reference to a resource involved in an invocation, identified by `id`."""

    type: str
    id: str


@dataclass(frozen=True, slots=True)
class ActivityDiffLine:
    """One classified diff line. `is_redacted` marks content withheld from the receipt."""

    kind: str
    text: str
    is_redacted: bool | None = None


@dataclass(frozen=True, slots=True)
class ActivityEvidence:
    """Text or structured change evidence attached to an invocation.

    Optional counts describe the observed changes. Truncation and redaction flags
    explain why the displayed evidence can be incomplete.
    """

    kind: str
    text: str
    lines: tuple[ActivityDiffLine, ...] | None = None
    additions: int | None = None
    deletions: int | None = None
    modifications: int | None = None
    is_truncated: bool | None = None
    is_redacted: bool | None = None


@dataclass(frozen=True, slots=True)
class ActivityRow:
    """One invocation's lifecycle, outcome and human-readable evidence.

    `id` and `sequence` keep identity and order. `state` describes the outcome.
    `summary` is display text and does not replace the status. Linked receipts appear as
    `children` with their shared `handle_id`. `presentation` contains the content that
    the extension selected. `evidence` keeps what the engine observed.
    """

    id: str
    sequence: int
    operation: str
    presenter: _types.ActivityPresenter
    signal: _types.ActivitySignal
    state: _types.ActivityState
    summary: str
    resources: tuple[ActivityResource, ...]
    evidence: tuple[ActivityEvidence, ...]
    argument_key: str | None = None
    read_key: str | None = None
    handle_id: str | None = None
    group_token: str | None = None
    duration_ms: int | None = None
    result_summary: str | None = None
    error_summary: str | None = None
    summary_format: _types.ActivityTextFormat | None = None
    result_format: _types.ActivityTextFormat | None = None
    is_truncated: bool | None = None
    children: tuple[ActivityRow, ...] | None = None
    presentation: FrozenObject | None = None
    fallback: Mapping[str, str] | None = None

    @classmethod
    def _from_validated(
        cls,
        value: _types.ActivityRow | _types.ActivityChildRow | _types.ActivityLeafRow,
    ) -> Self:
        evidence = tuple(
            apply(
                ActivityEvidence,
                {
                    **item,
                    "lines": tuple(ActivityDiffLine(**line) for line in item["lines"]),
                }
                if "lines" in item
                else item,
            )
            for item in value["evidence"]
        )
        children = (
            {
                "children": tuple(
                    cls._from_validated(child) for child in value["children"]
                )
            }
            if "children" in value
            else {}
        )
        return apply(
            cls,
            {
                **cast("FrozenObject", freeze(value)),
                "resources": tuple(ActivityResource(**r) for r in value["resources"]),
                "evidence": evidence,
                **children,
            },
        )


def _first_invocation_id(row: ActivityRow) -> str:
    return (
        row.children[0]
        if row.children
        and (
            row.handle_id is not None
            or row.presenter == "shell"
            or row.operation == "bash"
        )
        else row
    ).id


def _operation_group_label(operation: str, rows: list[ActivityRow]) -> str:
    labels = definition("activity", "row")["properties"]["operation"][
        "x-vis-group-labels"
    ]
    if operation in labels:
        return labels[operation]
    for row in rows:
        headline = (row.presentation or {}).get("headline", "").strip()
        if headline:
            return headline
    return operation


@dataclass(frozen=True, slots=True)
class ActivityArgumentGroup:
    """One operation with identical complete arguments. All invocation evidence is kept."""

    id: str
    rows: tuple[ActivityRow, ...]


def _argument_groups(
    rows: tuple[ActivityRow, ...],
) -> tuple[ActivityArgumentGroup, ...]:
    grouped: dict[tuple[str | None, str], list[ActivityRow]] = {}
    for row in sorted(rows, key=lambda row: row.sequence):
        key = (row.operation, row.argument_key) if row.argument_key else (None, row.id)
        grouped.setdefault(key, []).append(row)
    return tuple(
        ActivityArgumentGroup(_first_invocation_id(members[0]), tuple(members))
        for members in grouped.values()
    )


@dataclass(frozen=True, slots=True)
class ActivityGroup:
    """One operation across the block, ordered by first invocation.

    Each row of the Shell presenter is in the group of `shell`: a read of or an input to a
    command is a row of that command. Other rows group by exact operation.
    Shell polling remains child evidence. Unknown operations use their exact names.
    Disclosure state belongs to the reader, never to this receipt.
    """

    id: str
    label: str
    rows: tuple[ActivityRow, ...]

    @property
    def argument_groups(self) -> tuple[ActivityArgumentGroup, ...]:
        """Repeated arguments in first-entry order. Unknown argument keys stay separate."""
        return _argument_groups(self.rows)


@dataclass(frozen=True, slots=True)
class ActivityCounts:
    """Invocation counts by lifecycle outcome, distinct from the visible row count."""

    running: int
    succeeded: int
    failed: int
    cancelled: int


@dataclass(frozen=True, slots=True)
class ActivityProjection:
    """One form's Activity receipt.

    For external data, use `from_wire` instead of direct construction. `rows` and nested
    values are immutable. `to_wire` makes an independent, mutable, JSON-compatible copy.
    Grouping properties are computed, not stored.
    """

    state: _types.ActivityState
    counts: ActivityCounts
    rows: tuple[ActivityRow, ...]

    @property
    def groups(self) -> tuple[ActivityGroup, ...]:
        """The same per-operation groups that Companion and TUI use.

        They are not serialized.
        """
        grouped: dict[str, list[ActivityRow]] = {}
        for row in sorted(self.rows, key=lambda row: row.sequence):
            operation = "shell" if row.presenter == "shell" else row.operation
            grouped.setdefault(operation, []).append(row)
        return tuple(
            ActivityGroup(
                _first_invocation_id(rows[0]),
                _operation_group_label(operation, rows),
                tuple(rows),
            )
            for operation, rows in grouped.items()
        )

    @property
    def argument_groups(self) -> tuple[ActivityArgumentGroup, ...]:
        """Exact operation/argument pairs within this block. They are not serialized."""
        return _argument_groups(self.rows)

    @classmethod
    def from_wire(cls, value: object) -> ActivityProjection:
        """Validate a receipt and construct immutable rows and nested records.

        Raises:
            ValueError: The schema, identity uniqueness or presentation bounds
                are invalid.
        """
        projection = validate("activity", "projection", value)
        ids: list[str] = []

        def visit(
            rows: Iterable[
                _types.ActivityRow | _types.ActivityChildRow | _types.ActivityLeafRow
            ],
        ) -> None:
            for row in rows:
                presentation = row.get("presentation")
                for carrier in (row, presentation):
                    if carrier is not None and "handle_id" in carrier:
                        if not valid_handle_id(carrier["handle_id"]):
                            raise ValueError("invalid Activity handle id")
                sections = (
                    [presentation, *presentation.get("sections", [])]
                    if presentation is not None
                    else []
                )
                content = [
                    block for section in sections for block in section["content"]
                ]
                byte_limit = activity_text_bytes()
                if any(
                    len(section[key].encode("utf-8")) > byte_limit
                    for section in sections
                    for key in ("headline", "summary")
                ):
                    raise ValueError("activity headline or summary exceeds bound")
                if presentation is not None and any(
                    len(presentation.get(key, "").encode("utf-8")) > byte_limit
                    for key in ("outcome", "aside")
                ):
                    raise ValueError("activity outcome or aside exceeds bound")
                for block in content:
                    if (
                        block["type"] == "progress"
                        and "value" in block
                        and not 0 <= block["value"] <= cast(float, block.get("total"))
                    ):
                        raise ValueError("invalid activity progress")
                    if block["type"] == "table" and any(
                        len(cells) != len(block["columns"]) for cells in block["rows"]
                    ):
                        raise ValueError("invalid activity table width")
                ids.append(row["id"])
                visit(row.get("children", []))

        visit(projection["rows"])
        if len(set(ids)) != len(ids):
            raise ValueError("invalid activity projection identity")
        return cls(
            projection["state"],
            ActivityCounts(**projection["counts"]),
            tuple(ActivityRow._from_validated(row) for row in projection["rows"]),
        )

    def to_wire(self) -> _types.ActivityProjection:
        """Return a fresh portable receipt without computed reader grouping fields."""
        return cast("_types.ActivityProjection", to_wire(self))


def _bounded_text(value: object, limit: int, name: str) -> None:
    if not isinstance(value, str) or len(value) > limit:
        raise ValueError(f"{name} must be text of at most {limit} characters")


def _one_of(names: Iterable[object]) -> str:
    """The names as prose: `a, b or c`."""
    names = [str(name) for name in names]
    return " or ".join(filter(None, [", ".join(names[:-1]), names[-1]]))


def _activity_rule(*path: str) -> SchemaNode:
    """One rule of the activity schema. It owns each Activity vocabulary and bound."""
    from blockether.vis import _contracts

    return _contracts.rule("activity", *path)


def _activity_text_bytes() -> int:
    """The UTF-8 byte bound of an Activity headline, summary, outcome and aside."""
    from blockether.vis import _contracts

    return _contracts.activity_text_bytes()


def _activity_block(kind: str) -> dict[str, SchemaNode]:
    """The rule of each field of one Activity content block, from the activity schema."""
    from blockether.vis import _contracts

    return _contracts.activity_block(kind)


def _wire_value(value: object) -> AuthorValue:
    if isinstance(value, Mapping):
        return {key: _wire_value(item) for key, item in value.items()}
    if isinstance(value, (tuple, list)):
        return [_wire_value(item) for item in value]
    return value


class _ActivityBlock:
    __slots__ = ()
    __dataclass_fields__: ClassVar[
        dict[str, Field[object]]
    ]  # Each subclass is a dataclass.
    type: ClassVar[str]

    def to_wire(self) -> OpenObject:
        """Return a fresh Activity content block in contract form.

        Host lifecycle fields are not included.
        """
        return {
            "type": self.type,
            **{
                field.name: _wire_value(getattr(self, field.name))
                for field in fields(self)
                if getattr(self, field.name) is not None
            },
        }


@dataclass(frozen=True, slots=True)
class ActivityText(_ActivityBlock):
    """Plain Activity text, never a model message or a question."""

    text: str
    type: ClassVar[str] = "text"

    def __post_init__(self) -> None:
        if not isinstance(self.text, str):
            raise ValueError("Activity text must be text")


@dataclass(frozen=True, slots=True)
class ActivityHeading(ActivityText):
    """Heading for a section of this invocation's current content."""

    type: ClassVar[str] = "heading"


@dataclass(frozen=True, slots=True)
class ActivityMarkdown(ActivityText):
    """Markdown content for this invocation."""

    type: ClassVar[str] = "markdown"


@dataclass(frozen=True, slots=True)
class ActivityCode(ActivityText):
    """Code with an optional language hint.

    ``start_line`` is the line number of the first line: each line then shows its
    number. ``marks`` holds the line numbers to mark, such as the line where a check
    failed. Without ``start_line``, the first line is line 1.
    """

    language: str | None = None
    start_line: int | None = field(default=None, kw_only=True)
    marks: tuple[int, ...] | None = field(default=None, kw_only=True)
    type: ClassVar[str] = "code"

    def __post_init__(self) -> None:
        ActivityText.__post_init__(self)
        if self.language is not None:
            limit = _activity_block(self.type)["language"]["maxLength"]
            _bounded_text(self.language, limit, "Activity language")
        if self.start_line is None and self.marks is None:
            return
        if self.type != "code":
            raise ValueError("Only Activity code takes start_line and marks")
        start = 1 if self.start_line is None else self.start_line
        if type(start) is not int or start < 1:
            raise ValueError("Activity code start_line must be a line number")
        if self.marks is not None:
            end = start + 1 + self.text.count("\n")
            limit = _view_rule("code_marks")["maxItems"]
            if (
                not isinstance(self.marks, (tuple, list))
                or len(self.marks) > limit
                or len(set(self.marks)) != len(self.marks)
                or any(
                    type(one) is not int or not start <= one < end for one in self.marks
                )
            ):
                raise ValueError(
                    "Activity code marks must be distinct line numbers of the code"
                )
            object.__setattr__(self, "marks", tuple(self.marks))


@dataclass(frozen=True, slots=True)
class ActivityDiff(ActivityCode):
    """A diff, not engine-observed file-change evidence."""

    type: ClassVar[str] = "diff"


@dataclass(frozen=True, slots=True)
class ActivityTable(_ActivityBlock):
    """A rectangular table. Input lists are snapshotted as tuples.

    ``paths`` is optional and, when given, holds one path under the session root per row so
    clients can open that row's file. Use an empty string for a row without one.
    """

    columns: tuple[str, ...]
    rows: tuple[tuple[str, ...], ...]
    paths: tuple[str, ...] | None = None
    type: ClassVar[str] = "table"

    def __post_init__(self) -> None:
        if not isinstance(self.columns, (tuple, list)) or not self.columns:
            raise ValueError("Activity table requires at least one column")
        if not isinstance(self.rows, (tuple, list)):
            raise ValueError("Activity table rows must be a list or tuple")
        if any(not isinstance(column, str) for column in self.columns):
            raise ValueError("Activity columns must be text")
        for row in self.rows:
            if not isinstance(row, (tuple, list)) or len(row) != len(self.columns):
                raise ValueError("Activity table row width must match its columns")
            if any(not isinstance(cell, str) for cell in row):
                raise ValueError("Activity cells must be text")
        if self.paths is not None:
            if not isinstance(self.paths, (tuple, list)):
                raise ValueError("Activity table paths must be a list or tuple")
            if any(not isinstance(path, str) for path in self.paths):
                raise ValueError("Activity paths must be text")
            if len(self.paths) != len(self.rows):
                raise ValueError("Activity table paths must match its rows")
        object.__setattr__(self, "columns", tuple(self.columns))
        object.__setattr__(self, "rows", tuple(tuple(row) for row in self.rows))
        if self.paths is not None:
            object.__setattr__(self, "paths", tuple(self.paths))


@dataclass(frozen=True, slots=True)
class ActivityFile(_ActivityBlock):
    """Reference an existing attachment, never an external media URL."""

    attachment_id: str
    label: str
    type: ClassVar[str] = "file"

    def __post_init__(self) -> None:
        rules = _activity_block(self.type)
        _bounded_text(
            self.attachment_id,
            rules["attachment_id"]["maxLength"],
            "Activity attachment id",
        )
        if not self.attachment_id.strip():
            raise ValueError("Activity attachment id must not be blank")
        _bounded_text(self.label, rules["label"]["maxLength"], "Activity label")


@dataclass(frozen=True, slots=True)
class ActivityImage(ActivityFile):
    """Display an existing image attachment."""

    type: ClassVar[str] = "image"


@dataclass(frozen=True, slots=True)
class ActivityVideo(ActivityFile):
    """Display an existing video attachment."""

    type: ClassVar[str] = "video"


@dataclass(frozen=True, slots=True)
class ActivityAudio(ActivityFile):
    """Display an existing audio attachment."""

    type: ClassVar[str] = "audio"


@dataclass(frozen=True, slots=True)
class ActivityProgress(_ActivityBlock):
    """Progress with paired value/total, or an indeterminate indicator when omitted."""

    label: str
    value: int | float | None = None
    total: int | float | None = None
    type: ClassVar[str] = "progress"

    def __post_init__(self) -> None:
        limit = _activity_block(self.type)["label"]["maxLength"]
        _bounded_text(self.label, limit, "Activity label")
        if self.value is None and self.total is None:
            return
        if (
            self.value is None
            or self.total is None
            or type(self.value) not in (int, float)
            or type(self.total) not in (int, float)
            or not math.isfinite(self.value)
            or not math.isfinite(self.total)
            or not 0 <= self.value <= self.total
            or self.total <= 0
        ):
            raise ValueError(
                "Activity progress requires finite 0 <= value <= total and total > 0"
            )


_ActivityStream: TypeAlias = Literal["stdout", "stderr"]


def _activity_line(
    value: str, limit: int, name: str, *, is_tab_allowed: bool = False
) -> None:
    _bounded_text(value, limit, name)
    if len(value.encode("utf-8")) > 4 * limit or any(
        (ord(c) < 32 and not (is_tab_allowed and c == "\t"))
        or ord(c) in (127, 8232, 8233)
        for c in value
    ):
        raise ValueError(f"{name} must be one line without control characters")


@dataclass(frozen=True, slots=True)
class ActivityShellLine:
    """One output line of an ActivityShell. Vis shows ``"stderr"`` lines as errors."""

    text: str
    stream: _ActivityStream = "stdout"

    def __post_init__(self) -> None:
        rules = _activity_block("shell")["output"]
        _activity_line(
            self.text,
            rules["x-vis-max-line-length"],
            "Activity shell line",
            is_tab_allowed=True,
        )
        streams = rules["items"]["properties"]["stream"]["enum"]
        if self.stream not in streams:
            raise ValueError(f"Activity shell stream must be {_one_of(streams)}")


@dataclass(frozen=True, slots=True)
class ActivityShell(_ActivityBlock):
    """A command and its output.

    ``command`` holds one or more stages. Start each later stage with its operator, for
    example ``("cd app", "&& npm test", "| tail -8")``. Vis highlights the operators.
    ``lines`` holds the output in order; a plain string is a stdout line. Keep the end
    of long output and count the dropped lines in ``omitted_lines``. Remove ANSI escape
    codes first. ``exit`` is the exit code of a finished command.
    """

    command: tuple[str, ...]
    lines: tuple[ActivityShellLine, ...] = ()
    omitted_lines: int | None = None
    exit: int | None = None
    type: ClassVar[str] = "shell"

    def __post_init__(self) -> None:
        rules = _activity_block(self.type)
        stages, stage = rules["command"], rules["command"]["items"]
        if (
            not isinstance(self.command, (tuple, list))
            or not stages["minItems"] <= len(self.command) <= stages["maxItems"]
            or any(
                not isinstance(one, str)
                or not stage["minLength"] <= len(one) <= stage["maxLength"]
                for one in self.command
            )
        ):
            raise ValueError(
                f"Activity shell command requires {stages['minItems']} to "
                f"{stages['maxItems']} nonempty stages"
            )
        line_limit = rules["output"]["x-vis-max-lines"]
        if not isinstance(self.lines, (tuple, list)) or len(self.lines) > line_limit:
            raise ValueError(f"Activity shell lines must be at most {line_limit} lines")
        lines = tuple(
            ActivityShellLine(line) if isinstance(line, str) else line
            for line in self.lines
        )
        if any(not isinstance(line, ActivityShellLine) for line in lines):
            raise TypeError("Activity shell lines must be text or ActivityShellLine")
        object.__setattr__(self, "command", tuple(self.command))
        object.__setattr__(self, "lines", lines)
        if self.omitted_lines is not None and (
            type(self.omitted_lines) is not int or self.omitted_lines < 0
        ):
            raise ValueError("Activity shell omitted_lines must be a count")
        if self.exit is not None and type(self.exit) is not int:
            raise ValueError("Activity shell exit must be an integer")

    def to_wire(self) -> OpenObject:
        """Return the wire dict of this shell activity. Each part has the lines of one stream."""
        # Some runtimes have no `itertools`, and an extension of theirs loads this module too.
        parts: list[tuple[str, list[str]]] = []
        for line in self.lines:
            if not parts or parts[-1][0] != line.stream:
                parts.append((line.stream, []))
            parts[-1][1].append(line.text)
        value: OpenObject = {
            "type": self.type,
            "command": list(self.command),
            "output": [
                {"stream": stream, "text": "\n".join(text)} for stream, text in parts
            ],
        }
        if self.omitted_lines is not None:
            value["omitted_lines"] = self.omitted_lines
        if self.exit is not None:
            value["exit"] = self.exit
        return value


def _view_rule(*path: str) -> SchemaNode:
    """One rule of the view schema. It owns the shared component vocabulary."""
    from blockether.vis import _contracts

    return _contracts.rule("view", *path)


def _tone(value: object, name: str) -> None:
    tones = _view_rule("tone")["enum"]
    if value not in tones:
        raise ValueError(f"{name} tone must be {_one_of(tones)}")


def _wire_tone(tone: str) -> _types.ViewTone:
    """The word of a record that `_tone` checked."""
    return cast("_types.ViewTone", tone)


def _label(value: object, rule: SchemaNode, name: str) -> None:
    _bounded_text(value, rule["maxLength"], name)
    if not str(value).strip():
        raise ValueError(f"{name} must not be blank")


@dataclass(frozen=True, slots=True)
class ActivityTallySegment:
    """One count of an ActivityTally, such as the passed tests, and its tone.

    ``tone`` is ``"ok"``, ``"error"``, ``"warn"``, ``"idle"`` or ``"running"``.
    """

    label: str
    count: int
    tone: str

    def __post_init__(self) -> None:
        rules = _view_rule("tally_segment")["properties"]
        _label(self.label, rules["label"], "Activity tally label")
        if type(self.count) is not int or self.count < 0:
            raise ValueError("Activity tally count must be a count")
        _tone(self.tone, "Activity tally")

    def to_wire(self) -> _types.ViewTallySegment:
        """Return a fresh tally segment in contract form."""
        return {
            "label": self.label,
            "count": self.count,
            "tone": _wire_tone(self.tone),
        }


@dataclass(frozen=True, slots=True)
class ActivityTally(_ActivityBlock):
    """Counts as one bar of coloured shares, with each count under it.

    Use it for test results: ``passed`` in ``"ok"``, ``failed`` in ``"error"`` and
    ``skipped`` in ``"idle"``. Give ``total`` while the work runs: the share above the
    sum of the counts shows as still to come.
    """

    segments: tuple[ActivityTallySegment, ...]
    total: int | None = None
    type: ClassVar[str] = "tally"

    def __post_init__(self) -> None:
        rule = _view_rule("tally_segments")
        if (
            not isinstance(self.segments, (tuple, list))
            or not rule["minItems"] <= len(self.segments) <= rule["maxItems"]
            or any(not isinstance(one, ActivityTallySegment) for one in self.segments)
        ):
            raise ValueError(
                f"Activity tally requires {rule['minItems']} to {rule['maxItems']} "
                "ActivityTallySegments"
            )
        object.__setattr__(self, "segments", tuple(self.segments))
        if self.total is not None and (
            type(self.total) is not int
            or self.total < 1
            or self.total < sum(one.count for one in self.segments)
        ):
            raise ValueError(
                "Activity tally total must be at least the sum of its counts"
            )

    def to_wire(self) -> OpenObject:
        """Return the wire dict of this tally."""
        value: OpenObject = {
            "type": self.type,
            "segments": [one.to_wire() for one in self.segments],
        }
        if self.total is not None:
            value["total"] = self.total
        return value


@dataclass(frozen=True, slots=True)
class ActivityCompareRow:
    """One labelled value of an ActivityCompare, such as ``expected`` or ``actual``.

    ``tone`` colours the value: ``"ok"`` for the expected value, ``"error"`` for the
    actual one. ``language`` asks for syntax colours.
    """

    label: str
    text: str
    tone: str | None = None
    language: str | None = None

    def __post_init__(self) -> None:
        rules = _view_rule("compare_row")["properties"]
        _label(self.label, rules["label"], "Activity compare label")
        _bounded_text(self.text, rules["text"]["maxLength"], "Activity compare text")
        if self.tone is not None:
            _tone(self.tone, "Activity compare")
        if self.language is not None:
            _label(self.language, rules["language"], "Activity compare language")

    def to_wire(self) -> _types.ViewCompareRow:
        """Return a fresh comparison row in contract form."""
        value: _types.ViewCompareRow = {"label": self.label, "text": self.text}
        if self.tone is not None:
            value["tone"] = _wire_tone(self.tone)
        if self.language is not None:
            value["language"] = self.language
        return value


@dataclass(frozen=True, slots=True)
class ActivityCompare(_ActivityBlock):
    """Labelled values one under the other, such as a failed check's expected and actual values."""

    rows: tuple[ActivityCompareRow, ...]
    type: ClassVar[str] = "compare"

    def __post_init__(self) -> None:
        rule = _view_rule("compare_rows")
        if (
            not isinstance(self.rows, (tuple, list))
            or not rule["minItems"] <= len(self.rows) <= rule["maxItems"]
            or any(not isinstance(one, ActivityCompareRow) for one in self.rows)
        ):
            raise ValueError(
                f"Activity compare requires {rule['minItems']} to {rule['maxItems']} "
                "ActivityCompareRows"
            )
        object.__setattr__(self, "rows", tuple(self.rows))

    def to_wire(self) -> OpenObject:
        """Return the wire dict of this comparison."""
        return {"type": self.type, "rows": [one.to_wire() for one in self.rows]}


@dataclass(frozen=True, slots=True)
class ActivityStep:
    """One step of ActivitySteps, the same step that a live view shows.

    ``tone`` is ``"ok"``, ``"error"``, ``"warn"``, ``"idle"`` or ``"running"``.
    ``detail`` is short text such as a duration. ``value`` is the share done, 0 to 1.
    """

    id: str
    label: str
    tone: str = "idle"
    detail: str | None = None
    value: float | None = None

    def __post_init__(self) -> None:
        # The schema gives these names no length limit, only text that is not blank.
        for name in ("id", "label"):
            value = getattr(self, name)
            if not isinstance(value, str) or not value.strip():
                raise ValueError(f"Activity step {name} must be text that is not blank")
        _tone(self.tone, "Activity step")
        if self.detail is not None and not (
            isinstance(self.detail, str) and self.detail.strip()
        ):
            raise ValueError("Activity step detail must not be blank")
        if self.value is not None and (
            (type(self.value) is not int and type(self.value) is not float)
            or not 0 <= self.value <= 1
        ):
            raise ValueError("Activity step value must be from 0 to 1")

    def to_wire(self) -> _types.ViewStep:
        """Return a fresh step in contract form."""
        value: _types.ViewStep = {
            "id": self.id,
            "label": self.label,
            "tone": _wire_tone(self.tone),
        }
        if self.detail is not None:
            value["detail"] = self.detail
        if self.value is not None:
            value["value"] = self.value
        return value


@dataclass(frozen=True, slots=True)
class ActivitySteps(_ActivityBlock):
    """Steps and their state, such as the phases of a build."""

    steps: tuple[ActivityStep, ...]
    type: ClassVar[str] = "steps"

    def __post_init__(self) -> None:
        rule = _activity_block(self.type)["steps"]
        if (
            not isinstance(self.steps, (tuple, list))
            or not rule["minItems"] <= len(self.steps) <= rule["maxItems"]
            or any(not isinstance(one, ActivityStep) for one in self.steps)
        ):
            raise ValueError(
                f"Activity steps requires {rule['minItems']} to {rule['maxItems']} "
                "ActivitySteps"
            )
        object.__setattr__(self, "steps", tuple(self.steps))

    def to_wire(self) -> OpenObject:
        """Return the wire dict of these steps."""
        return {"type": self.type, "steps": [one.to_wire() for one in self.steps]}


@dataclass(frozen=True, slots=True)
class ActivityBadgeItem:
    """One short label of an ActivityBadge, with an optional tone."""

    id: str
    label: str
    tone: str | None = None

    def __post_init__(self) -> None:
        # The schema gives these names no length limit, only text that is not blank.
        for name in ("id", "label"):
            value = getattr(self, name)
            if not isinstance(value, str) or not value.strip():
                raise ValueError(
                    f"Activity badge {name} must be text that is not blank"
                )
        if self.tone is not None:
            _tone(self.tone, "Activity badge")

    def to_wire(self) -> _types.ViewBadgeItem:
        """Return a fresh badge in contract form."""
        value: _types.ViewBadgeItem = {"id": self.id, "label": self.label}
        if self.tone is not None:
            value["tone"] = _wire_tone(self.tone)
        return value


@dataclass(frozen=True, slots=True)
class ActivityBadge(_ActivityBlock):
    """Short labels in a row, such as the reasons why tests were skipped."""

    badges: tuple[ActivityBadgeItem, ...]
    type: ClassVar[str] = "badge"

    def __post_init__(self) -> None:
        rule = _activity_block(self.type)["badges"]
        if (
            not isinstance(self.badges, (tuple, list))
            or not rule["minItems"] <= len(self.badges) <= rule["maxItems"]
            or any(not isinstance(one, ActivityBadgeItem) for one in self.badges)
        ):
            raise ValueError(
                f"Activity badge requires {rule['minItems']} to {rule['maxItems']} "
                "ActivityBadgeItems"
            )
        object.__setattr__(self, "badges", tuple(self.badges))

    def to_wire(self) -> OpenObject:
        """Return the wire dict of these badges."""
        return {"type": self.type, "badges": [one.to_wire() for one in self.badges]}


ActivityBlock: TypeAlias = (
    ActivityText
    | ActivityHeading
    | ActivityMarkdown
    | ActivityCode
    | ActivityDiff
    | ActivityTable
    | ActivityFile
    | ActivityImage
    | ActivityVideo
    | ActivityAudio
    | ActivityProgress
    | ActivityShell
    | ActivityTally
    | ActivityCompare
    | ActivitySteps
    | ActivityBadge
)


_ActivitySummaryFormat: TypeAlias = Literal["inline", "markdown"]
_ActivityVerdict: TypeAlias = Literal["passed", "failed"]


@dataclass(frozen=True, slots=True)
class ActivitySection:
    """A visible headline and one-line summary.

    Only the content waits behind disclosure.

    summary_format="markdown" opts into inline Markdown with HTTP(S) links. Unmarked or
    "inline" summaries are literal text. The 512-byte, one-line limit includes Markdown
    source. Images, HTML and block layout are not shown.
    """

    headline: str
    summary: str
    content: tuple[ActivityBlock, ...] = ()
    summary_format: _ActivitySummaryFormat | None = field(default=None, kw_only=True)
    trail: tuple[str, ...] = field(default=(), kw_only=True)

    def __post_init__(self) -> None:
        rule = _activity_rule("section", "properties", "trail")
        if (
            not isinstance(self.trail, (tuple, list))
            or len(self.trail) > rule["maxItems"]
            or any(
                not isinstance(name, str)
                or not 0 < len(name) <= rule["items"]["maxLength"]
                or any(ord(c) < 32 or ord(c) in (127, 8232, 8233) for c in name)
                for name in self.trail
            )
        ):
            raise ValueError(
                f"Activity trail must hold at most {rule['maxItems']} one-line names of "
                f"at most {rule['items']['maxLength']} characters"
            )
        object.__setattr__(self, "trail", tuple(self.trail))
        byte_limit = _activity_text_bytes()
        for name in ("headline", "summary"):
            value = getattr(self, name)
            limit = _activity_rule("section", "properties", name)["maxLength"]
            _bounded_text(value, limit, f"Activity {name}")
            if len(value.encode("utf-8")) > byte_limit or any(
                ord(c) < 32 or ord(c) in (127, 8232, 8233) for c in value
            ):
                raise ValueError(
                    f"Activity {name} must be one line of at most {byte_limit} "
                    "UTF-8 bytes"
                )
        if not self.headline:
            raise ValueError("Activity headline must not be empty")
        if not isinstance(self.content, (tuple, list)) or any(
            not isinstance(block, ActivityBlock) for block in self.content
        ):
            raise TypeError("Activity content must contain typed blocks")
        object.__setattr__(self, "content", tuple(self.content))
        if (
            self.summary_format is not None
            and self.summary_format not in _activity_rule("text_format")["enum"]
        ):
            raise ValueError("Invalid Activity summary_format")

    def to_wire(self) -> _types.ActivitySection:
        """Return fresh portable data, without engine-owned lifecycle fields."""
        value: _types.ActivitySection = {
            "headline": self.headline,
            "summary": self.summary,
            "content": cast(
                "_types.ActivityContent", [block.to_wire() for block in self.content]
            ),
        }
        if self.summary_format is not None:
            value["summary_format"] = self.summary_format
        if self.trail:
            value["trail"] = list(self.trail)
        return value


@dataclass(frozen=True, slots=True)
class ActivityPresentation(ActivitySection):
    """One atomic symbol presentation, optionally linked to a persistent handle.

    Use the same non-secret ``handle_id`` for later receipts of one operation in this
    extension and Python form. Vis shows one current outcome, and it keeps distinct
    details, errors and every invocation in history. Omit it for independent calls. A
    handle is not a label, tool argument or return value.

    Set ``verdict`` when the call finished but reports on checks: ``"failed"`` for
    failing tests or lint findings, ``"passed"`` when every check passed. Vis pins a
    failed verdict in the settled turn's digest until a later run of the same tool
    passes.

    ``outcome`` is one short result line. Vis shows it after an arrow on the closed
    row, for example the last line of command output. ``aside`` is short muted context
    at the right edge of the row, for example a directory or ``"exit 1"``.
    """

    sections: tuple[ActivitySection, ...] = ()
    handle_id: str | None = field(default=None, kw_only=True)
    verdict: _ActivityVerdict | None = field(default=None, kw_only=True)
    outcome: str | None = field(default=None, kw_only=True)
    aside: str | None = field(default=None, kw_only=True)

    def __post_init__(self) -> None:
        ActivitySection.__post_init__(self)
        if not isinstance(self.sections, (tuple, list)) or any(
            type(section) is not ActivitySection for section in self.sections
        ):
            raise TypeError(
                "Activity sections must contain non-nested ActivitySections"
            )
        object.__setattr__(self, "sections", tuple(self.sections))
        if self.handle_id is not None:
            if not isinstance(self.handle_id, str):
                raise TypeError("Activity handle_id must be a string")
            from blockether.vis import _contracts

            if not _contracts.valid_handle_id(self.handle_id):
                limits = _activity_rule("handle_id")
                raise ValueError(
                    "Activity handle_id must be one nonblank line of at most "
                    f"{limits['maxLength']} characters and "
                    f"{limits['x-vis-max-bytes']} UTF-8 bytes"
                )
        verdicts = _activity_rule("verdict")["enum"]
        if self.verdict is not None and self.verdict not in verdicts:
            raise ValueError(f"Activity verdict must be {_one_of(verdicts)}")
        rules = _activity_rule("presentation")["properties"]
        byte_limit = _activity_text_bytes()
        if self.outcome is not None:
            limit = _activity_rule("presentation", "properties", "outcome")["maxLength"]
            _activity_line(self.outcome, limit, "Activity outcome")
            if len(self.outcome.encode("utf-8")) > byte_limit:
                raise ValueError(
                    f"Activity outcome must be at most {byte_limit} UTF-8 bytes"
                )
        if self.aside is not None:
            _activity_line(self.aside, rules["aside"]["maxLength"], "Activity aside")
            if not self.aside or len(self.aside.encode("utf-8")) > byte_limit:
                raise ValueError(
                    f"Activity aside must be nonempty and at most {byte_limit} "
                    "UTF-8 bytes"
                )

    def to_wire(self) -> _types.ActivityPresentation:
        """Return the wire dict of this presentation, with its sections."""
        value: _types.ActivityPresentation = {**ActivitySection.to_wire(self)}
        if self.sections:
            value["sections"] = [section.to_wire() for section in self.sections]
        if self.handle_id is not None:
            value["handle_id"] = self.handle_id
        if self.verdict is not None:
            value["verdict"] = self.verdict
        if self.outcome is not None:
            value["outcome"] = self.outcome
        if self.aside is not None:
            value["aside"] = self.aside
        return value


# The presenter of an activity that names none. The SDK import builds such
# activities, so this name needs no schema read. A test compares it with the schema.
_DEFAULT_ACTIVITY_PRESENTER = "generic"


@dataclass(frozen=True, slots=True)
class Activity:
    """Human-facing symbol presentation. The engine owns identity, timing and outcome.

    Declare Activity on every exported callable, including each object method. Write
    understandable English for people, not Python identifiers or object reprs. Labels
    and headlines use sentence case ("Read file", "Run tests") and keep proper names and
    acronyms. Summaries explain the target, useful counts or outcome. Use render or
    publish for selected content. Return values stay independent.

    show_start=False makes a fast operation end-only: no running row or start callback.
    Use it for quick reads, patches and local lookups. Keep show_start=True for work
    people wait for, such as tests, network requests or transfers. Internal start/end
    tracking still preserves ordering, timing, errors and cancellation. Published
    content is kept but stays hidden until an end-only invocation settles.

    The final presentation must stand alone: name the target and outcome, including
    empty results or failures reported as return values. A normally returned failed
    workflow is still a failed workflow. "Completed" alone is not enough. Label partial
    lists and excerpts, and keep useful counts, errors and changes.

    render is an optional synchronous callback. It receives phase, args, kwargs,
    result and error as keyword arguments. It returns an ActivityPresentation, or
    None to keep the current presentation. It runs on success and failure, and on
    start only when show_start=True. Use publish for intermediate stages
    of long-running tools. Rendering failures never change returns or errors.

    Args:
        presenter: Presentation category. Leave `"generic"` for ordinary tools.
        label: Optional nonblank, single-line label of at most 96 characters.
            Start it with a verb ("Run tests"): the live status line says
            "Vis is running tests".
        render: Synchronous callback accepting `phase`, `args`, `kwargs`, `result`
            and `error` keyword arguments. Return an `ActivityPresentation` or None.
        show_start: Whether readers see a running row before the call settles.

    Raises:
        TypeError: `show_start` is not boolean or `render` is not synchronous/callable.
        ValueError: The presenter is unknown or the label is invalid.
    """

    presenter: str = _DEFAULT_ACTIVITY_PRESENTER
    label: str | None = None
    render: Callable[..., ActivityPresentation | None] | None = None
    show_start: bool = True

    def __post_init__(self) -> None:
        if not isinstance(self.show_start, bool):
            raise TypeError("Activity show_start must be a boolean")
        if self.render is not None and (
            not callable(self.render) or inspect.iscoroutinefunction(self.render)
        ):
            raise TypeError("Activity render must be a synchronous callable")
        if self.presenter != _DEFAULT_ACTIVITY_PRESENTER:
            from blockether.vis import _contracts

            # The activity schema owns the presenter names.
            presenters = _contracts.definition("activity", "presenter")["enum"]
            if self.presenter not in presenters:
                raise ValueError("unknown Activity presenter")
        if self.label is not None:
            limit = _activity_rule("declaration", "properties", "label")["maxLength"]
            if (
                not isinstance(self.label, str)
                or not self.label.strip()
                or len(self.label) > limit
                or "\n" in self.label
                or "\r" in self.label
            ):
                raise ValueError(
                    "Activity label must be one nonblank line of at most "
                    f"{limit} characters"
                )


@dataclass(frozen=True, slots=True)
class ActivityReceipt:
    """Whether Vis accepted the presentation of the current call."""

    is_published: bool

    def __bool__(self) -> bool:
        return self.is_published


def _validate_presentation(args: Args) -> None:
    if not isinstance(args["activity"], ActivityPresentation):
        raise TypeError("activity.publish requires an ActivityPresentation")


@operation(
    "activity.publish",
    validate=_validate_presentation,
    result=lambda raw, _: (
        raw if isinstance(raw, ActivityReceipt) else ActivityReceipt(bool(raw))
    ),
)
def publish(activity: ActivityPresentation) -> ActivityReceipt:
    """Replace the presentation of the current call."""
    ...
