"""Immutable Activity receipts, counts, grouping and evidence.

For reading event data, see the
[Sessions API guide](https://vis.blockether.com/sessions-api.html#read-activity-and-view-receipts).
For authoring tool presentations, see the
[Activity presentation guide](https://vis.blockether.com/extension-api.html#activity-presentation).
"""

from __future__ import annotations

import json
from collections.abc import Iterable, Mapping
from dataclasses import dataclass
from typing import Any, Self, cast

from blockether.vis._contracts import (
    activity_text_bytes,
    definition,
    valid_handle_id,
    validate,
)

from ._wire import freeze, to_wire

__all__ = [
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
    presenter: str
    signal: str
    state: str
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
    summary_format: str | None = None
    result_format: str | None = None
    is_truncated: bool | None = None
    children: tuple[ActivityRow, ...] | None = None
    presentation: Mapping[str, Any] | None = None

    @classmethod
    def _from_validated(cls, value: Mapping[str, Any]) -> Self:
        evidence = tuple(
            ActivityEvidence(
                **{
                    **item,
                    **(
                        {
                            "lines": tuple(
                                ActivityDiffLine(**line) for line in item["lines"]
                            )
                        }
                        if "lines" in item
                        else {}
                    ),
                }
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
        return cls(
            **{
                **cast(Mapping[str, Any], freeze(value)),
                "resources": tuple(ActivityResource(**r) for r in value["resources"]),
                "evidence": evidence,
                **children,
            }
        )


def _first_invocation_id(row: ActivityRow) -> str:
    return (
        row.children[0]
        if row.children and (row.handle_id is not None or row.operation == "shell")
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
    """One exact operation across the block, ordered by first invocation.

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
    """One form's Activity receipt, optionally a page of its durable history.

    For external data, use `from_wire` instead of direct construction. `rows` and nested
    values are immutable. `to_wire` makes an independent, mutable, JSON-compatible copy.
    Grouping properties are computed, not stored.
    """

    state: str
    counts: ActivityCounts
    rows: tuple[ActivityRow, ...]
    history: Mapping[str, Any] | None = None

    @property
    def groups(self) -> tuple[ActivityGroup, ...]:
        """The same per-operation groups that Companion and TUI use.

        They are not serialized.
        """
        grouped: dict[str, list[ActivityRow]] = {}
        for row in sorted(self.rows, key=lambda row: row.sequence):
            grouped.setdefault(row.operation, []).append(row)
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
    def from_wire(cls, value: Any) -> ActivityProjection:
        """Validate a receipt and construct immutable rows and nested records.

        Raises:
            ValueError: The schema, identity uniqueness, presentation bounds or
                history page limits are invalid.
        """
        validate("activity", "projection", value)
        ids = []
        leaf_count = 0

        def visit(rows: Iterable[Mapping[str, Any]]) -> None:
            nonlocal leaf_count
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
                    len(presentation[key].encode("utf-8")) > byte_limit
                    for key in ("outcome", "aside")
                    if key in presentation
                ):
                    raise ValueError("activity outcome or aside exceeds bound")
                for block in content:
                    if block["type"] == "progress" and "value" in block:
                        if not (0 <= block["value"] <= block["total"]):
                            raise ValueError("invalid activity progress")
                    if block["type"] == "table" and any(
                        len(cells) != len(block["columns"]) for cells in block["rows"]
                    ):
                        raise ValueError("invalid activity table width")
                ids.append(row["id"])
                children = row.get("children", [])
                if not children:
                    leaf_count += 1
                visit(children)

        visit(value["rows"])
        if len(set(ids)) != len(ids) or (
            "history" in value
            and (
                leaf_count
                > definition("activity", "projection")["properties"]["history"][
                    "x-vis-max-page-rows"
                ]
                or (
                    leaf_count > 1
                    and len(
                        json.dumps(
                            value, ensure_ascii=False, separators=(",", ":")
                        ).encode()
                    )
                    > definition("activity", "projection")["properties"]["history"][
                        "x-vis-page-target-bytes"
                    ]
                )
            )
        ):
            raise ValueError("invalid activity projection identity or byte bound")
        return cls(
            value["state"],
            ActivityCounts(**value["counts"]),
            tuple(ActivityRow._from_validated(row) for row in value["rows"]),
            freeze(value["history"]) if "history" in value else None,
        )

    def to_wire(self) -> dict[str, object]:
        """Return a fresh portable receipt without computed reader grouping fields."""
        return to_wire(self)
