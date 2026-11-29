"""Immutable input-form, live-view and view-event records of the HTTP SDK.

Import them from `blockether.vis.engine`. `LiveViewRecord` is the stored state of a
view that `session.views` reads; `blockether.vis.extension.LiveView` is the handle
that an extension writes to.

For reading receipts, see the
[Sessions API guide](https://vis.blockether.com/sessions-api.html#read-activity-and-view-receipts).
For creating interfaces, use the [human-input guide](https://vis.blockether.com/human-input.html)
or [live-view guide](https://vis.blockether.com/live-views.html).
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass
from typing import Any, ClassVar, Self, cast

from blockether.vis._contracts import validate as _validate
from blockether.vis._wire import freeze as _freeze
from blockether.vis._wire import to_wire as _to_wire


class _ViewRecord:
    __slots__ = ()
    _definition: ClassVar[str]

    @classmethod
    def from_wire(cls, value: Any) -> Self:
        """Validate a raw mapping and return an immutable record.

        Raises:
            ValueError: The mapping does not match this record's View schema.
        """
        _validate("view", cls._definition, value)
        return cls(**_freeze(cast(dict[str, Any], value)))

    def to_wire(self) -> dict[str, object]:
        """Return a fresh JSON-compatible copy, including nested mappings and lists."""
        return cast(dict[str, object], _to_wire(self))


@dataclass(frozen=True, slots=True)
class InputViewRecord(_ViewRecord):
    """An open input form, including its component tree and engine-owned timeout metadata.

    This describes the form, not a person's answers. Public close events do not
    include submitted values. Those values belong to the waiting extension.
    `origin` names the session that asks and, for a child session, its parent session.
    """

    _definition = "input_view"
    id: str
    title: str
    nodes: tuple[Mapping[str, Any], ...]
    submit_label: str
    cancel_label: str
    is_cancellable: bool
    timeout_ms: int
    created_at: int
    description: str | None = None
    source: str | None = None
    session_id: str | None = None
    origin: Mapping[str, Any] | None = None


@dataclass(frozen=True, slots=True)
class LiveViewRecord(_ViewRecord):
    """An open live interface at sequence `seq`, with immutable semantic nodes.

    In your consumer, apply later `LivePatch` operations in sequence order. This
    snapshot does not change itself when another event arrives.
    """

    _definition = "live_view"
    id: str
    title: str
    nodes: tuple[Mapping[str, Any], ...]
    timeout_ms: int
    channel_ids: tuple[str, ...]
    seq: int
    created_at: int
    description: str | None = None
    source: str | None = None
    session_id: str | None = None
    owner: Mapping[str, Any] | None = None
    task_id: str | None = None
    placement: str | None = None
    key: str | None = None
    extension: str | None = None
    is_stale: bool | None = None
    is_reconnectable: bool | None = None
    submissions: tuple[Mapping[str, Any], ...] | None = None
    is_archived: bool | None = None
    is_closed: bool | None = None
    shortcuts: tuple[Mapping[str, Any], ...] | None = None
    agent_note: str | None = None
    surfaces: Mapping[str, Any] | None = None
    icon: str | None = None
    settings_key: str | None = None
    scope: str | None = None
    is_persistent: bool | None = None
    log: tuple[Mapping[str, Any], ...] | None = None
    settings_name: str | None = None
    header: tuple[str, ...] | None = None


@dataclass(frozen=True, slots=True)
class ViewSnapshot(_ViewRecord):
    """A view document kept after close, without open-session IDs or timeout metadata."""

    _definition = "view"
    title: str
    nodes: tuple[Mapping[str, Any], ...]
    description: str | None = None


@dataclass(frozen=True, slots=True)
class LivePatch(_ViewRecord):
    """Ordered semantic updates for `view_id`, ending at sequence `seq`.

    The containing `ViewEvent.first_seq` identifies the first sequence covered
    by a patch event. Operations remain immutable schema-validated mappings.
    """

    _definition = "live_patch"
    view_id: str
    seq: int
    ops: tuple[Mapping[str, Any], ...]


@dataclass(frozen=True, slots=True)
class InputResult(_ViewRecord):
    """Public close receipt. Submitted values belong only to the waiting extension."""

    _definition = "input_result"
    reason: str


@dataclass(frozen=True, slots=True)
class LiveResult(_ViewRecord):
    """A live interface's final outcome and the optional view document kept after close.

    Check `is_completed` and `reason`. Do not assume that every close succeeds.
    `is_from_human` tells a person's close from a programmatic one. `view`,
    `summary`, `error` and attachment metadata can be absent.
    """

    _definition = "live_close"
    view_id: str
    is_completed: bool
    reason: str
    is_from_human: bool
    view: ViewSnapshot | None = None
    note: str | None = None
    elided: tuple[Mapping[str, Any], ...] | None = None
    summary: str | None = None
    artifact_id: str | None = None
    error: str | None = None

    @classmethod
    def from_wire(cls, value: Any) -> Self:
        """Validate a close receipt and decode its optional `ViewSnapshot`.

        Raises:
            ValueError: The receipt or its view document does not match the View
                schema.
        """
        _validate("view", cls._definition, value)
        picture = (
            {"view": ViewSnapshot.from_wire(value["view"])} if "view" in value else {}
        )
        return cls(**{**_freeze(cast(dict[str, Any], value)), **picture})


# The view schema definition of the payload of each View event, by event type.
EVENT_DEFINITIONS = {
    "view.open": "open_event",
    "view.patch": "patch_event",
    "view.close": "close_event",
}


@dataclass(frozen=True, slots=True)
class ViewEvent:
    """Typed payload of view.open, view.patch or view.close, not its SSE envelope."""

    kind: str
    view_id: str
    view: InputViewRecord | LiveViewRecord | None = None
    patch: LivePatch | None = None
    result: InputResult | LiveResult | None = None
    first_seq: int | None = None

    @classmethod
    def from_wire(cls, event_type: str, value: Any) -> ViewEvent:
        """Decode a View event payload, separate from its stream envelope.

        Args:
            event_type: `"view.open"`, `"view.patch"` or `"view.close"`.
            value: The corresponding JSON payload, including its kind and view ID.

        Raises:
            KeyError: The event type is unsupported.
            ValueError: The payload, view identity or patch sequence is invalid.
        """
        _validate("view", EVENT_DEFINITIONS[event_type], value)
        payload: dict[str, Any]
        if event_type == "view.open":
            model = InputViewRecord if value["kind"] == "input" else LiveViewRecord
            document = model.from_wire(value["view"])
            payload, identity = {"view": document}, document.id
        elif event_type == "view.patch":
            document = LivePatch.from_wire(value["patch"])
            if value["first_seq"] > document.seq:
                raise ValueError("invalid View patch sequence")
            payload, identity = (
                {"patch": document, "first_seq": value["first_seq"]},
                document.view_id,
            )
        else:
            if value["kind"] == "input":
                document = InputResult.from_wire(value["result"])
                identity = value["view_id"]
            else:
                document = LiveResult.from_wire(value["result"])
                identity = document.view_id
            payload = {"result": document}
        if value["view_id"] != identity:
            raise ValueError("invalid View identity")
        return cls(kind=value["kind"], view_id=identity, **payload)

    def to_wire(self) -> dict[str, object]:
        """Return this typed View payload as fresh JSON-compatible data."""
        return _to_wire(self)
