"""Immutable input-form, live-view and view-event records of the HTTP SDK.

`LiveViewRecord` holds the stored state. `blockether.vis.View` is the handle
that an extension writes to.

For reading receipts, see the
[Sessions API guide](https://vis.blockether.com/sessions-api.html#read-activity-and-view-receipts).
For creating interfaces, use the [human-input guide](https://vis.blockether.com/human-input.html)
or [live-view guide](https://vis.blockether.com/live-views.html).
"""

from __future__ import annotations

import os
from collections.abc import Mapping
from dataclasses import dataclass
from typing import Any, ClassVar, Self, cast

from blockether.vis._contracts import validate as _validate
from blockether.vis._wire import freeze as _freeze
from blockether.vis._wire import to_wire as _to_wire
from blockether.vis.errors import ProtocolError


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
    state: Mapping[str, Any] | None = None


@dataclass(frozen=True, slots=True)
class ViewSnapshot(_ViewRecord):
    """A view document kept after close, without open-session IDs or timeout metadata."""

    _definition = "view"
    title: str
    nodes: tuple[Mapping[str, Any], ...]
    description: str | None = None
    state: Mapping[str, Any] | None = None


@dataclass(frozen=True, slots=True)
class LivePatch(_ViewRecord):
    """Ordered semantic updates for `view_id`, ending at sequence `seq`.

    The containing `ViewJournalEvent.first_seq` identifies the first sequence covered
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
class ViewJournalEvent:
    """Typed payload of view.open, view.patch or view.close, not its SSE envelope."""

    kind: str
    view_id: str
    view: InputViewRecord | LiveViewRecord | None = None
    patch: LivePatch | None = None
    result: InputResult | LiveResult | None = None
    first_seq: int | None = None

    @classmethod
    def from_wire(cls, event_type: str, value: Any) -> ViewJournalEvent:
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


SLOTS = ("finish", "input", "error")
"""The slots of a preset, in the order that settings show them."""

SILENT = ""
"""The slot value that plays no sound."""

_ENABLED = "sounds"
_PRESETS = "sound_presets"
_GLOBAL = {"scope": "global"}


@dataclass(frozen=True, slots=True)
class SoundPreset:
    """One preset: a name and one sound for each slot.

    A slot value is `""` for no sound, the name of a built-in preset for the sound of
    that preset in this slot, or the path of a sound file on the gateway machine (`~`
    expands there). Use WAV files: every platform player reads them. A built-in preset
    gives its own name to each slot.
    """

    name: str
    finish: str
    input: str
    error: str
    is_builtin: bool = False


@dataclass(frozen=True, slots=True)
class SoundSettings:
    """The sound settings of the gateway machine."""

    is_enabled: bool
    active: str
    presets: tuple[SoundPreset, ...]

    @property
    def preset(self) -> SoundPreset | None:
        """The active preset, or None when no preset has the active name."""
        return _find(self.presets, self.active)

    @property
    def custom(self) -> tuple[SoundPreset, ...]:
        """Your own presets, in saved order."""
        return tuple(p for p in self.presets if not p.is_builtin)


def _folded(name: str) -> str:
    return name.strip().lower()


def _find(presets: tuple[SoundPreset, ...], name: str) -> SoundPreset | None:
    return next((p for p in presets if _folded(p.name) == _folded(name)), None)


def _row(reply: Any, id: str) -> dict[str, Any]:
    if not isinstance(reply, dict) or reply.get("id") != id:
        raise ProtocolError(f"invalid {id} setting answer")
    return reply


def _name(name: Any) -> str:
    if not isinstance(name, str):
        raise TypeError("a preset name must be text")
    name = name.strip()
    if not name or "\n" in name or "\r" in name:
        raise ValueError("a preset name must be one line of text")
    return name


def _slot_value(slot: str, value: Any) -> str:
    """The wire value of one slot. None is no sound."""
    if value is None:
        return SILENT
    if isinstance(value, os.PathLike):
        value = os.fspath(value)
    if not isinstance(value, str):
        raise TypeError(f"{slot} must be a path, a built-in preset name, '' or None")
    if "\n" in value or "\r" in value:
        raise ValueError(f"{slot} must be one line")
    return value.strip()


def _custom_wire(preset: SoundPreset) -> dict[str, Any]:
    return {
        "name": preset.name,
        "slots": {slot: getattr(preset, slot) for slot in SLOTS},
    }


def _read_sound_settings(enabled: Any, row: Any) -> SoundSettings:
    enabled = _row(enabled, _ENABLED)
    row = _row(row, _PRESETS)
    value = row.get("value")
    options = row.get("editor_options")
    if not isinstance(value, dict) or not isinstance(options, dict):
        raise ProtocolError(f"invalid {_PRESETS} setting answer")
    builtin = tuple(
        SoundPreset(
            name=str(entry["id"]),
            finish=str(entry["id"]),
            input=str(entry["id"]),
            error=str(entry["id"]),
            is_builtin=True,
        )
        for entry in options.get("builtin", [])
    )
    custom = tuple(
        SoundPreset(
            name=str(entry["name"]),
            finish=str(entry.get("slots", {}).get("finish", SILENT)),
            input=str(entry.get("slots", {}).get("input", SILENT)),
            error=str(entry.get("slots", {}).get("error", SILENT)),
        )
        for entry in value.get("custom", [])
    )
    return SoundSettings(
        is_enabled=bool(enabled.get("enabled")),
        active=str(value.get("active", "")),
        presets=builtin + custom,
    )
