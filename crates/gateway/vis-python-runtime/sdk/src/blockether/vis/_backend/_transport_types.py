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
from dataclasses import dataclass
from typing import TYPE_CHECKING, ClassVar, Literal, NotRequired, Self, TypedDict, cast

from blockether.vis._contracts import validate as _validate
from blockether.vis._wire import FrozenObject, JSONValue, OpenObject, build
from blockether.vis._wire import freeze as _freeze
from blockether.vis._wire import to_wire as _to_wire
from blockether.vis.errors import ProtocolError

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types


class _ViewRecord:
    __slots__ = ()
    _definition: ClassVar[str]

    @classmethod
    def from_wire(cls, value: object) -> Self:
        """Validate a raw mapping and return an immutable record.

        Raises:
            ValueError: The mapping does not match this record's View schema.
        """
        _validate("view", cls._definition, value)
        fields = _freeze(cast("OpenObject", value))
        return build(cls, fields, fields)

    def to_wire(self) -> OpenObject:
        """Return a fresh JSON-compatible copy, including nested mappings and lists."""
        return cast("OpenObject", _to_wire(self))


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
    nodes: tuple[FrozenObject, ...]
    submit_label: str
    cancel_label: str
    is_cancellable: bool
    timeout_ms: int
    created_at: int
    description: str | None = None
    source: str | None = None
    session_id: str | None = None
    origin: FrozenObject | None = None


@dataclass(frozen=True, slots=True)
class LiveViewRecord(_ViewRecord):
    """An open live interface at sequence `seq`, with immutable semantic nodes.

    In your consumer, apply later `LivePatch` operations in sequence order. This
    snapshot does not change itself when another event arrives.
    """

    _definition = "live_view"
    id: str
    title: str
    nodes: tuple[FrozenObject, ...]
    timeout_ms: int
    channel_ids: tuple[str, ...]
    seq: int
    created_at: int
    description: str | None = None
    source: str | None = None
    session_id: str | None = None
    owner: FrozenObject | None = None
    task_id: str | None = None
    placement: str | None = None
    key: str | None = None
    extension: str | None = None
    is_stale: bool | None = None
    is_reconnectable: bool | None = None
    submissions: tuple[FrozenObject, ...] | None = None
    is_archived: bool | None = None
    is_closed: bool | None = None
    shortcuts: tuple[FrozenObject, ...] | None = None
    agent_note: str | None = None
    surfaces: FrozenObject | None = None
    icon: str | None = None
    settings_key: str | None = None
    scope: str | None = None
    is_persistent: bool | None = None
    log: tuple[FrozenObject, ...] | None = None
    settings_name: str | None = None
    header: tuple[str, ...] | None = None
    state: FrozenObject | None = None


@dataclass(frozen=True, slots=True)
class ViewSnapshot(_ViewRecord):
    """A view document kept after close, without open-session IDs or timeout metadata."""

    _definition = "view"
    title: str
    nodes: tuple[FrozenObject, ...]
    description: str | None = None
    state: FrozenObject | None = None


@dataclass(frozen=True, slots=True)
class LivePatch(_ViewRecord):
    """Ordered semantic updates for `view_id`, ending at sequence `seq`.

    The containing `ViewJournalEvent.first_seq` identifies the first sequence covered
    by a patch event. Operations remain immutable schema-validated mappings.
    """

    _definition = "live_patch"
    view_id: str
    seq: int
    ops: tuple[FrozenObject, ...]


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
    elided: tuple[FrozenObject, ...] | None = None
    summary: str | None = None
    artifact_id: str | None = None
    error: str | None = None

    @classmethod
    def from_wire(cls, value: object) -> Self:
        """Validate a close receipt and decode its optional `ViewSnapshot`.

        Raises:
            ValueError: The receipt or its view document does not match the View
                schema.
        """
        _validate("view", cls._definition, value)
        raw = cast("OpenObject", value)
        fields = dict(_freeze(raw))
        if "view" in raw:
            fields["view"] = ViewSnapshot.from_wire(raw["view"])
        return build(cls, fields, fields)


# The view schema definition of the payload of each View event, by event type.
EVENT_DEFINITIONS = {
    "view.open": "open_event",
    "view.patch": "patch_event",
    "view.close": "close_event",
}


class _EventData(TypedDict):
    """The payload of a View event. Each event type gives its own keys."""

    kind: str
    view_id: str
    view: object
    patch: NotRequired[object]
    first_seq: int
    result: object
    is_elided: NotRequired[Literal[True]]
    last_seq: NotRequired[int]


@dataclass(frozen=True, slots=True)
class ViewJournalEvent:
    """Typed payload of view.open, view.patch or view.close, not its SSE envelope.

    If `is_elided` is true, the gateway omitted the patch operations. Read the
    current view if you need its state at `last_seq` or later.
    """

    kind: str
    view_id: str
    view: InputViewRecord | LiveViewRecord | None = None
    patch: LivePatch | None = None
    result: InputResult | LiveResult | None = None
    first_seq: int | None = None
    is_elided: Literal[True] | None = None
    last_seq: int | None = None

    @classmethod
    def from_wire(cls, event_type: str, value: object) -> ViewJournalEvent:
        """Decode a View event payload, separate from its stream envelope.

        Args:
            event_type: `"view.open"`, `"view.patch"` or `"view.close"`.
            value: The corresponding JSON payload, including its kind and view ID.

        Raises:
            KeyError: The event type is unsupported.
            ValueError: The payload, view identity or patch sequence is invalid.
        """
        _validate("view", EVENT_DEFINITIONS[event_type], value)
        data = cast("_EventData", value)
        kind, identity = data["kind"], data["view_id"]
        if event_type == "view.open":
            model = InputViewRecord if kind == "input" else LiveViewRecord
            view = model.from_wire(data["view"])
            event, found = cls(kind, identity, view=view), view.id
        elif event_type == "view.patch":
            first = data["first_seq"]
            if "patch" not in data:
                last = data.get("last_seq")
                if last is None or first > last:
                    raise ValueError("invalid View patch sequence")
                return cls(
                    kind, identity, first_seq=first, is_elided=True, last_seq=last
                )
            if "is_elided" in data or "last_seq" in data:
                raise ValueError("invalid View patch elision")
            patch = LivePatch.from_wire(data["patch"])
            if first > patch.seq:
                raise ValueError("invalid View patch sequence")
            event = cls(kind, identity, patch=patch, first_seq=first)
            found = patch.view_id
        elif kind == "input":
            # The result of a form does not name its view.
            closed = InputResult.from_wire(data["result"])
            event, found = cls(kind, identity, result=closed), identity
        else:
            result = LiveResult.from_wire(data["result"])
            event, found = cls(kind, identity, result=result), result.view_id
        if found != identity:
            raise ValueError("invalid View identity")
        return event

    def to_wire(self) -> OpenObject:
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


def _row(reply: object, id: str) -> dict[str, JSONValue]:
    if not isinstance(reply, dict) or reply.get("id") != id:
        raise ProtocolError(f"invalid {id} setting answer")
    return reply


def _name(name: object) -> str:
    if not isinstance(name, str):
        raise TypeError("a preset name must be text")
    name = name.strip()
    if not name or "\n" in name or "\r" in name:
        raise ValueError("a preset name must be one line of text")
    return name


def _slot_value(slot: str, value: object) -> str:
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


def _custom_wire(preset: SoundPreset) -> _types.PresetsValueCustomItem:
    slots: dict[str, str] = {
        "finish": preset.finish,
        "input": preset.input,
        "error": preset.error,
    }
    return {"name": preset.name, "slots": slots}


def _read_sound_settings(switch: object, presets: object) -> SoundSettings:
    enabled = _row(switch, _ENABLED)
    row = _row(presets, _PRESETS)
    if not isinstance(row.get("value"), dict) or not isinstance(
        row.get("editor_options"), dict
    ):
        raise ProtocolError(f"invalid {_PRESETS} setting answer")
    value = cast("_types.PresetsValue", row["value"])
    options = cast("_types.PresetsOptions", row["editor_options"])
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
            finish=entry.get("slots", {}).get("finish", SILENT),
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
