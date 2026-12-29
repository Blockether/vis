"""Voices that Vis can use for speech."""

from __future__ import annotations

import builtins
from pathlib import Path
from typing import TYPE_CHECKING, TypeAlias, cast

from blockether.vis._entities._data import field
from blockether.vis._ops import Entity, Maker, operation

if TYPE_CHECKING:
    from blockether.vis._entities._rows import VoiceRow

_UNSET = cast(str | None, object())


def _voice(raw: VoiceRow, maker: Maker) -> Voice:
    return maker.make(Voice, raw)


def _voices(raw: list[VoiceRow], maker: Maker) -> list[Voice]:
    return maker.many(Voice, raw)


_Record: TypeAlias = "VoiceRow"

if TYPE_CHECKING:
    _Base: TypeAlias = Entity[_Record]
else:
    # The small runtime cannot subscript a class of its own.
    _Base = Entity


class Voice(_Base):
    """A voice and the speech engine that can use it."""

    label: str = field("label", "The name shown for this voice.")
    engine: str = field("engine", "The id of the speech engine.")
    language: str | None = field("language", "The language of the voice.", None)
    is_imported: bool = field(
        "is_imported", "Whether the voice came from an imported recording.", False
    )
    clip_text: str | None = field("clip_text", "The text spoken in the sample.", None)
    license: str | None = field("license", "The license of the voice.", None)

    @property
    def name(self) -> str:
        """Return the name of this voice."""
        return self.label

    @property
    def transcript(self) -> str | None:
        """Return the text of the recording, if known."""
        return self.clip_text

    @classmethod
    @operation("Voice.list", kind="classmethod", result=_voices)
    def list(cls) -> builtins.list[Voice]:
        """List the voices Vis can use."""
        ...

    @classmethod
    @operation("Voice.get", kind="classmethod", result=_voice)
    def get(cls, id: str) -> Voice:
        """Get the voice with this id."""
        ...

    @classmethod
    @operation("Voice.create", kind="classmethod", result=_voice)
    def create(
        cls,
        recording: str | Path | bytes,
        name: str,
        *,
        language: str | None = None,
        transcript: str | None = None,
        engine: str | None = None,
    ) -> Voice:
        """Make a voice from a recording. Without `engine`, the gateway selects one."""
        ...

    @operation("Voice.update", kind="method", result=_voice)
    def update(
        self,
        *,
        name: str | None = _UNSET,
        language: str | None = _UNSET,
        transcript: str | None = _UNSET,
        engine: str | None = None,
    ) -> Voice:
        """Change a voice. An omitted field keeps its value; None clears it."""
        ...

    @operation(
        "Voice.delete",
        kind="method",
        result=lambda raw, maker: raw["is_forgotten"] if isinstance(raw, dict) else raw,
    )
    def delete(self, *, engine: str | None = None) -> bool:
        """Delete this voice and report whether it was present."""
        ...

    @operation("Voice.sample", kind="method")
    def sample(self, *, engine: str | None = None) -> bytes:
        """Read the audio sample of this voice."""
        ...
