"""Speak text and transcribe recordings."""

from __future__ import annotations

from collections.abc import Iterator, Mapping
from dataclasses import dataclass
from pathlib import Path
from typing import TYPE_CHECKING, Any, Unpack

from blockether.vis._ops import Maker, operation

if TYPE_CHECKING:
    from blockether.vis import Session
    from blockether.vis._backend._transport import JobEvent, StreamOptions
    from blockether.vis.types import VoiceModel

__all__ = ["speak", "transcribe", "model", "events", "transcription_events"]


@dataclass(frozen=True, slots=True)
class SpeechAudio:
    """Audio that an engine spoke, as the bytes of one file."""

    content: bytes
    media_type: str
    engine: str | None
    voice: str | None
    seed: int | None

    def save(self, path: str | Path) -> Path:
        """Write the audio to `path`, create missing parents and return the path."""
        target = Path(path)
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes(self.content)
        return target


@dataclass(frozen=True, slots=True)
class Transcript:
    """The text that a transcription engine heard in a recording."""

    text: str
    engine: str | None
    segments: tuple[dict[str, Any], ...] = ()


def _audio(raw: Mapping[str, Any] | SpeechAudio, _: Maker) -> SpeechAudio:
    if isinstance(raw, SpeechAudio):
        return raw
    return SpeechAudio(
        raw["content"],
        raw["media_type"],
        raw.get("engine"),
        raw.get("voice"),
        raw.get("seed"),
    )


def _transcript(raw: Mapping[str, Any] | Transcript, _: Maker) -> Transcript:
    if isinstance(raw, Transcript):
        return raw
    return Transcript(raw["text"], raw.get("engine"), tuple(raw.get("segments") or ()))


@operation("speech.speak", result=_audio)
def speak(
    text: str,
    *,
    voice: str | None = None,
    engine: str | None = None,
    seed: int | None = None,
    timeout: float = 600,
) -> SpeechAudio:
    """Speak text and return the audio."""
    ...


@operation("speech.transcribe", result=_transcript)
def transcribe(
    audio: str | Path | bytes, *, engine: str | None = None, timeout: float = 600
) -> Transcript:
    """Transcribe a recording."""
    ...


@operation("speech.model")
def model(engine: str | None = None, *, prepare: bool = False) -> VoiceModel:
    """Read or prepare a speech model."""
    ...


@operation("speech.events", stream=True)
def events(
    job_id: str,
    *,
    session: Session | str | None = None,
    **options: Unpack[StreamOptions],
) -> Iterator[JobEvent]:
    """Stream synthesis job events.

    In scripts, use the explicit or bound session if there is one. Extensions stream
    global events and cannot pass a session.
    """
    ...


@operation("speech.transcription_events", stream=True)
def transcription_events(
    job_id: str,
    *,
    session: Session | str | None = None,
    **options: Unpack[StreamOptions],
) -> Iterator[JobEvent]:
    """Stream transcription job events.

    In scripts, use the explicit or bound session if there is one. Extensions stream
    global events and cannot pass a session.
    """
    ...
