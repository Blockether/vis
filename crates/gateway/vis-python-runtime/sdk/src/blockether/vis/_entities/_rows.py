"""The rows that the SDK makes from gateway answers. Only type checkers read them."""

from __future__ import annotations

from typing import TypeAlias, TypedDict

from blockether.vis._types_generated import (
    CapabilitySpeechVoice,
    ExtensionHostAttachmentDescriptor,
    SessionArtifactRow,
    Upload,
)


class VoiceRow(CapabilitySpeechVoice):
    """A voice with the id of the engine that has it."""

    engine: str


class ArtifactRow(SessionArtifactRow):
    """A file of a session with the id of that session."""

    session_id: str


class HostArtifactRow(ExtensionHostAttachmentDescriptor):
    """A file that the host of an extension answers, with the id of its session."""

    session_id: str | None


class UploadRow(Upload):
    """A file for a later turn, with the names that the caller gave."""

    session_id: str
    filename: str
    media_type: str


class PublicationLabels(TypedDict):
    """What the SDK decides about a file before it publishes the file."""

    kind: str
    label: str | None
    audience: str


class PublicationRow(UploadRow, PublicationLabels):
    """A file that the running callback published."""


AttachmentRow: TypeAlias = ArtifactRow | HostArtifactRow | UploadRow | PublicationRow
