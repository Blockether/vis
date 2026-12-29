"""Files that belong to a Vis session or callback."""

from __future__ import annotations

import builtins
from os import PathLike
from typing import TYPE_CHECKING, Self, TypeAlias

import blockether.vis as _vis
from blockether.vis._entities._data import field
from blockether.vis._ops import Entity, Maker, operation
from blockether.vis.types import AttachmentFigure, AttachmentImage

if TYPE_CHECKING:
    from blockether.vis._binding import Binding
    from blockether.vis._types_generated import SessionArtifactRow, SessionArtifacts


def _attachment(raw: SessionArtifactRow, maker: Maker) -> Attachment:
    return maker.make(Attachment, raw)


def _attachments(
    raw: SessionArtifacts | list[SessionArtifactRow], maker: Maker
) -> list[Attachment]:
    return maker.many(Attachment, raw["artifacts"] if isinstance(raw, dict) else raw)


_Record: TypeAlias = "SessionArtifactRow"


class Attachment(Entity[_Record]):
    """A file with its session and attachment metadata."""

    session_id: str | None = field(
        "session_id", "The id of the session with the file.", None
    )
    turn_id: str | None = field("turn_id", "The id of the turn with the file.", None)
    iteration_id: str | None = field(
        "iteration_id", "The id of the iteration with the file.", None
    )
    index: int | None = field(
        "index", "The position of the file in the iteration.", None
    )
    filename: str | None = field("filename", "The name of the file.", None)
    media_type: str | None = field("media_type", "The media type of the file.", None)
    kind: str | None = field("kind", "The kind of attachment.", None)
    label: str | None = field("label", "The label shown to the user.", None)
    audience: str | None = field("audience", "The audience of the attachment.", None)
    version: int | None = field("version", "The version of the file.", None)
    size: int | None = field("size", "The size of the file in bytes, when known.", None)

    @classmethod
    def _from_wire(cls, data: object, binding: Binding) -> Self:
        if isinstance(data, dict):
            data = {"id": data.get("attachment_id") or data.get("upload_id"), **data}
        return super()._from_wire(data, binding)

    @classmethod
    @operation("Attachment.publish", kind="classmethod", result=_attachment)
    def publish(
        cls,
        source: str
        | bytes
        | bytearray
        | memoryview
        | PathLike[str]
        | AttachmentFigure
        | AttachmentImage,
        *,
        filename: str | None = None,
        kind: str | None = None,
        media_type: str | None = None,
        label: str | None = None,
        audience: str | None = None,
    ) -> Attachment:
        """Publish a file as output of the running callback."""
        ...

    @classmethod
    @operation("Attachment.upload", kind="classmethod", result=_attachment)
    def upload(
        cls,
        content: bytes,
        *,
        filename: str,
        media_type: str,
        session: _vis.Session | None = None,
    ) -> Attachment:
        """Upload a file for use in a later turn."""
        ...

    @classmethod
    @operation("Attachment.list", kind="classmethod", result=_attachments)
    def list(
        cls,
        *,
        name: str | None = None,
        turns: object = None,
        session: _vis.Session | None = None,
    ) -> builtins.list[Attachment]:
        """List the attachments that match the name and turns."""
        ...

    @classmethod
    @operation("Attachment.get", kind="classmethod", result=_attachment)
    def get(
        cls,
        target: str | int,
        version: int | None = None,
        session: _vis.Session | None = None,
    ) -> Attachment:
        """Get an attachment and optionally select a version."""
        ...

    @operation("Attachment.read", kind="method")
    def read(self) -> bytes:
        """Read the content of the file."""
        ...

    @operation("Attachment.show", kind="method", result=_attachment)
    def show(self) -> Attachment:
        """Show this attachment to the user."""
        ...
