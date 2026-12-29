"""Prepare attachment payloads and read host descriptors."""

from __future__ import annotations

import io
import json
import os
from collections.abc import Mapping
from os import PathLike
from typing import (
    TYPE_CHECKING,
    Literal,
    Protocol,
    Self,
    SupportsIndex,
    SupportsInt,
    TypeAlias,
    cast,
    overload,
)

from ._wire import JSONObject, JSONValue

if TYPE_CHECKING:
    from ._entities._rows import ArtifactRow, HostArtifactRow

    _AttachmentRow: TypeAlias = ArtifactRow | HostArtifactRow | Mapping[str, JSONValue]
else:
    _AttachmentRow = Mapping


class _AttachmentLimit(Protocol):
    def attachment_limit(self) -> int | None: ...


class AttachmentImage(Protocol):
    """An image that `Attachment.publish` accepts, such as a Pillow image."""

    @property
    def mode(self) -> str: ...
    @property
    def size(self) -> tuple[int, int]: ...
    def convert(self, mode: str, /) -> Self: ...
    def save(self, fp: io.BytesIO, /, *, format: str) -> None: ...


class AttachmentFigure(Protocol):
    """A figure that `Attachment.publish` accepts, such as a Matplotlib figure."""

    def savefig(self, fname: io.BytesIO, /, *, format: str) -> None: ...


_AttachmentSource = (
    str
    | PathLike[str]
    | bytes
    | bytearray
    | memoryview
    | AttachmentImage
    | AttachmentFigure
    | _AttachmentRow
)
_AttachmentTarget = str | int | _AttachmentRow
_AttachmentVersion = SupportsInt | SupportsIndex | float | str | bytes | bytearray


_ATTACH_AUDIENCES = ("both", "user", "model")

# Pillow encoders by filename suffix. Each other suffix gives a lossless PNG.
_PIL_FORMATS = {
    ".png": "PNG",
    ".jpg": "JPEG",
    ".jpeg": "JPEG",
    ".gif": "GIF",
    ".bmp": "BMP",
    ".webp": "WEBP",
    ".tif": "TIFF",
    ".tiff": "TIFF",
}


def _attachment_row(row: JSONObject) -> JSONObject:
    # The engine sends kebab-case keys; each verb returns snake_case keys.
    return {str(k).replace("-", "_"): v for k, v in dict(row).items()}


@overload
def _attachment_json(
    payload: str, verb: Literal["attach", "get_attachment"]
) -> JSONObject: ...


@overload
def _attachment_json(
    payload: str, verb: Literal["list_attachments"]
) -> list[JSONObject]: ...


def _attachment_json(payload: str, verb: str) -> JSONObject | list[JSONObject]:
    # The host answers JSON text. Name any other answer: a bare JSONDecodeError
    # points at the line of the caller.
    text = str(payload)
    try:
        return json.loads(text)
    except ValueError as error:
        raise RuntimeError(
            f"{verb}: the host answered {type(payload).__name__}, not JSON "
            f"({error}): {text[:200]!r}"
        ) from error


def _attachment_caption(label: object) -> str | None:
    # A caption is exactly one line: a line break breaks the transcript fence.
    text = " ".join(str(label).split()) if label is not None else ""
    return text or None


def _attachment_audience(audience: str | None) -> str:
    text = str(audience if audience is not None else "both").strip().lower()
    if text not in _ATTACH_AUDIENCES:
        raise ValueError(
            "attach: audience must be 'both', 'user' or 'model', got "
            + json.dumps(audience, ensure_ascii=False)
        )
    return text


def _image_bytes(image: AttachmentImage, name: str) -> bytes:
    # The filename chooses the encoder. JPEG has no alpha channel, so a mode that
    # its encoder refuses becomes RGB first.
    encoder = _PIL_FORMATS.get(os.path.splitext(name)[1].lower(), "PNG")
    if encoder == "JPEG" and str(getattr(image, "mode", "")) not in ("RGB", "L"):
        image = image.convert("RGB")
    buffer = io.BytesIO()
    image.save(buffer, format=encoder)
    return buffer.getvalue()


def _attachment_value(
    source: _AttachmentSource, filename: str | None
) -> tuple[bytes | None, str | None, str | None]:
    """Convert a Python-only source; never resolve or open a filesystem path."""
    if isinstance(source, (bytes, bytearray, memoryview)):
        data, name = bytes(source), str(filename) if filename else "artifact"
        return data, name, None
    if hasattr(source, "savefig"):
        buffer = io.BytesIO()
        cast("AttachmentFigure", source).savefig(buffer, format="png")
        data, name = buffer.getvalue(), str(filename) if filename else "figure.png"
        return data, name, None
    if hasattr(source, "save") and hasattr(source, "mode") and hasattr(source, "size"):
        name = str(filename) if filename else "image.png"
        data = _image_bytes(cast("AttachmentImage", source), name)
        return data, name, None
    if not isinstance(source, (str, PathLike)):
        raise TypeError("attach: give a file path or bytes.")
    return None, filename, os.fsdecode(os.fspath(source))


def _attachment_source(
    source: _AttachmentSource, filename: str | None, door: _AttachmentLimit
) -> tuple[bytes | None, str, str | None, int]:
    """Read `source` for `attach`. Return `(data, name, path, size)`.

    `data` is None for a file larger than `door.attachment_limit()` bytes. Such a
    file is not read: the host keeps a reference to `path`.
    """
    data, name, path = _attachment_value(source, filename)
    if path is None:
        assert data is not None and name is not None
        return data, name, None, len(data)
    path = os.path.expanduser(os.path.expandvars(path))
    if os.path.isdir(path):
        raise IsADirectoryError(f"attach: {path} is a directory - attach one file")
    name = str(filename or os.path.basename(path) or "artifact")
    try:
        with open(path, "rb") as file:
            size = os.fstat(file.fileno()).st_size
            most = door.attachment_limit()
            data = None if most is not None and size > most else file.read()
    except FileNotFoundError:
        raise FileNotFoundError(f"attach: no such file: {path}") from None
    return data, name, os.path.abspath(path), size


def _attachment_target(
    verb: str, target: _AttachmentTarget, version: _AttachmentVersion | None
) -> tuple[str, int | None]:
    target_text = (
        (target.get("id") or target.get("filename") or "")
        if isinstance(target, Mapping)
        else target
    )
    if version is None or type(version) is int:
        return str(target_text), version
    # A whole number of each numeric type, such as `numpy.int64(1)` or `1.0`, or its
    # text. `int` decides what a number is; a fraction is refused, not cut.
    refusal = f"{verb}: version must be an integer, got {version!r}"
    try:
        whole = int(version)
    except TypeError:
        raise TypeError(refusal) from None
    except (ValueError, OverflowError):
        raise ValueError(refusal) from None
    if whole != version and not isinstance(version, (str, bytes, bytearray)):
        raise ValueError(refusal)
    return str(target_text), whole
