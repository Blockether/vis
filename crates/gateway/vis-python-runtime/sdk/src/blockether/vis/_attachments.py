"""Prepare attachment payloads and read host descriptors."""

from __future__ import annotations

import base64
import io
import json
import math
import mimetypes
import os
from collections.abc import Callable, Mapping
from os import PathLike
from typing import (
    TYPE_CHECKING,
    Any,
    Literal,
    Protocol,
    Self,
    SupportsIndex,
    SupportsInt,
    cast,
    overload,
)

from ._wire import JSONValue

if TYPE_CHECKING:
    from ._entities.view import View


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
    | Mapping[str, object]
)
_AttachmentTarget = str | int | Mapping[str, object]
_AttachmentVersion = SupportsInt | SupportsIndex | float | str | bytes | bytearray


class _AttachmentPresenter(Protocol):
    def __call__(
        self,
        row: dict[str, Any],
        /,
        *,
        name: str,
        data: bytes | None,
        size: int,
        label: str | None,
        audience: str,
        display: JSONValue,
        is_document: JSONValue,
        path: str | None,
    ) -> object: ...


_ATTACH_AUDIENCES = ("both", "user", "model")

_ATTACH_KEYWORDS = ("source", "filename", "kind", "media_type", "label", "audience")

# A near-miss keyword folds onto the keyword that it means, so the call does not
# fail. The same idea named twice is refused: that is two answers to one question.
_ATTACH_ALIASES = {
    "name": "filename",
    "file_name": "filename",
    "fname": "filename",
    "path": "source",
    "file": "source",
    "src": "source",
    "title": "label",
    "caption": "label",
    "description": "label",
    "alt": "label",
    "mime": "media_type",
    "mime_type": "media_type",
    "content_type": "media_type",
    "type": "kind",
}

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


def _attachment_row(row: Mapping[str, JSONValue]) -> dict[str, Any]:
    # The engine sends kebab-case keys; each verb returns snake_case keys.
    return {str(k).replace("-", "_"): v for k, v in dict(row).items()}


@overload
def _attachment_json(
    payload: str, verb: Literal["attach", "get_attachment"]
) -> dict[str, JSONValue]: ...


@overload
def _attachment_json(
    payload: str, verb: Literal["list_attachments"]
) -> list[dict[str, JSONValue]]: ...


def _attachment_json(
    payload: str, verb: str
) -> dict[str, JSONValue] | list[dict[str, JSONValue]]:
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


def _attachment_keywords(
    given: dict[str, _AttachmentSource | None],
    aliases: Mapping[str, _AttachmentSource | None],
) -> dict[str, _AttachmentSource | None]:
    """Fold each alias of `aliases` into `given`, the map of the main keywords."""
    for spelled in sorted(aliases):
        canonical = _ATTACH_ALIASES.get(spelled)
        if canonical is None:
            raise TypeError(
                f"attach: no keyword '{spelled}'. Keywords: "
                + ", ".join(_ATTACH_KEYWORDS)
                + "."
            )
        if given[canonical] is not None:
            raise TypeError(
                f"attach: {canonical} named twice, as '{spelled}' and as "
                f"'{canonical}' - pass one."
            )
        given[canonical] = aliases[spelled]
    return given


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


def _gateway_source(source: _AttachmentSource, filename: object) -> dict[str, Any]:
    """Encode Python objects and let the gateway reject unsupported JSON values."""
    if not (
        isinstance(source, (str, PathLike, bytes, bytearray, memoryview))
        or hasattr(source, "savefig")
        or all(hasattr(source, part) for part in ("save", "mode", "size"))
    ):
        return {"path": source}
    data, name, path = _attachment_value(
        source, filename if isinstance(filename, str) else None
    )
    if data is None:
        return {"path": path}
    return {"base64": base64.b64encode(data).decode("ascii"), "filename": name}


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


def _gateway_target(
    verb: str, target: _AttachmentTarget, version: _AttachmentVersion | None
) -> tuple[_AttachmentTarget, object]:
    """Convert values JSON cannot carry. The gateway checks the other values."""
    if version is not None and (
        type(version) not in (int, bool, float, str, list, tuple, dict)
        or (isinstance(version, float) and not math.isfinite(version))
    ):
        _, version = _attachment_target(verb, "", version)
    return dict(target) if isinstance(target, Mapping) else str(target), version


def _app_media_type() -> str:
    """The media type of an app attachment row. The view schema owns it."""
    from blockether.vis import _contracts

    return _contracts.definition("view", "app_attachment")["contentMediaType"]


def _attachment_verbs(
    host: Callable[[], Any],
    *,
    present: _AttachmentPresenter | None = None,
    open_app: Callable[[Mapping[str, Any], Mapping[str, Any]], Any] | None = None,
    gateway: bool = False,
) -> tuple[Callable[..., Any], ...]:
    """Build the five attachment verbs over one host door.

    `host()` answers the host of the call. `present(row, **facts)`, when given,
    shows a stored artifact to the person: `py3` prints a transcript
    fence. `open_app` opens a view in the `py3` session.
    """

    def attach(
        source: _AttachmentSource | None = None,
        filename: str | None = None,
        kind: str | None = None,
        media_type: str | None = None,
        label: str | None = None,
        audience: str = "both",
        *,
        on_event: Callable[[Any], object] | None = None,
        on_reload: Callable[[Any], object] | None = None,
        **aliases: _AttachmentSource | None,
    ) -> dict[str, Any] | View:
        """Store an artifact as a durable attachment of the running block, or open an app.

        `source` is required: a path, bytes, a Matplotlib figure or a Pillow image.
        The engine stores the artifact with the running `py3` block.
        A second attachment under the same `filename` is the next version of that
        artifact. `audience` is `both`, `user` or `model`; a PDF or HTML document
        is for the user only.

        A file larger than the attachment limit is not read: the engine keeps a
        reference to its path, for people only.

        A near-miss keyword means the keyword that it resembles: `name` is
        `filename`, `path` is `source`, `title` is `label`, `mime` is `media_type`
        and `type` is `kind`.

        Returns the descriptor dict: id, filename, version, media_type, kind, size
        and audience. Every read function takes it as its target.

        An app declaration from `vis.ui.app(...)` opens an app and answers its
        `View` handle. The app row from `list_attachments()` answers a handle
        for that app again. An app takes the hooks `on_event` and `on_reload`.
        `on_event(event)` runs for each human change, submit, activate or shortcut,
        as with `View.open`. `on_reload(app)` runs after a reload of the extension
        disconnected the app: it opens the app with its key again. It is a function at
        module level, because Vis finds it by its name in the new code. `app` has
        `key`, `view_id`, `session_id`, `session_root` and `project_root`.
        """
        is_app = isinstance(source, Mapping) and (
            source.get("placement") == "attachment"
            or source.get("media_type") == _app_media_type()
        )
        if gateway:
            options = {
                "filename": filename,
                "media_type": media_type,
                "kind": kind,
                "audience": audience,
                "label": label,
                **aliases,
            }
            # Callbacks are Python code. Only tell the gateway which were supplied.
            hooks = [
                key
                for key, value in (("on_event", on_event), ("on_reload", on_reload))
                if value is not None
            ]
            request: dict[str, Any] = {"options": options, "hooks": hooks}
            if is_app and open_app is not None:
                return open_app(cast("Mapping[str, Any]", source), request)
            if source is not None:
                # Choose a codec if we were given a Python image. The gateway still
                # sees all original options and decides which filename is valid.
                shown_name = filename or next(
                    (
                        aliases[key]
                        for key in ("file_name", "fname", "name")
                        if key in aliases
                    ),
                    None,
                )
                request.update(_gateway_source(source, shown_name))
            for key in ("path", "file", "src"):
                value = aliases.get(key)
                if value is not None and not isinstance(value, str):
                    converted = _gateway_source(value, filename)
                    options[key] = converted.get("path", converted)
            return _attachment_row(_attachment_json(host().attach(request), "attach"))
        if aliases:
            given = _attachment_keywords(
                {
                    "source": source,
                    "filename": filename,
                    "kind": kind,
                    "media_type": media_type,
                    "label": label,
                },
                aliases,
            )
            source = given["source"]
            filename = cast("str | None", given["filename"])
            kind = cast("str | None", given["kind"])
            media_type = cast("str | None", given["media_type"])
            label = cast("str | None", given["label"])
        # The gateway door refuses the same values.
        for option, value in (("kind", kind), ("media_type", media_type)):
            if value is not None and not isinstance(value, str):
                raise TypeError(f"attach: {option} must be a string.")
        # `source` has a default only so that `path=` and `file=` can name it.
        if source is None:
            raise TypeError(
                "attach: source is required - a confined path, bytes, an image "
                "or a figure object (path=/file= reach it too)."
            )
        if isinstance(source, Mapping) and (
            source.get("placement") == "attachment"
            or source.get("media_type") == _app_media_type()
        ):
            if (filename, kind, media_type, label) != (None,) * 4 or audience != "both":
                raise TypeError(
                    "attach: an app takes no filename, kind, media_type, label "
                    "or audience."
                )
            for name, hook in (("on_event", on_event), ("on_reload", on_reload)):
                if hook is not None:
                    raise TypeError(
                        f"attach: {name} is only for an extension: the app door of "
                        "py3 takes no callback."
                    )
            if open_app is None:
                raise TypeError("attach: open an app with View.attach")
            return open_app(source, {})
        for name, hook in (("on_event", on_event), ("on_reload", on_reload)):
            if hook is not None:
                raise TypeError(f"attach: {name} is only for an app")
        door = host()
        data, name, path, size = _attachment_source(source, filename, door)
        caption = _attachment_caption(label)
        options = {
            "base64": None if data is None else base64.b64encode(data).decode("ascii"),
            "path": None if data is not None else path,
            "filename": name,
            "media_type": media_type,
            "media_type_hint": mimetypes.guess_type(name)[0],
            "kind": kind,
            "audience": _attachment_audience(audience),
            "label": caption,
        }
        send = door.attach_reference if data is None else door.attach
        row = _attachment_row(
            _attachment_json(
                send({k: v for k, v in options.items() if v is not None}), "attach"
            )
        )
        # The engine adds what only a transcript fence needs.
        display, is_document = row.pop("display", None), row.pop("is_document", False)
        if present is not None:
            present(
                row,
                name=name,
                data=data,
                size=size,
                label=caption,
                audience=options["audience"],
                display=display,
                is_document=is_document,
                path=path,
            )
        return row

    def list_attachments(name: str | None = None) -> list[dict[str, Any]]:
        """List the artifact descriptors of this session, oldest first.

        The list includes the artifacts that the running block attached. With `name`,
        it lists the versions of that one artifact.
        """
        if gateway:
            return [
                _attachment_row(row)
                for row in _attachment_json(
                    host().list_attachments(name), "list_attachments"
                )
            ]
        payload = _attachment_json(host().list_attachments(), "list_attachments")
        rows = [_attachment_row(row) for row in payload]
        if name is None:
            return rows
        versions = [row for row in rows if row.get("filename") == str(name)]
        return sorted(versions, key=lambda row: int(row.get("version") or 1))

    def get_attachment(
        target: _AttachmentTarget, version: _AttachmentVersion | None = None
    ) -> dict[str, Any]:
        """Return the descriptor of one artifact, without its bytes.

        `target` is a filename, an id or a descriptor. A filename means the latest
        version, unless you give `version`. A negative version counts back.
        """
        wanted = (
            _gateway_target("get_attachment", target, version)
            if gateway
            else _attachment_target("get_attachment", target, version)
        )
        payload = host().get_attachment(*wanted)
        return _attachment_row(_attachment_json(payload, "get_attachment"))

    def read_attachment(
        target: _AttachmentTarget, version: _AttachmentVersion | None = None
    ) -> bytes:
        """Return the bytes of one artifact. `target` works as in `get_attachment`."""
        wanted = (
            _gateway_target("read_attachment", target, version)
            if gateway
            else _attachment_target("read_attachment", target, version)
        )
        encoded = host().read_attachment(*wanted)
        return base64.b64decode(encoded) if encoded else b""

    def show_attachment(
        target: _AttachmentTarget, version: _AttachmentVersion | None = None
    ) -> dict[str, str | int]:
        """Show a stored image to the model for the next request only.

        `target` works as in `get_attachment`. Returns the id, filename, media_type
        and size of the queued image.
        """
        wanted = (
            _gateway_target("show_attachment", target, version)
            if gateway
            else _attachment_target("show_attachment", target, version)
        )
        shown = list(host().show_attachment(*wanted))
        return dict(zip(("id", "filename", "media_type", "size"), shown, strict=True))

    return attach, list_attachments, get_attachment, read_attachment, show_attachment
