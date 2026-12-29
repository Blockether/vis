"""Read and change files under a session root."""

from __future__ import annotations

import builtins
from os import PathLike
from typing import TYPE_CHECKING

from blockether.vis._ops import operation
from blockether.vis._wire import _LazyModule

if TYPE_CHECKING:
    from blockether.vis import Session
    from blockether.vis import _types_generated as _types
else:
    _types = _LazyModule("blockether.vis._types_generated")

__all__ = [
    "read",
    "read_text",
    "write",
    "list",
    "copy",
    "move",
    "remove",
    "mkdir",
    "stat",
    "exists",
]


@operation("fs.read")
def read(path: str | PathLike[str], *, session: Session | None = None) -> bytes:
    """Read the bytes of a file."""
    ...


@operation("fs.read_text")
def read_text(
    path: str | PathLike[str],
    encoding: str = "utf-8",
    *,
    session: Session | None = None,
) -> str:
    """Read and decode a file."""
    ...


@operation("fs.write")
def write(
    path: str | PathLike[str],
    data: str | bytes,
    append: bool = False,
    *,
    session: Session | None = None,
) -> int:
    """Write or append data and return the byte count."""
    ...


@operation("fs.list")
def list(
    path: str | PathLike[str], *, session: Session | None = None
) -> builtins.list[str]:
    """List the names in a directory."""
    ...


@operation("fs.copy")
def copy(
    src: str | PathLike[str],
    dst: str | PathLike[str],
    *,
    session: Session | None = None,
) -> int:
    """Copy a file and return the byte count."""
    ...


@operation("fs.move")
def move(
    src: str | PathLike[str],
    dst: str | PathLike[str],
    *,
    session: Session | None = None,
) -> None:
    """Move a file."""
    ...


@operation("fs.remove")
def remove(path: str | PathLike[str], *, session: Session | None = None) -> bool:
    """Remove a file or empty directory if it exists."""
    ...


@operation("fs.mkdir")
def mkdir(path: str | PathLike[str], *, session: Session | None = None) -> bool:
    """Create a directory and its parents if needed."""
    ...


@operation("fs.stat")
def stat(
    path: str | PathLike[str], *, session: Session | None = None
) -> _types.SdkFsMetadataValue1 | None:
    """Return the kind, size and modification time of a path."""
    ...


@operation("fs.exists")
def exists(path: str | PathLike[str], *, session: Session | None = None) -> bool:
    """Return True when the path exists."""
    ...
