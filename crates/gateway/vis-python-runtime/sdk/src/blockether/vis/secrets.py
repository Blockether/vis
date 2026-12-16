"""Read a secret by handle or write it to a private file."""

from __future__ import annotations

import builtins
import os
from os import PathLike
from pathlib import Path
from typing import TYPE_CHECKING

from blockether.vis._ops import operation

if TYPE_CHECKING:
    from blockether.vis._types_generated import SecretInfo

__all__ = ["get", "list", "reveal", "forget", "write_file"]


@operation("secrets.get")
def get(name: str) -> str | None:
    """Read a named secret in a running block. Never log the value."""
    ...


@operation("secrets.list")
def list() -> builtins.list[SecretInfo]:
    """List the session's secrets without their values."""
    ...


@operation("secrets.reveal")
def reveal(handle: str) -> str | None:
    """Read the secret behind a handle. Never log this value."""
    ...


@operation("secrets.forget")
def forget(handle: str) -> bool:
    """Remove a handle from the secret cache."""
    ...


@operation("secrets.write_file")
def write_file(path: str | PathLike[str], text: str) -> None:
    """Replace a file on the caller's machine. Only its owner can read it."""
    ...


def _write_private_file(path: str | PathLike[str], text: str) -> None:
    """Replace `path` with `text` in one atomic step, readable only by its owner.

    A failure keeps the previous file. A symbolic link writes the file it names.
    Missing parent directories are created owner-only.
    """
    target = Path(path)
    if target.is_symlink():
        target = target.resolve(strict=True)
    for directory in reversed([d for d in target.parents if not d.exists()]):
        directory.mkdir(mode=0o700)
    tmp = target.with_name(f".{target.name}.tmp-{os.urandom(8).hex()}")
    fd = os.open(tmp, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as handle:
            handle.write(text)
            handle.flush()
            os.fsync(handle.fileno())
        os.replace(tmp, target)
    except BaseException:
        tmp.unlink(missing_ok=True)
        raise
