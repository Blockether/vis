"""Read the Python configuration of the current project."""

from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path
from typing import Literal, TypedDict

from blockether.vis._ops import Maker, operation

__all__ = ["environment", "dependency_sync", "runtime"]


@dataclass(frozen=True, slots=True)
class PythonRuntime:
    """Where the Vis that hosts this call keeps its Python.

    `launcher` is the command that runs this Vis again, from any directory. It
    is empty when the process has no Vis. `python_executable` and
    `uv_executable` are host-reported paths, or None when not available. A
    package worker reports its own interpreter and no host launcher or installer.
    These paths describe the host, not the current project's environment.
    """

    launcher: tuple[str, ...]
    python_executable: Path | None
    uv_executable: Path | None


class _RuntimeRow(TypedDict, total=False):
    launcher: list[str]
    python_executable: str
    uv_executable: str | None


def _runtime(raw: _RuntimeRow | PythonRuntime, _: Maker) -> PythonRuntime:
    if isinstance(raw, PythonRuntime):
        return raw
    return PythonRuntime(
        launcher=tuple(raw.get("launcher") or ()),
        python_executable=Path(found)
        if (found := raw.get("python_executable"))
        else None,
        uv_executable=Path(found) if (found := raw.get("uv_executable")) else None,
    )


@operation("python.environment")
def environment() -> Literal["project", "shared"]:
    """Return the Python environment mode."""
    ...


@operation("python.dependency_sync")
def dependency_sync() -> Literal["auto", "never"]:
    """Return the dependency sync mode."""
    ...


@operation("python.runtime", result=_runtime)
def runtime() -> PythonRuntime:
    """Return the paths and commands for this Vis runtime."""
    ...
