"""Read the Python configuration of the current project."""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Literal

from blockether.vis._ops import Maker, operation

__all__ = ["environment", "dependency_sync", "runtime"]


@dataclass(frozen=True, slots=True)
class PythonRuntime:
    """Where the Vis that hosts this call keeps its Python.

    `launcher` is the command that runs this Vis again, from any directory. It
    is empty when the process has no Vis. `python_executable` and
    `uv_executable` are the bundled programs, or None when the host does not
    know them. `shared_packages` is the directory of the Vis shared packages.

    Build each command with `python()` or `uv()`. These go through the
    launcher, so the package index, the bytecode cache and the shared package
    workflow of Vis apply. A direct call of `uv_executable` does not apply them.
    """

    launcher: tuple[str, ...]
    python_executable: Path | None
    uv_executable: Path | None
    shared_packages: Path

    def python(self, *args: str, shared: bool = False) -> list[str]:
        """Return the command that runs Vis Python with `args`, like `vis-agent python`.

        With `shared=True`, Python sees the Vis shared packages and not the
        project's `.venv`, like `vis-agent python --shared`.
        """
        if not self.launcher:
            raise RuntimeError(
                "vis.python.runtime found no Vis in this process; install vis-agent "
                "or put it on PATH."
            )
        mode = ("--shared",) if shared else ()
        return [*self.launcher, "python", *mode, *args]

    def uv(self, *args: str, shared: bool = False) -> list[str]:
        """Return the command that runs the bundled uv with `args`, like `vis-agent python uv`."""
        return self.python("uv", *args, shared=shared)


def _runtime(raw: Mapping[str, Any] | PythonRuntime, _: Maker) -> PythonRuntime:
    if isinstance(raw, PythonRuntime):
        return raw
    return PythonRuntime(
        launcher=tuple(raw.get("launcher") or ()),
        python_executable=Path(found)
        if (found := raw.get("python_executable"))
        else None,
        uv_executable=Path(found) if (found := raw.get("uv_executable")) else None,
        shared_packages=Path(raw["shared_packages"]),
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
