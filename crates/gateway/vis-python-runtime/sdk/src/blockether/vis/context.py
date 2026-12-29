"""Read facts about the current session and call."""

from __future__ import annotations

import asyncio
from collections.abc import Callable
from concurrent.futures import ThreadPoolExecutor
from contextvars import copy_context
from functools import partial
from pathlib import Path
from typing import Any, TypeVar, TypeVarTuple

from blockether.vis import _binding, errors
from blockether.vis._backend._route_methods import AsyncRoutes, Routes
from blockether.vis._ops import Maker, operation

__all__ = [
    "routes",
    "run_in_thread",
    "session_root",
    "vc_files",
    "project_root",
    "env",
    "call_env",
    "provider",
    "is_detached",
]
_Args = TypeVarTuple("_Args")
_R = TypeVar("_R")


class _RouteDoor:
    def __init__(self, backend: Any) -> None:
        self._backend = backend

    def _request(self, *args: Any, **options: Any) -> Any:
        return self._backend.request(*args, **({"path": {}, "query": {}} | options))

    async def _arequest(self, *args: Any, **options: Any) -> Any:
        return await self._backend.arequest(
            *args, **({"path": {}, "query": {}} | options)
        )


def routes() -> Routes:
    """Return the low-level gateway routes of the current binding."""
    binding = _binding.get("sync")
    if binding.flavor == "host":
        return Routes(_RouteDoor(binding.backend))
    if (current := getattr(binding.backend, "_sdk_routes", None)) is None:
        raise errors.NotSupported("this backend has no gateway routes")
    return current


def _async_routes() -> AsyncRoutes:
    """Return the async low-level gateway routes of the current binding."""
    binding = _binding.get("async")
    if binding.flavor == "host":
        return AsyncRoutes(_RouteDoor(binding.backend))
    if (current := getattr(binding.backend, "_sdk_routes", None)) is None:
        raise errors.NotSupported("this backend has no gateway routes")
    return current


def run_in_thread(fn: Callable[[*_Args], _R], *args: *_Args) -> _R:
    """Run the function in a thread with the current context and return its result."""
    ctx = copy_context()
    with ThreadPoolExecutor(max_workers=1) as pool:
        return pool.submit(ctx.run, partial(fn, *args)).result()


async def _async_run_in_thread(fn: Callable[[*_Args], _R], *args: *_Args) -> _R:
    """Run the function in a thread with the current context and await its result."""
    return await asyncio.to_thread(fn, *args)


def _path(raw: str, _: Maker) -> Path:
    return Path(raw)


def _paths(raw: list[str] | None, _: Maker) -> list[Path] | None:
    return None if raw is None else [Path(path) for path in raw]


@operation("context.session_root", result=_path)
def session_root() -> Path:
    """Return the root of the active session."""
    ...


@operation("context.vc_files", result=_paths)
def vc_files() -> list[Path] | None:
    """List the files under the session root that Git knows."""
    ...


# The names before the session root replaced the workspace. Released
# extensions still call them, so they stay as aliases outside `__all__`.
workspace_root = session_root
workspace_files = vc_files


@operation("context.project_root", result=_path)
def project_root() -> Path:
    """Return the project root of the current extension."""
    ...


@operation("context.env")
def env(name: str, default: str | None = None) -> str | None:
    """Read an environment variable."""
    ...


@operation("context.call_env")
def call_env() -> dict[str, str | None]:
    """Return the environment changes for the current call."""
    ...


@operation("context.provider")
def provider() -> str | None:
    """Return the model provider for the current call, when known."""
    ...


@operation("context.is_detached")
def is_detached() -> bool:
    """Return whether the current call runs in the background."""
    ...
