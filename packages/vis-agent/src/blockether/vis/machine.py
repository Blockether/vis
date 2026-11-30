"""Install Vis and read or change the names of this machine and its agent."""

from __future__ import annotations

import asyncio

from blockether.vis._ops import operation

__all__ = [
    "name",
    "set_name",
    "clear_name",
    "agent_name",
    "set_agent_name",
    "install",
    "ensure_installed",
]


def install(*, force: bool = False) -> str:
    """Download the engine of this SDK now and return its launcher path."""
    from blockether.vis._backend import _install

    return _install.install(force=force)


def ensure_installed() -> str:
    """Return a matching launcher path and download the engine if necessary."""
    from blockether.vis._backend import _install

    return _install.ensure_installed()


async def _ainstall(*, force: bool = False) -> str:
    return await asyncio.to_thread(install, force=force)


async def _aensure_installed() -> str:
    return await asyncio.to_thread(ensure_installed)


@operation("machine.name")
def name() -> str | None:
    """Read the configured machine name."""
    ...


@operation("machine.set_name")
def set_name(name: str) -> str | None:
    """Set the machine name."""
    ...


@operation("machine.clear_name")
def clear_name() -> str | None:
    """Clear the machine name."""
    ...


@operation("machine.agent_name")
def agent_name() -> str:
    """Read the configured agent name."""
    ...


@operation("machine.set_agent_name")
def set_agent_name(name: str, *, locked: bool | None = None) -> str:
    """Set the agent name. Omit `locked` to keep the current lock."""
    ...
