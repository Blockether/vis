"""List and run the keybindings of a session."""

from __future__ import annotations

import builtins
from typing import TYPE_CHECKING

from blockether.vis._ops import operation

if TYPE_CHECKING:
    from blockether.vis import Session
    from blockether.vis.types import Keybinding, KeybindingRunResult

__all__ = ["list", "run"]


@operation("keybindings.list")
def list(session: Session | None = None) -> builtins.list[Keybinding]:
    """List the keybindings available to a session."""
    ...


@operation("keybindings.run")
def run(
    extension: str, key: str, group: str | None = None, session: Session | None = None
) -> KeybindingRunResult:
    """Run one extension keybinding."""
    ...
