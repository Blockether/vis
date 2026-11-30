"""Read and change the sounds of the Vis machine."""

from __future__ import annotations

from os import PathLike
from typing import TYPE_CHECKING

from blockether.vis._ops import Maker, _async_twin, operation

if TYPE_CHECKING:
    from blockether.vis._backend._transport_types import SoundSettings
__all__ = [
    "get",
    "set",
    "presets",
    "preview",
    "save_preset",
    "delete_preset",
    "activate_preset",
]


@operation("sounds.get")
def get() -> SoundSettings:
    """Read the sound settings."""
    ...


@operation("sounds.set")
def set(*, enabled: bool | None = None, preset: str | None = None) -> SoundSettings:
    """Set whether sounds play or select a preset."""
    ...


def _presets(_: object, maker: Maker) -> SoundPresets:
    return _AsyncSoundPresets() if maker.flavor == "async" else SoundPresets()


@operation("sounds.presets", result=_presets)
def presets() -> SoundPresets:
    """Return the preset editor."""
    ...


@operation("sounds.preview")
def preview(slot: str, value: str | PathLike[str] | None) -> bool:
    """Play a sound once."""
    ...


@operation("sounds.save_preset")
def save_preset(
    name: str,
    *,
    finish: str | PathLike[str] | None = "",
    input: str | PathLike[str] | None = "",
    error: str | PathLike[str] | None = "",
    activate: bool = False,
) -> SoundSettings:
    """Save a custom preset."""
    ...


@operation("sounds.delete_preset")
def delete_preset(name: str) -> SoundSettings:
    """Delete a custom preset."""
    ...


@operation("sounds.activate_preset")
def activate_preset(name: str) -> SoundSettings:
    """Select a preset."""
    ...


class SoundPresets:
    """Edit the presets of the bound Vis machine."""

    save = staticmethod(save_preset)
    delete = staticmethod(delete_preset)
    activate = staticmethod(activate_preset)


class _AsyncSoundPresets(SoundPresets):
    save = staticmethod(_async_twin(save_preset))
    delete = staticmethod(_async_twin(delete_preset))
    activate = staticmethod(_async_twin(activate_preset))
