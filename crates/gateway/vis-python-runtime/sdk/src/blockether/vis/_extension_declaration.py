"""The type of the root of `extension.json`. Only type checkers read it.

The generator has no type for an object that names some keys and gives the others a type, as
`implementations` does. A test compares the keys. The small runtime cannot make such a type, so
no module loads this one at run time.
"""

from __future__ import annotations

from typing import TYPE_CHECKING, Literal, NotRequired, TypedDict

from ._wire import JSONValue

if TYPE_CHECKING:
    from . import _types_generated as _types


class _Implementations(TypedDict, total=False):
    python: str


ExtensionDeclaration = TypedDict(
    "ExtensionDeclaration",
    {
        "$defs": NotRequired[dict[str, JSONValue]],
        "contract_version": Literal[1, 2],
        "name": str,
        "description": str,
        "version": NotRequired[str],
        "category": NotRequired[str],
        "alias": NotRequired[str],
        "activation": NotRequired["_types.ExtensionCallback"],
        "context": NotRequired["_types.ExtensionCallback"],
        "prompt": NotRequired[str],
        "prompt_audience": NotRequired[str],
        "hooks": NotRequired["list[_types.ExtensionHook]"],
        "slash_commands": NotRequired["list[_types.ExtensionSlashCommand]"],
        "keybindings": NotRequired["list[_types.ExtensionKeybinding]"],
        "settings": NotRequired["list[_types.ExtensionSetting]"],
        "permissions": NotRequired["_types.ExtensionPermissions"],
        "skills": NotRequired[list[JSONValue]],
        "tools": "list[_types.ExtensionTool]",
        "groups": NotRequired["list[_types.ExtensionToolGroup]"],
        "implementations": _Implementations,
        "runtime": NotRequired[str],
        "apps": NotRequired["list[_types.ExtensionApp]"],
        "app_actions": NotRequired["list[_types.ExtensionAppAction]"],
        "automations": NotRequired["list[_types.ExtensionAutomation]"],
        "providers": NotRequired["list[_types.ExtensionProvider]"],
        "network_filters": NotRequired["list[_types.ExtensionNetworkFilter]"],
    },
)
