"""Python APIs for agents, plugins and scripts."""

from importlib import import_module as _import_module
from typing import TYPE_CHECKING as _TYPE_CHECKING

if _TYPE_CHECKING:
    from blockether.vis import (
        access,
        activity,
        aio,
        brand,
        context,
        contracts,
        errors,
        events,
        fs,
        hitl,
        hooks,
        keybindings,
        machine,
        notify,
        providers,
        python,
        secrets,
        slash,
        sounds,
        speech,
        state,
        testing,
        tools,
        types,
        ui,
    )
    from blockether.vis._agent import Agent, AsyncAgent
    from blockether.vis._client import AsyncClient, Client
    from blockether.vis._client_factory import create_async_client, create_client
    from blockether.vis._declare import Plugin, Setting
    from blockether.vis._entities.attachment import Attachment
    from blockether.vis._entities.council import Council
    from blockether.vis._entities.inputrequest import InputRequest
    from blockether.vis._entities.model import Model
    from blockether.vis._entities.session import Session
    from blockether.vis._entities.shell import Shell
    from blockether.vis._entities.space import Space
    from blockether.vis._entities.view import View
    from blockether.vis._entities.voice import Voice

_ENTITIES = {
    "Attachment": "attachment",
    "Council": "council",
    "Space": "space",
    "InputRequest": "inputrequest",
    "Model": "model",
    "Session": "session",
    "Shell": "shell",
    "View": "view",
    "Voice": "voice",
}
_OBJECTS = {
    "Plugin": "_declare",
    "Setting": "_declare",
    "Client": "_client",
    "create_client": "_client_factory",
    "create_async_client": "_client_factory",
    "AsyncClient": "_client",
    "Agent": "_agent",
    "AsyncAgent": "_agent",
}
_MODULES = {
    "access",
    "activity",
    "brand",
    "context",
    "contracts",
    "errors",
    "events",
    "fs",
    "hitl",
    "hooks",
    "keybindings",
    "machine",
    "notify",
    "providers",
    "python",
    "secrets",
    "slash",
    "sounds",
    "speech",
    "state",
    "testing",
    "tools",
    "types",
    "ui",
}

__all__ = [
    "Agent",
    "AsyncAgent",
    "AsyncClient",
    "Attachment",
    "Client",
    "create_client",
    "create_async_client",
    "Council",
    "Plugin",
    "Space",
    "InputRequest",
    "Model",
    "Session",
    "Setting",
    "Shell",
    "View",
    "Voice",
    "access",
    "activity",
    "aio",
    "brand",
    "context",
    "contracts",
    "errors",
    "events",
    "fs",
    "hitl",
    "hooks",
    "keybindings",
    "machine",
    "notify",
    "providers",
    "python",
    "secrets",
    "slash",
    "sounds",
    "speech",
    "state",
    "testing",
    "tools",
    "types",
    "ui",
]


def __getattr__(name: str) -> object:
    """Load a public object on its first use."""
    if name in _ENTITIES:
        value = getattr(_import_module(f"._entities.{_ENTITIES[name]}", __name__), name)
    elif name in _OBJECTS:
        value = getattr(_import_module(f".{_OBJECTS[name]}", __name__), name)
    elif name in _MODULES or name == "aio":
        value = _import_module(f".{name}", __name__)
    else:
        raise AttributeError(f"module {__name__!r} has no attribute {name!r}")
    globals()[name] = value
    return value


def __dir__() -> list[str]:
    """List the public names without loading their modules."""
    return sorted(set(globals()) | set(__all__))
