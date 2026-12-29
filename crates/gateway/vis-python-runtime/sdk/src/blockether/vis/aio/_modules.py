"""Load the async twins of the public SDK modules."""

from __future__ import annotations

from importlib import import_module
from types import ModuleType

from blockether import vis
from blockether.vis._ops import mirror_module


def load(name: str, target: ModuleType | None = None) -> ModuleType:
    """Load a public async module or share its synchronous module."""
    module = import_module(f"{vis.__name__}.{name}")
    if name in {"errors", "providers", "testing", "types", "ui"}:
        return module
    value = mirror_module(module, f"{__package__}.{name}")
    namespace = vars(value)
    if name == "context":
        namespace.update(
            routes=module._async_routes, run_in_thread=module._async_run_in_thread
        )
    elif name == "machine":
        namespace.update(
            install=module._ainstall, ensure_installed=module._aensure_installed
        )
    if (dynamic := vars(module).get("_async_getattr")) is not None:
        namespace["__getattr__"] = dynamic
    if target is None:
        return value
    exported = (*namespace["__all__"], "__all__", "__doc__", "__getattr__")
    vars(target).update(
        (item, namespace[item]) for item in exported if item in namespace
    )
    return target
