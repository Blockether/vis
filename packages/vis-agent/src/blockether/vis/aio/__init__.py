"""Async operations and entities of the Vis SDK."""

from importlib import import_module as _import_module

from blockether import vis as _sync
from blockether.vis._ops import mirror_class as _mirror_class

__all__ = [name for name in _sync.__all__ if name != "aio"]  # pyright: ignore[reportUnsupportedDunderAll]


def __getattr__(name: str) -> object:
    """Load the async twin of a public SDK object."""
    if name not in __all__:
        raise AttributeError(f"module {__name__!r} has no attribute {name!r}")
    if name in _sync._ENTITIES or name == "Setting":
        value = _mirror_class(getattr(_sync, name))
    elif name in _sync._MODULES:
        value = _import_module(f".{name}", __name__)
    else:
        value = getattr(
            _sync, {"Agent": "AsyncAgent", "Client": "AsyncClient"}.get(name, name)
        )
    globals()[name] = value
    return value


def __dir__() -> list[str]:
    """List the public names without loading their modules."""
    return sorted(set(globals()) | set(__all__))
