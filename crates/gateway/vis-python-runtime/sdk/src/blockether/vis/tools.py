"""Find and run tools of the bound session."""

from __future__ import annotations

from typing import Any

from blockether.vis._ops import Maker, _async_twin, operation

__all__ = ["call", "get"]


class ToolNamespace:
    """A tool name or a group of names. Lookup does not check that a tool exists."""

    def __init__(self, name: str) -> None:
        if (
            not isinstance(name, str)
            or not name
            or any(not part for part in name.split("."))
        ):
            raise ValueError("expected a tool name such as 'board.read'")
        self._name = name

    def __getattr__(self, name: str) -> ToolNamespace:
        if name.startswith("_"):
            raise AttributeError(name)
        return type(self)(f"{self._name}.{name}")

    def __call__(self, *args: Any, **kwargs: Any) -> Any:
        return call(self._name, args, kwargs)

    def __repr__(self) -> str:
        return f"<Vis tool {self._name}>"


class _AsyncToolNamespace(ToolNamespace):
    async def __call__(self, *args: Any, **kwargs: Any) -> Any:
        return await _acall(self._name, args, kwargs)


@operation("tools.call")
def call(name: str, args: tuple[Any, ...], kwargs: dict[str, Any]) -> Any:
    """Call a tool by its full name with its positional and keyword arguments."""
    ...


_acall = _async_twin(call)


def _namespace(raw: str, maker: Maker) -> ToolNamespace:
    cls = _AsyncToolNamespace if maker.flavor == "async" else ToolNamespace
    return cls(raw)


@operation("tools.get", result=_namespace)
def get(name: str) -> ToolNamespace:
    """Find a tool or a group of tools by name."""
    ...


def _async_getattr(name: str) -> ToolNamespace:
    if name.startswith("_"):
        raise AttributeError(name)
    return _AsyncToolNamespace(name)


def __getattr__(name: str) -> ToolNamespace:
    if name.startswith("_"):
        raise AttributeError(name)
    return ToolNamespace(name)
