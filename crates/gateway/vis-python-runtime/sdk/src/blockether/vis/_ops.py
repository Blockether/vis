"""Declare each public operation one time and get its sync callable and its async twin.

``@operation("fs.read")`` takes a stub that only declares the signature. The sync callable
binds the arguments, resolves ``session`` and the entity, calls the bound backend and converts
the wire result. ``mirror_module`` and ``mirror_class`` build ``blockether.vis.aio`` from the
same declarations, so the two flavors have the same names and signatures by construction.
"""

from __future__ import annotations

import asyncio
import functools
import inspect
import types
from collections.abc import AsyncGenerator, Callable, Generator
from contextlib import aclosing, closing
from dataclasses import dataclass
from typing import Any, Literal, TypeVar, cast

from blockether.vis import _binding, errors
from blockether.vis._binding import Binding

_F = TypeVar("_F", bound=Callable[..., Any])

Kind = Literal["function", "classmethod", "method", "constructor"]
Converter = Callable[[Any, "Maker"], Any]


@dataclass(frozen=True, slots=True)
class Operation:
    """One declared operation: its id, stub signature and result converter."""

    id: str
    kind: Kind
    signature: inspect.Signature
    result: Converter | None
    is_stream: bool
    stream_handle: Callable[[Any, dict[str, Any]], Any] | None = None
    validate: Callable[[dict[str, Any]], None] | None = None
    pure: bool = False


REGISTRY: dict[str, Operation] = {}
_TWINS: dict[type, type] = {}


def table() -> dict[str, Any]:
    """Return the ``x-vis-sdk`` table of ``sdk.json`` (the contract of the shared surface)."""
    return _table()


@functools.cache
def _table() -> dict[str, Any]:
    from blockether.vis import _contracts

    return _gateway_operations(
        _contracts.schema("sdk")["x-vis-sdk"], _contracts.schema("gateway")
    )


def _gateway_operations(
    table: dict[str, Any], gateway: dict[str, Any]
) -> dict[str, Any]:
    # The gateway declares the stream query before the SDK operation table does.
    operations = []
    for op in table["operations"]:
        if op["id"] == "Shell.logs" and "stream" not in op["params"]:
            path = op["route"].split(" ", 1)[1]
            route = next(
                route for route in gateway["x-vis-routes"] if route["path"] == path
            )
            if any(
                param["name"] == "stream" and param["in"] == "query"
                for param in route["operations"]["get"]["parameters"]
            ):
                op = {
                    **op,
                    "params": [*op["params"], "stream"],
                    "query": [*op["query"], "stream"],
                }
        if op["scope"] == "session" and "/:sid/" in (op["route"] or ""):
            op = {**op, "path": {"sid": "session", **op["path"]}}
        operations.append(op)
    return {**table, "operations": operations}


class Maker:
    """Build entities of the flavor of the running call, bound to its binding."""

    __slots__ = ("binding", "flavor")

    def __init__(self, binding: Binding, flavor: Literal["sync", "async"]) -> None:
        self.binding = binding
        self.flavor = flavor

    def make(self, cls: type, data: Any) -> Any:
        """Return ``cls`` (or its aio twin) built from wire ``data``."""
        target = mirror_class(cls) if self.flavor == "async" else cls
        return target._from_wire(data, self.binding)

    def many(self, cls: type, items: Any) -> list[Any]:
        """Return a list of ``cls`` built from a wire list."""
        return [self.make(cls, item) for item in items]


class Entity:
    """Base of entity classes. An entity keeps the binding that created it."""

    _binding: Binding
    _data: dict[str, Any]

    @classmethod
    def _from_wire(cls, data: Any, binding: Binding) -> Any:
        self = object.__new__(cls)
        self._binding = binding
        self._data = dict(data) if isinstance(data, dict) else {"id": data}
        return self

    @property
    def _backend(self) -> Any:
        return self._binding.backend

    @property
    def id(self) -> str:
        """The id of this entity."""
        return self._data["id"]

    def __repr__(self) -> str:
        return f"{type(self).__name__}(id={self._data.get('id')!r})"

    def __eq__(self, other: object) -> bool:
        return (
            isinstance(other, Entity)
            and type(self).__name__ == type(other).__name__
            and self.id == other.id
        )

    def __hash__(self) -> int:
        return hash((type(self).__name__, self._data.get("id")))


def _binding_for(
    op: Operation, bound: inspect.BoundArguments, flavor: Literal["sync", "async"]
) -> Binding:
    if op.kind in ("method", "constructor"):
        target = next(iter(bound.arguments.values()))
        own = getattr(target, "_binding", None)
        if own is not None:
            if own.flavor not in ("host", flavor):
                hint = (
                    "blockether.vis.aio" if own.flavor == "async" else "blockether.vis"
                )
                raise errors.WrongClient(f"this binding is {own.flavor}: use {hint}")
            active = _binding.current.get()
            if active is None:
                return own
            if active.backend is not own.backend:
                raise errors.WrongClient(
                    f"this {type(target).__name__} belongs to another client"
                )
            return active
    return _binding.get(flavor)


def _args(
    op: Operation, bound: inspect.BoundArguments, binding: Binding
) -> dict[str, Any]:
    args = dict(bound.arguments)
    if op.validate is not None:
        op.validate(args)
    if op.kind in ("method", "classmethod", "constructor"):
        first = next(iter(op.signature.parameters))
        target = args.pop(first)
        if op.kind == "method":
            args["self"] = target._data
    contract = _operation_contract(op.id)
    scope = contract.get("scope")
    if "session" in op.signature.parameters:
        if (
            scope == "session"
            or args.get("session") is not None
            or binding.session_id is not None
        ):
            args["session"] = _binding.session_id(binding, args.get("session"))
    elif scope == "session":
        data = args.get("self", {}) if op.kind == "method" else {}
        own = data.get("session_id") or (
            data.get("id") if op.id.startswith("Session.") else None
        )
        args["session"] = own or _binding.session_id(binding, None)
    return args


def _operation_contract(op_id: str) -> dict[str, Any]:
    for entry in table()["operations"]:
        if entry["id"] == op_id:
            return entry
    return {}


def _convert(op: Operation, raw: Any, maker: Maker) -> Any:
    return raw if op.result is None else op.result(raw, maker)


def _has_replay(op_id: str) -> bool:
    return op_id == "Session.events" or op_id.startswith("speech.")


def operation(
    op_id: str,
    *,
    kind: Kind = "function",
    result: Converter | None = None,
    stream: bool = False,
    stream_handle: Callable[[Any, dict[str, Any]], Any] | None = None,
    validate: Callable[[dict[str, Any]], None] | None = None,
    pure: bool = False,
) -> Callable[[_F], _F]:
    """Declare the public operation ``op_id`` from a signature-only stub."""

    def decorate(stub: _F) -> _F:
        signature = inspect.signature(stub)
        op = Operation(
            op_id, kind, signature, result, stream, stream_handle, validate, pure
        )
        if op_id in REGISTRY:
            raise RuntimeError(f"operation {op_id} is declared two times")
        REGISTRY[op_id] = op

        sync: Callable[..., Any]
        if pure:
            if stream or kind not in ("function", "classmethod"):
                raise ValueError("pure operations must be functions or class methods")
            sync = stub
        elif stream:

            def open_stream(
                args: dict[str, Any], binding: Binding
            ) -> Generator[Any, None, None]:
                maker = Maker(binding, "sync")
                with closing(
                    cast(
                        Generator[Any, None, None],
                        binding.backend.stream(op_id, args, binding),
                    )
                ) as events:
                    for raw in events:
                        yield _convert(op, raw, maker)

            @functools.wraps(stub)
            def run_stream(*a: Any, **k: Any) -> Any:
                bound = signature.bind(*a, **k)
                bound.apply_defaults()
                binding = _binding_for(op, bound, "sync")
                args = _args(op, bound, binding)
                if _has_replay(op_id):
                    from blockether.vis._backend._streams import _Replay, _SyncStream

                    replay = _Replay(op_id, args)
                    args["_replay"] = replay
                    source: Any = _SyncStream(
                        open_stream(args, binding),
                        replay,
                        getattr(binding.backend, "_streams", None),
                    )
                else:
                    source = open_stream(args, binding)
                return (
                    source
                    if stream_handle is None
                    else stream_handle(source, bound.arguments)
                )

            sync = run_stream
        else:

            @functools.wraps(stub)
            def run(*a: Any, **k: Any) -> Any:
                bound = signature.bind(*a, **k)
                bound.apply_defaults()
                binding = _binding_for(op, bound, "sync")
                raw = binding.backend.call(op_id, _args(op, bound, binding), binding)
                if kind == "constructor":
                    target = next(iter(bound.arguments.values()))
                    target._binding = binding
                    target._data = dict(raw) if isinstance(raw, dict) else {"id": raw}
                    return None
                return _convert(op, raw, Maker(binding, "sync"))

            sync = run
        sync.__vis_operation__ = op  # type: ignore[attr-defined]
        return cast(_F, sync)

    return decorate


def _async_twin(sync: Callable[..., Any]) -> Callable[..., Any]:
    op: Operation = sync.__vis_operation__  # type: ignore[attr-defined]
    signature = op.signature

    if op.pure:

        async def run_pure(*a: Any, **k: Any) -> Any:
            return sync(*a, **k)

        twin: Callable[..., Any] = run_pure
    elif op.is_stream:

        async def open_stream(
            args: dict[str, Any], binding: Binding
        ) -> AsyncGenerator[Any, None]:
            maker = Maker(binding, "async")
            async with aclosing(
                cast(
                    AsyncGenerator[Any, None],
                    binding.backend.astream(op.id, args, binding),
                )
            ) as events:
                async for raw in events:
                    yield _convert(op, raw, maker)

        def stream_twin(*a: Any, **k: Any) -> Any:
            bound = signature.bind(*a, **k)
            bound.apply_defaults()
            binding = _binding_for(op, bound, "async")
            args = _args(op, bound, binding)
            has_replay = _has_replay(op.id)
            if has_replay or op.id == "events.subscribe":
                from blockether.vis._backend._streams import _AsyncStream, _Replay

                replay = _Replay(op.id, args)
                if has_replay:
                    args["_replay"] = replay
                source: Any = _AsyncStream(
                    open_stream(args, binding),
                    replay,
                    getattr(binding.backend, "_streams", None),
                )
            else:
                source = open_stream(args, binding)
            return (
                source
                if op.stream_handle is None
                else op.stream_handle(source, bound.arguments)
            )

        twin = stream_twin
        twin.__vis_async_stream__ = True  # type: ignore[attr-defined]
    elif op.kind == "constructor":

        def start(*a: Any, **k: Any) -> None:
            bound = signature.bind(*a, **k)
            bound.apply_defaults()
            binding = _binding_for(op, bound, "async")
            target = next(iter(bound.arguments.values()))
            target._binding = binding
            target._data = {}

            async def begin() -> None:
                raw = await binding.backend.acall(
                    op.id, _args(op, bound, binding), binding
                )
                target._data = dict(raw) if isinstance(raw, dict) else {"id": raw}

            target._started = asyncio.ensure_future(begin())

        twin = start
    else:

        async def run(*a: Any, **k: Any) -> Any:
            bound = signature.bind(*a, **k)
            bound.apply_defaults()
            binding = _binding_for(op, bound, "async")
            started = getattr(
                next(iter(bound.arguments.values()), None), "_started", None
            )
            if op.kind == "method" and started is not None:
                await started
            raw = await binding.backend.acall(op.id, _args(op, bound, binding), binding)
            return _convert(op, raw, Maker(binding, "async"))

        twin = run
    functools.update_wrapper(twin, sync)
    twin.__signature__ = signature  # type: ignore[attr-defined]
    twin.__vis_operation__ = op  # type: ignore[attr-defined]
    return twin


def mirror_class(cls: type) -> type:
    """Return the aio twin of entity ``cls``: every operation method becomes ``async def``."""
    if cls in _TWINS:
        return _TWINS[cls]
    namespace: dict[str, Any] = {
        "__module__": "blockether.vis.aio",
        "__qualname__": cls.__qualname__,
    }
    for name, member in vars(cls).items():
        raw = (
            member.__func__
            if isinstance(member, (classmethod, staticmethod))
            else member
        )
        twin = getattr(raw, "__vis_async__", None)
        if twin is None:
            if getattr(raw, "__vis_operation__", None) is None:
                continue
            twin = _async_twin(raw)
        namespace[name] = classmethod(twin) if isinstance(member, classmethod) else twin
    await_handle = vars(cls).get("_async_await")
    if await_handle is not None:
        namespace["__await__"] = await_handle
    twin_cls = type(cls.__name__, (cls,), namespace)
    twin_cls.__doc__ = cls.__doc__
    _TWINS[cls] = twin_cls
    return twin_cls


def mirror_module(module: types.ModuleType, name: str) -> types.ModuleType:
    """Return the aio twin of ``module``: operations become async, entities their twins."""
    twin = types.ModuleType(name, module.__doc__)
    exported = list(getattr(module, "__all__", ()))
    for attr in exported:
        value = getattr(module, attr)
        if getattr(value, "__vis_operation__", None) is not None:
            value = _async_twin(value)
        elif isinstance(value, type) and issubclass(value, Entity):
            value = mirror_class(value)
        setattr(twin, attr, value)
    twin.__all__ = exported  # type: ignore[attr-defined]
    return twin


def is_async_operation(value: Any) -> bool:
    """True when a callable returns a coroutine or an asynchronous stream."""
    return (
        inspect.iscoroutinefunction(value)
        or inspect.isasyncgenfunction(value)
        or getattr(value, "__vis_async_stream__", False)
    )


def require_operation(value: Any) -> Operation:
    """Return the operation of a public callable, or raise ``errors.VisError``."""
    op = getattr(value, "__vis_operation__", None)
    if op is None:
        raise errors.VisError(f"{value!r} is not an SDK operation")
    return op


__all__: list[str] = []
