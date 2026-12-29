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
from collections.abc import AsyncGenerator, Callable, Generator, Iterable, Mapping
from contextlib import aclosing, closing
from dataclasses import dataclass
from typing import (
    TYPE_CHECKING,
    Generic,
    Literal,
    Self,
    TypeAlias,
    TypeVar,
    cast,
)

from blockether.vis import _binding, errors
from blockether.vis._binding import Binding

if TYPE_CHECKING:
    from blockether.vis._backend import Args, Backend, OperationId, Target
    from blockether.vis._types_generated import SdkOperation, SdkTable

_F = TypeVar("_F", bound=Callable[..., object])
_Raw = TypeVar("_Raw")
_Row = TypeVar("_Row", bound=Mapping[str, object], covariant=True)
_Source = TypeVar("_Source")

Kind = Literal["function", "classmethod", "method", "constructor"]
Converter: TypeAlias = "Callable[[object, Maker], object]"


@dataclass(frozen=True, slots=True)
class Operation:
    """One declared operation: its id, stub signature and result converter."""

    id: OperationId
    kind: Kind
    signature: inspect.Signature
    result: Converter | None
    is_stream: bool
    stream_handle: Callable[[object, Mapping[str, object]], object] | None = None
    validate: Callable[[Args], None] | None = None
    pure: bool = False


REGISTRY: dict[str, Operation] = {}
_TWINS: dict[type, type] = {}


def table() -> SdkTable:
    """Return the ``x-vis-sdk`` table of ``sdk.json`` (the contract of the shared surface)."""
    return _table()


@functools.cache
def _table() -> SdkTable:
    from blockether.vis import _contracts

    return session_operations(_contracts.schema("sdk")["x-vis-sdk"])


def session_operations(table: SdkTable) -> SdkTable:
    """Give the operations of a session its ID in the path."""
    operations = [op.copy() for op in table["operations"]]
    for op in operations:
        if op["scope"] == "session" and "/:sid/" in (op["route"] or ""):
            op["path"] = {"sid": "session", **op["path"]}
    return {**table, "operations": operations}


class Maker:
    """Build entities of the flavor of the running call, bound to its binding."""

    __slots__ = ("binding", "flavor")

    def __init__(self, binding: Binding, flavor: Literal["sync", "async"]) -> None:
        self.binding = binding
        self.flavor = flavor

    def make(self, cls: type[_Entity], data: object) -> _Entity:
        """Return ``cls`` (or its aio twin) built from wire ``data``."""
        target = mirror_class(cls) if self.flavor == "async" else cls
        return target._from_wire(data, self.binding)

    def many(self, cls: type[_Entity], items: Iterable[object]) -> list[_Entity]:
        """Return a list of ``cls`` built from a wire list."""
        return [self.make(cls, item) for item in items]


class Entity(Generic[_Row]):
    """Base of entity classes. An entity keeps the binding that created it."""

    _binding: Binding
    _data: _Row
    _started: asyncio.Future[None]

    @classmethod
    def _from_wire(cls, data: object, binding: Binding) -> Self:
        self = object.__new__(cls)
        self._binding = binding
        self._data = self._row(data)
        return self

    @staticmethod
    def _row(data: object) -> _Row:
        """The fields of the wire answer `data`, or of an entity that has only an id."""
        return cast(_Row, dict(data) if isinstance(data, dict) else {"id": data})

    @property
    def _backend(self) -> Backend:
        return self._binding.backend

    @property
    def id(self) -> str:
        """The id of this entity."""
        return cast(str, self._data["id"])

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


if TYPE_CHECKING:
    AnyEntity: TypeAlias = Entity[Mapping[str, object]]
    """An entity of any record."""
else:
    # The small runtime cannot subscript a class of its own.
    AnyEntity = Entity


_Entity = TypeVar("_Entity", bound="AnyEntity")


def entity_binding(target: object, flavor: Literal["sync", "async"]) -> Binding | None:
    """Return the binding for a call on ``target``, or None when it has none."""
    own = getattr(target, "_binding", None)
    if own is None:
        return None
    if own.flavor not in ("host", flavor):
        hint = "blockether.vis.aio" if own.flavor == "async" else "blockether.vis"
        raise errors.WrongClient(f"this binding is {own.flavor}: use {hint}")
    active = _binding.current.get()
    if active is None:
        return own
    if active.backend is not own.backend:
        raise errors.WrongClient(
            f"this {type(target).__name__} belongs to another client"
        )
    return active


def _binding_for(
    op: Operation, bound: inspect.BoundArguments, flavor: Literal["sync", "async"]
) -> Binding:
    if op.kind in ("method", "constructor"):
        own = entity_binding(next(iter(bound.arguments.values())), flavor)
        if own is not None:
            return own
    return _binding.get(flavor)


def _args(op: Operation, bound: inspect.BoundArguments, binding: Binding) -> Args:
    args = cast("Args", dict(bound.arguments))
    if op.validate is not None:
        op.validate(args)
    if op.kind in ("method", "classmethod", "constructor"):
        first = next(iter(op.signature.parameters))
        target = cast(dict[str, object], args).pop(first)
        if op.kind == "method":
            args["self"] = cast("Target", cast("AnyEntity", target)._data)
    contract = _operation_contract(op.id)
    scope = None if contract is None else contract["scope"]
    if "session" in op.signature.parameters:
        if (
            scope == "session"
            or args.get("session") is not None
            or binding.session_id is not None
        ):
            args["session"] = _binding.session_id(binding, args.get("session"))
    elif scope == "session":
        own = None
        if op.kind == "method":
            data = args["self"]
            own = data.get("session_id") or (
                data.get("id") if op.id.startswith("Session.") else None
            )
        args["session"] = own or _binding.session_id(binding, None)
    return args


def _operation_contract(op_id: str) -> SdkOperation | None:
    return next((row for row in table()["operations"] if row["id"] == op_id), None)


def _convert(op: Operation, raw: object, maker: Maker) -> object:
    return raw if op.result is None else op.result(raw, maker)


def _has_replay(op_id: str) -> bool:
    return op_id == "Session.events" or op_id.startswith("speech.")


def operation(
    op_id: OperationId,
    *,
    kind: Kind = "function",
    result: Callable[[_Raw, Maker], object] | None = None,
    stream: bool = False,
    stream_handle: Callable[[_Source, Mapping[str, object]], object] | None = None,
    validate: Callable[[Args], None] | None = None,
    pure: bool = False,
) -> Callable[[_F], _F]:
    """Declare the public operation ``op_id`` from a signature-only stub.

    ``result`` and ``stream_handle`` name the type of the wire answer that they read.
    """

    def decorate(stub: _F) -> _F:
        signature = inspect.signature(stub)
        op = Operation(
            op_id,
            kind,
            signature,
            cast("Converter | None", result),
            stream,
            cast(
                "Callable[[object, Mapping[str, object]], object] | None", stream_handle
            ),
            validate,
            pure,
        )
        if op_id in REGISTRY:
            raise RuntimeError(f"operation {op_id} is declared two times")
        REGISTRY[op_id] = op

        sync: Callable[..., object]
        if pure:
            if stream or kind not in ("function", "classmethod"):
                raise ValueError("pure operations must be functions or class methods")
            sync = stub
        elif stream:

            def open_stream(
                args: Args, binding: Binding
            ) -> Generator[object, None, None]:
                maker = Maker(binding, "sync")
                with closing(
                    cast(
                        Generator[object, None, None],
                        binding.backend.stream(op_id, args, binding),
                    )
                ) as events:
                    for raw in events:
                        yield _convert(op, raw, maker)

            @functools.wraps(stub)
            def run_stream(*a: object, **k: object) -> object:
                bound = signature.bind(*a, **k)
                bound.apply_defaults()
                binding = _binding_for(op, bound, "sync")
                args = _args(op, bound, binding)
                if _has_replay(op_id):
                    from blockether.vis._backend._streams import _Replay, _SyncStream

                    replay = _Replay(op_id, args)
                    args["_replay"] = replay
                    source: object = _SyncStream(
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

            sync = run_stream
        else:

            @functools.wraps(stub)
            def run(*a: object, **k: object) -> object:
                bound = signature.bind(*a, **k)
                bound.apply_defaults()
                binding = _binding_for(op, bound, "sync")
                raw = binding.backend.call(op_id, _args(op, bound, binding), binding)
                if kind == "constructor":
                    target: AnyEntity = next(iter(bound.arguments.values()))
                    target._binding = binding
                    target._data = target._row(raw)
                    return None
                return _convert(op, raw, Maker(binding, "sync"))

            sync = run
        vars(sync)["__vis_operation__"] = op
        return cast(_F, sync)

    return decorate


def _async_twin(sync: object) -> Callable[..., object]:
    op = require_operation(sync)
    signature = op.signature
    stub = cast("Callable[..., object]", sync)

    if op.pure:

        async def run_pure(*a: object, **k: object) -> object:
            return stub(*a, **k)

        twin: Callable[..., object] = run_pure
    elif op.is_stream:

        async def open_stream(
            args: Args, binding: Binding
        ) -> AsyncGenerator[object, None]:
            maker = Maker(binding, "async")
            async with aclosing(
                cast(
                    AsyncGenerator[object, None],
                    binding.backend.astream(op.id, args, binding),
                )
            ) as events:
                async for raw in events:
                    yield _convert(op, raw, maker)

        def stream_twin(*a: object, **k: object) -> object:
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
                source: object = _AsyncStream(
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
        vars(twin)["__vis_async_stream__"] = True
    elif op.kind == "constructor":

        def start(*a: object, **k: object) -> None:
            bound = signature.bind(*a, **k)
            bound.apply_defaults()
            binding = _binding_for(op, bound, "async")
            target: AnyEntity = next(iter(bound.arguments.values()))
            target._binding = binding
            target._data = target._row({})

            async def begin() -> None:
                raw = await binding.backend.acall(
                    op.id, _args(op, bound, binding), binding
                )
                target._data = target._row(raw)

            target._started = asyncio.ensure_future(begin())

        twin = start
    else:

        async def run(*a: object, **k: object) -> object:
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
    functools.update_wrapper(twin, stub)
    vars(twin).update(__signature__=signature, __vis_operation__=op)
    return twin


_Wrapper: TypeAlias = "type[classmethod[object, ..., object] | property]"


def _unwrapped(member: object) -> tuple[object, _Wrapper | None]:
    """The function of a class member, and the wrapper that holds it."""
    if isinstance(member, classmethod):
        return member.__func__, cast("_Wrapper", classmethod)
    if isinstance(member, staticmethod):
        return member.__func__, None
    return (member.fget, property) if isinstance(member, property) else (member, None)


def mirror_class(cls: type) -> type:
    """Return the aio twin of entity ``cls``: every operation method becomes ``async def``."""
    if cls in _TWINS:
        return _TWINS[cls]
    namespace: dict[str, object] = {
        "__module__": "blockether.vis.aio",
        "__qualname__": cls.__qualname__,
    }
    for name, member in vars(cls).items():
        raw, wrap = _unwrapped(member)
        twin = getattr(raw, "__vis_async__", None)
        if twin is None:
            if getattr(raw, "__vis_operation__", None) is None:
                continue
            twin = _async_twin(raw)
        namespace[name] = twin if wrap is None else wrap(twin)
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
    vars(twin)["__all__"] = exported
    return twin


def is_async_operation(value: object) -> bool:
    """True when a callable returns a coroutine or an asynchronous stream."""
    return (
        inspect.iscoroutinefunction(value)
        or inspect.isasyncgenfunction(value)
        or getattr(value, "__vis_async_stream__", False)
    )


def require_operation(value: object) -> Operation:
    """Return the operation of a public callable, or raise ``errors.VisError``."""
    op = getattr(value, "__vis_operation__", None)
    if op is None:
        raise errors.VisError(f"{value!r} is not an SDK operation")
    return op


__all__: list[str] = []
