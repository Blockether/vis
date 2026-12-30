"""Live views that show UI nodes."""

from __future__ import annotations

import asyncio
import builtins
import inspect
import logging
import time
import traceback
from collections.abc import (
    AsyncIterator,
    Awaitable,
    Callable,
    Coroutine,
    Generator,
    Iterable,
    Iterator,
    Mapping,
    Sequence,
)
from concurrent.futures import Future, InvalidStateError
from concurrent.futures._base import CANCELLED
from contextlib import asynccontextmanager, closing, contextmanager, suppress
from contextvars import copy_context
from functools import wraps
from threading import Lock, RLock, Thread
from types import TracebackType
from typing import (
    TYPE_CHECKING,
    Concatenate,
    Literal,
    Never,
    ParamSpec,
    Self,
    TypeAlias,
    TypedDict,
    TypeVar,
    Unpack,
    cast,
    overload,
)

import blockether.vis as _vis
from blockether.vis import _binding, errors, types, ui
from blockether.vis._backend import WAIT_MS
from blockether.vis._entities._data import field
from blockether.vis._ops import Entity, Maker, operation
from blockether.vis._ui_types import NodeInput
from blockether.vis._wire import (
    AuthorValue,
    BuiltNode,
    JSONObject,
    JSONValue,
    Keywords,
    OpenObject,
    _LazyModule,
)

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._backend import Args, OperationId
    from blockether.vis._binding import Binding
else:
    _types = _LazyModule("blockether.vis._types_generated")

_Callback = TypeVar("_Callback", bound=Callable[[ui.ViewEvent], object])
_Params = ParamSpec("_Params")
_Return = TypeVar("_Return")
_View = TypeVar("_View", bound="View")
_Work = Generator[tuple[str, OpenObject], "_Answer", _Return]
"""The requests of one call: the name of each and its arguments."""
_Op: TypeAlias = OpenObject
"""One op of a patch. Its keys come from the keywords of the author, and ops fold into
each other, so the gateway checks the whole patch."""
_FLUSH_MS = 100
_MAX_BATCH = 200
_LIVE_WAIT_HINT = "Use asyncio.wait([view.changed()], timeout=seconds)."


class _Watch(Future[str]):
    _done_callbacks: list[Callable[[Future[str]], object]]

    def cancel(self) -> bool:
        if not super().cancel():
            return False
        with self._condition:
            # Tell concurrent.futures.wait about cancellation without an Executor.
            if self._state == CANCELLED:
                self.set_running_or_notify_cancel()
        return True

    def remove_done_callback(self, fn: Callable[[Future[str]], object]) -> int:
        with self._condition:
            before = len(self._done_callbacks)
            self._done_callbacks[:] = [c for c in self._done_callbacks if c != fn]
            return before - len(self._done_callbacks)

    def __await__(self) -> Generator[object, None, str]:
        return asyncio.wrap_future(self).__await__()


class _WatchGroup:
    """The futures that wait for the same news of a view. One request waits for all."""

    def __init__(self, view: View, key: tuple[int, int], reply: _Answer) -> None:
        self.view = view
        self.key = key
        self.watch_id: str = _watch_id(reply)
        self.watches: list[_Watch] = []
        self.context = copy_context()
        # A client that closes ends the waits, as it ends its streams.
        self.streams: set[object] = getattr(view._binding.backend, "_streams", set())
        self.streams.add(self)

    def start(self, work: Callable[[], None]) -> None:
        run = self.context.copy().run
        Thread(target=run, args=(work,), daemon=True, name="vis-view-change").start()

    def add(self, watch: _Watch) -> None:
        self.watches.append(watch)
        watch.add_done_callback(self._left)

    def _is_open(self) -> bool:
        return self.view._watches.get(self.key) is self

    def _leave(self) -> None:
        del self.view._watches[self.key]
        self.streams.discard(self)

    def _left(self, _: Future[str]) -> None:
        """End the wait in the gateway when the caller cancelled each future."""
        with self.view._watch_lock:
            if not self._is_open() or not all(watch.done() for watch in self.watches):
                return
            self._leave()
        self.start(self._unwatch)

    def _unwatch(self) -> None:
        with suppress(Exception):
            self.view._request(False, "_unwatch", {"watch_id": self.watch_id})

    def _settle(self, outcome: str | Exception) -> None:
        with self.view._watch_lock:
            if not self._is_open():
                return
            self._leave()
        for watch in self.watches:
            with suppress(InvalidStateError):
                if isinstance(outcome, Exception):
                    watch.set_exception(outcome)
                else:
                    watch.set_result(outcome)

    def wait(self) -> None:
        """Wait in the gateway until there is news. A cancel ends the wait there."""
        outcome: str | Exception | None = None
        while outcome is None:
            try:
                reply = self.view._request(
                    False,
                    "_watch_result",
                    {"watch_id": self.watch_id, "wait_ms": WAIT_MS},
                )
                if not self._is_open():
                    return
                outcome = self.view._watch_ready(reply)
            except Exception as error:
                outcome = error
        self._settle(outcome)

    def close(self) -> None:
        """End the wait of a client that closes."""
        self._settle(errors.TransportError("client is closed"))


class _AsyncGate:
    """Serialize view state changes, including calls made from a callback."""

    def __init__(self) -> None:
        self.lock = asyncio.Lock()
        self.owner = None
        self.depth = 0

    async def __aenter__(self) -> None:
        task = asyncio.current_task()
        if task is not self.owner:
            await self.lock.acquire()
            self.owner = task
        self.depth += 1

    async def __aexit__(self, *_: object) -> None:
        self.depth -= 1
        if self.depth == 0:
            self.owner = None
            self.lock.release()


def _link_async(
    sync: Callable[_Params, _Return], twin: Callable[..., object]
) -> Callable[_Params, _Return]:
    signature = inspect.signature(sync)

    def bind(args: tuple[object, ...], kwargs: Keywords) -> None:
        try:
            signature.bind(*args, **kwargs)
        except TypeError as error:
            raise TypeError(f"{sync.__qualname__}(): {error}") from None

    @wraps(sync)
    def checked(*args: _Params.args, **kwargs: _Params.kwargs) -> _Return:
        bind(args, kwargs)
        return sync(*args, **kwargs)

    if inspect.iscoroutinefunction(twin):

        @wraps(twin)
        async def async_checked(*args: object, **kwargs: object) -> object:
            bind(args, kwargs)
            return await twin(*args, **kwargs)

        linked = async_checked
    else:

        @wraps(twin)
        def context_checked(*args: object, **kwargs: object) -> object:
            bind(args, kwargs)
            return twin(*args, **kwargs)

        linked = context_checked
    linked.__name__ = sync.__name__
    linked.__qualname__ = sync.__qualname__
    vars(checked)["__vis_async__"] = linked
    return checked


def _io(
    body: Callable[Concatenate[_View, _Params], _Work[_Return]],
) -> Callable[Concatenate[_View, _Params], _Return]:
    """Run one compound operation over either blocking or async transport calls."""

    @wraps(body)
    def sync(self: _View, /, *args: _Params.args, **kwargs: _Params.kwargs) -> _Return:
        with self._lock, closing(body(self, *args, **kwargs)) as work:
            try:
                name, fields = next(work)
                while True:
                    name, fields = work.send(self._request(False, name, fields))
            except StopIteration as done:
                return done.value

    @wraps(body)
    async def async_(
        self: _View, /, *args: _Params.args, **kwargs: _Params.kwargs
    ) -> _Return:
        return await _async_work(self, lambda: body(self, *args, **kwargs))

    vars(sync)["__vis_async__"] = async_
    return sync


async def _async_work(view: View, start: Callable[[], _Work[_Return]]) -> _Return:
    async with view._async_lock:
        with closing(start()) as work:
            try:
                name, fields = next(work)
                while True:
                    name, fields = work.send(await view._request(True, name, fields))
            except StopIteration as done:
                return done.value


async def _await_twin(result: _Return | Awaitable[_Return]) -> _Return:
    # The aio subclass replaces the sync methods with their async twins.
    if inspect.isawaitable(result):
        return await result
    raise TypeError(f"{type(result).__name__} is not awaitable")


Placement = Literal["session", "global", "attachment"]


class _Answer(TypedDict, total=False):
    """What the request of a view gives back. Each request gives its own keys."""

    watch_id: str
    view_id: str
    is_open: bool
    is_archived: bool
    result: OpenObject | str | None
    view: _types.ViewSnapshot | None
    seq: int
    cursor: int
    events: list[_types.SdkViewEvent]
    submission: _types.ViewSubmission
    readiness: str


class _Data(TypedDict, total=False):
    """What a handle keeps of its view."""

    id: str
    session_id: str | None
    scope: str
    placement: str
    events_cursor: int
    seq: int
    result: OpenObject | str | None
    nodes: list[_types.ViewNode]
    is_open: bool
    is_closed: bool
    is_archived: bool
    is_persistent: bool
    settings_key: str
    _flush_ms: int
    _is_pushed: bool
    _event_relay: _EventRelay


class _Ending(TypedDict, total=False):
    reason: str
    error: str


_LOG = logging.getLogger(__name__)
_Validator = Callable[..., object]
_Validators = dict[str, list[_Validator]]


def _validator_arity(fn: _Validator) -> Literal[1, 2] | None:
    # How a validator wants to be CALLED: 2 for (value, every value), 1 for the
    # value alone, and None when it can take neither. The shape is judged here,
    # when the view opens, instead of blowing up in front of the human on submit - a
    # `lambda: None` is a bug in the extension, not a bad answer.
    try:
        params = list(inspect.signature(fn).parameters.values())
    except (TypeError, ValueError):
        # A builtin with no introspectable signature: assume the common shape.
        return 1
    positional = 0
    required = 0
    for p in params:
        if p.kind in (p.POSITIONAL_ONLY, p.POSITIONAL_OR_KEYWORD):
            positional += 1
            if p.default is p.empty:
                required += 1
        elif p.kind is p.VAR_POSITIONAL:
            return 2
        elif p.kind is p.KEYWORD_ONLY and p.default is p.empty:
            return None
    if positional < 1 or required > 2:
        return None
    return 2 if positional >= 2 else 1


def _validator_list(checks: object) -> list[_Validator]:
    # The `validate` of one input as a list of functions, checked at declaration.
    if callable(checks):
        checks = [checks]
    if (
        not isinstance(checks, (list, tuple))
        or not checks
        or not all(callable(c) for c in checks)
    ):
        raise TypeError(
            "validate is a function, or a list of functions, taking the "
            "value (and optionally every value) and answering None or a "
            "message string"
        )
    for c in checks:
        if inspect.iscoroutinefunction(c) or inspect.iscoroutinefunction(
            type(c).__call__
        ):
            raise TypeError("validate must be synchronous")
        if _validator_arity(c) is None:
            raise TypeError(
                "a validate function takes the value, or the value and "
                "every value - this one takes neither"
            )
    return list(checks)


def _verdict(
    check: _Validator, value: object, values: Mapping[str, _types.ViewInputValue]
) -> str | None:
    # One validator verdict as a message, or None when the value is fine. The
    # wording is the host's: a raise must not accept the value it was meant to judge.
    try:
        if _validator_arity(check) == 2:
            verdict = check(value, dict(values))
        else:
            verdict = check(value)
    except Exception as error:
        _LOG.warning("vis: a validate function raised", exc_info=True)
        return f"could not be validated: {error}"
    if inspect.isawaitable(verdict):
        if inspect.iscoroutine(verdict):
            verdict.close()
        return "validate must be synchronous"
    if verdict is None or verdict is True:
        return None
    if verdict is False:
        return "is not valid"
    return str(verdict).strip() or None


def _judged(
    validators: Mapping[str, Sequence[_Validator]],
    values: Mapping[str, _types.ViewInputValue],
) -> dict[str, str]:
    # The field errors of `values`: the first message of each judged input. A blank
    # value is never judged; that is the job of is_required.
    errors = {}
    for node_id, checks in validators.items():
        value = values.get(node_id)
        if node_id not in values or value in (None, "", []):
            continue
        for check in checks:
            message = _verdict(check, value, values)
            if message is not None:
                errors[node_id] = message
                break
    return errors


def _strip_validators(
    nodes: Iterable[object],
) -> tuple[list[BuiltNode], _Validators]:
    """Separate local code from the wire tree."""
    validators: _Validators = {}

    def clean(node: object) -> BuiltNode:
        if not isinstance(node, Mapping):
            return cast(BuiltNode, node)  # The host refuses it by its place.
        spec = BuiltNode(node)
        checks = spec.pop("validate", None)
        if checks is not None:
            ident = str(spec.get("id") or spec.get("name") or "").strip()
            if not ident:
                raise TypeError("an input with validate needs an id")
            validators[ident] = _validator_list(checks)
        if isinstance(children := spec.get("children"), (tuple, list)):
            spec["children"] = [clean(child) for child in children]
        return spec

    return [
        clean(node)
        for part in nodes
        for node in (part if isinstance(part, (list, tuple)) else (part,))
    ], validators


class _EventRelay:
    def __init__(
        self, callback: Callable[[ui.ViewEvent], object] | None, validators: _Validators
    ) -> None:
        self.callback = callback
        self.validators = validators
        self.view: View | None = None
        self.pending: list[ui.ViewEvent | _types.SdkViewEvent] = []
        self.lock = RLock()

    @property
    def wants_events(self) -> bool:
        return self.callback is not None or bool(self.validators)

    def validator_ids(self) -> list[str]:
        view = self.view
        return list(self.validators if view is None else view._validators)

    def __call__(self, raw: ui.ViewEvent | _types.SdkViewEvent) -> object:
        with self.lock:
            if self.view is None:
                self.pending.append(raw)
                return None
            view = self.view
        if isinstance(raw, Mapping) and raw.get("type") == "validate":
            return view._judge(raw)
        event = raw if isinstance(raw, ui.ViewEvent) else ui.ViewEvent._from_wire(raw)
        return view._deliver(event)

    def attach(self, view: View) -> None:
        with self.lock:
            self.view = view
            pending, self.pending = self.pending, []
        for event in pending:
            result = self(event)
            if inspect.iscoroutine(result):
                asyncio.get_running_loop().create_task(result)


def _view(raw: object, maker: Maker) -> View:
    relay: _EventRelay | None = None
    if isinstance(raw, dict):
        relay = raw.pop("_event_relay", None)
    view = maker.make(View, raw)
    if relay is not None:
        if relay.callback is not None:
            view.on_event(relay.callback)
        view._validators = relay.validators
        relay.attach(view)
    return view


def _views(raw: object, maker: Maker) -> list[View]:
    if not isinstance(raw, list):
        raise errors.ProtocolError("invalid live view collection")
    return maker.many(View, raw)


def _shortcut_payload(shortcuts: object) -> object:
    """Omit optional null fields. The gateway checks the shortcut list."""
    if not isinstance(shortcuts, (list, tuple)):
        return shortcuts
    return [
        {
            key: value
            for key, value in shortcut.items()
            if value is not None or key not in {"action", "node_id", "label"}
        }
        if isinstance(shortcut, Mapping)
        else shortcut
        for shortcut in shortcuts
    ]


def _open_options(args: Args) -> None:
    options = cast(_Op, args["options"])
    ui._seconds_options(options)
    if "shortcuts" in options:
        options["shortcuts"] = _shortcut_payload(options["shortcuts"])
    if options.get("state") is None:
        options.pop("state", None)


def _operator_action(args: Args) -> None:
    action = args["action"]
    if isinstance(action, str):
        args["action"] = {"action": action}


class View(Entity[_Data]):
    """A live UI view with a title and a placement."""

    title: str = field("title", "The title of the view.")
    placement: Placement = field("placement", "The place that shows the view.")
    _validators: _Validators
    _watches: dict[tuple[int, int], _WatchGroup]
    _async_watches: dict[tuple[int, int], tuple[asyncio.Task[str], int]]
    _buffer: builtins.list[_Op]
    _validators_dirty: bool
    _batch_depth: int
    _flush_ms: int
    _last_flush: float | None
    _last_read: float | None
    _nodes: dict[str, str]
    _order: builtins.list[str]
    _parents: dict[str, str | None]
    _listeners: builtins.list[Callable[[ui.ViewEvent], object]]
    _cursor: int
    _seq: int
    _watch_seq: int
    _result: OpenObject | str | None
    _is_open: bool
    _is_pushed: bool
    _lock: RLock
    _watch_lock: Lock
    _async_lock: _AsyncGate

    @classmethod
    def _from_wire(cls, data: object, binding: Binding) -> Self:
        if isinstance(data, dict):
            view = data.get("view") or {}
            data = {
                **view,
                **data,
                "id": data.get("id") or data.get("view_id") or view.get("id"),
            }
            if data.get("scope") == "global" or data.get("placement") == "global":
                data["placement"] = "global"
            elif view.get("placement", data.get("placement")) == "attachment":
                data["placement"] = "attachment"
            else:
                data["placement"] = "session"
        self = super()._from_wire(data, binding)
        self._buffer = []
        self._validators = {}
        self._validators_dirty = False
        self._batch_depth = 0
        flush_ms = self._data.pop("_flush_ms", None)
        self._flush_ms = _FLUSH_MS if flush_ms is None else max(0, int(flush_ms))
        self._last_flush = self._last_read = None
        self._nodes = {}
        self._order = []
        self._parents = {}
        self._listeners = []
        self._cursor = int(self._data.get("events_cursor", 0))
        self._seq = self._watch_seq = int(self._data.get("seq", 0))
        self._result = self._data.get("result")
        self._is_open = bool(self._data.get("is_open", not self._data.get("is_closed")))
        self._is_pushed = bool(self._data.pop("_is_pushed", False))
        self._lock = RLock()
        self._watch_lock = Lock()
        self._watches = {}
        self._async_watches = {}
        self._async_lock = _AsyncGate()
        self._learn(self._data.get("nodes"))
        return self

    @classmethod
    @operation("View.open", kind="classmethod", result=_view, validate=_open_options)
    def open(
        cls,
        title: str,
        *nodes: NodeInput | Sequence[NodeInput],
        placement: Placement = "session",
        key: str | None = None,
        on_event: Callable[[ui.ViewEvent], object] | None = None,
        session: _vis.Session | None = None,
        **options: Unpack[ui.ViewOptions],
    ) -> View:
        """Open a view with these nodes and an optional event callback.

        `state` seeds client logic. Each client gets its own copy.

        In a package worker, bind `on_event` with `Extension.app_action`.
        A view with validators needs this callback.
        """
        ...

    @classmethod
    @operation("View.list", kind="classmethod", result=_views)
    def list(
        cls,
        *,
        scope: Literal["session", "global"] = "session",
        placement: Placement | None = None,
        archived: bool = False,
        session: _vis.Session | None = None,
    ) -> builtins.list[View]:
        """List the views in the selected scope and placement."""
        ...

    @classmethod
    @operation("View.get", kind="classmethod", result=_view)
    def get(cls, id: str, session: _vis.Session | None = None) -> View:
        """Get the view with this id."""
        ...

    @classmethod
    @operation("View.attach", kind="classmethod", result=_view)
    def attach(
        cls,
        app: BuiltNode,
        *,
        on_event: Callable[[ui.ViewEvent], object] | None = None,
        on_reload: Callable[[JSONObject], object] | None = None,
        session: _vis.Session | None = None,
    ) -> View:
        """Attach to an app, listen for events, or reopen a keyed app after a Vis reload.

        In a package worker, bind `on_event` with `Extension.app_action`.
        A view with validators needs this callback. For `on_reload`, use the
        declared `Extension.app` callback that opens this key.
        """
        ...

    @property
    def view_id(self) -> str:
        """The id shared by the view and its app record."""
        return self.id

    @overload
    def _request(
        self, is_async: Literal[True], name: str, args: OpenObject
    ) -> Awaitable[_Answer]: ...

    @overload
    def _request(
        self, is_async: Literal[False], name: str, args: OpenObject
    ) -> _Answer: ...

    @overload
    def _request(
        self, is_async: bool, name: str, args: OpenObject
    ) -> _Answer | Awaitable[_Answer]: ...

    def _request(
        self, is_async: bool, name: str, args: OpenObject
    ) -> _Answer | Awaitable[_Answer]:
        if name == "_callback":
            work = cast("Coroutine[object, object, _Answer]", args["awaitable"])
            return work if is_async else asyncio.run(work)
        active = _binding.current.get()
        own = self._binding
        if active is not None and active.backend is not own.backend:
            raise errors.WrongClient("this View belongs to another client")
        mode = "async" if is_async else "sync"
        bound = active or own
        if bound.flavor not in ("host", mode):
            package = (
                "blockether.vis.aio" if bound.flavor == "async" else "blockether.vis"
            )
            raise errors.WrongClient(f"this binding is {bound.flavor}: use {package}")
        call = own.backend.acall if is_async else own.backend.call
        op = cast("OperationId", f"View.{name}")
        given = cast("Args", {"self": self._data, **args})
        return cast("_Answer | Awaitable[_Answer]", call(op, given, bound))

    def _judge(self, event: _types.SdkViewEvent) -> object:
        errors = _judged(self._validators, event.get("values") or {})
        return self._request(
            inspect.iscoroutinefunction(self.state),
            "_validated",
            {"request_id": event.get("request_id"), "errors": errors},
        )

    def _settle(self, answer: _Answer) -> _Answer:
        if "is_open" in answer:
            self._is_open = bool(answer["is_open"])
        if "is_archived" in answer:
            self._data["is_archived"] = answer["is_archived"]
        if "result" in answer:
            self._result = answer["result"]
        view = answer.get("view")
        if isinstance(view, dict):
            self._data["nodes"] = view.get("nodes", [])
            self._seq = self._watch_seq = int(view.get("seq", 0))
            self._learn(view.get("nodes"))
        elif answer.get("seq") == self._seq + 1:
            self._seq += 1
            self._watch_seq = self._seq
        return answer

    def _refuse_closed(self) -> Never:
        raise errors.ViewClosed(self.id, self.reason, self.note)

    @contextmanager
    def batch(self) -> Iterator[Self]:
        """Send related changes together when the outer batch ends."""
        with self._lock:
            self._batch_depth += 1
            try:
                yield self
            finally:
                self._batch_depth -= 1
                if self._batch_depth == 0:
                    self.flush()

    @asynccontextmanager
    async def _abatch(self) -> AsyncIterator[Self]:
        async with self._async_lock:
            self._batch_depth += 1
            try:
                yield self
            finally:
                self._batch_depth -= 1
                if self._batch_depth == 0:
                    await _await_twin(self.flush())

    batch = _link_async(batch, _abatch)

    def _enqueue(self, op: _Op) -> bool:
        if not self._is_open:
            self._refuse_closed()
        # Outside a batch, keep the last value for each field of adjacent writes.
        # Do not fold across other nodes or past a selection change.
        previous = self._buffer[-1] if self._buffer else None
        if (
            self._batch_depth == 0
            and previous is not None
            and op["op"] in ("set", "set-value")
            and previous["op"] == op["op"]
            and previous.get("node_id") == op.get("node_id")
            and not ({"is_selectable", "selected_ids"} & (op.keys() | previous.keys()))
        ):
            op = self._buffer[-1] = {**previous, **op}
        elif (
            previous is not None
            and op["op"] == previous["op"] == "append"
            and previous.get("node_id") == op.get("node_id")
            and _merge_append(previous, op)
        ):
            op = previous
        else:
            self._buffer.append(op)
        return self._batch_depth == 0 and (
            op["op"] in ("add-node", "remove-node")
            or len(self._buffer) >= _MAX_BATCH
            or _batch_size(op) >= _MAX_BATCH
            or self._since_ms(self._last_flush) >= self._flush_ms
        )

    def _push(self, op: _Op) -> Self:
        with self._lock:
            if self._enqueue(op):
                self.flush()
        return self

    async def _apush(self, op: _Op) -> Self:
        async with self._async_lock:
            if self._enqueue(op):
                await self._aflush_locked()
        return self

    _push = _link_async(_push, _apush)

    def _take_buffer(self) -> _Op | None:
        if not self._buffer:
            return None
        ops, self._buffer = self._buffer, []
        body: _Op = {"ops": ops}
        if self._validators_dirty:
            body["validators"] = list(self._validators)
            self._validators_dirty = False
        return body

    def _settle_buffer(self, reply: _Answer) -> None:
        self._settle(reply)
        self._last_flush = time.monotonic()

    def _write_buffer(self, name: str = "flush") -> _Work[Self]:
        body = self._take_buffer()
        if body is None:
            return self
        if not self._is_open:
            self._refuse_closed()
        self._settle_buffer((yield (name, body)))
        if not self._is_open:
            self._refuse_closed()
        return self

    @_io
    def _flush_locked(self) -> _Work[Self]:
        return (yield from self._write_buffer())

    async def _aflush_locked(self) -> Self:
        return await _async_work(self, self._write_buffer)

    def flush(self) -> Self:
        """Send pending edits before a read or close."""
        with self._lock:
            return self._flush_locked()

    async def _aflush(self) -> Self:
        async with self._async_lock:
            return await self._aflush_locked()

    flush = _link_async(flush, _aflush)

    @_io
    def update(self, *nodes: NodeInput | Sequence[NodeInput]) -> _Work[None]:
        """Replace the UI nodes in this view."""
        yield from self._write_buffer()
        clean, validators = _strip_validators(nodes)
        previous = self._validators
        self._validators = validators
        try:
            self._settle(
                (yield ("update", {"nodes": clean, "validators": list(validators)}))
            )
        except BaseException:
            self._validators = previous
            raise
        if not self._is_open:
            self._refuse_closed()
        self._learn(clean)

    @operation("View.action", kind="method", validate=_operator_action)
    def action(self, action: str | Mapping[str, JSONValue]) -> types.ViewOutcome:
        """Apply an action to this view."""
        ...

    @_io
    def state(self) -> _Work[OpenObject | None]:
        """Return the current view picture."""
        view = yield from self._read_state()
        return cast("OpenObject | None", view)

    def _read_state(self, name: str = "state") -> _Work[_types.ViewSnapshot | None]:
        yield from self._write_buffer()
        answer = self._settle((yield (name, {})))
        self._last_read = time.monotonic()
        return answer.get("view")

    def _watch_ready(self, reply: _Answer) -> str | None:
        ready = reply.get("readiness")
        if ready == "closed":
            with self._lock:
                self._settle({"is_open": False, "result": reply.get("result")})
        return ready

    def changed(self) -> Future[str]:
        """Return a future that reports the first unread change, event, or close."""
        watch = _Watch()
        with self._lock:
            try:
                self.flush()
            except errors.ViewClosed:
                pass
            key = self._cursor, self._watch_seq
            if not self._is_open:
                watch.set_result("closed")
                return watch
        immediate = None
        with self._watch_lock:
            group = self._watches.get(key)
            if group is None:
                reply = self._request(
                    False, "_watch", {"after": key[0], "after_seq": key[1]}
                )
                if reply.get("readiness"):
                    immediate = reply
                else:
                    group = self._watches[key] = _WatchGroup(self, key, reply)
                    group.start(group.wait)
            if group is not None:
                group.add(watch)
        if immediate is not None:
            ready = self._watch_ready(immediate)
            assert ready is not None
            watch.set_result(ready)
        return watch

    async def _apoll_watch(self, after: int, seq: int) -> str:
        reply = await self._request(True, "_watch", {"after": after, "after_seq": seq})
        if ready := self._watch_ready(reply):
            return ready
        watch_id = _watch_id(reply)
        try:
            while True:
                reply = await self._request(
                    True,
                    "_watch_result",
                    {"watch_id": watch_id, "wait_ms": WAIT_MS},
                )
                if ready := self._watch_ready(reply):
                    return ready
        except BaseException:
            with suppress(Exception):
                await self._request(True, "_unwatch", {"watch_id": watch_id})
            raise

    async def _achanged(self) -> str:
        async with self._async_lock:
            try:
                await _await_twin(self.flush())
            except errors.ViewClosed:
                pass
            if not self._is_open:
                return "closed"
            key = self._cursor, self._watch_seq
            group = self._async_watches.get(key)
            if group is None:
                task = asyncio.create_task(self._apoll_watch(*key))
                count = 0
            else:
                task, count = group
            self._async_watches[key] = (task, count + 1)
        try:
            return await asyncio.shield(task)
        finally:
            _, count = self._async_watches[key]
            if count == 1:
                self._async_watches.pop(key)
                if not task.done():
                    task.cancel()
            else:
                self._async_watches[key] = (task, count - 1)

    changed = _link_async(changed, _achanged)

    def __getattr__(self, name: str) -> Never:
        if name in {"sleep", "wait"}:
            raise AttributeError(_LIVE_WAIT_HINT)
        raise AttributeError(
            f"{type(self).__name__!r} object has no attribute {name!r}"
        )

    @property
    def scope(self) -> Literal["session", "global"]:
        """Who this app belongs to."""
        return "global" if self.placement == "global" else "session"

    @property
    def is_persistent(self) -> bool | None:
        """True when this app is stored on disk."""
        return self._data.get("is_persistent")

    @property
    def settings_key(self) -> str | None:
        """The app settings key."""
        return self._data.get("settings_key")

    @property
    def is_archived(self) -> bool:
        """True when this app is archived."""
        return bool(self._data.get("is_archived"))

    @property
    def is_closed(self) -> bool:
        """True when this view is closed."""
        return not self._is_open

    @property
    def is_interrupted(self) -> bool:
        """True when the view has ended."""
        if (
            not inspect.iscoroutinefunction(self.state)
            and self._is_open
            and self._since_ms(self._last_read) >= self._flush_ms
        ):
            try:
                self.state()
            except errors.ViewClosed:
                pass
        return not self._is_open

    @property
    def reason(self) -> str | None:
        """Why the view ended, if known."""
        return self._result.get("reason") if isinstance(self._result, dict) else None

    @property
    def is_from_human(self) -> bool:
        """True when a person ended the view."""
        return isinstance(self._result, dict) and bool(
            self._result.get("is_from_human")
        )

    @property
    def note(self) -> str | None:
        """The person's comment when they stopped the view."""
        return self._result.get("note") if isinstance(self._result, dict) else None

    @property
    def result(self) -> OpenObject | str | None:
        """The verdict or compact result after close."""
        return self._result

    def _node_state(self, node_id: str) -> _types.ViewNode:
        if inspect.iscoroutinefunction(self.state):
            nodes = self._data.get("nodes")
        else:
            held = self.state()
            nodes = held.get("nodes") if held else None
        return self._find_node(nodes, node_id)

    @staticmethod
    def _find_node(
        nodes: Iterable[_types.ViewNode] | None, node_id: str
    ) -> _types.ViewNode:
        stack = list(nodes or [])
        while stack:
            node = stack.pop(0)
            if not isinstance(node, dict):
                continue
            if (node.get("id") or node.get("name")) == node_id:
                return node
            stack.extend(node.get("children") or [])
        raise KeyError(f"this view has no node {node_id!r}")

    @_io
    def values(self) -> _Work[dict[str, _types.ViewInputValue]]:
        """Return the values of non-secret inputs."""
        view = yield from self._read_state("values")
        found = {}
        stack = list((view and view.get("nodes")) or [])
        inputs = ui._input_types()
        while stack:
            node = stack.pop(0)
            if not isinstance(node, dict):
                continue
            stack.extend(node.get("children") or [])
            if node.get("type") in inputs and not node.get("is_secret"):
                found[str(node.get("id") or node.get("name"))] = node.get("value")
        return found

    @_io
    def events(self, **options: Never) -> _Work[builtins.list[ui.ViewEvent]]:
        """Drain human actions since the last read."""
        if "timeout" in options:
            raise TypeError(_LIVE_WAIT_HINT)
        if options:
            raise TypeError(
                f"events() got an unexpected keyword argument {next(iter(options))!r}"
            )
        yield from self._write_buffer()
        answer = yield ("events", {"after": self._cursor})
        self._settle(answer)
        self._cursor = int(answer.get("cursor", self._cursor))
        self._watch_seq = int(answer.get("seq", self._watch_seq))
        fresh = [
            ui.ViewEvent._from_wire(raw)
            for raw in answer.get("events", [])
            if raw.get("type") != "validate"
        ]
        if not self._is_pushed:
            for event in fresh:
                result = self._deliver(event)
                if result is not None:
                    yield ("_callback", {"awaitable": result})
        return fresh

    def _callback_failure(self, error: Exception) -> tuple[str, str, str]:
        _LOG.exception("View %s: an event callback failed", self.id)
        return (
            f"An event callback failed: {type(error).__name__}: {error}",
            "error",
            "".join(traceback.format_exception(error)),
        )

    def _call_event(
        self, callback: Callable[[ui.ViewEvent], object], event: ui.ViewEvent
    ) -> object:
        try:
            result = callback(event)
            return asyncio.run(result) if inspect.iscoroutine(result) else result
        except Exception as error:
            entry = self._callback_failure(error)
            if self.placement in {"attachment", "global"}:
                try:
                    self.log(*entry).flush()
                except Exception:
                    _LOG.exception(
                        "View %s: the failure did not reach its log", self.id
                    )
        return None

    async def _acall_event(
        self, callback: Callable[[ui.ViewEvent], object], event: ui.ViewEvent
    ) -> object:
        try:
            result = callback(event)
            return await result if inspect.isawaitable(result) else result
        except Exception as error:
            entry = self._callback_failure(error)
            if self.placement in {"attachment", "global"}:
                try:
                    await _await_twin(self.log(*entry))
                    await _await_twin(self.flush())
                except Exception:
                    _LOG.exception(
                        "View %s: the failure did not reach its log", self.id
                    )
        return None

    def _deliver(self, event: ui.ViewEvent) -> Coroutine[object, object, None] | None:
        listeners = tuple(self._listeners)
        if inspect.iscoroutinefunction(self.state):

            async def deliver() -> None:
                for callback in listeners:
                    await self._acall_event(callback, event)

            return deliver()
        for callback in listeners:
            self._call_event(callback, event)
        return None

    def on_event(self, callback: _Callback) -> _Callback:
        """Call this function for each event that the view reads."""
        if not callable(callback):
            raise TypeError("on_event needs a callable")
        self._listeners.append(callback)
        return callback

    def _learn(self, nodes: object) -> None:
        if not isinstance(nodes, list):
            return
        self._nodes = {}
        self._order = []
        self._parents = {}
        self._index(nodes)

    def _index(self, nodes: Iterable[NodeInput], parent: str | None = None) -> None:
        # Keep parent ids so a dropped container also drops what it holds.
        for node in nodes:
            if not isinstance(node, dict):
                continue
            node_id = node.get("id") or node.get("name")
            if not node_id:
                continue
            self._parents[str(node_id)] = parent
            children = node.get("children")
            if node.get("type") not in ("flex", "grid"):
                self._nodes[str(node_id)] = str(node.get("type") or "plaintext")
                self._order.append(str(node_id))
            if isinstance(children, list):
                self._index(children, str(node_id))

    def _since_ms(self, stamp: float | None) -> float:
        """Milliseconds since a stamp, and forever when there has not been one."""
        if stamp is None:
            return float("inf")
        return (time.monotonic() - stamp) * 1000.0

    def node(self, node_id: object) -> AuthorValue:
        """Return the node handle for this id (for example, `Status` or `Table`); use `isinstance` to check its type."""
        name = str(node_id)
        type_name = self._nodes.get(name)
        if not type_name:
            known = ", ".join(self._order) or "no nodes"
            raise KeyError(f"this view has no node {name!r} — it has {known}")
        if type_name == "toggle":
            handle = ui.Toggle
        else:
            handle = (
                ui.Input
                if type_name in ui._input_types()
                else ui._LIVE_NODES.get(type_name, ui.Node)
            )
        return handle(self, name, type_name)

    def __getitem__(self, node_id: object) -> AuthorValue:
        """Return the node handle for this id (for example, `Status` or `Table`); use `isinstance` to check its type.

        Raise KeyError when the node is absent.
        """
        return self.node(node_id)

    def __contains__(self, node_id: object) -> bool:
        """Return True when the view has a node with this id."""
        return str(node_id) in self._nodes

    def __iter__(self) -> Iterator[str]:
        """Iterate over the node ids in view order."""
        return iter(list(self._order))

    def _only(self, type_name: str, verb: str) -> AuthorValue:
        ids = [i for i in self._order if self._nodes.get(i) == type_name]
        if len(ids) == 1:
            return self.node(ids[0])
        if not ids:
            raise KeyError(
                f"view.{verb}() needs a {type_name} node and this view has none"
            )
        raise KeyError(
            f"view.{verb}() is ambiguous: this view has {len(ids)} {type_name} nodes — "
            f"address one by id ({', '.join(ids)})"
        )

    def status(
        self, text: object, tone: str | None = None, detail: str | None = None
    ) -> View:
        """Set the text of the only status node. Raise KeyError unless the view has exactly one status node."""
        return self._only("status", "status").set(text, tone=tone, detail=detail)

    def progress(
        self,
        value: float | None = None,
        done: float | None = None,
        total: float | None = None,
    ) -> View:
        """Set the bar of the only progress node. Raise KeyError unless the view has exactly one progress node."""
        return self._only("progress", "progress").set(
            value=value, done=done, total=total
        )

    def stat(
        self, stat_id: object, value_text: object, label: str, tone: str | None = None
    ) -> View:
        """Add or replace a counter of the only stat node. Raise KeyError unless the view has exactly one stat node."""
        return self._only("stat", "stat").set(stat_id, value_text, label, tone=tone)

    def step(
        self,
        step_id: object,
        label: str,
        tone: str | None = None,
        detail: str | None = None,
        value: str | None = None,
    ) -> View:
        """Add or replace a step of the only steps node. Raise KeyError unless the view has exactly one steps node."""
        return self._only("steps", "step").set(
            step_id, label, tone=tone, detail=detail, value=value
        )

    def write(
        self, *lines: str | Sequence[str], tone: ui.LogTone | None = None
    ) -> View:
        """Append lines to the only log node. Raise KeyError unless the view has exactly one log node."""
        return self._only("log", "write").write(*lines, tone=tone)

    def row(
        self,
        row_id: object,
        cells: Iterable[object],
        tone: str | None = None,
        parent: str | None = None,
    ) -> View:
        """Add or replace a row of the only table node. Raise KeyError unless the view has exactly one table node."""
        return self._only("table", "row").upsert(
            row_id, cells, tone=tone, parent=parent
        )

    def group(
        self,
        group_id: object,
        label: str | None = None,
        tone: str | None = None,
        order: int | None = None,
        is_open: bool | None = None,
    ) -> View:
        """Declare or change a group of the only table node. Raise KeyError unless the view has exactly one table node."""
        return self._only("table", "group").group(
            group_id, label=label, tone=tone, order=order, is_open=is_open
        )

    def link(
        self,
        link_id: object,
        label: str,
        target: object,
        target_kind: str | None = None,
        tone: str | None = None,
    ) -> View:
        """Add or replace a link of the only link node. Raise KeyError unless the view has exactly one link node."""
        return self._only("link", "link").add(
            link_id, label, target, target_kind=target_kind, tone=tone
        )

    def _inside(self, node_id: str) -> set[str]:
        """`node_id` and the id of every node in it, at any depth."""
        inside = {node_id}
        for other in self._parents:
            parent, seen = self._parents.get(other), set()
            while parent is not None and parent not in seen:
                if parent == node_id:
                    inside.add(other)
                    break
                seen.add(parent)
                parent = self._parents.get(parent)
        return inside

    @_io
    def add(self, node: NodeInput, after: object = None) -> _Work[ui.Node | Self]:
        """Add a node and return its handle, or this view for a layout."""
        (clean,), validators = _strip_validators([node])
        if validators:
            self._validators = {**self._validators, **validators}
            self._validators_dirty = True
        op = {"op": "add-node", "node_spec": clean}
        if after is not None:
            op["after"] = str(after)
        if self._enqueue(op):
            yield from self._write_buffer("add")
        self._index([node], None if after is None else self._parents.get(str(after)))
        name = str(node.get("id") or node.get("name"))
        return self.node(name) if name in self else self

    @_io
    def drop(self, node_id: object) -> _Work[Self]:
        """Drop a node and its children."""
        name = str(node_id)
        gone = self._inside(name)
        if gone.intersection(self._validators):
            self._validators = {
                key: checks
                for key, checks in self._validators.items()
                if key not in gone
            }
            self._validators_dirty = True
        if self._enqueue({"op": "remove-node", "node_id": name}):
            yield from self._write_buffer("drop")
        for child in gone:
            self._nodes.pop(child, None)
            self._parents.pop(child, None)
        self._order = [i for i in self._order if i not in gone]
        return self

    @_io
    def close(
        self,
        reason: str | None = None,
        summary: str | None = None,
        error: str | None = None,
        artifact_id: str | None = None,
        selection_snapshots: Mapping[str, JSONValue] | None = None,
        model_result: str | None = None,
    ) -> _Work[OpenObject | str | None]:
        """Close the view and return its verdict. Repeated closes keep the first result."""
        if not self._is_open:
            return self._result
        try:
            yield from self._write_buffer()
        except errors.ViewClosed:
            return self._result
        self._settle(
            (
                yield (
                    "close",
                    {
                        "reason": reason,
                        "summary": summary,
                        "error": error,
                        "artifact_id": artifact_id,
                        "selection_snapshots": selection_snapshots,
                        "model_result": model_result,
                    },
                )
            )
        )
        self._is_open = False
        return self._result

    def __enter__(self) -> Self:
        return self

    async def __aenter__(self) -> Self:
        return self

    @staticmethod
    def _ending(
        kind: type[BaseException] | None, error: BaseException | None
    ) -> _Ending:
        if error is None:
            return {}
        if isinstance(error, asyncio.CancelledError):
            return {"reason": "cancelled"}
        return {
            "reason": "failed",
            "error": str(error) or (kind or type(error)).__name__,
        }

    def __exit__(
        self,
        kind: type[BaseException] | None,
        error: BaseException | None,
        traceback: TracebackType | None,
    ) -> Literal[False]:
        self.close(**self._ending(kind, error))
        return False

    async def __aexit__(
        self,
        kind: type[BaseException] | None,
        error: BaseException | None,
        traceback: TracebackType | None,
    ) -> Literal[False]:
        await _await_twin(self.close(**self._ending(kind, error)))
        return False

    def _app_call(self, name: str, fields: OpenObject) -> _Work[_Answer]:
        yield from self._write_buffer()
        return self._settle((yield (name, fields)))

    @_io
    def reply(
        self,
        node_id: object,
        body: str,
        *,
        thread_id: object = None,
        anchor: _types.ViewAnchor | Mapping[str, JSONValue] | None = None,
        item_id: object = None,
        submission_id: object = None,
    ) -> _Work[JSONObject]:
        """Reply to a person in a thread of this app."""

        def optional_id(value: object) -> str | None:
            return None if value is None else str(value)

        answer = yield from self._app_call(
            "reply",
            {
                "node_id": str(node_id),
                "body": body,
                "anchor": anchor,
                "thread_id": optional_id(thread_id),
                "item_id": optional_id(item_id),
                "submission_id": optional_id(submission_id),
            },
        )
        return cast("JSONObject", answer)

    @_io
    def set_status(
        self, submission_id: object, status: str, *, note: str | None = None
    ) -> _Work[_types.ViewSubmission | None]:
        """Advance the status of a submission."""
        answer = yield from self._app_call(
            "set_status",
            {"submission_id": str(submission_id), "status": status, "note": note},
        )
        return answer.get("submission")

    @staticmethod
    def _check_status(status: str | None) -> None:
        stages = _receipt_stages()
        if status is not None and status not in stages:
            raise ValueError(
                f"status must be one of {', '.join(stages)}, got {status!r}"
            )

    @_io
    def submissions(
        self, status: str | None = None
    ) -> _Work[builtins.list[_types.ViewSubmission]]:
        """Return the app receipts, oldest first, with an optional status filter."""
        self._check_status(status)
        view = yield from self._read_state("submissions")
        return [
            row.copy()
            for row in (view.get("submissions", []) if view else [])
            if status is None or row.get("status") == status
        ]

    @_io
    def submission(self, submission_id: object) -> _Work[_types.ViewSubmission]:
        """Return a receipt by id. An unknown id raises KeyError."""
        view = yield from self._read_state("submission")
        wanted = str(submission_id)
        for receipt in view.get("submissions", []) if view else []:
            if receipt.get("id") == wanted:
                return receipt.copy()
        raise KeyError(f"this app has no submission {wanted!r}")

    @_io
    def thread(
        self, node_id: object, thread_id: str | None = None
    ) -> _Work[_types.ViewThread]:
        """Return a thread of a thread, diff, or canvas node."""
        view = yield from self._read_state("thread")
        node = self._find_node(view and view.get("nodes"), str(node_id))
        if node.get("type") == "thread":
            thread = {
                k: node[k]
                for k in ("id", "anchor", "messages", "draft", "is_resolved")
                if k in node
            }
            return cast("_types.ViewThread", thread)
        for found in node.get("threads") or []:
            if found.get("id") == thread_id:
                return cast("_types.ViewThread", dict(found))
        raise KeyError(f"node {node_id!r} has no thread {thread_id!r}")

    @_io
    def set_shortcuts(
        self, shortcuts: Sequence[_types.ViewShortcut | Mapping[str, JSONValue]]
    ) -> _Work[_types.SdkViewStatus]:
        """Replace the shortcuts of this app."""
        op = {"op": "shortcuts", "shortcuts": _shortcut_payload(shortcuts)}
        answer = yield from self._app_call("set_shortcuts", {"ops": [op]})
        return cast("_types.SdkViewStatus", answer)

    @_io
    def log(
        self, message: str, level: str = "info", detail: str | None = None
    ) -> _Work[Self]:
        """Write one entry in the app's log."""
        if self._enqueue({**ui._log_op(message, level, detail)}):
            yield from self._write_buffer("log")
        return self

    @_io
    def set_agent_note(self, text: str) -> _Work[_types.SdkViewStatus]:
        """Set the model-facing note of this app."""
        op = {"op": "agent-note", "text": text}
        answer = yield from self._app_call("set_agent_note", {"ops": [op]})
        return cast("_types.SdkViewStatus", answer)

    def run(self, callback: Callable[[ui.ViewEvent], object]) -> int:
        """Serve app events until close, a false callback result, or Ctrl-C."""
        from blockether.vis._symbols import _require_sync

        _require_sync(callback, "View.run")
        served = 0
        watch = None
        try:
            while self._is_open:
                watch = self.changed()
                why = watch.result()
                for event in self.events():
                    served += 1
                    result = callback(event)
                    if inspect.isawaitable(result):
                        if inspect.iscoroutine(result):
                            result.close()
                        raise TypeError("View.run callback returned an awaitable")
                    if result is False:
                        return served
                if why == "closed":
                    break
        except KeyboardInterrupt:
            if watch is not None:
                watch.cancel()
        return served

    async def _arun(self, callback: Callable[[ui.ViewEvent], object]) -> int:
        served = 0
        while self._is_open:
            why = await _await_twin(self.changed())
            for event in await _await_twin(self.events()):
                served += 1
                if await self._acall_event(callback, event) is False:
                    return served
            if why == "closed":
                break
        return served

    run = _link_async(run, _arun)

    @_io
    def archive(self) -> _Work[JSONObject]:
        """Close the app and keep it in the archived list."""
        answer = yield from self._app_call("archive", {})
        self._is_open = False
        return cast("JSONObject", answer)


def _watch_id(answer: _Answer) -> str:
    return cast("dict[str, str]", answer)["watch_id"]


def _rows(op: _Op, key: str) -> list[_Op]:
    """The items that an append op adds under `key`."""
    return list(cast("Iterable[_Op]", op.get(key) or ()))


def _merge_append(earlier: _Op, op: _Op) -> bool:
    """Fold the items of `op` into the adjacent `earlier` append, or answer False."""
    if earlier.get("tone") != op.get("tone"):
        return False
    keys = [k for k in earlier if k not in ("op", "node_id", "tone")]
    other = [k for k in op if k not in ("op", "node_id", "tone")]
    if set(keys) | set(other) <= {"objects", "meshes"}:
        # A scene applies meshes before objects, so one append carries both. An
        # object change merges onto the change before it, like the engine merge.
        for key in ("meshes", "objects"):
            merged = {}
            for item in _rows(earlier, key) + _rows(op, key):
                old = merged.get(item.get("id"), {}) if key == "objects" else {}
                merged[item.get("id")] = {**old, **item}
            if merged:
                earlier[key] = list(merged.values())
        return True
    if len(keys) != 1 or keys != other:
        return False
    key = keys[0]
    if key == "lines":
        earlier[key] = _rows(earlier, key) + _rows(op, key)
        return True
    merged = {}
    for item in _rows(earlier, key) + _rows(op, key):
        # A repeated id keeps its position and takes the newest values, as the
        # engine upsert does.
        merged[item.get("id")] = item
    earlier[key] = list(merged.values())
    return True


def _batch_size(op: _Op) -> int:
    return max((len(v) for v in op.values() if isinstance(v, list)), default=1)


def _receipt_stages() -> list[str]:
    """The stages of one Send receipt, in order. The view schema owns them.

    The host refuses a step back.
    """
    from blockether.vis import _contracts

    return _contracts.definition("view", "submission_status")["enum"]
