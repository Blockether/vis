"""Tool declarations, host APIs and extension lifecycle contracts.

For authoring workflows and examples, use the
[extension tutorial](https://vis.blockether.com/extension-development.html)
and [extension API guide](https://vis.blockether.com/extension-api.html).
"""

from __future__ import annotations
import __future__

import ast
import asyncio
import base64
import builtins
import inspect
import io
import json
import logging
import math
import mimetypes
import os
import re
import sys
import threading
import time
from asyncio import CancelledError as _CancelledError
from collections.abc import Callable, Iterable, Iterator, Mapping, Sequence, Set
from collections.abc import MutableMapping as _MutableMapping
from concurrent.futures import InvalidStateError
from concurrent.futures import wait as _wait_futures
from contextlib import contextmanager
from contextvars import ContextVar as _ContextVar
from contextvars import copy_context
from dataclasses import MISSING, dataclass, field, fields, is_dataclass
from functools import cached_property
from os import PathLike
from pathlib import Path
from types import (
    FunctionType,
    MappingProxyType,
    MethodType,
    ModuleType,
    NotImplementedType,
    SimpleNamespace,
    TracebackType,
    UnionType,
)
from typing import (
    TYPE_CHECKING,
    Annotated,
    Any,
    ClassVar,
    Final,
    Generic,
    Literal,
    Never,
    NotRequired,
    Optional,
    ParamSpec,
    Protocol,
    Self,
    SupportsIndex,
    SupportsInt,
    TypeAlias,
    TypedDict,
    TypeVar,
    Union,
    Unpack,
    cast,
    get_args,
    get_origin,
    overload,
    runtime_checkable,
)

from blockether.vis._task_future import HostFuture
from blockether.vis._wire import (
    JSONInput,
    JSONValue,
    _DoorRequest,
    _LazyModule,
    _SignalWire,
)

__all__ = [
    "Activity",
    "ActivityAudio",
    "ActivityBlock",
    "ActivityCode",
    "ActivityDiff",
    "ActivityFile",
    "ActivityHeading",
    "ActivityImage",
    "ActivityMarkdown",
    "ActivityPresentation",
    "ActivityProgress",
    "ActivitySection",
    "ActivityTable",
    "ActivityTerminal",
    "ActivityTerminalLine",
    "ActivityText",
    "ActivityVideo",
    "Answer",
    "AttachmentFigure",
    "AttachmentImage",
    "Automation",
    "Badge",
    "Board",
    "BoardIssueFields",
    "Bus",
    "Button",
    "Canvas",
    "CanvasCardFields",
    "CanvasCardOptions",
    "CanvasItemFields",
    "CanvasItemOptions",
    "CanvasValue",
    "Card",
    "Catalog",
    "ChangeFuture",
    "Chart",
    "Dialog",
    "DiffNode",
    "Extension",
    "FieldSpec",
    "GATE_OPS",
    "GlobalApp",
    "Grant",
    "HelpDocument",
    "Host",
    "HostFuture",
    "ImageNode",
    "Input",
    "Interrupted",
    "JSONInput",
    "JSONValue",
    "JailedShellStartOptions",
    "Keybinding",
    "Link",
    "ListNode",
    "LiveAttachment",
    "LiveEvent",
    "LiveOptions",
    "LiveView",
    "Log",
    "LogTone",
    "MediaNode",
    "Menu",
    "MethodDecorator",
    "NamespaceSpec",
    "NetworkFilter",
    "Node",
    "OpHook",
    "ParameterSpec",
    "Progress",
    "Provider",
    "ProviderAPIStyle",
    "ProviderCredential",
    "ProviderError",
    "ProviderLimit",
    "ProviderLimitKind",
    "ProviderLimitPrecision",
    "ProviderLimitScope",
    "ProviderLimitSource",
    "ProviderLimitStatus",
    "ProviderLimitWindow",
    "ProviderLimits",
    "ProviderModel",
    "ProviderPreset",
    "ProviderStatus",
    "ProviderWindowKind",
    "ProviderWindowUnit",
    "PythonRuntime",
    "Scene",
    "Section",
    "SessionApp",
    "Setting",
    "ShellFuture",
    "ShellLogs",
    "ShellResult",
    "ShellStartOptions",
    "Signal",
    "SlashCommand",
    "Spinner",
    "Stat",
    "Status",
    "Steps",
    "Subscription",
    "Symbol",
    "SymbolTag",
    "Table",
    "TextNode",
    "ThreadNode",
    "Timeline",
    "Toggle",
    "ToolSpec",
    "Tools",
    "TypeSpec",
    "activity",
    "attachments",
    "bus",
    "ctx",
    "extension",
    "fs",
    "hook",
    "log",
    "notice",
    "python",
    "secrets",
    "shells",
    "slash",
    "state",
    "testing",
    "tools",
    "ui",
    "views",
]


_HOST_NAMES = ("council", "models", "session", "sessions", "speech")


def __dir__() -> list[str]:
    """List exports and the host services available to extensions."""
    return sorted((*__all__, *_HOST_NAMES))


# A setting value: `bool` for a boolean setting, `str` for a choice setting.
_SettingValue = TypeVar("_SettingValue", bool, str)
_ActivityParams = ParamSpec("_ActivityParams")
_ProviderRow = TypeVar("_ProviderRow")
_SyncResult = TypeVar("_SyncResult")


@runtime_checkable
class Host(Protocol):
    """Operations every injected or outside `vis` host must implement."""

    def workspace_root(self) -> str:
        """Read the active session working copy, or the outside process directory."""
        ...

    def project_root(self) -> str:
        """Read this extension's project in the session working copy, or the outside process directory."""
        ...

    def python_environment(self) -> str:
        """Read the project's `python.environment`: `project` or `shared`."""
        ...

    def python_dependency_sync(self) -> str:
        """Read the project's `python.dependency_sync`: `auto` or `never`."""
        ...

    def python_runtime(self) -> Mapping[str, Any]:
        """Read where this Vis keeps its Python: launcher, executables and shared packages."""
        ...

    def workspace_files(self) -> list[str] | None:
        """List the files that Git sees in the working copy, or None without Git."""
        ...

    def setting_declaration(self, spec: Mapping[str, Any]) -> Mapping[str, Any]:
        """Validate a declaration and fill defaults from the contract schema."""
        ...

    def setting(self, id: str, default: _SettingValue) -> _SettingValue:
        """Read one setting from the current callback snapshot, as the type of `default`."""
        ...

    def setting_root(self) -> str:
        """The project directory that `read` and `write` of a setting receive."""
        ...

    def state_get(self, key: str) -> Any:
        """Read one value out of the extension's durable state."""
        ...

    def state_put(self, key: str, value: Any) -> None:
        """Write one JSON value into the extension's durable state."""
        ...

    def state_del(self, key: str) -> None:
        """Drop one key from the extension's durable state."""
        ...

    def state_keys(self) -> list[str]:
        """List every key the extension's durable state holds."""
        ...

    def log(self, level: str, message: str) -> None:
        """Emit one engine log line at a level."""
        ...

    def notify(
        self,
        text: str,
        level: str,
        title: str | None,
        duration_ms: int | None,
        notice_id: str | None,
        scope: str | None,
    ) -> None:
        """Show one toast in the session, or in every open session for a global scope."""
        ...

    def bus_publish(self, topic: str, data_json: str, scope: str) -> int:
        """Give one signal to the subscribers that get it. Return their count."""
        ...

    def bus_subscribe(
        self, pattern: str, listener: Callable[[Any], Any], scope: str | None
    ) -> str:
        """Call `listener` with each later signal of `pattern`. Return the subscription ID.

        A signal is a dict of `topic`, `data_json` (the JSON text of the publisher),
        `scope` and `published_at_ms`.
        """
        ...

    def bus_unsubscribe(self, subscription_id: str) -> bool:
        """End one subscription of this extension. Return True when it was open."""
        ...

    def request(self, frame: str) -> str:
        """Send one SDK request frame as JSON. Return the reply envelope as JSON."""
        ...

    def bound_session(self) -> str | None:
        """Return the ID of the bound Vis session, or None."""
        ...

    def shell(self, options: Mapping[str, Any]) -> Mapping[str, Any]:
        """Start one shell Task, or attach to a live alias."""
        ...

    def jailed_shell(self, options: Mapping[str, Any]) -> Mapping[str, Any]:
        """Run one shell operation inside the workspace jail."""
        ...

    def shell_task(
        self, token: Any, op: str, options: Mapping[str, Any]
    ) -> Mapping[str, Any] | list[Mapping[str, Any]] | bool:
        """Read, cancel, or send to the shell Task that this capability names."""
        ...

    def call_env(self) -> Mapping[str, str | None]:
        """Read the variables that `before` op hooks added to the current tool call."""
        ...

    def is_detached(self) -> bool:
        """True when the current tool let its caller continue without it."""
        ...

    def tool_call_provider(self) -> str | None:
        """Return the provider that served the model tool call that runs now, or None."""
        ...

    def request_input(
        self,
        request_json: str,
        validator_arities_json: str,
        run_validator: Callable[[str, int, str, str], str],
    ) -> str:
        """Ask the human, and block until the answer settles or is cancelled."""
        ...

    def live(self, envelope_json: str, listener: Any = None) -> str:
        """Open, patch, read or close a live view.

        On `open`, `listener(event)` gets each human event of a panel view.

        `state` accepts timeout_ms (0..86400000) and after_seq (nonnegative).
        A positive timeout blocks until the sequence differs or the view closes.
        An unchanged timeout returns is_open=True, timed_out=True, without view.
        Ordinary state reads and changed waits return the current view with seq.
        """
        ...

    def activity(self, presentation: dict[str, Any]) -> bool:
        """Replace the running symbol's headline, summary, content and sections."""
        ...

    def reveal_secret(self, handle: str) -> str | None:
        """Resolve a `vis-secret:` handle to its plaintext."""
        ...

    def forget_secret(self, handle: str) -> bool:
        """Drop the plaintext a secret handle stands for."""
        ...

    def declare_env(self, declarations_json: str) -> str:
        """Resolve the environment variables the extension declared."""
        ...

    def call_tool(
        self, tool: str, args: Sequence[Any], kwargs: Mapping[str, Any]
    ) -> Any:
        """Run one active session tool by the name `py3` calls."""
        ...

    def read_session(self, target: Mapping[str, Any]) -> Mapping[str, Any]:
        """Read one session view as the sandbox `read_session` does."""
        ...

    def attach(self, options: Mapping[str, Any]) -> str:
        """Store one artifact of the running block. Return its descriptor as JSON."""
        ...

    def attach_reference(self, options: Mapping[str, Any]) -> str:
        """Keep a reference to a file above the limit. Return its descriptor as JSON."""
        ...

    def attachment_limit(self) -> int | None:
        """Return the most bytes that one stored artifact can have, or None."""
        ...

    def list_attachments(self) -> str:
        """List the session's artifact descriptors as JSON, pending ones included."""
        ...

    def get_attachment(self, target: str, version: int | None) -> str:
        """Return the descriptor of one artifact as JSON."""
        ...

    def read_attachment(self, target: str, version: int | None) -> str:
        """Return the bytes of one artifact as base64 text."""
        ...

    def show_attachment(self, target: str, version: int | None) -> Sequence[str | int]:
        """Queue a stored image for the next model request: id, filename, type, size."""
        ...


# The engine seeds `_host` into the module dict before exec.
_host: Host
if "_host" not in globals():  # Installed from PyPI: no host in the room, so bring one.
    from blockether.vis import _outside as outside

    _host = outside.host


_LAYER: list[_engine_host.HostLayer] = []


def _host_layer() -> _engine_host.HostLayer:
    """Return this extension's session layer through the host, created on first use."""
    if not _LAYER:
        request = _host.request
        try:
            from blockether.vis.engine._host import HostLayer
        except ModuleNotFoundError as missing:
            raise ImportError(
                f"vis.sessions needs the Python package {missing.name!r}. "
                "Add vis-agent to the dependencies of the extension project."
            ) from None
        _LAYER.append(
            HostLayer(
                request,
                read_session=lambda options: _host.read_session(options),
                bound_session=lambda: _host.bound_session(),
            )
        )
    return _LAYER[0]


_ActivityPhase = Literal["start", "success", "failure"]


class _ActivityRenderer(Protocol):
    def __call__(
        self,
        *,
        phase: _ActivityPhase,
        args: tuple[object, ...],
        kwargs: Mapping[str, object],
        result: object,
        error: BaseException | None,
    ) -> ActivityPresentation | None: ...


class _ContractField(TypedDict):
    name: str
    type: _ContractType
    required: bool
    has_default: bool
    default_is_none: bool


class _ContractType(TypedDict):
    kind: Literal[
        "any",
        "null",
        "scalar",
        "opaque",
        "unresolved",
        "union",
        "literal",
        "generic",
        "record",
        "reference",
    ]
    name: str
    description: NotRequired[str]
    fields: NotRequired[list[_ContractField]]
    arguments: NotRequired[list[_ContractType]]
    values: NotRequired[list[str | int | bool | None]]
    variadic: NotRequired[bool]
    sequence_field: NotRequired[str]


_ParameterKind = Literal[
    "positional_only",
    "positional_or_keyword",
    "var_positional",
    "keyword_only",
    "var_keyword",
]


class _ContractParameter(_ContractField):
    kind: str
    default_source: str | None


class _CallableContract(TypedDict):
    version: Literal[1]
    name: str
    tag: str
    description: str
    signature: str
    parameters: list[_ContractParameter]
    returns: _ContractType


class _SymbolSpec(TypedDict):
    marker: Literal["symbol"]
    fn: Callable[..., object]
    name: str
    tag: str
    hidden: bool
    doc: str
    contract: _CallableContract
    params: list[str]
    varargs: bool
    activity: NotRequired[dict[str, JSONValue] | None]
    detachable: NotRequired[bool]


class _NamespaceSpec(TypedDict):
    marker: Literal["namespace"]
    name: str
    methods: list[_SymbolSpec]


_SequenceContainer = (
    type[list[object]]
    | type[tuple[object, ...]]
    | type[set[object]]
    | type[frozenset[object]]
)
_ArgumentShape = (
    tuple[Literal["any"]]
    | tuple[Literal["plain"], type]
    | tuple[Literal["literal"], tuple[object, ...]]
    | tuple[Literal["record"], type, Mapping[str, object]]
    | tuple[Literal["union"], tuple["_ArgumentShape", ...]]
    | tuple[Literal["fixed"], tuple["_ArgumentShape", ...]]
    | tuple[Literal["sequence"], _SequenceContainer, "_ArgumentShape"]
    | tuple[Literal["mapping"], "_ArgumentShape"]
)


class _AutomationRules(TypedDict):
    key: str
    kinds: list[str]
    sessions: list[str]
    triggers: int
    name: int
    doc: int


class _KeyRule(TypedDict):
    pattern: str


class _CommandKeyRule(_KeyRule):
    minLength: int
    maxLength: int


class _ActionKeyRule(_KeyRule):
    maxLength: int


class _LabelKeyRule(TypedDict):
    minLength: int
    maxLength: int


class _KeybindingRules(TypedDict):
    key: _KeyRule
    command: _CommandKeyRule
    action: _ActionKeyRule
    label: _LabelKeyRule
    group: _LabelKeyRule


_ShellBatch = Sequence[_DoorRequest]


class _LocalShellDescriptor(TypedDict):
    token: object
    snapshot: Mapping[str, JSONValue]


class _SessionShellDescriptor(TypedDict):
    token: object
    snapshot: Mapping[str, JSONValue]
    session_id: str
    id: str


class _ShellDone(TypedDict):
    state: Literal["done"]
    value: Mapping[str, JSONValue]
    snapshot: NotRequired[Mapping[str, JSONValue]]


class _ShellPending(TypedDict):
    state: Literal["running", "cancelled", "failed", "missing", "abandoned"]
    snapshot: NotRequired[Mapping[str, JSONValue]]
    error: NotRequired[str | Exception]
    message: NotRequired[str]


_ShellOutcome = _ShellDone | _ShellPending
_ShellSettlement = (
    tuple[Literal["running", "cancelled"], None]
    | tuple[Literal["done"], "ShellResult"]
    | tuple[Literal["failed"], Exception]
)


class _ShellTaskCall(Protocol):
    @overload
    def __call__(
        self, token: None, op: Literal["_task_await_batch"], options: _ShellBatch, /
    ) -> list[_ShellOutcome]: ...
    @overload
    def __call__(
        self,
        token: object,
        op: Literal["await"],
        options: Mapping[str, JSONValue],
        /,
    ) -> _ShellOutcome: ...
    @overload
    def __call__(
        self,
        token: object,
        op: Literal["cancel"],
        options: Mapping[str, JSONValue],
        /,
    ) -> bool: ...
    @overload
    def __call__(
        self,
        token: object,
        op: Literal["snapshot", "send", "logs"],
        options: Mapping[str, JSONValue],
        /,
    ) -> Mapping[str, JSONValue]: ...


class _FsDoor(Protocol):
    def read(self, path: str) -> bytes: ...
    def write(self, path: str, data: str | bytes, append: bool) -> int: ...
    def list(self, path: str) -> builtins.list[str]: ...
    def copy(self, src: str, dst: str) -> int: ...
    def move(self, src: str, dst: str) -> None: ...
    def remove(self, path: str) -> bool: ...
    def mkdir(self, path: str) -> bool: ...
    def stat(self, path: str) -> dict[str, JSONValue] | None: ...


class _AnswerWire(TypedDict, total=False):
    is_submitted: bool
    reason: str
    request_id: str | None
    values: Mapping[str, JSONValue]


_Validator = Callable[..., object]
_LiveRequest = Mapping[str, object]


class _LiveRequestWithNodes(TypedDict):
    nodes: Sequence[Mapping[str, object]]


class AttachmentImage(Protocol):
    """An image that `vis.attachments.create` accepts, such as a Pillow image."""

    @property
    def mode(self) -> str: ...
    @property
    def size(self) -> tuple[int, int]: ...
    def convert(self, mode: str, /) -> Self: ...
    def save(self, fp: io.BytesIO, /, *, format: str) -> None: ...


class AttachmentFigure(Protocol):
    """A figure that `vis.attachments.create` accepts, such as a Matplotlib figure."""

    def savefig(self, fname: io.BytesIO, /, *, format: str) -> None: ...


_AttachmentSource = (
    str
    | PathLike[str]
    | bytes
    | bytearray
    | memoryview
    | AttachmentImage
    | AttachmentFigure
    | Mapping[str, object]
)
_AttachmentTarget = str | Mapping[str, object]
_AttachmentVersion = SupportsInt | SupportsIndex | float | str | bytes | bytearray


class _AttachmentPresenter(Protocol):
    def __call__(
        self,
        row: dict[str, Any],
        /,
        *,
        name: str,
        data: bytes | None,
        size: int,
        label: str | None,
        audience: str,
        display: JSONValue,
        is_document: JSONValue,
        path: str | None,
    ) -> object: ...


class _Attach(Protocol):
    def __call__(
        self,
        source: _AttachmentSource | None = None,
        filename: str | None = None,
        kind: str | None = None,
        media_type: str | None = None,
        label: str | None = None,
        audience: str = "both",
        *,
        on_event: Callable[[LiveEvent], object] | None = None,
        on_reload: Callable[[LiveAttachment], object] | None = None,
        **aliases: _AttachmentSource | None,
    ) -> dict[str, Any] | LiveAttachment: ...


class _ListAttachments(Protocol):
    def __call__(self, name: str | None = None) -> list[dict[str, Any]]: ...


class _GetAttachment(Protocol):
    def __call__(
        self, target: _AttachmentTarget, version: _AttachmentVersion | None = None
    ) -> dict[str, Any]: ...


class _ReadAttachment(Protocol):
    def __call__(
        self, target: _AttachmentTarget, version: _AttachmentVersion | None = None
    ) -> bytes: ...


class _ShowAttachment(Protocol):
    def __call__(
        self, target: _AttachmentTarget, version: _AttachmentVersion | None = None
    ) -> dict[str, str | int]: ...


class _LiveEventWire(TypedDict, total=False):
    type: str
    node_id: str
    seq: int
    value: JSONValue
    values: Mapping[str, JSONValue]
    is_set: bool
    submission_id: str
    comments: Sequence[Mapping[str, JSONValue]] | None
    action: str
    key: str
    item_ids: Sequence[str] | None
    thread_id: str
    item_id: str
    column: str
    index: int
    is_removed: bool


if TYPE_CHECKING:
    from blockether.vis.engine import _client as _engine_client
    from blockether.vis.engine import _council as _engine_council
    from blockether.vis.engine import _host as _engine_host
    from blockether.vis.engine import _speech as _engine_speech
    from blockether.vis.engine import types as _gateway_types
else:
    _engine_client = _LazyModule("blockether.vis.engine._client")
    _engine_council = _LazyModule("blockether.vis.engine._council")
    _engine_host = _LazyModule("blockether.vis.engine._host")
    _engine_speech = _LazyModule("blockether.vis.engine._speech")
    _gateway_types = _LazyModule("blockether.vis.engine.types")

sessions: _engine_host.ExtensionSessions
models: _engine_client.ExtensionModels
session: _engine_client.ExtensionSession
council: _engine_council.Council
speech: _engine_speech.Speech
_APP_MEDIA_TYPE: str
_SYMBOL_TAGS: tuple[str, ...]


if not TYPE_CHECKING:

    def __getattr__(
        name: str,
    ) -> (
        _engine_host.ExtensionSessions
        | _engine_client.ExtensionModels
        | _engine_client.ExtensionSession
        | _engine_council.Council
        | _engine_speech.Speech
        | str
        | tuple[str, ...]
    ):
        """Get a host service or the handle of the bound session."""
        if name == "sessions":
            return _host_layer().extension_sessions
        if name == "models":
            return _host_layer().extension_models
        if name == "speech":
            return _host_layer().speech
        if name in ("session", "council"):
            session_id = _host.bound_session()
            if not session_id:
                raise RuntimeError(f"vis.{name} needs a bound Vis session")
            handle = _host_layer().extension_sessions.handle(session_id)
            return handle if name == "session" else handle.council()
        if name == "_APP_MEDIA_TYPE":
            return _app_media_type()
        if name == "_SYMBOL_TAGS":
            return _symbol_tags()
        raise AttributeError(f"module {__name__!r} has no attribute {name!r}")


def _tool_data(value: object, path: tuple[object, ...] = ()) -> Any:
    """One argument as JSON data.

    A dataclass instance travels as its class name and public fields, as from the
    sandbox. So does a record that a tool answered. A `types.SimpleNamespace` travels
    as a dict of its public attributes. `path` holds the containers around `value`:
    one that holds itself is refused with the text of `json`, as in the sandbox.
    """
    if is_dataclass(value) or isinstance(
        value, (Mapping, SimpleNamespace, list, tuple)
    ):
        if any(value is held for held in path):
            raise ValueError("Circular reference detected")
        path = (*path, value)
    name = getattr(type(value), "__vis_object__", None)
    if isinstance(name, str) and isinstance(value, dict):
        return {
            _RECORD_NAME: name,
            _RECORD_FIELDS: {
                key: _tool_data(item, path) for key, item in value.items()
            },
        }
    if is_dataclass(value) and not isinstance(value, type):
        return {
            _RECORD_NAME: type(value).__name__,
            _RECORD_FIELDS: {
                f.name: _tool_data(getattr(value, f.name), path)
                for f in fields(value)
                if not f.name.startswith("_")
            },
        }
    if isinstance(value, SimpleNamespace):
        return {
            key: _tool_data(item, path)
            for key, item in vars(value).items()
            if not key.startswith("_")
        }
    if isinstance(value, Mapping):
        return {key: _tool_data(item, path) for key, item in value.items()}
    if isinstance(value, (list, tuple)):
        return [_tool_data(item, path) for item in value]
    return value


def _is_derived_source(cls: object) -> bool:
    """Whether a result of `cls` also sends its properties and its own `str` text.

    Only dataclass models of extensions qualify. Vis SDK classes keep their wire shape.
    """
    return (
        isinstance(cls, type)
        and is_dataclass(cls)
        and not str(cls.__module__).startswith("blockether.vis")
    )


def _derived_names(cls: type) -> tuple[str, ...]:
    """The public properties that a result of `cls` sends as fields, in class order.

    `property` and `functools.cached_property` count. Declared fields keep their own value.
    """
    if not _is_derived_source(cls):
        return ()
    declared = {f.name for f in fields(cls)}
    candidates = dict.fromkeys(
        name
        for klass in reversed(cls.__mro__)
        for name in vars(klass)
        if not name.startswith("_") and name not in declared
    )
    return tuple(
        name
        for name in candidates
        if isinstance(inspect.getattr_static(cls, name), (property, cached_property))
    )


def _derived_text(value: object) -> str | None:
    """`str(value)` for a dataclass model whose class defines its own `__str__`.

    A failing `__str__` sends no text.
    """
    cls = type(value)
    if not _is_derived_source(cls) or cls.__str__ is object.__str__:
        return None
    try:
        return str(value)
    except Exception:
        return None


class Tools:
    """Active session tools, called from extension code the way the model calls them.

    `vis.tools.spel.reserve("x-login", profile="x-com")` runs the tool the model calls
    as `spel.reserve(...)`, including another extension's object methods.
    `vis.tools["spel.reserve"]("x-login")` takes the name as a string. The call runs in
    the bound session and shows its own Activity. An extension object answers as a
    frozen class of the same name with its public fields, as in py3. Other
    answers are JSON data. Arguments are JSON data, and a dataclass argument travels as
    its fields.

    An outside host refuses, and so does a call back into an extension that is waiting
    on this one.
    """

    def __init__(self, name: str = "") -> None:
        self._name = name

    def __getattr__(self, name: str) -> Tools:
        if name.startswith("_"):
            raise AttributeError(name)
        return self[name]

    def __getitem__(self, name: str) -> Tools:
        """Return a handle for this tool name or namespace. The lookup does not check that the name exists."""
        if not isinstance(name, str) or not name:
            raise TypeError(
                "vis.tools takes a tool name, such as vis.tools['spel.reserve']"
            )
        return Tools(f"{self._name}.{name}" if self._name else name)

    def __call__(self, *args: object, **kwargs: object) -> Any:
        """Call this tool with the given arguments and return its result."""
        if not self._name:
            raise TypeError(
                "vis.tools is not a tool; call one, such as vis.tools.spel.reserve(...)"
            )
        if self._name == "shell" and (
            len(args) > 1 or (args and not isinstance(args[0], str))
        ):
            raise TypeError("shell takes one string command and keyword options.")
        value = _host.call_tool(self._name, _tool_data(args), _tool_data(kwargs))
        return _shell_answer(value, is_tool=True) if self._name == "shell" else value

    def __repr__(self) -> str:
        return f"<vis tool {self._name}>" if self._name else "<vis tools>"


tools: Final = Tools()


def _bounded_text(value: object, limit: int, name: str) -> None:
    if not isinstance(value, str) or len(value) > limit:
        raise ValueError(f"{name} must be text of at most {limit} characters")


def _one_of(names: Iterable[object]) -> str:
    """The names as prose: `a, b or c`."""
    names = [str(name) for name in names]
    return " or ".join(filter(None, [", ".join(names[:-1]), names[-1]]))


def _activity_rule(*path: str) -> Any:
    """One rule of the activity schema. It owns each Activity vocabulary and bound."""
    from blockether.vis import _contracts

    return _contracts.rule("activity", *path)


def _activity_text_bytes() -> int:
    """The UTF-8 byte bound of an Activity headline, summary, outcome and aside."""
    from blockether.vis import _contracts

    return _contracts.activity_text_bytes()


def _activity_block(kind: str) -> dict[str, Any]:
    """The rule of each field of one Activity content block, from the activity schema."""
    from blockether.vis import _contracts

    return _contracts.activity_block(kind)


def _wire_value(value: object) -> Any:
    if isinstance(value, Mapping):
        return {key: _wire_value(item) for key, item in value.items()}
    if isinstance(value, (tuple, list)):
        return [_wire_value(item) for item in value]
    return value


def _freeze_config(value: object) -> Any:
    if isinstance(value, Mapping):
        if not all(isinstance(key, str) for key in value):
            raise TypeError("provider JSON keys must be strings")
        return MappingProxyType(
            {key: _freeze_config(item) for key, item in value.items()}
        )
    if isinstance(value, (tuple, list)):
        return tuple(_freeze_config(item) for item in value)
    if value is None or type(value) in (str, bool, int):
        return value
    if type(value) is float and math.isfinite(value):
        return value
    raise TypeError("provider data must contain portable JSON values")


class _ActivityBlock:
    __slots__ = ()
    __dataclass_fields__: ClassVar[dict[str, Any]]  # Each subclass is a dataclass.
    type: ClassVar[str]

    def to_wire(self) -> dict[str, Any]:
        """Return a fresh Activity content block in contract form.

        Host lifecycle fields are not included.
        """
        return {
            "type": self.type,
            **{
                field.name: _wire_value(getattr(self, field.name))
                for field in fields(self)
                if getattr(self, field.name) is not None
            },
        }


@dataclass(frozen=True, slots=True)
class ActivityText(_ActivityBlock):
    """Plain Activity text, never a model message or a question."""

    text: str
    type: ClassVar[str] = "text"

    def __post_init__(self) -> None:
        if not isinstance(self.text, str):
            raise ValueError("Activity text must be text")


@dataclass(frozen=True, slots=True)
class ActivityHeading(ActivityText):
    """Heading for a section of this invocation's current content."""

    type: ClassVar[str] = "heading"


@dataclass(frozen=True, slots=True)
class ActivityMarkdown(ActivityText):
    """Markdown content for this invocation."""

    type: ClassVar[str] = "markdown"


@dataclass(frozen=True, slots=True)
class ActivityCode(ActivityText):
    """Code with an optional language hint."""

    language: str | None = None
    type: ClassVar[str] = "code"

    def __post_init__(self) -> None:
        ActivityText.__post_init__(self)
        if self.language is not None:
            limit = _activity_block(self.type)["language"]["maxLength"]
            _bounded_text(self.language, limit, "Activity language")


@dataclass(frozen=True, slots=True)
class ActivityDiff(ActivityCode):
    """A diff, not engine-observed file-change evidence."""

    type: ClassVar[str] = "diff"


@dataclass(frozen=True, slots=True)
class ActivityTable(_ActivityBlock):
    """A rectangular table. Input lists are snapshotted as tuples.

    ``paths`` is optional and, when given, holds one workspace path per row so
    clients can open that row's file. Use an empty string for a row without one.
    """

    columns: tuple[str, ...]
    rows: tuple[tuple[str, ...], ...]
    paths: tuple[str, ...] | None = None
    type: ClassVar[str] = "table"

    def __post_init__(self) -> None:
        if not isinstance(self.columns, (tuple, list)) or not self.columns:
            raise ValueError("Activity table requires at least one column")
        if not isinstance(self.rows, (tuple, list)):
            raise ValueError("Activity table rows must be a list or tuple")
        if any(not isinstance(column, str) for column in self.columns):
            raise ValueError("Activity columns must be text")
        for row in self.rows:
            if not isinstance(row, (tuple, list)) or len(row) != len(self.columns):
                raise ValueError("Activity table row width must match its columns")
            if any(not isinstance(cell, str) for cell in row):
                raise ValueError("Activity cells must be text")
        if self.paths is not None:
            if not isinstance(self.paths, (tuple, list)):
                raise ValueError("Activity table paths must be a list or tuple")
            if any(not isinstance(path, str) for path in self.paths):
                raise ValueError("Activity paths must be text")
            if len(self.paths) != len(self.rows):
                raise ValueError("Activity table paths must match its rows")
        object.__setattr__(self, "columns", tuple(self.columns))
        object.__setattr__(self, "rows", tuple(tuple(row) for row in self.rows))
        if self.paths is not None:
            object.__setattr__(self, "paths", tuple(self.paths))


@dataclass(frozen=True, slots=True)
class ActivityFile(_ActivityBlock):
    """Reference an existing attachment, never an external media URL."""

    attachment_id: str
    label: str
    type: ClassVar[str] = "file"

    def __post_init__(self) -> None:
        rules = _activity_block(self.type)
        _bounded_text(
            self.attachment_id,
            rules["attachment_id"]["maxLength"],
            "Activity attachment id",
        )
        if not self.attachment_id.strip():
            raise ValueError("Activity attachment id must not be blank")
        _bounded_text(self.label, rules["label"]["maxLength"], "Activity label")


@dataclass(frozen=True, slots=True)
class ActivityImage(ActivityFile):
    """Display an existing image attachment."""

    type: ClassVar[str] = "image"


@dataclass(frozen=True, slots=True)
class ActivityVideo(ActivityFile):
    """Display an existing video attachment."""

    type: ClassVar[str] = "video"


@dataclass(frozen=True, slots=True)
class ActivityAudio(ActivityFile):
    """Display an existing audio attachment."""

    type: ClassVar[str] = "audio"


@dataclass(frozen=True, slots=True)
class ActivityProgress(_ActivityBlock):
    """Progress with paired value/total, or an indeterminate indicator when omitted."""

    label: str
    value: int | float | None = None
    total: int | float | None = None
    type: ClassVar[str] = "progress"

    def __post_init__(self) -> None:
        limit = _activity_block(self.type)["label"]["maxLength"]
        _bounded_text(self.label, limit, "Activity label")
        if self.value is None and self.total is None:
            return
        if (
            self.value is None
            or self.total is None
            or type(self.value) not in (int, float)
            or type(self.total) not in (int, float)
            or not math.isfinite(self.value)
            or not math.isfinite(self.total)
            or not 0 <= self.value <= self.total
            or self.total <= 0
        ):
            raise ValueError(
                "Activity progress requires finite 0 <= value <= total and total > 0"
            )


_ActivityStream: TypeAlias = Literal["stdout", "stderr"]


def _activity_line(
    value: str, limit: int, name: str, *, is_tab_allowed: bool = False
) -> None:
    _bounded_text(value, limit, name)
    if len(value.encode("utf-8")) > 4 * limit or any(
        (ord(c) < 32 and not (is_tab_allowed and c == "\t"))
        or ord(c) in (127, 8232, 8233)
        for c in value
    ):
        raise ValueError(f"{name} must be one line without control characters")


@dataclass(frozen=True, slots=True)
class ActivityTerminalLine:
    """One output line of an ActivityTerminal. Vis shows ``"stderr"`` lines as errors."""

    text: str
    stream: _ActivityStream = "stdout"

    def __post_init__(self) -> None:
        rules = _activity_block("terminal")["lines"]["items"]["properties"]
        _activity_line(
            self.text,
            rules["text"]["maxLength"],
            "Activity terminal line",
            is_tab_allowed=True,
        )
        streams = rules["stream"]["enum"]
        if self.stream not in streams:
            raise ValueError(f"Activity terminal stream must be {_one_of(streams)}")

    def to_wire(self) -> dict[str, Any]:
        """Return a fresh terminal line in contract form."""
        return {"text": self.text, "stream": self.stream}


@dataclass(frozen=True, slots=True)
class ActivityTerminal(_ActivityBlock):
    """A command and its output, shown like a terminal.

    ``command`` holds one or more stages. Start each later stage with its operator, for
    example ``("cd app", "&& npm test", "| tail -8")``. Vis highlights the operators.
    ``lines`` holds the output in order; a plain string is a stdout line. Keep the end
    of long output and count the dropped lines in ``omitted_lines``. Remove ANSI escape
    codes first. ``exit`` is the exit code of a finished command.
    """

    command: tuple[str, ...]
    lines: tuple[ActivityTerminalLine, ...] = ()
    omitted_lines: int | None = None
    exit: int | None = None
    type: ClassVar[str] = "terminal"

    def __post_init__(self) -> None:
        rules = _activity_block(self.type)
        stages, stage = rules["command"], rules["command"]["items"]
        if (
            not isinstance(self.command, (tuple, list))
            or not stages["minItems"] <= len(self.command) <= stages["maxItems"]
            or any(
                not isinstance(one, str)
                or not stage["minLength"] <= len(one) <= stage["maxLength"]
                for one in self.command
            )
        ):
            raise ValueError(
                f"Activity terminal command requires {stages['minItems']} to "
                f"{stages['maxItems']} nonempty stages"
            )
        line_limit = rules["lines"]["maxItems"]
        if not isinstance(self.lines, (tuple, list)) or len(self.lines) > line_limit:
            raise ValueError(
                f"Activity terminal lines must be at most {line_limit} lines"
            )
        lines = tuple(
            ActivityTerminalLine(line) if isinstance(line, str) else line
            for line in self.lines
        )
        if any(not isinstance(line, ActivityTerminalLine) for line in lines):
            raise TypeError(
                "Activity terminal lines must be text or ActivityTerminalLine"
            )
        object.__setattr__(self, "command", tuple(self.command))
        object.__setattr__(self, "lines", lines)
        if self.omitted_lines is not None and (
            type(self.omitted_lines) is not int or self.omitted_lines < 0
        ):
            raise ValueError("Activity terminal omitted_lines must be a count")
        if self.exit is not None and type(self.exit) is not int:
            raise ValueError("Activity terminal exit must be an integer")

    def to_wire(self) -> dict[str, Any]:
        """Return the wire dict of this terminal activity."""
        value = {
            "type": self.type,
            "command": list(self.command),
            "lines": [line.to_wire() for line in self.lines],
        }
        if self.omitted_lines is not None:
            value["omitted_lines"] = self.omitted_lines
        if self.exit is not None:
            value["exit"] = self.exit
        return value


ActivityBlock: TypeAlias = (
    ActivityText
    | ActivityHeading
    | ActivityMarkdown
    | ActivityCode
    | ActivityDiff
    | ActivityTable
    | ActivityFile
    | ActivityImage
    | ActivityVideo
    | ActivityAudio
    | ActivityProgress
    | ActivityTerminal
)


_ActivitySummaryFormat: TypeAlias = Literal["inline", "markdown"]
_ActivityVerdict: TypeAlias = Literal["passed", "failed"]
# The kind of work of one tool call. Annotate a tag in a variable with this type.
SymbolTag: TypeAlias = Literal["observation", "mutation", "verification", "external"]
# The tag of a tool that names none. The SDK import declares such tools, so this name
# needs no schema read. A test compares it with the schema.
_DEFAULT_SYMBOL_TAG: SymbolTag = "observation"


def _symbol_tags() -> tuple[str, ...]:
    """The kind of work of a tool call. The symbol schema owns the names."""
    from blockether.vis import _contracts

    return tuple(
        _contracts.definition("symbol", "callable")["properties"]["tag"]["enum"]
    )


def _symbol_tag_names(tag: object) -> str | None:
    """The tag names when `tag` is not one of them, else None."""
    if isinstance(tag, str) and tag == _DEFAULT_SYMBOL_TAG:
        return None
    tags = _symbol_tags()
    return None if tag in tags else ", ".join(tags)


@dataclass(frozen=True, slots=True)
class ActivitySection:
    """A visible headline and one-line summary.

    Only the content waits behind disclosure.

    summary_format="markdown" opts into inline Markdown with HTTP(S) links. Unmarked or
    "inline" summaries are literal text. The 512-byte, one-line limit includes Markdown
    source. Images, HTML and block layout are not shown.
    """

    headline: str
    summary: str
    content: tuple[ActivityBlock, ...] = ()
    summary_format: _ActivitySummaryFormat | None = field(default=None, kw_only=True)

    def __post_init__(self) -> None:
        byte_limit = _activity_text_bytes()
        for name in ("headline", "summary"):
            value = getattr(self, name)
            limit = _activity_rule("section", "properties", name)["maxLength"]
            _bounded_text(value, limit, f"Activity {name}")
            if len(value.encode("utf-8")) > byte_limit or any(
                ord(c) < 32 or ord(c) in (127, 8232, 8233) for c in value
            ):
                raise ValueError(
                    f"Activity {name} must be one line of at most {byte_limit} "
                    "UTF-8 bytes"
                )
        if not self.headline:
            raise ValueError("Activity headline must not be empty")
        if not isinstance(self.content, (tuple, list)) or any(
            not isinstance(block, ActivityBlock) for block in self.content
        ):
            raise TypeError("Activity content must contain typed blocks")
        object.__setattr__(self, "content", tuple(self.content))
        if (
            self.summary_format is not None
            and self.summary_format not in _activity_rule("text_format")["enum"]
        ):
            raise ValueError("Invalid Activity summary_format")

    def to_wire(self) -> dict[str, Any]:
        """Return fresh portable data, without engine-owned lifecycle fields."""
        value = {
            "headline": self.headline,
            "summary": self.summary,
            "content": [block.to_wire() for block in self.content],
        }
        if self.summary_format is not None:
            value["summary_format"] = self.summary_format
        return value


@dataclass(frozen=True, slots=True)
class ActivityPresentation(ActivitySection):
    """One atomic symbol presentation, optionally linked to a persistent handle.

    Use the same non-secret ``handle_id`` for later receipts of one operation in this
    extension and Python form. Vis shows one current outcome, and it keeps distinct
    details, errors and every invocation in history. Omit it for independent calls. A
    handle is not a label, tool argument or return value.

    Set ``verdict`` when the call finished but reports on checks: ``"failed"`` for
    failing tests or lint findings, ``"passed"`` when every check passed. Vis pins a
    failed verdict in the settled turn's digest until a later run of the same tool
    passes.

    ``outcome`` is one short result line. Vis shows it after an arrow on the closed
    row, for example the last line of command output. ``aside`` is short muted context
    at the right edge of the row, for example a directory or ``"exit 1"``.
    """

    sections: tuple[ActivitySection, ...] = ()
    handle_id: str | None = field(default=None, kw_only=True)
    verdict: _ActivityVerdict | None = field(default=None, kw_only=True)
    outcome: str | None = field(default=None, kw_only=True)
    aside: str | None = field(default=None, kw_only=True)

    def __post_init__(self) -> None:
        ActivitySection.__post_init__(self)
        if not isinstance(self.sections, (tuple, list)) or any(
            type(section) is not ActivitySection for section in self.sections
        ):
            raise TypeError(
                "Activity sections must contain non-nested ActivitySections"
            )
        object.__setattr__(self, "sections", tuple(self.sections))
        if self.handle_id is not None:
            if not isinstance(self.handle_id, str):
                raise TypeError("Activity handle_id must be a string")
            from blockether.vis import _contracts

            if not _contracts.valid_handle_id(self.handle_id):
                limits = _activity_rule("handle_id")
                raise ValueError(
                    "Activity handle_id must be one nonblank line of at most "
                    f"{limits['maxLength']} characters and "
                    f"{limits['x-vis-max-bytes']} UTF-8 bytes"
                )
        verdicts = _activity_rule("verdict")["enum"]
        if self.verdict is not None and self.verdict not in verdicts:
            raise ValueError(f"Activity verdict must be {_one_of(verdicts)}")
        rules = _activity_rule("presentation", "properties")
        byte_limit = _activity_text_bytes()
        if self.outcome is not None:
            limit = _activity_rule("presentation", "properties", "outcome")["maxLength"]
            _activity_line(self.outcome, limit, "Activity outcome")
            if len(self.outcome.encode("utf-8")) > byte_limit:
                raise ValueError(
                    f"Activity outcome must be at most {byte_limit} UTF-8 bytes"
                )
        if self.aside is not None:
            _activity_line(self.aside, rules["aside"]["maxLength"], "Activity aside")
            if not self.aside or len(self.aside.encode("utf-8")) > byte_limit:
                raise ValueError(
                    f"Activity aside must be nonempty and at most {byte_limit} "
                    "UTF-8 bytes"
                )

    def to_wire(self) -> dict[str, Any]:
        """Return the wire dict of this presentation, with its sections."""
        value = ActivitySection.to_wire(self)
        if self.sections:
            value["sections"] = [section.to_wire() for section in self.sections]
        if self.handle_id is not None:
            value["handle_id"] = self.handle_id
        if self.verdict is not None:
            value["verdict"] = self.verdict
        if self.outcome is not None:
            value["outcome"] = self.outcome
        if self.aside is not None:
            value["aside"] = self.aside
        return value


# The presenter of an activity that names none. The SDK import builds such
# activities, so this name needs no schema read. A test compares it with the schema.
_DEFAULT_ACTIVITY_PRESENTER = "generic"


@dataclass(frozen=True, slots=True)
class Activity:
    """Human-facing symbol presentation. The engine owns identity, timing and outcome.

    Declare Activity on every exported callable, including each object method. Write
    understandable English for people, not Python identifiers or object reprs. Labels
    and headlines use sentence case ("Read file", "Run tests") and keep proper names and
    acronyms. Summaries explain the target, useful counts or outcome. Use render or
    publish_activity for selected content. Return values stay independent.

    show_start=False makes a fast operation end-only: no running row or start callback.
    Use it for quick reads, patches and local lookups. Keep show_start=True for work
    people wait for, such as tests, network requests or transfers. Internal start/end
    tracking still preserves ordering, timing, errors and cancellation. Published
    content is kept but stays hidden until an end-only invocation settles.

    The final presentation must stand alone: name the target and outcome, including
    empty results or failures reported as return values. A normally returned failed
    workflow is still a failed workflow. "Completed" alone is not enough. Label partial
    lists and excerpts, and keep useful counts, errors and changes.

    render is an optional synchronous callback. It receives phase, args, kwargs,
    result and error as keyword arguments. It returns an ActivityPresentation, or
    None to keep the current presentation. It runs on success and failure, and on
    start only when show_start=True. Use publish_activity for intermediate stages
    of long-running tools. Rendering failures never change returns or errors.

    Args:
        presenter: Presentation category. Leave `"generic"` for ordinary tools.
        label: Optional nonblank, single-line label of at most 96 characters.
            Start it with a verb ("Run tests"): the live status line says
            "Vis is running tests".
        render: Synchronous callback accepting `phase`, `args`, `kwargs`, `result`
            and `error` keyword arguments. Return an `ActivityPresentation` or None.
        show_start: Whether readers see a running row before the call settles.

    Raises:
        TypeError: `show_start` is not boolean or `render` is not synchronous/callable.
        ValueError: The presenter is unknown or the label is invalid.
    """

    presenter: str = _DEFAULT_ACTIVITY_PRESENTER
    label: str | None = None
    render: Callable[..., ActivityPresentation | None] | None = None
    show_start: bool = True

    def __post_init__(self) -> None:
        if not isinstance(self.show_start, bool):
            raise TypeError("Activity show_start must be a boolean")
        if self.render is not None and (
            not callable(self.render) or inspect.iscoroutinefunction(self.render)
        ):
            raise TypeError("Activity render must be a synchronous callable")
        if self.presenter != _DEFAULT_ACTIVITY_PRESENTER:
            from blockether.vis import _contracts

            # The activity schema owns the presenter names.
            presenters = _contracts.definition("activity", "presenter")["enum"]
            if self.presenter not in presenters:
                raise ValueError("unknown Activity presenter")
        if self.label is not None:
            limit = _activity_rule("declaration", "properties", "label")["maxLength"]
            if (
                not isinstance(self.label, str)
                or not self.label.strip()
                or len(self.label) > limit
                or "\n" in self.label
                or "\r" in self.label
            ):
                raise ValueError(
                    "Activity label must be one nonblank line of at most "
                    f"{limit} characters"
                )


def _sdk_activity(label: str, render: _ActivityRenderer) -> Activity:
    """The Activity of a quick read that the SDK declares itself.

    The SDK import builds it, so it must read no schema. A test builds each one again
    through `Activity`, which checks it against the schema.
    """
    activity = object.__new__(Activity)
    for name, value in (
        ("presenter", _DEFAULT_ACTIVITY_PRESENTER),
        ("label", label),
        ("render", render),
        ("show_start", False),
    ):
        object.__setattr__(activity, name, value)
    return activity


def _activity_spec(activity: Activity | None) -> dict[str, JSONValue] | None:
    if activity is None:
        return None
    if not isinstance(activity, Activity):
        raise TypeError("activity must be a vis.Activity declaration")
    return {
        "presenter": activity.presenter,
        "show_start": activity.show_start,
        **({"label": activity.label} if activity.label is not None else {}),
    }


_activity_publisher = _ContextVar("vis_application_activity_publisher", default=None)


def _publish_activity(presentation: ActivityPresentation) -> bool:
    """Replace headline, summary, content and sections without authoring lifecycle.

    Headline and summary stay visible when collapsed. Content uses typed text,
    Markdown, table, code, diff, attachment and progress blocks. Sections group
    multiple results with one blank line between them. To clear content, publish
    the same headline/summary with empty content. None from render keeps the last
    snapshot. Returns False outside an invocation or when publication is rejected.
    """
    try:
        if not isinstance(presentation, ActivityPresentation):
            return False
        publisher = _activity_publisher.get() or _host.activity
        return bool(publisher(presentation.to_wire()))
    except Exception:
        return False


def _activity_call(
    fn: Callable[_ActivityParams, object], activity: Activity | None
) -> Callable[_ActivityParams, object]:
    _activity_spec(activity)
    if activity is None or activity.render is None:
        return fn

    renderer = activity.render

    def render(
        phase: _ActivityPhase,
        args: tuple[object, ...],
        kwargs: Mapping[str, object],
        result: object = None,
        error: BaseException | None = None,
    ) -> None:
        try:
            presentation = renderer(
                phase=phase, args=args, kwargs=kwargs, result=result, error=error
            )
            if presentation is not None:
                _publish_activity(presentation)
        except Exception:
            pass  # Presentation must not alter the operation's result or error.

    # Each branch declares `invoke`; only one of them runs.
    if inspect.iscoroutinefunction(fn):

        async def invoke(  # pyright: ignore[reportRedeclaration]
            *args: _ActivityParams.args, **kwargs: _ActivityParams.kwargs
        ) -> object:
            if activity.show_start:
                render("start", args, kwargs)
            try:
                result = await fn(*args, **kwargs)
            except BaseException as error:
                render("failure", args, kwargs, error=error)
                raise
            render("success", args, kwargs, result=result)
            return result
    else:

        def invoke(
            *args: _ActivityParams.args, **kwargs: _ActivityParams.kwargs
        ) -> object:
            if activity.show_start:
                render("start", args, kwargs)
            try:
                result = fn(*args, **kwargs)
            except BaseException as error:
                render("failure", args, kwargs, error=error)
                raise
            render("success", args, kwargs, result=result)
            return result

    from functools import wraps

    return wraps(fn)(invoke)


_registration: dict[str, Any] = {"spec": None}


@dataclass(frozen=True, slots=True, kw_only=True)
class Setting(Generic[_SettingValue]):
    """Declare a boolean, choice or text setting shared by the app and TUI.

    `scopes` allows any non-empty combination of global, project, group and session.
    Omitting it uses the contract's global-only default. A project extension exists
    only in its project, so there `global` means the whole project. The setting shows
    in its extension's own settings section. `value()` reads the current callback's
    response snapshot. Its type follows `default`: `bool` for a boolean setting, `str`
    for a choice setting and for a text setting. Outside Vis, it returns the declared default.
    A `string` setting holds one line of text. `is_secret=True` makes it write-only:
    Settings show only whether a value is saved. A secret needs the default `""` and
    only the global scope. Its value stays on this machine and out of trajectories.
    Read a secret while Vis calls its own extension, for example in a tool. Elsewhere,
    `value()` can return the default.
    `parent` names another setting of the same section. Settings shows this setting
    under that setting. Settings can nest at any depth.
    `on_change(old, new, scope)` runs once after a person changes the setting in the
    app or TUI and its effective value changes. `scope` is `global`, `project`, `group`
    or `session`. Vis keeps the saved value if the hook raises, and shows the error.
    `read(root)` and `write(root, value)` bind a project setting to storage that the
    extension owns, for example the settings file of another tool. Declare both, with
    `scopes=["project"]` and without `on_change` or `is_secret`. `root` is the project
    that holds the extension, as `vis.ctx.project.root()` gives it. `read` returns the saved
    value, or None if that storage has no saved choice; then the default applies. `read`
    cannot be async. `write` saves the value, and None removes the saved choice. Vis
    saves no copy: the app, the TUI, `value()` and each turn read this storage, and a
    value in a Vis configuration file has no effect. `value()` calls `read` itself, also
    outside Vis, so an error of `read` goes to its caller. Elsewhere, if `read` raises
    or returns a value of another type, the default applies and Vis logs a warning. If
    `write` raises, Vis shows the error, logs a warning and saves nothing.
    """

    id: str
    label: str
    default: _SettingValue
    type: str = "boolean"
    choices: Sequence[str] = ()
    scopes: Sequence[str] | None = None
    description: str | None = None
    parent: str | None = None
    on_change: Callable[[Any, Any, str], Any] | None = None
    is_secret: bool = False
    read: Callable[[str], _SettingValue | None] | None = None
    write: Callable[[str, _SettingValue | None], Any] | None = None

    def __post_init__(self) -> None:
        for name, value in (("scopes", self.scopes), ("choices", self.choices)):
            if name == "scopes" and value is None:
                continue
            if not isinstance(value, (list, tuple)):
                raise TypeError(f"Setting {name} must be a list or tuple")
            object.__setattr__(self, name, tuple(value))
        if self.on_change is not None and not callable(self.on_change):
            raise TypeError("Setting on_change must be callable")
        if (self.read is None) != (self.write is None):
            raise ValueError("Setting read and write must be declared together")
        if self.read is not None and not (callable(self.read) and callable(self.write)):
            raise TypeError("Setting read and write must be callable")
        if inspect.iscoroutinefunction(self.read):
            raise TypeError("Setting read must not be async: value() calls it")
        declaration = self._spec()
        for callback in ("on_change", "read", "write"):
            declaration.pop(callback, None)
        spec = _host.setting_declaration(declaration)
        object.__setattr__(self, "scopes", tuple(spec["scopes"]))
        if self.type == "boolean" and type(self.default) is not bool:
            raise ValueError("A boolean setting requires a boolean default")
        if self.type == "enum" and (
            not isinstance(self.default, str)
            or self.default not in self.choices
            or not all(isinstance(choice, str) for choice in self.choices)
        ):
            raise ValueError(
                "A choice setting requires a default from its string choices"
            )
        if self.type == "string" and not isinstance(self.default, str):
            raise ValueError("A text setting requires a string default")

    def _spec(self) -> dict[str, object]:
        spec = {
            "id": self.id,
            "label": self.label,
            "default": self.default,
            "type": self.type,
            "is_persist": True,
        }
        if self.scopes is not None:
            spec["scopes"] = list(self.scopes)
        if self.choices:
            spec["choices"] = list(self.choices)
        if self.description is not None:
            spec["description"] = self.description
        if self.parent is not None:
            spec["parent"] = self.parent
        if self.on_change is not None:
            spec["on_change"] = self.on_change
        if self.read is not None:
            spec["read"] = self.read
            spec["write"] = self.write
        if self.is_secret:
            spec["is_secret"] = True
        return spec

    def value(self) -> _SettingValue:
        """Read this setting in the current callback without changing any scope."""
        if self.read is None:
            return _host.setting(self.id, self.default)
        saved = self.read(_host.setting_root())
        return _host.setting(self.id, self.default if saved is None else saved)


def _prompt_audiences() -> tuple[str, ...]:
    """The sessions that can get an extension prompt. The gateway schema owns the names."""
    from blockether.vis import _contracts

    return tuple(
        _contracts.rule(
            "gateway",
            "client_extensions",
            "properties",
            "extensions",
            "items",
            "properties",
            "prompt_audience",
            "enum",
        )
    )


@dataclass(frozen=True, slots=True, kw_only=True)
class Extension:
    """Group tools and host capabilities in one immutable declaration.

    Args:
        name: Human-readable, nonblank extension name.
        description: Nonblank description of what the extension does.
        alias: Python namespace for exported symbols. Required with `symbols`.
        symbols: `Symbol` declarations for functions or object namespaces.
        version: Optional extension version string.
        kind: Optional extension kind understood by the host.
        activation: Optional host activation callback.
        prompt: Instructions as text or a host callback.
        prompt_audience: `"all"` (the default), `"leader"` or `"subagent"`. A
            subagent does not get a `"leader"` prompt. A leader does not get a
            `"subagent"` prompt.
        slash_commands: `SlashCommand` declarations.
        keybindings: `Keybinding` declarations: TUI keys after C-x.
        session_app: One `SessionApp`: an app that each session lists before
            the extension runs there.
        global_app: One `GlobalApp`: an app of no session that the global apps
            button lists before the extension opens it.
        automations: `Automation` declarations: scheduled runs that call a
            function of the extension and no model. Keys are unique.
        op_hooks: `OpHook` declarations for host lifecycle operations.
        ctx: Optional host context callback.
        providers: `Provider` declarations.
        network_filters: `NetworkFilter` declarations.
        settings: Host-owned `Setting` declarations with explicit allowed scopes.
        env: Environment variable names resolved at host registration.
        grants: `Grant` declarations: toolchain paths for this extension's
            `jailed_shell` children.

    Collection inputs are copied into tuples. Constructing an Extension is pure: it does
    not run callbacks or register anything. In an application, pass it to
    `blockether.vis.engine.Agent` or its `extensions.register` method. In an installed
    extension entrypoint, call `vis.extension.register` once instead. The
    application callback bridge rejects host-only fields before connecting.

    Raises:
        ValueError: A required name, alias, callback or environment name is invalid.
        TypeError: A field has the wrong type or a collection contains something
            other than its corresponding SDK declaration.
    """

    name: str
    description: str
    version: str | None = None
    kind: str | None = None
    alias: str | None = None
    activation: Callable[..., Any] | None = None
    symbols: Sequence[Symbol] = ()
    prompt: str | Callable[..., Any] | None = None
    prompt_audience: str = "all"
    slash_commands: Sequence[SlashCommand] = ()
    keybindings: Sequence[Keybinding] = ()
    session_app: SessionApp | None = None
    global_app: GlobalApp | None = None
    automations: Sequence[Automation] = ()
    op_hooks: Sequence[OpHook] = ()
    ctx: Callable[..., Any] | None = None
    providers: Sequence[Provider] = ()
    network_filters: Sequence[NetworkFilter] = ()
    settings: Sequence[Setting[bool] | Setting[str]] = ()
    env: Sequence[str] = ()
    grants: Sequence[Grant] = ()

    def __post_init__(self) -> None:
        if not isinstance(self.name, str) or not self.name.strip():
            raise ValueError("vis.Extension requires name=<non-empty string>")
        if not isinstance(self.description, str) or not self.description.strip():
            raise ValueError("vis.Extension requires description=<non-empty string>")
        if self.symbols and (not isinstance(self.alias, str) or not self.alias.strip()):
            raise ValueError(
                "vis.Extension requires alias=<string> when symbols are declared"
            )
        for name in ("version", "kind", "alias"):
            if getattr(self, name) is not None and not isinstance(
                getattr(self, name), str
            ):
                raise TypeError(f"vis.Extension {name} must be a string")
        for name in ("ctx", "activation"):
            if getattr(self, name) is not None and not callable(getattr(self, name)):
                raise ValueError(f"vis.Extension {name} must be a callable")
        if (
            self.prompt is not None
            and not isinstance(self.prompt, str)
            and not callable(self.prompt)
        ):
            raise TypeError("vis.Extension prompt must be text or a callable")
        # The default needs no schema read.
        if self.prompt_audience != "all" and self.prompt_audience not in (
            _prompt_audiences()
        ):
            raise ValueError(
                "vis.Extension prompt_audience must be one of: "
                + ", ".join(_prompt_audiences())
            )
        for name, cls in (
            ("symbols", Symbol),
            ("slash_commands", SlashCommand),
            ("keybindings", Keybinding),
            ("automations", Automation),
            ("op_hooks", OpHook),
            ("providers", Provider),
            ("network_filters", NetworkFilter),
            ("settings", Setting),
            ("grants", Grant),
        ):
            value = getattr(self, name)
            if not isinstance(value, (tuple, list)) or not all(
                isinstance(item, cls) for item in value
            ):
                raise TypeError(
                    f"vis.Extension {name} must contain {cls.__name__} declarations"
                )
            object.__setattr__(self, name, tuple(value))
        if self.session_app is not None and not isinstance(
            self.session_app, SessionApp
        ):
            raise TypeError("vis.Extension session_app must be a SessionApp")
        if self.global_app is not None and not isinstance(self.global_app, GlobalApp):
            raise TypeError("vis.Extension global_app must be a GlobalApp")
        if not isinstance(self.env, (tuple, list)):
            raise ValueError(
                "vis.Extension env must be a list or tuple of environment variable names"
            )
        for name in self.env:
            if (
                not isinstance(name, str)
                or not name
                or name[0].isdigit()
                or not all(c.isalnum() or c == "_" for c in name)
            ):
                raise ValueError(
                    "vis.Extension env entries must be environment variable names"
                )
        object.__setattr__(self, "env", tuple(self.env))
        keys = [automation.key for automation in self.automations]
        if repeated := sorted({key for key in keys if keys.count(key) > 1}):
            raise ValueError(
                f"vis.Extension automations repeat the key {repeated[0]!r}"
            )

    def _spec(self) -> dict[str, object]:
        children = {
            "symbols",
            "slash_commands",
            "keybindings",
            "automations",
            "op_hooks",
            "providers",
            "network_filters",
            "settings",
            "grants",
        }
        return {
            field.name: (
                [item._spec() for item in getattr(self, field.name)]
                if field.name in children
                else list(self.env)
                if field.name == "env"
                else self.session_app._spec()
                if field.name == "session_app" and self.session_app is not None
                else self.global_app._spec()
                if field.name == "global_app" and self.global_app is not None
                else getattr(self, field.name)
            )
            for field in fields(self)
        }


def _register_extension(extension: Extension) -> None:
    """Register one typed declaration and resolve its declared environment in this context.

    Construction is pure, and registration is the only host boundary. A failure before
    completion leaves the context unregistered. No constructor registers itself.
    """
    if not isinstance(extension, Extension):
        raise TypeError("vis.extension.register requires an Extension declaration")
    if _registration["spec"] is not None:
        raise ValueError(
            "vis.extension.register() may only be called once per file; "
            f"extension {_registration['spec']['name']!r} is already registered. "
            "Keep a single registration in the entrypoint. "
            "If this happened during an import, the entrypoint may be shadowing "
            "a package or module with the same name. "
            "Rename the entrypoint (e.g. demo.py -> demo_bridge.py); "
            "the public alias can stay unchanged."
        )
    spec = extension._spec()
    import os

    resolved = json.loads(_host.declare_env(json.dumps(spec["env"]))) or {}
    for name, value in resolved.items():
        os.environ[str(name)] = str(value)
    _registration["spec"] = spec


_EnvDefault = TypeVar("_EnvDefault")


def _host_env(
    name: str, default: _EnvDefault | None = None
) -> str | _EnvDefault | None:
    """Read a host environment variable. Return `default` when the variable is not set.

    In Vis, declare the name in `vis.Extension(env=[...])` so that the host supplies
    the value. Outside Vis, read the process environment.
    """
    import os as _os

    v = _os.environ.get(str(name))
    return default if v is None else v


def _annotation_target(fn: Callable[..., object]) -> Callable[..., object]:
    """Follow the signature's wrapper chain while preserving method binding."""
    target = inspect.unwrap(fn, stop=lambda f: hasattr(f, "__signature__"))
    if inspect.ismethod(fn) and inspect.isfunction(target):
        return MethodType(target, fn.__self__)
    return target


def _inert_signature(fn: Callable[..., object]) -> inspect.Signature:
    fn = _annotation_target(fn)
    # Even annotationlib.Format.STRING can execute deferred annotations in 3.14.
    # Inspect a structural clone; future/stringized annotations need no clone.
    target = fn.__func__ if inspect.ismethod(fn) else fn
    if (
        inspect.isfunction(target)
        and getattr(target, "__annotate__", None) is not None
        and not target.__code__.co_flags & __future__.annotations.compiler_flag
    ):
        clone = FunctionType(
            target.__code__,
            target.__globals__,
            target.__name__,
            target.__defaults__,
            target.__closure__,
        )
        clone.__kwdefaults__ = target.__kwdefaults__
        clone.__annotations__ = {}
        actual = MethodType(clone, fn.__self__) if inspect.ismethod(fn) else clone
        signature = inspect.signature(actual, eval_str=False)
        unknown = "deferred annotation; use from __future__ import annotations"
        return signature.replace(
            parameters=[
                p.replace(annotation=unknown) for p in signature.parameters.values()
            ],
            return_annotation=unknown,
        )
    return inspect.signature(fn, eval_str=False)


def _annotation_name(node: ast.expr, namespace: Mapping[str, object]) -> object:
    """Resolve names statically. Never import modules or run annotation expressions."""
    if isinstance(node, ast.Name):
        return namespace.get(
            node.id, vars(builtins).get(node.id, inspect.Signature.empty)
        )
    if isinstance(node, ast.Attribute):
        parent = _annotation_name(node.value, namespace)
        if isinstance(parent, ModuleType) or inspect.isclass(parent):
            return vars(parent).get(node.attr, inspect.Signature.empty)
    return inspect.Signature.empty


def _contract_type(
    annotation: object, namespace: Mapping[str, object], seen: tuple[object, ...] = ()
) -> _ContractType:
    if annotation is inspect.Signature.empty or annotation is Any:
        return {"kind": "any", "name": "Any"}
    if annotation is None or annotation is type(None):
        return {"kind": "null", "name": "None"}
    if isinstance(annotation, str):
        if annotation in seen:
            return {"kind": "reference", "name": annotation}
        seen = (*seen, annotation)
        try:
            node = ast.parse(annotation, mode="eval").body
        except (SyntaxError, ValueError):
            return {"kind": "unresolved", "name": annotation}
        return _contract_ast(node, namespace, seen)
    origin = get_origin(annotation)
    args = get_args(annotation)
    if origin is Annotated:
        result = _contract_type(args[0], namespace, seen)
        descriptions = [value for value in args[1:] if type(value) is str]
        if descriptions:
            result["description"] = "\n".join(descriptions)
        return result
    if origin in (Union, UnionType):
        return {
            "kind": "union",
            "name": "union",
            "arguments": [_contract_type(a, namespace, seen) for a in args],
        }
    if origin is Literal:
        return {
            "kind": "literal",
            "name": "Literal",
            "values": [a for a in args if type(a) in (str, int, bool, type(None))],
        }
    if origin is tuple and len(args) == 2 and args[1] is Ellipsis:
        return {
            "kind": "generic",
            "name": "tuple",
            "variadic": True,
            "arguments": [_contract_type(args[0], namespace, seen)],
        }
    if origin is not None:
        return {
            "kind": "generic",
            "name": getattr(origin, "__name__", "generic"),
            "arguments": [_contract_type(a, namespace, seen) for a in args],
        }
    if inspect.isclass(annotation):
        name = annotation.__name__
        if annotation in seen:
            return {"kind": "reference", "name": name}
        if is_dataclass(annotation):
            module = sys.modules.get(annotation.__module__)
            scope = vars(module) if module else namespace
            doc = inspect.getdoc(annotation) or ""
            record_fields: list[_ContractField] = []
            result: _ContractType = {
                "kind": "record",
                "name": name,
                "fields": record_fields,
            }
            if "__vis_sequence_field__" in vars(annotation):
                result["sequence_field"] = vars(annotation)["__vis_sequence_field__"]
            if doc and not doc.startswith(name + "("):
                result["description"] = doc
            for item in fields(annotation):
                if not item.name.startswith("_"):
                    has_default = (
                        item.default is not MISSING
                        or item.default_factory is not MISSING
                    )
                    record_fields.append(
                        {
                            "name": item.name,
                            "type": _contract_type(
                                item.type, scope, (*seen, annotation)
                            ),
                            "required": not has_default,
                            "has_default": has_default,
                            "default_is_none": item.default is None,
                        }
                    )
            return result
        return {
            "kind": "scalar"
            if annotation in (str, int, float, bool, bytes)
            else "opaque",
            "name": name,
        }
    return {"kind": "unresolved", "name": type(annotation).__name__}


def _contract_ast(
    node: ast.expr, namespace: Mapping[str, object], seen: tuple[object, ...]
) -> _ContractType:
    if isinstance(node, ast.Constant):
        if node.value is None:
            return _contract_type(None, namespace, seen)
        if isinstance(node.value, str):
            return _contract_type(node.value, namespace, seen)
    if isinstance(node, ast.BinOp) and isinstance(node.op, ast.BitOr):
        return {
            "kind": "union",
            "name": "union",
            "arguments": [
                _contract_ast(n, namespace, seen) for n in (node.left, node.right)
            ],
        }
    if isinstance(node, ast.Subscript):
        base = _annotation_name(node.value, namespace)
        nodes = node.slice.elts if isinstance(node.slice, ast.Tuple) else [node.slice]
        if base is Annotated and nodes:
            result = _contract_ast(nodes[0], namespace, seen)
            descriptions = [
                n.value
                for n in nodes[1:]
                if isinstance(n, ast.Constant) and type(n.value) is str
            ]
            if descriptions:
                result["description"] = "\n".join(descriptions)
            return result
        if base is Literal:
            return {
                "kind": "literal",
                "name": "Literal",
                "values": [
                    cast("str | int | bool | None", n.value)
                    for n in nodes
                    if isinstance(n, ast.Constant)
                    and type(n.value) in (str, int, bool, type(None))
                ],
            }
        if base in (Union, Optional):
            arguments = [_contract_ast(n, namespace, seen) for n in nodes]
            if base is Optional:
                arguments.append(_contract_type(None, namespace, seen))
            return {"kind": "union", "name": "union", "arguments": arguments}
        if base is not inspect.Signature.empty and (
            get_origin(base) is not None
            or base in (list, tuple, dict, set, frozenset, Sequence, Mapping, PathLike)
        ):
            actual = get_origin(base) or base
            if (
                actual is tuple
                and len(nodes) == 2
                and isinstance(nodes[1], ast.Constant)
                and nodes[1].value is Ellipsis
            ):
                return {
                    "kind": "generic",
                    "name": "tuple",
                    "variadic": True,
                    "arguments": [_contract_ast(nodes[0], namespace, seen)],
                }
            return {
                "kind": "generic",
                "name": cast(type, actual).__name__,
                "arguments": [_contract_ast(n, namespace, seen) for n in nodes],
            }
    resolved = _annotation_name(node, namespace)
    if resolved is not inspect.Signature.empty:
        return _contract_type(resolved, namespace, seen)
    return {"kind": "unresolved", "name": ast.unparse(node)}


def _default_source(value: object) -> str | None:
    """Render exact builtin literals within an inspection budget, without user code."""
    remaining, chunks, active = 4096, [], set()

    def emit(text: str) -> None:
        nonlocal remaining
        remaining -= len(text)
        if remaining < 0:
            raise ValueError("default exceeds the inspection budget")
        chunks.append(text)

    def render(item: object, depth: int) -> None:
        if item is None or item is Ellipsis or type(item) is bool:
            emit("..." if item is Ellipsis else repr(item))
        elif type(item) is int:
            if item.bit_length() > remaining * 4:
                raise ValueError("integer exceeds the inspection budget")
            emit(repr(item))
        elif type(item) is float or type(item) is complex:
            if not math.isfinite(item.real) or not math.isfinite(item.imag):
                raise ValueError("nonfinite default has no literal representation")
            emit(repr(item))
        elif type(item) is str or type(item) is bytes:
            if len(item) > remaining:
                raise ValueError("string exceeds the inspection budget")
            emit(repr(item))
        elif (
            type(item) is tuple
            or type(item) is list
            or type(item) is dict
            or type(item) is set
        ):
            if depth >= 8:
                raise ValueError("default nesting exceeds the inspection budget")
            if id(item) in active or len(item) > remaining:
                raise ValueError("cyclic or oversized default")
            if type(item) is set and not item:
                emit("set()")
                return
            active.add(id(item))
            try:
                emit("(" if type(item) is tuple else "[" if type(item) is list else "{")
                for index, child in enumerate(
                    item.items() if type(item) is dict else item
                ):
                    if index:
                        emit(", ")
                    if type(item) is dict:
                        key, value = cast("tuple[object, object]", child)
                        render(key, depth + 1)
                        emit(": ")
                        render(value, depth + 1)
                    else:
                        render(child, depth + 1)
                if type(item) is tuple and len(item) == 1:
                    emit(",")
                emit(")" if type(item) is tuple else "]" if type(item) is list else "}")
            finally:
                active.remove(id(item))
        else:
            raise ValueError("opaque default")

    try:
        render(value, 0)
    except (ValueError, RuntimeError):
        return None
    return "".join(chunks)


def _callable_contract(
    fn: Callable[..., object], name: str, tag: str, doc: str
) -> _CallableContract:
    # No evaluation or imports are needed to derive the portable description.
    signature = _inert_signature(fn)
    target = _annotation_target(fn)
    namespace = getattr(target, "__globals__", {})
    parameters, safe = [], []
    for item in signature.parameters.values():
        has_default = item.default is not inspect.Parameter.empty
        default_source = _default_source(item.default) if has_default else None
        annotated = item.annotation is not inspect.Parameter.empty
        spec = _contract_type(item.annotation, namespace)
        parameters.append(
            {
                "name": item.name,
                "kind": item.kind.name.lower(),
                "required": not has_default
                and item.kind not in (item.VAR_POSITIONAL, item.VAR_KEYWORD),
                "has_default": has_default,
                "default_is_none": item.default is None,
                "default_source": default_source,
                "type": spec,
            }
        )
        safe.append(
            item.replace(
                annotation=_SignatureSource(_contract_type_source(spec))
                if annotated
                else inspect.Parameter.empty,
                default=_SignatureSource(
                    default_source if default_source is not None else "..."
                )
                if has_default
                else inspect.Parameter.empty,
            )
        )
    returns = _contract_type(signature.return_annotation, namespace)
    # The signature text reads as `inspect.signature` prints it — parameters,
    # annotations and return — with inert literal defaults, so a sandbox can stamp it
    # onto the tool it binds and `inspect`/`typing` there answer the same facts.
    portable = signature.replace(
        parameters=safe,
        return_annotation=_SignatureSource(_contract_type_source(returns))
        if signature.return_annotation is not inspect.Signature.empty
        else inspect.Signature.empty,
    )
    return {
        "version": 1,
        "name": name,
        "tag": tag,
        "description": doc,
        "signature": str(portable),
        "parameters": parameters,
        "returns": returns,
    }


#: The keys of a record that crossed the host boundary as JSON data: its class name
#: and its public fields (Blockether/vis#427).
_RECORD_NAME = "__vis_object__"
_RECORD_FIELDS = "__vis_attrs__"


class _ArgumentMismatch(TypeError):
    """A host call argument that does not fit the record its parameter declares."""


class _Unfit:
    """Why a value does not take an argument shape, and where in the argument."""

    __slots__ = ("path", "reason")

    def __init__(self, reason: str, path: str = "") -> None:
        self.reason = reason
        self.path = path

    def at(self, step: str) -> _Unfit:
        """This misfit one step deeper: `step` is like `[2]` or `.name`."""
        return _Unfit(self.reason, step + self.path)


def _sent_record(value: object) -> tuple[str, Mapping[object, object]] | None:
    """`(class name, fields)` of a record sent across the host boundary, else None."""
    if isinstance(value, Mapping) and value.keys() == {_RECORD_NAME, _RECORD_FIELDS}:
        name, attrs = value[_RECORD_NAME], value[_RECORD_FIELDS]
        if isinstance(name, str) and isinstance(attrs, Mapping):
            return name, attrs
    return None


def _plain_data(value: object) -> object:
    """`value` with each sent record read as a dict of its fields, at any depth.

    Data without a sent record stays the same object.
    """
    sent = _sent_record(value)
    if sent is not None:
        return {key: _plain_data(item) for key, item in sent[1].items()}
    if isinstance(value, Mapping):
        items = {key: _plain_data(item) for key, item in value.items()}
        return value if all(items[key] is value[key] for key in items) else items
    if isinstance(value, list):
        items = [_plain_data(item) for item in value]
        return (
            value if all(a is b for a, b in zip(items, value, strict=True)) else items
        )
    return value


def _type_label(cls: object) -> str:
    """`module.Name` of `cls` for a message. Builtins keep their bare name."""
    if cls is type(None):
        return "None"
    name = getattr(cls, "__qualname__", None) or getattr(cls, "__name__", None)
    module = getattr(cls, "__module__", None)
    if name is None:
        return repr(cls)
    return name if module in (None, "builtins") else f"{module}.{name}"


def _value_label(value: object) -> str:
    """The type of an argument for a message. Never the value itself."""
    sent = _sent_record(value)
    if sent is not None:
        return f"record {sent[0]}"
    return _type_label(type(value))


def _shape_label(shape: _ArgumentShape) -> str:
    """An argument shape as annotation text for a message."""
    if shape[0] == "any":
        return "Any"
    if shape[0] == "plain" or shape[0] == "record":
        return _type_label(shape[1])
    if shape[0] == "literal":
        return "Literal[" + ", ".join(repr(value) for value in shape[1]) + "]"
    if shape[0] == "union":
        return " | ".join(_shape_label(member) for member in shape[1])
    if shape[0] == "sequence":
        return f"{shape[1].__name__}[{_shape_label(shape[2])}]"
    if shape[0] == "fixed":
        return "tuple[" + ", ".join(_shape_label(item) for item in shape[1]) + "]"
    return f"dict[str, {_shape_label(shape[1])}]"


def _misfit(shape: _ArgumentShape, value: object) -> _Unfit:
    """The plain `_Unfit` of `value` for `shape`: what it expects and what came."""
    return _Unfit(f"expected {_shape_label(shape)}, got {_value_label(value)}")


def _call_arguments(
    fn: Callable[..., object], args: Sequence[object], kwargs: Mapping[str, object]
) -> tuple[list[object], dict[str, object]]:
    """Rebuild the records a host call carried as JSON data, keeping its call shape.

    An argument crosses the host boundary as JSON, so a record arrives as its class
    name and its public fields, or as a dict of its fields. A parameter annotated
    with a dataclass gets that dataclass back, built through its constructor. This
    also works inside a union, list, tuple, set or dict annotation and in the
    fields of a nested record (Blockether/vis#289). In a union, the class name of
    a sent record selects the record member of that name. A dict that fits two
    record members is ambiguous. One bare string for a sequence of strings
    becomes one item, not one item for each character (Blockether/vis#324).
    Annotations resolve statically, as for tool contracts.

    An argument that does not fit a parameter that expects a record raises
    `_ArgumentMismatch` before the call, with its path, the expected type and
    the type that came, never its value (Blockether/vis#427). A value that does
    not fit any other annotation stays as it arrived, with sent records read as
    plain dicts. So does every argument of a call that the signature cannot bind:
    the call itself reports that mistake.
    """
    try:
        # A wrapper around a bound method must not unwrap past the binding.
        target = inspect.unwrap(
            fn, stop=lambda f: hasattr(f, "__signature__") or inspect.ismethod(f)
        )
        signature = _inert_signature(target)
        signature.bind(*args, **kwargs)
    except (TypeError, ValueError):
        return (
            [_plain_data(value) for value in args],
            {key: _plain_data(value) for key, value in kwargs.items()},
        )
    namespace = getattr(_annotation_target(target), "__globals__", {})
    parameters = list(signature.parameters.values())
    positional = [
        p for p in parameters if p.kind in (p.POSITIONAL_ONLY, p.POSITIONAL_OR_KEYWORD)
    ]
    named = {
        p.name: p
        for p in parameters
        if p.kind in (p.POSITIONAL_OR_KEYWORD, p.KEYWORD_ONLY)
    }
    extra = next((p for p in parameters if p.kind is p.VAR_POSITIONAL), None)
    keywords = next((p for p in parameters if p.kind is p.VAR_KEYWORD), None)
    shapes = {}

    def rebuilt(parameter: inspect.Parameter | None, value: object) -> object:
        if parameter is None:
            return _plain_data(value)
        if parameter.name not in shapes:
            shapes[parameter.name] = _argument_shape(parameter.annotation, namespace)
        result = _rebuilt_value(shapes[parameter.name], value)
        if isinstance(result, _Unfit):
            raise _ArgumentMismatch(
                f"argument `{parameter.name}{result.path}`: {result.reason}"
            )
        return result

    return (
        [
            rebuilt(positional[i] if i < len(positional) else extra, value)
            for i, value in enumerate(args)
        ],
        {
            key: rebuilt(named.get(key, keywords), value)
            for key, value in kwargs.items()
        },
    )


def _argument_shape(
    annotation: object, namespace: Mapping[str, object], seen: tuple[object, ...] = ()
) -> _ArgumentShape:
    """Where `annotation` expects records, as a tuple tree `_fitted_argument` reads.

    Kinds: ("any",), ("plain", cls), ("literal", values), ("record", cls,
    namespace), ("union", members), ("sequence", container, item), ("fixed",
    items) and ("mapping", value). Names resolve as for tool contracts, without
    importing modules or running annotation expressions.
    """
    if annotation is inspect.Signature.empty or annotation is Any:
        return ("any",)
    if annotation is None or annotation is type(None):
        return ("plain", type(None))
    if isinstance(annotation, str):
        if annotation in seen:
            return ("any",)
        try:
            node = ast.parse(annotation, mode="eval").body
        except (SyntaxError, ValueError):
            return ("any",)
        return _argument_node_shape(node, namespace, (*seen, annotation))
    origin, args = get_origin(annotation), get_args(annotation)
    if origin is Annotated:
        return _argument_shape(args[0], namespace, seen)
    if origin in (Union, UnionType):
        return ("union", tuple(_argument_shape(a, namespace, seen) for a in args))
    if origin is Literal:
        return ("literal", args)
    if origin is not None:
        variadic = origin is tuple and len(args) == 2 and args[1] is Ellipsis
        items = args[:1] if variadic else args
        return _container_shape(
            origin,
            [_argument_shape(a, namespace, seen) for a in items],
            variadic,
            namespace,
        )
    if inspect.isclass(annotation):
        if is_dataclass(annotation):
            return ("record", annotation, namespace)
        return ("plain", annotation)
    return ("any",)


def _argument_node_shape(
    node: ast.expr, namespace: Mapping[str, object], seen: tuple[object, ...]
) -> _ArgumentShape:
    """`_argument_shape` of one parsed annotation expression."""
    if isinstance(node, ast.Constant):
        if node.value is None or isinstance(node.value, str):
            return _argument_shape(node.value, namespace, seen)
        return ("any",)
    if isinstance(node, ast.BinOp) and isinstance(node.op, ast.BitOr):
        return (
            "union",
            tuple(
                _argument_node_shape(n, namespace, seen)
                for n in (node.left, node.right)
            ),
        )
    if isinstance(node, ast.Subscript):
        base = _annotation_name(node.value, namespace)
        nodes = node.slice.elts if isinstance(node.slice, ast.Tuple) else [node.slice]
        if base is Annotated and nodes:
            return _argument_node_shape(nodes[0], namespace, seen)
        if base is Literal:
            return (
                "literal",
                tuple(n.value for n in nodes if isinstance(n, ast.Constant)),
            )
        if base is Union or base is Optional:
            members = [_argument_node_shape(n, namespace, seen) for n in nodes]
            if base is Optional:
                members.append(("plain", type(None)))
            return ("union", tuple(members))
        if base is inspect.Signature.empty:
            return ("any",)
        variadic = (
            len(nodes) == 2
            and isinstance(nodes[1], ast.Constant)
            and nodes[1].value is Ellipsis
        )
        items = nodes[:1] if variadic else nodes
        return _container_shape(
            base,
            [_argument_node_shape(n, namespace, seen) for n in items],
            variadic,
            namespace,
        )
    return _argument_shape(_annotation_name(node, namespace), namespace, seen)


def _container_shape(
    base: object,
    items: Sequence[_ArgumentShape],
    variadic: bool,
    namespace: Mapping[str, object],
) -> _ArgumentShape:
    """A generic annotation's shape from its item shapes, a variadic `...` dropped."""
    actual = get_origin(base) or base
    if actual is tuple and not variadic:
        return ("fixed", tuple(items))
    if actual in (list, tuple, set, frozenset, Sequence):
        item: _ArgumentShape = items[0] if items else ("any",)
        container = list if actual is Sequence else actual
        return ("sequence", cast("_SequenceContainer", container), item)
    if actual in (dict, Mapping, _MutableMapping):
        return ("mapping", items[1] if len(items) == 2 else ("any",))
    if inspect.isclass(actual):
        if is_dataclass(actual):
            return ("record", actual, namespace)
        return ("plain", actual)
    return ("any",)


def _holds_record(shape: _ArgumentShape) -> bool:
    """Whether `shape` expects a record anywhere, so a value can need rebuilding."""
    if shape[0] == "record":
        return True
    if shape[0] == "union" or shape[0] == "fixed":
        return any(_holds_record(member) for member in shape[1])
    if shape[0] == "sequence":
        return _holds_record(shape[2])
    if shape[0] == "mapping":
        return _holds_record(shape[1])
    return False


def _rebuilt_value(shape: _ArgumentShape, value: object) -> object:
    """Return `value` with the records that `shape` expects rebuilt, or an `_Unfit`.

    Sent records become plain dicts where `shape` expects no record. One bare string
    for a sequence of strings becomes that sequence with one item. Only a shape that
    expects a record refuses a value. Any other value that does not fit stays as is,
    and the callable judges it.
    """
    if not (_holds_record(shape) or isinstance(value, str)):
        return _plain_data(value)
    result = _fitted_argument(shape, value)
    if isinstance(result, _Unfit) and not _holds_record(shape):
        return value
    return result


def _fitted_argument(shape: _ArgumentShape, value: object) -> object:
    """`value` in `shape`, or an `_Unfit` that says why not and where."""
    if shape[0] == "any":
        return _plain_data(value)
    if shape[0] == "plain":
        value = _plain_data(value)
        try:
            fits = isinstance(value, shape[1])
        except TypeError:  # Protocols and TypedDicts refuse isinstance checks.
            return value
        return value if fits else _misfit(shape, value)
    if shape[0] == "literal":
        if any(type(v) is type(value) and v == value for v in shape[1]):
            return value
        return _misfit(shape, value)
    if shape[0] == "record":
        return _rebuilt_record(shape[1], value, shape[2])
    if shape[0] == "union":
        return _fitted_member(shape, value)
    if shape[0] == "mapping":
        sent = _sent_record(value)
        if sent is not None:
            value = sent[1]
        if not isinstance(value, Mapping):
            return _misfit(shape, value)
        if not _holds_record(shape):
            return _plain_data(value)
        result = {}
        for key, item in value.items():
            fitted = _rebuilt_value(shape[1], item)
            if isinstance(fitted, _Unfit):
                # A key is caller data: the path names the entry, not the key.
                return fitted.at("[*]")
            result[key] = fitted
        return result
    if shape[0] == "sequence" and isinstance(value, str):
        # A string is a sequence of its characters; the caller named one item. An
        # item of any type also takes the whole string, so it stays as it is.
        if shape[2] in (("any",), ("plain", object)):
            return _misfit(shape, value)
        item = _fitted_argument(shape[2], value)
        return item if isinstance(item, _Unfit) else shape[1]((item,))
    if not isinstance(value, (list, tuple)):
        return _misfit(shape, value)
    if shape[0] == "fixed" and len(value) != len(shape[1]):
        return _Unfit(f"expected {_shape_label(shape)}, got {len(value)} items")
    if not _holds_record(shape):
        return _plain_data(value)
    item_shapes = shape[1] if shape[0] == "fixed" else [shape[2]] * len(value)
    items = []
    for index, (item_shape, item) in enumerate(zip(item_shapes, value, strict=True)):
        fitted = _rebuilt_value(item_shape, item)
        if isinstance(fitted, _Unfit):
            return fitted.at(f"[{index}]")
        items.append(fitted)
    if shape[0] == "fixed":
        return tuple(items)
    try:
        return shape[1](items)
    except TypeError:  # A set cannot hold unhashable records.
        return items


def _fitted_member(
    shape: tuple[Literal["union"], tuple[_ArgumentShape, ...]], value: object
) -> object:
    """The member of union `shape` that takes `value`, or an `_Unfit`.

    The class name of a sent record selects the record member of that name. Else
    the record members whose fields the value carries are its candidates. Two
    candidates are ambiguous, because the value cannot say which record it is
    (Blockether/vis#427). Otherwise the first fitting member in declared order
    wins, and a string prefers a member that takes it as it is.
    """
    members = _union_members(shape)
    records = [member for member in members if member[0] == "record"]
    sent = _sent_record(value)
    if sent is not None:
        named = [member for member in records if member[1].__name__ == sent[0]]
        if len(named) == 1:
            return _fitted_argument(named[0], value)
    data = sent[1] if sent is not None else value
    candidates = [
        member
        for member in records
        if isinstance(data, Mapping) and _record_misfit(member[1], data) is None
    ]
    if len(candidates) > 1:
        names = " and ".join(_shape_label(member) for member in candidates)
        return _Unfit(
            f"{_value_label(value)} fits {names}; pass a record of one of them"
        )
    if isinstance(value, str):
        # A member that takes the string as it is wins over one that wraps it.
        members = sorted(members, key=lambda member: member[0] == "sequence")
    deeper = None
    for member in members:
        result = _fitted_argument(member, value)
        if not isinstance(result, _Unfit):
            return result
        if candidates and member is candidates[0]:
            deeper = result
    return deeper or _misfit(shape, value)


def _union_members(
    shape: tuple[Literal["union"], tuple[_ArgumentShape, ...]],
) -> list[_ArgumentShape]:
    """The members of union `shape` in declared order, nested unions flattened.

    `A | B | None` parses as `(A | B) | None`, which still declares three members.
    """
    return [
        item
        for member in shape[1]
        for item in (_union_members(member) if member[0] == "union" else [member])
    ]


def _record_misfit(cls: type, value: Mapping[object, object]) -> str | None:
    """Why the keys of mapping `value` do not fit record `cls`, or None.

    The mapping may leave out fields with defaults and may carry `init=False`
    fields and public properties, which the record computes itself.
    """
    declared = {f.name: f for f in fields(cls)}
    known = declared.keys() | set(_derived_names(cls))
    missing = [
        f.name
        for f in declared.values()
        if f.init
        and f.name not in value
        and f.default is MISSING
        and f.default_factory is MISSING
    ]
    unknown = sorted(
        str(key) for key in value if not (isinstance(key, str) and key in known)
    )
    reasons = []
    if missing:
        reasons.append("missing fields " + ", ".join(missing))
    if unknown:
        reasons.append("unknown fields " + ", ".join(unknown))
    return "; ".join(reasons) or None


def _rebuilt_record(
    cls: type, value: object, namespace: Mapping[str, object]
) -> object:
    """A `cls` record from its sent fields, or an `_Unfit` that says why not.

    The fields come as a mapping, or as a sent record of any class name: a record
    parameter takes every record whose fields fit it. Nested records rebuild from
    the annotations of their fields. Constructor errors propagate: they are the
    record's own validation.
    """
    if isinstance(value, cls):
        return value
    sent = _sent_record(value)
    data = sent[1] if sent is not None else value
    if not isinstance(data, Mapping):
        return _misfit(("record", cls, namespace), value)
    misfit = _record_misfit(cls, data)
    if misfit is not None:
        return _Unfit(
            f"expected {_type_label(cls)}, got {_value_label(value)} with {misfit}"
        )
    module = sys.modules.get(cls.__module__)
    scope = getattr(module, "__dict__", None) or {}
    # An extension file's module may be missing or replaced: use the tool's globals.
    if scope.get(cls.__name__) is not cls:
        scope = namespace
    built = {}
    for f in fields(cls):
        if f.init and f.name in data:
            item = _rebuilt_value(_argument_shape(f.type, scope), data[f.name])
            if isinstance(item, _Unfit):
                return item.at(f".{f.name}")
            built[f.name] = item
    return cls(**built)


class _SignatureSource(str):
    """Inert source that `inspect.Signature` prints as written, not quoted."""

    __slots__ = ()

    def __repr__(self) -> str:
        return str.__str__(self)


def _contract_type_source(spec: _ContractType) -> str:
    """The annotation `spec` reads as in a signature: source text that a sandbox can
    read statically. Builtins, typing forms and generic origins keep their names. Every
    other name is quoted as a forward reference that is never evaluated."""
    arguments = spec.get("arguments", [])
    if spec["kind"] == "literal":
        return (
            "Literal["
            + ", ".join(repr(value) for value in spec.get("values", ()))
            + "]"
        )
    if spec["kind"] == "union":
        return " | ".join(_contract_type_source(a) for a in arguments)
    if arguments:
        return (
            spec["name"]
            + "["
            + ", ".join(_contract_type_source(a) for a in arguments)
            + (", ..." if spec.get("variadic") else "")
            + "]"
        )
    if spec["kind"] in ("any", "null", "scalar"):
        return spec["name"]
    return repr(spec["name"])


def _contract_type_text(
    spec: _ContractType, record_name: Callable[[_ContractType], str] | None = None
) -> str:
    arguments = spec.get("arguments", [])
    if spec["kind"] in ("unresolved", "opaque"):
        return f"{spec['name']} ({spec['kind']})"
    if spec["kind"] == "literal":
        return (
            "Literal["
            + ", ".join(repr(value) for value in spec.get("values", ()))
            + "]"
        )
    if spec["kind"] == "union":
        return " | ".join(_contract_type_text(a, record_name) for a in arguments)
    if arguments:
        return (
            spec["name"]
            + "["
            + ", ".join(_contract_type_text(a, record_name) for a in arguments)
            + (", ..." if spec.get("variadic") else "")
            + "]"
        )
    if spec["kind"] == "record" and record_name:
        return record_name(spec)
    return spec["name"]


def _contract_models_match(left: object, right: object) -> bool:
    """Compare portable model shapes across recursive expansion and use-site notes."""
    if isinstance(left, dict) and isinstance(right, dict):
        kinds = {left.get("kind"), right.get("kind")}
        if kinds <= {"record", "reference"}:
            return left["name"] == right["name"] and (
                "reference" in kinds
                or (
                    left.get("sequence_field") == right.get("sequence_field")
                    and _contract_models_match(left["fields"], right["fields"])
                )
            )
        return left.keys() == right.keys() and all(
            _contract_models_match(value, right[key]) for key, value in left.items()
        )
    if isinstance(left, list) and isinstance(right, list):
        return len(left) == len(right) and all(
            _contract_models_match(a, b) for a, b in zip(left, right, strict=True)
        )
    return left == right


def _contract_model_docs(contract: _CallableContract) -> list[str]:
    """Render shared models breadth-first within a fixed generated-schema budget."""
    models = []

    def record_name(spec: _ContractType) -> str:
        for name, model in models:
            if _contract_models_match(spec, model):
                return name
        name = spec["name"]
        count = sum(model["name"] == name for _, model in models)
        label = f"{name} [{count + 1}]" if count else name
        models.append((label, spec))
        return label

    for item in contract["parameters"]:
        _contract_type_text(item["type"], record_name)
    _contract_type_text(contract["returns"], record_name)
    if not models:
        return []

    def model_lines() -> Iterator[str]:
        # Resolving a field queues its models, rather than expanding them in place.
        for index, (name, model) in enumerate(models):
            if index:
                yield ""
            yield name + ":"
            if model.get("description"):
                yield model["description"]
            if model.get("sequence_field"):
                yield (
                    f"Sequence over {model['sequence_field']}: iteration, len(), truth testing, "
                    "integer indexing and slicing; string keys read fields."
                )
            for item in model.get("fields", ()):
                typ = item["type"]
                note = typ.get("description", "")
                yield f"- {item['name']}: {_contract_type_text(typ, record_name)}" + (
                    f" — {note}" if note else ""
                )

    budget = 2048
    lines = ["Model schemas:"]
    size = len(lines[0])
    notice = f"Schema abbreviated ({budget}-character budget). Full metadata: "
    target = f"{contract['name']}.contract"
    suffix = (
        " (dictionary, not a doc topic). Traverse/filter ['parameters'] or ['returns'] "
        "in Python; print only matching leaf fields, never whole branches."
    )
    if size + len(notice) + len(target) + len(suffix) + 1 > budget:
        target = "the callable's .contract"
    notice += target + suffix
    for line in model_lines():
        if size + len(line) + 1 > budget:
            while size + len(notice) + 1 > budget:
                size -= len(lines.pop()) + 1
            lines.append(notice)
            break
        lines.append(line)
        size += len(line) + 1
    return ["", *lines]


def _contract_doc(contract: _CallableContract) -> str:
    lines = [contract["description"], "", "Effect: " + contract["tag"]]
    if contract["parameters"]:
        lines.extend(["", "Parameters:"])
    for item in contract["parameters"]:
        typ = item["type"]
        note = typ.get("description", "")
        lines.append(
            f"- {item['name']}: {_contract_type_text(typ)}"
            + (f" — {note}" if note else "")
            + f" ({item['kind']}; "
            + (
                "required"
                if item["required"]
                else "default " + item["default_source"]
                if item["default_source"] is not None
                else "default omitted"
                if item["has_default"]
                else "variadic"
            )
            + ")"
        )
    result = contract["returns"]
    lines.extend(["", "Returns: " + _contract_type_text(result)])
    if description := result.get("description"):
        lines.append(description)
    returned_types = [result]
    for typ in returned_types:
        returned_types.extend(typ.get("arguments", []))
    if any(
        typ["kind"] == "generic" and typ["name"] == "tuple" for typ in returned_types
    ):
        lines.append(
            "Sandbox sequences are list-like, not Python tuples; use len(), indexing or iteration."
        )
    lines.extend(_contract_model_docs(contract))
    return "\n".join(lines)


def _symbol_spec(
    fn: Callable[..., object],
    name: str | None,
    tag: str,
    is_hidden: bool,
    activity: Activity | None = None,
    *,
    qualified_name: str | None = None,
) -> _SymbolSpec:
    if not callable(fn):
        raise ValueError("vis.Symbol(fn, ...) requires a callable")
    public_name = name or fn.__name__
    if (
        not isinstance(public_name, str)
        or not public_name.isidentifier()
        or public_name.startswith("_")
    ):
        raise ValueError(
            f"vis.Symbol name must be a public Python identifier, got {public_name!r}"
        )
    if names := _symbol_tag_names(tag):
        raise ValueError(f"vis.Symbol tag must be one of {names}, got {tag!r}")
    doc = inspect.getdoc(fn)
    if not doc or not doc.strip():
        raise ValueError(
            "vis.Symbol: {} needs a docstring - it becomes the model-facing doc()".format(
                getattr(fn, "__name__", "?")
            )
        )
    contract = _callable_contract(fn, qualified_name or public_name, tag, doc)
    params = [
        p["name"]
        for p in contract["parameters"]
        if p["kind"] in ("positional_only", "positional_or_keyword")
    ]
    varargs = any(p["kind"] == "var_positional" for p in contract["parameters"])
    spec: _SymbolSpec = {
        "marker": "symbol",
        "fn": _activity_call(fn, activity),
        "name": public_name,
        "tag": tag,
        "hidden": bool(is_hidden),
        "doc": _contract_doc(contract),
        "contract": contract,
        "params": params,
        "varargs": varargs,
    }
    if activity is not None:
        spec["activity"] = _activity_spec(activity)
    return spec


_SequenceClass = TypeVar("_SequenceClass", bound=type)


def _sequence(*, field: str) -> Callable[[_SequenceClass], _SequenceClass]:
    """Declare a dataclass's public list or tuple field as its sandbox sequence.

    Apply this outside `@dataclass`. The returned class is unchanged except for
    metadata: original methods are neither called nor transported. Each subclass must
    opt in separately. Values are checked when an extension returns them. The backing
    field must hold a built-in list or tuple, not a lazy iterable.

    Sandbox records iterate over the received field and support length, truth testing,
    integer indices and slices. String keys still read named fields. Only the received
    items are exposed, and iteration never fetches another page.
    """
    if not isinstance(field, str) or not field.isidentifier() or field.startswith("_"):
        raise ValueError("sequence field must be a public dataclass field name")

    def decorate(cls: _SequenceClass) -> _SequenceClass:
        if not isinstance(cls, type) or not is_dataclass(cls):
            raise TypeError(
                "sequence requires a dataclass type; apply it outside @dataclass"
            )
        if field not in {item.name for item in fields(cls)}:
            raise ValueError(f"sequence field {field!r} is not a dataclass field")
        # Pyright narrows `cls` to a plain dataclass type and cannot see the marker.
        cls.__vis_sequence_field__ = field  # pyright: ignore[reportAttributeAccessIssue]
        return cls  # pyright: ignore[reportReturnType]

    return decorate


_MethodValue: TypeAlias = (
    "Callable[..., Any] | staticmethod[Any, Any] | classmethod[Any, Any, Any]"
)
_Method = TypeVar("_Method", bound=_MethodValue)
_MarkedMethod = TypeVar("_MarkedMethod", bound=_MethodValue)


class MethodDecorator(Protocol):
    """The decorator that `vis.extension.method(...)` returns for one tool function."""

    def __call__(self, actual: _Method) -> _Method: ...


def _method_function(value: Any) -> Any:
    """Return the function under a `staticmethod` or `classmethod`, else `value`."""
    return value.__func__ if isinstance(value, (staticmethod, classmethod)) else value


@overload
def _method(
    fn: _Method,
    *,
    tag: SymbolTag = "observation",
    is_hidden: bool = False,
    activity: Activity | None = None,
) -> _Method: ...


@overload
def _method(
    fn: None = None,
    *,
    tag: SymbolTag = "observation",
    is_hidden: bool = False,
    activity: Activity | None = None,
) -> MethodDecorator: ...


def _method(
    fn: _Method | None = None,
    *,
    tag: SymbolTag = "observation",
    is_hidden: bool = False,
    activity: Activity | None = None,
) -> _Method | MethodDecorator:
    """Describe a public method on an object exported through `Symbol`.

    Args:
        fn: Method to annotate. Omit it to use `@method(...)`.
        tag: What the method does, as Activity reports it. `"observation"` reads,
            `"mutation"` changes local state and `"verification"` checks work
            (tests, lint, CI status). `"external"` reaches people or systems beyond
            the session (messages, publications, remote hosts).
        is_hidden: Hide the method from discovery without removing the callable.
        activity: This method's human-facing presentation. Declare it on each
            exported method, not on the containing object namespace.

    Returns:
        The original method, or a decorator returning it. Calling your method
        directly still uses normal Python behavior. This decorator adds metadata.

    Raises:
        ValueError: The tag is unsupported or the decorated value is not callable.
        TypeError: The Activity declaration has the wrong type.

    ```python
    from blockether.vis.extension import Activity, Symbol, extension


    class Greeter:
        @extension.method(activity=Activity(label="Greet person", show_start=False))
        def hello(self, name: str) -> str:
            "Return a greeting for the named person."
            return f"Hello, {name}!"


    greeter = Greeter()
    tool = Symbol(greeter, name="greeter")
    assert greeter.hello("Ada") == "Hello, Ada!"
    assert tool.contract["members"][0]["name"] == "greeter.hello"
    ```
    """
    if names := _symbol_tag_names(tag):
        raise ValueError(
            f"vis.extension.method tag must be one of {names}, got {tag!r}"
        )
    _activity_spec(activity)

    def _mark(actual: _MarkedMethod) -> _MarkedMethod:
        declared = _method_function(actual)
        if not callable(declared):
            raise ValueError("vis.extension.method(...) requires a callable method")
        # Pyright does not model attributes that code sets on a function.
        declared.__vis_symbol_tag__ = tag  # pyright: ignore[reportFunctionMemberAccess]
        declared.__vis_symbol_hidden__ = bool(is_hidden)  # pyright: ignore[reportFunctionMemberAccess]
        declared.__vis_symbol_activity__ = activity  # pyright: ignore[reportFunctionMemberAccess]
        return actual

    return _mark if fn is None else _mark(fn)


def _public_members(obj: object) -> list[tuple[str, object, object | None]]:
    """Return public attributes without invoking any descriptor."""
    candidates = {}
    for cls in reversed(type(obj).__mro__):
        for name, raw in vars(cls).items():
            if name.startswith("_"):
                continue
            declared = _method_function(raw)
            candidates[name] = (
                "method" if inspect.isroutine(declared) else "value",
                declared,
            )
    try:
        own = vars(obj)
    except TypeError:
        own = {}
    for name, value in own.items():
        if not name.startswith("_"):
            candidates[name] = ("value", value)
    rows = []
    for name, (kind, raw) in candidates.items():
        if kind == "method":
            rows.append((name, getattr(obj, name), raw))
        elif callable(raw):
            rows.append((name, raw, raw))
        else:
            rows.append((name, raw, None))
    return rows


def _is_namespace_object(value: object) -> bool:
    return (
        value is not None
        and type(value).__module__ != "builtins"
        and not inspect.ismodule(value)
        and not inspect.isclass(value)
        and not callable(value)
    )


def _object_symbol_specs(
    obj: object, path: str, tag: str, is_hidden: bool, seen: dict[int, str]
) -> list[_SymbolSpec]:
    object_id = id(obj)
    previous = seen.get(object_id)
    if previous is not None:
        raise ValueError(
            f"vis.Symbol(object, ...): public attribute {path!r} repeats the object "
            f"already exposed at {previous!r}; cycles and repeated references are not "
            "supported"
        )
    seen[object_id] = path
    specs = []
    for member_name, value, declared in _public_members(obj):
        member_path = f"{path}.{member_name}"
        if callable(value):
            raw = declared or value
            method_tag = getattr(raw, "__vis_symbol_tag__", tag)
            method_hidden = getattr(raw, "__vis_symbol_hidden__", is_hidden)
            spec = _symbol_spec(
                value,
                member_name,
                method_tag,
                method_hidden,
                getattr(raw, "__vis_symbol_activity__", None),
                qualified_name=member_path,
            )
            spec["name"] = member_path.split(".", 1)[1]
            specs.append(spec)
        elif _is_namespace_object(value):
            specs.extend(_object_symbol_specs(value, member_path, tag, is_hidden, seen))
        else:
            raise ValueError(
                f"vis.Symbol(object, ...): public attribute {member_path!r} has unsupported "
                f"value of type {type(value).__name__}; expose callable methods, nest a "
                "capability object, or make the attribute private"
            )
    return specs


@dataclass(frozen=True, slots=True)
class Symbol:
    """Expose a function or an object's public methods as typed tools.

    Args:
        fn: Function, or an object whose public methods form a namespace.
        name: Override the function name. Required for objects, and must then be
            a public Python identifier.
        tag: Default operation classification, one of the `method` tags.
        is_hidden: Hide the symbol from discovery without removing the callable.
        detachable: Permit the host to release a sandbox wait without stopping
            this tool. The default is True.
        activity: Human-facing presentation for a function. Declare one on every
            exported callable. For an object, leave this unset and put an Activity
            on every exported `method` instead.

    Construction validates the declaration and derives its `contract` without
    calling the function or starting Vis. Function docstrings and type annotations
    become tool documentation, not runtime argument validation. Export narrow
    objects: public methods and nested namespace objects are traversed, not just
    methods bearing the decorator.

    Raises:
        ValueError: A callable lacks a docstring, or the name, operation tag,
            Activity placement or namespace is invalid, including cycles and
            repeated object references.
        TypeError: A declaration field has an unsupported type.
    """

    fn: Callable[..., Any] | object
    name: str | None = None
    tag: SymbolTag = "observation"
    is_hidden: bool = False
    activity: Activity | None = None
    detachable: bool = True

    def __post_init__(self) -> None:
        if type(self.detachable) is not bool:
            raise TypeError("vis.Symbol detachable must be a boolean")
        if type(self.is_hidden) is not bool:
            raise TypeError("vis.Symbol is_hidden must be a boolean")
        self._spec()  # Pure validation; vis.extension.register() installs adapters.

    @property
    def contract(self) -> dict[str, Any]:
        """Fresh portable tool description, including literal defaults but no host access.

        Namespace members carry their full public names. Strings in Annotated describe
        meaning. Unresolved annotations remain explicit and are never evaluated. This is
        documentation, not runtime argument or result validation.
        """
        spec = self._spec()
        if spec["marker"] == "namespace":
            return {
                "version": 1,
                "name": spec["name"],
                "members": [item["contract"] for item in spec["methods"]],
            }
        return cast("dict[str, Any]", spec["contract"])

    def _spec(self) -> _SymbolSpec | _NamespaceSpec:
        if inspect.isroutine(self.fn):
            spec = _symbol_spec(
                self.fn, self.name, self.tag, self.is_hidden, self.activity
            )
            spec["detachable"] = self.detachable
            return spec
        if names := _symbol_tag_names(self.tag):
            raise ValueError(f"vis.Symbol tag must be one of {names}")
        if self.activity is not None:
            raise ValueError(
                "declare object Activity on each vis.extension.method(), not its namespace"
            )
        if (
            not self.name
            or not isinstance(self.name, str)
            or not self.name.isidentifier()
            or self.name.startswith("_")
        ):
            raise ValueError(
                "vis.Symbol(object, ...) requires name=<public Python identifier>"
            )
        methods = _object_symbol_specs(self.fn, self.name, self.tag, self.is_hidden, {})
        if not methods:
            raise ValueError(
                "vis.Symbol(object, ...) requires at least one public method"
            )
        return {
            "marker": "namespace",
            "name": self.name,
            "methods": [
                cast("_SymbolSpec", dict(method, detachable=self.detachable))
                for method in methods
            ],
        }


@dataclass(frozen=True, slots=True)
class TypeSpec:
    """An inert Python type description. References bound recursive records."""

    kind: Literal[
        "any",
        "null",
        "scalar",
        "opaque",
        "unresolved",
        "union",
        "literal",
        "generic",
        "record",
        "reference",
    ]
    name: str
    description: str = ""
    arguments: tuple[TypeSpec, ...] = ()
    fields: tuple[FieldSpec, ...] = ()
    values: tuple[str | int | bool | None, ...] = ()
    variadic: bool = False
    sequence_field: str | None = None


@dataclass(frozen=True, slots=True)
class FieldSpec:
    """A dataclass field. Default values and factories are never exported or run."""

    name: str
    type: TypeSpec
    required: bool
    has_default: bool
    default_is_none: bool


@dataclass(frozen=True, slots=True)
class ParameterSpec(FieldSpec):
    """A callable parameter. default_source is inert source, or None when unavailable."""

    kind: Literal[
        "positional_only",
        "positional_or_keyword",
        "var_positional",
        "keyword_only",
        "var_keyword",
    ]
    default_source: str | None


@dataclass(frozen=True, slots=True)
class ToolSpec:
    """Typed view of one public callable's authoritative Symbol contract."""

    version: int
    name: str
    tag: SymbolTag
    description: str
    signature: str
    parameters: tuple[ParameterSpec, ...]
    returns: TypeSpec


@dataclass(frozen=True, slots=True)
class NamespaceSpec:
    """A public namespace and its callable descendants, with full dotted names."""

    name: str
    members: tuple[ToolSpec, ...]


@dataclass(frozen=True, slots=True)
class HelpDocument:
    """Generated reference text, not captured CLI output or an operation result."""

    tool: str
    text: str


def _catalog_type(contract: _ContractType) -> TypeSpec:
    return TypeSpec(
        kind=contract["kind"],
        name=contract["name"],
        description=contract.get("description", ""),
        arguments=tuple(_catalog_type(item) for item in contract.get("arguments", ())),
        fields=tuple(
            FieldSpec(
                name=item["name"],
                type=_catalog_type(item["type"]),
                required=item["required"],
                has_default=item["has_default"],
                default_is_none=item["default_is_none"],
            )
            for item in contract.get("fields", ())
        ),
        values=tuple(contract.get("values", ())),
        variadic=contract.get("variadic", False),
        sequence_field=contract.get("sequence_field"),
    )


def _catalog_presentation(
    *,
    phase: _ActivityPhase,
    result: Any = None,
    error: BaseException | None = None,
    **_: object,
) -> ActivityPresentation:
    if phase == "failure":
        return ActivityPresentation("Tool reference", str(error))
    if phase == "start":
        return ActivityPresentation("Tool reference", "Reading declared tool metadata")
    if isinstance(result, HelpDocument):
        text = result.text.encode("utf-8")
        excerpt = text[:16000].decode("utf-8", errors="ignore")
        if len(text) > 16000:
            excerpt += (
                "\nReference excerpt; the complete document is returned to the caller."
            )
        return ActivityPresentation(
            "Tool reference", result.tool, (ActivityMarkdown(excerpt),)
        )
    specs = result if isinstance(result, tuple) else (result,)
    tools = tuple(
        tool
        for spec in specs
        for tool in (spec.members if isinstance(spec, NamespaceSpec) else (spec,))
    )
    return ActivityPresentation(
        "Tool catalog",
        f"{len(tools)} tools",
        (ActivityText("\n".join(tool.name for tool in tools)),) if tools else (),
    )


class Catalog:
    """Read-only snapshot of public Symbols. Construction and lookup do no IO.

    Pass the same symbols to Catalog and Extension. Rebuild after changing declarations.
    This is an adapter, not a registry, dispatcher or runtime type validator.
    """

    def __init__(self, symbols: Sequence[Symbol]) -> None:
        if (
            not isinstance(symbols, Sequence)
            or isinstance(symbols, (str, bytes))
            or any(not isinstance(symbol, Symbol) for symbol in symbols)
        ):
            raise TypeError("Catalog requires a sequence of Symbol declarations")
        tools = {}
        documents = {}
        declared = set()
        for symbol in symbols:
            spec = symbol._spec()
            if spec["name"] in declared:
                raise ValueError(f"Duplicate catalog name: {spec['name']}")
            declared.add(spec["name"])
            for member in spec["methods"] if spec["marker"] == "namespace" else (spec,):
                if member["hidden"]:
                    continue
                contract = member["contract"]
                name = contract["name"]
                tools[name] = ToolSpec(
                    version=contract["version"],
                    name=name,
                    tag=cast(SymbolTag, contract["tag"]),
                    description=contract["description"],
                    signature=contract["signature"],
                    parameters=tuple(
                        ParameterSpec(
                            name=item["name"],
                            kind=cast("_ParameterKind", item["kind"]),
                            type=_catalog_type(item["type"]),
                            required=item["required"],
                            has_default=item["has_default"],
                            default_is_none=item["default_is_none"],
                            default_source=item["default_source"],
                        )
                        for item in contract["parameters"]
                    ),
                    returns=_catalog_type(contract["returns"]),
                )
                documents[name] = f"{name}{contract['signature']}\n\n{member['doc']}"
        entries = dict(tools)
        for name in tools:
            parts = name.split(".")
            for length in range(1, len(parts)):
                prefix = ".".join(parts[:length])
                entries[prefix] = NamespaceSpec(
                    prefix,
                    tuple(
                        tools[key]
                        for key in sorted(tools)
                        if key.startswith(prefix + ".")
                    ),
                )
        self._entries = MappingProxyType(entries)
        self._documents = MappingProxyType(documents)
        self._roots = tuple(
            entries[name] for name in sorted(entries) if "." not in name
        )

    @_method(activity=_sdk_activity("Inspect tool catalog", _catalog_presentation))
    def spec(
        self,
        name: Annotated[
            str | None, "Full public name; None lists top-level tools and namespaces."
        ] = None,
    ) -> ToolSpec | NamespaceSpec | tuple[ToolSpec | NamespaceSpec, ...]:
        """Inspect declared tools without invoking them. Unknown or hidden names raise ValueError."""
        if name is None:
            return self._roots
        if not isinstance(name, str):
            raise TypeError("Catalog name must be a string or None")
        if name not in self._entries:
            raise ValueError(f"Unknown catalog name: {name!r}")
        return self._entries[name]

    @_method(activity=_sdk_activity("Read tool reference", _catalog_presentation))
    def help(
        self, name: Annotated[str, "Full public tool or namespace name."]
    ) -> HelpDocument:
        """Render the same metadata as doc(). No configuration, authentication or operation runs.

        Raises TypeError for a non-string name, and ValueError for unknown or hidden
        names.
        """
        if not isinstance(name, str):
            raise TypeError("Catalog name must be a string")
        spec = self.spec(name)
        if isinstance(spec, NamespaceSpec):
            text = f"{name}\n\n" + "\n\n".join(
                self._documents[tool.name] for tool in spec.members
            )
        else:
            text = self._documents[name]
        return HelpDocument(name, text)


@dataclass(frozen=True, slots=True)
class SlashCommand:
    """A user-facing slash command, not a model-facing tool."""

    name: str
    run: Callable[..., Any]
    doc: str | None = None
    usage: str | None = None
    saveable: bool = False

    def __post_init__(self) -> None:
        if not isinstance(self.name, str) or not self.name.strip():
            raise ValueError("vis.SlashCommand requires name=<non-empty string>")
        if not callable(self.run):
            raise ValueError("vis.SlashCommand requires a callable run")
        for name in ("doc", "usage"):
            if getattr(self, name) is not None and not isinstance(
                getattr(self, name), str
            ):
                raise TypeError(f"vis.SlashCommand {name} must be text")
        if not isinstance(self.saveable, bool):
            raise TypeError("vis.SlashCommand saveable must be a bool")

    def _spec(self) -> dict[str, object]:
        return {
            "marker": "slash",
            "name": self.name,
            "run": self.run,
            "doc": self.doc,
            "usage": self.usage,
            "saveable": self.saveable,
        }


def _automation_rules() -> _AutomationRules:
    from blockether.vis import _contracts

    source = _contracts.schema("automations")
    defs = source["$defs"]
    kinds = [
        defs[ref["$ref"].rsplit("/", 1)[1]]["properties"]["kind"]["const"]
        for ref in defs["trigger"]["oneOf"]
    ]
    sessions = [
        defs[name]["properties"]["mode"]["const"]
        for name in ("temporary_target", "persistent_target")
    ]
    return {
        "key": defs["extension_automation_key"]["pattern"],
        "kinds": [kind for kind in kinds if kind != "webhook"],
        "sessions": sessions,
        "triggers": source["x-vis-limits"]["triggers"],
        "name": defs["name"]["maxLength"],
        "doc": defs["prompt"]["maxLength"],
    }


@dataclass(frozen=True, slots=True, kw_only=True)
class Automation:
    """A scheduled run that calls a function of the extension and no model.

    Args:
        key: The stable key of the automation in its extension, such as
            `iceberg-sync`. Lower case letters, digits, `.`, `_` and `-`, at most
            64 characters. The extension, the key and the project root identify one
            automation, so its run history stays when the extension loads again.
        run: The function that a run calls. It receives a dict with `automation`
            (`id`, `name`, `key`), `run` (`id`, `trigger_kind`, `request`),
            `session_id`, `workspace_root` and `project_root`. It returns None for
            a silent run, a text, `vis.slash.ok(...)` or `vis.slash.error(...)`. An exception
            fails the run.
        triggers: One to eight `cron`, `every` or `once` triggers, as the
            automations contract gives them.
        name: The name that clients show. The default is `key`.
        doc: What the run does. Clients show it as the task. The default is the
            docstring of `run`. It must not be blank.
        session: `temporary` starts a new session for each run and deletes it
            after the run. `persistent` keeps one session for all runs.
        push: Send a push notification when a run completes.
        enabled: The state at the first load. Later loads keep the state that a
            person set, for example a pause.

    Raises:
        ValueError: A field breaks these rules.
    """

    key: str
    run: Callable[..., Any]
    triggers: Sequence[Mapping[str, Any]]
    name: str | None = None
    doc: str | None = None
    session: str = "temporary"
    push: bool = True
    enabled: bool = True

    def __post_init__(self) -> None:
        from blockether.vis import _contracts

        rules = _automation_rules()
        if not isinstance(self.key, str) or not re.fullmatch(rules["key"], self.key):
            raise ValueError(
                f"vis.Automation key must match {rules['key']}, such as 'daily-sync'"
            )
        if not callable(self.run):
            raise ValueError(f"vis.Automation {self.key}: run must be callable")
        name = self.key if self.name is None else self.name
        if not isinstance(name, str) or not name.strip() or len(name) > rules["name"]:
            raise ValueError(
                f"vis.Automation {self.key}: name must be nonblank text of at most "
                f"{rules['name']} characters"
            )
        doc = inspect.getdoc(self.run) if self.doc is None else self.doc
        if not isinstance(doc, str) or not doc.strip() or len(doc) > rules["doc"]:
            raise ValueError(
                f"vis.Automation {self.key}: give doc=<text> or a docstring on run, "
                f"nonblank and at most {rules['doc']} characters"
            )
        if self.session not in rules["sessions"]:
            raise ValueError(
                f"vis.Automation {self.key}: session must be one of "
                + ", ".join(rules["sessions"])
            )
        for field_name in ("push", "enabled"):
            if not isinstance(getattr(self, field_name), bool):
                raise ValueError(
                    f"vis.Automation {self.key}: {field_name} must be a bool"
                )
        triggers = self.triggers
        if (
            not isinstance(triggers, (list, tuple))
            or not 1 <= len(triggers) <= rules["triggers"]
        ):
            raise ValueError(
                f"vis.Automation {self.key}: give 1 to {rules['triggers']} triggers"
            )
        for trigger in triggers:
            kind = trigger.get("kind") if isinstance(trigger, Mapping) else None
            if kind not in rules["kinds"]:
                raise ValueError(
                    f"vis.Automation {self.key}: a trigger kind must be one of "
                    + ", ".join(rules["kinds"])
                )
            found = _contracts.problems("automations", f"{kind}_trigger", dict(trigger))
            if found:
                raise ValueError(
                    f"vis.Automation {self.key}: {kind} trigger: " + " ".join(found)
                )
        object.__setattr__(self, "triggers", tuple(dict(t) for t in triggers))
        object.__setattr__(self, "name", name)
        object.__setattr__(self, "doc", doc)

    def _spec(self) -> dict[str, object]:
        return {
            "key": self.key,
            "name": self.name,
            "doc": self.doc,
            "triggers": [dict(trigger) for trigger in self.triggers],
            "run": self.run,
            "session": self.session,
            "push": self.push,
            "enabled": self.enabled,
        }


def _keybinding_rules() -> _KeybindingRules:
    from blockether.vis import _contracts

    return _contracts.definition("gateway", "keybinding")["properties"]


@dataclass(frozen=True, slots=True)
class Keybinding:
    """A TUI key binding: C-x, a group key and this key run a command, a verb or a function.

    Args:
        key: One printable ASCII character from `!` to `~`.
        command: A slash command line that starts with `/`. The TUI runs it as if
            the person typed it and pressed Enter. Give it with `label`.
        action: A built-in TUI verb id in kebab case, such as `new-session`. The
            verb moves to `key`.
        label: The key menu and palette label. Required with `command` and `run`.
        group: The C-x group of the key. A built-in group name, such as `Session`,
            places the key there, in any case. A command or run binding without a
            group uses `Extensions` (C-x e). Any other name makes a group of its
            own under C-x e, opened by the first free letter of the name. An
            action binding without a group stays in the group of its verb.
        run: A function that the gateway calls when the person presses the key.
            It adds no turn to the transcript. It receives a dict with `key`,
            `group`, `channel`, `session_id`, `workspace_root` and `project_root`.
            It returns None, a text, `vis.slash.ok(...)` or `vis.slash.error(...)`, and the TUI
            shows the title. Call `vis.notice.info(...)` in it to tell every client of
            the session.

    Give exactly one of `command`, `action` and `run`.

    Raises:
        ValueError: A field breaks these rules.
    """

    key: str
    command: str | None = None
    action: str | None = None
    label: str | None = None
    group: str | None = None
    run: Callable[..., Any] | None = None

    def __post_init__(self) -> None:
        rules = _keybinding_rules()
        if not isinstance(self.key, str) or not re.fullmatch(
            rules["key"]["pattern"], self.key
        ):
            raise ValueError(
                "vis.Keybinding key must be one printable ASCII character from ! to ~"
            )
        if [self.command, self.action, self.run].count(None) != 2:
            raise ValueError(
                "vis.Keybinding requires exactly one of command=..., action=... "
                "and run=..."
            )
        if self.run is not None:
            if not callable(self.run):
                raise ValueError("vis.Keybinding run must be callable")
            if self.label is None:
                raise ValueError("vis.Keybinding requires label=... with run=...")
        if self.command is not None:
            limit = rules["command"]["maxLength"]
            if (
                not isinstance(self.command, str)
                or not re.match(rules["command"]["pattern"], self.command)
                or len(self.command) < rules["command"]["minLength"]
                or len(self.command) > limit
            ):
                raise ValueError(
                    "vis.Keybinding command must be a slash command line that starts "
                    f"with '/', at most {limit} characters"
                )
            if self.label is None:
                raise ValueError("vis.Keybinding requires label=... with command=...")
        if self.action is not None and (
            not isinstance(self.action, str)
            or not re.fullmatch(rules["action"]["pattern"], self.action)
            or len(self.action) > rules["action"]["maxLength"]
        ):
            raise ValueError(
                "vis.Keybinding action must be a TUI verb id in kebab case, "
                "such as new-session"
            )
        for name in ("label", "group"):
            value = getattr(self, name)
            limit = rules[name]["maxLength"]
            if value is not None and (
                not isinstance(value, str) or not value.strip() or len(value) > limit
            ):
                raise ValueError(
                    f"vis.Keybinding {name} must be nonblank text of at most "
                    f"{limit} characters"
                )

    def _spec(self) -> dict[str, object]:
        return {
            "marker": "keybinding",
            **{
                name: getattr(self, name)
                for name in ("key", "command", "action", "label", "group", "run")
                if getattr(self, name) is not None
            },
        }


@dataclass(frozen=True, slots=True)
class SessionApp:
    """An app that each session lists before the extension runs in that session.

    The session shows the title and the icon at once. When the person opens the
    app, Vis starts the Python of the session and calls `open`. `open` then opens
    the real app with `vis.attachments.create(...)`, and that app takes the place of the
    listed one.

    Args:
        key: A short nonblank name of the app, unique in the extension.
        title: The title that the session shows.
        open: A function at module level. It receives a dict with `key`,
            `view_id`, `session_id`, `workspace_root` and `project_root`.
        icon: An app icon name, as for `vis.attachments.create(...)`.
        surfaces: Where the app shows, as for `vis.attachments.create(...)`. Give the
            same value to the real app. The `key` names the settings of the
            person: give the real app `settings_name=key` to share them.
        roles: The agent roles of the sessions that list the app, for example
            `("leader",)`. None lists it in every session.

    Raises:
        ValueError: A text is blank, the icon is unknown, or `roles` is empty
            or names an unknown role.
        TypeError: `open` is not a function at module level, or `surfaces` is
            wrong.
    """

    key: str
    title: str
    open: Callable[..., Any]
    icon: str | None = None
    surfaces: Mapping[str, Any] | None = None
    roles: Sequence[str] | None = None

    def __post_init__(self) -> None:
        for name in ("key", "title"):
            value = getattr(self, name)
            if not isinstance(value, str) or not value.strip():
                raise ValueError(f"vis.SessionApp {name} must be nonblank text")
        _app_hook_ref("vis.SessionApp open", self.open)
        if self.icon is not None:
            from blockether.vis import _contracts

            icons = _contracts.definition("view", "app_icon")["enum"]
            if self.icon not in icons:
                raise ValueError(
                    "vis.SessionApp icon must be one of " + ", ".join(icons)
                )
        if self.surfaces is not None:
            object.__setattr__(self, "surfaces", _app_surfaces(self.surfaces))
        if self.roles is not None:
            from blockether.vis import _contracts

            known = _contracts.definition("gateway", "session_agent")["properties"][
                "role"
            ]["enum"]
            roles = (self.roles,) if isinstance(self.roles, str) else tuple(self.roles)
            if not roles or any(role not in known for role in roles):
                raise ValueError(
                    "vis.SessionApp roles must name one or more of " + ", ".join(known)
                )
            object.__setattr__(self, "roles", tuple(dict.fromkeys(roles)))

    def _spec(self) -> dict[str, JSONValue]:
        return {
            "marker": "session_app",
            "key": self.key,
            "title": self.title,
            "open": _app_hook_ref("vis.SessionApp open", self.open),
            **({} if self.icon is None else {"icon": self.icon}),
            **({} if self.surfaces is None else {"surfaces": dict(self.surfaces)}),
            **({} if self.roles is None else {"roles": list(self.roles)}),
        }


@dataclass(frozen=True, slots=True)
class GlobalApp:
    """An app of no session that the clients list before it opens.

    The Companion header shows its icon, and the TUI lists it under `C-x b o`.
    Both show the title and the icon at once. When the person opens the
    app, Vis calls `open` in the extension, outside each session. `open` then
    opens the real app with `vis.attachments.create(vis.ui.app(..., scope="global",
    key=key))`, and that app takes the place of the listed one. Give the real app
    an `on_reload` hook, so the app connects again after a reload or a restart.

    Args:
        key: A short nonblank name of the app, unique in the extension.
        title: The title that the button shows.
        open: A function at module level. It receives a dict with `key` and
            `view_id`.
        icon: An app icon name, as for `vis.attachments.create(...)`.

    Raises:
        ValueError: A text is blank or the icon is unknown.
        TypeError: `open` is not a function at module level.
    """

    key: str
    title: str
    open: Callable[..., Any]
    icon: str | None = None

    def __post_init__(self) -> None:
        for name in ("key", "title"):
            value = getattr(self, name)
            if not isinstance(value, str) or not value.strip():
                raise ValueError(f"vis.GlobalApp {name} must be nonblank text")
        _app_hook_ref("vis.GlobalApp open", self.open)
        if self.icon is not None:
            from blockether.vis import _contracts

            icons = _contracts.definition("view", "app_icon")["enum"]
            if self.icon not in icons:
                raise ValueError(
                    "vis.GlobalApp icon must be one of " + ", ".join(icons)
                )

    def _spec(self) -> dict[str, JSONValue]:
        return {
            "marker": "global_app",
            "key": self.key,
            "title": self.title,
            "open": _app_hook_ref("vis.GlobalApp open", self.open),
            **({} if self.icon is None else {"icon": self.icon}),
        }


GATE_OPS = ("fs_access",)


@dataclass(frozen=True, slots=True)
class OpHook:
    """An operation observer or a fail-closed gate. Never mix both kinds in one hook."""

    ops: Sequence[str]
    fn: Callable[..., Any]
    phase: Literal["before", "after"] = "before"
    is_async: bool = False

    def __post_init__(self) -> None:
        if self.phase not in ("before", "after"):
            raise ValueError("vis.OpHook phase must be before or after")
        if not callable(self.fn):
            raise ValueError("vis.OpHook requires a callable fn")
        if (
            not isinstance(self.ops, (tuple, list))
            or not self.ops
            or not all(isinstance(op, str) and op.strip() for op in self.ops)
        ):
            raise ValueError("vis.OpHook requires a non-empty ops list")
        gates = [op for op in self.ops if op in GATE_OPS]
        if gates and len(gates) != len(self.ops):
            raise ValueError(
                "vis.OpHook: a gate cannot share a hook with ordinary operations"
            )
        if not isinstance(self.is_async, bool):
            raise ValueError("vis.OpHook is_async must be a bool")
        if gates and self.is_async:
            raise ValueError("vis.OpHook: a gate cannot run asynchronously")
        if gates and self.phase != "before":
            raise ValueError("vis.OpHook: a gate is asked before the operation runs")
        object.__setattr__(self, "ops", tuple(self.ops))

    def _spec(self) -> dict[str, object]:
        return {
            "marker": "op_hook",
            "ops": list(self.ops),
            "fn": self.fn,
            "phase": self.phase,
            "is_async": self.is_async,
        }


@dataclass(frozen=True, slots=True)
class NetworkFilter:
    """Request/response policy at the host's network-filter boundary."""

    fn: Callable[..., Any]

    def __post_init__(self) -> None:
        if not callable(self.fn):
            raise ValueError("vis.NetworkFilter requires a callable")

    def _spec(self) -> dict[str, str | Callable[..., object]]:
        return {"marker": "network_filter", "fn": self.fn}


@dataclass(frozen=True, slots=True)
class Grant:
    """Filesystem access that this extension's own jailed child processes need.

    A toolchain often lives outside the workspace: a JDK, a package cache or a
    launcher. Declare each path once. The host checks every grant at registration.
    It adds the grant only to the `jailed_shell` children of this extension. The
    model's shell never receives it, and the jail deny rules still win.

    Args:
        path: Absolute path, or a path that starts with `~`.
        mode: `"read"` to read and run files, or `"read_write"` for a cache that
            the tool also writes.
        reason: Short text that tells people why the extension needs the path.

    Raises:
        ValueError: The path or reason is blank, or the mode is unknown.
    """

    path: str | PathLike[str]
    mode: Literal["read", "read_write"] = "read"
    reason: str = field(kw_only=True)

    def __post_init__(self) -> None:
        path = os.fspath(self.path) if isinstance(self.path, PathLike) else self.path
        if not isinstance(path, str) or not path.strip():
            raise ValueError("vis.Grant requires path=<non-empty string>")
        object.__setattr__(self, "path", path)
        if self.mode not in ("read", "read_write"):
            raise ValueError('vis.Grant mode must be "read" or "read_write"')
        if not isinstance(self.reason, str) or not self.reason.strip():
            raise ValueError("vis.Grant requires reason=<non-empty string>")

    def _spec(self) -> dict[str, str | PathLike[str]]:
        return {
            "marker": "grant",
            "path": self.path,
            "mode": self.mode,
            "reason": self.reason,
        }


# Provider vocabularies are pinned to the canonical provider/config JSON in tests.
ProviderAPIStyle: TypeAlias = Literal[
    "anthropic",
    "anthropic-messages",
    "anthropic_messages",
    "claude",
    "messages",
    "openai",
    "openai-chat",
    "openai_chat",
    "openai-compatible",
    "openai_compatible",
    "openai-compatible-chat",
    "openai_compatible_chat",
    "chat",
    "chat-completions",
    "chat_completions",
    "openai-responses",
    "openai_responses",
    "openai-compatible-responses",
    "openai_compatible_responses",
    "responses",
    "gemini",
    "google",
    "google-gemini",
    "google_gemini",
]
ProviderLimitStatus: TypeAlias = Literal[
    "error", "ok", "unauthenticated", "unknown-provider", "unsupported"
]
ProviderLimitScope: TypeAlias = Literal["account", "model", "plan", "workspace"]
ProviderLimitKind: TypeAlias = Literal[
    "credits", "rate", "requests", "sessions", "tokens", "usd"
]
ProviderWindowKind: TypeAlias = Literal["calendar", "lifetime", "rolling"]
ProviderWindowUnit: TypeAlias = Literal[
    "day", "hour", "minute", "month", "week", "year"
]
ProviderLimitPrecision: TypeAlias = Literal["derived", "estimate", "exact", "unknown"]
ProviderLimitSource: TypeAlias = Literal["derived", "local", "provider-api", "static"]


def _provider_text(value: object, name: str, required: bool = False) -> None:
    if value is None and not required:
        return
    if not isinstance(value, str) or (required and not value.strip()):
        raise ValueError(f"{name} must be {'nonblank ' if required else ''}text")


def _provider_bool(value: object, name: str) -> None:
    if type(value) is not bool:
        raise TypeError(f"{name} must be a boolean")


# The provider schema definition and field that own each provider vocabulary.
_PROVIDER_ENUMS = {
    "limits status": ("report", "status"),
    "window kind": ("window", "kind"),
    "window unit": ("window", "unit"),
    "scope": ("limit_row", "scope"),
    "kind": ("limit_row", "kind"),
    "precision": ("limit_row", "precision"),
    "source": ("limit_row", "source"),
}


def _provider_vocabulary(name: str) -> list[str]:
    """The values of one provider vocabulary. The provider and config schemas own them."""
    from blockether.vis import _contracts

    if name == "api_style":
        return _contracts.api_styles()
    definition, field = _PROVIDER_ENUMS[name]
    return _contracts.definition("provider", definition)["properties"][field]["enum"]


def _provider_enum(value: object, name: str) -> None:
    if value is not None and (
        not isinstance(value, str) or value not in _provider_vocabulary(name)
    ):
        raise ValueError(
            f"invalid {name}"
            if name != "api_style"
            else "provider api_style names no wire dialect"
        )


def _provider_number(
    value: int | float | None,
    name: str,
    integer: bool = False,
    minimum: int | float | None = None,
) -> None:
    if value is None:
        return
    if (
        type(value) not in ((int,) if integer else (int, float))
        or (isinstance(value, float) and not math.isfinite(value))
        or (minimum is not None and value < minimum)
    ):
        raise ValueError(f"invalid {name}")


def _provider_mapping(
    value: Mapping[str, JSONInput] | None, name: str, headers: bool = False
) -> Mapping[str, JSONInput] | None:
    if value is None:
        return None
    if not isinstance(value, Mapping):
        raise TypeError(f"{name} must be a mapping")
    if headers and any(not isinstance(v, str) for v in value.values()):
        raise TypeError(f"{name} values must be strings")
    return _freeze_config(value)


def _provider_extra(record: ProviderPreset | ProviderStatus | ProviderModel) -> None:
    extra = _provider_mapping(record.extra, "extra")
    if extra is not None and {key.replace("-", "_") for key in extra} & {
        f.name for f in fields(record)
    }:
        raise ValueError("provider extra fields must not shadow declared fields")
    object.__setattr__(record, "extra", extra)


def _provider_rows(
    value: object, row_type: type[_ProviderRow], name: str
) -> tuple[_ProviderRow, ...]:
    if (
        not isinstance(value, Sequence)
        or isinstance(value, (str, bytes))
        or any(not isinstance(row, row_type) for row in value)
    ):
        raise TypeError(f"{name} must contain {row_type.__name__} values")
    return tuple(value)


def _provider_wire(value: object) -> JSONInput:
    if isinstance(value, _ProviderValue):
        return value.to_wire()
    if isinstance(value, (tuple, list)):
        return [_provider_wire(row) for row in value]
    return _wire_value(value)


class _ProviderValue:
    __slots__ = ()
    __dataclass_fields__: ClassVar[dict[str, Any]]  # Each subclass is a dataclass.

    def to_wire(self) -> dict[str, JSONInput]:
        """Return fresh host data. Declared optional fields are omitted, not null."""
        value: dict[str, JSONInput] = {
            f.name: _provider_wire(getattr(self, f.name))
            for f in fields(self)
            if f.name != "extra" and getattr(self, f.name) is not None
        }
        value.update(_wire_value(getattr(self, "extra", None) or {}))
        return value


@dataclass(frozen=True, slots=True, kw_only=True)
class ProviderPreset(_ProviderValue):
    """Endpoint defaults, not credentials. Opaque API payload keys remain unchanged.

    extra carries additional router settings as JSON, never overriding named fields.
    Use enrich_models_fn for typed model metadata beyond default model names.
    """

    base_url: str | None = None
    api_style: ProviderAPIStyle | None = None
    default_models: Sequence[str] = ()
    responses_path: str | None = None
    llm_headers: Mapping[str, str] | None = field(default=None, repr=False)
    extra_body: Mapping[str, JSONInput] | None = None
    is_hidden: bool | None = None
    extra: Mapping[str, JSONInput] | None = field(default=None, repr=False)

    def __post_init__(self) -> None:
        _provider_text(self.base_url, "base_url")
        _provider_text(self.responses_path, "responses_path")
        _provider_enum(self.api_style, "api_style")
        models = _provider_rows(self.default_models, str, "default_models")
        for model in models:
            _provider_text(model, "default_models", required=True)
        object.__setattr__(self, "default_models", models)
        if self.is_hidden is not None:
            _provider_bool(self.is_hidden, "is_hidden")
        object.__setattr__(
            self,
            "llm_headers",
            _provider_mapping(self.llm_headers, "llm_headers", headers=True),
        )
        object.__setattr__(
            self, "extra_body", _provider_mapping(self.extra_body, "extra_body")
        )
        _provider_extra(self)


@dataclass(frozen=True, slots=True)
class ProviderCredential(_ProviderValue):
    """A usable credential. Tokens and headers are excluded from repr.

    Return None instead when no credential is available.
    """

    token: str = field(repr=False)
    api_url: str | None = None
    api_style: ProviderAPIStyle | None = None
    responses_path: str | None = None
    llm_headers: Mapping[str, str] | None = field(default=None, repr=False)
    source: str | None = None

    def __post_init__(self) -> None:
        _provider_text(self.token, "token", required=True)
        for name in ("api_url", "responses_path", "source"):
            _provider_text(getattr(self, name), name)
        _provider_enum(self.api_style, "api_style")
        object.__setattr__(
            self,
            "llm_headers",
            _provider_mapping(self.llm_headers, "llm_headers", headers=True),
        )


@dataclass(frozen=True, slots=True)
class ProviderStatus(_ProviderValue):
    """Connection verdict, separate from usage limits. extra is display-only JSON metadata."""

    is_authenticated: bool
    error: str | None = None
    source: str | None = None
    provider_id: str | None = None
    status: str | None = None
    base_url: str | None = None
    label: str | None = None
    config_path: str | None = None
    extra: Mapping[str, JSONInput] | None = field(default=None, repr=False)

    def __post_init__(self) -> None:
        _provider_bool(self.is_authenticated, "is_authenticated")
        for name in (
            "error",
            "source",
            "provider_id",
            "status",
            "base_url",
            "label",
            "config_path",
        ):
            _provider_text(getattr(self, name), name)
        _provider_extra(self)


@dataclass(frozen=True, slots=True)
class ProviderModel(_ProviderValue):
    """Model metadata returned by enrichment. extra keeps additional router fields.

    is_tool_call and is_image_input are old names of is_tool_calls_supported and
    is_vision_supported. They still work. A new name wins over its old name.
    """

    name: str
    context: int | None = None
    is_tool_calls_supported: bool | None = None
    is_vision_supported: bool | None = None
    extra: Mapping[str, JSONInput] | None = None
    is_tool_call: bool | None = field(default=None, repr=False, compare=False)
    is_image_input: bool | None = field(default=None, repr=False, compare=False)

    def __post_init__(self) -> None:
        _provider_text(self.name, "model name", required=True)
        _provider_number(self.context, "context", integer=True, minimum=1)
        for new, old in (
            ("is_tool_calls_supported", "is_tool_call"),
            ("is_vision_supported", "is_image_input"),
        ):
            for name in (new, old):
                if getattr(self, name) is not None:
                    _provider_bool(getattr(self, name), name)
            if getattr(self, new) is None:
                object.__setattr__(self, new, getattr(self, old))
            object.__setattr__(self, old, None)
        _provider_extra(self)


@dataclass(frozen=True, slots=True)
class ProviderLimitWindow(_ProviderValue):
    """The contract's calendar, rolling or lifetime window for one limit."""

    kind: ProviderWindowKind
    unit: ProviderWindowUnit | None = None
    size: int | None = None
    resets_at_ms: int | None = None

    def __post_init__(self) -> None:
        _provider_text(self.kind, "window kind", required=True)
        _provider_enum(self.kind, "window kind")
        _provider_enum(self.unit, "window unit")
        _provider_number(self.size, "window size", integer=True, minimum=1)
        _provider_number(self.resets_at_ms, "resets_at_ms", integer=True)


@dataclass(frozen=True, slots=True)
class ProviderLimit(_ProviderValue):
    """One usage row in contract form.

    Finite measurements keep their original precision.
    """

    id: str
    label: str
    scope: ProviderLimitScope
    kind: ProviderLimitKind
    precision: ProviderLimitPrecision
    source: ProviderLimitSource
    is_unlimited: bool = False
    used: int | float | None = None
    limit: int | float | None = None
    remaining: int | float | None = None
    window: ProviderLimitWindow | None = None
    subject: Mapping[str, JSONInput] | None = None
    note: str | None = None

    def __post_init__(self) -> None:
        for name in ("id", "label", "scope", "kind", "precision", "source"):
            _provider_text(getattr(self, name), name, required=True)
        for name in ("scope", "kind", "precision", "source"):
            _provider_enum(getattr(self, name), name)
        _provider_bool(self.is_unlimited, "is_unlimited")
        for name in ("used", "limit", "remaining"):
            _provider_number(getattr(self, name), name)
        if self.window is not None and not isinstance(self.window, ProviderLimitWindow):
            raise TypeError("window must be a ProviderLimitWindow")
        _provider_text(self.note, "note")
        object.__setattr__(self, "subject", _provider_mapping(self.subject, "subject"))


@dataclass(frozen=True, slots=True)
class ProviderError(_ProviderValue):
    """A limits failure, not an exception carrying a credential."""

    type: str
    message: str
    data: Mapping[str, JSONInput] | None = field(default=None, repr=False)

    def __post_init__(self) -> None:
        _provider_text(self.type, "error type", required=True)
        _provider_text(self.message, "error message", required=True)
        object.__setattr__(self, "data", _provider_mapping(self.data, "error data"))


@dataclass(frozen=True, slots=True, kw_only=True)
class ProviderLimits(_ProviderValue):
    """Usage snapshot. The host fills omitted provider_id and fetched_at_ms values."""

    status: ProviderLimitStatus = "ok"
    limits: Sequence[ProviderLimit] = ()
    rpm: int | None = None
    tpm: int | None = None
    note: str | None = None
    error: ProviderError | None = None
    provider_id: str | None = None
    fetched_at_ms: int | None = None

    def __post_init__(self) -> None:
        _provider_text(self.status, "limits status", required=True)
        _provider_enum(self.status, "limits status")
        object.__setattr__(
            self, "limits", _provider_rows(self.limits, ProviderLimit, "limits")
        )
        for name in ("rpm", "tpm"):
            _provider_number(getattr(self, name), name, integer=True, minimum=0)
        _provider_number(self.fetched_at_ms, "fetched_at_ms", integer=True)
        _provider_text(self.note, "note")
        if self.provider_id is not None:
            _provider_text(self.provider_id, "provider_id", required=True)
        if self.error is not None and not isinstance(self.error, ProviderError):
            raise TypeError("error must be a ProviderError")

    def to_wire(self) -> dict[str, JSONInput]:
        """Return the wire dict of these provider limits."""
        value = _ProviderValue.to_wire(self)
        value["dynamic"] = {"limits": value.pop("limits")}
        if "note" in value:
            value["dynamic"]["note"] = value.pop("note")
        value["static"] = {
            key: value.pop(key) for key in ("rpm", "tpm") if key in value
        }
        return value


def _provider_callback(
    name: str, fn: Callable[..., object] | None
) -> Callable[..., object] | None:
    if fn is None:
        return None
    if (
        not callable(fn)
        or inspect.iscoroutinefunction(fn)
        or inspect.iscoroutinefunction(fn.__call__)
    ):
        raise TypeError(f"vis.Provider {name} must be a synchronous callable")
    arity = {
        "refresh_token_fn": 1,
        "auth_fn": 1,
        "enrich_models_fn": 2,
        "on_selected_fn": 1,
    }.get(name, 0)
    try:
        signature = inspect.signature(fn)
        try:
            signature.bind(*([None] * arity))
        except TypeError:
            if name != "refresh_token_fn":
                raise
            signature.bind()
            arity = 0
    except (TypeError, ValueError):
        raise TypeError(f"vis.Provider {name} has an incompatible signature") from None

    def invoke(*args: object) -> object:
        # Decide arity BEFORE invocation. A body failure must never run a callback twice.
        if name == "refresh_token_fn":
            if len(args) > 1:
                raise TypeError("refresh_token_fn takes at most one rejected token")
            args = (args[0] if args else None,) if arity else ()
        result = fn(*args)
        if inspect.isawaitable(result):
            if inspect.iscoroutine(result):
                result.close()
            raise TypeError(f"vis.Provider {name} returned an awaitable")
        if result is None or name in ("logout_fn", "on_selected_fn"):
            return None
        expected_types: dict[str, type[_ProviderValue]] = {
            "get_token_fn": ProviderCredential,
            "detect_fn": ProviderCredential,
            "refresh_token_fn": ProviderCredential,
            "status_fn": ProviderStatus,
            "limits_fn": ProviderLimits,
        }
        expected = expected_types.get(name)
        if expected is not None:
            if not isinstance(result, expected):
                raise TypeError(
                    f"vis.Provider {name} must return {expected.__name__} or None"
                )
            return result.to_wire()
        if name == "enrich_models_fn":
            return [
                row.to_wire() for row in _provider_rows(result, ProviderModel, name)
            ]
        if name == "auth_prompt_fn":
            return (
                result
                if isinstance(result, str)
                else list(_provider_rows(result, str, name))
            )
        if name == "auth_fn" and not isinstance(result, (bool, str)):
            raise TypeError("vis.Provider auth_fn must return text, a boolean or None")
        return result

    return invoke


@dataclass(frozen=True, slots=True)
class Provider:
    """Pure provider declaration. `vis.extension.register` adapts its callbacks to the host.

    Credential reads are passive, and only auth_fn may start a login. Callbacks are
    synchronous and may run without a session. Refresh accepts zero arguments or one
    rejected token (None if unknown), chosen without retrying callback errors.
    Enrichment and selection inputs remain JSON mappings owned by the router or config,
    not a second SDK schema for those domains. Callback outputs use typed records.
    """

    id: str
    label: str
    preset: ProviderPreset | None = None
    is_managed: bool = False
    get_token_fn: Callable[[], ProviderCredential | None] | None = None
    detect_fn: Callable[[], ProviderCredential | None] | None = None
    status_fn: Callable[[], ProviderStatus | None] | None = None
    logout_fn: Callable[[], None] | None = None
    limits_fn: Callable[[], ProviderLimits | None] | None = None
    refresh_token_fn: (
        Callable[[str | None], ProviderCredential | None]
        | Callable[[], ProviderCredential | None]
        | None
    ) = None
    auth_fn: Callable[[Callable[[str], None]], str | bool | None] | None = None
    auth_prompt_fn: Callable[[], Sequence[str] | str | None] | None = None
    enrich_models_fn: (
        Callable[
            [Mapping[str, JSONInput], Mapping[str, JSONInput]],
            Sequence[ProviderModel] | None,
        ]
        | None
    ) = None
    on_selected_fn: Callable[[Mapping[str, JSONInput]], None] | None = None

    def __post_init__(self) -> None:
        _provider_text(self.id, "provider id", required=True)
        _provider_text(self.label, "provider label", required=True)
        _provider_bool(self.is_managed, "is_managed")
        if self.preset is not None and not isinstance(self.preset, ProviderPreset):
            raise TypeError("vis.Provider preset must be a ProviderPreset")
        for f in fields(self):
            if f.name.endswith("_fn"):
                _provider_callback(f.name, getattr(self, f.name))

    def _spec(self) -> dict[str, object]:
        return {
            "marker": "provider",
            **{
                f.name: _provider_callback(f.name, getattr(self, f.name))
                if f.name.endswith("_fn")
                else _provider_wire(getattr(self, f.name))
                for f in fields(self)
            },
        }


def _ok(
    title: object, body: str | None = None, data: JSONValue = None
) -> dict[str, Any]:
    """Return a successful slash command result with a title and an optional body and data."""
    return {
        "marker": "slash_result",
        "status": "ok",
        "title": str(title),
        "body": body,
        "data": data,
    }


def _err(
    title: object, body: str | None = None, data: JSONValue = None
) -> dict[str, Any]:
    """Return a slash command error with a title and an optional body and data."""
    return {
        "marker": "slash_result",
        "status": "error",
        "title": str(title),
        "body": body,
        "data": data,
    }


def _block(reason: object, hint: object = None) -> dict[str, Any]:
    """Refuse the call a `before` op hook is deciding.

    The model reads `reason` as the tool failure. `hint` tells it what to do next;
    without one, the failure advises asking the user before a retry.
    """
    refusal = {"marker": "block", "reason": str(reason)}
    if hint is not None:
        refusal["hint"] = str(hint)
    return refusal


def _repair(source: str, *, notes: Sequence[str]) -> dict[str, Any]:
    """Return repaired source from a before hook, without writing or running it.

    Only patch accepts this decision. Vis repairs py3 blocks
    itself with parinferish. The host validates the request and reports the
    notes with the result. A patch still checks the complete original file
    before it writes the repaired text once.
    """
    if not isinstance(source, str):
        raise TypeError("Repair source must be a string")
    if (
        not isinstance(notes, (tuple, list))
        or not notes
        or not all(isinstance(note, str) and note.strip() for note in notes)
    ):
        raise ValueError("Repair notes must be a non-empty sequence of strings")
    return {"marker": "repair", "source": source, "notes": list(notes)}


def _with_env(variables: Mapping[str, str | None]) -> dict[str, Any]:
    """Allow the call a `before` op hook is deciding, with more environment variables.

    The tool reads them with `call_env()` and gives them to the processes that
    it starts. `clj.repl_start` gives them to the REPL JVM. A name mapped to None
    is unset in that process.
    """
    if not isinstance(variables, Mapping) or not variables:
        raise ValueError("vis.hook.env requires a non-empty mapping")
    for name, value in variables.items():
        if not isinstance(name, str) or not name.strip() or "=" in name:
            raise ValueError("vis.hook.env names must be nonblank text without '='")
        if value is not None and not isinstance(value, str):
            raise ValueError(f"vis.hook.env value of {name} must be text or None")
    return {"marker": "env", "env": dict(variables)}


def _call_env() -> dict[str, str | None]:
    """Return the environment for this extension call.

    In a session this includes `TMPDIR` and `VIS_SESSION_TMPDIR` for scratch files.
    It also includes variables a `before` op hook added to the call. Outside Vis,
    the result is empty.
    """
    return dict(_host.call_env() or {})


def _is_detached() -> bool:
    """Return True if the host released a sandbox wait for this tool."""
    return bool(_host.is_detached())


def _tool_call_provider() -> str | None:
    """Return the ID of the provider that sent the tool call that runs now.

    It is the provider that actually served the model reply, after any provider
    fallback, and not the selected model. A nested tool call and a `before` op
    hook get the provider of the tool call that started them. The result is None
    for a call that no model reply started, for example an SDK, manual or
    background call, when the route is not known, and outside a Vis process.
    """
    return _host.tool_call_provider()


class _State(_MutableMapping[str, Any]):
    """The extension's durable store, as a mapping.

    A real `MutableMapping`. So `pop`, `setdefault`, `update`, `clear`, `keys`, `items`,
    `values`, `len` and iteration mean what they mean on a dict. Comparing one to a dict
    compares contents. Five methods used to be the whole surface. Then
    `vis.state.pop(key)` was an AttributeError, and `list(vis.state)` fell through to
    the old sequence protocol. That asked the host for the key `0`.

    A read is one host call for the key it names, never a copy of the store. Only
    iteration and `len` ask for the key list. A key written as `None` is absent, because
    no host can tell a stored JSON null from a key nobody wrote.
    """

    def _keys(self) -> list[str]:
        # Inside Vis the host answers a host-marshalled list; outside it, a real one.
        return [str(key) for key in _host.state_keys()]

    def get(self, key: object, default: object = None) -> Any:
        """Return the value of `key`, or `default` when the key is absent."""
        # The mixin would go through `__getitem__` and catch the KeyError it just
        # made; asking the host once is the whole read.
        value = _host.state_get(str(key))
        return default if value is None else value

    def __getitem__(self, key: object) -> Any:
        """Return the value of `key`. Raise KeyError when the key is absent."""
        value = _host.state_get(str(key))
        if value is None:
            raise KeyError(key)
        return value

    def __setitem__(self, key: object, value: JSONValue) -> None:
        """Store a JSON value under `key`. A None value makes the key absent."""
        _host.state_put(str(key), value)

    def __delitem__(self, key: object) -> None:
        """Remove `key`. Raise KeyError when the key is absent."""
        # `state_del` forgives a key that was never there, so this read is the
        # KeyError a mapping owes its caller — and what `pop` reports.
        if _host.state_get(str(key)) is None:
            raise KeyError(key)
        _host.state_del(str(key))

    def __contains__(self, key: object) -> bool:
        """Return True when `key` has a value."""
        return _host.state_get(str(key)) is not None

    def __iter__(self) -> Iterator[str]:
        """Iterate over the stored keys."""
        return iter(self._keys())

    def __len__(self) -> int:
        """Return the number of stored keys."""
        return len(self._keys())


state: Final = _State()


def _workspace_root() -> Path:
    """Return the active session workspace as a path.

    This is the primary working copy, not a language-specific project marker.
    Outside Vis, it is the process directory. A hosted call without a bound
    session fails instead of silently using the gateway process directory.
    """
    return Path(_host.workspace_root())


def _project_root() -> Path:
    """Return this extension's project root in the active session workspace.

    The project root is the nearest directory above the extension entry that
    holds a `.vis` directory, mapped into the session working copy. For an
    extension in the workspace's own `.vis/extensions`, it is `workspace_root()`.
    Outside Vis, it is the process directory. A hosted call without a bound
    session fails, like `workspace_root()`.
    """
    return Path(_host.project_root())


def _workspace_files() -> list[Path] | None:
    """Return the files under `workspace_root()` that Git sees.

    The list holds tracked files and untracked files that Git does not ignore.
    The host lists the working copy once and gives the same list to each
    extension that asks within a short time. Use it instead of a child process
    for each extension. The result is None when the workspace is not in a Git
    working tree. Outside Vis, it lists the process directory.
    """
    files = _host.workspace_files()
    return None if files is None else [Path(name) for name in files]


def _python_environment() -> Literal["project", "shared"]:
    """Return the Python environment that the session's project selects.

    The value comes from `python.environment` in the merged configuration.
    `shared` means that project Python runs like `vis-agent python --shared`,
    with Vis shared packages and without the project's `.venv`. `project`, the
    default, means that the project's own environment applies. Outside Vis, the
    value is `project`.
    """
    value = _host.python_environment()
    return "shared" if value == "shared" else "project"


def _python_dependency_sync() -> Literal["auto", "never"]:
    """Return whether a tool may install the dependencies of the project.

    The value comes from `python.dependency_sync` in the merged configuration.
    `auto`, the default, means that a tool installs the dependencies before it
    starts project Python. `never` means that the environment is prepared and
    must not change: install nothing and use it as it is. Outside Vis, the
    value is `auto`.
    """
    value = _host.python_dependency_sync()
    return "never" if value == "never" else "auto"


@dataclass(frozen=True, slots=True)
class PythonRuntime:
    """Where the Vis that hosts this call keeps its Python.

    `launcher` is the command that runs this Vis again, from any directory. It
    is empty when the process has no Vis. `python_executable` and
    `uv_executable` are the bundled programs, or None when the host does not
    know them. `shared_packages` is the directory of the Vis shared packages.

    Build each command with `python()` or `uv()`. These go through the
    launcher, so the package index, the bytecode cache and the shared package
    workflow of Vis apply. A direct call of `uv_executable` does not apply them.
    """

    launcher: tuple[str, ...]
    python_executable: Path | None
    uv_executable: Path | None
    shared_packages: Path

    def python(self, *args: str, shared: bool = False) -> list[str]:
        """Return the command that runs Vis Python with `args`, like `vis-agent python`.

        With `shared=True`, Python sees the Vis shared packages and not the
        project's `.venv`, like `vis-agent python --shared`.
        """
        if not self.launcher:
            raise RuntimeError(
                "vis.python.runtime found no Vis in this process; install vis-agent "
                "or put it on PATH."
            )
        mode = ("--shared",) if shared else ()
        return [*self.launcher, "python", *mode, *args]

    def uv(self, *args: str, shared: bool = False) -> list[str]:
        """Return the command that runs the bundled uv with `args`, like `vis-agent python uv`."""
        return self.python("uv", *args, shared=shared)


def _python_runtime() -> PythonRuntime:
    """Return where the Vis that hosts this call keeps its Python.

    Use it to start project Python or uv. Do not search `PATH` for `vis-agent`
    and do not compute the Vis home: a native binary in a container, or a
    second installation, has another layout. Outside Vis, the launcher is
    `vis-agent` from `PATH`, and the shared packages follow
    `VIS_PYTHON_PACKAGES`, then `VIS_HOME`, then `~/.vis`.
    """
    found = _host.python_runtime()

    def path(name: str) -> Path | None:
        value = found.get(name)
        return Path(value) if value else None

    packages = path("shared_packages")
    if packages is None:
        raise RuntimeError("vis.python.runtime: the host named no shared packages.")
    return PythonRuntime(
        launcher=tuple(str(part) for part in found.get("launcher") or ()),
        python_executable=path("python_executable"),
        uv_executable=path("uv_executable"),
        shared_packages=packages,
    )


def _notify(
    text: object,
    level: str = "info",
    *,
    title: str | None = None,
    duration_ms: int | None = None,
    notice_id: str | None = None,
    scope: str | None = None,
) -> None:
    """Show one toast in the terminal and the Companion app.

    `level` is `info`, `success`, `warn` or `error`. `title` adds one bold line
    of at most 120 characters. `duration_ms`, from 1000 to 60000, sets how long
    the toast shows on screen; without it, the client chooses by level. A later
    call with the same `notice_id` replaces the toast, for example "Deploying"
    with "Deployed". `scope="session"` shows the toast only in the session of
    the call. When no client shows that session, the toast waits until a client
    opens it. `scope="global"` shows it now in every open session. Without a
    scope, a call for a session is a session toast, else a global toast. A
    value outside these bounds raises an error.
    """
    _host.notify(
        str(text),
        str(level),
        None if title is None else str(title),
        None if duration_ms is None else int(duration_ms),
        None if notice_id is None else str(notice_id),
        None if scope is None else str(scope),
    )


@dataclass(frozen=True, slots=True)
class Signal:
    """One signal of `vis.bus`, as a subscriber gets it.

    Attributes:
        topic: The topic that the publisher gave, for example `board.changed`.
        data: The JSON data that the publisher gave, as `json.loads` reads it.
            Each handler gets its own copy.
        scope: `global` or `session`, as the publisher gave it.
        published_at_ms: When Vis took the signal, in Unix milliseconds.
    """

    topic: str
    data: Any
    scope: str
    published_at_ms: int


class Subscription:
    """One subscription of `vis.bus.subscribe`. `close()` ends it.

    A `with` block closes the subscription at its end.
    """

    __slots__ = ("id", "pattern")

    def __init__(self, subscription_id: str, pattern: str) -> None:
        self.id: str = subscription_id
        self.pattern: str = pattern

    def close(self) -> bool:
        """End the subscription. Return False when it was already closed.

        A delivery that runs now ends, and no other delivery starts.
        """
        return bool(_host.bus_unsubscribe(self.id))

    def __enter__(self) -> Subscription:
        """Return this subscription for a `with` block."""
        return self

    def __exit__(self, *_exc: object) -> None:
        """Close the subscription at the end of the `with` block."""
        self.close()

    def __repr__(self) -> str:
        return f"<vis.bus subscription {self.pattern!r}>"


def _bus_name(kind: str, text: Any) -> str:
    """`text` when it is a valid `kind` of the contract: a topic or a pattern."""
    from blockether.vis import _contracts

    rule = _contracts.definition("gateway", f"bus_{kind}")
    if (
        not isinstance(text, str)
        or len(text) > rule["maxLength"]
        or not re.fullmatch(rule["pattern"], text)
    ):
        raise ValueError(f"vis.bus: {kind} {text!r} is not valid")
    return text


def _bus_scope(scope: Any) -> str:
    """`scope` when it is a scope of the contract that this callback can use."""
    from blockether.vis import _contracts

    if scope not in _contracts.definition("gateway", "bus_scope")["enum"]:
        raise ValueError(
            f"vis.bus: scope {scope!r} is not valid: use 'global' or 'session'"
        )
    if scope == "session" and not _host.bound_session():
        raise ValueError(
            "vis.bus: scope 'session' needs a session, and this callback has no session"
        )
    return scope


def _require_sync(callback: object, name: str) -> None:
    call = inspect.getattr_static(type(callback), "__call__", None)
    if not callable(callback) or any(
        inspect.iscoroutinefunction(fn) or inspect.isasyncgenfunction(fn)
        for fn in (callback, call)
    ):
        raise TypeError(f"{name} needs a synchronous function")


def _call_sync(
    callback: Callable[..., _SyncResult], name: str, *args: object
) -> _SyncResult:
    result = callback(*args)
    if inspect.isawaitable(result):
        if inspect.iscoroutine(result):
            result.close()
        raise TypeError(f"{name} returned an awaitable")
    return result


class Bus:
    """Signals between the processes of one Vis gateway, as `vis.bus`.

    Each extension has its own topics: a subscriber gets only the signals that its
    own extension publishes. The tools of each session and the global app of an
    extension run in different processes, so a tool can tell the app about a
    change without files or polls. A topic is words of a-z, 0-9, `_` and `-`,
    joined with `.`, for example `board.issue.moved`.

    A signal has a scope. `global` signals go to each subscriber of the
    extension, in all sessions and in the global app. `session` signals go only to
    the subscribers in the session of the publisher. Topics that start with `vis.`
    are the signals of Vis, such as `vis.session.deleted`: subscribe to them with a
    pattern that starts with `vis.`. Only Vis publishes them.

    Signals stay in memory: a subscriber gets only the signals that come after its
    subscription. Each subscriber gets its signals in publish order, on a thread
    of Vis, and a slow subscriber never blocks the publisher. A handler runs only
    when no other callback of its extension process runs. So do not wait in a
    callback for a signal that the same process handles. Publish and subscribe in
    an extension callback, such as a tool or the open hook of an app, not at
    import and not in a thread that the extension started.

    Outside Vis, the bus delivers in the same way, in one process without a
    session. No callback holds that process, so a handler can run while your code
    continues. To check the work of a handler, wait for it, for example with
    `threading.Event`.
    """

    def publish(self, topic: str, data: Any = None, *, scope: str = "global") -> int:
        """Give `data` to each subscriber that gets `topic` in `scope`.

        `data` is JSON data of at most 64 KiB. Return how many subscriptions get
        the signal.

        Raises:
            ValueError: The topic or the scope is not valid, the topic starts with
                `vis.`, the scope is `session` in a callback without a session,
                or the data is too large.
            TypeError: The data is not JSON data.
        """
        from blockether.vis import _contracts

        _bus_name("topic", topic)
        if topic.split(".", 1)[0] == "vis":
            raise ValueError(
                f"vis.bus: only Vis publishes a topic that starts with 'vis.': {topic!r}"
            )
        _bus_scope(scope)
        text = json.dumps(data, ensure_ascii=False, allow_nan=False)
        limit = _contracts.definition("gateway", "bus_data_bytes")["maximum"]
        if len(text.encode("utf-8")) > limit:
            raise ValueError(
                f"vis.bus: the data of a signal is larger than {limit} bytes of JSON"
            )
        return int(_host.bus_publish(topic, text, scope))

    def subscribe(
        self,
        pattern: str,
        handler: Callable[[Signal], Any],
        *,
        scope: str | None = None,
    ) -> Subscription:
        """Call `handler` with each later `Signal` whose topic matches `pattern`.

        A pattern is a topic in which `*` takes the place of one word. A last
        word `#` takes the place of zero or more words: `board.#` matches `board`,
        `board.changed` and `board.issue.moved`. Without `scope`, the subscriber
        gets the global signals and the session signals of its own session. With
        `scope`, it gets only the signals of that scope. An error of `handler` goes
        to the Vis log, and later signals still come. The subscription ends at
        `close()`, or when the extension reloads. Subscribe in the callback that
        needs the signals, such as the open hook of an app, not at import: each
        Vis process that loads the extension runs its imports.

        Raises:
            ValueError: The pattern or the scope is not valid, or the scope is
                `session` in a callback without a session.
            TypeError: `handler` is not a function.
        """
        _bus_name("pattern", pattern)
        if scope is not None:
            _bus_scope(scope)
        _require_sync(handler, "vis.bus.subscribe")

        def deliver(signal: _SignalWire) -> None:
            # Both hosts give the JSON text of the publisher, so each handler reads
            # its own copy of the data, with the key order and the numbers of the
            # publisher.
            _call_sync(
                handler,
                "vis.bus.subscribe handler",
                Signal(
                    str(signal["topic"]),
                    json.loads(signal["data_json"]),
                    str(signal["scope"]),
                    int(signal["published_at_ms"]),
                ),
            )

        subscription_id = _host.bus_subscribe(pattern, deliver, scope)
        return Subscription(str(subscription_id), pattern)


bus: Final = Bus()


def _write_private_file(path: str | PathLike[str], text: str) -> None:
    """Replace `path` with `text` in one atomic step, readable only by its owner.

    A failure keeps the previous file. A symbolic link writes the file it names.
    Missing parent directories are created owner-only.
    """
    target = Path(path)
    if target.is_symlink():
        target = target.resolve(strict=True)
    for directory in reversed([d for d in target.parents if not d.exists()]):
        directory.mkdir(mode=0o700)
    tmp = target.with_name(f".{target.name}.tmp-{os.urandom(8).hex()}")
    fd = os.open(tmp, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as handle:
            handle.write(text)
            handle.flush()
            os.fsync(handle.fileno())
        os.replace(tmp, target)
    except BaseException:
        tmp.unlink(missing_ok=True)
        raise


_SHELL_UNSET = object()


def _shell_options(
    command: object, options: dict[str, object], *, jailed: bool = False
) -> dict[str, object]:
    if "op" in options and options["op"] != "attach":
        raise ValueError(
            f"Unknown shell op {options['op']!r}; use 'attach' or omit op."
        )
    attach = "op" in options
    allowed = {"op", "id"} if attach else {"cwd", "id", "env", "stdin"}
    if jailed and not attach:
        allowed |= {"allow_read_write", "unix_connect"}
    for key, value in options.items():
        if key not in allowed:
            raise TypeError(f"Unknown shell option {key!r}.")
        if key in {"cwd", "id"} and value is not None and not isinstance(value, str):
            raise TypeError(f"shell `{key}` must be a string.")
        if key == "env" and value is not None and not isinstance(value, dict):
            raise TypeError("shell `env` must be a dict.")
        if key == "stdin" and value not in (None, "null", "tty"):
            raise ValueError('shell `stdin` must be "tty" or "null".')
        if key in {"allow_read_write", "unix_connect"} and value is not None:
            paths = [value] if isinstance(value, str) else value
            if not isinstance(paths, (list, tuple)) or not all(
                isinstance(path, str) and path.strip() for path in paths
            ):
                raise TypeError(f"shell `{key}` must contain non-blank path strings.")
    if attach:
        if command is not _SHELL_UNSET:
            raise TypeError('shell op "attach" takes no command.')
        shell_id = cast(str, options.get("id") or "")
        if not shell_id.strip():
            raise TypeError('shell op "attach" requires a non-blank id.')
    else:
        if not isinstance(command, str):
            raise TypeError("shell requires a string command.")
        if not command.strip():
            raise ValueError("shell needs a non-blank command.")
        options = {"command": command, **options}
    return options


# The words of a log read that mean another word. The engine reads the same words.
_SHELL_LOG_ALIASES = {
    "n": "lines",
    "tail": "lines",
    "start": "offset",
    "bytes": "limit",
}
_SHELL_LOG_PAGE_CAP = 10
# The text reads that a log page answers from its `out` text.
_SHELL_LOG_TEXT_READS = frozenset(
    (
        "count",
        "endswith",
        "find",
        "index",
        "lower",
        "lstrip",
        "partition",
        "removeprefix",
        "removesuffix",
        "replace",
        "rfind",
        "rindex",
        "rpartition",
        "rsplit",
        "rstrip",
        "split",
        "splitlines",
        "startswith",
        "strip",
        "upper",
    )
)


def _shell_name_tip(names: Iterable[object], wanted: str) -> str:
    # A near name contains the wrong name or is a part of it.
    low = wanted.lower()
    near = [
        name
        for name in names
        if isinstance(name, str) and (low in name.lower() or name.lower() in low)
    ]
    if not near:
        return ""
    return " Did you mean " + " / ".join(repr(name) for name in near) + "?"


class ShellLogs:
    """The log reader of a shell handle.

    A call reads one page. A text method, a key or a slice reads the current log.
    """

    __slots__ = ("_shell",)

    def __init__(self, shell: ShellResult) -> None:
        self._shell = shell

    def __call__(
        self,
        offset: int | None = None,
        lines: int | None = None,
        limit: int | None = None,
        **aliases: int | None,
    ) -> ShellResult:
        """Read one log page.

        Omit `offset` to read the end. Use `offset=0` to start at the beginning,
        a positive offset for a byte position, or a negative offset to read that
        number of lines from the end. `lines` sets the line window; a negative
        value reads toward the beginning. `limit` sets the byte limit.
        """
        return self._shell._vis_logs(offset, lines, limit, **aliases)

    def __getattr__(self, name: str) -> Callable[..., object]:
        if name in _SHELL_LOG_TEXT_READS:
            return getattr(self()["out"], name)
        raise AttributeError(
            f"'{type(self).__name__}' object has no attribute '{name}'"
        )

    def __getitem__(self, key: str | slice) -> Any:
        """Read one page from the end of the log. Return the named field, or a slice of the output text for a slice key."""
        return self()[key]


class ShellResult(dict[str, JSONValue]):
    """Shell fields and a log reader bound to the process that produced them."""

    _vis_logs_spec: dict[str, Any] | None = None

    def __init__(
        self,
        raw: Mapping[str, JSONValue],
        read_logs: Callable[[Mapping[str, int]], Mapping[str, JSONValue]],
    ) -> None:
        super().__init__(raw)
        self._vis_read_logs = read_logs

    def _vis_is_log_page(self) -> bool:
        return dict.get(self, "stage") == "logs"

    def _vis_keys_text(self, empty: str) -> str:
        return ", ".join(repr(key) for key in self) or empty

    def __missing__(self, key: object) -> Never:
        if not isinstance(key, str):
            raise KeyError(
                f"cannot index this shell result with {key!r}: a dict is not "
                "sliceable or positional — use list(d), d.items(), or a string key. "
                f"Keys: {self._vis_keys_text('(no keys)')}"
            )
        # The runtime handle names a result by its tool. Use the same names, so that
        # the two handles say the same words.
        stage = dict.get(self, "stage")
        tool = "shell" if stage in (None, "run", "background") else f"_shell_{stage}"
        raise KeyError(
            f"{key!r} is not a key of {tool!r} result. "
            f"Keys: {self._vis_keys_text('(no keys)')}.{_shell_name_tip(self, key)} "
            "Read the keys it returned instead of guessing another name; use "
            ".get(k, default) when the field is optional."
        )

    def __getitem__(self, key: str | slice) -> Any:
        """Return one field. On a log page, a slice reads the text of the page."""
        if isinstance(key, slice) and self._vis_is_log_page():
            return dict.__getitem__(self, "out")[key]
        return dict.__getitem__(self, key)

    def __getattr__(self, name: str) -> Any:
        # A private name is not a field: copy and pickle look for such names.
        if name.startswith("_"):
            raise AttributeError(name)
        if name in _SHELL_LOG_TEXT_READS and self._vis_is_log_page():
            out = dict.get(self, "out")
            if isinstance(out, str):
                return getattr(out, name)
        if name in self:
            return dict.__getitem__(self, name)
        fields = [
            key
            for key in self
            if isinstance(key, str) and key.isidentifier() and not hasattr(dict, key)
        ]
        example = "exit" if "exit" in fields else next(iter(fields), None)
        example = f"r[{example!r}] is r.{example}" if example else "r[key] is r.key"
        raise AttributeError(
            f"{name!r} is not a field of this shell result. A field answers by key, "
            f"and by attribute when no dict method has its name: {example}. "
            f"Keys: {self._vis_keys_text('(none)')}."
            f"{_shell_name_tip(self, name)}"
        )

    def _vis_log_text_concat(
        self, other: object, is_reversed: bool
    ) -> str | NotImplementedType:
        if not self._vis_is_log_page() or not isinstance(other, str):
            return NotImplemented
        out = dict.__getitem__(self, "out")
        return other + out if is_reversed else out + other

    def __add__(self, other: object) -> str | NotImplementedType:
        return self._vis_log_text_concat(other, False)

    def __radd__(self, other: object) -> str | NotImplementedType:
        return self._vis_log_text_concat(other, True)

    @property
    def logs(self) -> ShellLogs:
        """Return a callable that reads one page of the process log.

        Call it as `logs(offset=None, lines=None, limit=None)`;
        `ShellLogs.__call__` gives the rules.
        """
        return ShellLogs(self)

    def _vis_log_page(self, spec: Mapping[str, int]) -> ShellResult:
        page = ShellResult(self._vis_read_logs(spec), self._vis_read_logs)
        page._vis_logs_spec = dict(spec)
        return page

    def _vis_log_spec(self) -> dict[str, int]:
        spec = self._vis_logs_spec
        if spec is None:
            raise RuntimeError(
                "shell log paging starts on a log page; call "
                "sh.logs(0, lines=100) first."
            )
        return spec

    def _vis_logs(
        self,
        offset: int | None = None,
        lines: int | None = None,
        limit: int | None = None,
        **aliases: int | None,
    ) -> ShellResult:
        # A NEGATIVE offset reads the last n LINES; a positive one is a byte cursor.
        # `lines` is the line window: the last n lines without an offset, the next
        # n lines from an offset, and the n lines above the offset when negative.
        named = {"offset": offset, "lines": lines, "limit": limit}
        for key, value in aliases.items():
            canonical = _SHELL_LOG_ALIASES.get(key)
            if canonical is None:
                raise TypeError(
                    f"logs: no keyword '{key}'. Keywords: offset, lines, limit "
                    "(n/tail mean lines, start means offset)."
                )
            if named[canonical] is not None:
                raise TypeError(f"logs: {canonical} named twice, as '{key}' too.")
            named[canonical] = value
        return self._vis_log_page(
            {key: value for key, value in named.items() if value is not None}
        )

    def __next__(self) -> ShellResult:
        """Read the next page in the current paging direction. Start with a page from `logs()`.

        Raise StopIteration when paging cannot continue. On a result that is not
        a log page, raise RuntimeError.
        """
        spec = self._vis_log_spec()
        lines = spec.get("lines")
        if lines is not None and int(lines) < 0:
            cursor = cast("int | None", self.get("offset"))
            if cursor is None or int(cursor) <= 0 or cursor == spec.get("offset"):
                raise StopIteration
        else:
            if self.get("is_eof"):
                raise StopIteration
            cursor = cast("int | None", self.get("next_offset"))
            if cursor is None or cursor in (self.get("offset"), spec.get("offset")):
                raise StopIteration
        return self._vis_log_page(dict(spec, offset=int(cursor)))

    def pages(self, max_pages: int | None = None) -> Iterator[ShellResult]:
        """Yield this log page, then follow its paging direction.

        Yield this page even when `max_pages` is zero or negative. The default
        limit is 10 pages, with this page included. On a result that is not a
        log page, raise RuntimeError.
        """
        self._vis_log_spec()
        cap = _SHELL_LOG_PAGE_CAP if max_pages is None else int(max_pages)
        page = self
        seen = 0
        while page is not None:
            yield page
            seen += 1
            if seen >= cap:
                break
            page = next(page, None)


class ShellFuture(HostFuture[ShellResult]):
    """The Future for a shell process owned by the host."""

    _kind: Literal["shell"] = "shell"

    def __init__(
        self,
        descriptor: _LocalShellDescriptor | _SessionShellDescriptor,
        call: _ShellTaskCall,
        *,
        is_tool: bool = False,
    ) -> None:
        super().__init__()
        self._vis_is_tool = is_tool
        self._vis_call = call
        self._vis_token = descriptor["token"]
        self._vis_cancel_on_await = not descriptor["snapshot"].get(
            "already_running", False
        )
        snapshot = descriptor["snapshot"]
        if snapshot.get("status") == "running":
            snapshot = {
                key: value
                for key, value in snapshot.items()
                if key not in {"timed_out", "timeout_secs"}
            }
        self._vis_snapshot = self._result_from(snapshot)
        from blockether.vis.engine._task_observer import _admit, _observe_door

        try:
            if session_id := descriptor.get("session_id"):
                self._task_id = cast("_SessionShellDescriptor", descriptor)["id"]

                def admit() -> list[ShellFuture]:
                    # A fast shell can exit between start and registration in
                    # an already open session observer. Repair that gap once.
                    self._observe_outcome(self._op("await", timeout_ms=0))
                    return [self]

                _admit(_host_layer().extension_sessions.handle(session_id), admit)
            else:
                _observe_door(
                    call, self._batch, self, (self._vis_token, {"read": True})
                )
        except RuntimeError:
            self.cancel()
            raise

    @overload
    def _op(self, op: Literal["await"], **options: JSONValue) -> _ShellOutcome: ...
    @overload
    def _op(self, op: Literal["cancel"], **options: JSONValue) -> bool: ...
    @overload
    def _op(
        self, op: Literal["snapshot", "send", "logs"], **options: JSONValue
    ) -> Mapping[str, JSONValue]: ...

    def _op(
        self,
        op: Literal["await", "cancel", "snapshot", "send", "logs"],
        **options: JSONValue,
    ) -> _ShellOutcome | Mapping[str, JSONValue] | bool:
        return self._vis_call(self._vis_token, op, options)

    def _result_from(self, value: Mapping[str, JSONValue]) -> ShellResult:
        if self._vis_is_tool:
            value = {"op": "shell", **value}
        return ShellResult(value, self._read_logs)

    def _read_logs(self, spec: Mapping[str, int]) -> Mapping[str, JSONValue]:
        return self._op("logs", **spec)

    @property
    def logs(self) -> ShellLogs:
        """Return the log reader of the process."""
        return self._vis_snapshot.logs

    def type(self, text: str, is_enter: bool = True) -> Self:
        """Send `text` to the input of a process that started with `stdin="tty"`. Return this future.

        With `is_enter=True`, the default, Enter follows the text.
        """
        if not isinstance(text, str):
            raise TypeError("shell `text` must be a string.")
        if not isinstance(is_enter, bool):
            raise TypeError("shell `is_enter` must be a bool.")
        self._op("send", text=text, is_enter=is_enter)
        return self

    def _read_snapshot(self) -> ShellResult:
        if self.done() and not self.cancelled() and self.exception() is None:
            return self.result()
        return self._vis_snapshot

    def snapshot(self) -> ShellResult:
        """Read the current process state without waiting for it to exit."""
        if self.done():
            return self._read_snapshot()
        value = self._op("snapshot")
        if self._vis_snapshot.get("already_running") and value["status"] == "running":
            value = {**value, "already_running": True}
        return self._result_from(value)

    def __getitem__(self, key: str) -> Any:
        """Return a field of the most recent result that the future received. Raise KeyError when it is absent.

        Use `snapshot()` to read the current process state.
        """
        return self._read_snapshot()[key]

    def get(self, key: str, default: object = None) -> Any:
        """Return a field of the most recent result that the future received, or `default` when it is absent.

        Use `snapshot()` to read the current process state.
        """
        return self._read_snapshot().get(key, default)

    def __getattr__(self, name: str) -> Any:
        if name == "wait":
            raise AttributeError(
                "Use await asyncio.wait([task], timeout=seconds), "
                "or concurrent.futures.wait([task], timeout=seconds) in a plain def. "
                "Then read the fields on task."
            )
        if name.startswith("_"):
            raise AttributeError(name)
        return getattr(self._read_snapshot(), name)

    def running(self) -> bool:
        """Return True until the future completes."""
        return not self.done()

    def cancel(self, msg: object = None) -> bool:
        """Ask the host to stop the process. Return True when the host accepts the request.

        Return False when the future is done or the host refuses the request.
        """
        if self.done():
            return False
        return bool(self._op("cancel"))

    def _batch(self, requests: _ShellBatch) -> list[_ShellOutcome]:
        return self._vis_call(None, "_task_await_batch", requests)

    def _decode_outcome(self, answer: _ShellOutcome) -> _ShellSettlement:
        state = answer["state"]
        if state == "running":
            return state, None
        if "snapshot" in answer:
            self._vis_snapshot = self._result_from(answer["snapshot"])
        if answer["state"] == "done":
            return answer["state"], self._result_from(answer["value"])
        if state == "cancelled":
            return state, None
        message = answer.get("error") or answer.get("message")
        return "failed", (
            message
            if isinstance(message, Exception)
            else RuntimeError(message or f"Shell Task is {state}.")
        )

    def _settlement(
        self,
    ) -> _ShellSettlement:
        return self._decode_outcome(self._op("await", timeout_ms=0))

    def _settle_cancelled(self) -> None:
        super().cancel()

    def _observe_outcome(self, answer: _ShellOutcome) -> None:
        try:
            outcome = self._decode_outcome(answer)
        except Exception as error:
            self.set_exception(error)
        else:
            if outcome[0] == "done":
                self.set_result(outcome[1])
            elif outcome[0] == "cancelled":
                self._settle_cancelled()
            elif outcome[0] == "failed":
                self.set_exception(outcome[1])


def _shell_answer(
    raw: Mapping[str, _LocalShellDescriptor | _SessionShellDescriptor],
    *,
    is_tool: bool = False,
) -> ShellFuture:
    descriptor = raw.get("__vis_shell_task__")
    if descriptor is None:
        raise RuntimeError("Shell start did not return a process Task.")
    # The host dispatches by operation, including the batch call with a sequence.
    call = cast("_ShellTaskCall", _host.shell_task)
    return ShellFuture(descriptor, call, is_tool=is_tool)


def _shell(command: object = _SHELL_UNSET, **options: object) -> ShellFuture:
    """Start a command and return a ShellFuture, or attach by live id.

    Use `shell("ls", cwd="src")` or `shell(op="attach", id="build")`.
    Use `snapshot()` for current process state, `logs()` to read output, and
    `type()` to send input. The Future's fields give the start or final result.
    Use `await sh` for the final ShellResult. Use `asyncio.wait` or
    `concurrent.futures.wait` to wait for a limit without cancelling the process.
    """
    return _shell_answer(_host.shell(_shell_options(command, options)))


def _jailed_shell(command: object = _SHELL_UNSET, **options: object) -> ShellFuture:
    """Start a jailed command. It also accepts `allow_read_write` and `unix_connect`."""
    return _shell_answer(
        _host.jailed_shell(_shell_options(command, options, jailed=True))
    )


class _Fs:
    """Read and change files from an extension that runs in Vis.

    This API is not available in the model sandbox or outside Vis.
    """

    # The extension's own filesystem, performed by the RUNTIME in C.
    #
    # Under a jail the interpreter confines Python to the session's roots, and the
    # files an extension owns are not the project's - `~/.config/gh`, a cache, a
    # checkout it maintains. `open()` is refused there; these are not, because the
    # bytes move in C where the audit hook does not stand. It is the filesystem
    # counterpart of `shell`: a capability an extension was GIVEN, not a policy the
    # session inherits.
    #
    # The model's sandbox cannot borrow it. The runtime asks WHAT IT WAS ASKED TO
    # RUN, which no Python can forge - taking another session's globals out of
    # `sys.modules` and `exec`ing into them, which defeats any check made on the
    # calling frame, changes nothing here.
    #
    # `read` answers bytes; `read_text` decodes. `write` takes str or bytes.

    @staticmethod
    def _door() -> _FsDoor:
        # Only the engine's sandbox provides this module.
        import _vis_fs  # pyright: ignore[reportMissingImports]

        return cast("_FsDoor", _vis_fs)

    @staticmethod
    def read(path: str | PathLike[str]) -> bytes:
        """Return the bytes of a file."""
        return _Fs._door().read(str(path))

    @staticmethod
    def read_text(path: str | PathLike[str], encoding: str = "utf-8") -> str:
        """Return the text of a file, decoded with `encoding`."""
        return _Fs._door().read(str(path)).decode(encoding)

    @staticmethod
    def write(
        path: str | PathLike[str], data: str | bytes, append: bool = False
    ) -> int:
        """Write bytes or UTF-8 text to a file. Return the number of bytes written.

        Replace the contents, or add to the end when `append` is True.
        """
        return _Fs._door().write(str(path), data, bool(append))

    @staticmethod
    def list(path: str | PathLike[str]) -> builtins.list[str]:
        """Return the names of the directory entries in no specified order."""
        return _Fs._door().list(str(path))

    @staticmethod
    def copy(src: str | PathLike[str], dst: str | PathLike[str]) -> int:
        """Copy the file `src` to `dst` and return the number of bytes copied."""
        return _Fs._door().copy(str(src), str(dst))

    @staticmethod
    def move(src: str | PathLike[str], dst: str | PathLike[str]) -> None:
        """Move `src` to `dst` and return None. The move is atomic only on one filesystem."""
        return _Fs._door().move(str(src), str(dst))

    @staticmethod
    def remove(path: str | PathLike[str]) -> bool:
        """Remove a file or an empty directory. Return True when something was removed."""
        return bool(_Fs._door().remove(str(path)))

    @staticmethod
    def mkdir(path: str | PathLike[str]) -> bool:
        """Create a directory and its parents. Return True when this call creates a directory."""
        return bool(_Fs._door().mkdir(str(path)))

    @staticmethod
    def stat(path: str | PathLike[str]) -> dict[str, Any] | None:
        """Return the kind, the size in bytes and the modification time, or None when unreadable.

        The dict keys are `kind`, `size` and `mtime`. `mtime` is in seconds
        since the Unix epoch.
        """
        return _Fs._door().stat(str(path))

    @staticmethod
    def exists(path: str | PathLike[str]) -> bool:
        """Return True when `stat(path)` returns metadata."""
        return _Fs._door().stat(str(path)) is not None


fs: Final = _Fs()


_AnswerDefault = TypeVar("_AnswerDefault")


class Answer:
    """The result of `vis.views.ask(...)`. Test it for truth to see if the form was submitted.

    After a submission, `values` has one key for each field. A password or one-time
    code with a value holds a `vis-secret:` handle, not plaintext. When the form was
    not submitted, `values` can be empty.
    """

    def __init__(self, raw: _AnswerWire | None) -> None:
        raw = raw or {}
        self.is_submitted: bool = bool(raw.get("is_submitted"))
        self.reason: str = str(raw.get("reason") or "cancelled")
        self.request_id: str | None = raw.get("request_id")
        self.values: dict[str, JSONValue] = dict(raw.get("values") or {})

    def __bool__(self) -> bool:
        """Return True when the form was submitted."""
        return self.is_submitted

    def __contains__(self, name: object) -> bool:
        """Return True when the answer has a field with this name."""
        return str(name) in self.values

    def __getitem__(self, name: str) -> JSONValue:
        """Return the value of one field. Raise KeyError for an unknown name."""
        return self.values[str(name)]

    def get(
        self, name: str, default: _AnswerDefault | None = None
    ) -> JSONValue | _AnswerDefault:
        """Return the value of one field, or `default` when the value is None or absent."""
        v = self.values.get(str(name))
        return default if v is None else v

    def reveal(self, name: str) -> str | None:
        """Return the plaintext behind the handle of a password or otp field, or None.

        Use it only on the trusted side, and never log the result.
        """
        return _reveal(self.values.get(str(name)))

    def __repr__(self) -> str:
        return (
            f"Answer(is_submitted={self.is_submitted!r}, reason={self.reason!r}, "
            f"fields={sorted(self.values)!r})"
        )


def _validator_arity(fn: _Validator) -> Literal[1, 2] | None:
    # How a validator wants to be CALLED: 2 for (value, every value), 1 for the
    # value alone, and None when it can take neither. The shape is judged here,
    # at `vis.views.ask`, instead of blowing up in front of the human on submit - a
    # `lambda: None` is a bug in the extension, not a bad answer.
    import inspect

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
        _require_sync(c, "validate")
        if _validator_arity(c) is None:
            raise TypeError(
                "a validate function takes the value, or the value and "
                "every value - this one takes neither"
            )
    return list(checks)


@overload
def _live_validators(
    request: _LiveRequestWithNodes,
) -> tuple[_LiveRequestWithNodes, dict[str, list[_Validator]]]: ...


@overload
def _live_validators(
    request: _LiveRequest,
) -> tuple[_LiveRequest, dict[str, list[_Validator]]]: ...


def _live_validators(
    request: _LiveRequest,
) -> tuple[_LiveRequest, dict[str, list[_Validator]]]:
    # A live declaration without its `validate` functions, and those functions by
    # input id. A function is not JSON: the host learns only which inputs have one
    # and asks this process to judge them when the human submits.
    validators = {}

    def one(node: object) -> object:
        if not isinstance(node, Mapping):
            return node
        spec = dict(node)
        checks = spec.pop("validate", None)
        if checks is not None:
            node_id = str(spec.get("id") or spec.get("name") or "").strip()
            if not node_id:
                raise TypeError("an input with validate needs an id")
            validators[node_id] = _validator_list(checks)
        children = spec.get("children")
        if isinstance(children, (list, tuple)):
            spec["children"] = [one(child) for child in children]
        return spec

    nodes = request.get("nodes") if isinstance(request, Mapping) else None
    if not isinstance(nodes, (list, tuple)):
        return request, validators
    cleaned = dict(request)
    cleaned["nodes"] = [one(node) for node in nodes]
    return cleaned, validators


def _verdict(
    check: _Validator, value: JSONValue, values: Mapping[str, JSONValue]
) -> str | None:
    # One validator verdict as a message, or None when the value is fine. The
    # wording is the host's: a raise must not accept the value it was meant to judge.
    try:
        if _validator_arity(check) == 2:
            verdict = _call_sync(check, "validate", value, dict(values))
        else:
            verdict = _call_sync(check, "validate", value)
    except Exception as error:
        _log.warning("vis: a validate function raised", exc_info=True)
        return f"could not be validated: {error}"
    if verdict is None or verdict is True:
        return None
    if verdict is False:
        return "is not valid"
    return str(verdict).strip() or None


def _judged(
    validators: Mapping[str, Sequence[_Validator]], values: Mapping[str, JSONValue]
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


def _field_specs(
    nodes: Sequence[Mapping[str, object]], validators: dict[str, list[_Validator]]
) -> list[dict[str, object]]:
    # Canonicalize a component TREE to snake_case string keys and pull the
    # `validate` callables out of it.
    #
    # A validator is a FUNCTION, and a function is not JSON, so it never leaves
    # this process: every field's callables are popped out of the spec and kept
    # in `validators` by field name. The host is told only HOW MANY each field
    # declared and is handed a callback it re-enters on the thread the human
    # submitted on. Layouts nest, so this walks the whole tree.
    if not isinstance(nodes, (list, tuple)) or not nodes:
        raise TypeError("a form needs a non-empty list of nodes")

    from blockether.vis import _contracts

    def one(f: object, path: str) -> dict[str, object]:
        if not isinstance(f, dict):
            raise TypeError("each node is a dict of snake_case string keys")
        spec = {str(k): v for k, v in f.items()}
        kind = spec.get("type")
        if complaint := _contracts.form_kind_error(kind, f"{path}/type"):
            raise ValueError(f"vis.views.ask() does not take {kind} nodes: {complaint}")
        checks = spec.pop("validate", None)
        if checks is not None:
            name = str(spec.get("name") or spec.get("id") or "").strip()
            if not name:
                raise TypeError("a field with validate needs a name")
            validators[name] = _validator_list(checks)
        children = spec.get("children")
        if isinstance(children, (list, tuple)):
            spec["children"] = [
                one(c, f"{path}/children/{i}") for i, c in enumerate(children)
            ]
        return spec

    return [one(f, f"/nodes/{i}") for i, f in enumerate(nodes)]


def _request_spec(
    title: object,
    nodes: Sequence[Mapping[str, object]],
    options: Mapping[str, JSONValue],
    validators: dict[str, list[_Validator]],
) -> dict[str, object]:
    # The request object the host receives. Dialog options first, then the title
    # and the component tree, so neither can be shadowed by an option key.
    request: dict[str, object] = {str(k): v for k, v in options.items()}
    request["title"] = str(title)
    request["nodes"] = _field_specs(nodes, validators)
    return request


def _ask(
    title: str, nodes: Sequence[Mapping[str, object]], **options: JSONValue
) -> Answer:
    """Ask for form values and return an Answer.

    `nodes` is a list of field dicts or `vis.ui` field builders. Use snake_case for
    field and option names, such as `is_required`, `max_length` and `timeout_ms`.
    Vis refuses a camelCase or kebab-case name and gives the correct spelling.

    Field keys: `name` (the key in `Answer.values`), `label`, `description`, `type`,
    `default`, `is_required`, `placeholder`, `options`, `min_length`, `max_length`,
    `validate`, and `min`, `max` and `step` for a `range` field. Field types:
    plaintext, password, multiline, select, toggle, checkbox, range, datetime and
    otp. Flex, grid, section and collapsible nodes arrange other nodes. They can
    nest and they give no values, so `values` stays one flat dict. Dialog and menu
    nodes are only for live views.

    `validate` is a function or a list of functions. Each function gets the value
    and, when it has a second parameter, the dict of the values. It returns None or
    True for a correct value, or an error message as a string. False means that the
    value is not correct. In Vis, the host runs the validators when the person
    submits the form, and it does not validate a blank value. A validator exception
    gives a field error. Outside Vis, the terminal validates each field when it
    reads it: the second argument has only the values read so far, and a validator
    exception can propagate.

    Dialog options: `description`, `submit_label`, `cancel_label`, `is_cancellable`
    and `timeout_ms`. In Vis, `timeout_ms` sets the deadline in milliseconds. The
    default is 300000. Use 0 to wait without a deadline. Outside Vis, the terminal
    does not use `timeout_ms`.

    A cancellation, a timeout or a request that Vis cannot deliver returns an Answer
    with `is_submitted=False`. Its `reason` gives the cause, such as "cancelled",
    "timeout" or "undeliverable". An automation run cannot ask the person, so it
    gets "undeliverable" at once. The dialog of a managed subagent shows in the
    session of its leader. An incorrect request or an interrupted call can raise an
    exception.

    Example:

        answer = vis.views.ask("Deploy", [
            vis.ui.select("env", ["staging", "prod"], label="Target", is_required=True),
            vis.ui.password("token", label="Deploy token"),
        ], timeout_ms=120000)
        if answer:
            env, token = answer["env"], answer.reveal("token")
    """
    import json

    validators = {}
    request = _request_spec(title, nodes, options, validators)

    def _run(name: str, index: int, value_json: str, values_json: str) -> str:
        # One validator, one value, one verdict. A raise is deliberately NOT
        # caught: the host turns it into 'could not be validated: …' rather than
        # accepting a value the extension refused to judge.
        check = validators[str(name)][int(index)]
        if _validator_arity(check) == 2:
            verdict = _call_sync(
                check, "validate", json.loads(value_json), json.loads(values_json)
            )
        else:
            verdict = _call_sync(check, "validate", json.loads(value_json))
        if verdict is None or verdict is True:
            return json.dumps(None)
        if verdict is False:
            return json.dumps(False)
        return json.dumps(verdict if isinstance(verdict, str) else str(verdict))

    answer_json = _host.request_input(
        json.dumps(request),
        json.dumps({k: len(v) for k, v in validators.items()}),
        _run,
    )
    return Answer(json.loads(answer_json))


# -- Form builders ------------------------------------------------------------
# One helper per node type: the type IS the function and the name is
# POSITIONAL, so a misspelled type is a NameError on the spot instead of a
# refused request, and every other key stays the snake_case spelling `ask`
# documents.
#
#   answer = vis.views.ask('Deploy', [
#       vis.ui.heading('Target'),
#       vis.ui.paragraph('Staging pages nobody.'),
#       vis.ui.flex(vis.ui.select('env', ['staging', 'prod'], label='Where',
#                                 is_required=True),
#                   vis.ui.slider('canary', min=0, max=100, step=5),
#                   direction='row'),
#       vis.ui.password('token', label='Deploy token', is_required=True),
#   ])
#
# A builder is a plain dict, so a form stays printable and can be assembled in a
# loop. Nothing here talks to the host: a builder shapes a dict, and `vis.views.ask`
# is what carries it to the engine that judges it.


def _node(type_name: str, name: str, spec: Mapping[str, object]) -> dict[str, Any]:
    node = {str(k): v for k, v in spec.items()}
    node["type"] = type_name
    node["name"] = str(name)
    return node


def _ui_plaintext(name: str, **spec: object) -> dict[str, Any]:
    """Return a single-line text field. The answer is a string or None."""
    _command_icon(spec.get("icon"))
    return _node("plaintext", name, spec)


def _ui_password(name: str, **spec: object) -> dict[str, Any]:
    """Return a masked password field. A nonblank answer is a `vis-secret:` handle.

    `reveal` the handle on the trusted side, and never log it. An optional field
    without a value can give None.
    """
    return _node("password", name, spec)


def _ui_multiline(name: str, **spec: object) -> dict[str, Any]:
    """Return a multiline text field. A text answer keeps its newlines.

    An optional field without a value can give None.
    """
    return _node("multiline", name, spec)


def _ui_select(
    name: str,
    options: Iterable[str | Mapping[str, JSONValue]],
    *,
    is_multiple: bool = False,
    **spec: object,
) -> dict[str, Any]:
    """Return a select field for one or more option values.

    The answer is one option value or None. With `is_multiple=True`, it is a list in
    option order.
    """
    spec["options"] = list(options)
    if is_multiple is not False:
        spec["is_multiple"] = is_multiple
    return _node("select", name, spec)


def _ui_checkbox(name: str, **spec: object) -> dict[str, Any]:
    """Return a checkbox field. The answer is a bool.

    In Vis, `is_required=True` means that the box must be ticked.
    """
    return _node("checkbox", name, spec)


def _ui_slider(name: str, **spec: object) -> dict[str, Any]:
    """Return a slider field. In Vis, the answer is a number.

    Set `min`, `max` and `step` to change the defaults of 0, 100 and 1. The wire
    type is `range`. Outside Vis, the answer can be None.
    """
    return _node("range", name, spec)


def _ui_datetime(
    name: str, mode: Literal["date", "time", "datetime"] | None = None, **spec: object
) -> dict[str, Any]:
    """Return a date, time or date-and-time field. The answer is text or None.

    The text has no time zone. Its form is `YYYY-MM-DD` for mode "date", `HH:MM` for
    "time" and `YYYY-MM-DDTHH:MM` for "datetime", the default. `min`, `max` and
    `default` use the same form.
    """
    if mode is not None:
        spec["mode"] = mode
    return _node("datetime", name, spec)


def _ui_otp(name: str, **spec: object) -> dict[str, Any]:
    """Return a one-time code field. In Vis, a nonblank answer is a `vis-secret:` handle.

    `min_length` and `max_length` set the permitted number of digits: 6 by default,
    12 at most. The code has only digits; Vis removes spaces and hyphens from the
    input. An optional code can give None.
    """
    return _node("otp", name, spec)


def _ui_option(value: str, label: str | None = None) -> dict[str, Any]:
    """Return one option of a select: the `value` of the answer and the `label` that shows.

    Without a label, the value shows.
    """
    return {"value": value} if label is None else {"value": value, "label": label}


def _command_icon(icon: object) -> object:
    if icon is not None:
        from blockether.vis import _contracts

        icons = _contracts.definition("view", "command_icon")["enum"]
        if icon not in icons:
            raise ValueError("icon must be one of " + ", ".join(icons))
    return icon


def _ui_toggle(
    name: str,
    options: Iterable[str | Mapping[str, JSONValue]],
    *,
    is_multiple: bool = False,
    **spec: object,
) -> dict[str, Any]:
    """Choose one option, or a list of options when ``is_multiple`` is true."""
    spec["options"] = [
        _toggle_option(one) if isinstance(one, str) else one for one in options
    ]
    for one in spec["options"]:
        if isinstance(one, dict):
            _command_icon(one.get("icon"))
    spec["is_multiple"] = is_multiple
    return _node("toggle", name, spec)


def _toggle_option(
    value: str, label: str | None = None, *, icon: str | None = None
) -> dict[str, Any]:
    """An option with a value and label. An icon replaces the visible label."""
    option: dict[str, object] = {
        "value": value,
        "label": value if label is None else label,
    }
    if icon is not None:
        option["icon"] = _command_icon(icon)
    return option


def _container(
    kind: str,
    children: Sequence[str | Mapping[str, object]],
    *,
    id: object = None,
    **spec: object,
) -> dict[str, Any]:
    if children and isinstance(children[0], str):
        if id is not None:
            raise TypeError(f"vis.ui.{kind}() takes an id once")
        first, *children = children
        id = cast(str, first)
    if not children:
        raise ValueError(
            f"vis.ui.{kind}() needs at least one node. Declare its first node "
            "and add more with view.add(node, after=id)."
        )
    node = {"type": kind, "children": list(children)}
    if id is not None:
        node["id"] = str(id)
    node.update({key: value for key, value in spec.items() if value is not None})
    return node


def _ui_flex(
    *children: str | Mapping[str, object],
    id: str | None = None,
    direction: Literal["row", "column"] = "column",
    is_wrapping: bool | None = None,
    gap: int | None = None,
    align: str | None = None,
    justify: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """Lay out children in a row or a column. A leading string names this layout.

    ``align`` sets the cross axis. In a row, ``justify`` sets the main axis,
    and ``is_wrapping`` starts a new line when the children do not fit.
    A child with ``is_growing=True`` takes free space along the main axis.
    """
    if direction == "column" and (is_wrapping is not None or justify is not None):
        raise ValueError("Only a row takes is_wrapping or justify.")
    return _container(
        "flex",
        children,
        id=id,
        direction=direction,
        is_wrapping=is_wrapping,
        gap=gap,
        align=align,
        justify=justify,
        is_growing=is_growing,
    )


def _ui_grid(
    *children: str | Mapping[str, object],
    id: str | None = None,
    columns: int | None = None,
    min_width: int | None = None,
    gap: int | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """Lay out children in equal columns. A leading string names this layout.

    ``columns`` caps the number of columns, and ``min_width`` sets the smallest
    width of each column. A narrow surface shows fewer columns.
    """
    return _container(
        "grid",
        children,
        id=id,
        columns=columns,
        min_width=min_width,
        gap=gap,
        is_growing=is_growing,
    )


def _ui_section(
    *children: str | Mapping[str, object],
    id: str | None = None,
    label: str | None = None,
    description: str | None = None,
    icon: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """Frame children with an optional label, description and icon.

    A leading string names this section.
    """
    return _container(
        "section",
        children,
        id=id,
        label=label,
        description=description,
        icon=_command_icon(icon),
        is_growing=is_growing,
    )


def _ui_card(node_id: str, title: str, **spec: JSONInput) -> dict[str, Any]:
    """A titled card with optional ``text``, ``tone`` and one ``meta`` line.

    With ``is_selectable=True`` the human can activate it like a button, and
    ``view[node_id].clicks`` counts the activations. ``reveals="key"`` names
    another app of the same owner: an activation also shows that app.
    """
    return _live_node("card", node_id, dict(spec, title=str(title)))


def _ui_heading(
    text: str,
    live_text: str | None = None,
    *,
    is_growing: bool | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Form heading, or live ``heading(id, text, level=1..6)``."""
    growth = {} if is_growing is None else {"is_growing": is_growing}
    if live_text is not None:
        return _live_node(
            "heading",
            text,
            dict(spec, **growth, text=str(live_text), level=spec.get("level", 2)),
        )
    if spec:
        raise TypeError("live heading options require both id and text")
    return {"type": "heading", "text": str(text), **growth}


def _ui_paragraph(
    text: str,
    live_text: str | None = None,
    *,
    is_growing: bool | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Form Markdown prose, or live ``paragraph(id, text)`` with inline Markdown."""
    growth = {} if is_growing is None else {"is_growing": is_growing}
    if live_text is not None:
        return _live_node("paragraph", text, dict(spec, **growth, text=str(live_text)))
    if spec:
        raise TypeError("live paragraph options require both id and text")
    return {"type": "paragraph", "text": str(text), **growth}


def _reveal(handle: object) -> str | None:
    """Return the plaintext behind a `vis-secret:` handle, or None for an unknown handle.

    A forgotten handle is unknown. Never log or return the plaintext.
    """
    if not handle:
        return None
    return _host.reveal_secret(str(handle))


def _forget(handle: object) -> bool:
    """Drop the plaintext behind a handle when you do not need it. Return True when it was known."""
    if not handle:
        return False
    return bool(_host.forget_secret(str(handle)))


# -- Attachments ----------------------------------------------------------------
# ONE implementation of the five attachment verbs. It serves `vis.attachments.create` of an
# extension, the `attach` of `py3` and the host outside Vis. Only
# the host door differs. The engine owns each rule that needs the bytes: the media
# type, the kind, the size limit and the audience of a document.

_ATTACH_AUDIENCES = ("both", "user", "model")

_ATTACH_KEYWORDS = ("source", "filename", "kind", "media_type", "label", "audience")

# A near-miss keyword folds onto the keyword that it means, so the call does not
# fail. The same idea named twice is refused: that is two answers to one question.
_ATTACH_ALIASES = {
    "name": "filename",
    "file_name": "filename",
    "fname": "filename",
    "path": "source",
    "file": "source",
    "src": "source",
    "title": "label",
    "caption": "label",
    "description": "label",
    "alt": "label",
    "mime": "media_type",
    "mime_type": "media_type",
    "content_type": "media_type",
    "type": "kind",
}

# Pillow encoders by filename suffix. Each other suffix gives a lossless PNG.
_PIL_FORMATS = {
    ".png": "PNG",
    ".jpg": "JPEG",
    ".jpeg": "JPEG",
    ".gif": "GIF",
    ".bmp": "BMP",
    ".webp": "WEBP",
    ".tif": "TIFF",
    ".tiff": "TIFF",
}


def _attachment_row(row: Mapping[str, JSONValue]) -> dict[str, Any]:
    # The engine sends kebab-case keys; each verb returns snake_case keys.
    return {str(k).replace("-", "_"): v for k, v in dict(row).items()}


@overload
def _attachment_json(
    payload: str, verb: Literal["attach", "get_attachment"]
) -> dict[str, JSONValue]: ...


@overload
def _attachment_json(
    payload: str, verb: Literal["list_attachments"]
) -> list[dict[str, JSONValue]]: ...


def _attachment_json(
    payload: str, verb: str
) -> dict[str, JSONValue] | list[dict[str, JSONValue]]:
    # The host answers JSON text. Name any other answer: a bare JSONDecodeError
    # points at the line of the caller.
    text = str(payload)
    try:
        return json.loads(text)
    except ValueError as error:
        raise RuntimeError(
            f"{verb}: the host answered {type(payload).__name__}, not JSON "
            f"({error}): {text[:200]!r}"
        ) from error


def _attachment_caption(label: object) -> str | None:
    # A caption is exactly one line: a line break breaks the transcript fence.
    text = " ".join(str(label).split()) if label is not None else ""
    return text or None


def _attachment_audience(audience: str | None) -> str:
    text = str(audience if audience is not None else "both").strip().lower()
    if text not in _ATTACH_AUDIENCES:
        raise ValueError(
            f"attach: audience must be 'both', 'user' or 'model', got {audience!r}"
        )
    return text


def _attachment_keywords(
    given: dict[str, _AttachmentSource | None],
    aliases: Mapping[str, _AttachmentSource | None],
) -> dict[str, _AttachmentSource | None]:
    """Fold each alias of `aliases` into `given`, the map of the main keywords."""
    for spelled in sorted(aliases):
        canonical = _ATTACH_ALIASES.get(spelled)
        if canonical is None:
            raise TypeError(
                f"attach: no keyword '{spelled}'. Keywords: "
                + ", ".join(_ATTACH_KEYWORDS)
                + "."
            )
        if given[canonical] is not None:
            raise TypeError(
                f"attach: {canonical} named twice, as '{spelled}' and as "
                f"'{canonical}' - pass one."
            )
        given[canonical] = aliases[spelled]
    return given


def _image_bytes(image: AttachmentImage, name: str) -> bytes:
    # The filename chooses the encoder. JPEG has no alpha channel, so a mode that
    # its encoder refuses becomes RGB first.
    encoder = _PIL_FORMATS.get(os.path.splitext(name)[1].lower(), "PNG")
    if encoder == "JPEG" and str(getattr(image, "mode", "")) not in ("RGB", "L"):
        image = image.convert("RGB")
    buffer = io.BytesIO()
    image.save(buffer, format=encoder)
    return buffer.getvalue()


def _attachment_source(
    source: _AttachmentSource, filename: str | None, door: Host
) -> tuple[bytes | None, str, str | None, int]:
    """Read `source` for `attach`. Return `(data, name, path, size)`.

    `data` is None for a file larger than `door.attachment_limit()` bytes. Such a
    file is not read: the host keeps a reference to `path`.
    """
    if isinstance(source, (bytes, bytearray, memoryview)):
        data, name = bytes(source), str(filename) if filename else "artifact"
        return data, name, None, len(data)
    if hasattr(source, "savefig"):
        buffer = io.BytesIO()
        cast("AttachmentFigure", source).savefig(buffer, format="png")
        data, name = buffer.getvalue(), str(filename) if filename else "figure.png"
        return data, name, None, len(data)
    if hasattr(source, "save") and hasattr(source, "mode") and hasattr(source, "size"):
        name = str(filename) if filename else "image.png"
        data = _image_bytes(cast("AttachmentImage", source), name)
        return data, name, None, len(data)
    # Each other source is a path. Refuse another object by its type: its repr is
    # not a missing file.
    if not isinstance(source, (str, PathLike)):
        raise TypeError(
            "attach: source must be a path, bytes, an image or a figure object, got "
            + type(source).__name__
        )
    path = os.path.expanduser(os.path.expandvars(os.fspath(source)))
    if os.path.isdir(path):
        raise IsADirectoryError(f"attach: {path} is a directory - attach one file")
    name = str(filename or os.path.basename(path) or "artifact")
    try:
        with open(path, "rb") as file:
            size = os.fstat(file.fileno()).st_size
            most = door.attachment_limit()
            data = None if most is not None and size > most else file.read()
    except FileNotFoundError:
        raise FileNotFoundError(f"attach: no such file: {path}") from None
    return data, name, os.path.abspath(path), size


def _attachment_target(
    verb: str, target: _AttachmentTarget, version: _AttachmentVersion | None
) -> tuple[str, int | None]:
    target_text = (
        (target.get("id") or target.get("filename") or "")
        if isinstance(target, Mapping)
        else target
    )
    if version is None or type(version) is int:
        return str(target_text), version
    # A whole number of each numeric type, such as `numpy.int64(1)` or `1.0`, or its
    # text. `int` decides what a number is; a fraction is refused, not cut.
    refusal = f"{verb}: version must be an integer, got {version!r}"
    try:
        whole = int(version)
    except TypeError:
        raise TypeError(refusal) from None
    except (ValueError, OverflowError):
        raise ValueError(refusal) from None
    if whole != version and not isinstance(version, (str, bytes, bytearray)):
        raise ValueError(refusal)
    return str(target_text), whole


def _attachment_verbs(
    host: Callable[[], Host],
    *,
    present: _AttachmentPresenter | None = None,
    app_door: _AppDoor | None = None,
) -> tuple[_Attach, _ListAttachments, _GetAttachment, _ReadAttachment, _ShowAttachment]:
    """Build the five attachment verbs over one host door.

    `host()` answers the host of the call. `present(row, **facts)`, when given,
    shows a stored artifact to the person: `py3` prints a transcript
    fence. `app_door` is the app door of a `py3` session.
    """

    def attach(
        source: _AttachmentSource | None = None,
        filename: str | None = None,
        kind: str | None = None,
        media_type: str | None = None,
        label: str | None = None,
        audience: str = "both",
        *,
        on_event: Callable[[LiveEvent], object] | None = None,
        on_reload: Callable[[LiveAttachment], object] | None = None,
        **aliases: _AttachmentSource | None,
    ) -> dict[str, Any] | LiveAttachment:
        """Store an artifact as a durable attachment of the running block, or open an app.

        `source` is required: a path, bytes, a Matplotlib figure or a Pillow image.
        The engine stores the artifact with the running `py3` block.
        A second attachment under the same `filename` is the next version of that
        artifact. `audience` is `both`, `user` or `model`; a PDF or HTML document
        is for the user only.

        A file larger than the attachment limit is not read: the engine keeps a
        reference to its path, for people only.

        A near-miss keyword means the keyword that it resembles: `name` is
        `filename`, `path` is `source`, `title` is `label`, `mime` is `media_type`
        and `type` is `kind`.

        Returns the descriptor dict: id, filename, version, media_type, kind, size
        and audience. Every read function takes it as its target.

        An app declaration from `vis.ui.app(...)` opens an app and answers its
        `LiveAttachment` handle. The app row from `vis.attachments.list()` answers a handle
        for that app again. An app takes the hooks `on_event` and `on_reload`.
        `on_event(event)` runs for each human change, submit, activate or shortcut,
        as with `vis.views.open`. `on_reload(app)` runs after a reload of the extension
        disconnected the app: it opens the app with its key again. It is a function at
        module level, because Vis finds it by its name in the new code. `app` has
        `key`, `view_id`, `session_id`, `workspace_root` and `project_root`.
        """
        if aliases:
            given = _attachment_keywords(
                {
                    "source": source,
                    "filename": filename,
                    "kind": kind,
                    "media_type": media_type,
                    "label": label,
                },
                aliases,
            )
            source = given["source"]
            filename = cast("str | None", given["filename"])
            kind = cast("str | None", given["kind"])
            media_type = cast("str | None", given["media_type"])
            label = cast("str | None", given["label"])
        # `source` has a default only so that `path=` and `file=` can name it.
        if source is None:
            raise TypeError(
                "attach: source is required - a confined path, bytes, an image "
                "or a figure object (path=/file= reach it too)."
            )
        if isinstance(source, Mapping) and (
            source.get("placement") == "attachment"
            or source.get("media_type") == _app_media_type()
        ):
            if (filename, kind, media_type, label) != (None,) * 4 or audience != "both":
                raise TypeError(
                    "attach: an app takes no filename, kind, media_type, label "
                    "or audience."
                )
            for name, hook in (("on_event", on_event), ("on_reload", on_reload)):
                if hook is not None and app_door is not None:
                    raise TypeError(
                        f"attach: {name} is only for an extension: the app door of "
                        "py3 takes no callback."
                    )
            return LiveAttachment._from(
                source, door=app_door, on_event=on_event, on_reload=on_reload
            )
        for name, hook in (("on_event", on_event), ("on_reload", on_reload)):
            if hook is not None:
                raise TypeError(f"attach: {name} is only for an app")
        door = host()
        data, name, path, size = _attachment_source(source, filename, door)
        caption = _attachment_caption(label)
        options = {
            "base64": None if data is None else base64.b64encode(data).decode("ascii"),
            "path": None if data is not None else path,
            "filename": name,
            "media_type": media_type,
            "media_type_hint": mimetypes.guess_type(name)[0],
            "kind": kind,
            "audience": _attachment_audience(audience),
            "label": caption,
        }
        send = door.attach_reference if data is None else door.attach
        row = _attachment_row(
            _attachment_json(
                send({k: v for k, v in options.items() if v is not None}), "attach"
            )
        )
        # The engine adds what only a transcript fence needs.
        display, is_document = row.pop("display", None), row.pop("is_document", False)
        if present is not None:
            present(
                row,
                name=name,
                data=data,
                size=size,
                label=caption,
                audience=options["audience"],
                display=display,
                is_document=is_document,
                path=path,
            )
        return row

    def list_attachments(name: str | None = None) -> list[dict[str, Any]]:
        """List the artifact descriptors of this session, oldest first.

        The list includes the artifacts that the running block attached. With `name`,
        it lists the versions of that one artifact.
        """
        payload = _attachment_json(host().list_attachments(), "list_attachments")
        rows = [_attachment_row(row) for row in payload]
        if name is None:
            return rows
        versions = [row for row in rows if row.get("filename") == str(name)]
        return sorted(versions, key=lambda row: int(row.get("version") or 1))

    def get_attachment(
        target: _AttachmentTarget, version: _AttachmentVersion | None = None
    ) -> dict[str, Any]:
        """Return the descriptor of one artifact, without its bytes.

        `target` is a filename, an id or a descriptor. A filename means the latest
        version, unless you give `version`. A negative version counts back.
        """
        wanted = _attachment_target("get_attachment", target, version)
        payload = host().get_attachment(*wanted)
        return _attachment_row(_attachment_json(payload, "get_attachment"))

    def read_attachment(
        target: _AttachmentTarget, version: _AttachmentVersion | None = None
    ) -> bytes:
        """Return the bytes of one artifact. `target` works as in `get_attachment`."""
        wanted = _attachment_target("read_attachment", target, version)
        encoded = host().read_attachment(*wanted)
        return base64.b64decode(encoded) if encoded else b""

    def show_attachment(
        target: _AttachmentTarget, version: _AttachmentVersion | None = None
    ) -> dict[str, str | int]:
        """Show a stored image to the model for the next request only.

        `target` works as in `get_attachment`. Returns the id, filename, media_type
        and size of the queued image.
        """
        wanted = _attachment_target("show_attachment", target, version)
        shown = list(host().show_attachment(*wanted))
        return dict(zip(("id", "filename", "media_type", "size"), shown, strict=True))

    return attach, list_attachments, get_attachment, read_attachment, show_attachment


_attach, _list_attachments, _get_attachment, _read_attachment, _show_attachment = (
    _attachment_verbs(lambda: _host)
)


# -- Live views ---------------------------------------------------------------
# A form PAUSES a run to collect values; a live view REPORTS on work already
# running. Nothing here blocks: a push crosses to the engine, every mounted
# surface repaints, and the extension carries straight on. The human watches it
# move and may stop it; the model reads the finished picture as DATA.
#
#   with vis.views.open('CI', [vis.ui.status('now', 'Polling'),
#                        vis.ui.table('jobs', columns=[vis.ui.table.column('job', 'Job'),
#                                                   vis.ui.table.column('state', 'State')])]) as view:
#       for job in poll():
#           view['jobs'].upsert(job.id, [job.name, job.state], tone=job.tone)
#       view['now'].set('Finished', tone='ok')
#
# Nodes are addressed BY ID, because a view with two tables has no "the" table.

_FLUSH_MS = 100
# Coalesce pushes briefly: a host round trip per written line would park the
# extension on the journal writer once per line.

_MAX_BATCH = 200
# The most items one coalesced push carries, under every per-patch bound the
# engine declares (500 log lines, 200 table rows). A hot loop coalesces into
# whole patches instead of being refused for writing one too big.


class Interrupted(Exception):
    """The live view this handle drives is no longer open.

    Raised by the next push after the human stopped watching — Escape in the
    terminal, Stop in the app — so an unattended loop ends by itself. A loop
    that would rather finish its own work reads `view.is_interrupted` instead
    and decides.

    `note` is the comment the person left with the stop, when they left one: the
    reason it is being stopped, in their words.
    """

    def __init__(
        self, view_id: str, reason: str | None = None, note: str | None = None
    ) -> None:
        self.view_id = view_id
        self.reason = reason
        self.note = note
        ended = f" ({reason})" if reason else ""
        because = f": {note}" if note else ""
        super().__init__(f"live view {view_id} is no longer open{ended}{because}")


@dataclass(frozen=True)
class LiveEvent:
    """One human action on a live view: `change`, `submit`, `activate`, `select`, `shortcut` or `draft`.

    `value` is the new value of a changed input; a secret input gives only
    `is_set`. `values` holds every input that a submit button collected.
    A Send in an app gives `submission_id`, the id of its receipt, and `comments`:
    the replies that it collected, each with `node_id`, `thread_id`, `message_id`
    and `body`. In a full canvas thread, `message_id` identifies the comment in
    the receipt, not a message in the thread. A diff comment has the `anchor`
    of a diff line, or of a range of lines
    from `start_line` to `line`, with `start_side` when it starts on the other side.
    A pressed app shortcut gives `action`, the id that the shortcut sends, and
    `key`, the key that the person pressed. A shortcut that names a node gives an
    `activate` event of that node instead.
    A selection in a selectable table gives `item_ids`, the selected row ids.
    A draft that a person changed in a thread of an app gives `thread_id`. The event
    has no text: read the draft from `state()` of the app. A canvas draft has an
    `item_id`. On Send, each canvas comment has its `item_id` in `comments`.
    A board `move` gives `item_id`, the `column` and the `index` in that column:
    the host has moved the issue. A board `edit` gives `values`, the fields that
    the person set, and `item_id`, or no `item_id` for a new issue; `is_removed`
    asks to delete the issue. The owner makes the change, for example with
    `Board.apply(event)`.
    """

    type: str
    node_id: str
    seq: int
    value: Any = None
    values: Mapping[str, Any] | None = None
    is_set: bool | None = None
    submission_id: str | None = None
    comments: list[Mapping[str, Any]] | None = None
    action: str | None = None
    key: str | None = None
    item_ids: list[str] | None = None
    thread_id: str | None = None
    item_id: str | None = None
    column: str | None = None
    index: int | None = None
    is_removed: bool | None = None

    @classmethod
    def _from_wire(cls, raw: _LiveEventWire) -> Self:
        comments = raw.get("comments")
        item_ids = raw.get("item_ids")
        return cls(
            type=str(raw.get("type") or ""),
            node_id=str(raw.get("node_id") or ""),
            seq=int(raw.get("seq") or 0),
            value=raw.get("value"),
            values=raw.get("values"),
            is_set=raw.get("is_set"),
            submission_id=raw.get("submission_id"),
            comments=None if comments is None else list(comments),
            action=raw.get("action"),
            key=raw.get("key"),
            item_ids=None if item_ids is None else list(item_ids),
            thread_id=raw.get("thread_id"),
            item_id=raw.get("item_id"),
            column=raw.get("column"),
            index=raw.get("index"),
            is_removed=raw.get("is_removed"),
        )


class Node:
    """One node of a live view, addressed by its id."""

    def __init__(self, view: LiveView, node_id: str, type_name: str) -> None:
        self._view = view
        self.node_id: str = str(node_id)
        self.type: str = str(type_name)

    def __repr__(self) -> str:
        return f"<vis {self.type} {self.node_id!r}>"

    def _op(self, name: str, keep_none: bool = False, **payload: object) -> LiveView:
        payload["op"] = name
        payload["node_id"] = self.node_id
        return self._view._push(
            {k: v for k, v in payload.items() if keep_none or v is not None}
        )


class _KeyedNode(Node):
    """A node holding items the extension addresses by id: it can drop them."""

    def remove(self: Node, *item_ids: str | Iterable[str]) -> LiveView:
        """Remove items by id. Give the ids as arguments or as one iterable."""
        # Stat, Steps and Timeline borrow this method, so `self` can be any node.
        # Ids as arguments or as one iterable, because a caller with a list
        # should not have to spread it.
        ids = (
            list(item_ids[0])
            if len(item_ids) == 1 and not isinstance(item_ids[0], str)
            else list(item_ids)
        )
        return self._op("remove", item_ids=[str(i) for i in ids])

    def clear(self) -> LiveView:
        """Remove all items."""
        return self._op("clear")


class TextNode(Node):
    """A paragraph, heading or code block, replaced in place."""

    def set(self, text: object, **spec: Any) -> LiveView:
        """Replace the text. Use keyword arguments to change other fields that this node supports."""
        return self._op("set", text=str(text), **spec)


class Spinner(Node):
    """A spinner with a text, a variant and an active state."""

    def set(
        self,
        text: str | None = None,
        *,
        variant: str | None = None,
        is_active: bool | None = None,
    ) -> LiveView:
        """Change the text, the variant or the active state. None keeps the current value."""
        return self._op("set", text=text, variant=variant, is_active=is_active)


class Button(Node):
    """A button that the person can press. `clicks` counts the presses."""

    def set(
        self, label: str | None = None, *, is_disabled: bool | None = None
    ) -> LiveView:
        """Change the label or the disabled state. None keeps the current value."""
        return self._op("set", label=label, is_disabled=is_disabled)

    @property
    def clicks(self) -> int:
        """How often the human pressed this button."""
        return int(self._view._node_state(self.node_id).get("clicks") or 0)


class Card(Node):
    """A titled card. A selectable card counts activations like a button."""

    def set(
        self,
        title: str | None = None,
        *,
        text: str | None = None,
        tone: LogTone | None = None,
        meta: str | None = None,
        is_selectable: bool | None = None,
    ) -> LiveView:
        """Change the title, text, tone, meta or selectable state. None keeps the current value."""
        return self._op(
            "set",
            title=title,
            text=text,
            tone=tone,
            meta=meta,
            is_selectable=is_selectable,
        )

    @property
    def clicks(self) -> int:
        """How often the human activated this card."""
        return int(self._view._node_state(self.node_id).get("clicks") or 0)


class Input(Node):
    """One input component of a live view, read and set by id.

    A secret input never shows its value: `value` is None for it, and its value
    arrives only in the `submit` event, as a `vis-secret:` handle.
    """

    def set(self, value: JSONValue) -> LiveView:
        """Set the input value. Use None to clear it. Do not set a secret input to a value."""
        return self._op("set-value", value=value, keep_none=True)

    def clear(self) -> LiveView:
        """Clear the value of the input."""
        return self.set(None)

    @property
    def value(self) -> Any:
        """The current value, as the human or the extension last set it."""
        return self._view._node_state(self.node_id).get("value")


class Status(Node):
    """One line that tells what happens now."""

    def set(
        self,
        text: object,
        tone: LogTone | None = None,
        detail: str | None = None,
        label: str | None = None,
    ) -> LiveView:
        """Show one line that tells what happens now, with an optional tone, detail and label."""
        return self._op("set", text=str(text), tone=tone, detail=detail, label=label)


class Progress(Node):
    """A progress bar that shows a fraction, or has no known total."""

    def set(
        self,
        value: float | None = None,
        done: float | None = None,
        total: float | None = None,
        label: str | None = None,
    ) -> LiveView:
        """Change the progress bar. Omitted arguments keep their values.

        Give `value` from 0 to 1, or `done` and `total`. When `value` is set, it
        has priority over `done` and `total`.
        """
        return self._op("set", value=value, done=done, total=total, label=label)


class Stat(Node):
    """A node that shows counters. Each counter has an id."""

    def set(
        self, stat_id: str, value_text: object, label: str, tone: LogTone | None = None
    ) -> LiveView:
        """Add or replace one counter by id. Give the label in each call."""
        return self._op(
            "append",
            stats=[
                _live_item(
                    stat_id,
                    {"value_text": str(value_text), "label": label, "tone": tone},
                )
            ],
        )

    def clear(self) -> LiveView:
        """Remove all counters."""
        return self._op("clear")

    def remove(self, *item_ids: str | Iterable[str]) -> LiveView:
        """Remove counters by id. Give the ids as arguments or as one iterable."""
        return _KeyedNode.remove(self, *item_ids)


class Steps(Node):
    """A node that shows steps and their status. Each step has an id."""

    def set(
        self,
        step_id: str,
        label: str,
        tone: LogTone | None = None,
        detail: str | None = None,
        value: str | None = None,
    ) -> LiveView:
        """Add or replace one step by id. Give the label in each call.

        Use the same id to change the label, tone, detail or value of the step.
        The tone shows the status.
        """
        return self._op(
            "append",
            steps=[
                _live_item(
                    step_id,
                    {"tone": tone, "label": label, "detail": detail, "value": value},
                )
            ],
        )

    def clear(self) -> LiveView:
        """Remove all steps."""
        return self._op("clear")

    def remove(self, *item_ids: str | Iterable[str]) -> LiveView:
        """Remove steps by id. Give the ids as arguments or as one iterable."""
        return _KeyedNode.remove(self, *item_ids)


class Timeline(Node):
    """Bars of parallel work on one shared time scale."""

    def set(
        self,
        lane_id: str,
        label: str,
        start: int,
        end: int | None = None,
        tone: LogTone | None = None,
        detail: str | None = None,
    ) -> LiveView:
        """Add or replace one lane by id. Times are epoch milliseconds.

        A lane without ``end`` still runs. The new lane replaces the old one, so give
        ``start`` again when you finish a lane with ``end``.
        """
        from blockether.vis import _contracts

        lane = _live_item(
            lane_id,
            {
                "label": label,
                "tone": tone,
                "detail": detail,
                "start": start,
                "end": end,
            },
        )
        complaint = _contracts.lanes_error([lane])
        if complaint:
            raise ValueError(f"timeline {self.node_id}: {complaint}")
        return self._op("append", lanes=[lane])

    def clear(self) -> LiveView:
        """Remove all lanes."""
        return self._op("clear")

    def remove(self, *item_ids: str | Iterable[str]) -> LiveView:
        """Remove lanes by id. Give the ids as arguments or as one iterable."""
        return _KeyedNode.remove(self, *item_ids)


class Badge(_KeyedNode):
    """A row of short labels, each with an optional tone."""

    def set(self, badge_id: str, label: str, tone: LogTone | None = None) -> LiveView:
        """Add or replace one badge by id."""
        return self._op(
            "append", badges=[_live_item(badge_id, {"label": label, "tone": tone})]
        )


class ListNode(_KeyedNode):
    """A bulleted or numbered list of items."""

    def set(
        self,
        item_id: str,
        text: str,
        detail: str | None = None,
        tone: LogTone | None = None,
    ) -> LiveView:
        """Add or replace one item by id."""
        return self._op(
            "append",
            items=[_live_item(item_id, {"text": text, "detail": detail, "tone": tone})],
        )

    def order(self, is_ordered: bool = True) -> LiveView:
        """Number the items, or show them as bullets again."""
        return self._op("set", is_ordered=bool(is_ordered))


class Chart(_KeyedNode):
    """Bars or lines of numbers, one series for each set of values."""

    def set(
        self,
        series_id: str,
        label: str,
        values: Iterable[float],
        tone: LogTone | None = None,
    ) -> LiveView:
        """Add or replace one series by id. ``values`` are finite numbers."""
        return self._op(
            "append",
            series=[
                _live_item(
                    series_id, {"label": label, "values": list(values), "tone": tone}
                )
            ],
        )

    def configure(
        self,
        kind: Literal["bar", "line"] | None = None,
        categories: Iterable[str] | None = None,
        label: str | None = None,
    ) -> LiveView:
        """Change the kind (``"bar"`` or ``"line"``), the category names or the label."""
        return self._op(
            "set",
            kind=kind,
            categories=None if categories is None else list(categories),
            label=label,
        )


LogTone: TypeAlias = Literal["idle", "running", "ok", "warn", "error"]


def _log_text(text: object) -> str:
    """Make terminal controls visible without interpreting or deleting log text."""
    from blockether.vis import _contracts

    return _contracts.log_text(text)


class Log(Node):
    """Lines of output, with an optional tone for each write."""

    def write(
        self, *lines: str | Sequence[str], tone: LogTone | None = None
    ) -> LiveView:
        """Append complete lines, optionally styled by severity. Redact before writing.

        Each argument is one stored line, not a raw byte fragment. A tone applies only
        to this call, and omitted tones are plain. Controls are displayed literally.
        """
        from blockether.vis import _contracts

        tones = _contracts.definition("view", "tone")["enum"]
        if tone is not None and tone not in tones:
            raise ValueError(f"log tone must be {_one_of(tones)}")
        given = lines[0] if len(lines) == 1 and not isinstance(lines[0], str) else lines
        return self._op("append", lines=[_log_text(line) for line in given], tone=tone)

    def clear(self) -> LiveView:
        """Remove all lines. The record starts again, so earlier lines do not come back."""
        return self._op("clear")


class Table(_KeyedNode):
    """Rows of cells, each row changed by id, with optional groups and selection."""

    def upsert(
        self,
        row_id: str,
        cells: Iterable[object],
        tone: LogTone | None = None,
        parent: str | None = None,
    ) -> LiveView:
        """Add a row or replace it, by id. `parent` puts the row under a group."""
        return self._op(
            "append",
            rows=[
                _live_item(
                    row_id,
                    {
                        "cells": [_cell(c) for c in cells],
                        "tone": tone,
                        "parent": parent,
                    },
                )
            ],
        )

    def group(
        self,
        group_id: str,
        label: str | None = None,
        tone: LogTone | None = None,
        order: int | None = None,
        is_open: bool | None = None,
    ) -> LiveView:
        """Declare or change one table group by id.

        A row's `parent` names this id. `label` is the heading, `tone` the style
        and `order` the position. Set `is_open` to True to start with the group
        expanded. Omitted arguments keep their values. A row can name a group
        that was not declared.
        """
        return self._op(
            "append",
            groups=[
                _live_item(
                    group_id,
                    {
                        "label": label,
                        "tone": tone,
                        "order": order,
                        "is_open": is_open,
                    },
                )
            ],
        )

    def select(self, *item_ids: str) -> LiveView:
        """Set the selected rows of a selectable table. Give the ids of rows that exist.

        The other rows lose their selection. The selection is shared engine
        state: a surface can change it, and `LiveView.state()` shows it.
        """
        return self._op("set", selected_ids=[str(item_id) for item_id in item_ids])

    def replace(self, rows: Iterable[Mapping[str, JSONValue]]) -> LiveView:
        """Make ``rows`` the whole table, in their order, in one step.

        Each row is a ``vis.ui.table.row(row_id, cells, tone=, parent=)``. Rows not
        given are dropped. A selected row that comes back stays selected, and a
        selected row that is gone loses its selection. An empty list empties the table.
        """
        if isinstance(rows, (str, dict)) or not hasattr(rows, "__iter__"):
            raise TypeError("replace takes a list of vis.ui.table.row(...) values")
        given = list(rows)
        for row in given:
            if not isinstance(row, dict) or "id" not in row:
                raise TypeError(
                    f"replace takes vis.ui.table.row(row_id, cells) values, got {row!r}"
                )
        return self._op("replace", rows=[dict(row) for row in given])


class Link(_KeyedNode):
    """Links that the person can open: URLs, paths or attachments."""

    def add(
        self,
        link_id: str,
        label: object,
        target: str | PathLike[str],
        target_kind: Literal["url", "path", "attachment"] | None = None,
        tone: LogTone | None = None,
    ) -> LiveView:
        """Add or replace one link by id.

        Set `target_kind` to "path" for a file path or to "attachment" for an
        attachment id. For a URL, set it to "url". You can omit it when the target
        starts with a scheme, such as `https:` or `mailto:`.
        """
        return self._op(
            "append",
            links=[
                _live_item(
                    link_id,
                    {
                        "label": str(label),
                        "target": str(target),
                        "target_kind": target_kind,
                        "tone": tone,
                    },
                )
            ],
        )


class DiffNode(Node):
    """A unified diff that people review line by line, with threads on lines."""

    def set(
        self,
        patch: str | None = None,
        *,
        old_revision: str | None = None,
        new_revision: str | None = None,
        previews: Iterable[Mapping[str, JSONValue]] | None = None,
    ) -> LiveView:
        """Replace the patch, its revisions or its previews. Drafts of an older
        revision go stale."""
        return self._op(
            "set",
            patch=None if patch is None else str(patch),
            old_revision=old_revision,
            new_revision=new_revision,
            previews=None if previews is None else list(previews),
        )

    @property
    def threads(self) -> list[dict[str, Any]]:
        """The threads on the lines of this diff, as the surfaces paint them."""
        return list(self._view._node_state(self.node_id).get("threads") or [])

    def reply(
        self, body: str, **where: str | Mapping[str, JSONValue] | None
    ) -> dict[str, Any]:
        """Answer in a thread of this diff. See `LiveAttachment.reply`."""
        return self._view.reply(self.node_id, body, **where)


class ImageNode(Node):
    """A picture, or an old and a new picture to compare.

    It takes no op: drop it and add a new `vis.ui.image(...)` to change it.
    """


class MediaNode(Node):
    """A sound or a video, or an old and a new version to compare.

    It takes no op: drop it and add a new `vis.ui.media(...)` to change it.
    """


class ThreadNode(Node):
    """One conversation between people and the owner of the app."""

    @property
    def messages(self) -> list[dict[str, Any]]:
        """The messages of this thread, oldest first."""
        return list(self._view._node_state(self.node_id).get("messages") or [])

    def reply(
        self, body: str, **where: str | Mapping[str, JSONValue] | None
    ) -> dict[str, Any]:
        """Answer in this thread. See `LiveAttachment.reply`."""
        return self._view.reply(self.node_id, body, **where)


class Scene(_KeyedNode):
    """A 3D world that surfaces draw. A tick sends only what changed."""

    def set(
        self,
        *,
        background: str | None = None,
        fov: float | None = None,
        is_wrapping: bool | None = None,
        tick_ms: int | None = None,
    ) -> LiveView:
        """Change the background, the field of view, wrapping or the tick length."""
        return self._op(
            "set",
            background=background,
            fov=fov,
            is_wrapping=is_wrapping,
            tick_ms=tick_ms,
        )

    def put(self, object_id: str, **changes: JSONValue) -> LiveView:
        """Add an object, or change the given keys of one: mesh, x, y, z, rx, ry,
        rz, scale, color, is_emissive. A new object needs `mesh`."""
        return self._op("append", objects=[_live_item(object_id, changes)])

    def mesh(
        self,
        mesh_id: str,
        vertices: Sequence[Sequence[float]],
        faces: Sequence[Sequence[int]],
    ) -> LiveView:
        """Add or replace a custom mesh. See `vis.ui.scene.mesh`."""
        return self._op("append", meshes=[_ui_scene_mesh(mesh_id, vertices, faces)])

    @property
    def objects(self) -> dict[str, dict[str, Any]]:
        """The objects of this scene as the host holds them, by id."""
        held = self._view._node_state(self.node_id).get("objects") or []
        return {one["id"]: one for one in held}


_CanvasAfter: TypeAlias = (
    str | Mapping[str, "JSONValue"] | Iterable[str | Mapping[str, "JSONValue"]] | None
)


class CanvasItemFields(TypedDict, total=False):
    """The fields that each canvas item accepts."""

    text: str | None
    meta: str | None
    tone: str | None
    badges: Sequence[str] | None
    column: float | None
    row: float | None
    shape: str | None
    color: str | None
    fill: str | None
    border: str | None
    size: str | None
    icon: str | None
    picture: Mapping[str, JSONValue] | None
    media: Mapping[str, JSONValue] | None
    caption: str | None
    progress: float | None
    animation: str | None
    parent: str | None
    edges: Sequence[Mapping[str, JSONValue]] | None


class CanvasCardFields(CanvasItemFields, total=False):
    """The fields of a canvas card for `vis.ui.canvas.card`."""

    kind: str | None


class CanvasItemOptions(CanvasItemFields, total=False):
    """The fields of an item that a `Canvas` adds, with its position in the order."""

    after: _CanvasAfter


class CanvasCardOptions(CanvasItemOptions, total=False):
    """The fields of a card that `Canvas.card` adds."""

    kind: str | None


class BoardIssueFields(TypedDict, total=False):
    """The fields of a board issue for `vis.ui.board.issue` and `Board.issue`."""

    key: str | None
    rank: float | None
    kind: str | None
    priority: str | None
    assignee: str | None
    epic: str | None
    points: float | None
    labels: Iterable[object] | None
    text: str | None
    due: str | None
    is_flagged: bool | None
    subtasks_done: int | None
    subtasks_total: int | None
    updated_at: int | None


class Canvas(_KeyedNode):
    """A board of items and arrows that a person pans and zooms."""

    def set(
        self,
        *,
        zoom: float | None = None,
        focus: object = None,
        flow: str | None = None,
        pattern: str | None = None,
        is_locked: bool | None = None,
        is_selectable: bool | None = None,
        label: str | None = None,
    ) -> LiveView:
        """Move the camera or change the layout and controls.

        `zoom=0` fits the focus and `focus=""` shows the whole board.
        `is_locked=True` stops a person from moving the board. `flow` sets the
        direction of the steps. `pattern` sets the background of the board.
        """
        from blockether.vis import _contracts

        for key, value in (("flow", flow), ("pattern", pattern)):
            if value is not None:
                _contracts.validate("view", f"canvas_{key}", value)
        return self._op(
            "set",
            zoom=zoom,
            focus=None if focus is None else str(focus),
            flow=flow,
            pattern=pattern,
            is_locked=is_locked,
            is_selectable=is_selectable,
            label=label,
        )

    def put(self, *cards: Mapping[str, JSONInput]) -> LiveView:
        """Add items, or replace each item that has the same ID.

        Build the items with `vis.ui.canvas.card`, `.shape`, `.note`, `.frame`,
        or `.text`.
        """
        return self._op("append", cards=list(cards))

    def card(
        self, card_id: object, title: object, **spec: Unpack[CanvasCardOptions]
    ) -> LiveView:
        """Add or replace one card. See `vis.ui.canvas.card`."""
        return self.put(_ui_canvas_card(card_id, title, **spec))

    def shape(
        self, item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
    ) -> LiveView:
        """Add or replace a shape. See `vis.ui.canvas.shape`."""
        return self.put(_ui_canvas_shape(item_id, title, **spec))

    def note(
        self, item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
    ) -> LiveView:
        """Add or replace a note. See `vis.ui.canvas.note`."""
        return self.put(_ui_canvas_note(item_id, title, **spec))

    def frame(
        self, item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
    ) -> LiveView:
        """Add or replace a frame. See `vis.ui.canvas.frame`."""
        return self.put(_ui_canvas_frame(item_id, title, **spec))

    def text(
        self, item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
    ) -> LiveView:
        """Add or replace text. See `vis.ui.canvas.text`."""
        return self.put(_ui_canvas_text(item_id, title, **spec))

    @property
    def threads(self) -> list[dict[str, Any]]:
        """The threads of the items on this canvas."""
        return list(self._view._node_state(self.node_id).get("threads") or [])

    def reply(
        self,
        body: str,
        *,
        thread_id: str | None = None,
        item_id: str | None = None,
        submission_id: str | None = None,
    ) -> dict[str, Any]:
        """Answer a thread or start a thread on an item. See `LiveAttachment.reply`."""
        from blockether.vis import _contracts

        _contracts.check_canvas_reply(body, thread_id, item_id, submission_id)
        return self._view.reply(
            self.node_id,
            body,
            thread_id=thread_id,
            item_id=item_id,
            submission_id=submission_id,
        )

    def resolve(self, thread_id: object, *, is_resolved: bool = True) -> LiveView:
        """Set a thread's resolved state. The thread keeps its messages and draft."""
        return self._op(
            "thread", thread={"id": str(thread_id), "is_resolved": is_resolved}
        )

    def fit(self) -> LiveView:
        """Show the whole board."""
        return self._op("set", zoom=0, focus="")

    def focus(self, card_id: object, zoom: float | None = None) -> LiveView:
        """Put one card in the centre. Without `zoom`, the scale stays."""
        return self._op("set", focus=str(card_id), zoom=zoom)

    def select(self, *card_ids: object) -> LiveView:
        """Mark cards as selected. The canvas must be selectable."""
        return self._op("set", selected_ids=[str(card_id) for card_id in card_ids])

    @property
    def cards(self) -> dict[str, dict[str, Any]]:
        """The items of this canvas as the host holds them, by ID."""
        held = self._view._node_state(self.node_id).get("cards") or []
        return {one["id"]: one for one in held}

    @property
    def selected_ids(self) -> list[str]:
        """The ids of the cards that a person or the owner selected."""
        return list(self._view._node_state(self.node_id).get("selected_ids") or [])


class Toggle(Input):
    """An input that shows its options side by side."""

    def set_label(self, label: str) -> LiveView:
        """Change the label of the toggle."""
        return self._op("set", label=label)


class Section(Node):
    """A section or collapsible part of a view."""

    def set(
        self, *, label: str | None = None, description: str | None = None
    ) -> LiveView:
        """Change the label or description."""
        return self._op("set", label=label, description=description)


class Dialog(Node):
    """A dialog over the view while it is open."""

    def set(
        self,
        *,
        is_open: bool | None = None,
        label: str | None = None,
        description: str | None = None,
    ) -> LiveView:
        """Open or close the dialog, or change its label or description."""
        return self._op("set", is_open=is_open, label=label, description=description)


class Menu(Node):
    """A list of commands that opens from a trigger."""

    def set(self, *, label: str) -> LiveView:
        """Change the label of the menu."""
        return self._op("set", label=label)


class Board(_KeyedNode):
    """Columns of issues that people drag from column to column.

    A person moves an issue: the host moves it and sends a `move` event. A person
    makes, changes or deletes an issue: the host sends an `edit` event, and the
    owner changes the board. `apply(event)` does that change.
    """

    def set(
        self,
        *,
        columns: Iterable[Mapping[str, JSONValue]] | None = None,
        people: Iterable[Mapping[str, JSONValue]] | None = None,
        epics: Iterable[Mapping[str, JSONValue]] | None = None,
        is_editable: bool | None = None,
        is_selectable: bool | None = None,
        label: str | None = None,
        group_by: str | None = None,
    ) -> LiveView:
        """Change the columns, people, epics, rows or controls of the board."""
        return self._op(
            "set",
            columns=None if columns is None else list(columns),
            people=None if people is None else list(people),
            epics=None if epics is None else list(epics),
            is_editable=is_editable,
            is_selectable=is_selectable,
            label=label,
            group_by=group_by,
        )

    def put(self, *issues: Mapping[str, JSONValue]) -> LiveView:
        """Add issues, or replace each issue that has the same ID.

        Build each issue with `vis.ui.board.issue`.
        """
        return self._op("append", issues=list(issues))

    def issue(
        self,
        issue_id: object,
        title: object,
        column: object,
        **spec: Unpack[BoardIssueFields],
    ) -> LiveView:
        """Add or replace one issue. See `vis.ui.board.issue`."""
        return self.put(_ui_board_issue(issue_id, title, column, **spec))

    def replace(self, issues: Iterable[Mapping[str, JSONValue]]) -> LiveView:
        """Make `issues` all the issues of the board, in their order, in one step."""
        if isinstance(issues, (str, dict)) or not hasattr(issues, "__iter__"):
            raise TypeError("replace takes a list of vis.ui.board.issue(...) values")
        return self._op("replace", issues=[dict(one) for one in issues])

    def select(self, *issue_ids: object) -> LiveView:
        """Mark one issue as selected, or none. The board must be selectable."""
        return self._op("set", selected_ids=[str(one) for one in issue_ids])

    def move(self, issue_id: object, column: object, index: int) -> LiveView | None:
        """Put issue `issue_id` at place `index` of `column`, 0 at the top, as a person does."""
        changed = _board_moved(self.issues, str(issue_id), str(column), int(index))
        return self.put(*changed) if changed else None

    def apply(self, event: LiveEvent, *, key_prefix: object = None) -> str | None:
        """Do the change of an `edit` event, and give the ID of the issue.

        A new issue goes to the bottom of its column. With `key_prefix`, it gets
        the next free key, for example `VIS-13`. A `move` event needs no change:
        the host moved the issue. Other events give None.
        """
        if event.type == "move":
            return event.item_id
        if event.type != "edit":
            return None
        held = self.issues
        issue: dict[str, Any]
        if event.is_removed:
            if event.item_id is None:
                raise ValueError("An edit event that removes an issue has no item_id.")
            self.remove(event.item_id)
            return event.item_id
        import uuid

        values = dict(event.values or {})
        now = int(time.time() * 1000)
        if event.item_id:
            issue = dict(held.get(event.item_id) or {"id": event.item_id})
        else:
            column = values.get("column")
            ranks = [
                one.get("rank", 0)
                for one in held.values()
                if one.get("column") == column
            ]
            issue = {
                "id": f"issue-{uuid.uuid4().hex[:12]}",
                "rank": max(ranks, default=-1) + 1,
            }
            if key_prefix:
                issue["key"] = _board_next_key(held.values(), str(key_prefix))
        for name, value in values.items():
            if value is None:
                issue.pop(name, None)
            else:
                issue[name] = value
        issue["updated_at"] = now
        self.put(issue)
        return issue["id"]

    @property
    def issues(self) -> dict[str, dict[str, Any]]:
        """The issues of this board as the host holds them, by ID."""
        held = self._view._node_state(self.node_id).get("issues") or []
        return {one["id"]: one for one in held}

    @property
    def columns(self) -> list[dict[str, Any]]:
        """The columns of this board, in their order."""
        return list(self._view._node_state(self.node_id).get("columns") or [])

    @property
    def selected_ids(self) -> list[str]:
        """The ID of the selected issue, in a list, or an empty list."""
        return list(self._view._node_state(self.node_id).get("selected_ids") or [])


def _board_moved(
    issues: Mapping[str, dict[str, Any]], issue_id: str, column: str, index: int
) -> list[dict[str, Any]]:
    """The issues that change when `issue_id` goes to place `index` of `column`, as
    the host moves it: each issue of that column gets its place as its rank."""
    if issue_id not in issues:
        raise ValueError(f"the board has no issue {issue_id!r}")
    others = sorted(
        (
            one
            for one in issues.values()
            if one.get("column") == column and one["id"] != issue_id
        ),
        key=lambda one: one.get("rank", 0),
    )
    at = min(max(index, 0), len(others))
    order = others[:at] + [dict(issues[issue_id], column=column)] + others[at:]
    ranked = [dict(one, rank=rank) for rank, one in enumerate(order)]
    return [one for one in ranked if one != issues[one["id"]]]


def _board_next_key(issues: Iterable[dict[str, Any]], prefix: str) -> str:
    """The next free key with `prefix`, for example `VIS-13` after `VIS-12`."""
    numbers = [
        int(one["key"][len(prefix) + 1 :])
        for one in issues
        if str(one.get("key", "")).startswith(prefix + "-")
        and one["key"][len(prefix) + 1 :].isdigit()
    ]
    return f"{prefix}-{max(numbers, default=0) + 1}"


_LIVE_NODES = {
    "paragraph": TextNode,
    "heading": TextNode,
    "code": TextNode,
    "divider": Node,
    "spinner": Spinner,
    "button": Button,
    "status": Status,
    "progress": Progress,
    "stat": Stat,
    "steps": Steps,
    "timeline": Timeline,
    "badge": Badge,
    "list": ListNode,
    "chart": Chart,
    "log": Log,
    "table": Table,
    "link": Link,
    "card": Card,
    "diff": DiffNode,
    "image": ImageNode,
    "media": MediaNode,
    "thread": ThreadNode,
    "scene": Scene,
    "canvas": Canvas,
    "board": Board,
    "section": Section,
    "collapsible": Section,
    "dialog": Dialog,
    "menu": Menu,
}
# The typed handle of each node type that is not an input. Each input type of the
# view schema has an `Input` handle. A test compares this table with the schema.


def _input_types() -> set[str]:
    """The type of each input component. The view schema owns the list."""
    from blockether.vis import _contracts

    return _contracts.input_types()


def _cell(value: object) -> str:
    return "" if value is None else str(value)


def _live_item(item_id: object, spec: Mapping[str, object]) -> dict[str, Any]:
    item: dict[str, object] = {"id": str(item_id)}
    item.update({k: v for k, v in spec.items() if v is not None})
    return item


def _batch_size(op: Mapping[str, object]) -> int:
    return max((len(v) for k, v in op.items() if isinstance(v, list)), default=1)


_WireListener = Callable[[dict[str, Any]], None]


class _LiveDoor(Protocol):
    def __call__(self, text: str, listener: _WireListener | None = None, /) -> str: ...


_LIVE_WAIT_HINT = "Use await asyncio.wait([view.changed()], timeout=seconds)."


def _view_watch_batch(
    envelope: dict[str, Any], read: Callable[[dict[str, JSONValue]], dict[str, Any]]
) -> _gateway_types.ViewWatchAwaitBatchReply:
    from blockether.vis._contracts import validate

    [requests] = validate("view", "watch_await_batch_request", envelope)["args"]
    replies: _gateway_types.ViewWatchAwaitBatchReply = []
    for watch_id, options in requests:
        try:
            answer = read(
                {
                    "op": "watch-result",
                    "watch_id": watch_id,
                    "view_id": options["view_id"],
                    "timeout_ms": 0,
                }
            )
        except RuntimeError as error:
            replies.append({"state": "failed", "error": str(error)})
        else:
            replies.append(
                {
                    "state": "done",
                    "value": cast(
                        "_gateway_types.ViewWatchAwaitBatchReplyVariantItem2Value",
                        answer,
                    ),
                }
                if answer
                else {"state": "running"}
            )
    return replies


class _LocalLiveWatches:
    """Readiness for hosts whose view is already in this Python process."""

    def __init__(
        self,
        condition: threading.Condition,
        readiness: Callable[[int, int], _ViewReadiness | None],
        closed_result: Callable[[], dict[str, JSONValue] | str | None],
    ) -> None:
        self._condition = condition
        self._readiness = readiness
        self._closed_result = closed_result
        self._watches = {}
        self._next_id = 0

    def call(self, envelope: Mapping[str, Any]) -> dict[str, Any]:
        op = envelope["op"]
        if op == "watch":
            baseline = (envelope["after_seq"], envelope["after"])
            if readiness := self._readiness(*baseline):
                return self._reply(readiness)
            self._next_id += 1
            watch_id = str(self._next_id)
            self._watches[watch_id] = (baseline, None)
            return {"watch_id": watch_id}
        watch_id = envelope["watch_id"]
        if op == "unwatch":
            self._watches.pop(watch_id, None)
            self._condition.notify_all()
            return {"readiness": "cancelled"}

        def ready() -> dict[str, JSONValue] | None:
            return self._watches.get(watch_id, ((), {"readiness": "closed"}))[1]

        if result := self._condition.wait_for(ready, envelope["timeout_ms"] / 1000):
            self._watches.pop(watch_id, None)
            return result
        return {}

    def _reply(self, ready: _ViewReadiness) -> dict[str, JSONValue]:
        answer: dict[str, JSONValue] = {"readiness": ready}
        if ready == "closed":
            answer["result"] = self._closed_result()
        return answer

    def notify(self, *, closed: bool = False) -> None:
        for watch_id, (baseline, result) in self._watches.items():
            if result is None:
                ready = "closed" if closed else self._readiness(*baseline)
                if ready:
                    self._watches[watch_id] = (baseline, self._reply(ready))
        self._condition.notify_all()


_ViewReadiness = Literal["changed", "event", "closed"]

_EventCallback = TypeVar("_EventCallback", bound=Callable[[LiveEvent], object])


class ChangeFuture(HostFuture[_ViewReadiness]):
    """A one-shot observation of a view, not ownership of the view itself."""

    def __init__(
        self,
        call: Callable[[Mapping[str, object]], Any],
        envelope: Mapping[str, JSONValue],
        ready: Callable[[_ViewReadiness, dict[str, JSONValue] | str | None], None],
        door: object,
    ) -> None:
        super().__init__()
        self._call = call
        self._ready = ready
        self._view_id = envelope["view_id"]
        reply = call(envelope)
        self._watch_id = reply.get("watch_id")
        if self._watch_id is None:
            self._complete(reply)
        else:
            from blockether.vis.engine._task_observer import _observe_door

            try:
                _observe_door(
                    door,
                    self._batch,
                    self,
                    (self._watch_id, {"view_id": self._view_id, "read": True}),
                )
            except RuntimeError:
                self._unwatch()
                raise

    def _complete(self, answer: dict[str, Any]) -> None:
        with self._condition:
            if self.cancelled():
                return
            ready = answer["readiness"]
            if ready == "closed":
                self._ready(ready, answer.get("result"))
            self.set_result("closed" if ready == "cancelled" else ready)

    def _op(self, name: str, **options: JSONValue) -> dict[str, Any]:
        return self._call(
            dict(op=name, view_id=self._view_id, watch_id=self._watch_id, **options)
        )

    def _batch(
        self, requests: Sequence[tuple[object, Mapping[str, JSONValue]]]
    ) -> _gateway_types.ViewWatchAwaitBatchReply:
        return self._call({"op": "_task_await_batch", "args": [requests]})

    def _observe_outcome(self, answer: dict[str, Any]) -> None:
        try:
            state = answer["state"]
            if state == "done":
                self._complete(answer["value"])
            elif state != "running":
                error = answer.get("error")
                if isinstance(error, Exception):
                    raise error
                raise RuntimeError(error or f"View watch is {state}.")
        except InvalidStateError:
            # Cancellation won against a completed host response.
            if not self.cancelled():
                raise
        except Exception as error:
            try:
                self.set_exception(error)
                self._unwatch()
            except InvalidStateError:
                if not self.cancelled():
                    raise

    def _unwatch(self) -> None:
        try:
            self._op("unwatch")
        except Exception:
            # The host lease releases a watch after a disconnected client stops polling.
            pass

    def cancel(self, msg: object = None) -> bool:
        if self.done() or not super().cancel(msg):
            return False
        try:
            threading.Thread(
                target=copy_context().run,
                args=(self._unwatch,),
                name="vis-view-unwatch",
                daemon=True,
            ).start()
        except RuntimeError:
            pass  # No new thread can start during process shutdown; the lease expires.
        return True


class LiveView:
    """A live view the human WATCHES, driven by the extension that opened it.

    `vis.views.open(...)` mounts one and answers this handle. Nodes are addressed by id, as
    `view['jobs']` or `view.node('jobs')`, and each answers the typed handle its own
    type declares. The view-level shortcuts (`view.status(...)`, `view.write(...)`,
    `view.row(...)`) resolve to the one node of that type. When the view holds several
    such nodes, they raise and name the candidate ids. So an ambiguous call fails where
    it was written, and does not quietly patch the wrong table.

    Pushes are BATCHED. Ops buffer and cross on the next push after `flush_ms`, or when
    a coalesced push fills. They always cross before the view is read or closed. `with
    view.batch():` groups one logical picture explicitly, including structural add and
    drop operations. Repeated writes to the same row or node collapse into the last one.
    So a per-row progress counter costs one wire row per tick, not one per write.

    Closing is the point: `close()` answers either the structured verdict or the compact
    `model_result` that the extension chose. Used as a context manager, the view closes
    itself. It closes as `completed` on the way out, and as `failed` with the error when
    the body raised. A run that died midway still owes the model what happened.
    """

    def __init__(
        self,
        request: Mapping[str, object],
        flush_ms: int | None = None,
        on_event: Callable[[LiveEvent], object] | None = None,
    ) -> None:
        self._prepare(flush_ms)
        request, self._validators = _live_validators(request)
        envelope = self._open_envelope(request)
        if self._validators:
            envelope["validators"] = sorted(self._validators)
        # Validators need an event route: the extension host and the SDK app door
        # push events. The sandbox door does not; there `events` and `run` judge.
        door = self._door
        is_routed = on_event is not None or (
            bool(self._validators) and (door is None or hasattr(door, "follow"))
        )
        if is_routed:
            if on_event is not None:
                self.on_event(on_event)
            answer = self._live(envelope, self._host_event)
            view = answer.get("view")
            placement = view.get("placement") if isinstance(view, dict) else None
            self._is_pushed = placement not in (None, "inline")
        else:
            answer = self._call(envelope)
        self.view_id: str = str(answer.get("view_id") or "")
        self._cursor = int(answer.get("events_cursor") or 0)
        self._settle(answer)

    def _open_envelope(self, request: Mapping[str, object]) -> dict[str, object]:
        """The envelope that opens view declaration `request`."""
        return {"op": "open", "view": request}

    def _prepare(self, flush_ms: int | None) -> None:
        """Set the empty state of a handle before it knows its view."""
        import json

        self._json = json
        self._flush_ms = _FLUSH_MS if flush_ms is None else max(0, int(flush_ms))
        self._buffer = []
        self._batch_depth = 0
        self._nodes = {}
        self._order = []
        self._parents = {}
        self._is_open = False
        self._result = None
        # None is NEVER, and never is longer than any window: the first push and the
        # first read cross at once, so a human sees the view move the moment work
        # starts. A zero would not — `time.monotonic()` counts from an arbitrary
        # origin, so on a freshly booted machine it reads a few seconds, which is
        # INSIDE the window and would swallow the very first op.
        self._last_flush = None
        self._last_read = None
        self._seq = 0
        self._watch_seq = 0
        self._cursor = 0
        self._event_lock = threading.RLock()
        self._listeners = []
        self._validators = {}
        self._is_declaring = False
        # A panel view gets its events from the host, as callbacks.
        self._is_pushed = False
        self.view_id = ""

    # -- the host seam --------------------------------------------------------

    _door = None
    # The host function that carries the envelopes of this handle. None is the
    # extension host. The py3 sandbox gives its own app door.

    def _live(
        self, envelope: Mapping[str, object], listener: _WireListener | None = None
    ) -> dict[str, Any]:
        """Cross one envelope to the host and answer the decoded reply."""
        door = self._door or _host.live
        text = self._json.dumps(envelope)
        return self._json.loads(
            door(text) if listener is None else door(text, listener)
        )

    def _call(self, envelope: Mapping[str, object]) -> dict[str, Any]:
        return self._live(envelope)

    def _judge(self, raw: dict[str, Any]) -> None:
        """Answer one `validate` question of the host with the field errors."""
        held = raw.get("values")
        values: Mapping[str, JSONValue] = held if isinstance(held, Mapping) else {}
        self._live(
            {
                "op": "validated",
                "view_id": self.view_id,
                "request_id": str(raw.get("request_id") or ""),
                "errors": _judged(self._validators, values),
            }
        )

    def _host_event(self, raw: dict[str, Any]) -> None:
        """Give one event that the host pushed to every `on_event` callback."""
        if raw.get("type") == "validate":
            self._judge(raw)
            return
        event = self._wire_event(raw)
        for callback in list(self._listeners):
            try:
                _call_sync(callback, "on_event", event)
            except Exception as error:
                self._callback_failed(error)

    def _wire_event(self, raw: dict[str, Any]) -> LiveEvent:
        """The event that `on_event` callbacks get for one pushed wire event."""
        return LiveEvent._from_wire(cast("_LiveEventWire", raw))

    def _callback_failed(self, error: Exception) -> None:
        """Answer an exception of an `on_event` callback. A plain view raises it."""
        raise error

    def _settle(self, answer: dict[str, Any]) -> dict[str, Any]:
        """Learn from every answer whether the view is still open."""
        self._is_open = bool(answer.get("is_open"))
        view = answer.get("view")
        if isinstance(view, dict):
            self._seq = self._watch_seq = view.get("seq", 0)
            self._learn(view.get("nodes"))
        else:
            self._observe_patch(answer)
        if not self._is_open and answer.get("result"):
            self._result = answer["result"]
        return answer

    def _observe_patch(self, answer: dict[str, Any]) -> None:
        seq = answer.get("seq")
        if seq == self._seq + 1:
            self._seq = cast(int, seq)
        if seq == self._watch_seq + 1:
            self._watch_seq = cast(int, seq)

    def _learn(self, nodes: object) -> None:
        if not isinstance(nodes, list):
            return
        self._nodes = {}
        self._order = []
        self._parents = {}
        self._index(nodes)

    def _index(
        self, nodes: Iterable[Mapping[str, object]], parent: str | None = None
    ) -> None:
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

    def _refuse_closed(self) -> Never:
        raise Interrupted(self.view_id, self.reason, self.note)

    @contextmanager
    def batch(self) -> Iterator[Self]:
        """Send one complete picture for a related group of node changes.

        Node handles still coalesce exactly as usual, but neither the leading edge nor
        structural add/drop operations cross the host seam until the outermost batch
        ends. Reads and close remain explicit flush points.
        """
        self._batch_depth += 1
        try:
            yield self
        finally:
            self._batch_depth -= 1
            if self._batch_depth == 0:
                self.flush()

    def _flush_shape_change(self) -> None:
        """Flush an add/drop immediately, unless an explicit batch owns it."""
        if self._batch_depth == 0:
            self.flush()

    # -- pushing --------------------------------------------------------------

    def _push(self, op: dict[str, Any]) -> Self:
        # Leading edge, then a window: the first op after a quiet stretch crosses
        # at once, and whatever arrives within `flush_ms` of it rides the next
        # push, read or close. A loop reporting every iteration costs one host
        # call per window instead of one per iteration.
        if not self._is_open:
            self._refuse_closed()
        self._coalesce(op)
        if self._batch_depth == 0 and (
            self._is_full() or self._since_ms(self._last_flush) >= self._flush_ms
        ):
            self.flush()
        return self

    def _since_ms(self, stamp: float | None) -> float:
        """Milliseconds since a stamp, and forever when there has not been one."""
        if stamp is None:
            return float("inf")
        return (time.monotonic() - stamp) * 1000.0

    def _is_full(self) -> bool:
        return len(self._buffer) >= _MAX_BATCH or any(
            _batch_size(op) >= _MAX_BATCH for op in self._buffer
        )

    def _coalesce(self, op: dict[str, Any]) -> None:
        """Fold this op into the last one addressing the same node, if it folds.

        Only the LAST op for that node is a candidate, so nothing reorders past
        a `clear` or a `remove` that stands between them. An `add-node` or a
        `remove-node` ends the search: it can drop the node with its group and
        add it again.
        """
        for earlier in reversed(self._buffer):
            if earlier["op"] in ("add-node", "remove-node"):
                break
            if earlier.get("node_id") != op.get("node_id"):
                continue
            if (
                earlier["op"] == op["op"]
                and op["op"] in ("set", "set-value")
                and earlier.get("is_selectable") is not False
                and op.get("is_selectable") is not False
            ):
                earlier.update(op)
                return
            if earlier["op"] == op["op"] == "append" and _merge_append(earlier, op):
                return
            break
        self._buffer.append(op)

    def flush(self) -> Self:
        """Send everything buffered. Called for you before any read or close."""
        if not self._buffer:
            return self
        ops, self._buffer = self._buffer, []
        if not self._is_open:
            self._refuse_closed()
        envelope = {"op": "patch", "view_id": self.view_id, "patch": {"ops": ops}}
        if self._is_declaring:
            # The inputs with a validator, after this patch. The host keeps only
            # the ids of nodes that the view still has.
            envelope["validators"] = sorted(self._validators)
            self._is_declaring = False
        self._settle(self._call(envelope))
        self._last_flush = time.monotonic()
        if not self._is_open:
            self._refuse_closed()
        return self

    # -- reading --------------------------------------------------------------

    def state(self) -> dict[str, Any] | None:
        """What the view looks like right now, as the surfaces paint it."""
        self.flush()
        answer = self._settle(self._call({"op": "state", "view_id": self.view_id}))
        self._last_read = time.monotonic()
        return answer.get("view")

    def changed(self) -> ChangeFuture:
        """Return a handle for the next unread view change, event, or close.

        Use `concurrent.futures.wait([watch], timeout=seconds)` to wait without
        cancelling. You can also await the handle. In the model sandbox, the
        handle is a host task that you can await. The result is `"changed"`,
        `"event"`, or `"closed"`. Read `state()` for the current picture or
        `events()` for human actions. Cancelling the handle leaves the view open.
        """
        try:
            self.flush()
        except Interrupted:
            pass
        envelope = {
            "op": "watch",
            "view_id": self.view_id,
            "after_seq": self._watch_seq,
            "after": self._cursor,
        }
        start = getattr(self._door, "changed", None)
        if start is not None:
            return start(self, envelope)
        watch = ChangeFuture(
            self._call, envelope, self._change_ready, self._door or _host.live
        )
        if self._validators and not self._is_pushed and not watch.done():
            try:
                loop = asyncio.get_running_loop()
            except RuntimeError:
                pass  # Plain callers can judge queued input with events().
            else:

                async def judge() -> None:
                    while not watch.done():
                        self._pull_validations()
                        await asyncio.sleep(0.02)

                poller = loop.create_task(judge())
                watch.add_done_callback(lambda _: poller.cancel())
        return watch

    def _change_ready(
        self, ready: _ViewReadiness, result: dict[str, JSONValue] | str | None = None
    ) -> None:
        if ready == "closed":
            self._is_open = False
            if result is not None:
                self._result = result

    def __getattr__(self, name: str) -> Never:
        if name == "sleep":
            raise AttributeError(_LIVE_WAIT_HINT)
        raise AttributeError(name)

    @property
    def is_interrupted(self) -> bool:
        """True once the human stopped watching.

        Asks the engine at most once per flush window. So a compute loop can poll it on
        every iteration and still cost one host call per tick.
        """
        if self._is_open and self._since_ms(self._last_read) >= self._flush_ms:
            try:
                self.state()
            except Interrupted:
                pass
        return not self._is_open

    @overload
    def _result_field(self, key: Literal["reason", "note"]) -> str | None: ...

    @overload
    def _result_field(self, key: Literal["is_from_human"]) -> bool | None: ...

    def _result_field(
        self, key: Literal["reason", "note", "is_from_human"]
    ) -> JSONValue:
        """One structured-verdict field, absent for a compact model result."""
        return self._result.get(key) if isinstance(self._result, dict) else None

    @property
    def reason(self) -> str | None:
        """Why the view ended, or None while open or after a compact result."""
        return self._result_field("reason")

    @property
    def is_from_human(self) -> bool:
        """True when a PERSON ended it, rather than the run itself or a deadline.

        A view is always stoppable. Nothing is asked of the human, so stopping it leaves
        nothing unanswered. This is how the run finds out that a human stopped it.
        """
        return bool(self._result_field("is_from_human"))

    @property
    def note(self) -> str | None:
        """The comment the human left with their stop, or None.

        The stop always lands. The note says WHY in their own words, and the same words
        reach the model in the verdict.
        """
        return self._result_field("note")

    @property
    def result(self) -> dict[str, Any] | str | None:
        """The structured verdict or compact model result, once ended."""
        return self._result

    # -- nodes ----------------------------------------------------------------

    def _node_state(self, node_id: str) -> dict[str, Any]:
        """The current wire map of node `node_id`, read from the host."""
        stack = list(cast("dict[str, Any]", self.state()).get("nodes") or [])
        while stack:
            node = stack.pop(0)
            if not isinstance(node, dict):
                continue
            if (node.get("id") or node.get("name")) == node_id:
                return node
            stack.extend(node.get("children") or [])
        raise KeyError(f"this view has no node {node_id!r}")

    def values(self) -> dict[str, Any]:
        """Every visible input value by node id. Secret inputs are left out."""
        found = {}
        stack = list(cast("dict[str, Any]", self.state()).get("nodes") or [])
        inputs = _input_types()
        while stack:
            node = stack.pop(0)
            if not isinstance(node, dict):
                continue
            stack.extend(node.get("children") or [])
            if node.get("type") in inputs and not node.get("is_secret"):
                found[str(node.get("id") or node.get("name"))] = node.get("value")
        return found

    def _pull_validations(self) -> None:
        answer = self._call({"op": "validations", "view_id": self.view_id})
        for raw in answer.get("validations", ()):
            self._judge(raw)

    def events(self, **options: object) -> list[LiveEvent]:
        """Drain human actions since the last read and run their callbacks."""
        if "timeout" in options:
            raise TypeError(_LIVE_WAIT_HINT)
        if options:
            raise TypeError(
                f"events() got an unexpected keyword argument {next(iter(options))!r}"
            )
        with self._event_lock:
            self.flush()
            if self._validators and not self._is_pushed:
                self._pull_validations()
            answer = self._call(
                {
                    "op": "events",
                    "view_id": self.view_id,
                    "after": self._cursor,
                    "public_only": True,
                }
            )
            if not answer.get("is_open", True):
                self._settle(answer)
            self._cursor = int(answer.get("cursor", self._cursor))
            self._watch_seq = int(answer.get("seq", self._watch_seq))
            fresh = []
            for raw in answer.get("events") or []:
                if raw.get("type") == "validate":
                    continue
                fresh.append(LiveEvent._from_wire(raw))
            if not self._is_pushed:
                for event in fresh:
                    for callback in list(self._listeners):
                        _call_sync(callback, "on_event", event)
            return fresh

    def on_event(self, callback: _EventCallback) -> _EventCallback:
        """Call `callback(event)` for each event that `events()` reads.

        A panel view opened with `vis.views.open(..., on_event=...)` gets its
        events from the host instead. Each one runs as an extension callback with
        the view session bound, also when no extension code waits on the view.
        Returns the callback, so you can use this method as a decorator.
        """
        _require_sync(callback, "on_event")
        self._listeners.append(callback)
        return callback

    def node(self, node_id: object) -> Any:
        """Return the node handle for this id (for example, `Status` or `Table`); use `isinstance` to check its type."""
        name = str(node_id)
        type_name = self._nodes.get(name)
        if not type_name:
            known = ", ".join(self._order) or "no nodes"
            raise KeyError(f"this view has no node {name!r} — it has {known}")
        if type_name == "toggle":
            handle = Toggle
        else:
            handle = Input if type_name in _input_types() else _LIVE_NODES[type_name]
        return handle(self, name, type_name)

    def __getitem__(self, node_id: object) -> Any:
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

    def _only(self, type_name: str, verb: str) -> Any:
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
    ) -> LiveView:
        """Set the text of the only status node. Raise KeyError unless the view has exactly one status node."""
        return self._only("status", "status").set(text, tone=tone, detail=detail)

    def progress(
        self,
        value: float | None = None,
        done: float | None = None,
        total: float | None = None,
    ) -> LiveView:
        """Set the bar of the only progress node. Raise KeyError unless the view has exactly one progress node."""
        return self._only("progress", "progress").set(
            value=value, done=done, total=total
        )

    def stat(
        self, stat_id: object, value_text: object, label: str, tone: str | None = None
    ) -> LiveView:
        """Add or replace a counter of the only stat node. Raise KeyError unless the view has exactly one stat node."""
        return self._only("stat", "stat").set(stat_id, value_text, label, tone=tone)

    def step(
        self,
        step_id: object,
        label: str,
        tone: str | None = None,
        detail: str | None = None,
        value: str | None = None,
    ) -> LiveView:
        """Add or replace a step of the only steps node. Raise KeyError unless the view has exactly one steps node."""
        return self._only("steps", "step").set(
            step_id, label, tone=tone, detail=detail, value=value
        )

    def write(
        self, *lines: str | Sequence[str], tone: LogTone | None = None
    ) -> LiveView:
        """Append lines to the only log node. Raise KeyError unless the view has exactly one log node."""
        return self._only("log", "write").write(*lines, tone=tone)

    def row(
        self,
        row_id: object,
        cells: Iterable[object],
        tone: str | None = None,
        parent: str | None = None,
    ) -> LiveView:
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
    ) -> LiveView:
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
    ) -> LiveView:
        """Add or replace a link of the only link node. Raise KeyError unless the view has exactly one link node."""
        return self._only("link", "link").add(
            link_id, label, target, target_kind=target_kind, tone=tone
        )

    # -- shape ----------------------------------------------------------------

    def add(self, node: Mapping[str, object], after: object = None) -> Any:
        """Add a whole node to a running view — a scan that discovers a seventh
        device should not have to have declared it.

        Return the new node handle, or this view when the node is a layout.
        """
        cleaned, found = _live_validators({"nodes": [node]})
        node = cast("list[dict[str, object]]", cleaned["nodes"])[0]
        if found:
            # A validated input declares itself with the patch that adds it.
            self._validators.update(found)
            self._is_declaring = True
        op = {"op": "add-node", "node_spec": node}
        if after is not None:
            op["after"] = str(after)
        self._push(op)
        self._flush_shape_change()
        # `after` makes the node a sibling, in the group of the named node.
        self._index([node], None if after is None else self._parents.get(str(after)))
        node_id = str(node.get("id"))
        # Adding a ROW hands back the view: layout takes no op, and the nodes it
        # arranged are addressable by their own ids.
        return self.node(node_id) if node_id in self._nodes else self

    def drop(self, node_id: object) -> Self:
        """Drop a whole node, its items with it. A group drops its nodes too."""
        gone = self._inside(str(node_id))
        if [i for i in gone if self._validators.pop(i, None) is not None]:
            self._is_declaring = True
        self._push({"op": "remove-node", "node_id": str(node_id)})
        self._flush_shape_change()
        for i in gone:
            self._nodes.pop(i, None)
            self._parents.pop(i, None)
        self._order = [i for i in self._order if i not in gone]
        return self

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

    # -- ending ---------------------------------------------------------------

    def close(
        self,
        reason: str | None = None,
        summary: str | None = None,
        error: str | None = None,
        artifact_id: str | None = None,
        selection_snapshots: Mapping[str, JSONValue] | None = None,
        model_result: str | None = None,
    ) -> dict[str, Any] | str | None:
        """End the view and answer the result the model reads.

        ``model_result`` is an optional compact string returned instead of the
        full structured verdict. The finished picture and close metadata remain
        in the durable artifact and on human-facing close events.

        ``selection_snapshots`` are finished pictures keyed by a selectable table and
        its selected rows. They are sealed only into the artifact record, so a
        reopened run can still switch rows without keeping its extension alive.

        Closing twice is a no-op that answers the first result. A `finally` that closes
        what an interrupt already closed must not overwrite the reason that the human
        chose.
        """
        if not self._is_open:
            return self._result
        try:
            self.flush()
        except Interrupted:
            return self._result
        ending = {
            "reason": reason,
            "summary": summary,
            "error": error,
            "artifact_id": artifact_id,
            "selection_snapshots": selection_snapshots,
            "model_result": model_result,
        }
        answer = self._settle(
            self._call(
                {
                    "op": "close",
                    "view_id": self.view_id,
                    "ending": {k: v for k, v in ending.items() if v is not None},
                }
            )
        )
        self._is_open = False
        self._result = answer.get("result") or self._result
        return self._result

    def __enter__(self) -> Self:
        """Return this view for a `with` block."""
        return self

    def __exit__(
        self,
        kind: type[BaseException] | None,
        error: BaseException | None,
        traceback: TracebackType | None,
    ) -> Literal[False]:
        """Close the view when the `with` block ends.

        An open view closes as "cancelled" for `asyncio.CancelledError` and as
        "failed" with the error text for another exception. A closed view keeps
        its first reason. An error from the close replaces the error of the
        block.
        """
        if error is None:
            self.close()
        elif isinstance(error, _CancelledError):
            self.close(reason="cancelled")
        else:
            # The run died mid-way and still owes the model the picture the
            # human was watching, with the reason it stopped.
            self.close(
                reason="failed",
                error=str(error) or cast("type[BaseException]", kind).__name__,
            )
        return False

    def __repr__(self) -> str:
        state = "open" if self._is_open else (self.reason or "closed")
        return f"<vis live view {self.view_id!r} {state}>"


def _app_media_type() -> str:
    """The media type of an app attachment row. The view schema owns it."""
    from blockether.vis import _contracts

    return _contracts.definition("view", "app_attachment")["contentMediaType"]


# A wire wait stays below the 30 s cap of the SDK door.
_DOOR_WAIT_MS = 25000
_DOOR_RETRIES = 5
_OWNER_PATTERN = re.compile(r"[a-z0-9][a-z0-9._-]{0,63}")
# The app door of a client extension callback: the HTTP door of its session.
_app_door: _ContextVar[Any] = _ContextVar("vis_app_door", default=None)
_log = logging.getLogger("blockether.vis")


def _is_unreachable(error: BaseException) -> bool:
    """True when `error` says that the gateway did not answer at all."""
    try:
        from blockether.vis.engine._client import TransportError
    except ImportError:
        return isinstance(error, (ConnectionError, TimeoutError))
    return isinstance(error, (TransportError, ConnectionError, TimeoutError))


def _has_ended(target: object) -> bool:
    """True when the client of door target `target` can never send a request again."""
    client = getattr(target, "client", target)
    return bool(
        getattr(client, "_closed", False) or getattr(client, "_lease_error", None)
    )


class _AppDoor:
    """Carry the app envelopes of one owner program over the SDK app door.

    `target` is a `blockether.vis.engine.Session`, whose door is
    POST /v1/sessions/:sid/apps, or an engine client, whose door is the global
    POST /v1/apps. `owner` names the program: the engine records the app owner as
    `sdk/<owner>`. A listener given at open starts a daemon thread that long-polls
    the events of that app.
    """

    def __init__(
        self,
        target: _engine_client.ExtensionSession | _engine_client.EngineClient,
        owner: str,
    ) -> None:
        import threading

        if not isinstance(owner, str) or not _OWNER_PATTERN.fullmatch(owner):
            raise ValueError(
                "owner must be 1 to 64 characters of a-z, 0-9, '.', '_' or '-' "
                f"and start with a letter or digit, got {owner!r}"
            )
        self._session = target
        self._client: Any = getattr(target, "client", target)
        # A session handle has a client; a layer is its own client.
        self._sid = (
            None
            if self._client is target
            else cast("_engine_client.ExtensionSession", target).id
        )
        self.owner = owner
        self._task_batch_key = (_AppDoor, id(self._client), self._sid, owner)
        self._stopped = set()
        # The open envelope of each app, so that a restart can open it again.
        self._declared = {}
        self._guard = threading.Lock()

    def _exchange(self, envelope: Mapping[str, object], wait_ms: int = 0) -> JSONValue:
        if self._sid is None:
            route, path = "/v1/apps", {}
        else:
            route, path = "/v1/sessions/:sid/apps", {"sid": self._sid}
        response = self._client._request(
            "POST",
            route,
            path=path,
            body={"owner": self.owner, "envelope": envelope},
            timeout=None if wait_ms <= 0 else wait_ms / 1000 + 30,
        )
        return response.json() if response.content else None

    def _post(self, envelope: Mapping[str, object], wait_ms: int = 0) -> dict[str, Any]:
        answer = self._exchange(envelope, wait_ms)
        return answer if isinstance(answer, dict) else {}

    def __call__(self, text: str, listener: _WireListener | None = None) -> str:
        envelope = json.loads(text)
        op = envelope.get("op")
        if op == "_task_await_batch":
            return json.dumps(self._exchange(envelope))
        wait_ms = int(envelope.get("timeout_ms") or 0) if op == "watch-result" else 0
        answer = self._post(envelope, wait_ms)
        if op == "patch" and "validators" in envelope:
            # A restart opens the app again with the validators that it has now.
            with self._guard:
                declared = self._declared.get(str(envelope.get("view_id") or ""))
                if declared is not None:
                    declared["validators"] = list(envelope["validators"])
        if op in ("close", "archive"):
            with self._guard:
                self._stopped.add(str(envelope.get("view_id") or ""))
        if op == "open" and answer.get("view_id"):
            view_id = str(answer["view_id"])
            with self._guard:
                self._declared[view_id] = envelope
            if listener is not None:
                self.follow(view_id, listener, int(answer.get("events_cursor") or 0))
        return json.dumps(answer)

    def follow(
        self, view_id: str, listener: _WireListener, cursor: int = 0
    ) -> threading.Thread:
        """Give each event of app `view_id` after `cursor` to `listener` on a daemon thread."""
        import threading

        thread = threading.Thread(
            target=self._poll,
            args=(view_id, listener, cursor),
            name=f"vis-app-{view_id}",
            daemon=True,
        )
        thread.start()
        return thread

    def _is_stopped(self, view_id: str) -> bool:
        with self._guard:
            return view_id in self._stopped

    def _poll(self, view_id: str, listener: _WireListener, cursor: int = 0) -> None:
        failures, lost = 0, 0
        while not self._is_stopped(view_id):
            envelope = {"op": "events", "view_id": view_id, "after": cursor}
            try:
                answer = self._post(
                    dict(envelope, timeout_ms=_DOOR_WAIT_MS), _DOOR_WAIT_MS
                )
            except Exception as error:
                if _has_ended(self._session):
                    _log.error(
                        "vis app %s: the event poll stopped, its client ended: %s",
                        view_id,
                        error,
                    )
                    return
                if not _is_unreachable(error):
                    failures += 1
                    if self._gives_up(view_id, error, failures):
                        return
                    time.sleep(min(5.0, 0.5 * failures))
                    continue
                # The gateway is away, for example while it restarts: wait for it.
                lost += 1
                if lost == 1 or lost % 10 == 0:
                    _log.warning(
                        "vis app %s: the gateway is not reachable (%d tries), "
                        "retrying: %s",
                        view_id,
                        lost,
                        error,
                    )
                time.sleep(min(5.0, 0.5 * lost))
                continue
            failures, lost = 0, 0
            if answer.get("is_stale"):
                # A restart dropped this owner: open the app again by its key.
                adopted = self._adopt(view_id)
                if adopted is None:
                    return
                cursor = adopted
                continue
            # An events cursor never goes back, except after a restart.
            cursor = int(answer.get("cursor") or 0)
            for raw in answer.get("events") or []:
                try:
                    listener(raw)
                except Exception:
                    _log.exception("vis app %s: an on_event callback failed", view_id)
            if not answer.get("is_open", True):
                return

    @staticmethod
    def _gives_up(view_id: str, error: Exception, failures: int) -> bool:
        """Log one failed poll. True when the poll must stop."""
        if (
            getattr(error, "status", None) in (400, 403, 404)
            or failures >= _DOOR_RETRIES
        ):
            _log.error(
                "vis app %s: the event poll stopped after %d failures: %s",
                view_id,
                failures,
                error,
                exc_info=True,
            )
            return True
        _log.warning("vis app %s: an event poll failed, retrying: %s", view_id, error)
        return False

    def _adopt(self, view_id: str) -> int | None:
        """Open app `view_id` again with its declaration after a gateway restart.

        Answers the events cursor to read from, or None when the app cannot come
        back: only a declaration with a key finds its app again.
        """
        with self._guard:
            envelope = self._declared.get(view_id)
        if not envelope or not (envelope.get("view") or {}).get("key"):
            _log.error(
                "vis app %s: the gateway restarted and the app has no key, so this "
                "program cannot open it again; the event poll stopped. Give "
                "vis.ui.app(..., key=...) a key to keep an app across restarts.",
                view_id,
            )
            return None
        try:
            answer = self._post(envelope)
        except Exception as error:
            _log.error(
                "vis app %s: the app could not be opened again after a gateway "
                "restart; the event poll stopped: %s",
                view_id,
                error,
                exc_info=True,
            )
            return None
        if str(answer.get("view_id") or "") != view_id:
            _log.error(
                "vis app %s: opening the key again gave app %s, not this app; the "
                "event poll stopped",
                view_id,
                answer.get("view_id"),
            )
            return None
        _log.info("vis app %s: opened again after a gateway restart", view_id)
        return int(answer.get("events_cursor") or 0)


def _receipt_stages() -> list[str]:
    """The stages of one Send receipt, in order. The view schema owns them.

    The host refuses a step back.
    """
    from blockether.vis import _contracts

    return _contracts.definition("view", "submission_status")["enum"]


def _app_hook_part(scope: Mapping[str, object], qualname: str) -> object:
    """The value that dotted `qualname` names in namespace `scope`."""
    first, *rest = qualname.split(".")
    value = scope[first]
    for part in rest:
        value = getattr(value, part)
    return value


def _app_hook_ref(
    name: str,
    fn: Callable[[LiveAttachment], object] | Callable[[dict[str, JSONValue]], object],
) -> str:
    """The name that finds app hook `fn` again after a reload ended this process.

    The name is `module:qualname`. The module is empty for a function of the
    extension file: the module name of that file changes with each load, so its
    namespace finds the name.
    """
    _require_sync(fn, name)
    qualname = getattr(fn, "__qualname__", None) or ""
    scope = getattr(fn, "__globals__", None)
    found = None
    if isinstance(scope, dict) and qualname and "<" not in qualname:
        try:
            found = _app_hook_part(scope, qualname)
        except (KeyError, AttributeError):
            found = None
    if not isinstance(scope, dict) or found is not fn:
        raise TypeError(
            f"{name} must be a function at module level: after a reload, Vis "
            "finds it by its name in the new code"
        )
    # The host gives `__vis_ext_dir__` to the module of an extension file.
    module = "" if "__vis_ext_dir__" in scope else fn.__module__
    return f"{module}:{qualname}"


def _app_hook_function(
    ref: object, scope: Mapping[str, object]
) -> Callable[..., object]:
    """The function that `ref` from `_app_hook_ref` names in the loaded code.

    `scope` is the namespace of the extension file.
    """
    module, _, qualname = str(ref).partition(":")
    if module:
        import importlib

        scope = vars(importlib.import_module(module))
    try:
        found = _app_hook_part(scope, qualname)
    except (KeyError, AttributeError):
        found = None
    if not callable(found):
        raise LookupError(
            f"the loaded code has no function {qualname!r} for an app hook"
        )
    return found


class LiveAttachment(LiveView):
    """An app: a live view that is attached to the session and keeps its state.

    `vis.attachments.create(vis.ui.app(title, *nodes))` opens one and answers this handle. The app
    stays in the session after the call returns, also across gateway restarts. People
    use it in the TUI and in the Companion app with the same `vis.ui` components. They
    save drafts, and each Send gives a receipt in `submissions()`. The owner answers
    with `reply(...)` and moves a receipt with `set_status(...)`.

    `id` is the app identity. `vis.attachments.create(row)` with the app row from
    `vis.attachments.list()` answers a new handle for the same app, also after a restart.

    An app has two hooks. `on_event(event)` gets each event of a person. In an
    extension, `on_reload(app)` runs after a reload disconnected the app, and opens
    the app with its key again.
    """

    def __init__(
        self,
        request: Mapping[str, object],
        flush_ms: int | None = None,
        on_event: Callable[[LiveEvent], object] | None = None,
        door: _LiveDoor | None = None,
        on_reload: Callable[[LiveAttachment], object] | None = None,
    ) -> None:
        import threading

        # A client extension callback binds the HTTP door of its session.
        self._door = door if door is not None else _app_door.get()
        self._lock = threading.RLock()
        self._hooks = {}
        if on_reload is not None:
            if self._door is not None:
                raise TypeError(
                    "on_reload is only for an extension that Vis loads: a reload "
                    "does not end an SDK program or the py3 sandbox"
                )
            if not str(request.get("key") or "").strip():
                raise ValueError(
                    "on_reload needs an app with a key: only the key opens the "
                    "same app again"
                )
            self._hooks["reload"] = _app_hook_ref("on_reload", on_reload)
        super().__init__(request, flush_ms=flush_ms, on_event=on_event)

    def _open_envelope(self, request: Mapping[str, object]) -> dict[str, object]:
        envelope = super()._open_envelope(request)
        if self._hooks:
            envelope["hooks"] = dict(self._hooks)
        return envelope

    @classmethod
    def _from(
        cls,
        source: Mapping[str, Any],
        door: _LiveDoor | None = None,
        on_event: Callable[[LiveEvent], object] | None = None,
        on_reload: Callable[[LiveAttachment], object] | None = None,
    ) -> Self:
        """The handle of app declaration or app attachment row `source`."""
        import threading

        if not isinstance(source, Mapping):
            raise TypeError(
                "an app is a vis.ui.app(...) declaration or an app attachment row"
            )
        if source.get("media_type") == _app_media_type():
            view_id = str(source.get("view_id") or "").strip()
            if not view_id:
                raise ValueError("this app attachment row has no view_id")
            if on_reload is not None:
                raise TypeError(
                    "on_reload needs the app declaration: open the declaration "
                    "with its key again"
                )
            handle = cls.__new__(cls)
            handle._door = door if door is not None else _app_door.get()
            handle._lock = threading.RLock()
            handle._prepare(None)
            handle.view_id = view_id
            handle.state()
            if on_event is not None:
                follow = getattr(handle._door, "follow", None)
                if follow is None:
                    raise TypeError(
                        "on_event with an app row needs an SDK app door: open the "
                        "declaration with its key again to get events"
                    )
                handle.on_event(on_event)
                handle._is_pushed = True
                follow(view_id, handle._host_event)
            return handle
        if source.get("placement") != "attachment":
            raise TypeError(
                "an app declaration has placement 'attachment': build it with vis.ui.app(...)"
            )
        request = dict(source)
        flush_ms = request.pop("flush_ms", None)
        return cls(
            request,
            flush_ms=flush_ms,
            on_event=on_event,
            door=door,
            on_reload=on_reload,
        )

    def _push(self, op: dict[str, Any]) -> Self:
        # An event callback can patch the app from the poller thread.
        with self._lock:
            return super()._push(op)

    def flush(self) -> Self:
        """Send everything buffered. Called for you before any read or close."""
        with self._lock:
            return super().flush()

    @property
    def id(self) -> str:
        """The app identity: the view id that every surface and record uses."""
        return self.view_id

    def _app_call(self, envelope: Mapping[str, object]) -> dict[str, Any]:
        """Cross one app op. An answer without `is_open` keeps the open state."""
        self.flush()
        answer = self._call({k: v for k, v in envelope.items() if v is not None})
        if "is_open" in answer:
            self._is_open = bool(answer["is_open"])
        self._observe_patch(answer)
        return answer

    def reply(
        self,
        node_id: object,
        body: str,
        *,
        thread_id: object = None,
        anchor: Mapping[str, JSONValue] | None = None,
        item_id: object = None,
        submission_id: object = None,
    ) -> dict[str, Any]:
        """Answer people in a thread of node `node_id`, as the owner of the app.

        `thread_id` names an existing thread. On a diff without it, `anchor`
        (`{"path", "side", "line"}`) starts a thread on that line. Add
        `start_line` for a range of lines: `line` is then the last line. When the
        range starts on the other side, `start_side` names that side. On a canvas,
        `item_id` starts a thread on that item. `submission_id` names the Send that you answer, and its receipt moves to `answered`. The
        host sets the author. Answers `thread_id`, `message_id` and the new `seq`.
        """
        if not isinstance(body, str):
            raise TypeError("reply body must be a string")
        from blockether.vis import _contracts

        if _contracts.blank_live_text(body):
            raise ValueError("reply body must not be blank")
        return self._app_call(
            {
                "op": "reply",
                "view_id": self.view_id,
                "node_id": str(node_id),
                "body": body,
                "thread_id": None if thread_id is None else str(thread_id),
                "anchor": anchor,
                **({"item_id": str(item_id)} if item_id is not None else {}),
                "submission_id": None if submission_id is None else str(submission_id),
            }
        )

    def set_status(
        self, submission_id: object, status: str, *, note: str | None = None
    ) -> dict[str, Any] | None:
        """Move the receipt of Send `submission_id` to `status`, and answer it.

        `status` is `delivered`, `processing`, `answered` or `failed`. People see the
        stage, and `note` (at most 500 characters) tells them why.
        """
        stages = _receipt_stages()
        if status not in stages:
            raise ValueError(
                f"status must be one of {', '.join(stages)}, got {status!r}"
            )
        answer = self._app_call(
            {
                "op": "submission",
                "view_id": self.view_id,
                "submission_id": str(submission_id),
                "status": status,
                "note": note,
            }
        )
        return answer.get("submission")

    def submissions(self, status: str | None = None) -> list[dict[str, Any]]:
        """The Send receipts of this app, oldest first, as dicts.

        Each has `id`, `idempotency_key`, `status`, `created_at` and `updated_at`,
        and `node_id`, `values`, `comments`, `revision` or `note` when it has them.
        With `status`, only the receipts in that stage.
        """
        stages = _receipt_stages()
        if status is not None and status not in stages:
            raise ValueError(
                f"status must be one of {', '.join(stages)}, got {status!r}"
            )
        receipts = [dict(r) for r in (self.state() or {}).get("submissions") or []]
        return [r for r in receipts if status is None or r.get("status") == status]

    def submission(self, submission_id: object) -> dict[str, Any]:
        """One Send receipt by id. An unknown id raises KeyError."""
        wanted = str(submission_id)
        for receipt in self.submissions():
            if receipt.get("id") == wanted:
                return receipt
        raise KeyError(f"this app has no submission {wanted!r}")

    def thread(self, node_id: object, thread_id: str | None = None) -> dict[str, Any]:
        """One thread as a dict: `id`, `anchor`, `messages`, `draft`, `is_resolved`.

        A thread node is its own thread. On a diff or a canvas, `thread_id`
        names the thread. A canvas thread has an `item_id`.
        """
        node = self._node_state(str(node_id))
        if node.get("type") == "thread":
            keys = ("id", "anchor", "messages", "draft", "is_resolved")
            return {k: node[k] for k in keys if k in node}
        for found in node.get("threads") or []:
            if found.get("id") == thread_id:
                return dict(found)
        raise KeyError(f"node {node_id!r} has no thread {thread_id!r}")

    def set_shortcuts(
        self, shortcuts: Sequence[Mapping[str, JSONValue]]
    ) -> dict[str, Any]:
        """Replace the shortcuts of this app with `vis.ui.app.shortcut(...)` values.

        An empty list removes every shortcut. Answers the new `seq`.
        """
        shortcuts = _shortcut_list(shortcuts)
        return self._app_call(
            {
                "op": "patch",
                "view_id": self.view_id,
                "patch": {"ops": [{"op": "shortcuts", "shortcuts": shortcuts}]},
            }
        )

    def log(self, message: str, level: str = "info", detail: str | None = None) -> Self:
        """Write one entry to the debug log of this app, for the Log panel.

        `level` is debug, info, warn or error. `detail` holds more text, for
        example a stack trace. The host stamps the time and keeps the newest
        entries. A long text is cut. The entry rides the next push, like a patch.
        """
        return self._push(_log_op(message, level, detail))

    def _callback_failed(self, error: Exception) -> None:
        """Log a failed `on_event` callback in the app and keep serving events."""
        import traceback

        _log.error(
            "vis app %s: an on_event callback failed", self.view_id, exc_info=error
        )
        detail = "".join(traceback.format_exception(error))
        try:
            self._push(
                _log_op(
                    f"An on_event callback failed: {type(error).__name__}: {error}",
                    "error",
                    detail,
                )
            )
            self.flush()
        except Exception:
            _log.exception(
                "vis app %s: the failure did not reach its log", self.view_id
            )

    def set_agent_note(self, text: str) -> dict[str, Any]:
        """Tell the model the current state of this app, in plain text.

        The model reads the newest note with the next user message, also when no
        event reached the agent. A blank text removes the note. Answers the new
        `seq`.
        """
        text = _agent_note_text(text)
        return self._app_call(
            {
                "op": "patch",
                "view_id": self.view_id,
                "patch": {"ops": [{"op": "agent-note", "text": text}]},
            }
        )

    def run(self, callback: Callable[[LiveEvent], object]) -> int:
        """Serve events with `callback(event)` in a synchronous program.

        Return the number of events served when the app closes, the callback
        returns `False`, or the program receives KeyboardInterrupt.
        """
        try:
            asyncio.get_running_loop()
        except RuntimeError:
            pass
        else:
            raise RuntimeError(
                "Use an await asyncio.wait([app.changed()]) loop, then call app.events()."
            )
        _require_sync(callback, "LiveAttachment.run")
        served = 0
        watch = None
        try:
            while self._is_open:
                watch = self.changed()
                _wait_futures([watch])
                for event in self.events():
                    served += 1
                    if (
                        _call_sync(callback, "LiveAttachment.run callback", event)
                        is False
                    ):
                        return served
                if watch.result() == "closed":
                    break
        except KeyboardInterrupt:
            if watch is not None:
                watch.cancel()
        return served

    def archive(self) -> dict[str, Any]:
        """Close the app and keep it only in the archived list of its session.

        The record stays readable. A second archive changes nothing.
        """
        answer = self._app_call({"op": "archive", "view_id": self.view_id})
        self._is_open = False
        return answer

    def __repr__(self) -> str:
        state = "open" if self._is_open else "closed"
        return f"<vis app {self.view_id!r} {state}>"


def _merge_append(earlier: dict[str, Any], op: dict[str, Any]) -> bool:
    """Fold `op`'s items into `earlier`, or answer False when they do not fold."""
    if earlier.get("tone") != op.get("tone"):
        return False
    keys = [k for k in earlier if k not in ("op", "node_id", "tone")]
    other = [k for k in op if k not in ("op", "node_id", "tone")]
    if set(keys) | set(other) <= {"objects", "meshes"}:
        # A scene applies meshes before objects, so one append carries both. An
        # object change merges onto the change before it, like the engine merge.
        for key in ("meshes", "objects"):
            merged = {}
            for item in list(earlier.get(key) or []) + list(op.get(key) or []):
                old = merged.get(item.get("id"), {}) if key == "objects" else {}
                merged[item.get("id")] = {**old, **item}
            if merged:
                earlier[key] = list(merged.values())
        return True
    if len(keys) != 1 or keys != other:
        return False
    key = keys[0]
    if key == "lines":
        earlier[key] = list(earlier[key]) + list(op[key])
        return True
    merged = {}
    for item in list(earlier[key]) + list(op[key]):
        # A repeated id keeps its POSITION and takes the newest values, which is
        # exactly what the engine's upsert does.
        merged[item.get("id")] = item
    earlier[key] = list(merged.values())
    return True


class LiveOptions(TypedDict, total=False):
    """The options of `vis.views.open`."""

    description: str | None
    source: str | None
    session_id: str | None
    channel_ids: Sequence[str] | None
    flush_ms: int | None
    shortcuts: Sequence[Mapping[str, object]] | None
    timeout_ms: int | None
    settings_name: str | None
    surfaces: Mapping[str, str | bool] | None
    icon: str | None
    scope: str | None
    is_persistent: bool | None
    agent_note: str | None
    header: Sequence[str] | None


@overload
def _live(
    title: object,
    nodes: Iterable[Mapping[str, object]],
    placement: Literal["attachment"],
    key: object = None,
    on_event: Callable[[LiveEvent], object] | None = None,
    **options: Unpack[LiveOptions],
) -> LiveAttachment: ...


@overload
def _live(
    title: object,
    nodes: Iterable[Mapping[str, object]],
    placement: object = None,
    key: object = None,
    on_event: Callable[[LiveEvent], object] | None = None,
    **options: Unpack[LiveOptions],
) -> LiveView: ...


def _live(
    title: object,
    nodes: Iterable[Mapping[str, object]],
    placement: object = None,
    key: object = None,
    on_event: Callable[[LiveEvent], object] | None = None,
    **options: Unpack[LiveOptions],
) -> LiveView:
    """Open a live view and answer the handle that drives it.

    View options: description, source, session_id, channel_ids, plus `flush_ms`
    for the batching window. EVERY key is a snake_case string, exactly as
    `vis.views.ask` documents. There is no cancellable flag: a human can always stop
    watching, and the verdict says they did (`is_from_human`) and why (`note`).

    `placement` is `inline` (the default), `attachment` (an app, which answers a
    `LiveAttachment`) or `panel` (the side panel of one session). Only extension code opens a panel view, and it needs a `key`:
    the extension and the key own one view, so opening the same key again
    replaces it. Such a view stays open after the call returns. It
    closes on `close()` or when the extension unloads. `on_event(event)` then
    runs for each human change, submit or activate, with the view session bound.

    The view is mounted at once and nothing blocks — use it as a context
    manager so it closes itself:

        with vis.views.open('Deploy', [vis.ui.steps('plan', steps=[...])]) as view:
            view['plan'].set('build', 'Build', tone='running')

    Closing answers the verdict: `is_completed`, `reason`, the finished picture
    as data, and whatever `summary` the extension chose to end with.
    """
    flush_ms = options.pop("flush_ms", None)
    request: dict[str, Any] = {str(k): v for k, v in options.items()}
    request["title"] = str(title)
    request["nodes"] = list(nodes)
    if placement is not None:
        request["placement"] = str(placement)
    if key is not None:
        request["key"] = str(key)
    if request.get("shortcuts") is not None:
        request["shortcuts"] = _shortcut_list(request["shortcuts"])
    handle = LiveAttachment if request.get("placement") == "attachment" else LiveView
    return handle(request, flush_ms=flush_ms, on_event=on_event)


# -- Extension live-view test harness -----------------------------------------


class _DeliveringLock:
    """A reentrant lock that calls `on_free` each time its owner frees it fully.

    The recorder gives listener events there, outside its lock: a listener can take
    the app's own lock, which a producer thread holds while it waits for this lock.
    """

    def __init__(self, on_free: Callable[[], None]) -> None:
        import threading

        self._lock = threading.RLock()
        self._depth = 0
        self._on_free = on_free

    def acquire(self, blocking: bool = True, timeout: float = -1) -> bool:
        if self._lock.acquire(blocking, timeout):
            self._depth += 1
            return True
        return False

    __enter__ = acquire

    def release(self) -> None:
        self._depth -= 1
        is_free = self._depth == 0
        self._lock.release()
        if is_free:
            self._on_free()

    def __exit__(
        self,
        kind: type[BaseException] | None,
        error: BaseException | None,
        traceback: TracebackType | None,
    ) -> Literal[False]:
        try:
            self.release()
        except Exception as listener_error:
            if error is None:
                raise
            # The error of the `with` body goes on; the listener error is a note on it.
            error.add_note(f"a live listener also failed: {listener_error!r}")
        return False

    def locked(self) -> bool:
        return self._depth > 0

    def _is_owned(self) -> bool:
        return self._lock._is_owned()  # type: ignore[attr-defined]

    def _release_save(self) -> tuple[int, tuple[int, int]]:
        depth, self._depth = self._depth, 0
        return depth, self._lock._release_save()  # type: ignore[attr-defined]

    def _acquire_restore(self, saved: tuple[int, tuple[int, int]]) -> None:
        depth, inner = saved
        self._lock._acquire_restore(inner)  # type: ignore[attr-defined]
        self._depth = depth


_CopiedJSON = TypeVar("_CopiedJSON", bound="JSONValue")


class _RecordedPatch(TypedDict, total=False):
    ops: list[dict[str, JSONValue]]


class _RecordedEnvelope(TypedDict, total=False):
    op: str
    patch: _RecordedPatch


class _LiveRecorder:
    """An isolated in-memory live host for testing any extension live view.

    ``live`` records only envelopes emitted by the extension. ``host_live`` and
    the ``select``/``close`` helpers simulate surface or human actions against the
    same materialized view without publishing fixture data into a Vis session.

    The recorder is strict: it checks each opened view and each patched view with
    the check that Vis uses. A fault of the whole view, or a patch that breaks a
    node, raises RuntimeError, as Vis does. A node fault in an opened view, which
    Vis shows as an error card, raises AssertionError, so a test fails there. ``view_json()`` gives the current view
    as JSON for ``python -m blockether.vis.live_check``. ``extension`` names the
    extension that owns the view: Vis writes it as the author of each message of the
    owner. Without it the author is the agent, as in Vis.
    """

    # How long a submit waits for the owner to judge its inputs, as in Vis.
    _validate_wait_s = 5.0

    def __init__(
        self,
        inner: Host,
        view_id: object = "test-live-view",
        extension: str | None = None,
    ) -> None:
        import threading

        from blockether.vis import _contracts

        # Listener events wait in the outbox of the thread that made them until that
        # thread frees the lock, so each event reaches the listener on its own thread.
        self._outbox = threading.local()
        self._condition = threading.Condition(_DeliveringLock(self._deliver))  # type: ignore[arg-type]
        self._change_watches = _LocalLiveWatches(
            self._condition, self._ready, lambda: self._result
        )
        self._inner = inner
        # Vis writes the owner extension, or the agent, on each message of the owner.
        self._author = _contracts.owner_author(extension)
        self.said: list[_RecordedEnvelope] = []
        self.view_id: str = str(view_id)
        self._view = None
        self._result = None
        self._seq = 0
        self._events = []
        self._cursor = 0
        self._listener = None

    def __getattr__(self, name: str) -> Any:
        return getattr(self._inner, name)

    @staticmethod
    def _copy(value: _CopiedJSON) -> _CopiedJSON:
        import json

        return json.loads(json.dumps(value))

    @staticmethod
    def _nodes(nodes: Iterable[dict[str, Any]] | None) -> Iterator[dict[str, Any]]:
        for node in nodes or []:
            yield node
            yield from _LiveRecorder._nodes(node.get("children"))

    @staticmethod
    def _check_faults(view: object, *, is_patch: bool) -> None:
        """Raise as Vis for a view fault or a patch fault; fail the test for a node fault."""
        from blockether.vis import _contracts

        faults = _contracts.live_view_faults(view, is_declaration=not is_patch)
        if faults.view or (is_patch and faults.nodes):
            # Vis raises VisToolError, a RuntimeError, so the recorder does too.
            prefix = _contracts.PATCH_REFUSAL if is_patch else _contracts.VIEW_REFUSAL
            raise RuntimeError(prefix + "; ".join(faults.lines()))
        if faults.nodes:
            raise AssertionError(
                "Vis shows these nodes as error cards:\n"
                + "\n".join(faults.nodes.values())
            )

    def view_json(self) -> str:
        """The current view as JSON text, for example to save it for `live_check`."""
        import json

        return json.dumps(self._open_view(), indent=2, sort_keys=True)

    def _open_view(self) -> dict[str, Any]:
        """Return the materialized view; a test must open one first."""
        if self._view is None:
            raise AssertionError("no test live view is open")
        return self._view

    def node(self, node_id: str) -> dict[str, Any]:
        """Return one materialized node by id, at any depth."""
        return next(
            node
            for node in self._nodes(self._open_view().get("nodes"))
            if node.get("id") == node_id
        )

    def _materialize(self, view: dict[str, Any]) -> dict[str, Any]:
        from blockether.vis import _contracts

        view = self._copy(view)
        # The schema owns the defaults; the recorder adds only what the host writes.
        view["nodes"] = [_contracts.fill_live_node(n) for n in view.get("nodes") or []]
        for node in self._nodes(view.get("nodes")):
            _contracts.normalize_canvas_ids(node)
            _contracts.stamp_live_threads(node, int(time.time() * 1000), self._author)
            kind = node.get("type")
            if kind == "log":
                node["lines"] = [_log_text(line) for line in node.get("lines", [])]
                node["total_lines"] = len(node["lines"])
            elif kind == "image":
                self._check_image(node)
            elif kind == "button":
                complaint = _contracts.button_variant_error(node.get("variant"))
                if complaint:
                    # Vis raises VisToolError, a RuntimeError, so the recorder does too.
                    raise RuntimeError(f"button {node.get('id')} - {complaint}")
                node["clicks"] = 0
            elif kind == "card" and node.get("is_selectable"):
                node["clicks"] = 0
            elif kind in _contracts.input_types():
                node["is_secret"] = kind in _contracts.secret_input_types()
            elif kind == "scene":
                complaint = _contracts.scene_node(node)
                if complaint:
                    raise AssertionError(complaint)
            elif kind == "timeline":
                self._check_lanes(node)
        return view

    @staticmethod
    def _check_image(node: dict[str, Any]) -> None:
        # As the engine: the schema, then each picture, which takes its header size.
        # Vis raises VisToolError, a RuntimeError, so the recorder does too.
        from blockether.vis import _contracts

        found = _contracts.problems("view", "component", node)
        try:
            if found:
                raise ValueError(" ".join(found))
            node.update(_contracts.read_picture(node))
            if node.get("before") is not None:
                node["before"] = _contracts.read_picture(node["before"])
        except ValueError as error:
            raise RuntimeError(f"image {node.get('id')}: {error}") from None

    def _check_pictures(self) -> None:
        from blockether.vis import _contracts

        nodes = cast("list[dict[str, Any]]", self._open_view().get("nodes"))
        complaint = _contracts.picture_budget_error(
            nodes
        ) or _contracts.media_budget_error(nodes)
        if complaint:
            raise RuntimeError(complaint)

    @staticmethod
    def _check_lanes(node: dict[str, Any]) -> None:
        from blockether.vis import _contracts

        # Vis raises VisToolError, a RuntimeError, so the recorder does too.
        try:
            node["lanes"] = _contracts.checked_lanes(node.get("lanes") or [])
        except ValueError as error:
            raise RuntimeError(f"timeline {node.get('id')}: {error}") from None

    def picture(self) -> dict[str, Any]:
        """Return the terminal, layout-free picture surfaces and the model read."""
        from blockether.vis import _contracts

        picture = self._copy(cast("dict[str, Any]", self._view))
        picture.pop("seq", None)
        leaves = []
        for node in self._nodes(picture.get("nodes")):
            if _contracts.is_layout(node.get("type")):
                continue
            node.pop("selected_ids", None)
            node.pop("is_selectable", None)
            leaves.append(node)
        picture["nodes"] = leaves
        return picture

    def _ready(self, after_seq: int, after: int) -> _ViewReadiness | None:
        if self._result is not None:
            return "closed"
        if any(e["seq"] > after and e["type"] != "validate" for e in self._events):
            return "event"
        if self._seq > after_seq:
            return "changed"
        return None

    def host_live(self, envelope_json: str) -> str:
        """Apply an envelope without recording it as extension output."""
        import json

        envelope = json.loads(envelope_json)
        op = envelope.get("op")
        with self._condition:
            if op == "_task_await_batch":
                return json.dumps(
                    _view_watch_batch(envelope, self._change_watches.call)
                )
            if op in {"watch", "watch-result", "unwatch"}:
                return json.dumps(self._change_watches.call(envelope))
            if op == "events" and envelope.get("timeout_ms", 0) > 0:
                after = envelope.get("after", 0)
                self._condition.wait_for(
                    lambda: self._result is not None or self._cursor > after,
                    timeout=envelope["timeout_ms"] / 1000,
                )
            if op == "open":
                self._change_watches.notify(closed=True)
            answer = self._dispatch_live(envelope)
            if op in {"patch", "close", "validated"}:
                self._change_watches.notify()
            return answer

    def _dispatch_live(self, envelope: dict[str, Any]) -> str:
        import json

        action = envelope.get("op")
        if action == "open":
            self._check_faults(envelope.get("view"), is_patch=False)
            self._view = self._materialize(envelope["view"])
            self._check_pictures()
            self._declared = set(envelope.get("validators") or [])
            self._verdicts = {}
            self._result = None
            self._seq = 0
            self._view["seq"] = self._seq
            answer = {
                "view_id": self.view_id,
                "is_open": True,
                "view": self._view,
                "events_cursor": self._cursor,
            }
        elif self._result is not None:
            answer = {"view_id": self.view_id, "is_open": False, "result": self._result}
        elif action == "patch":
            from blockether.vis import _contracts

            refusal = _contracts.live_patch_refusal(
                envelope.get("patch"), self.view_id, self._seq
            )
            if refusal:
                raise RuntimeError(refusal)
            # As the host does: a refused patch leaves the view as it was.
            candidate = self._copy(self._open_view())
            try:
                _contracts.apply_live_ops(
                    candidate,
                    envelope["patch"]["ops"],
                    kept=lambda spec: self._materialize({"nodes": [spec]})["nodes"][0],
                    at=int(time.time() * 1000),
                    author=self._author,
                )
            except ValueError as error:
                # Vis raises VisToolError, a RuntimeError, so the recorder does too.
                raise RuntimeError(str(error)) from None
            before, self._view = self._view, candidate
            try:
                self._check_pictures()
            except Exception:
                self._view = before
                raise
            if "validators" in envelope:
                self._declared = set(envelope["validators"] or [])
            # As the host does: a validator stays only while its input is in the view.
            self._declared &= {
                str(node.get("id") or node.get("name"))
                for node in self._nodes(self._open_view().get("nodes"))
            }
            self._seq += 1
            self._open_view()["seq"] = self._seq
            answer = {"view_id": self.view_id, "is_open": True, "seq": self._seq}
        elif action == "state":
            answer = {"view_id": self.view_id, "is_open": True, "view": self._view}
        elif action == "events":
            after = envelope.get("after", 0)
            answer = {
                "view_id": self.view_id,
                "is_open": True,
                "cursor": self._cursor,
                "seq": self._seq,
                "events": [
                    e
                    for e in self._events
                    if e["seq"] > after
                    and (not envelope.get("public_only") or e["type"] != "validate")
                ],
            }
        elif action == "validations":
            questions = [e for e in self._events if e["type"] == "validate"]
            self._events = [e for e in self._events if e["type"] != "validate"]
            answer = {"validations": questions}
        elif action == "validated":
            request_id = str(envelope.get("request_id") or "")
            is_waiting = (
                request_id in self._verdicts and self._verdicts[request_id] is None
            )
            if is_waiting:
                self._verdicts[request_id] = dict(envelope.get("errors") or {})
            answer = {
                "view_id": self.view_id,
                "is_open": True,
                "is_accepted": is_waiting,
            }
        elif action == "close":
            ending = envelope.get("ending") or {}
            reason = ending.get("reason") or "completed"
            verdict = {
                "view_id": self.view_id,
                "reason": reason,
                "is_completed": reason == "completed",
                "is_from_human": False,
                "view": self.picture(),
                "elided": [],
            }
            verdict.update(
                {
                    k: self._copy(v)
                    for k, v in ending.items()
                    if k not in verdict and k != "model_result"
                }
            )
            self._result = ending.get("model_result", verdict)
            answer = {"view_id": self.view_id, "is_open": False, "result": self._result}
        else:
            raise AssertionError(f"unsupported test live envelope: {envelope!r}")
        return json.dumps(answer)

    def live(self, envelope_json: str, listener: _WireListener | None = None) -> str:
        """Record and apply one envelope emitted by the extension.

        A `listener` gets each simulated event of a panel view, as the
        host gives it to `on_event` callbacks.
        """
        import json

        if listener is not None:
            self._listener = listener
        self.said.append(json.loads(envelope_json))
        return self.host_live(envelope_json)

    def activate(self, node_id: str) -> dict[str, Any]:
        """Simulate an accepted operator press and wake state() waiters."""

        with self._condition:
            node = self.node(node_id)
            is_card = node.get("type") == "card" and node.get("is_selectable")
            is_dialog = node.get("type") == "dialog" and node.get("is_open")
            if (
                self._result is not None
                or (node.get("type") != "button" and not is_card and not is_dialog)
                or node.get("is_disabled")
            ):
                raise AssertionError(
                    "only an enabled button, a selectable card or an open dialog "
                    "in an open view can be activated"
                )
            # The host counts the press, or closes the dialog, before a callback sees
            # it: the callback can repaint the view and remove this node.
            change = (
                {"is_open": False}
                if is_dialog
                else {"clicks": node.get("clicks", 0) + 1}
            )
            answer = self._patch_ops([{"op": "set", "node_id": node_id, **change}])
            self._event("activate", node_id)
        return answer

    def press_shortcut(self, key: str) -> dict[str, Any]:
        """Simulate a press of app shortcut `key`, as a surface sends it.

        An `action` shortcut queues a `shortcut` event with `action` and `key`. A
        `node_id` shortcut presses that button or selectable card and answers its
        `node_id`; a disabled button answers `reason` `disabled`. An unbound key
        answers `reason` `unbound`; a closed app answers `closed`.
        """
        with self._condition:
            if self._result is not None:
                return {"is_accepted": False, "reason": "closed", "key": key}
            bound = next(
                (
                    s
                    for s in self._open_view().get("shortcuts") or []
                    if s.get("key") == key
                ),
                None,
            )
            if bound is None:
                return {"is_accepted": False, "reason": "unbound", "key": key}
            if bound.get("node_id") is not None:
                node_id = bound["node_id"]
                if self.node(node_id).get("is_disabled"):
                    return {"is_accepted": False, "reason": "disabled", "key": key}
                self.activate(node_id)
                return {"is_accepted": True, "key": key, "node_id": node_id}
            self._cursor += 1
            event = {
                "type": "shortcut",
                "action": bound["action"],
                "key": key,
                "seq": self._cursor,
            }
            self._events.append(event)
            if self._listener is not None:
                self._queue(self._listener, self._copy(event))
            self._change_watches.notify()
            return {"is_accepted": True, "key": key, "shortcut": bound["action"]}

    def _ask_owner(
        self, node_id: str, judged: Set[str], values: dict[str, JSONValue]
    ) -> dict[str, str]:
        """Ask the owner to judge a submit, as the host does, and answer the errors.

        The owner hears the `validate` question through its listener. Without an
        answer the submit is refused, as the host refuses it after its wait.
        """
        request_id = f"test-validate-{len(self._verdicts) + 1}"
        self._verdicts[request_id] = None
        question = {
            "type": "validate",
            "request_id": request_id,
            "node_id": node_id,
            "values": self._copy(values),
        }
        placement = (self._view or {}).get("placement", "inline")
        if self._listener is not None and placement != "inline":
            # The owner hears the question outside the recorder lock, as the host
            # pushes it: the listener can take the app's own lock, which a producer
            # thread holds while it waits for this lock. Then the submit waits for
            # the answer as long as the host waits.
            self._queue(self._listener, self._copy(question))
            saved = self._condition._release_save()  # type: ignore[attr-defined]
            try:
                self._deliver()
            finally:
                self._condition._acquire_restore(saved)  # type: ignore[attr-defined]
            self._condition.wait_for(
                lambda: self._verdicts.get(request_id) is not None,
                timeout=self._validate_wait_s,
            )
        errors = self._verdicts.pop(request_id, None)
        if errors is None:
            return {node_id: "The app did not answer. Try again."}
        return {k: v for k, v in errors.items() if k in judged and isinstance(v, str)}

    def _event(self, kind: str, node_id: object, **payload: object) -> None:
        with self._condition:
            self._cursor += 1
            event = {
                "type": kind,
                "node_id": str(node_id),
                "seq": self._cursor,
                **payload,
            }
            self._events.append(event)
            placement = (self._view or {}).get("placement", "inline")
            if self._listener is not None and placement != "inline":
                self._queue(self._listener, self._copy(event))
            self._change_watches.notify()

    def _queue(self, listener: _WireListener, event: dict[str, Any]) -> None:
        """Keep `event` for `listener` in the outbox of this thread."""
        items = getattr(self._outbox, "items", None)
        if items is None:
            items = self._outbox.items = []
        items.append((listener, event))

    def _deliver(self) -> None:
        """Give the events that this thread queued to the listener. The lock calls it
        on the thread that frees it, so another thread's events wait for that thread."""
        sent = getattr(self._outbox, "items", None) or []
        self._outbox.items = []
        # Every queued event arrives; the first listener error is raised after them.
        first = None
        for listener, event in sent:
            try:
                listener(event)
            except Exception as error:  # noqa: BLE001 - raised again below
                first = first or error
        if first is not None:
            raise first

    def _patch_ops(self, ops: Sequence[Mapping[str, object]]) -> dict[str, Any]:
        import json

        # A surface action has not committed until it queues its event. The
        # caller holds the condition and publishes readiness with that event.
        return json.loads(
            self._dispatch_live(
                {"op": "patch", "view_id": self.view_id, "patch": {"ops": ops}}
            )
        )

    def change(self, node_id: str, value: JSONValue) -> dict[str, Any]:
        """Simulate the human setting one input; queue its `change` event."""
        with self._condition:
            node = self.node(node_id)
            if self._result is not None or node.get("type") not in _input_types():
                raise AssertionError("only an input in an open view can change")
            if node.get("is_secret"):
                self._event("change", node_id, is_set=value is not None)
                return {"is_accepted": True, "node_id": str(node_id)}
            self._patch_ops(
                [{"op": "set-value", "node_id": str(node_id), "value": value}]
            )
            self._event("change", node_id, value=self._copy(value))
            return {"is_accepted": True, "node_id": str(node_id)}

    def submit(
        self, node_id: str, values: Mapping[str, JSONValue] | None = None
    ) -> dict[str, Any]:
        """Simulate a submit button: check its container and queue one `submit` event.

        A required input without a value gives field errors and changes nothing,
        like the host does.
        """
        with self._condition:
            button = self.node(node_id)
            if (
                self._result is not None
                or button.get("type") != "button"
                or button.get("action") != "submit"
            ):
                raise AssertionError("only a submit button in an open view can submit")
            if button.get("is_disabled"):
                return {"is_accepted": False, "reason": "disabled"}
            scope = [
                node
                for node in self._nodes(self._scope(str(node_id)))
                if node.get("type") in _input_types()
            ]
            given = dict(values or {})
            collected = {}
            errors = {}
            for node in scope:
                node_id_ = node["id"]
                value = given.get(node_id_, node.get("value"))
                if value in (None, "", []) and node.get("is_required"):
                    errors[node_id_] = "is required"
                elif node.get("is_secret"):
                    collected[node_id_] = (
                        None if value is None else f"vis-secret:test-{node_id_}"
                    )
                else:
                    collected[node_id_] = self._copy(value)
            if errors:
                return {"is_accepted": False, "reason": "invalid", "errors": errors}
            judged = {
                n["id"] for n in scope if n["id"] in getattr(self, "_declared", ())
            }
            if judged:
                plain = {n["id"]: given.get(n["id"], n.get("value")) for n in scope}
                errors = self._ask_owner(str(node_id), judged, plain)
                if errors:
                    return {"is_accepted": False, "reason": "invalid", "errors": errors}
            self._patch_ops(
                [
                    {
                        "op": "set",
                        "node_id": str(node_id),
                        "clicks": button.get("clicks", 0) + 1,
                    }
                ]
                + [
                    {
                        "op": "set-value",
                        "node_id": node["id"],
                        "value": collected[node["id"]],
                    }
                    for node in scope
                    if not node.get("is_secret")
                ]
            )
            self._event("submit", node_id, values=collected)
            return {"is_accepted": True, "node_id": str(node_id)}

    def _scope(self, node_id: str) -> list[dict[str, Any]]:
        """The nodes that a submit button collects from its nearest layout."""
        from blockether.vis import _contracts

        def walk(
            scope: list[dict[str, Any]] | None, nodes: Iterable[dict[str, Any]] | None
        ) -> list[dict[str, Any]] | None:
            for node in nodes or []:
                if node.get("id") == node_id:
                    return scope
                children = node.get("children")
                if children:
                    next_scope = (
                        children if _contracts.is_layout(node.get("type")) else scope
                    )
                    found = walk(next_scope, children)
                    if found is not None:
                        return found
            return None

        nodes = self._open_view().get("nodes")
        return walk(nodes, nodes) or []

    def select(self, node_id: object, selected_ids: Iterable[object]) -> dict[str, Any]:
        """Simulate a surface selecting rows without recording extension output.

        An accepted selection queues a `select` event with `node_id` and `item_ids`.
        """
        with self._condition:
            ids = [str(one) for one in selected_ids]
            answer = self._patch_ops(
                [{"op": "set", "node_id": str(node_id), "selected_ids": ids}]
            )
            if not answer.get("error"):
                self._event("select", node_id, item_ids=ids)
            return answer

    def _board_refusal(
        self, node_id: str, item_id: str | None, column: str | None = None
    ) -> str | None:
        """Why the board `node_id` refuses a move or an edit, as the host says it, or None."""
        node = next(
            (
                one
                for one in self._nodes(self._open_view().get("nodes"))
                if one.get("id") == node_id
            ),
            None,
        )
        if node is None:
            return "unknown_node"
        if node.get("type") != "board":
            return "not_board"
        if not node.get("is_editable"):
            return "not_editable"
        if item_id is not None and item_id not in {
            one["id"] for one in node.get("issues") or []
        }:
            return "unknown_item"
        if column is not None and column not in {
            one["id"] for one in node.get("columns") or []
        }:
            return "unknown_column"
        return None

    def move(
        self, node_id: object, item_id: object, column: object, index: int
    ) -> dict[str, Any]:
        """Simulate a person moving a board issue, as the host does.

        An accepted move changes the ranks of the column and queues a `move` event.
        """
        node_id, item_id, column = str(node_id), str(item_id), str(column)
        with self._condition:
            if reason := self._board_refusal(node_id, item_id, column):
                return {"is_accepted": False, "reason": reason}
            issues = {one["id"]: one for one in self.node(node_id).get("issues") or []}
            changed = _board_moved(issues, item_id, column, int(index))
            if changed:
                answer = self._patch_ops(
                    [{"op": "append", "node_id": node_id, "issues": changed}]
                )
                if answer.get("error"):
                    return answer
            self._event(
                "move", node_id, item_id=item_id, column=column, index=int(index)
            )
            return {"is_accepted": True}

    def edit(
        self,
        node_id: object,
        values: Mapping[str, JSONValue],
        item_id: object = None,
        is_removed: bool = False,
    ) -> dict[str, Any]:
        """Simulate a person making, changing or deleting a board issue.

        The host changes nothing: an accepted edit queues an `edit` event for the owner.
        """
        node_id = str(node_id)
        item_id = None if item_id is None else str(item_id)
        if reason := self._board_refusal(node_id, item_id):
            return {"is_accepted": False, "reason": reason}
        if item_id is None and (
            is_removed or "title" not in values or "column" not in values
        ):
            return {"is_accepted": False, "reason": "missing_values"}
        payload: dict[str, Any] = {"values": dict(values)}
        if item_id is not None:
            payload["item_id"] = item_id
        if is_removed:
            payload["is_removed"] = True
        self._event("edit", node_id, **payload)
        return {"is_accepted": True}

    def close(
        self, reason: object = "interrupted", **ending: JSONValue
    ) -> dict[str, Any] | str | None:
        """Simulate an external close and return its terminal result."""
        import json

        answer = json.loads(
            self.host_live(
                json.dumps(
                    {
                        "op": "close",
                        "view_id": self.view_id,
                        "ending": {**ending, "reason": str(reason)},
                    }
                )
            )
        )
        return answer["result"]

    def ops(self) -> list[dict[str, Any]]:
        """Return recorded envelopes with their run-specific view id removed."""
        return [{k: v for k, v in one.items() if k != "view_id"} for one in self.said]

    def patched(self) -> list[dict[str, Any]]:
        """Return every patch op emitted by the extension, in order."""
        return [
            op
            for one in self.said
            if one.get("op") == "patch"
            for op in (one.get("patch") or {}).get("ops") or []
        ]


def _assert_tree(actual: object, expected: object, path: str = "view") -> None:
    """Compare a nested golden and report the exact leaf that moved."""
    assert (path, type(expected)) == (path, type(actual))
    if isinstance(expected, dict):
        actual_dict = cast("dict[str, object]", actual)
        assert (path, sorted(expected)) == (path, sorted(actual_dict))
        for key, value in expected.items():
            _assert_tree(actual_dict[key], value, f"{path}.{key}")
    elif isinstance(expected, list):
        actual_list = cast("list[object]", actual)
        assert (path, len(expected)) == (path, len(actual_list))
        for index, value in enumerate(expected):
            _assert_tree(actual_list[index], value, f"{path}[{index}]")
    else:
        assert (path, expected) == (path, actual)


def _assert_catalog(
    catalog: Catalog, *, names: Sequence[str], mutations: Sequence[str] = ()
) -> None:
    """Assert discovery parity and resolved types. Never invoke operations.

    Supply public callable names from actual registration or discovery, and expected
    mutation names. Test invocation, validation, IO and cancellation separately. Any and
    opaque types are allowed. Unresolved annotations fail with their path.
    """
    roots = catalog.spec()
    assert isinstance(roots, tuple), "Catalog.spec() lists the top-level specs"
    tools = tuple(
        tool
        for spec in roots
        for tool in (spec.members if isinstance(spec, NamespaceSpec) else (spec,))
    )
    actual_names = [tool.name for tool in tools]
    assert sorted(actual_names) == sorted(names), (
        "catalog names",
        actual_names,
        list(names),
    )
    actual_mutations = [tool.name for tool in tools if tool.tag == "mutation"]
    assert sorted(actual_mutations) == sorted(mutations), (
        "catalog mutations",
        actual_mutations,
        list(mutations),
    )

    def check_type(spec: TypeSpec, path: str) -> None:
        assert spec.kind != "unresolved", (path, "unresolved", spec.name)
        for argument in spec.arguments:
            check_type(argument, path + "[]")
        for item in spec.fields:
            check_type(item.type, path + "." + item.name)

    for tool in tools:
        document = catalog.help(tool.name)
        assert document.tool == tool.name, (tool.name, "help name")
        assert f"{tool.name}{tool.signature}" in document.text, (
            tool.name,
            "help signature",
        )
        assert tool.description in document.text, (tool.name, "help description")
        for parameter in tool.parameters:
            check_type(parameter.type, tool.name + "." + parameter.name)
        check_type(tool.returns, tool.name + ".returns")


def _testing_bounds(node_type: str) -> Iterator[tuple[str, str, int]]:
    """Yield `(field, keyword, limit)` for each schema bound of `node_type`.

    The keyword is `maxItems` for a list and `maxLength` for text. A test can give
    `limit + 1` items for each field and check that the view still passes the
    recorder. Raises ValueError for a node type that Vis does not know.
    """
    from blockether.vis import _contracts

    yield from ((b.field, b.keyword, b.limit) for b in _contracts.bounds(node_type))


class _Testing:
    """Reusable helpers for extension tests. No fixture reaches the real live host."""

    LiveRecorder = _LiveRecorder
    assert_tree: Final = staticmethod(_assert_tree)
    assert_catalog: Final = staticmethod(_assert_catalog)
    bounds: Final = staticmethod(_testing_bounds)


testing: Final = _Testing()


# -- Live view builders -------------------------------------------------------
# One helper per node type, and the ID IS POSITIONAL because every op an
# extension writes later addresses that id. A builder is a plain dict: nothing
# here talks to the host, and `vis.views.open` is what carries it to the engine that
# judges it.
#
# Forms and live views use the same layout builders. A live view uses the
# container id to find its children when it applies a patch.


def _live_node(
    type_name: str, node_id: object, spec: Mapping[str, object]
) -> dict[str, Any]:
    node = {str(k): v for k, v in spec.items() if v is not None}
    node["type"] = type_name
    node["id"] = str(node_id)
    return node


def _ui_collapsible(
    node_id: object,
    label: object,
    *children: Mapping[str, object],
    default_expanded: bool = False,
    description: str | None = None,
    icon: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """A part of the view that a person opens and closes with its label.

    Local choices stay through updates. Receipts start closed.
    """
    return _container(
        "collapsible",
        children,
        id=node_id,
        label=str(label),
        default_expanded=default_expanded,
        description=description,
        icon=_command_icon(icon),
        is_growing=is_growing,
    )


def _ui_dialog(
    node_id: object,
    title: object,
    *children: Mapping[str, object],
    is_open: bool = False,
    description: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """A dialog with ``title`` that shows its children over the view while open.

    Open or close it with ``view[node_id].set(is_open=...)``. When the person
    closes it, the host sets ``is_open`` to false and sends an ``activate`` event
    for ``node_id``. A submit button in it collects the inputs of the dialog.
    """
    return _container(
        "dialog",
        children,
        id=node_id,
        label=str(title),
        description=description,
        is_open=is_open,
        is_growing=is_growing,
    )


def _ui_menu(
    node_id: object,
    label: object,
    *items: Mapping[str, object],
    icon: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """Open a list of buttons, submenus and dividers.

    A button sends its own ``activate`` event. ``is_selected`` marks a current
    choice. With an icon, the label is only the accessible name.
    """
    return _container(
        "menu",
        items,
        id=node_id,
        label=str(label),
        icon=_command_icon(icon),
        is_growing=is_growing,
    )


def _ui_divider(node_id: object, *, is_growing: bool | None = None) -> dict[str, Any]:
    """A horizontal rule. In a menu, it separates commands."""
    return _live_node("divider", node_id, {"is_growing": is_growing})


def _ui_code(
    node_id: object, text: object, *, language: str | None = None, **spec: JSONInput
) -> dict[str, Any]:
    """Literal code. Whitespace is kept, and content is never executed."""
    return _live_node("code", node_id, dict(spec, text=str(text), language=language))


def _ui_spinner(
    node_id: object,
    text: object = "Working",
    *,
    variant: str = "braille",
    is_active: bool = True,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A braille, dots, line or pulse indicator. Receipts never animate."""
    return _live_node(
        "spinner",
        node_id,
        dict(spec, text=str(text), variant=variant, is_active=is_active),
    )


def _ui_button(
    node_id: object,
    label: object,
    *,
    is_disabled: bool = False,
    variant: str | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """An operator action. Accepted presses increment ``clicks`` in ``view.state()``.

    ``variant`` is ``"primary"``, ``"secondary"`` (the default) or ``"destructive"``.
    Give one primary action per form. No callback or code crosses the wire.
    Disabled buttons and completed receipts cannot be activated.
    ``reveals="key"`` names another app of the same owner: a press also shows it.
    """
    from blockether.vis import _contracts

    _command_icon(spec.get("icon"))
    complaint = _contracts.button_variant_error(variant)
    if complaint:
        raise ValueError(f"button {node_id}: {complaint}")
    return _live_node(
        "button",
        node_id,
        dict(spec, label=str(label), is_disabled=is_disabled, variant=variant),
    )


def _ui_status(
    node_id: object, text: str | None = None, **spec: JSONInput
) -> dict[str, Any]:
    """Return a status node: one line that tells what happens now.

    Options: `text`, `tone`, `detail` and `label`.
    """
    return _live_node("status", node_id, dict(spec, text=text))


def _ui_progress(node_id: object, **spec: JSONInput) -> dict[str, Any]:
    """Return a progress bar node. Give `value` from 0 to 1, or `done` and `total`.

    Without them, the bar is indeterminate.
    """
    return _live_node("progress", node_id, spec)


def _ui_stat(
    node_id: object,
    stats: Sequence[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Return a node that shows counters. Give each counter an `id`, a `label` and a `value_text`."""
    return _live_node("stat", node_id, dict(spec, stats=stats))


def _ui_steps(
    node_id: object,
    steps: Sequence[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Return a node that shows steps and their status. Give each step an `id` and a `label`.

    The default tone is "idle".
    """
    return _live_node("steps", node_id, dict(spec, steps=steps))


def _ui_timeline(
    node_id: object,
    lanes: Sequence[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Parallel work as bars on one shared time scale, like a Gantt chart.

    Each lane is ``{'id': ..., 'label': ..., 'tone': ..., 'start': ms}`` with an
    optional ``detail`` and ``end``. Times are integer epoch milliseconds. A lane
    without ``end`` still runs, and surfaces draw it up to now. Lane ids are unique,
    and no lane ends before it starts.
    """
    from blockether.vis import _contracts

    if lanes is not None:
        try:
            lanes = _contracts.checked_lanes(lanes)
        except ValueError as error:
            raise ValueError(f"timeline {node_id}: {error}") from None
    return _live_node("timeline", node_id, dict(spec, lanes=lanes))


def _ui_badge(
    node_id: object,
    badges: Sequence[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A row of short labels, each ``{'id': ..., 'label': ...}`` with an optional ``tone``.

    Use it for the state or the kind of a thing: ``Stable``, ``Beta``, ``3 open``.
    """
    return _live_node("badge", node_id, dict(spec, badges=badges))


def _ui_listing(
    node_id: object,
    items: Sequence[Mapping[str, JSONValue]] | None = None,
    *,
    is_ordered: bool = False,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A list of items, each ``{'id': ..., 'text': ...}`` with an optional ``detail`` and ``tone``.

    ``is_ordered=True`` numbers the items. It is ``list`` on the wire; the builder is
    ``listing`` so it never shadows the builtin.
    """
    return _live_node(
        "list", node_id, dict(spec, items=items, is_ordered=bool(is_ordered))
    )


def _ui_chart(
    node_id: object,
    series: Sequence[Mapping[str, JSONValue]] | None = None,
    *,
    kind: str | None = None,
    categories: Iterable[str] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Numbers as bars or lines. ``kind`` is ``"bar"`` (the default) or ``"line"``.

    Each series is ``{'id': ..., 'label': ..., 'values': [numbers]}`` with an optional
    ``tone``. ``categories`` names the values of every series in order, such as the
    days of a week. A terminal draws the same numbers with block characters.
    """
    return _live_node(
        "chart",
        node_id,
        dict(
            spec,
            series=series,
            kind=kind,
            categories=None if categories is None else list(categories),
        ),
    )


def _ui_output(node_id: object, **spec: JSONInput) -> dict[str, Any]:
    """Durable output with an independent disclosure, collapsed by default.

    ``default_expanded=True`` opens an active log initially. Updates preserve the local
    choice, and completion starts a collapsed receipt. Hiding never clears lines.
    ``window_lines`` bounds only the hot window, not the durable record.

    ``write(..., tone="warn")`` styles complete lines with a ``LogTone``, and omitted
    tones remain plain. Seeded ``line_tones`` align one-for-one with ``lines``. Redact
    before writing. ANSI controls are visible text, never executed.
    """
    return _live_node("log", node_id, spec)


def _ui_table(
    node_id: object,
    columns: Sequence[dict[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Return a table node. Rows have ids, and cells follow the column order.

    `order` sets the row order: "insertion" (the default), "newest-first" or `{'by':
    column_id, 'dir': 'desc'}`. `is_selectable=True` lets the person select rows,
    and `selected_ids` is shared state. `groups` declares the groups that rows go
    under; see `vis.ui.table.group`.
    """
    for index, column in enumerate(columns or []):
        if not isinstance(column, dict):
            fix = (
                f"vis.ui.table.column({column.lower()!r}, {column!r})"
                if isinstance(column, str)
                else 'vis.ui.table.column("id", "Label")'
            )
            raise TypeError(
                f"vis.ui.table({node_id!r}): columns[{index}] is {column!r}; use {fix}"
            )
    return _live_node("table", node_id, dict(spec, columns=columns))


def _ui_table_column(
    column_id: object, label: str | None = None, **spec: JSONInput
) -> dict[str, Any]:
    """Return a table column. Give a nonblank `label` to use it in a table. Alignment is optional."""
    return _live_item(column_id, dict(spec, label=label))


def _ui_table_row(
    row_id: object, cells: Iterable[object], **spec: JSONInput
) -> dict[str, Any]:
    """Return one row of a table: the id that later updates use, and its cells."""
    return _live_item(row_id, dict(spec, cells=[_cell(c) for c in cells]))


def _ui_table_group(
    group_id: object, label: str | None = None, **spec: JSONInput
) -> dict[str, Any]:
    """Return a table group. Set the `parent` of a row to the group id to put the row in it.

    `label` shows instead of the id, and `tone`, `order` and `is_open` are optional.
    Rows stay in the group when its label changes, because they use the group id.
    """
    return _live_item(group_id, dict(spec, label=label))


def _ui_link(
    node_id: object,
    links: Sequence[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """Return a link node. Each link has an `id`, a `label` and a `target`.

    Use `target_kind` to mark a path or an attachment.
    """
    return _live_node("link", node_id, dict(spec, links=links))


def _ui_diff(
    node_id: object,
    patch: object,
    *,
    old_revision: str | None = None,
    new_revision: str | None = None,
    children: Iterable[Mapping[str, object]] | None = None,
    previews: Iterable[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A unified diff that people review line by line in an app.

    People comment on a line and send their comments. The owner answers in the same
    thread. `old_revision` and `new_revision` name the compared versions.
    `children` is the toolbar of the diff. Give it buttons for actions, menus
    for commands and toggles for choices.
    `previews` holds a `vis.ui.diff.preview(...)` for each changed picture, sound or
    video. A surface shows each one under the header of its file.
    """
    return _live_node(
        "diff",
        node_id,
        dict(
            spec,
            patch=str(patch),
            old_revision=old_revision,
            new_revision=new_revision,
            children=None if children is None else list(children),
            previews=None if previews is None else list(previews),
        ),
    )


def _ui_diff_preview(path: object, node: Mapping[str, JSONValue]) -> dict[str, Any]:
    """The picture, sound or video of the changed file `path` of a diff.

    `node` is a `vis.ui.image(...)` or a `vis.ui.media(...)`. With `before`, it
    also holds the old version.
    """
    return {"path": str(path), "node": node}


_MediaInput: TypeAlias = bytes | bytearray | memoryview | str | PathLike[str]


def _ui_picture_type(
    data: bytes | bytearray | memoryview | Sequence[int],
) -> str | None:
    """The media type of picture bytes from the magic bytes of the contract, or None."""
    from blockether.vis import _contracts

    return _contracts.picture_type(bytes(data[:64]))


def _picture_data(data_or_path: _MediaInput, most: int) -> bytes:
    """The bytes of a picture from bytes or a file path, at most `most` of them."""
    if isinstance(data_or_path, (bytes, bytearray, memoryview)):
        data = bytes(data_or_path)
    elif isinstance(data_or_path, (str, os.PathLike)):
        path = Path(data_or_path)
        if path.stat().st_size > most:
            raise ValueError(
                f"picture {str(path)!r} has {path.stat().st_size} bytes; "
                f"an image node holds at most {most} bytes"
            )
        data = path.read_bytes()
    else:
        raise TypeError("a picture is bytes or a file path")
    if len(data) > most:
        raise ValueError(
            f"the picture has {len(data)} bytes; an image node holds at most {most} bytes"
        )
    return data


def _picture_media_type(
    data: bytes, media_type: str | None, types: Sequence[str]
) -> str:
    """The media type of `data` from its magic bytes; a named `media_type` must match."""
    found = _ui_picture_type(data)
    if media_type is not None and media_type not in types:
        raise ValueError(f"media_type must be one of {', '.join(types)}")
    if found is None:
        # The engine checks the magic bytes too, so a named type cannot help.
        raise ValueError(f"the bytes are not a picture of type {', '.join(types)}")
    if media_type is not None and found != media_type:
        raise ValueError(f"the bytes are {found}, not {media_type}")
    return found


def _ui_picture(
    data_or_path: _MediaInput, *, media_type: str | None = None
) -> dict[str, Any]:
    """One picture for `vis.ui.image(..., before=...)`, from bytes or a file path.

    The media type comes from the magic bytes; a given `media_type` must match
    them. Width and height come from the header. Vis refuses a picture that is
    too large, has too many pixels, has bytes of another type or a header without
    a size, and so does this builder, with ValueError.
    """
    from blockether.vis import _contracts

    rule = _contracts.definition("view", "picture")["properties"]
    data = _picture_data(data_or_path, rule["data"]["maxLength"] // 4 * 3)
    media_type = _picture_media_type(data, media_type, rule["media_type"]["enum"])
    return _contracts.read_picture(
        {"media_type": media_type, "data": base64.b64encode(data).decode("ascii")}
    )


def _ui_image(
    node_id: object,
    data_or_path: _MediaInput,
    *,
    alt: str,
    label: str | None = None,
    before: _MediaInput | Mapping[str, JSONValue] | None = None,
    media_type: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """A picture in an app, from bytes or a file path.

    `alt` says what it shows, for a person who cannot see it. With `before` (bytes,
    a path or a `vis.ui.picture(...)`), the surface compares the old picture with
    the new one. The media type comes from the magic bytes, and width and height
    from the header. A picture larger than the contract allows raises ValueError.
    """
    from blockether.vis import _contracts

    alt_rule = next(
        branch["properties"]["alt"]
        for branch in _contracts.definition("view", "component")["oneOf"]
        if branch["properties"].get("type", {}).get("const") == "image"
    )
    if not isinstance(alt, str) or not alt.strip() or len(alt) > alt_rule["maxLength"]:
        raise ValueError(
            f"an image needs alt text of 1 to {alt_rule['maxLength']} characters"
        )
    node: dict[str, Any] = _ui_picture(data_or_path, media_type=media_type)
    if before is not None:
        node["before"] = (
            _contracts.read_picture(dict(before))
            if isinstance(before, Mapping)
            else _ui_picture(before)
        )
    return _live_node(
        "image", node_id, dict(node, alt=alt, label=label, is_growing=is_growing)
    )


def _media_data(data_or_path: _MediaInput, most: int) -> bytes:
    """The bytes of a sound or a video from bytes or a file path, at most `most` of them."""
    if isinstance(data_or_path, (bytes, bytearray, memoryview)):
        data = bytes(data_or_path)
    elif isinstance(data_or_path, (str, os.PathLike)):
        size = Path(data_or_path).stat().st_size
        if size > most:
            raise ValueError(
                f"{str(data_or_path)!r} has {size} bytes; a media node holds at most {most} bytes"
            )
        data = Path(data_or_path).read_bytes()
    else:
        raise TypeError("media is bytes, a file path or a web address")
    if len(data) > most:
        raise ValueError(
            f"the media has {len(data)} bytes; a media node holds at most {most} bytes"
        )
    return data


def _media_source(
    source: _MediaInput, kind: str | None = None, media_type: str | None = None
) -> tuple[str, dict[str, str]]:
    """`(kind, source)` of one sound or video: a web address, bytes or a file path.

    The media type of bytes comes from their magic bytes; a given `media_type`
    must match them, and so must `kind`. Bytes that more than one kind can hold,
    such as MP4, need `kind`.
    """
    from blockether.vis import _contracts

    rule = _contracts.definition("view", "media")["properties"]
    types = rule["media_type"]["enum"]
    if media_type is not None and media_type not in types:
        raise ValueError(f"media_type must be one of {', '.join(types)}")
    if kind is None and media_type is not None:
        kind = media_type.split("/")[0]
    if isinstance(source, str) and re.match(r"https?://", source):
        if kind is None:
            raise ValueError("a media web address needs kind='audio' or kind='video'")
        found = {"url": source}
        if media_type is not None:
            found["media_type"] = media_type
        return kind, found
    data = _media_data(source, rule["data"]["maxLength"] // 4 * 3)
    if media_type is not None:
        if not _contracts.matches_magic(data, media_type, "media"):
            raise ValueError(f"the bytes are not {media_type} data")
    else:
        kinds = [kind] if kind is not None else ["audio", "video"]
        matches = [
            found for one in kinds if (found := _contracts.media_type(data, one))
        ]
        if not matches:
            raise ValueError(f"the bytes are not media of type {', '.join(types)}")
        if len({found.split("/")[0] for found in matches}) > 1:
            raise ValueError(f"the bytes can be {' or '.join(matches)}: give kind=")
        media_type = matches[0]
    if kind is not None and not media_type.startswith(kind + "/"):
        raise ValueError(f"the media type {media_type} is not of kind {kind}")
    return media_type.split("/")[0], {
        "media_type": media_type,
        "data": base64.b64encode(data).decode("ascii"),
    }


def _ui_media(
    node_id: object,
    source: _MediaInput,
    *,
    alt: str,
    kind: str | None = None,
    label: str | None = None,
    before: _MediaInput | None = None,
    media_type: str | None = None,
    is_growing: bool | None = None,
) -> dict[str, Any]:
    """A sound or a video in an app, from bytes, a file path or a web address.

    `alt` says what it holds, for a person who cannot play it. The media type of
    bytes comes from their magic bytes. `kind` is "audio" or "video"; bytes that
    more than one kind can hold, such as MP4, and a web address need it. With
    `before` (bytes, a path or a web address), the surface also plays the old
    version. Media larger than the contract allows raises ValueError.
    """
    from blockether.vis import _contracts

    alt_rule = next(
        branch["properties"]["alt"]
        for branch in _contracts.definition("view", "component")["oneOf"]
        if branch["properties"].get("type", {}).get("const") == "media"
    )
    if not isinstance(alt, str) or not alt.strip() or len(alt) > alt_rule["maxLength"]:
        raise ValueError(
            f"a media node needs alt text of 1 to {alt_rule['maxLength']} characters"
        )
    kind, found = _media_source(source, kind, media_type)
    node: dict[str, Any] = dict(found)
    if before is not None:
        node["before"] = _media_source(before, kind)[1]
    return _live_node(
        "media",
        node_id,
        dict(node, kind=kind, alt=alt, label=label, is_growing=is_growing),
    )


def _ui_thread(
    node_id: object,
    *,
    messages: Iterable[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """One conversation in an app: people write and send, the owner replies."""
    return _live_node("thread", node_id, dict(spec, messages=list(messages or [])))


def _ui_scene(
    node_id: object,
    width: float,
    height: float,
    *,
    objects: Iterable[Mapping[str, JSONValue]] | None = None,
    meshes: Iterable[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A 3D world in an app. Send shapes, places and colours, never code.

    Axes: x right, y up, z toward the viewer. The camera fits the rectangle from
    (0, 0) to (width, height) at z=0. `fov` is the vertical field of view in
    degrees; 0 draws orthographic. Surfaces ease objects between ticks of
    `tick_ms`. With `is_wrapping`, an object that crosses an edge eases across
    it. Build items with `ui.scene.object` and `ui.scene.mesh`. Options:
    `background`, `fov`, `is_wrapping`, `tick_ms`, `label`.
    """
    return _live_node(
        "scene",
        node_id,
        dict(
            spec,
            width=width,
            height=height,
            objects=list(objects or []),
            meshes=list(meshes or []),
        ),
    )


class CanvasValue(dict[str, JSONInput]):
    """A builder value with a record of the wire data that passed its check."""

    def __init__(self, kind: str, value: Mapping[str, JSONInput]) -> None:
        super().__init__(value)
        self._kind = kind
        self._checked = json.dumps(value)

    @staticmethod
    def checked(value: object, kind: str) -> bool:
        return (
            type(value) is CanvasValue
            and value._kind == kind
            and json.dumps(value) == value._checked
        )


_CanvasItem = TypeVar("_CanvasItem")


def _canvas_list(value: Iterable[_CanvasItem], argument: str) -> list[_CanvasItem]:
    """Read a collection while naming the argument in a type error."""
    if not isinstance(value, (str, bytes, Mapping)):
        try:
            return list(value)
        except TypeError as error:
            raise TypeError(f"{argument} must be a collection") from error
    raise TypeError(f"{argument} must be a collection")


def _ui_canvas(
    node_id: object,
    cards: Iterable[Mapping[str, JSONValue]] | None = None,
    *,
    threads: Iterable[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A board of items with arrows that a person can pan and zoom.

    Build items with `ui.canvas.card` or a builder for another item kind.
    An item usually goes one step after the last item that it comes from.
    `flow` sets the direction of the steps. With `auto`, a wide window puts
    the steps from left to right. A narrow window puts them from top to bottom.
    `pattern` sets the background. `zoom` sets the scale. At 1 the items are
    full size. At 0 the board fits the focus. `focus` names the item in the center.
    Other options are `is_locked`, `is_selectable`, `selected_ids`, and `label`.
    Pass opening threads with `threads`. Each has an ID, `item_id`, and messages.
    """
    from blockether.vis import _contracts

    node = _live_node(
        "canvas",
        node_id,
        dict(
            spec,
            cards=[] if cards is None else _canvas_list(cards, "cards"),
            threads=None if threads is None else _canvas_list(threads, "threads"),
        ),
    )
    # Keep the IDs for the checks that use more than one item.
    cards_for_check = [
        {"id": card["id"], "title": card["title"]}
        if CanvasValue.checked(card, "card")
        else card
        for card in node["cards"]
    ]
    declaration = dict(node, cards=cards_for_check)
    if complaint := _contracts.live_node_fault(_contracts.deepcopy_json(declaration)):
        raise ValueError(complaint)
    return node


def _ui_canvas_card(
    card_id: object,
    title: object,
    *,
    after: _CanvasAfter = None,
    **spec: Unpack[CanvasCardFields],
) -> CanvasValue:
    """Build an item with a title and optional text, style, and arrows.

    Pass an item ID or a `ui.canvas.edge` value to `after`, or pass a list of
    them. Each arrow ends at this item. `column` sets the step and `row` sets
    the place in that step. `parent` names the frame that holds this item.
    `kind` sets the item kind. The default is `card`.
    Use `color`, `fill`, `border`, `size`, and `icon` to set the style.
    Build `picture` with `ui.canvas.picture`. For `media`, pass a dictionary
    with `kind`, `url`, and `alt`.
    """
    if after is not None:
        if spec.get("edges") is not None:
            raise ValueError("use after or edges, not both")
        sources = (
            [after]
            if isinstance(after, (str, Mapping))
            else _canvas_list(after, "after")
        )
        edges = []
        for index, one in enumerate(sources):
            if isinstance(one, str):
                edges.append({"from": one})
            elif isinstance(one, Mapping):
                edges.append(one if isinstance(one, dict) else dict(one))
            else:
                raise TypeError(f"after[{index}] must be an item ID or an arrow")
        if all(isinstance(edge.get("from"), str) for edge in edges):
            from blockether.vis import _contracts

            edges = list(
                {_contracts.trim_live_id(edge["from"]): edge for edge in edges}.values()
            )
        spec["edges"] = edges or None
    picture = spec.get("picture")
    has_checked_picture = CanvasValue.checked(picture, "picture")
    if isinstance(picture, Mapping):
        spec["picture"] = dict(picture)
    item: dict[str, Any] = _live_item(card_id, dict(spec, title=str(title)))
    declaration = dict(item)
    if has_checked_picture:
        declaration.pop("picture")
    edges = item.get("edges")
    if isinstance(edges, (list, tuple)):
        declaration["edges"] = [
            {"from": edge["from"]} if CanvasValue.checked(edge, "edge") else edge
            for edge in edges
        ]
    _ui_canvas(card_id, [declaration])
    return CanvasValue("card", item)


def _ui_canvas_shape(
    item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
) -> CanvasValue:
    """Build a shape. `shape` sets the outline. The default is `rectangle`."""
    return _ui_canvas_card(item_id, title, kind="shape", **spec)


def _ui_canvas_note(
    item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
) -> CanvasValue:
    """Build a note. Set its content with `text`."""
    return _ui_canvas_card(item_id, title, kind="note", **spec)


def _ui_canvas_frame(
    item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
) -> CanvasValue:
    """Build a frame. Its items use this ID as their `parent`."""
    return _ui_canvas_card(item_id, title, kind="frame", **spec)


def _ui_canvas_text(
    item_id: object, title: object, **spec: Unpack[CanvasItemOptions]
) -> CanvasValue:
    """Build a text label. Add a second line with `text`."""
    return _ui_canvas_card(item_id, title, kind="text", **spec)


def _ui_canvas_picture(
    data_or_path: _MediaInput,
    *,
    alt: str,
    media_type: str | None = None,
    fit: str | None = None,
) -> CanvasValue:
    """Build an item picture from bytes or a file path.

    `alt` says what the picture shows. The media type and size come from the
    picture. A given `media_type` must match. `fit="contain"` keeps the whole
    picture visible. The default, `cover`, fills the area and can cut the edges.
    """
    from blockether.vis import _contracts

    picture = dict(_ui_picture(data_or_path, media_type=media_type), alt=alt)
    if fit is not None:
        picture["fit"] = fit
    return CanvasValue(
        "picture", _contracts.validate("view", "canvas_picture_declaration", picture)
    )


def _ui_canvas_edge(source_id: object, **spec: JSONInput) -> CanvasValue:
    """Build an arrow from `source_id` to the item that holds it.

    Pass the arrow to the item's `after`. Set its appearance with `label`,
    `tone`, `color`, `route`, `line`, `start_mark`, and `end_mark`. Set
    `is_active=True` to animate it. `animation` sets the type of movement.
    """
    from blockether.vis import _contracts

    if "from" in spec:
        raise ValueError("use source_id, not 'from', to set the arrow source")
    edge: dict[str, JSONInput] = {"from": str(source_id)}
    edge.update({k: v for k, v in spec.items() if v is not None})
    return CanvasValue("edge", _contracts.validate("view", "canvas_edge", edge))


def _ui_scene_object(
    object_id: object, mesh: object, **spec: JSONInput
) -> dict[str, Any]:
    """One object of a scene: a builtin or custom mesh, placed and coloured.

    Keys: x, y, z, rx, ry, rz (degrees, applied X then Y then Z), scale, color
    (`#rrggbb`) and is_emissive (lit by itself, not by the light). Builtin meshes:
    box, tetrahedron, octahedron, icosahedron, sphere and cone (apex at +y).
    """
    return _live_item(object_id, dict(spec, mesh=str(mesh)))


def _ui_scene_mesh(
    mesh_id: object, vertices: Iterable[Sequence[float]], faces: Iterable[Sequence[int]]
) -> dict[str, Any]:
    """A custom scene mesh: vertices `[x, y, z]` and triangles `[a, b, c]`.

    List the vertices of each face counterclockwise, seen from outside.
    """
    return {
        "id": str(mesh_id),
        "vertices": [[float(x), float(y), float(z)] for x, y, z in vertices],
        "faces": [[int(a), int(b), int(c)] for a, b, c in faces],
    }


def _ui_app(
    title: object,
    *nodes: Mapping[str, object],
    description: object = None,
    key: object = None,
    shortcuts: Sequence[Mapping[str, JSONValue]] | None = None,
    header: Iterable[dict[str, object]] | None = None,
    icon: str | None = None,
    surfaces: dict[str, str | bool] | None = None,
    settings_name: object = None,
    scope: str | None = None,
    is_persistent: bool | None = None,
    **options: JSONValue,
) -> dict[str, Any]:
    """An app declaration for `vis.attachments.create`: a live view that stays in the session.

    The nodes are the same components as in `vis.views.open`, plus `diff` and `thread`.
    `key` makes the app adoptable: its owner can open the same key again later.
    `shortcuts` is a list of `vis.ui.app.shortcut(...)` values, at most 32.
    `header` is a list of at most 8 nodes with ids that the app header shows, in
    order, next to the back and close controls: buttons, menus, toggles,
    statuses, badges, plaintext inputs and selects. The header shows compact
    controls; give an input a placeholder. A patch changes them by id.
    `icon` selects an app icon, such as `review`, `chart`, `music` or `terminal`.
    `surfaces` sets where the app shows by default, for example
    `{"inline": False, "session": "chat"}`. `inline` shows it in the chat turn
    that opened it. `session` is `sidebar`, `chat` or `off` for the session apps
    button. The person's settings can change both; an app with a `key` gets its
    own settings. `settings_name` names these settings. Give one name to the apps
    that have different keys and are one app for the person: they then share one
    pair of settings. The default is the `key`.
    `scope="global"` makes an app of no session, which people open from its
    icon in the Companion header or from `C-x b o` in the TUI. An SDK program opens one with `client.apps.attach(...)`,
    and an extension opens one from the `open` function of its `vis.GlobalApp`.
    It needs a `key`. `is_persistent=False` lets a
    global app end at a gateway restart; by default it comes back.
    """
    request: dict[str, Any] = {str(k): v for k, v in options.items()}
    request.update(placement="attachment", title=str(title), nodes=list(nodes))
    if header is not None:
        from blockether.vis import _contracts

        header = list(header)
        for index, node in enumerate(header):
            if isinstance(node, dict) and "id" not in node:
                filled = _contracts.fill_live_node(node)
                if "id" in filled:
                    header[index] = dict(node, id=filled["id"])
        if not all(isinstance(node, dict) and node.get("id") for node in header):
            raise ValueError("each vis.ui.app header node needs an id")
        request["nodes"] = header + request["nodes"]
        request["header"] = [str(node["id"]) for node in header]
    if description is not None:
        request["description"] = str(description)
    if key is not None:
        request["key"] = str(key)
    if shortcuts is not None:
        request["shortcuts"] = _shortcut_list(shortcuts)
    if icon is not None:
        from blockether.vis import _contracts

        icons = _contracts.definition("view", "app_icon")["enum"]
        if icon not in icons:
            raise ValueError("icon must be one of " + ", ".join(icons))
        request["icon"] = icon
    if surfaces is not None:
        request["surfaces"] = _app_surfaces(surfaces)
    if settings_name is not None:
        request["settings_name"] = str(settings_name)
    request.update(_app_scope(scope, is_persistent, key))
    return request


def _app_scope(
    scope: str | None, is_persistent: bool | None, key: object
) -> dict[str, JSONValue]:
    """Check the scope keys of an app, as the engine does, before the host sees them."""
    from blockether.vis import _contracts

    scopes = _contracts.definition("view", "app_scope")["enum"]
    keys = {}
    if scope is not None:
        if scope not in scopes:
            raise ValueError("scope must be one of " + ", ".join(scopes))
        keys["scope"] = scope
    if is_persistent is not None:
        if not isinstance(is_persistent, bool):
            raise TypeError("is_persistent must be True or False")
        if scope != "global":
            raise ValueError('only an app with scope="global" takes is_persistent')
        keys["is_persistent"] = is_persistent
    if scope == "global" and (key is None or not str(key).strip()):
        raise ValueError('an app with scope="global" needs a key that names it')
    return keys


def _app_surfaces(surfaces: Mapping[str, str | bool]) -> dict[str, str | bool]:
    """Check the declared surfaces of an app before the host sees them."""
    from blockether.vis import _contracts

    rule = _contracts.definition("view", "app_surfaces")["properties"]
    places = rule["session"]["enum"]
    if not isinstance(surfaces, dict) or set(surfaces) - set(rule):
        raise TypeError(
            "surfaces must be a dict with only " + " and ".join(sorted(rule))
        )
    if "inline" in surfaces and not isinstance(surfaces["inline"], bool):
        raise TypeError("surfaces inline must be True or False")
    if "session" in surfaces and surfaces["session"] not in places:
        raise TypeError("surfaces session must be one of " + ", ".join(places))
    return dict(surfaces)


class _ShortcutField(TypedDict, total=False):
    maxLength: int


class _ShortcutRules(TypedDict):
    pattern: str
    names: tuple[str, ...]
    properties: dict[str, _ShortcutField]


def _shortcut_rules() -> _ShortcutRules:
    from blockether.vis import _contracts

    key = _contracts.definition("view", "shortcut_key")["oneOf"]
    return {
        "pattern": next(b["pattern"] for b in key if "pattern" in b),
        "names": tuple(next(b["enum"] for b in key if "enum" in b)),
        "properties": _contracts.definition("view", "shortcut")["properties"],
    }


def _ui_shortcut(
    key: object, action: object = None, *, node_id: object = None, label: object = None
) -> dict[str, Any]:
    """One app shortcut: `key` sends `action` to the owner, or presses `node_id`.

    `key` is one printable ASCII character from `!` to `~` (case-sensitive) or
    one named key, such as `Enter` or `ArrowUp`. Give exactly one of `action`
    (the id of a `shortcut` event) and `node_id` (a button or selectable card).
    `label` is the short legend text.
    """
    rules = _shortcut_rules()
    if not isinstance(key, str) or not (
        re.fullmatch(rules["pattern"], key) or key in rules["names"]
    ):
        raise ValueError(
            "vis.ui.app.shortcut key must be one printable ASCII character from ! to ~ "
            f"or one of {', '.join(rules['names'])}, got {key!r}"
        )
    if (action is None) == (node_id is None):
        raise ValueError(
            "vis.ui.app.shortcut requires exactly one of action and node_id"
        )
    shortcut = {"key": key}
    for name, value in (("action", action), ("node_id", node_id), ("label", label)):
        if value is None:
            continue
        limit = rules["properties"][name].get("maxLength")
        if (
            not isinstance(value, str)
            or not value.strip()
            or (limit is not None and len(value) > limit)
        ):
            bound = f" of at most {limit} characters" if limit else ""
            raise ValueError(f"vis.ui.app.shortcut {name} must be nonblank text{bound}")
        shortcut[name] = value
    return shortcut


def _log_op(message: str, level: str, detail: str | None) -> dict[str, str]:
    """One `log` op, checked and cut to the bounds of the contract."""
    from blockether.vis import _contracts

    levels = _contracts.definition("view", "log_level")["enum"]
    if level not in levels:
        raise ValueError(f"a log level is one of {', '.join(levels)}, got {level!r}")
    if not isinstance(message, str) or not message.strip():
        raise ValueError("a log entry needs a nonblank message")
    if detail is not None and not isinstance(detail, str):
        raise TypeError("the detail of a log entry must be text")
    rule = next(
        branch["properties"]
        for branch in _contracts.definition("view", "live_op")["oneOf"]
        if branch.get("properties", {}).get("op", {}).get("const") == "log"
    )
    # The op bound is 4 times the entry bound. The host redacts secrets and then
    # cuts to the entry bound, which drops this seam with the middle, so a cut
    # here never leaves part of a labelled secret.
    op = {
        "op": "log",
        "level": level,
        "message": _contracts.clip(message.strip(), rule["message"]["maxLength"]),
    }
    if detail is not None and detail.strip():
        op["detail"] = _contracts.clip(
            detail, rule["detail"]["maxLength"], is_detail=True
        )
    return op


def _agent_note_text(text: str) -> str:
    """Check the note of an app for the model before the host sees it."""
    from blockether.vis import _contracts

    if not isinstance(text, str):
        raise TypeError("an agent note must be text")
    limit = _contracts.definition("view", "live_view")["properties"]["agent_note"][
        "maxLength"
    ]
    if len(text) > limit:
        raise ValueError(
            f"an agent note holds at most {limit} characters, got {len(text)}"
        )
    return text


def _shortcut_list(
    shortcuts: Sequence[Mapping[str, object]],
) -> list[dict[str, JSONValue]]:
    """Check a list of `vis.ui.app.shortcut(...)` values before the host sees it."""
    from blockether.vis import _contracts

    if isinstance(shortcuts, (str, Mapping)) or not isinstance(
        shortcuts, (list, tuple)
    ):
        raise TypeError("shortcuts must be a list of vis.ui.app.shortcut(...) values")
    limit = _contracts.definition("view", "live_view")["properties"]["shortcuts"].get(
        "maxItems"
    )
    if limit is not None and len(shortcuts) > limit:
        raise ValueError(f"an app has at most {limit} shortcuts, got {len(shortcuts)}")
    checked, keys = [], set()
    for shortcut in shortcuts:
        if not isinstance(shortcut, Mapping):
            raise TypeError("each shortcut must be a vis.ui.app.shortcut(...) value")
        unknown = set(shortcut) - {"key", "action", "node_id", "label"}
        if unknown:
            raise ValueError(f"a shortcut has no field {sorted(unknown)[0]!r}")
        one = _ui_shortcut(
            shortcut.get("key"),
            shortcut.get("action"),
            node_id=shortcut.get("node_id"),
            label=shortcut.get("label"),
        )
        if one["key"] in keys:
            raise ValueError(f"the shortcut key {one['key']!r} is given twice")
        keys.add(one["key"])
        checked.append(one)
    return checked


def _ui_bound(node_type: str, field: str) -> int:
    """The most items (`maxItems`) or characters (`maxLength`) that Vis takes in `field`.

    The value comes from the view schema, so it changes with Vis. For example
    `vis.ui.limit.bound("diff", "threads")` is 200. Raises ValueError for a node type or
    a field that has no bound.
    """
    from blockether.vis import _contracts

    for bound in _contracts.bounds(node_type):
        if bound.field == field:
            return bound.limit
    raise ValueError(f"a {node_type} node has no bound on {field!r}")


def _ui_fit(items: Sequence[Any], node_type: str, field: str) -> tuple[list[Any], int]:
    """`(kept, left)`: the first `vis.ui.limit.bound(node_type, field)` items, and how many stay out.

    Tell the person what stays out, for example in a label: `f"{left} more not shown"`.
    """
    limit = _ui_bound(node_type, field)
    kept = list(items)
    return kept[:limit], max(0, len(kept) - limit)


def _ui_board(
    node_id: object,
    columns: Iterable[Mapping[str, JSONValue]],
    issues: Iterable[Mapping[str, JSONValue]] | None = None,
    *,
    people: Iterable[Mapping[str, JSONValue]] | None = None,
    epics: Iterable[Mapping[str, JSONValue]] | None = None,
    **spec: JSONInput,
) -> dict[str, Any]:
    """A board: columns of issues that people move, open and change.

    Build `columns` with `vis.ui.board.column`, `issues` with
    `vis.ui.board.issue`, `people` with `vis.ui.board.person` and `epics` with
    `vis.ui.board.epic`. `is_editable=True` lets people move, make, change and
    delete issues. `is_selectable=True` lets a person select one issue.
    `group_by` ("assignee", "epic" or "priority") puts the issues in rows. The
    board shows the issues that it gets: filter them in the app.
    """
    from blockether.vis import _contracts

    node = _live_node(
        "board",
        node_id,
        dict(
            spec,
            columns=list(columns),
            issues=list(issues or []),
            people=None if people is None else list(people),
            epics=None if epics is None else list(epics),
        ),
    )
    if complaint := _contracts.live_node_fault(_contracts.deepcopy_json(node)):
        raise ValueError(complaint)
    return node


def _ui_board_column(
    column_id: object,
    title: object,
    *,
    tone: str | None = None,
    limit: int | None = None,
    is_done: bool | None = None,
) -> dict[str, Any]:
    """One column of a board. `limit` marks a column that holds too many issues.
    `is_done=True` marks the issues in it as done."""
    return _live_item(
        column_id,
        {"title": str(title), "tone": tone, "limit": limit, "is_done": is_done},
    )


def _ui_board_person(
    person_id: object, name: object, *, color: str | None = None
) -> dict[str, Any]:
    """One person that an issue can name as its `assignee`. `color` is #rrggbb."""
    return _live_item(person_id, {"name": str(name), "color": color})


def _ui_board_epic(
    epic_id: object, title: object, *, color: str | None = None
) -> dict[str, Any]:
    """One epic that an issue can name as its `epic`. `color` is #rrggbb."""
    return _live_item(epic_id, {"title": str(title), "color": color})


def _ui_board_issue(
    issue_id: object, title: object, column: object, **spec: Unpack[BoardIssueFields]
) -> dict[str, Any]:
    """One issue in `column`.

    Optional fields: `key` (for example VIS-12), `rank`, `kind` (task, story, bug,
    epic or subtask), `priority` (highest to lowest), `assignee`, `epic`,
    `points`, `labels`, `text` (Markdown), `due` (YYYY-MM-DD), `is_flagged`,
    `subtasks_done`, `subtasks_total` and `updated_at`.
    """
    if (labels := spec.get("labels")) is not None:
        spec["labels"] = [str(one) for one in labels]
    return _live_item(issue_id, dict(spec, title=str(title), column=str(column)))


class _AppUI:
    """Build an app and the single-key shortcuts that it takes."""

    __call__: Final = staticmethod(_ui_app)
    shortcut: Final = staticmethod(_ui_shortcut)


class _SelectUI:
    """Build a select of one option, a select of many options, and their options."""

    __call__: Final = staticmethod(_ui_select)
    option: Final = staticmethod(_ui_option)


class _ToggleUI:
    """Build a segmented choice and its options."""

    __call__: Final = staticmethod(_ui_toggle)
    option: Final = staticmethod(_toggle_option)


class _LimitUI:
    """Read the limits of node fields from the view schema."""

    bound: Final = staticmethod(_ui_bound)
    fit: Final = staticmethod(_ui_fit)


class _DiffUI:
    """Build a diff and the previews of its changed files."""

    __call__: Final = staticmethod(_ui_diff)
    preview: Final = staticmethod(_ui_diff_preview)


class _TableUI:
    """Build a table and its columns, rows, and groups."""

    __call__: Final = staticmethod(_ui_table)
    column: Final = staticmethod(_ui_table_column)
    row: Final = staticmethod(_ui_table_row)
    group: Final = staticmethod(_ui_table_group)


class _PictureUI:
    """Build a picture, and read the media type of picture bytes."""

    __call__: Final = staticmethod(_ui_picture)
    type: Final = staticmethod(_ui_picture_type)


class _SceneUI:
    """Build a 3D scene and its objects and meshes."""

    __call__: Final = staticmethod(_ui_scene)
    object: Final = staticmethod(_ui_scene_object)
    mesh: Final = staticmethod(_ui_scene_mesh)


class _BoardUI:
    """Build a board and its columns, people, epics and issues."""

    __call__: Final = staticmethod(_ui_board)
    column: Final = staticmethod(_ui_board_column)
    person: Final = staticmethod(_ui_board_person)
    epic: Final = staticmethod(_ui_board_epic)
    issue: Final = staticmethod(_ui_board_issue)


class _CanvasUI:
    """Build a canvas and its items, arrows, and pictures."""

    __call__: Final = staticmethod(_ui_canvas)
    card: Final = staticmethod(_ui_canvas_card)
    shape: Final = staticmethod(_ui_canvas_shape)
    note: Final = staticmethod(_ui_canvas_note)
    frame: Final = staticmethod(_ui_canvas_frame)
    text: Final = staticmethod(_ui_canvas_text)
    picture: Final = staticmethod(_ui_canvas_picture)
    edge: Final = staticmethod(_ui_canvas_edge)


class _UI:
    """Components for live views and forms.

    `vis.views.open` and `vis.views.ask` take the same components, so one input or layout
    works in both. Each builder returns plain data and talks to no host.
    """

    # Inputs
    plaintext: Final = staticmethod(_ui_plaintext)
    password: Final = staticmethod(_ui_password)
    multiline: Final = staticmethod(_ui_multiline)
    select: Final[_SelectUI] = _SelectUI()
    toggle: Final[_ToggleUI] = _ToggleUI()
    checkbox: Final = staticmethod(_ui_checkbox)
    slider: Final = staticmethod(_ui_slider)
    datetime: Final = staticmethod(_ui_datetime)
    otp: Final = staticmethod(_ui_otp)

    # Layout
    flex: Final = staticmethod(_ui_flex)
    grid: Final = staticmethod(_ui_grid)
    section: Final = staticmethod(_ui_section)
    collapsible: Final = staticmethod(_ui_collapsible)
    dialog: Final = staticmethod(_ui_dialog)
    menu: Final = staticmethod(_ui_menu)
    card: Final = staticmethod(_ui_card)

    # Text and links
    heading: Final = staticmethod(_ui_heading)
    paragraph: Final = staticmethod(_ui_paragraph)
    divider: Final = staticmethod(_ui_divider)
    code: Final = staticmethod(_ui_code)
    link: Final = staticmethod(_ui_link)

    # Live state
    spinner: Final = staticmethod(_ui_spinner)
    button: Final = staticmethod(_ui_button)
    status: Final = staticmethod(_ui_status)
    progress: Final = staticmethod(_ui_progress)
    stat: Final = staticmethod(_ui_stat)
    steps: Final = staticmethod(_ui_steps)
    timeline: Final = staticmethod(_ui_timeline)
    badge: Final = staticmethod(_ui_badge)
    listing: Final = staticmethod(_ui_listing)
    chart: Final = staticmethod(_ui_chart)
    output: Final = staticmethod(_ui_output)
    table: Final[_TableUI] = _TableUI()

    # Apps
    app: Final[_AppUI] = _AppUI()
    diff: Final[_DiffUI] = _DiffUI()
    image: Final = staticmethod(_ui_image)
    media: Final = staticmethod(_ui_media)
    picture: Final[_PictureUI] = _PictureUI()
    thread: Final = staticmethod(_ui_thread)
    scene: Final[_SceneUI] = _SceneUI()
    canvas: Final[_CanvasUI] = _CanvasUI()
    board: Final[_BoardUI] = _BoardUI()

    # Limits
    limit: Final[_LimitUI] = _LimitUI()


ui: Final = _UI()


# -- Namespaces ---------------------------------------------------------------
# The top level of this module holds namespaces and types, and no function.
# A plural namespace is a set of records that have ids: `sessions`, `models`,
# `tools`, `views`, `attachments`, `shells`, `secrets`. A singular namespace is the one thing of
# its owner, or a channel that only sends: `extension`, `ctx`, `hook`, `slash`,
# `log`, `notice`, `activity`.


class _ExtensionNamespace:
    """Declare this extension: its registration, its methods and its sequences."""

    register: Final = staticmethod(_register_extension)
    sequence: Final = staticmethod(_sequence)

    def __init__(self) -> None:
        # An instance attribute keeps the overloads of `_method` for a type checker.
        self.method: Final = _method


extension: Final = _ExtensionNamespace()


class _ActivityNamespace:
    """The activity row of the current call."""

    publish: Final = staticmethod(_publish_activity)


activity: Final = _ActivityNamespace()


class _AttachmentsNamespace:
    """The attachments of the session: store one, list them, and read or show one."""

    create: Final = staticmethod(_attach)
    list: Final = staticmethod(_list_attachments)
    get: Final = staticmethod(_get_attachment)
    read: Final = staticmethod(_read_attachment)
    show: Final = staticmethod(_show_attachment)


attachments: Final = _AttachmentsNamespace()


class _ViewsNamespace:
    """Views for the person: `ask` shows a form and waits, `open` shows a live view."""

    ask: Final = staticmethod(_ask)

    def __init__(self) -> None:
        # Binding on the instance keeps both placement overloads.
        self.open: Final = _live


views: Final = _ViewsNamespace()


class _NoticeWriter(Protocol):
    def __call__(
        self,
        text: object,
        *,
        title: str | None = None,
        duration_ms: int | None = None,
        notice_id: str | None = None,
        scope: str | None = None,
    ) -> None: ...


def _notice_level(level: str) -> _NoticeWriter:
    def show(
        text: object,
        *,
        title: str | None = None,
        duration_ms: int | None = None,
        notice_id: str | None = None,
        scope: str | None = None,
    ) -> None:
        _notify(
            text,
            level,
            title=title,
            duration_ms=duration_ms,
            notice_id=notice_id,
            scope=scope,
        )

    show.__name__ = show.__qualname__ = level
    show.__doc__ = f"Show one `{level}` toast. `vis.notice` gives the options."
    return show


class _NoticeNamespace:
    """Show one toast in the terminal and the Companion app.

    The method is the level: `info`, `success`, `warn` or `error`. `title` adds one
    bold line of at most 120 characters. `duration_ms`, from 1000 to 60000, sets how
    long the toast shows on screen; without it, the client chooses by level. A later
    call with the same `notice_id` replaces the toast, for example "Deploying" with
    "Deployed". `scope="session"` shows the toast only in the session of the call.
    When no client shows that session, the toast waits until a client opens it.
    `scope="global"` shows it now in every open session. Without a scope, a call for
    a session is a session toast, else a global toast. A value outside these bounds
    raises an error.
    """

    info: Final = staticmethod(_notice_level("info"))
    success: Final = staticmethod(_notice_level("success"))
    warn: Final = staticmethod(_notice_level("warn"))
    error: Final = staticmethod(_notice_level("error"))


notice: Final = _NoticeNamespace()


class _LogWriter(Protocol):
    def __call__(self, msg: object) -> None: ...


def _log_level(level: str) -> _LogWriter:
    def write(msg: object) -> None:
        _host.log(level, str(msg))

    write.__name__ = write.__qualname__ = level
    write.__doc__ = f"Write `msg` to the Vis log at the `{level}` level."
    return write


class _LogNamespace:
    """Write one line to the Vis log. The method is the level."""

    trace: Final = staticmethod(_log_level("trace"))
    debug: Final = staticmethod(_log_level("debug"))
    info: Final = staticmethod(_log_level("info"))
    warn: Final = staticmethod(_log_level("warn"))
    error: Final = staticmethod(_log_level("error"))


log: Final = _LogNamespace()


class ShellStartOptions(TypedDict, total=False):
    """The options of `vis.shells.start`."""

    cwd: str | None
    id: str | None
    env: dict[str, str | None] | None
    stdin: Literal["null", "tty"] | None


class JailedShellStartOptions(ShellStartOptions, total=False):
    """The options of `vis.shells.start_jailed`: those of a shell, and the jail grants."""

    allow_read_write: str | Sequence[str] | None
    unix_connect: str | Sequence[str] | None


def _refuse_shell_op(name: str, options: Mapping[str, object]) -> None:
    if "op" in options:
        raise TypeError(f"vis.shells.{name} takes no `op`; use vis.shells.attach(id).")


def _shells_start(command: str, **options: Unpack[ShellStartOptions]) -> ShellFuture:
    """Start a command and return a ShellFuture.

    Use `vis.shells.start("ls", cwd="src")`. Use `snapshot()` for current process
    state, `logs()` to read output, and `type()` to send input. The Future's fields
    give the start or final result. Use `await sh` for the final ShellResult. Use
    `asyncio.wait` or `concurrent.futures.wait` to wait for a limit without
    cancelling the process.
    """
    _refuse_shell_op("start", options)
    return _shell(command, **options)


def _shells_jailed(
    command: str, **options: Unpack[JailedShellStartOptions]
) -> ShellFuture:
    """Start a jailed command. It also accepts `allow_read_write` and `unix_connect`."""
    _refuse_shell_op("start_jailed", options)
    return _jailed_shell(command, **options)


def _shells_attach(id: str, *, is_jailed: bool = False) -> ShellFuture:
    """Return the ShellFuture of the live shell `id`.

    A shell answers only to the door that started it. Pass `is_jailed=True` for
    a shell from `vis.shells.start_jailed`.
    """
    return (_jailed_shell if is_jailed else _shell)(op="attach", id=id)


class _ShellsNamespace:
    """Processes that this extension starts, each with an id."""

    start: Final = staticmethod(_shells_start)
    start_jailed: Final = staticmethod(_shells_jailed)
    attach: Final = staticmethod(_shells_attach)


shells: Final = _ShellsNamespace()


class _SlashNamespace:
    """The answer that a slash command returns."""

    ok: Final = staticmethod(_ok)
    error: Final = staticmethod(_err)


slash: Final = _SlashNamespace()


class _HookNamespace:
    """The decision that a hook returns. None allows the call."""

    block: Final = staticmethod(_block)
    repair: Final = staticmethod(_repair)
    env: Final = staticmethod(_with_env)


hook: Final = _HookNamespace()


class _WorkspaceNamespace:
    """The workspace of the current call."""

    root: Final = staticmethod(_workspace_root)
    files: Final = staticmethod(_workspace_files)


class _ProjectNamespace:
    """The project of the current call."""

    root: Final = staticmethod(_project_root)


class _EnvNamespace:
    """Environment variables: `host` reads a declared one, `call` those of this call."""

    host: Final = staticmethod(_host_env)
    call: Final = staticmethod(_call_env)


class _CtxNamespace:
    """Facts about the current call."""

    workspace: Final[_WorkspaceNamespace] = _WorkspaceNamespace()
    project: Final[_ProjectNamespace] = _ProjectNamespace()
    env: Final[_EnvNamespace] = _EnvNamespace()
    provider: Final = staticmethod(_tool_call_provider)
    is_detached: Final = staticmethod(_is_detached)


ctx: Final = _CtxNamespace()


class _PythonNamespace:
    """The Python of the project that this extension serves."""

    environment: Final = staticmethod(_python_environment)
    dependency_sync: Final = staticmethod(_python_dependency_sync)
    runtime: Final = staticmethod(_python_runtime)


python: Final = _PythonNamespace()


class _SecretsNamespace:
    """Secrets behind `vis-secret:` handles, and private files."""

    reveal: Final = staticmethod(_reveal)
    forget: Final = staticmethod(_forget)
    write_file: Final = staticmethod(_write_private_file)


secrets: Final = _SecretsNamespace()
