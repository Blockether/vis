"""Run install-time package operations and the extension role of vis-runtime/1."""

from __future__ import annotations

import ast
import asyncio
import inspect
import json
import os
import sys
import tomllib
from collections import deque
from collections.abc import MutableMapping
from contextlib import contextmanager, suppress
from contextvars import ContextVar
from importlib.util import module_from_spec, spec_from_file_location
from itertools import count
from pathlib import Path
from threading import Condition, Lock, Thread, get_ident

TYPE_CHECKING = False
if TYPE_CHECKING:
    from collections.abc import (
        Awaitable,
        Callable,
        Collection,
        Iterable,
        Iterator,
        Mapping,
    )
    from io import BufferedReader
    from types import ModuleType
    from typing import Protocol, TypeAlias

    from blockether.vis import _types_generated as _types
    from blockether.vis._backend._extension_services import ServiceBackend
    from blockether.vis._extension_bindings import PackageBindings
    from blockether.vis._wire import AuthorValue, JSONValue
    from vis_extension_discovery import LooseExtension

    Handler: TypeAlias = Callable[..., AuthorValue]
    Request: TypeAlias = _types.RuntimeProtocolRequest
    CallRequest: TypeAlias = _types.RuntimeProtocolCallRequest
    BindRequest: TypeAlias = _types.RuntimeProtocolBindRequest
    CallId: TypeAlias = _types.RuntimeProtocolCallId
    HostService: TypeAlias = _types.ExtensionHostHostService
    Answer: TypeAlias = _types.RuntimeProtocolReply | _types.RuntimeProtocolError

    class HostCall(Protocol):
        """Ask the host and block the thread of the call until it answers."""

        def __call__(
            self, call: CallId, service: HostService, payload: JSONValue
        ) -> JSONValue: ...


# Isolated mode excludes the script directory. Import only from the verified runtime.
_runtime = Path(__file__).resolve().parent
_guest = _runtime / "vis-python"
sys.path[:0] = [str(_runtime), str(_guest)]
try:
    from vis_bytecode import install as install_bytecode
    from vis_extension_access import AccessRequests, active_access
    from vis_extension_dependencies import (
        Fault,
        activate_dependencies,
        dependency_inputs,
        existing,
        prepare_dependencies,
    )
    from vis_extension_discovery import discover_loose, loose_entry
    from vis_pipes import control_pipes
finally:
    del sys.path[:2]
install_bytecode(_guest, _runtime / "sdk")


def configure_tls(request: _types.RuntimeProtocolHelloRequest) -> None:
    sys.path.insert(0, str(_guest))
    try:
        import tls_policy
    finally:
        sys.path.pop(0)
    settings = request.get("limits", {}).get("settings")
    strict = settings.get("tls_strict") if isinstance(settings, dict) else None
    tls_policy.configure(strict is not False)


MAX_SOURCE = 1024 * 1024
MAX_FRAME = 48 * 1024 * 1024


def entry_file(root: str | Path, implementation: str) -> Path:
    base = existing(root)
    locator = Path(implementation)
    if "#" in implementation or locator.suffix != ".py":
        raise Fault("invalid-entry", "Select a .py entry without a fragment.")
    if locator.is_absolute() or ".." in locator.parts:
        raise Fault("invalid-entry", "Select a file inside the extension package.")
    path = (base / locator).resolve()
    if not path.is_relative_to(base) or not path.is_file():
        raise Fault("invalid-entry", "Add the entry file inside the extension package.")
    return path


def source(path: Path) -> bytes:
    with path.open("rb") as stream:
        code = stream.read(MAX_SOURCE + 1)
    if len(code) > MAX_SOURCE:
        raise Fault("invalid-entry", "Reduce the entry file to 1 MiB or less.")
    return code


def declaration_of(
    request: BindRequest | _types.RuntimeProtocolInspectRequest,
) -> _types.Extension:
    """The declaration of a request. The host checked it before it sent it."""
    return request["declaration"]  # pyright: ignore[reportReturnType]


def declared_tools(declaration: _types.Extension) -> dict[str, _types.ExtensionTool]:
    return {tool["id"]: tool for tool in declaration.get("tools", [])}


def check_source(path: Path, declaration: _types.Extension) -> list[str]:
    # Imports can supply an SDK declaration or a factory. Only check the simple
    # function case here; bind checks every actual handler before publication.
    tree = ast.parse(source(path), filename=str(path))
    if any(isinstance(node, (ast.Import, ast.ImportFrom)) for node in ast.walk(tree)):
        return []
    names = {
        node.name
        for node in tree.body
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef))
    }
    return [
        f"Define the declared tool {name} as a top-level function."
        for name in declared_tools(declaration)
        if name not in names
    ][:256]


def source_paths(root: Path) -> list[str]:
    project = root / "pyproject.toml"
    if not os.path.lexists(project):
        return []
    if project.is_symlink() or not project.is_file():
        raise Fault(
            "invalid-entry",
            "Use a regular pyproject.toml inside the extension package.",
        )
    metadata = tomllib.loads(source(project).decode("utf-8"))
    tool = metadata.get("tool", {})
    vis = tool.get("vis", {}) if isinstance(tool, dict) else None
    if not isinstance(vis, dict):
        raise Fault("invalid-entry", "Use a table for tool.vis in pyproject.toml.")
    paths = vis.get("source_paths", [])
    if not isinstance(paths, list) or len(paths) > 16:
        raise Fault(
            "invalid-entry", "Give at most 16 directories in tool.vis.source_paths."
        )
    for value in paths:
        if not isinstance(value, str):
            raise Fault(
                "invalid-entry", "Give relative directories in tool.vis.source_paths."
            )
        path = Path(value)
        resolved = (root / path).resolve()
        if (
            path.is_absolute()
            or ".." in path.parts
            or resolved == root
            or not resolved.is_relative_to(root)
            or not resolved.is_dir()
        ):
            raise Fault(
                "invalid-entry", "Use source directories inside the extension package."
            )
    return paths


async def await_result(value: Awaitable[object]) -> object:
    return await value


def require_async_tool(name: str, handler: object) -> None:
    if not inspect.iscoroutinefunction(handler):
        raise Fault("invalid-tool", f"Define tool {name!r} with async def.")


def settle_callback(value: object) -> object:
    if inspect.isawaitable(value):
        return asyncio.run(await_result(value))
    return value


def inspect_package(
    request: _types.RuntimeProtocolInspectRequest,
) -> _types.RuntimeProtocolInspectReply:
    problems: list[str | _types.RuntimeProtocolFault]
    try:
        path = entry_file(request["root"], request["implementation"])
        problems = [*check_source(path, declaration_of(request))]
        source_paths(existing(request["root"]))
        dependency_inputs(request["root"])
    except (Fault, OSError, SyntaxError, ValueError) as error:
        problems = [error_message(error)]
    return {"ok": True, "problems": problems}


def package_files(
    request: _types.RuntimeProtocolFilesRequest,
) -> _types.RuntimeProtocolFilesReply:
    implementation = request["implementation"]
    entry_file(request["root"], implementation)
    paths = source_paths(existing(request["root"]))
    files = [implementation, "pyproject.toml", *paths] if paths else [implementation]
    dependencies, _, _ = dependency_inputs(request["root"])
    return {"ok": True, "paths": list(dict.fromkeys([*files, *dependencies]))}


def prepare_package(
    request: _types.RuntimeProtocolPrepareRequest,
) -> _types.RuntimeProtocolPrepareReply:
    entry_file(request["snapshot"], request["implementation"])
    return prepare_dependencies(request)


PACKAGE_OPERATIONS = {
    "inspect": inspect_package,
    "files": package_files,
    "prepare": prepare_package,
}


def error_message(error: BaseException) -> str:
    return (str(error).strip() or type(error).__name__)[:4096]


def log_call_trace(error: BaseException) -> None:
    # Source lines, arguments, full paths and exception messages can contain credentials.
    frames = deque(maxlen=16)
    tb = error.__traceback__
    while tb is not None:
        code = tb.tb_frame.f_code
        filename = os.path.basename(code.co_filename)
        if not (filename.endswith(".py") and filename[:-3].isidentifier()):
            filename = "<source>"
        name = code.co_name if code.co_name.isidentifier() else "<code>"
        frames.append(f"  {filename[:96]}:{tb.tb_lineno} in {name[:96]}")
        tb = tb.tb_next
    try:
        print(
            "Extension call traceback:", *frames, sep="\n", file=sys.stderr, flush=True
        )
    except (OSError, ValueError):
        pass


def error_reply(
    error: BaseException, *, calling: bool = False
) -> _types.RuntimeProtocolFault:
    if calling:
        log_call_trace(error)
    code = getattr(error, "code", None)
    return {
        "code": code
        if isinstance(code, str) and code.strip() and len(code) <= 256
        else "extension-error",
        "message": error_message(error),
    }


def _loose_build_globals() -> dict[str, str | None]:
    host = json.loads(os.environ.get("VIS_HOST_BUILD", "{}"))
    descriptor = _runtime.parent / "vis-runtime.json"
    runtime = json.loads(descriptor.read_bytes())
    return {
        "VIS_VERSION": host.get("version"),
        "VIS_SHA_RELEASE": host.get("revision"),
        "VIS_PYTHON_SDK_VERSION": host.get("sdk_version"),
        "VIS_PYTHON_RUNTIME_VERSION": runtime["version"],
    }


def load_module(
    path: Path, display_path: Path | None = None, *, name: str = "__vis_extension__"
) -> ModuleType:
    filename = display_path or path
    spec = spec_from_file_location(name, filename)
    assert spec is not None  # The entry is a .py file.
    module = module_from_spec(spec)
    if display_path is not None:
        vars(module).update(_loose_build_globals())
    sys.modules[spec.name] = module
    # The author chooses the `__future__` features of the module, not this file.
    code = compile(source(path), str(filename), "exec", dont_inherit=True)
    exec(code, vars(module))
    return module


class Extension:
    def __init__(self, module_name: str = "__vis_extension__") -> None:
        self.module_name = module_name
        self.ready = False
        self.bind_started = False
        # bind() sets the backend and the owner before the first call.
        self.backend: ServiceBackend = None  # pyright: ignore[reportAttributeAccessIssue]
        self.owner: str = None  # pyright: ignore[reportAttributeAccessIssue]
        # The names of the bound tools, and the tools that are plain functions.
        self.tools: Collection[str] | None = None
        self.functions: dict[str, tuple[Handler, list[_types.ExtensionParameter]]] = {}
        self.callbacks: Mapping[str, Handler] = {}
        self.package: PackageBindings | None = None
        self.discovered: LooseExtension | None = None
        self.access_requests: AccessRequests | None = None

    def bind(self, request: BindRequest) -> _types.RuntimeProtocolBindResult:
        declaration = declaration_of(request)
        if request.get("origin") == "discovered":
            if request.get("access_requests") is True:
                self.access_requests = AccessRequests()
            path = loose_entry(
                request["package_dir"], request["implementation"], entry_file
            )
            source_dir = request.get("source_dir")
            loose = self.discovered or discover_loose(
                path, load_module, source_dir, name=self.module_name
            )
            if (
                loose.path != path
                or loose.source_dir != source_dir
                or loose.declaration != declaration
            ):
                raise Fault(
                    "discovery-changed", "Rediscover the extension before binding it."
                )
            for name, handler in loose.tools.items():
                require_async_tool(name, handler)
            return loose.bind(self)
        if self.discovered is not None:
            raise Fault(
                "invalid-entry",
                "Bind a discovered extension with its discovery origin.",
            )
        path = entry_file(request["package_dir"], request["implementation"])
        self.owner = declaration.get("name")
        problems = check_source(path, declaration)
        if problems:
            raise Fault("missing-tool", problems[0])
        root = existing(request["package_dir"])
        paths = source_paths(root)
        activate_dependencies(request)
        sys.path.insert(0, str(Path(__file__).resolve().with_name("sdk")))
        from blockether.vis._backend._extension_services import ServiceBackend
        from blockether.vis._declare import discover
        from blockether.vis._extension_bindings import PackageBindings, current
        from blockether.vis._logging import install as install_logging
        from blockether.vis.errors import ExtensionNotFound

        self.backend = ServiceBackend()
        install_logging()

        # Keep the bundled SDK ahead of admitted package import roots.
        sys.path[1:1] = [str(path.parent), *(str(root / name) for name in paths)]
        package = (
            PackageBindings(declaration)
            if declaration.get("contract_version") == 2
            else None
        )
        token = current.set(package)
        try:
            module = load_module(path, name=self.module_name)
            try:
                sdk_extension = discover(module)
            except ExtensionNotFound:
                sdk_extension = None
        finally:
            current.reset(token)
        if sdk_extension is not None:
            if package is None or sdk_extension._package is not package:
                raise Fault(
                    "missing-tool", "Bind the declared package with Extension()."
                )
            _, handlers = sdk_extension._declaration()
            reply = sdk_extension._bind_reply()
            tools = package.tool_targets()
            for cid, target in package.targets.items():
                if target in tools:
                    require_async_tool(target, handlers[cid])
            callbacks = {
                target: handlers[cid]
                for cid, target in package.targets.items()
                if cid in handlers and target not in tools
            }
            self.backend.bind_view_actions(callbacks)
            self.package, self.tools, self.callbacks = package, tools, callbacks
            return reply
        if declaration.get("groups"):
            raise Fault(
                "missing-tool", "Expose the declared tool groups with Extension()."
            )
        for name, tool in declared_tools(declaration).items():
            handler = vars(module).get(name)
            if not callable(handler):
                raise Fault(
                    "missing-tool", f"Bind the declared tool {name} to a callable."
                )
            require_async_tool(name, handler)
            self.functions[name] = (handler, tool.get("parameters", []))
        self.tools = self.functions
        return {"bound": list(self.functions)}

    def call(self, request: CallRequest, host_call: HostCall) -> object:
        name = request["target"]
        if request["kind"] == "callback":
            if name == "view_event":
                settle_callback(self.backend.view_action(name, request["arguments"]))
                return None
            if name not in self.callbacks:
                raise Fault("unknown-target", "Select a bound callback.")
            if name.startswith("app_actions/"):
                settle_callback(self.backend.view_action(name, request["arguments"]))
                return None
            return invoke_callback(self.callbacks[name], request, host_call)
        if request["kind"] != "tool" or name not in (self.tools or ()):
            raise Fault("unknown-target", "Select a bound tool.")
        from blockether.vis._extension_bindings import tool_arguments
        from blockether.vis._records import encode

        arguments = request["arguments"]
        if self.discovered is not None:
            return encode(asyncio.run(self.discovered.call(name, arguments)))
        if self.package is not None:
            # Keep records, so the session gets objects, as from a loose extension.
            return encode(asyncio.run(self.package.invoke_tool(name, arguments)))
        handler, parameters = self.functions[name]
        args, kwargs = tool_arguments(name, parameters, arguments)
        return asyncio.run(handler(*args, **kwargs))

    def dispatch(self, request: Request, lane: PackageLane | None) -> object:
        if request["op"] == "hello":
            if (
                self.ready
                or request["protocol_version"] != 1
                or request["role"] != "extension"
            ):
                raise Fault(
                    "protocol-mismatch", "Use vis-runtime/1 with the extension role."
                )
            configure_tls(request)
            self.ready = True
            return {
                "protocol_version": 1,
                "capabilities": [
                    "call_owned_input",
                    "call_owned_bus",
                    "discover",
                    "input_validators",
                    "view_events",
                    "packages",
                ],
            }
        if request["op"] == "cancel" or request["op"] == "stop":
            return None
        if (
            self.ready
            and request["op"] == "discover"
            and not self.bind_started
            and self.discovered is None
        ):
            path = loose_entry(request["package_dir"], request["entry"], entry_file)
            self.discovered = discover_loose(
                path, load_module, request.get("source_dir"), name=self.module_name
            )
            return {"declaration": self.discovered.declaration}
        if self.ready and request["op"] == "bind" and not self.bind_started:
            self.bind_started = True
            return self.bind(request)
        if self.tools is not None and request["op"] == "call" and lane is not None:
            with (
                self.backend.activate(
                    self.owner, request, lane.host_call, lane.wait_call
                ),
                active_access(
                    self.access_requests,
                    self.owner,
                    request["call"],
                    lane.host_call,
                ),
            ):
                return self.call(request, lane.host_call)
        raise unsupported()


def unsupported() -> Fault:
    return Fault("unsupported", "This operation is not available in this worker state.")


def invoke_callback(
    handler: Handler, request: CallRequest, host_call: HostCall
) -> AuthorValue:
    """Adapt a declared callback's object payload to the SDK signature."""
    from blockether.vis._records import encode_plain
    from blockether.vis._symbols import _call_arguments

    target = request["target"]
    payload = request["arguments"]
    section, _, tail = target.partition("/")
    slot = tail.rsplit("/", 1)[-1]
    active = True
    owner = get_ident()

    def printer(message: object) -> object:
        if not active or get_ident() != owner:
            raise Fault(
                "inactive-call", "Provider output needs an active sign-in call."
            )
        return host_call(request["call"], "provider-auth-print", str(message))

    if section == "providers":
        args = [printer]
        if slot != "auth_fn":
            given = payload["args"]
            assert isinstance(given, list)  # The host sends the arguments in a list.
            args = given
    elif section == "settings":
        fields = {
            "read": ("root",),
            "write": ("root", "value"),
            "on_change": ("old", "new", "scope"),
        }[slot]
        args = [payload[key] for key in fields]
    else:
        args = [payload]
    try:
        positional, named = _call_arguments(handler, args, {})
        return encode_plain(settle_callback(handler(*positional, **named)))
    finally:
        active = False


def encode(value: object) -> bytes:
    frame = json.dumps(value, allow_nan=False).encode("utf-8") + b"\n"
    if len(frame) > MAX_FRAME:
        raise Fault("frame-limit", "Reduce the result size.")
    return frame


def read_frame(stream: BufferedReader) -> Request | Answer | None:
    line = stream.readline(MAX_FRAME + 1)
    if len(line) > MAX_FRAME or not line.endswith(b"\n"):
        return None
    return json.loads(line)


def send_cancelled(send: Callable[[object], None], frame_id: int) -> None:
    send(
        {
            "id": frame_id,
            "error": {"code": "cancelled", "message": "The host cancelled this call."},
        }
    )


def send_unknown_package(send: Callable[[object], None], request: Request) -> None:
    send(
        {
            "id": request["id"],
            "error": {"code": "unknown-target", "message": "Select a bound package."},
        }
    )


_package_environment: ContextVar[dict[str, str | None] | None] = ContextVar(
    "vis_package_environment", default=None
)


class PackageEnvironment(MutableMapping[str, str]):
    """Overlay Python environment access without changing the native environment."""

    def __init__(self) -> None:
        self.process: MutableMapping[str, str] = os.environ

    def __getitem__(self, key: str) -> str:
        overlay = _package_environment.get()
        if overlay is None or key not in overlay:
            return self.process[key]
        if (value := overlay[key]) is None:
            raise KeyError(key)
        return value

    def __setitem__(self, key: str, value: str) -> None:
        overlay = _package_environment.get()
        if overlay is None:
            self.process[key] = value
        else:
            if not isinstance(key, str) or not isinstance(value, str):
                raise TypeError("Environment names and values must be strings.")
            overlay[key] = value

    def __delitem__(self, key: str) -> None:
        overlay = _package_environment.get()
        if overlay is None:
            del self.process[key]
        else:
            self[key]  # Match os.environ: deleting an absent name raises KeyError.
            overlay[key] = None

    def __iter__(self) -> Iterator[str]:
        overlay = _package_environment.get()
        if overlay is None:
            return iter(self.process)
        values = {**self.process, **overlay}
        return (key for key, value in values.items() if value is not None)

    def __len__(self) -> int:
        return sum(1 for _ in self)

    def copy(self) -> dict[str, str]:
        return dict(self)

    def __or__(self, other: Mapping[str, str]) -> dict[str, str]:
        return {**self, **other}

    def __ror__(self, other: Mapping[str, str]) -> dict[str, str]:
        return {**other, **self}

    def __ior__(
        self, other: Mapping[str, str] | Iterable[tuple[str, str]]
    ) -> PackageEnvironment:
        self.update(other)
        return self


class PackageLane:
    """One extension and its mailbox; only the connection reader admits work."""

    def __init__(
        self,
        worker: PackageWorker,
        name: str | None,
        extension: Extension,
        environment: dict[str, str | None] | None,
    ) -> None:
        self.worker = worker
        self.name = name
        self.environment = environment
        self.extension = extension
        self.requests: deque[Request] = deque()
        self.active: list[CallId] = []
        self.cancelled: set[CallId] = set()
        Thread(target=self.run, name="vis-extension", daemon=True).start()

    def run(self) -> None:
        changed = self.worker.changed
        while True:
            with changed:
                changed.wait_for(lambda: self.requests or self.worker.stopped)
                if self.worker.stopped:
                    return
                request = self.requests.popleft()
                if request["op"] == "call":
                    self.active.append(request["call"])
            self.dispatch(request)

    def dispatch(self, request: Request) -> None:
        from blockether.vis._backend._runtime_extension_calls import Cancelled

        frame_id = request["id"]
        calling = request["op"] == "call"
        call = request.get("call")
        token = _package_environment.set(self.environment)
        try:
            if calling:
                self.check_cancelled()
            value = self.extension.dispatch(request, self)
            if calling:
                self.check_cancelled()
            self.worker.send({"id": frame_id, "value": value})
        except Cancelled as error:
            if error.call != call:
                raise
            send_cancelled(self.worker.send, frame_id)
        except BaseException as error:
            # An exit of the extension ends its call, not the thread of its lane.
            self.worker.send(
                {"id": frame_id, "error": error_reply(error, calling=calling)}
            )
        finally:
            _package_environment.reset(token)
            if calling:
                with self.worker.changed:
                    self.active.pop()
                    self.cancelled.discard(call)

    def check_cancelled(self) -> None:
        from blockether.vis._backend._runtime_extension_calls import Cancelled

        with self.worker.changed:
            for call in self.active:
                if call in self.cancelled:
                    raise Cancelled(call)

    @contextmanager
    def asking(
        self, call: CallId, service: HostService, payload: JSONValue
    ) -> Iterator[Callable[[bool], Answer | None]]:
        """Send a host call. Give the function that takes its reply, if it is there."""
        worker = self.worker
        frame_id = next(worker.ids)
        frame: _types.RuntimeProtocolHostCallRequest = {
            "id": frame_id,
            "op": "host_call",
            "call": call,
            "service": service,
            "payload": payload,
        }
        if self.name is not None:
            frame["package"] = self.name
        with worker.changed:
            # A cancelled call asks for nothing more. The host would refuse it.
            self.check_cancelled()
            worker.replies[frame_id] = None
        try:
            worker.send(frame)
            yield lambda is_parked: self.take(frame_id, is_parked)
        finally:
            with worker.changed:
                del worker.replies[frame_id]

    def take(self, frame_id: int, is_parked: bool) -> Answer | None:
        """Return the reply. Without one, a parked lane waits and another gets None."""
        from blockether.vis._backend._runtime_extension_calls import (
            MAX_CALL_DEPTH,
            nested_call,
        )

        worker = self.worker
        while True:
            with worker.changed:
                self.check_cancelled()
                if worker.stopped:
                    raise Fault("protocol-mismatch", "The host closed the connection.")
                if (reply := worker.replies[frame_id]) is not None:
                    return reply
                # The host admits only causal nested calls while a host call is open.
                if self.active and self.requests and len(self.active) < MAX_CALL_DEPTH:
                    nested = self.requests.popleft()
                    assert nested["op"] == "call"
                    self.active.append(nested["call"])
                elif is_parked:
                    worker.changed.wait()
                    continue
                else:
                    return None
            nested_call(self.dispatch, nested)

    def host_call(
        self, call: CallId, service: HostService, payload: JSONValue
    ) -> JSONValue:
        """Ask the host and block this thread until it answers."""
        with self.asking(call, service, payload) as take:
            return reply_value(take(True))

    async def wait_call(
        self, call: CallId, service: HostService, payload: JSONValue
    ) -> JSONValue:
        """Ask the host. The other tasks of the handler run until it answers."""
        loop = asyncio.get_running_loop()
        news = asyncio.Event()

        def wake() -> None:
            # A handler can leave its loop closed with a task in it.
            with suppress(RuntimeError):
                loop.call_soon_threadsafe(news.set)

        with self.asking(call, service, payload) as take, self.worker.waking(wake):
            while (reply := take(False)) is None:
                await news.wait()
                news.clear()
        return reply_value(reply)


def reply_value(reply: Answer | None) -> JSONValue:
    if reply is not None:
        if "error" in reply:
            raise Fault(reply["error"]["code"], reply["error"]["message"])
        if "value" in reply:
            return reply["value"]
    raise Fault("protocol-mismatch", "Expected a reply to the host service call.")


class PackageWorker:
    """The lanes of one connection: one extension alone, or one for each package."""

    def __init__(
        self, send: Callable[[object], None], ids: Iterator[int], extension: Extension
    ) -> None:
        self.send = send
        self.ids = ids
        self.extension = extension
        self.changed = Condition()
        self.waiting: set[Callable[[], None]] = set()
        self.lanes: dict[str | None, PackageLane] = {}
        self.replies: dict[int, Answer | None] = {}
        self.stopped = False

    def announce(self) -> None:
        """Wake each lane. The caller holds `changed`."""
        self.changed.notify_all()
        for wake in self.waiting:
            wake()

    @contextmanager
    def waking(self, wake: Callable[[], None]) -> Iterator[None]:
        with self.changed:
            self.waiting.add(wake)
        try:
            yield
        finally:
            with self.changed:
                self.waiting.discard(wake)

    def close(self) -> None:
        with self.changed:
            self.stopped = True
            self.announce()

    def open_package(self, name: object, request: BindRequest) -> None:
        if not isinstance(name, str) or not 1 <= len(name) <= 128:
            raise Fault("invalid-entry", "Give a package name of 1 to 128 characters.")
        if name in self.lanes:
            raise Fault("unsupported", "That package is already bound.")
        environment = request.get("environment", {})
        if not isinstance(environment, dict) or not all(
            isinstance(value, str) for value in environment.values()
        ):
            raise Fault(
                "invalid-entry", "Give string values in the package environment."
            )
        if not self.lanes:
            # Keep the native environment intact under the per-package overlay.
            os.environ = PackageEnvironment()  # noqa: B003
        extension = Extension(f"__vis_extension_{len(self.lanes) + 1}__")
        extension.ready = True
        overlay: dict[str, str | None] = {**environment}
        self.lanes[name] = PackageLane(self, name, extension, overlay)

    def lane(self, request: Request) -> PackageLane | None:
        """The lane of a request. A discovery or a bind opens it."""
        name = request.get("package")
        op = request["op"]
        if op in {"discover", "bind"} and None not in self.lanes:
            if not self.lanes and "package" not in request:
                # Without a name, the connection has one extension. It keeps the
                # native environment.
                self.lanes[None] = PackageLane(self, None, self.extension, None)
            elif request["op"] == "bind":
                self.open_package(name, request)
            else:
                raise unsupported()
        return self.lanes.get(name) if name is None or isinstance(name, str) else None

    def receive(self, request: Request | Answer) -> None:
        frame_id = request["id"]
        if "op" not in request:
            with self.changed:
                if frame_id in self.replies:
                    self.replies[frame_id] = request
                    self.announce()
            return

        if request["op"] not in {"discover", "bind", "call", "cancel"}:
            raise unsupported()
        if (lane := self.lane(request)) is None:
            send_unknown_package(self.send, request)
        elif request["op"] == "cancel":
            call = request["call"]
            with self.changed:
                self.send({"id": frame_id, "value": None})
                if call in lane.active or any(
                    row.get("call") == call for row in lane.requests
                ):
                    lane.cancelled.add(call)
                    self.announce()
        else:
            with self.changed:
                lane.requests.append(request)
                self.announce()


def serve() -> None:
    sys.path.insert(0, str(Path(__file__).resolve().with_name("sdk")))
    try:
        # Preload the bundled SDK before any package adds import roots.
        from blockether.vis._backend import _runtime_extension_calls  # noqa: F401
    finally:
        sys.path.pop(0)

    extension = Extension()
    send_lock = Lock()
    reader, writer = control_pipes()
    with reader, writer:

        def send(frame: object) -> None:
            data = encode(frame)
            with send_lock:
                writer.write(data)
                writer.flush()

        worker = PackageWorker(send, count(1), extension)
        try:
            while (request := read_frame(reader)) is not None:
                frame_id = request["id"]
                op = request.get("op")
                try:
                    if op == "stop":
                        send({"id": frame_id, "value": None})
                        return
                    if extension.ready and (
                        worker.lanes
                        or op in {"discover", "bind"}
                        or "package" in request
                    ):
                        worker.receive(request)
                    elif "op" not in request:
                        raise unsupported()
                    else:
                        send(
                            {"id": frame_id, "value": extension.dispatch(request, None)}
                        )
                except Exception as error:
                    send({"id": frame_id, "error": error_reply(error)})
        finally:
            worker.close()


def main() -> None:
    name = sys.argv[1]
    if name == "worker":
        serve()
        return
    try:
        if (operation := PACKAGE_OPERATIONS.get(name)) is None:
            raise Fault("unknown-operation", "Select inspect, files, or prepare.")
        reply = encode(operation(json.load(sys.stdin)))
    except Exception as error:
        reply = encode({"ok": False, "error": error_reply(error)})
    sys.stdout.buffer.write(reply)


if __name__ == "__main__":
    main()
