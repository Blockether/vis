"""Configure thin Python stubs; the host owns dispatch and schemas."""

from __future__ import annotations

import asyncio
import base64
import builtins
import inspect
import io
import keyword
import sys
import unicodedata
from itertools import count
from pathlib import PurePath
from types import MappingProxyType, SimpleNamespace
from typing import NamedTuple

import session_display
import session_eval
import session_history as history
import session_processes as processes
from session_contract import PARAM_KINDS

TYPE_CHECKING = False
if TYPE_CHECKING:
    from collections.abc import Awaitable, Callable, Collection, Container, Mapping
    from types import CodeType, FrameType
    from typing import Protocol, TypeAlias, TypedDict

    from blockether.vis import _types_generated as _types
    from session_contract import GuestValue, Namespace

    Tool: TypeAlias = _types.RuntimeSessionConfigureToolsItem
    Future: TypeAlias = asyncio.Future[GuestValue]

    class Facts(TypedDict):
        """The bound names of a session, for the search and the help."""

        names: list[str]
        docs: dict[str, str | None]
        sigs: dict[str, str]

    class Invoke(Protocol):
        """Call a tool of the host. Only `fold_session` gives its caller."""

        def __call__(
            self,
            revision: int,
            tool: str,
            args: GuestValue,
            *,
            caller: FrameType | None = None,
        ) -> Awaitable[GuestValue]: ...

else:
    Future = asyncio.Future

RESERVED = {"gather", "ctx", "__builtins__", "__name__"}
# Bindings Python calls for the model; they get no name of their own.
HIDDEN = {"read_text"}
KINDS = {key: getattr(inspect.Parameter, key.upper()) for key in PARAM_KINDS}


class InvokeFuture(Future):
    def __init__(self, loop: asyncio.AbstractEventLoop) -> None:
        super().__init__(loop=loop)
        self.drained: asyncio.Future[None] = loop.create_future()

    def __repr__(self) -> str:
        """What a print of a call without `await` shows."""
        return "Not awaited. Each tool call needs await: print(await doc('show'))."

    def __getitem__(self, key: object) -> None:
        raise TypeError(
            "Await the Vis call before indexing or slicing its result. "
            "For example, use (await doc('show'))[:1500]."
        )


async def settle(tasks: Collection[asyncio.Future[GuestValue]]) -> None:
    """Cancel `tasks` and wait for their wire calls to finish."""
    for task in tasks:
        task.cancel()
    await asyncio.gather(*tasks, return_exceptions=True)
    await asyncio.gather(
        *(
            asyncio.shield(task.drained)
            for task in tasks
            if isinstance(task, InvokeFuture)
        )
    )


async def gather(
    *awaitables: Awaitable[GuestValue], return_exceptions: bool = True
) -> list[GuestValue]:
    """Await work in argument order; a failed call holds its error, not a raise.

    Every sibling runs to its own end, so one failing tool call still leaves the
    other answers in their slots. Only an interruption ends the wait: it
    cancels the siblings, settles their wire calls, and propagates.
    With `return_exceptions=False` the first error does the same.
    """
    tasks: list[asyncio.Future[GuestValue]] = []
    try:
        for item in awaitables:
            tasks.append(asyncio.ensure_future(item))
        results = await asyncio.gather(*tasks, return_exceptions=return_exceptions)
        stopped = next(
            (item for item in results if isinstance(item, asyncio.CancelledError)), None
        )
        if stopped is not None:
            raise stopped
        return results
    except BaseException:
        await settle(tasks)
        raise


def name(part: str) -> str:
    part = unicodedata.normalize("NFKC", part.replace("-", "_"))
    if not part.isidentifier() or keyword.iskeyword(part) or part.startswith("__"):
        raise ValueError(f"Not a Python binding name: {part!r}.")
    return part


# Time limits are `timeout` in seconds; these names fail with that hint.
OLD_TIMEOUTS = frozenset({"timeout_ms", "timeout_s"})


def checked(value: GuestValue) -> GuestValue:
    """Decode the contract envelopes at any depth; keep a plain value as it is."""
    if isinstance(value, list):
        items = [checked(item) for item in value]
        same = all(new is old for new, old in zip(items, value))
        return value if same else items
    if not isinstance(value, dict):
        return value
    if "__vis_file_error__" in value:
        fault = value["__vis_file_error__"]
        kinds = {
            cls.__name__: cls
            for cls in (
                FileNotFoundError,
                PermissionError,
                NotADirectoryError,
                IsADirectoryError,
                FileExistsError,
                ValueError,
                TypeError,
            )
        }
        raise kinds.get(fault["kind"], OSError)(fault["message"])
    if "__vis_bytes__" in value:
        return base64.b64decode(value["__vis_bytes__"])
    if "__vis_print__" in value:
        if value["__vis_print__"] is not None:
            print(value["__vis_print__"])
        return checked(value["value"])
    if "__vis_display__" in value:
        return checked(value["value"])
    items = {key: checked(item) for key, item in value.items()}
    same = all(items[key] is item for key, item in value.items())
    return value if same else items


def result(tool: str, value: GuestValue) -> GuestValue:
    return session_display.result(tool, checked(value))


async def read_attachment(
    invoke: Invoke, revision: int, args: dict[str, GuestValue]
) -> GuestValue:
    parts: list[str] = []
    while True:
        value = await invoke(revision, "read_attachment", args)
        if not isinstance(value, dict) or "__vis_attachment_next__" not in value:
            # The host sends each page after the first as text.
            encoded = "".join([*parts, value]) if parts else value  # pyright: ignore[reportCallIssue, reportArgumentType]
            if isinstance(encoded, bytes):
                return session_display.Data(encoded)
            if not isinstance(encoded, str):
                return encoded
            return session_display.Data(base64.b64decode(encoded))
        parts.append(value["data"])
        args = {"target": {"__vis_attachment_next__": value["__vis_attachment_next__"]}}


def attachment(source: GuestValue, options: Mapping[str, GuestValue]) -> GuestValue:
    """The wire form of a source that only Python knows: bytes, a figure or an image."""
    if hasattr(source, "savefig"):
        name = "figure.png"
        data = io.BytesIO()
        source.savefig(data, format="png")
    elif (
        hasattr(source, "save") and hasattr(source, "mode") and hasattr(source, "size")
    ):
        name = str(options.get("filename") or options.get("name") or "image.png")
        data = io.BytesIO()
        if PurePath(name).suffix:
            data.name = name  # Pillow takes the format from the suffix.
            source.save(data)
        else:
            source.save(data, format="PNG")
    elif isinstance(source, (bytes, bytearray, memoryview)):
        return {"base64": base64.b64encode(source).decode("ascii")}
    else:
        return source
    return {
        "base64": base64.b64encode(data.getbuffer()).decode("ascii"),
        "filename": name,
    }


class Binding(NamedTuple):
    tool_id: str
    path: tuple[str, ...]
    signature: inspect.Signature
    wire_names: Mapping[str, str]
    doc: str
    code: CodeType


class Catalog(NamedTuple):
    bindings: tuple[Binding, ...]
    ids: frozenset[str]
    facts: Facts


_sources = count()


def binding_code(
    path: tuple[str, ...], signature: inspect.Signature, doc: str
) -> CodeType:
    # Keep argument forwarding exact: omitted options differ from explicit None.
    # Only the checked Python identifier is syntax. The help is a string literal.
    qualified = ".".join(path)
    source = (
        f"def {path[-1]}(*args, **kwargs):  # {qualified}{signature}\n"
        f"    {doc!r}\n"
        "    return __dispatch(*args, **kwargs)\n"
    )
    filename = f"<Vis {qualified} {next(_sources)}>"
    code = compile(source, filename, "exec", dont_inherit=True)
    session_eval.remember_source(code, source)
    return code


def declaration(tool: Tool) -> Binding:
    params: list[inspect.Parameter] = []
    wire_names: dict[str, str] = {}
    tool_id = tool["id"]
    discovery = tool_id in {"doc", "apropos"}
    for spec in tool["params"]:
        if discovery and spec["name"] == "facts":
            continue
        python_name = name(spec["name"])
        kind = KINDS[spec["kind"]]
        default = inspect.Parameter.empty
        if not spec["required"] and kind not in (kind.VAR_POSITIONAL, kind.VAR_KEYWORD):
            default = None
        params.append(inspect.Parameter(python_name, kind, default=default))
        wire_names[python_name] = spec["name"]
    path = tuple(name(part) for part in tool["path"])
    signature = inspect.Signature(params)
    doc = tool.get("doc") or f"{'.'.join(path)}{signature}"
    return Binding(
        tool_id,
        path,
        signature,
        MappingProxyType(wire_names),
        doc,
        binding_code(path, signature, doc),
    )


def stub(
    binding: Binding, revision: int, invoke: Invoke, facts: Facts
) -> Callable[..., GuestValue]:
    tool_id, path, signature, wire_names, _, code = binding
    discovery = tool_id in {"doc", "apropos"}

    def call(*args: GuestValue, **kwargs: GuestValue) -> Awaitable[GuestValue]:
        if tool_id == "grep":
            if len(args) > 1:
                raise TypeError("grep takes one query or search map")
            if args:
                spec = args[0] if isinstance(args[0], dict) else {"query": args[0]}
                if spec.keys() & kwargs.keys():
                    raise TypeError("Duplicate grep argument")
                kwargs = {**spec, **kwargs}
            return invoke(revision, tool_id, kwargs)
        try:
            bound = signature.bind_partial(*args, **kwargs)
        except TypeError as error:
            old = sorted(kwargs.keys() & OLD_TIMEOUTS)
            if old and "timeout" in signature.parameters:
                raise TypeError(
                    f"{path[-1]}() got an unexpected keyword argument"
                    f" {old[0]!r}; use timeout=<seconds>"
                ) from None
            takes = ", ".join(signature.parameters) or "no arguments"
            raise TypeError(f"{error}; {'.'.join(path)} takes {takes}") from None
        if discovery:
            return invoke(revision, tool_id, dict(bound.arguments, facts=facts))
        payload = {wire_names[k]: v for k, v in bound.arguments.items()}
        if tool_id == "fold_session":
            # The generated public stub is the only frame between us and its caller.
            return invoke(revision, tool_id, payload, caller=sys._getframe(1).f_back)
        if tool_id == "attach" and "source" in payload:
            options = payload.get("options")
            options = {**(options if isinstance(options, dict) else {}), **payload}
            source = attachment(payload["source"], options)
            return invoke(revision, tool_id, {**payload, "source": source})
        if tool_id == "read_attachment":
            return read_attachment(invoke, revision, payload)
        if tool_id == "read_session":
            return history.read(invoke(revision, tool_id, payload))
        return invoke(revision, tool_id, payload)

    namespace: Namespace = {"__builtins__": {}, "__dispatch": call}
    exec(code, namespace)
    public = namespace.pop(path[-1])
    public.__signature__ = signature
    public.__qualname__ = ".".join(path)
    return public


def prepare(tools: list[Tool]) -> Catalog:
    """Compile declarations once per full configure frame."""
    bindings: list[Binding] = []
    facts: Facts = {"names": [], "docs": {}, "sigs": {}}
    ids: set[str] = set()
    for tool in tools:
        if tool["id"] in HIDDEN:
            ids.add(tool["id"])
            continue
        if tool["id"] in processes.SERVICES:
            if tool["id"] in ids:
                raise ValueError("Duplicate shell service")
            ids.add(tool["id"])
            continue
        if tool["id"] in ids:
            raise ValueError(f"Duplicate tool ID: {tool['id']!r}.")
        ids.add(tool["id"])
        spec = declaration(tool)
        bindings.append(spec)
        key = ".".join(spec.path)
        facts["names"].append(key)
        facts["docs"][key] = spec.doc.replace("[secret:", "[secret ")
        facts["sigs"][key] = str(spec.signature)
    if processes.SERVICES <= ids:
        key = processes.SHELL
        facts["names"].append(key)
        facts["docs"][key] = processes.shell.__call__.__doc__
        facts["sigs"][key] = str(inspect.signature(processes.shell))
        for member in ("wait", "list", "get", "remove"):
            fn = getattr(processes.shell, member)
            facts["names"].append(f"{key}.{member}")
            facts["docs"][f"{key}.{member}"] = fn.__doc__
            facts["sigs"][f"{key}.{member}"] = str(inspect.signature(fn))
    return Catalog(tuple(bindings), frozenset(ids), facts)


def build(
    catalog: Catalog, revision: int, invoke: Invoke, existing: Container[str]
) -> Namespace:
    """Fresh closures, names and discovery data keep aliases scoped to a revision."""
    roots: Namespace = {}
    facts: Facts = {
        "names": catalog.facts["names"].copy(),
        "docs": catalog.facts["docs"].copy(),
        "sigs": catalog.facts["sigs"].copy(),
    }
    for spec in catalog.bindings:
        path = spec.path
        if path[0] in RESERVED or path[0] in existing or hasattr(builtins, path[0]):
            raise ValueError(f"Binding collides with {path[0]!r}.")
        scope = roots
        for part in path[:-1]:
            space = scope.setdefault(part, SimpleNamespace())
            if type(space) is not SimpleNamespace:
                raise ValueError(f"Binding collides with {part!r}.")
            scope = vars(space)
        if path[-1] in scope:
            raise ValueError(f"Binding collides with {path[-1]!r}.")
        scope[path[-1]] = stub(spec, revision, invoke, facts)
    if processes.SERVICES <= catalog.ids:
        key = processes.SHELL
        if key in roots or key in existing:
            raise ValueError(f"Binding collides with {key!r}.")
        roots[key] = processes.shell
    return roots
