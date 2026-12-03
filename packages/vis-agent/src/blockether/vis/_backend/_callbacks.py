"""Session-owned application callables. Only declarations and JSON cross the wire."""

from __future__ import annotations

import asyncio
import hashlib
import inspect
import threading
from collections.abc import Awaitable, Callable, Iterable, Mapping
from typing import TYPE_CHECKING, cast

from blockether.vis import _binding, _contracts, _records
from blockether.vis._declare import Extension, _CompiledExtension
from blockether.vis._wire import JSONValue, compact_json_bytes
from blockether.vis.errors import ProtocolError

if TYPE_CHECKING:
    from blockether.vis._types_generated import ClientCallsCallsItem

_MAX_BYTES = _contracts.definition("gateway", "client_call_result")["x-vis-max-bytes"]
_MAX_CALLS = 4096
_MAX_RECEIPT_BYTES = 16 * 1024 * 1024


def _failure(error: BaseException) -> dict[str, JSONValue]:
    try:
        message = str(error)[:4096]
    except Exception:
        message = type(error).__name__
    return {
        "status": "failure",
        "error": {"type": type(error).__name__, "message": message},
    }


def _gate(
    fn: Callable[[Mapping[str, JSONValue]], object],
) -> Callable[[Mapping[str, JSONValue]], object]:
    """Adapt an `OpHook` function to the client gate answer: None or a reason."""

    def gate(data: Mapping[str, JSONValue]) -> object:
        answer = fn(data)
        if inspect.isawaitable(answer):
            return _awaited_gate(answer)
        return _gate_answer(answer)

    return gate


async def _awaited_gate(answer: Awaitable[object]) -> object:
    return _gate_answer(await answer)


def _gate_answer(answer: object) -> object:
    # `vis.hook.block(reason)` is the refusal of a host gate; text is the short form.
    block = _contracts.rule("gateway", "hook_block", "properties", "marker", "const")
    if isinstance(answer, Mapping) and answer.get("marker") == block:
        return str(answer.get("reason") or "Refused by an application gate.")
    return answer


class ClientExtensions:
    """Hold one Agent's declarations and invocation receipts on its calling thread."""

    def __init__(
        self,
        declarations: Iterable[Extension | _CompiledExtension] = (),
    ) -> None:
        self.declarations = tuple(
            ext._compile() if isinstance(ext, Extension) else ext
            for ext in declarations
        )
        self.manifest = []
        self._functions = {}
        self._owners = {}
        self._completed = {}
        self._receipt_bytes = 0
        self._thread = threading.get_ident()
        self._draining = False
        names, aliases = set(), set()
        symbol_fields = _contracts.rule(
            "gateway",
            "client_extensions",
            "properties",
            "extensions",
            "items",
            "properties",
            "symbols",
            "items",
            "properties",
        )
        for extension in self.declarations:
            if not isinstance(extension, _CompiledExtension):
                raise TypeError("Agent extensions must be Extension declarations")
            unsupported = [
                name
                for name in (
                    "activation",
                    "ctx",
                    "env",
                    "providers",
                    "network_filters",
                    "slash_commands",
                    "keybindings",
                    "session_app",
                    "global_app",
                    "automations",
                    "settings",
                    "grants",
                )
                if getattr(extension, name)
            ]
            if callable(extension.prompt):
                unsupported.append("prompt")
            if any(hook.is_async for hook in extension.op_hooks):
                unsupported.append("async op_hooks")
            if any(hook.phase != "before" for hook in extension.op_hooks):
                unsupported.append("op_hooks with phase 'after'")
            if unsupported:
                raise ValueError(
                    "client extensions do not support host-only fields: "
                    + ", ".join(unsupported)
                )
            if not extension.symbols:
                raise ValueError(
                    "client extensions require at least one exported symbol"
                )
            if extension.name in names or extension.alias in aliases:
                raise ValueError("duplicate client extension name or alias")
            names.add(extension.name)
            aliases.add(extension.alias)
            symbols = []
            for declaration in extension.symbols:
                spec = declaration._spec()
                if spec["marker"] == "namespace":
                    entries = [
                        {**item, "name": item["contract"]["name"]}
                        for item in spec["methods"]
                    ]
                else:
                    entries = [spec]
                for item in entries:
                    name = item["name"]
                    if any(
                        name == other
                        or name.startswith(other + ".")
                        or other.startswith(name + ".")
                        for other in self._functions
                    ):
                        raise ValueError(f"client symbol collision: {name}")
                    if not item.get("activity"):
                        raise ValueError(
                            f"client symbol {name} requires an explicit Activity"
                        )
                    self._functions[name] = item["fn"]
                    self._owners[name] = extension.name
                    symbols.append(
                        {
                            key: value
                            for key, value in item.items()
                            if key in symbol_fields
                        }
                    )
            gates = []
            for number, hook in enumerate(extension.op_hooks):
                # A gate callable is not a tool: the model never sees its name.
                name = f"vis_gate_{len(self.manifest)}_{number}"
                if name in self._functions:
                    raise ValueError(f"client symbol collision: {name}")
                self._functions[name] = _gate(hook.fn)
                self._owners[name] = extension.name
                gates.extend({"op": op, "symbol": name} for op in hook.ops)
            manifest = {
                "name": extension.name,
                "description": extension.description,
                "alias": extension.alias,
                "symbols": symbols,
            }
            if gates:
                manifest["gates"] = gates
            for key in ("prompt", "version", "kind"):
                value = getattr(extension, key)
                if value is not None:
                    manifest[key] = value
            # Not tied to the prompt: a later prompt update must not change the declaration.
            if extension.prompt_audience != "all":
                manifest["prompt_audience"] = extension.prompt_audience
            self.manifest.append(manifest)
        # The gateway schema owns the count of extensions in one manifest.
        most = _contracts.rule(
            "gateway", "client_extensions", "properties", "extensions", "maxItems"
        )
        if len(self._functions) > 256 or len(self.manifest) > most:
            raise ValueError(
                f"client extensions are limited to {most} extensions and 256 symbols"
            )
        compact_json_bytes({"extensions": self.manifest})

    def _check_thread(self) -> None:
        if threading.get_ident() != self._thread:
            raise RuntimeError("client extensions must run on their SDK calling thread")

    def _prepare(
        self, call: ClientCallsCallsItem
    ) -> tuple[bytes, dict[str, JSONValue] | None]:
        self._check_thread()
        if (
            not isinstance(call, dict)
            or set(call) != {"id", "name", "args", "kwargs"}
            or not isinstance(call["id"], str)
            or not call["id"]
            or not isinstance(call["name"], str)
            or not isinstance(call["args"], list)
            or not isinstance(call["kwargs"], dict)
            or not all(isinstance(key, str) for key in call["kwargs"])
        ):
            raise ProtocolError("invalid client extension call")
        fingerprint = hashlib.sha256(compact_json_bytes(call)).digest()
        previous = self._completed.get(call["id"])
        if previous is not None:
            if previous[0] != fingerprint:
                raise ProtocolError(
                    "client call id was reused with different arguments"
                )
            return fingerprint, previous[1]
        if (
            len(self._completed) >= _MAX_CALLS
            or self._receipt_bytes >= _MAX_RECEIPT_BYTES
        ):
            return fingerprint, _failure(
                RuntimeError("Agent client callback limit reached; create a new Agent")
            )
        return fingerprint, None

    def _store(
        self,
        call: ClientCallsCallsItem,
        fingerprint: bytes,
        result: dict[str, JSONValue],
    ) -> dict[str, JSONValue]:
        # Retain the receipt before delivery. Never remove an executed ID.
        binding = _binding.current.get()
        if binding is not None and isinstance(binding.call, dict):
            attachments = binding.call.get("_attachments")
            if attachments:
                result["attachments"] = list(attachments)
        try:
            size = len(compact_json_bytes(result))
            if size > _MAX_BYTES:
                raise ValueError(f"Callback result exceeds {_MAX_BYTES} bytes")
        except (TypeError, ValueError) as error:
            result = _failure(error)
            size = len(compact_json_bytes(result))
        self._completed[call["id"]] = (fingerprint, result)
        self._receipt_bytes += size
        return result

    def _replace_oversized_receipt(self, ident: str) -> dict[str, JSONValue]:
        """Settle a call when an older gateway refuses its result size."""
        receipt: dict[str, JSONValue] = {
            "status": "failure",
            "error": {
                "type": "client_call_result_limit",
                "message": "The gateway refused the callback result size.",
            },
        }
        if ident in self._completed:
            fingerprint, previous = self._completed[ident]
            self._completed[ident] = (fingerprint, receipt)
            self._receipt_bytes += len(compact_json_bytes(receipt)) - len(
                compact_json_bytes(previous)
            )
        return receipt

    async def adispatch(self, call: ClientCallsCallsItem) -> dict[str, JSONValue]:
        """Invoke a callback in the current async binding, at most once."""
        fingerprint, receipt = self._prepare(call)
        if receipt is not None:
            return receipt
        try:
            fn = self._functions.get(call["name"])
            if fn is None:
                raise ValueError("unknown client extension symbol")
            invoke = getattr(fn, "__vis_async_activity__", fn)
            value = _records.invoke(invoke, call["args"], call["kwargs"])
            if inspect.isawaitable(value):
                value = await value
            result: dict[str, JSONValue] = {
                "status": "success",
                "result": _records.encode_plain(value),
            }
        except Exception as error:
            result = _failure(error)
        except BaseException as error:
            self._store(call, fingerprint, _failure(error))
            raise
        return self._store(call, fingerprint, result)

    def dispatch(
        self,
        call: ClientCallsCallsItem,
    ) -> dict[str, JSONValue]:
        """Invoke a callback in the current sync binding, at most once."""
        fingerprint, receipt = self._prepare(call)
        if receipt is not None:
            return receipt
        try:
            fn = self._functions.get(call["name"])
            if fn is None:
                raise ValueError("unknown client extension symbol")
            value = _records.invoke(fn, call["args"], call["kwargs"])
            if inspect.isawaitable(value):
                try:
                    asyncio.get_running_loop()
                except RuntimeError:

                    async def resolve() -> object:
                        return await cast("Awaitable[object]", value)

                    value = asyncio.run(resolve())
                else:
                    if inspect.iscoroutine(value):
                        value.close()
                    raise RuntimeError(
                        "async client callbacks require a calling thread without a running event loop"
                    )
            result: dict[str, JSONValue] = {
                "status": "success",
                "result": _records.encode_plain(value),
            }
        except Exception as error:
            result = _failure(error)
        except BaseException as error:
            result = _failure(error)
            self._store(call, fingerprint, result)
            raise
        return self._store(call, fingerprint, result)

    def clear(self) -> None:
        self.declarations = ()
        self.manifest.clear()
        self._functions.clear()
        self._completed.clear()
        self._receipt_bytes = 0
