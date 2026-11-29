"""Session-owned application callables. Only declarations and JSON cross the wire."""

from __future__ import annotations

import asyncio
import hashlib
import inspect
import json
import math
import re
import threading
from collections.abc import Awaitable, Callable, Iterable, Mapping
from contextvars import ContextVar
from dataclasses import fields, is_dataclass, replace
from typing import cast

import blockether.vis.extension as vis
from blockether.vis import _contracts

from ._client import EngineClient, GatewayError, ProtocolError, Session
from ._types import ClientCallsCallsItem, JSONValue

_MAX_BYTES = 1024 * 1024
_MAX_CALLS = 4096
_MAX_RECEIPT_BYTES = 16 * 1024 * 1024


def _owner_slug(name: str) -> str:
    """The app owner of a client extension: its name as an SDK owner slug."""
    slug = re.sub(r"[^a-z0-9._-]+", "-", name.strip().lower()).strip("._-")
    return slug[:64].rstrip("._-") or "extension"


def _json_value(value: object, *, depth: int = 0) -> JSONValue:
    """Copy public result data without object loading, default execution or repr()."""
    if depth > 64:
        raise ValueError("callback result nesting exceeds 64 levels")
    if value is None or isinstance(value, (str, bool, int)):
        return value
    if isinstance(value, float):
        if not math.isfinite(value):
            raise ValueError("callback results require finite numbers")
        return value
    if is_dataclass(value) and not isinstance(value, type):
        value = {field.name: getattr(value, field.name) for field in fields(value)}
    if isinstance(value, Mapping):
        if not all(isinstance(key, str) for key in value):
            raise TypeError("callback result object keys must be strings")
        return {key: _json_value(item, depth=depth + 1) for key, item in value.items()}
    if isinstance(value, (list, tuple)):
        return [_json_value(item, depth=depth + 1) for item in value]
    raise TypeError(f"unsupported callback result type: {type(value).__name__}")


def _json_text(value: object) -> str:
    text = json.dumps(
        value, allow_nan=False, ensure_ascii=True, separators=(",", ":"), sort_keys=True
    )
    if len(text.encode("utf-8")) > _MAX_BYTES:
        raise ValueError("callback payload exceeds 1 MiB")
    return text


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
    if isinstance(answer, Mapping) and answer.get("marker") == "block":
        return str(answer.get("reason") or "Refused by an application gate.")
    return answer


class ClientExtensions:
    """Hold one Agent's declarations and invocation receipts on its calling thread."""

    def __init__(self, declarations: Iterable[vis.Extension] = ()) -> None:
        self.declarations = tuple(declarations)
        self.manifest = []
        self._functions = {}
        self._owners = {}
        self._completed = {}
        self._receipt_bytes = 0
        self._thread = threading.get_ident()
        self._draining = False
        names, aliases = set(), set()
        for extension in self.declarations:
            if not isinstance(extension, vis.Extension):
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
                    self._owners[name] = _owner_slug(extension.name)
                    symbols.append(
                        {
                            key: value
                            for key, value in item.items()
                            if key not in ("fn", "marker")
                        }
                    )
            gates = []
            for number, hook in enumerate(extension.op_hooks):
                # A gate callable is not a tool: the model never sees its name.
                name = f"vis_gate_{len(self.manifest)}_{number}"
                if name in self._functions:
                    raise ValueError(f"client symbol collision: {name}")
                self._functions[name] = _gate(hook.fn)
                self._owners[name] = _owner_slug(extension.name)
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
        _json_text({"extensions": self.manifest})

    def _successor(self, declarations: Iterable[vis.Extension]) -> ClientExtensions:
        """Validate a new declaration set that keeps the receipts of executed calls."""
        successor = ClientExtensions(declarations)
        successor._completed = self._completed
        successor._receipt_bytes = self._receipt_bytes
        return successor

    def with_extension(self, extension: vis.Extension) -> ClientExtensions:
        """Return these declarations with one more extension added."""
        return self._successor((*self.declarations, extension))

    def with_prompt(self, name: str, prompt: str | None) -> ClientExtensions:
        """Return these declarations with a new static prompt for one extension."""
        if prompt is not None and not isinstance(prompt, str):
            raise TypeError("an extension prompt update must be text or None")
        if not any(extension.name == name for extension in self.declarations):
            raise ValueError(f"no client extension is named {name!r}")
        return self._successor(
            replace(extension, prompt=prompt) if extension.name == name else extension
            for extension in self.declarations
        )

    def _check_thread(self) -> None:
        if threading.get_ident() != self._thread:
            raise RuntimeError("client extensions must run on their SDK calling thread")

    def dispatch(
        self,
        call: ClientCallsCallsItem,
        publish: Callable[[dict[str, JSONValue]], bool],
        session: Session | None = None,
    ) -> dict[str, JSONValue]:
        """Run one client call. With `session`, its apps use that session's HTTP door."""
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
        fingerprint = hashlib.sha256(_json_text(call).encode("utf-8")).digest()
        previous = self._completed.get(call["id"])
        if previous is not None:
            if previous[0] != fingerprint:
                raise ProtocolError(
                    "client call id was reused with different arguments"
                )
            return previous[1]
        if (
            len(self._completed) >= _MAX_CALLS
            or self._receipt_bytes >= _MAX_RECEIPT_BYTES
        ):
            return _failure(
                RuntimeError("Agent client callback limit reached; create a new Agent")
            )
        publisher = cast(
            "ContextVar[Callable[[dict[str, JSONValue]], bool] | None]",
            vis._activity_publisher,
        )
        token = publisher.set(publish)
        door = None
        if session is not None and call["name"] in self._owners:
            door = vis._app_door.set(vis._AppDoor(session, self._owners[call["name"]]))
        try:
            try:
                fn = self._functions.get(call["name"])
                if fn is None:
                    raise ValueError("unknown client extension symbol")
                value = fn(*call["args"], **call["kwargs"])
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
                    "result": _json_value(value),
                }
                _json_text(result)
            except Exception as error:
                result = _failure(error)
            except BaseException as error:
                result = _failure(error)
                self._completed[call["id"]] = (fingerprint, result)
                self._receipt_bytes += len(_json_text(result))
                raise
            # Retain the receipt BEFORE delivery: retrying a lost ACK must not
            # invoke application code a second time. Never evict executed IDs.
            self._completed[call["id"]] = (fingerprint, result)
            self._receipt_bytes += len(_json_text(result))
            return result
        finally:
            if door is not None:
                vis._app_door.reset(door)
            publisher.reset(token)

    def drain(self, client: EngineClient, session_id: str) -> None:
        self._check_thread()
        if self._draining:
            return
        self._draining = True
        try:
            batch = client.routes.get_session_client_calls(session_id)
            if (
                not isinstance(batch, dict)
                or set(batch) != {"calls"}
                or not isinstance(batch["calls"], list)
                or len(batch["calls"]) > 64
            ):
                raise ProtocolError("invalid client extension call batch")
            for call in batch["calls"]:
                # Dispatch validates the entire shape before application code.
                if not isinstance(call, dict) or not isinstance(call.get("id"), str):
                    raise ProtocolError("invalid client extension call")

                def publish(
                    presentation: dict[str, JSONValue], call_id: str = call["id"]
                ) -> bool:
                    client.routes.post_session_client_call_activity(
                        session_id, call_id, body=presentation
                    )
                    return True

                result = self.dispatch(
                    call, publish, client.sessions.handle(session_id)
                )
                try:
                    client.routes.post_session_client_call_result(
                        session_id, call["id"], body=result
                    )
                except GatewayError as error:
                    if error.status != 410 or error.code != "client_call_gone":
                        raise
        finally:
            self._draining = False

    def clear(self) -> None:
        self.declarations = ()
        self.manifest.clear()
        self._functions.clear()
        self._completed.clear()
        self._receipt_bytes = 0
