"""In-process SDK transport for an extension worker."""

from __future__ import annotations

import asyncio
import base64
import inspect
import json
import math
import mimetypes
import os
import time
from collections.abc import (
    AsyncGenerator,
    AsyncIterator,
    Callable,
    Generator,
    Mapping,
    Sequence,
)
from contextlib import aclosing
from os import PathLike
from pathlib import PurePosixPath
from typing import TYPE_CHECKING, Protocol, TypedDict, TypeVar, cast

from blockether.vis import _attachments, _binding, _records, errors, hooks, secrets
from blockether.vis._backend._live_view_routes import (
    _VIEW_DOORS,
    _VIEW_WATCH_DOORS,
    LiveViewRoutes,
)
from blockether.vis._backend._transport import (
    Response,
    SessionOptions,
    _field,
    snapshot_manifest,
)
from blockether.vis._binding import Binding
from blockether.vis._symbols import _app_hook_ref
from blockether.vis._wire import JSONObject, JSONValue, apply

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._backend import Args, Target


def _compiled_reload_ref(_key: object, callback: Callable[..., object]) -> str:
    return _app_hook_ref("on_reload", callback)


_Validator = Callable[..., object]
_SyncResult = TypeVar("_SyncResult")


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
    from blockether.vis._entities.view import _validator_list

    def one(f: object, path: str) -> dict[str, object]:
        if not isinstance(f, dict):
            raise TypeError("each node is a dict of snake_case string keys")
        spec = {str(k): v for k, v in f.items()}
        kind = spec.get("type")
        if complaint := _contracts.form_kind_error(kind, f"{path}/type"):
            raise ValueError(f"hitl.ask() does not take {kind} nodes: {complaint}")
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


def _call_sync(
    callback: Callable[..., _SyncResult], name: str, *args: object
) -> _SyncResult:
    result = callback(*args)
    if inspect.isawaitable(result):
        if inspect.iscoroutine(result):
            result.close()
        raise TypeError(f"{name} returned an awaitable")
    return result


class _AttachmentLimit:
    def __init__(self, value: int | None) -> None:
        self.value = value

    def attachment_limit(self) -> int | None:
        return self.value


class Door(Protocol):
    """The operations of the engine that `HostBackend` calls by name."""

    def log(self, level: str, message: str, owner: str | None) -> None: ...

    def contract_problems(
        self, name: str, definition: str | None, value: str
    ) -> list[str]: ...

    def setting_declarations(
        self, specs: list[dict[str, object]]
    ) -> list[_types.Setting]: ...

    def setting_root(self) -> str: ...

    def setting(self, id: str, default: JSONValue) -> JSONValue: ...

    def request(self, frame: str) -> str: ...

    def request_input(
        self,
        request_json: str,
        validator_arities_json: str,
        run_validator: Callable[[str, int, str, str], str],
    ) -> str: ...

    def live(self, envelope_json: str, listener: object = None) -> str: ...

    def call_tool(self, tool: str, args: object, kwargs: object) -> object: ...

    def activity(self, presentation: object) -> bool: ...

    def has_attachment_store(self) -> bool: ...

    def attachment_limit(self) -> int | None: ...

    def show_attachment(
        self, target: str, version: int | None
    ) -> Sequence[str | int]: ...

    def async_start(self, member: str, args: tuple[object, ...]) -> str: ...

    def async_poll(self, id: str) -> _DoorReply | None: ...

    def async_cancel(self, id: str) -> None: ...

    def stream_open(
        self, path: str, path_params: Mapping[str, str], query: Mapping[str, object]
    ) -> str: ...

    def stream_poll(self, key: str, wait_ms: int) -> list[object] | None: ...

    def stream_close(self, key: str) -> None: ...


class _DoorReply(TypedDict):
    """The end of an async call: an error or its value."""

    error: str
    value: object


class HostBackend(LiveViewRoutes):
    """Use the engine's extension door, not a separate gateway connection."""

    def __init__(self, door: object) -> None:
        self.door = cast("Door", door)
        self.registration: dict[str, object] = {"spec": None}

    def log(self, level: str, message: str, owner: str | None) -> None:
        self.door.log(level, message, owner)

    def contract_problems(
        self, name: str, definition: str | None, value: object
    ) -> list[str]:
        return self.door.contract_problems(
            name, definition, json.dumps(value, allow_nan=False)
        )

    def setting_declarations(
        self, specs: list[dict[str, object]]
    ) -> list[_types.Setting]:
        return self.door.setting_declarations(specs)

    @staticmethod
    def _setting_default(setting: Target, root: str) -> JSONValue:
        read = setting["read"]
        saved = None if read is None else read(root)
        return setting["default"] if saved is None else saved

    def request(
        self,
        method: str,
        route: str,
        *,
        path: Mapping[str, object],
        query: Mapping[str, object] | None,
        body: object = None,
        content: bytes | None = None,
        timeout: float | None = None,
    ) -> Response:
        frame = self._frame(
            method, route, path, query, body if content is None else content
        )
        raw = self.door.request(json.dumps(frame, allow_nan=False))
        return self._door_response(raw)

    def _door_response(self, text: str) -> Response:
        try:
            raw = json.loads(text)
        except (ValueError, TypeError):
            raise errors.ProtocolError("malformed host reply") from None
        return self._response(raw)

    async def _door(self, member: str, *args: object) -> object:
        if not hasattr(self.door, "async_start"):
            return await asyncio.to_thread(getattr(self.door, member), *args)
        id = self.door.async_start(member, args)
        try:
            while (result := self.door.async_poll(id)) is None:
                await asyncio.sleep(0.01)
            if "error" in result:
                raise errors.TransportError(result["error"])
            return result["value"]
        finally:
            self.door.async_cancel(id)

    async def arequest(
        self,
        method: str,
        route: str,
        *,
        path: Mapping[str, object],
        query: Mapping[str, object] | None,
        body: object = None,
        content: bytes | None = None,
        timeout: float | None = None,
    ) -> Response:
        frame = self._frame(
            method, route, path, query, body if content is None else content
        )
        raw = await self._door("request", json.dumps(frame, allow_nan=False))
        return self._door_response(cast(str, raw))

    def call(self, op: str, args: Args, binding: Binding) -> object:
        self._admit(op)
        if op == "Setting.get":
            setting = args["self"]
            default = (
                self._setting_default(setting, self.door.setting_root())
                if setting.get("read") is not None
                else setting["default"]
            )
            return self.door.setting(setting["name"], default)
        if op == "tools.call":
            _binding.call(binding)
            return self.door.call_tool(
                cast(str, args["name"]),
                _records.tool_data(args["args"]),
                _records.tool_data(args["kwargs"]),
            )
        if op == "hitl.ask":
            return json.loads(self.door.request_input(*self._input(args)))
        if (params := self._view_open_args(op, args)) is not None and (
            opening := self._view_listener(params, binding, _compiled_reload_ref)
        ) is not None:
            request, relay = opening
            return self._view_reply(
                request,
                json.loads(self.door.live(json.dumps(request), relay)),
                params,
                relay,
            )
        if op in _VIEW_WATCH_DOORS and self._owns_view(args, binding):
            return json.loads(
                self.door.live(json.dumps(self._view_watch_payload(op, args)))
            )
        if op in _VIEW_DOORS and self._owns_view(args, binding):
            return json.loads(
                self.door.live(json.dumps(self._view_payload(op, args, binding)))
            )
        if (door := self._callback_attachment_door(op, args, binding)) is not None:
            if self.door.has_attachment_store():
                raw = getattr(self.door, door[0])(*door[1:])
                return self._callback_attachment_result(op, args, raw)
        return super().call(op, args, binding)

    async def acall(self, op: str, args: Args, binding: Binding) -> object:
        self._admit(op)
        if op == "Setting.get":
            setting = args["self"]
            default = (
                self._setting_default(
                    setting, cast(str, await self._door("setting_root"))
                )
                if setting.get("read") is not None
                else setting["default"]
            )
            return await self._door("setting", setting["name"], default)
        if op == "tools.call":
            _binding.call(binding)
            return await self._door(
                "call_tool",
                args["name"],
                _records.tool_data(args["args"]),
                _records.tool_data(args["kwargs"]),
            )
        if op == "hitl.ask":
            answer = await self._door("request_input", *self._input(args))
            return json.loads(cast(str, answer))
        if (params := self._view_open_args(op, args)) is not None and (
            opening := self._view_listener(params, binding, _compiled_reload_ref)
        ) is not None:
            request, relay = opening
            raw = cast(str, await self._door("live", json.dumps(request), relay))
            return self._view_reply(request, json.loads(raw), params, relay)
        if op in _VIEW_WATCH_DOORS and self._owns_view(args, binding):
            watch = json.dumps(self._view_watch_payload(op, args))
            return json.loads(cast(str, await self._door("live", watch)))
        if op in _VIEW_DOORS and self._owns_view(args, binding):
            change = json.dumps(self._view_payload(op, args, binding))
            return json.loads(cast(str, await self._door("live", change)))
        if (door := self._callback_attachment_door(op, args, binding)) is not None:
            if await self._door("has_attachment_store"):
                return self._callback_attachment_result(
                    op, args, await self._door(*door)
                )
        return await super().acall(op, args, binding)

    def _callback_attachment_door(
        self, op: str, args: Args, binding: Binding
    ) -> tuple[str, *tuple[object, ...]] | None:
        # The calling block can see artifacts that the gateway cannot see yet.
        if binding.call is None or args.get("session") != binding.session_id:
            return None
        if op == "Attachment.get" and isinstance(args["target"], str):
            return (
                "get_attachment",
                *_attachments._attachment_target(
                    "get_attachment", args["target"], args["version"]
                ),
            )
        if op == "Attachment.list" and args["turns"] is None:
            return ("list_attachments",)
        if op == "Attachment.read":
            return ("read_attachment", args["self"]["id"], None)
        return None

    def _callback_attachment_result(self, op: str, args: Args, raw: object) -> object:
        if op == "Attachment.read":
            return base64.b64decode(cast(str, raw)) if raw else b""
        if op == "Attachment.get":
            row = _attachments._attachment_json(cast(str, raw), "get_attachment")
            return {"session_id": args["session"], **_attachments._attachment_row(row)}
        rows = [
            {"session_id": args["session"], **_attachments._attachment_row(row)}
            for row in _attachments._attachment_json(cast(str, raw), "list_attachments")
        ]
        name = args["name"]
        return (
            rows
            if name is None
            else [row for row in rows if row.get("filename") == name]
        )

    def _input(
        self, args: Args
    ) -> tuple[str, str, Callable[[str, int, str, str], str]]:
        from blockether.vis._entities.view import _validator_arity

        options = cast("dict[str, JSONValue]", dict(args["options"]))
        if "timeout_ms" in options:
            raise TypeError("hitl.ask takes timeout=<seconds>, not timeout_ms")
        seconds = options.pop("timeout", None)
        if seconds is not None:
            if (
                (type(seconds) is not int and type(seconds) is not float)
                or not math.isfinite(seconds)
                or seconds < 0
            ):
                raise ValueError(
                    "timeout must be a finite nonnegative number of seconds"
                )
            options["timeout_ms"] = math.ceil(seconds * 1000)
        validators: dict[str, list[_Validator]] = {}
        request = _request_spec(
            args["title"],
            cast("Sequence[Mapping[str, object]]", args["nodes"]),
            options,
            validators,
        )

        def run(name: str, index: int, value_json: str, values_json: str) -> str:
            check = validators[name][index]
            values = (json.loads(value_json),)
            if _validator_arity(check) == 2:
                values += (json.loads(values_json),)
            verdict = _call_sync(check, "validate", *values)
            if verdict is True:
                verdict = None
            elif verdict is not None and verdict is not False:
                verdict = str(verdict)
            return json.dumps(verdict)

        return (
            json.dumps(request),
            json.dumps({name: len(checks) for name, checks in validators.items()}),
            run,
        )

    def session_options(self, project: str | PathLike[str]) -> SessionOptions:
        path = PurePosixPath(project)
        if not path.is_absolute():
            raise ValueError("project must be an absolute path on the host machine")
        return {"root": str(path), "channel": "app"}

    def _local(self, op_id: str, args: Args, binding: Binding) -> object:
        op = op_id
        if self._dispatch.operation(op)["scope"] == "call":
            _binding.call(binding)
        if op == "secrets.get":
            return self.door.call_tool(op, [], {"name": args["name"]})
        if op == "Session.current":
            return {"id": _binding.session_id(binding)}
        if op == "Session.options":
            path = PurePosixPath(args["project"])
            if not path.is_absolute():
                raise ValueError("project must be an absolute path on the host machine")
            return {"root": str(path), "channel": "app"}
        if op == "Session.snapshot_manifest":
            return snapshot_manifest(cast(bytes, args["data"]))
        if op == "Space.council":
            return {"space_id": args["self"]["id"], "session_id": binding.session_id}
        if op == "Attachment.publish":
            member, options = self._publication(
                args,
                _attachments._attachment_source(
                    args["source"], args["filename"], self.door
                ),
            )
            return self._descriptor(getattr(self.door, member)(options))
        if op == "Attachment.show":
            shown = self.door.show_attachment(args["self"]["id"], None)
            return self._shown(shown)
        if op == "activity.publish":
            return self.door.activity(args["activity"].to_wire())
        if op == "context.env":
            return os.environ.get(cast(str, args["name"]), args["default"])
        if op == "tools.get":
            return args["name"]
        if op == "secrets.write_file":
            return apply(secrets._write_private_file, args)
        mod, name = op.split(".")
        if mod == "hooks":
            return apply(getattr(hooks, "_" + name), args)
        if mod == "sounds":
            raise errors.PermissionDenied("An extension cannot change sound presets")
        if mod in {"context", "python"}:
            return getattr(self.door, self._member(mod, name))()
        return super()._local(op, args, binding)

    @staticmethod
    def _member(mod: str, name: str) -> str:
        if mod == "python":
            return "python_" + name
        return "tool_call_provider" if name == "provider" else name

    async def _alocal(self, op_id: str, args: Args, binding: Binding) -> object:
        op = op_id
        mod, name = op.split(".")
        if op == "activity.publish":
            _binding.call(binding)
            return await self._door("activity", args["activity"].to_wire())
        if op == "Attachment.publish":
            _binding.call(binding)
            return await self._publish_attachment(args)
        if op == "Attachment.show":
            return self._shown(
                await self._door("show_attachment", args["self"]["id"], None)
            )
        if op == "secrets.write_file":
            return await asyncio.to_thread(apply, secrets._write_private_file, args)
        if mod == "python" or (mod == "context" and name != "env"):
            if self._dispatch.operation(op)["scope"] == "call":
                _binding.call(binding)
            return await self._door(self._member(mod, name))
        return self._local(op, args, binding)

    async def _publish_attachment(self, args: Args) -> object:
        limit = await self._door("attachment_limit")
        source = await asyncio.to_thread(
            _attachments._attachment_source,
            args["source"],
            args["filename"],
            _AttachmentLimit(cast("int | None", limit)),
        )
        member, options = self._publication(args, source)
        return self._descriptor(await self._door(member, options))

    @staticmethod
    def _shown(row: object) -> JSONObject:
        """The queued image: its id, filename, media type and size."""
        names = ("id", "filename", "media_type", "size")
        return dict(zip(names, cast("Sequence[str | int]", row), strict=True))

    @staticmethod
    def _publication(
        args: Args, source: tuple[bytes | None, str, str | None, int]
    ) -> tuple[str, dict[str, object]]:
        """The door member that stores a file, and its options."""
        data, name, path, _ = source
        options: dict[str, object] = {
            "filename": name,
            "media_type": args["media_type"],
            "media_type_hint": mimetypes.guess_type(name)[0],
            "kind": args["kind"],
            "audience": _attachments._attachment_audience(args["audience"] or "both"),
            "label": _attachments._attachment_caption(args["label"]),
        }
        if data is None:
            options["path"] = path
            member = "attach_reference"
        else:
            options["base64"] = base64.b64encode(data).decode("ascii")
            member = "attach"
        return member, {k: v for k, v in options.items() if v is not None}

    @staticmethod
    def _descriptor(raw: object) -> JSONObject:
        """The descriptor of a stored file."""
        row = _attachments._attachment_row(
            _attachments._attachment_json(cast(str, raw), "attach")
        )
        row.pop("display", None)
        row.pop("is_document", None)
        return row

    def stream(
        self, op: str, args: Args, binding: Binding
    ) -> Generator[object, None, None]:
        self._admit(op)
        return super().stream(op, args, binding)

    async def astream(
        self, op: str, args: Args, binding: Binding
    ) -> AsyncGenerator[object, None]:
        self._admit(op)
        async with aclosing(super().astream(op, args, binding)) as events:
            async for event in events:
                yield event

    def _stream(
        self,
        method: str,
        path: str,
        path_params: Mapping[str, str],
        query: Mapping[str, object],
        body: object,
        timeout: float | None,
    ) -> Generator[object, None, None]:
        if path.endswith("/jobs/:job-id/events"):
            target = path.removesuffix("/events")
            previous = None
            while True:
                raw = self._request(method, target, path_params, {}, None, timeout)
                job = cast("_types.VoiceJob", raw)
                if job != previous:
                    yield job
                    previous = job
                if job["is_done"]:
                    return
                time.sleep(0.15)
        elif path == "/v1/sessions/:sid/events-since":
            while True:
                raw = self._request(method, path, path_params, query, body, timeout)
                page = cast("_types.SessionEvents", raw)
                yield from page["events"]
                query = {**query, "cursor": _field(raw, "cursor", int)}
                time.sleep(0.15)
        else:
            key = self.door.stream_open(path, path_params, query)
            try:
                while (page := self.door.stream_poll(key, 150)) is not None:
                    yield from page
            finally:
                self.door.stream_close(key)

    async def _astream(
        self,
        method: str,
        path: str,
        path_params: Mapping[str, str],
        query: Mapping[str, object],
        body: object,
        timeout: float | None,
    ) -> AsyncIterator[object]:
        if path.endswith("/jobs/:job-id/events"):
            target = path.removesuffix("/events")
            previous = None
            while True:
                raw = await self._arequest(
                    method, target, path_params, {}, None, timeout
                )
                job = cast("_types.VoiceJob", raw)
                if job != previous:
                    yield job
                    previous = job
                if job["is_done"]:
                    return
                await asyncio.sleep(0.15)
        elif path == "/v1/sessions/:sid/events-since":
            while True:
                raw = await self._arequest(
                    method, path, path_params, query, body, timeout
                )
                page = cast("_types.SessionEvents", raw)
                for event in page["events"]:
                    yield event
                query = {**query, "cursor": _field(raw, "cursor", int)}
                await asyncio.sleep(0.15)
        else:
            key = self.door.stream_open(path, path_params, query)
            try:
                while (page := await self._door("stream_poll", key, 150)) is not None:
                    for event in cast("list[object]", page):
                        yield event
            finally:
                self.door.stream_close(key)
