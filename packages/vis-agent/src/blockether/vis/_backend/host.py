"""In-process SDK transport for an extension worker."""

from __future__ import annotations

import asyncio
import base64
import inspect
import json
import math
import mimetypes
import os
import re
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
from typing import TYPE_CHECKING, Any, TypeVar
from urllib.parse import quote, urlencode

from blockether.vis import _attachments, _binding, _records, errors, hooks, secrets
from blockether.vis._backend import Args
from blockether.vis._backend._routes import RouteBackend
from blockether.vis._backend._transport import Response, SessionOptions, _decode_route
from blockether.vis._binding import Binding
from blockether.vis._contracts import schema
from blockether.vis._ops import table
from blockether.vis._symbols import _app_hook_ref
from blockether.vis._wire import JSONValue, to_wire

if TYPE_CHECKING:
    from blockether.vis._entities.view import _EventRelay

_OPERATIONS = {
    (method.upper(), entry["path"]): spec
    for entry in schema("gateway")["x-vis-routes"]
    if entry["audience"] == "sdk"
    for method, spec in entry["operations"].items()
}


_VIEW_WATCH_DOORS = {
    "View._watch": "watch",
    "View._watch_result": "watch_result",
    "View._unwatch": "unwatch",
}


_VIEW_DOORS = {
    "View.update": "patch",
    "View.flush": "patch",
    "View.log": "patch",
    "View.add": "patch",
    "View.drop": "patch",
    "View.set_agent_note": "patch",
    "View.set_shortcuts": "patch",
    "View.state": "state",
    "View.values": "state",
    "View.submission": "state",
    "View.submissions": "state",
    "View.thread": "state",
    "View.changed": "events",
    "View.events": "events",
    "View.run": "events",
    "View.close": "close",
    "View.archive": "archive",
    "View.reply": "reply",
    "View.set_status": "submission",
    "View._validated": "validated",
}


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


class HostBackend(RouteBackend):
    """Use the engine's extension door, not a separate gateway connection."""

    def __init__(self, door: Any) -> None:
        self.door = door
        self.registration: dict[str, Any] = {"spec": None}

    def log(self, level: str, message: str, owner: str | None) -> None:
        self.door.log(level, message, owner)

    def contract_problems(
        self, name: str, definition: str | None, value: Any
    ) -> list[str]:
        return self.door.contract_problems(
            name, definition, json.dumps(value, allow_nan=False)
        )

    def setting_declarations(
        self, specs: list[dict[str, object]]
    ) -> list[dict[str, Any]]:
        return self.door.setting_declarations(specs)

    @staticmethod
    def _setting_default(setting: dict[str, Any], root: str) -> Any:
        saved = setting["read"](root)
        return setting["default"] if saved is None else saved

    @staticmethod
    def _admit(op: str) -> None:
        if op in table()["host_denied"]:
            raise errors.PermissionDenied(f"An extension cannot call {op}")

    def _frame(
        self,
        method: str,
        path: str,
        path_params: Mapping[str, Any],
        query: Mapping[str, Any],
        body: Any,
    ) -> str:
        def segment(part: str) -> str:
            if not part.startswith(":"):
                return part
            value = str(path_params[part[1:]])
            if not value or value in {".", ".."}:
                raise ValueError("path identifiers must be nonempty, non-dot segments")
            return quote(value, safe="")

        frame = {
            "method": method,
            "route": "/".join(map(segment, path.split("/"))),
            "query": urlencode(query) if query else None,
        }
        if _OPERATIONS[(method, path)]["request"] == "binary":
            frame["content"] = base64.b64encode(bytes(body)).decode("ascii")
        elif body is not None:
            wire_body = to_wire(body)
            if method == "POST" and path == "/v1/events":
                frame["body_json"] = json.dumps(wire_body, allow_nan=False)
            else:
                frame["body"] = wire_body
        return json.dumps(frame, allow_nan=False)

    @staticmethod
    def _response(text: str) -> Response:
        try:
            envelope = json.loads(text)
            status = envelope["status"]
            headers = envelope.get("headers") or {}
            content = base64.b64decode(envelope["content"], validate=True)
            if type(status) is not int or not isinstance(headers, dict):
                raise ValueError("bad host reply fields")
        except (ValueError, TypeError, KeyError):
            raise errors.ProtocolError("malformed host reply") from None
        if not 200 <= status < 300:
            code = "http_error"
            try:
                reply = json.loads(content[:65536])
                candidate = (reply.get("error") or {}).get("type") or reply.get(
                    "reason"
                )
                if isinstance(candidate, str) and re.fullmatch(
                    r"[a-z][a-z0-9_-]{0,63}", candidate
                ):
                    code = candidate
            except (AttributeError, ValueError):
                pass
            error = errors.GatewayError(status, code)
            if status == 403:
                raise errors.PermissionDenied(str(error)) from None
            raise error from None
        return Response(status, content, headers)

    @staticmethod
    def _decode(method: str, path: str, response: Response) -> Any:
        return _decode_route(path, response, _OPERATIONS[(method, path)])

    def request(
        self,
        method: str,
        route: str,
        *,
        path: Mapping[str, Any],
        query: Mapping[str, Any],
        body: Any = None,
        content: bytes | None = None,
        timeout: float | None = None,
    ) -> Response:
        frame = self._frame(
            method, route, path, query, body if content is None else content
        )
        return self._response(self.door.request(frame))

    def _request(
        self,
        method: str,
        path: str,
        path_params: Mapping[str, Any],
        query: Mapping[str, Any],
        body: Any,
        timeout: float | None,
    ) -> Any:
        reply = self.request(
            method, path, path=path_params, query=query, body=body, timeout=timeout
        )
        return self._decode(method, path, reply)

    async def _door(self, member: str, *args: Any) -> Any:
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
        path: Mapping[str, Any],
        query: Mapping[str, Any],
        body: Any = None,
        content: bytes | None = None,
        timeout: float | None = None,
    ) -> Response:
        frame = self._frame(
            method, route, path, query, body if content is None else content
        )
        return self._response(await self._door("request", frame))

    async def _arequest(
        self,
        method: str,
        path: str,
        path_params: Mapping[str, Any],
        query: Mapping[str, Any],
        body: Any,
        timeout: float | None,
    ) -> Any:
        reply = await self.arequest(
            method, path, path=path_params, query=query, body=body, timeout=timeout
        )
        return self._decode(method, path, reply)

    def call(self, op: str, args: Args, binding: Binding) -> Any:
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
            result = self.door.call_tool(
                args["name"],
                _records.tool_data(args["args"]),
                _records.tool_data(args["kwargs"]),
            )
            if args["name"] == "bash":
                from blockether.vis._shell_tool import shell_tool_result

                return shell_tool_result(result, self.door.shell_task)
            return result
        if op == "hitl.ask":
            return json.loads(self.door.request_input(*self._input(args)))
        if (params := self._view_open_args(op, args)) is not None and (
            opening := self._view_listener(params, binding)
        ) is not None:
            request, relay = opening
            return self._view_reply(
                request, self.door.live(request, relay), params, relay
            )
        if op in _VIEW_WATCH_DOORS and self._owns_view(args, binding):
            return json.loads(self.door.live(self._view_watch_request(op, args)))
        if op in _VIEW_DOORS and self._owns_view(args, binding):
            return json.loads(self.door.live(self._view_request(op, args, binding)))
        if (door := self._callback_attachment_door(op, args, binding)) is not None:
            if self.door.has_attachment_store():
                raw = getattr(self.door, door[0])(*door[1:])
                return self._callback_attachment_result(op, args, raw)
        return super().call(op, args, binding)

    async def acall(self, op: str, args: Args, binding: Binding) -> Any:
        self._admit(op)
        if op == "Setting.get":
            setting = args["self"]
            default = (
                self._setting_default(setting, await self._door("setting_root"))
                if setting.get("read") is not None
                else setting["default"]
            )
            return await self._door("setting", setting["name"], default)
        if op == "tools.call":
            _binding.call(binding)
            result = await self._door(
                "call_tool",
                args["name"],
                _records.tool_data(args["args"]),
                _records.tool_data(args["kwargs"]),
            )
            if args["name"] == "bash":
                from blockether.vis._shell_tool import shell_tool_result

                return shell_tool_result(result, self.door.shell_task)
            return result
        if op == "hitl.ask":
            return json.loads(await self._door("request_input", *self._input(args)))
        if (params := self._view_open_args(op, args)) is not None and (
            opening := self._view_listener(params, binding)
        ) is not None:
            request, relay = opening
            raw = await self._door("live", request, relay)
            return self._view_reply(request, raw, params, relay)
        if op in _VIEW_WATCH_DOORS and self._owns_view(args, binding):
            return json.loads(
                await self._door("live", self._view_watch_request(op, args))
            )
        if op in _VIEW_DOORS and self._owns_view(args, binding):
            return json.loads(
                await self._door("live", self._view_request(op, args, binding))
            )
        if (door := self._callback_attachment_door(op, args, binding)) is not None:
            if await self._door("has_attachment_store"):
                return self._callback_attachment_result(
                    op, args, await self._door(*door)
                )
        return await super().acall(op, args, binding)

    def _callback_attachment_door(
        self, op: str, args: Args, binding: Binding
    ) -> tuple[Any, ...] | None:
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

    def _callback_attachment_result(self, op: str, args: Args, raw: Any) -> Any:
        if op == "Attachment.read":
            return base64.b64decode(raw) if raw else b""
        if op == "Attachment.get":
            row = _attachments._attachment_json(raw, "get_attachment")
            return {"session_id": args["session"], **_attachments._attachment_row(row)}
        rows = [
            {"session_id": args["session"], **_attachments._attachment_row(row)}
            for row in _attachments._attachment_json(raw, "list_attachments")
        ]
        name = args["name"]
        return (
            rows
            if name is None
            else [row for row in rows if row.get("filename") == name]
        )

    @staticmethod
    def _owns_view(args: Args, binding: Binding) -> bool:
        return (
            args["self"].get("placement") == "global"
            or args["self"].get("session_id") == binding.session_id
        )

    @staticmethod
    def _view_watch_request(op: str, args: Args) -> str:
        envelope = {"op": _VIEW_WATCH_DOORS[op], "view_id": args["self"]["id"]}
        envelope.update(
            {
                key: args[key]
                for key in ("after", "after_seq", "watch_id")
                if key in args
            }
        )
        if op == "View._watch_result":
            envelope["timeout_ms"] = args["wait_ms"]
        return json.dumps(envelope)

    def _view_request(self, op: str, args: Args, binding: Binding) -> str:
        route = (
            self._view_verdict_route(args)
            if op == "View._validated"
            else self._dispatch.require(op, args, binding)
        )
        verb = _VIEW_DOORS[op]
        body = dict(route.body or {})
        envelope = {"op": verb, "view_id": route.path_params["view-id"]}
        if verb == "patch":
            if "validators" in body:
                envelope["validators"] = body.pop("validators")
            envelope.update({"patch": body} if "ops" in body else body)
        elif verb == "close":
            envelope["ending"] = body
        elif verb == "events":
            envelope.update(
                after=route.query.get("after", 0),
                timeout_ms=route.query.get("wait_ms", 0),
                public_only=True,
            )
        else:
            envelope.update(body)
        return json.dumps(to_wire(envelope))

    @staticmethod
    def _view_open_args(op: str, args: Args) -> Args | None:
        if op not in {"View.open", "View.attach"}:
            return None
        if op == "View.open":
            return args
        app = args["app"]
        if not isinstance(app, Mapping):
            raise TypeError(
                "an app must be a ui.app declaration or an app attachment row"
            )
        if app.get("placement") != "attachment":
            return None
        options = dict(app)
        title = options.pop("title")
        nodes = options.pop("nodes")
        options.pop("placement")
        key = options.pop("key", None)
        placement = "global" if options.get("scope") == "global" else "attachment"
        return {
            "title": title,
            "nodes": nodes,
            "key": key,
            "on_event": args["on_event"],
            "placement": placement,
            "session": args.get("session"),
            "options": options,
            "on_reload": args.get("on_reload"),
        }

    def _view_listener(
        self, args: Args, binding: Binding
    ) -> tuple[str, _EventRelay] | None:
        route, relay = self._view_relay(
            self._dispatch.require("View.open", args, binding), args
        )
        placement = args["placement"]
        sid = route.path_params.get("sid")
        on_reload = args.get("on_reload")
        hooks = {}
        if on_reload is not None:
            if not str(args.get("key") or "").strip():
                raise ValueError("on_reload needs an app with a key")
            hooks["reload"] = _app_hook_ref("on_reload", on_reload)
        if sid is not None and sid != binding.session_id:
            if relay.callback is not None or relay.validators or hooks:
                raise errors.PermissionDenied("A view callback needs the bound session")
            return None
        wire_placement = "attachment"
        if placement == "inline" or (
            placement == "session"
            and not (args.get("key") or relay.callback or relay.validators)
        ):
            wire_placement = "inline"
        elif placement == "session":
            wire_placement = "panel"
        view = {**route.body, "placement": wire_placement}
        if placement == "global":
            view["scope"] = "global"
        if sid is not None:
            view["session_id"] = sid
        if wire_placement != "inline" and "key" not in view:
            from uuid import uuid4

            view["key"] = str(uuid4())
        validators = view.pop("validators")
        envelope = {"op": "open", "view": to_wire(view), "validators": validators}
        if hooks:
            envelope["hooks"] = hooks
        return json.dumps(envelope), relay

    @staticmethod
    def _view_reply(request: str, raw: str, args: Args, relay: _EventRelay) -> Any:
        view = json.loads(request)["view"]
        placement = "session" if view["placement"] == "panel" else view["placement"]
        if view.get("scope") == "global":
            placement = "global"
        return {
            "session_id": view.get("session_id"),
            "placement": placement,
            "_is_pushed": placement != "inline",
            "_event_relay": relay,
            **(
                {"_flush_ms": options["flush_ms"]}
                if (options := args["options"]).get("flush_ms") is not None
                else {}
            ),
            **json.loads(raw),
        }

    def _input(self, args: Args) -> tuple[Any, ...]:
        from blockether.vis._entities.view import _validator_arity

        options = dict(args["options"])
        seconds = options.pop("timeout", None)
        if seconds is not None:
            if (
                type(seconds) not in (int, float)
                or not math.isfinite(seconds)
                or seconds < 0
            ):
                raise ValueError(
                    "timeout must be a finite nonnegative number of seconds"
                )
            options["timeout_ms"] = math.ceil(seconds * 1000)
        validators: dict[str, list[Any]] = {}
        request = _request_spec(args["title"], args["nodes"], options, validators)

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

    def _local(self, op_id: str, args: Args, binding: Binding) -> Any:
        op = op_id
        if self._dispatch.operation(op)["scope"] == "call":
            _binding.call(binding)
        if op == "Session.current":
            return {"id": _binding.session_id(binding)}
        if op == "Session.options":
            path = PurePosixPath(args["project"])
            if not path.is_absolute():
                raise ValueError("project must be an absolute path on the host machine")
            return {"root": str(path), "channel": "app"}
        if op == "Session.snapshot_manifest":
            return self._snapshot_manifest(args["data"])
        if op == "Group.council":
            return {"group_id": args["self"]["id"], "session_id": binding.session_id}
        if op == "Attachment.publish":
            attach, *_ = _attachments._attachment_verbs(lambda: self.door)
            return attach(**args)
        if op == "Attachment.show":
            *_, show = _attachments._attachment_verbs(lambda: self.door)
            return show(args["self"]["id"])
        if op == "activity.publish":
            return self.door.activity(args["activity"].to_wire())
        if op == "context.env":
            return os.environ.get(args["name"], args["default"])
        if op == "context.run_in_thread":
            from contextvars import copy_context

            ctx = copy_context()
            import vis_runtime  # pyright: ignore[reportMissingImports]

            return vis_runtime.par([lambda: ctx.run(args["fn"], *args["args"])])[0]
        if op == "tools.get":
            return args["name"]
        if op == "secrets.write_file":
            return secrets._write_private_file(**args)
        mod, name = op.split(".")
        if mod == "hooks":
            return getattr(hooks, "_" + name)(**args)
        if mod == "sounds":
            raise errors.PermissionDenied("An extension cannot change sound presets")
        if mod in {"context", "python"}:
            return getattr(self.door, self._member(mod, name))()
        return super()._local(op, args, binding)

    @staticmethod
    def _snapshot_manifest(data: bytes) -> dict[str, Any]:
        view = memoryview(data)
        if len(view) < 16 or bytes(view[:8]) != b"VISSNAP\0":
            raise ValueError("This file is not a Vis session snapshot")
        version = int.from_bytes(view[8:12], "big", signed=True)
        length = int.from_bytes(view[12:16], "big", signed=True)
        if version != 1:
            raise ValueError(f"Unsupported session snapshot format version {version}")
        if length < 0 or 16 + length > len(view):
            raise ValueError("The session snapshot manifest is damaged")
        try:
            manifest = json.loads(bytes(view[16 : 16 + length]))
        except ValueError:
            raise ValueError("The session snapshot manifest is damaged") from None
        if not isinstance(manifest, dict):
            raise ValueError("The session snapshot manifest is damaged")
        return manifest

    @staticmethod
    def _member(mod: str, name: str) -> str:
        if mod == "python":
            return "python_" + name
        return "tool_call_provider" if name == "provider" else name

    async def _alocal(self, op_id: str, args: Args, binding: Binding) -> Any:
        op = op_id
        mod, name = op.split(".")
        if op == "activity.publish":
            _binding.call(binding)
            return await self._door("activity", args["activity"].to_wire())
        if op == "Attachment.publish":
            _binding.call(binding)
            return await self._publish_attachment(args)
        if op == "Attachment.show":
            target = _attachments._attachment_target(
                "show_attachment", args["self"]["id"], None
            )
            shown = await self._door("show_attachment", *target)
            return dict(
                zip(("id", "filename", "media_type", "size"), shown, strict=True)
            )
        if op == "secrets.write_file":
            return await asyncio.to_thread(secrets._write_private_file, **args)
        if mod == "python" or (
            mod == "context" and name not in {"env", "run_in_thread"}
        ):
            if self._dispatch.operation(op)["scope"] == "call":
                _binding.call(binding)
            return await self._door(self._member(mod, name))
        if op == "context.run_in_thread":
            return await asyncio.to_thread(args["fn"], *args["args"])
        return self._local(op, args, binding)

    async def _publish_attachment(self, args: Args) -> Any:
        limit = await self._door("attachment_limit")
        data, name, path, _ = await asyncio.to_thread(
            _attachments._attachment_source,
            args["source"],
            args["filename"],
            _AttachmentLimit(limit),
        )
        options = {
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
        raw = await self._door(
            member, {key: value for key, value in options.items() if value is not None}
        )
        row = _attachments._attachment_row(_attachments._attachment_json(raw, "attach"))
        row.pop("display", None)
        row.pop("is_document", None)
        return row

    def stream(
        self, op: str, args: Args, binding: Binding
    ) -> Generator[Any, None, None]:
        self._admit(op)
        return super().stream(op, args, binding)

    async def astream(
        self, op: str, args: Args, binding: Binding
    ) -> AsyncGenerator[Any, None]:
        self._admit(op)
        async with aclosing(super().astream(op, args, binding)) as events:
            async for event in events:
                yield event

    def _stream(
        self,
        method: str,
        path: str,
        path_params: Mapping[str, Any],
        query: Mapping[str, Any],
        body: Any,
        timeout: float | None,
    ) -> Generator[Any, None, None]:
        if path.endswith("/jobs/:job-id/events"):
            target = path.removesuffix("/events")
            previous = None
            while True:
                job = self._request(method, target, path_params, {}, None, timeout)
                if job != previous:
                    yield job
                    previous = job
                if job["is_done"]:
                    return
                time.sleep(0.15)
        elif path == "/v1/sessions/:sid/events-since":
            while True:
                page = self._request(method, path, path_params, query, body, timeout)
                yield from page["events"]
                query = {**query, "cursor": page["cursor"]}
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
        path_params: Mapping[str, Any],
        query: Mapping[str, Any],
        body: Any,
        timeout: float | None,
    ) -> AsyncIterator[Any]:
        if path.endswith("/jobs/:job-id/events"):
            target = path.removesuffix("/events")
            previous = None
            while True:
                job = await self._arequest(
                    method, target, path_params, {}, None, timeout
                )
                if job != previous:
                    yield job
                    previous = job
                if job["is_done"]:
                    return
                await asyncio.sleep(0.15)
        elif path == "/v1/sessions/:sid/events-since":
            while True:
                page = await self._arequest(
                    method, path, path_params, query, body, timeout
                )
                for event in page["events"]:
                    yield event
                query = {**query, "cursor": page["cursor"]}
                await asyncio.sleep(0.15)
        else:
            key = self.door.stream_open(path, path_params, query)
            try:
                while (page := await self._door("stream_poll", key, 150)) is not None:
                    for event in page:
                        yield event
            finally:
                self.door.stream_close(key)
