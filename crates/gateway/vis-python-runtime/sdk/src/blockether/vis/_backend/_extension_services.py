"""Run extension SDK operations through the active runtime service call."""

from __future__ import annotations

import asyncio
import base64
import mimetypes
import sys
from collections.abc import (
    AsyncGenerator,
    Awaitable,
    Callable,
    Generator,
    Iterator,
    Mapping,
)
from contextlib import contextmanager
from pathlib import Path
from threading import get_ident
from typing import TYPE_CHECKING, cast

from blockether.vis import _attachments, _binding, _records, errors
from blockether.vis._backend._extension_waits import ainput, input_answer
from blockether.vis._backend._package_streams import abus_signals, bus_signals
from blockether.vis._backend._package_views import _UNHANDLED_VIEW, PackageViews
from blockether.vis._backend._transport import PathParams, QueryParams, Response
from blockether.vis._binding import Binding
from blockether.vis._wire import to_wire

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._backend import Args
    from blockether.vis._backend._extension_waits import (
        HostService,
        Invoke,
        Wait,
        _Validators,
    )
    from blockether.vis._binding import CallRecord
    from blockether.vis._wire import JSONObject

_STATE: dict[str, HostService] = {
    "state.get": "state-get",
    "state.set": "state-set",
    "state.delete": "state-delete",
    "state.pop": "state-pop",
    "state.keys": "state-keys",
    "state.items": "state-items",
    "state.clear": "state-clear",
    "state.update": "state-update",
}
_CONTEXT: dict[str, HostService] = {
    "context.session_root": "session-root",
    "context.vc_files": "vc-files",
    "context.project_root": "project-root",
    "context.call_env": "hook-env",
    "context.provider": "context-provider",
    "context.is_detached": "context-detached",
}


class ServiceBackend(PackageViews):
    """Send host calls on the thread that runs the active extension call.

    `_invoke` blocks that thread. `_await` lets the other tasks of the handler run.
    """

    _call_owned_task_observer = True

    def __init__(self) -> None:
        super().__init__()
        self._active: tuple[Invoke, Wait, CallRecord, int] | None = None

    @contextmanager
    def activate(
        self,
        owner: str,
        request: _types.RuntimeProtocolCallRequest,
        exchange: Callable[..., object],
        wait: Callable[..., Awaitable[object]],
    ) -> Iterator[None]:
        """Run a call. `exchange` blocks its thread. `wait` lets the other tasks of an
        async handler run."""
        context = cast(
            "CallRecord",
            {
                **cast("JSONObject", request.get("context", {})),
                "id": request.get("call"),
            },
        )
        parent = self._active
        self._active = (
            lambda service, payload: exchange(context["id"], service, payload),
            lambda service, payload: wait(context["id"], service, payload),
            context,
            get_ident(),
        )
        session = context.get("session")
        try:
            with _binding.bind(
                Binding(
                    self,
                    "host",
                    owner,
                    session.get("id") if isinstance(session, Mapping) else None,
                    call=context,
                )
            ):
                yield
        finally:
            self._active = parent

    def _exchanges(self) -> tuple[Invoke, Wait]:
        # A nested call can own the connection only while its parent is paused.
        active, binding = self._active, _binding.current.get()
        if (
            active is None
            or get_ident() != active[3]
            or binding is None
            or binding.call is not active[2]
        ):
            raise errors.NoCall(
                "A host service needs an active extension call on its owning thread."
            )
        return active[:2]

    def _invoke(self, service: HostService, payload: object = None) -> object:
        return self._exchanges()[0](service, to_wire(payload))

    async def _await(self, service: HostService, payload: object) -> object:
        return await self._exchanges()[1](service, to_wire(payload))

    def log(self, level: str, message: str, owner: str | None) -> None:
        self._invoke("log", [level, message])

    def contract_problems(
        self, name: str, definition: str | None, value: object
    ) -> list[str]:
        found = self._invoke("contract-problems", [name, definition or "#", value])
        return cast("list[str]", found)

    def request(
        self,
        method: str,
        route: str,
        *,
        path: PathParams,
        query: QueryParams | None,
        body: object = None,
        content: bytes | None = None,
        timeout: float | None = None,
    ) -> Response:
        frame = self._frame(
            method, route, path, query, body if content is None else content
        )
        return self._response(self._invoke("gateway-request", frame))

    async def arequest(
        self,
        method: str,
        route: str,
        *,
        path: PathParams,
        query: QueryParams | None,
        body: object = None,
        content: bytes | None = None,
        timeout: float | None = None,
    ) -> Response:
        frame = self._frame(
            method, route, path, query, body if content is None else content
        )
        return self._response(await self._await("gateway-request", frame))

    def _publish(self, args: Args) -> _types.ExtensionHostAttachmentDescriptor:
        source = args["source"]
        data, name, path = _attachments._attachment_value(source, args["filename"])
        payload = {
            "filename": name,
            "media_type": args["media_type"],
            "media_type_hint": mimetypes.guess_type(name)[0] if name else None,
            "kind": args["kind"],
            "audience": _attachments._attachment_audience(args["audience"] or "both"),
            "label": _attachments._attachment_caption(args["label"]),
        }
        if data is not None:
            if not data:
                raise ValueError("attach: empty payload.")
            payload["base64"] = base64.b64encode(data).decode("ascii")
        else:
            payload["path"] = path
        given = {key: value for key, value in payload.items() if value is not None}
        row = cast("JSONObject", self._invoke("attach", given))
        kept = {k: v for k, v in row.items() if k not in {"display", "is_document"}}
        return cast("_types.ExtensionHostAttachmentDescriptor", kept)

    def _dispatch_service(self, op: str, args: Args, binding: Binding) -> object:
        if op == "python.environment":
            return "project"  # Package dependencies are isolated from host packages.
        if op == "python.dependency_sync":
            return (
                "never"  # The host can prepare dependencies before the worker starts.
            )
        if op == "python.runtime":
            return {
                "python_executable": sys.executable,
                "shared_packages": str(Path(__file__).resolve().parents[3]),
            }
        if op == "tools.call":
            return self._invoke(
                "tool-call",
                [
                    args["name"],
                    _records.tool_data(args["args"]),
                    _records.tool_data(args["kwargs"]),
                ],
            )
        if op == "Setting.get":
            setting = args["self"]
            if setting["extension"] != binding.owner:
                raise errors.PermissionDenied(
                    "A setting must belong to this extension."
                )
            if (read := setting.get("read")) is not None:
                value = read(cast(str, self._invoke("setting-root")))
                default = setting["default"] if value is None else value
                return self._invoke(
                    "setting", {"id": setting["name"], "default": default}
                )
            return self._invoke("setting", setting["name"])
        if op in _STATE:
            payload = {
                key: value for key, value in args.items() if key != "default"
            } or None
            value = self._invoke(_STATE[op], payload)
            return args.get("default") if value is None else value
        if op in _CONTEXT:
            return self._invoke(_CONTEXT[op])
        if op == "context.env":
            value = self._invoke("env", args["name"])
            return args["default"] if value is None else value
        if op == "activity.publish":
            return self._invoke("activity-publish", args["activity"].to_wire())
        if op == "Attachment.publish":
            return {"session_id": binding.session_id, **self._publish(args)}
        if op == "Attachment.show":
            if args["self"].get("session_id") != binding.session_id:
                raise errors.PermissionDenied(
                    "Show an attachment of the calling session."
                )
            value = self._invoke("attachment-show", [args["self"]["id"], None])
            return {
                "session_id": binding.session_id,
                **dict(
                    zip(
                        ("id", "filename", "media_type", "size"),
                        cast("list[str | int]", value),
                        strict=True,
                    )
                ),
            }
        if binding.call and binding.call.get("has_attachment_store"):
            if (
                op == "Attachment.read"
                and args["self"].get("session_id") == binding.session_id
            ):
                text = self._invoke("attachment-read", [args["self"]["id"], None])
                return base64.b64decode(cast(str, text), validate=True)
            if args.get("session") == binding.session_id:
                if op == "Attachment.get":
                    target = _attachments._attachment_target(
                        "get_attachment", args["target"], args["version"]
                    )
                    row = self._invoke("attachment-get", list(target))
                    return {
                        "session_id": binding.session_id,
                        **cast("JSONObject", row),
                    }
                if op == "Attachment.list" and args["turns"] is None:
                    rows = self._invoke("attachment-list", args["name"])
                    return [
                        {"session_id": binding.session_id, **row}
                        for row in cast("list[JSONObject]", rows)
                    ]
        result = self.view_operation(op, args, binding)
        return _UNHANDLED if result is _UNHANDLED_VIEW else result

    def call(self, op: str, args: Args, binding: Binding) -> object:
        self._admit(op)
        if op in {"Council.run", "Council.changed"}:
            # The observer must use the active call on this thread. Refuse before
            # submitting work if there is not a loop that can run the observer.
            try:
                asyncio.get_running_loop()
            except RuntimeError:
                raise errors.NotSupported(
                    f"Use await aio.{op} from an async extension callback."
                ) from None
        if op == "hitl.ask":
            return input_answer(self._invoke, *self._input_request(args, binding))
        result = self._dispatch_service(op, args, binding)
        return super().call(op, args, binding) if result is _UNHANDLED else result

    async def acall(self, op: str, args: Args, binding: Binding) -> object:
        self._admit(op)
        if op == "hitl.ask":
            asked = self._input_request(args, binding)
            return await ainput(self._invoke, self._await, *asked)
        if op == "View._watch_result" and self._owns_view(args, binding):
            return await self._await("live", self._view_watch_payload(op, args))
        result = self._dispatch_service(op, args, binding)
        return (
            await super().acall(op, args, binding) if result is _UNHANDLED else result
        )

    def _input_request(
        self, args: Args, binding: Binding
    ) -> tuple[_types.SdkInputRequest, _Validators]:
        from blockether.vis._entities.view import _strip_validators

        nodes, validators = _strip_validators(args["nodes"])
        plain = args.copy()
        plain["nodes"] = nodes
        route = self._dispatch.require("hitl.ask", plain, binding)
        if route.path_params["sid"] != binding.session_id:
            raise errors.PermissionDenied("Ask for input in the calling session.")
        return cast("_types.SdkInputRequest", route.body), validators

    def stream(
        self, op: str, args: Args, binding: Binding
    ) -> Generator[object, None, None]:
        return bus_signals(self._bus_calls(op, binding)[0], args)

    def _bus_calls(self, op: str, binding: Binding) -> tuple[Invoke, Wait]:
        self._admit(op)
        if op != "events.subscribe":
            raise errors.NotSupported(
                f"{op} is not available in package extension calls. "
                "Use events.subscribe for signals on the extension bus."
            )

        def check() -> None:
            if _binding.current.get() is not binding:
                raise errors.NoCall("Read the subscription in the call that opened it.")

        def invoke(service: HostService, payload: object) -> object:
            check()
            return self._invoke(service, payload)

        async def wait(service: HostService, payload: object) -> object:
            check()
            return await self._await(service, payload)

        return invoke, wait

    def astream(
        self, op: str, args: Args, binding: Binding
    ) -> AsyncGenerator[object, None]:
        return abus_signals(*self._bus_calls(op, binding), args)


_UNHANDLED = object()
