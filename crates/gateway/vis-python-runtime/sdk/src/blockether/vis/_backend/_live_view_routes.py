"""Translate SDK view operations to the shared live view exchange."""

from __future__ import annotations

from collections.abc import Callable, Mapping
from typing import TYPE_CHECKING, Literal, cast

from blockether.vis import errors
from blockether.vis._backend._host_routes import HostRoutes
from blockether.vis._binding import Binding
from blockether.vis._wire import OpenObject, to_wire

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._backend import Args
    from blockether.vis._entities.view import _Answer, _Data, _EventRelay

_Reload = Callable[..., object]

_VIEW_WATCH_DOORS: dict[str, Literal["watch", "watch_result", "unwatch"]] = {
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


class LiveViewRoutes(HostRoutes):
    """Share the live view payloads across host transports."""

    @staticmethod
    def _owns_view(args: Args, binding: Binding) -> bool:
        return (
            args["self"].get("placement") == "global"
            or args["self"].get("session_id") == binding.session_id
        )

    @staticmethod
    def _view_watch_payload(op: str, args: Args) -> _types.AppEnvelope:
        envelope: _types.AppEnvelope = {
            "op": _VIEW_WATCH_DOORS[op],
            "view_id": args["self"]["id"],
        }
        if op == "View._watch":
            envelope["after"] = int(args["after"] or 0)
            envelope["after_seq"] = args["after_seq"]
        else:
            envelope["watch_id"] = args["watch_id"]
        if op == "View._watch_result":
            envelope["timeout_ms"] = args["wait_ms"]
        return envelope

    def _view_payload(
        self, op: str, args: Args, binding: Binding
    ) -> _types.AppEnvelope:
        route = (
            self._view_verdict_route(args)
            if op == "View._validated"
            else self._dispatch.require(op, args, binding)
        )
        verb = _VIEW_DOORS[op]
        fields: OpenObject = dict(route.fields or {})
        if verb == "patch" and "ops" in fields:
            validators = fields.pop("validators", None)
            fields = {"patch": fields}
            if validators is not None:
                fields["validators"] = validators
        elif verb == "close":
            fields = {"ending": fields}
        elif verb == "events":
            fields = {
                "after": route.query.get("after", 0),
                "timeout_ms": route.query.get("wait_ms", 0),
                "public_only": True,
            }
        view_id = route.path_params["view-id"]
        envelope = to_wire({"op": verb, "view_id": view_id, **fields})
        return cast("_types.AppEnvelope", envelope)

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
        given = {
            "title": title,
            "nodes": nodes,
            "key": key,
            "on_event": args["on_event"],
            "placement": placement,
            "session": args.get("session"),
            "options": options,
            "on_reload": args.get("on_reload"),
        }
        return cast("Args", given)

    def _view_listener(
        self, args: Args, binding: Binding, reload_ref: Callable[[str, _Reload], str]
    ) -> tuple[_types.AppEnvelope, _EventRelay] | None:
        route, relay = self._view_relay(
            self._dispatch.require("View.open", args, binding), args
        )
        placement = args["placement"]
        sid = route.path_params.get("sid")
        on_reload = args.get("on_reload")
        hooks: _types.AppEnvelopeHooks | None = None
        if on_reload is not None:
            if not str(args.get("key") or "").strip():
                raise ValueError("on_reload needs an app with a key")
            hooks = {"reload": reload_ref(str(args["key"]), on_reload)}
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
        view = {**route.fields, "placement": wire_placement}
        if placement == "global":
            view["scope"] = "global"
        if sid is not None:
            view["session_id"] = sid
        if wire_placement != "inline" and "key" not in view:
            from uuid import uuid4

            view["key"] = str(uuid4())
        validators = view.pop("validators")
        envelope: _types.AppEnvelope = {
            "op": "open",
            "view": to_wire(view),
            "validators": validators,
        }
        if hooks:
            envelope["hooks"] = hooks
        return envelope, relay

    @staticmethod
    def _view_reply(
        request: _types.AppEnvelope,
        reply: _Answer,
        args: Args,
        relay: _EventRelay,
    ) -> _Data:
        assert "view" in request  # Only a request that opens a view gets here.
        view = request["view"]
        placement = "session" if view["placement"] == "panel" else view["placement"]
        if view.get("scope") == "global":
            placement = "global"
        flush_ms = args["options"].get("flush_ms")
        row = {
            "session_id": view.get("session_id"),
            "placement": placement,
            "_is_pushed": placement != "inline",
            "_event_relay": relay,
            **({} if flush_ms is None else {"_flush_ms": flush_ms}),
            **reply,
        }
        return cast("_Data", row)
