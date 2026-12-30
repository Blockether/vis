"""Bind SDK view callbacks to the package worker's live views."""

from __future__ import annotations

from collections.abc import Callable, Mapping
from typing import TYPE_CHECKING, cast

from blockether.vis._backend._live_view_routes import (
    _VIEW_DOORS,
    _VIEW_WATCH_DOORS,
    LiveViewRoutes,
)
from blockether.vis._binding import Binding
from blockether.vis._wire import JSONObject
from blockether.vis.ui import ViewEvent

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._backend import Args
    from blockether.vis._entities.view import _Answer, _EventRelay

    class _ViewEvent(_types.SdkViewEvent):
        """An event of the host, with the view that it belongs to."""

        view_id: str


_UNHANDLED_VIEW = object()
_MAX_LISTENERS = 128


class PackageViews(LiveViewRoutes):
    """Keep callback functions local to the worker that owns a view."""

    def __init__(self) -> None:
        self._view_actions: dict[str, Callable[..., object]] = {}
        self._view_relays: dict[str, tuple[_EventRelay, str | None, str]] = {}

    def bind_view_actions(self, callbacks: Mapping[str, Callable[..., object]]) -> None:
        self._view_actions = {
            key: fn
            for key, fn in callbacks.items()
            if key.startswith(("apps/", "app_actions/"))
        }

    def _invoke(
        self, service: _types.ExtensionHostHostService, payload: object = None
    ) -> object:
        raise NotImplementedError

    def _live(self, request: _types.AppEnvelope) -> _Answer:
        return cast("_Answer", self._invoke("live", request))

    def _reload_reference(self, key: str, fn: Callable[..., object]) -> str:
        target = f"apps/{key}"
        if self._view_actions.get(target) is not fn:
            raise TypeError("on_reload must bind the app's declared open callback")
        return target

    def _open_package_view(self, params: Args, binding: Binding) -> object:
        opening = self._view_listener(params, binding, self._reload_reference)
        if opening is None:
            return _UNHANDLED_VIEW
        request, relay = opening
        target = "view_event"
        if relay.wants_events:
            targets = [
                target.removeprefix("app_actions/")
                for target, fn in self._view_actions.items()
                if target.startswith("app_actions/") and fn is relay.callback
            ]
            if len(targets) == 1:
                request["on_event"] = targets[0]
                target = f"app_actions/{targets[0]}"
            else:
                request["is_worker_listener"] = True
            if len(self._view_relays) >= _MAX_LISTENERS:
                for view_id, (_, sid, _) in tuple(self._view_relays.items()):
                    if sid not in (None, binding.session_id):
                        continue
                    state = self._live({"op": "state", "view_id": view_id})
                    if not state.get("is_open"):
                        del self._view_relays[view_id]
                if len(self._view_relays) >= _MAX_LISTENERS:
                    raise ValueError(
                        "Close a view before opening another with an app action"
                    )
        reply = self._live(request)
        view_id = reply.get("view_id")
        assert view_id is not None  # The host names the view that it opens.
        if relay.wants_events:
            assert "view" in request  # This request opens a view.
            view = cast("Mapping[str, str | None]", request["view"])
            self._view_relays[view_id] = (
                relay,
                view.get("session_id"),
                target,
            )
        else:
            self._view_relays.pop(view_id, None)
        return self._view_reply(request, reply, params, relay)

    def view_operation(self, op: str, args: Args, binding: Binding) -> object:
        if (params := self._view_open_args(op, args)) is not None:
            return self._open_package_view(params, binding)
        if op not in _VIEW_DOORS and op not in _VIEW_WATCH_DOORS:
            return _UNHANDLED_VIEW
        if not self._owns_view(args, binding):
            return _UNHANDLED_VIEW
        payload = (
            self._view_watch_payload(op, args)
            if op in _VIEW_WATCH_DOORS
            else self._view_payload(op, args, binding)
        )
        view_id = payload.get("view_id")
        if payload.get("validators") and view_id not in self._view_relays:
            raise TypeError(
                "Open the view with on_event or a validator before adding validators"
            )
        reply = self._live(payload)
        if not reply.get("is_open", True):
            self._view_relays.pop(str(view_id), None)
        return reply

    def view_action(self, target: str, payload: JSONObject) -> object:
        event = cast("_ViewEvent", payload["event"])
        owner = self._view_relays.get(event["view_id"])
        if owner is None or owner[2] != target:
            raise LookupError("This view no longer listens for that action")
        relay = owner[0]
        if target == "view_event" or event.get("type") == "validate":
            return relay(event)
        callback = relay.callback
        if callback is None or self._view_actions.get(target) is not callback:
            raise LookupError("This view no longer listens for that declared action")
        return callback(ViewEvent._from_wire(event))
