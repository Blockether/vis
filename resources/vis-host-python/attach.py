# vis sandbox attachment shim: attach.
#
# A tool that PRODUCES an artifact (image/csv/json/pdf/wav/...) persists it as a
# durable iteration attachment (a session_iteration_attachment DB row) so it
# survives a restart and, for image media-types, replays to a vision model. The
# gateway checks access and reads files. The guest only converts Python objects.
#
# The five verbs are the verbs of the SDK (`_attachment_verbs` in
# `blockether.vis._attachments`), bound to the bridges of this sandbox. This file
# prints the preview that the host returns.


def __vis_install_attach__():
    import importlib as _importlib
    import types as _types

    # ONE implementation of the five verbs: `_attachment_verbs` of the SDK module,
    # which `Attachment.publish` of an extension also uses. This shim gives it the host
    # doors of this session and prints the host preview of an artifact.
    from blockether.vis import _binding
    from blockether.vis._attachments import (
        _app_media_type,
        _attachment_audience,
        _attachment_json,
        _attachment_verbs,
    )
    from blockether.vis._backend.host import HostBackend
    from blockether.vis._entities.view import View, _strip_validators
    from blockether.vis._wire import to_wire

    def __vis_bridge(bridge, verb):
        # One host door of this session. The engine binds the bridge into these
        # globals, so the lookup happens at each call.
        def door(*args):
            bound = globals().get(bridge)
            if bound is None:
                raise RuntimeError(verb + ": bridge not bound in this sandbox")
            return bound(*args)

        return door

    def __vis_print_reply(bridge):
        send = __vis_bridge(bridge, "attach")

        def door(opts):
            reply = _attachment_json(send(opts), "attach")
            if "error" in reply:
                error = reply["error"]
                if error.get("argument") == "audience":
                    # Describe the original Python value, not its JSON spelling.
                    _attachment_audience(opts.get("audience"))
                cls = {
                    "ValueError": ValueError,
                    "TypeError": TypeError,
                    "OSError": OSError,
                    "PermissionError": PermissionError,
                    "FileNotFoundError": FileNotFoundError,
                    "IsADirectoryError": IsADirectoryError,
                    "NotADirectoryError": NotADirectoryError,
                }.get(error["kind"], RuntimeError)
                raise cls(error["message"])
            if reply["__vis_print__"] is not None:
                print(reply["__vis_print__"])
            return json.dumps(reply["value"])

        return door

    def __vis_read_reply(bridge, verb):
        send = __vis_bridge(bridge, verb)

        def door(target, version):
            reply = send(target, version, True)
            if isinstance(reply, dict) and "version_error" in reply:
                cls = TypeError if reply["version_error"] == "TypeError" else ValueError
                raise cls(f"{verb}: version must be an integer, got {version!r}")
            return reply

        return door

    __vis_door = _types.SimpleNamespace(
        attach=__vis_print_reply("__vis_attach_page__"),
        list_attachments=__vis_bridge("__vis_list_attachments__", "list_attachments"),
        get_attachment=__vis_read_reply("__vis_get_attachment__", "get_attachment"),
        read_attachment=__vis_read_reply("__vis_read_attachment__", "read_attachment"),
        show_attachment=__vis_read_reply("__vis_reinspect_attachment__", "show_attachment"),
    )

    _app_door = __vis_bridge("__vis_live_app__", "attach")
    __vis_app_start_watch = __vis_bridge("__vis_live_app_changed__", "attach")

    from weakref import WeakValueDictionary

    watches = WeakValueDictionary()

    def __vis_view_ready(task_id, reply):
        view = watches.pop(task_id, None)
        if reply is None:
            return None
        ready = reply["readiness"]
        if ready == "closed" and view is not None:
            view._watch_ready(reply)
        return ready

    globals()["__vis_view_ready__"] = __vis_view_ready

    def _app_changed(view, envelope):
        import json

        row = json.loads(__vis_app_start_watch(json.dumps(envelope)))
        patch = row.pop("patch_result", None)
        task = __vis_task_handle__(row)
        # A recovered Task has the same id. Another watch of the same view id does not.
        watches[task._id] = view
        if view._validators:
            loop = _importlib.import_module("asyncio").get_running_loop()

            async def judge():
                while not task.done():
                    view._judge_pending()
                    await _importlib.import_module("asyncio").sleep(0.02)

            poller = loop.create_task(judge())
            task.add_done_callback(lambda _: poller.cancel())
        return task, patch

    class _SandboxApps(HostBackend):
        def call(self, op, args, binding):
            return json.loads(_app_door(self._view_request(op, args, binding)))

    import json

    backend = _SandboxApps(None)
    binding = _binding.Binding(backend, "sync", session_id="sandbox")

    class _SandboxView(View):
        def changed(self):
            import time

            with self._lock:
                envelope = {
                    "op": "watch",
                    "view_id": self.id,
                    "after": self._cursor,
                    "after_seq": self._watch_seq,
                }
                if self._buffer and self._is_open:
                    body = {"ops": self._buffer}
                    patch = {"patch": body}
                    if self._validators_dirty:
                        patch["validators"] = list(self._validators)
                    envelope["patch_request"] = to_wire(patch)
                    self._buffer = []
                    self._validators_dirty = False
                task, patch = _app_changed(self, envelope)
                if patch is not None:
                    self._settle(patch)
                    self._last_flush = time.monotonic()
                return task

        def _judge_pending(self):
            answer = json.loads(
                _app_door(
                    json.dumps(
                        {
                            "op": "events",
                            "view_id": self.id,
                            "after": self._cursor,
                            "timeout_ms": 0,
                            "validation_only": True,
                        }
                    )
                )
            )
            for event in answer.get("events", ()):
                if event.get("type") == "validate":
                    self._judge(event)

    def __vis_open_app(source):
        if source.get("media_type") == _app_media_type():
            view_id = str(source.get("view_id") or "").strip()
            if not view_id:
                raise ValueError("this app attachment row has no view_id")
            envelope = {"op": "state", "view_id": view_id}
            validators = {}
            flush_ms = None
        else:
            view = dict(source)
            flush_ms = view.pop("flush_ms", None)
            view["nodes"], validators = _strip_validators(view["nodes"])
            envelope = {
                "op": "open",
                "view": to_wire(view),
                "validators": list(validators),
            }
        raw = json.loads(_app_door(json.dumps(envelope)))
        handle = _SandboxView._from_wire(
            {
                "view_id": envelope.get("view_id"),
                "session_id": binding.session_id,
                "placement": "attachment",
                "_flush_ms": flush_ms,
                **raw,
            },
            binding,
        )
        handle._validators = validators
        return handle

    (
        attach,
        list_attachments,
        get_attachment,
        read_attachment,
        show_attachment,
    ) = _attachment_verbs(
        lambda: __vis_door,
        open_app=__vis_open_app,
        gateway=True,
    )

    globals().update(
        attach=attach,
        list_attachments=list_attachments,
        get_attachment=get_attachment,
        read_attachment=read_attachment,
        show_attachment=show_attachment,
    )


__vis_install_attach__()
del __vis_install_attach__
