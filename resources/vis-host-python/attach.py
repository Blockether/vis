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
    import types as _types

    # ONE implementation of the five verbs: `_attachment_verbs` of the SDK module,
    # which `Attachment.publish` of an extension also uses. This shim gives it the host
    # doors of this session and prints the host preview of an artifact.
    from blockether.vis import _binding
    from blockether.vis._attachments import (
        _app_media_type,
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
                message = reply.get("message")
                if message is None:
                    message = f"{verb}: version must be an integer, got {version!r}"
                raise cls(message)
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
    __vis_app_next_validation = __vis_bridge("__vis_live_app_validation__", "attach")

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
        row = json.loads(__vis_app_start_watch(json.dumps(envelope)))
        task = __vis_task_handle__(row)
        # A recovered Task has the same id. Another watch of the same view id does not.
        watches[task._id] = view
        if patch := row.get("patch_result"):
            view._settle_buffer(patch)
        if validation := row.get("validation_task"):
            import asyncio

            pending = __vis_task_handle__(validation)

            async def judge():
                nonlocal pending
                try:
                    while True:
                        questions = await pending
                        if questions is None:
                            return
                        for question in questions:
                            view._judge(question)
                        pending = __vis_task_handle__(json.loads(__vis_app_next_validation(view.id)))
                except asyncio.CancelledError:
                    pending.cancel()
                    raise

            runner = asyncio.create_task(judge())
            task.add_done_callback(lambda _: runner.cancel())
        return task

    class _SandboxApps(HostBackend):
        def call(self, op, args, binding):
            return json.loads(_app_door(self._view_request(op, args, binding)))

    import json

    backend = _SandboxApps(None)
    binding = _binding.Binding(backend, "sync", session_id="sandbox")

    class _SandboxView(View):
        def changed(self):
            with self._lock:
                envelope = {
                    "op": "watch",
                    "view_id": self.id,
                    "after": self._cursor,
                    "after_seq": self._watch_seq,
                    "judge": bool(self._validators),
                }
                if self._is_open and (body := self._take_buffer()) is not None:
                    validators = body.pop("validators", None)
                    patch = {"patch": body}
                    if validators is not None:
                        patch["validators"] = validators
                    envelope["patch_request"] = to_wire(patch)
                return _app_changed(self, envelope)

    def __vis_open_app(source, request):
        if source.get("media_type") == _app_media_type():
            view_id = str(source.get("view_id") or "").strip()
            envelope = {"op": "state", "view_id": view_id}
            validators = {}
            flush_ms = None
        else:
            view = dict(source)
            flush_ms = view.pop("flush_ms", None)
            validators = {}
            if isinstance(view.get("nodes"), (list, tuple)):
                view["nodes"], validators = _strip_validators(view["nodes"])
            envelope = {
                "op": "open",
                "view": to_wire(view),
                "validators": list(validators),
            }
        raw = json.loads(__vis_door.attach({**request, "app": envelope}))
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
