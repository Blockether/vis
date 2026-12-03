# vis sandbox attachment shim: attach.
#
# A tool that PRODUCES an artifact (image/csv/json/pdf/wav/...) persists it as a
# durable iteration attachment (a session_iteration_attachment DB row) so it
# survives a restart and, for image media-types, replays to a vision model. The
# bytes are read through the sandbox's own CONFINED open, so a path outside the
# filesystem roots raises the normal sandbox error.
#
# The five verbs are the verbs of the SDK (`_attachment_verbs` in
# `blockether.vis._attachments`), bound to the bridges of this sandbox. This file
# prints the preview that the host returns.


def __vis_install_attach__():
    import importlib as _importlib
    import types as _types

    # ONE implementation of the five verbs: `_attachment_verbs` of the SDK module,
    # which `Attachment.publish` of an extension also uses. This shim gives it the host
    # doors of this session, prints the host preview of an artifact, and
    # holds the `doc()` pages.
    from blockether.vis import _binding, errors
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
            if reply["__vis_print__"] is not None:
                print(reply["__vis_print__"])
            return json.dumps(reply["value"])

        return door

    __vis_door = _types.SimpleNamespace(
        attach=__vis_print_reply("__vis_attach_page__"),
        attach_reference=__vis_print_reply("__vis_attach_reference_page__"),
        attachment_limit=__vis_bridge("__vis_attachment_limit__", "attach"),
        list_attachments=__vis_bridge("__vis_list_attachments__", "list_attachments"),
        get_attachment=__vis_bridge("__vis_get_attachment__", "get_attachment"),
        read_attachment=__vis_bridge("__vis_read_attachment__", "read_attachment"),
        show_attachment=__vis_bridge("__vis_reinspect_attachment__", "show_attachment"),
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

        task = __vis_task_handle__(
            json.loads(__vis_app_start_watch(json.dumps(envelope)))
        )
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
        return task

    class _SandboxApps(HostBackend):
        def call(self, op, args, binding):
            return json.loads(_app_door(self._view_request(op, args, binding)))

    import json

    backend = _SandboxApps(None)
    binding = _binding.Binding(backend, "sync", session_id="sandbox")

    class _SandboxView(View):
        def changed(self):
            try:
                self.flush()
            except errors.ViewClosed:
                pass
            return _app_changed(self, {
                "op": "watch", "view_id": self.id,
                "after": self._cursor, "after_seq": self._watch_seq,
            })

        def _judge_pending(self):
            answer = json.loads(_app_door(json.dumps({
                "op": "events", "view_id": self.id, "after": self._cursor,
                "timeout_ms": 0, "validation_only": True,
            })))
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
            envelope = {"op": "open", "view": to_wire(view), "validators": list(validators)}
        raw = json.loads(_app_door(json.dumps(envelope)))
        handle = _SandboxView._from_wire({
            "view_id": envelope.get("view_id"), "session_id": binding.session_id,
            "placement": "attachment", "_flush_ms": flush_ms, **raw,
        }, binding)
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
    )

    # ONE page per callable, in the shape every documented Vis verb wears: the
    # CALL LINE and the KEYS are STRUCTURE - `doc(name)` prints them above the
    # document, independently of the `apropos` name filter - and the page itself
    # is prose plus the raw-result contract. The call line is DERIVED from the
    # live `def` rather than retyped, because a signature spelled twice drifts
    # one edit later; the keys line is where requiredness is stated, because a
    # Python default can be a spelling detail (`source=None` exists only so that
    # `path=` can reach it as a keyword).
    def __vis_call_line(fn):
        import inspect as _inspect

        shown = [
            p
            for p in _inspect.signature(fn).parameters.values()
            if p.kind is not p.VAR_KEYWORD
        ]
        return fn.__name__ + "(" + ", ".join(str(p) for p in shown) + ")"

    __vis_target_keys = (
        "Keys: target (REQUIRED — filename, id or descriptor)"
        " · version (one cut, negative counts back)"
    )

    __vis_pages = (
        (
            attach,
            "Keys: source (REQUIRED — path, bytes, PIL image, figure, ui.app, app row)"
            " · filename (same name stores the next version)"
            " · kind · media_type (overrides what the bytes sniff as)"
            " · label (one-line caption)"
            " · audience ('both', 'user' or 'model')"
            " · on_event (the listener of an app, only in an extension)"
            " · on_reload (opens a keyed app again after a reload, only in an extension)",
            "Store a produced artifact as a durable attachment that survives restarts. "
            "source is a confined PATH, in-memory BYTES (name them with filename), or "
            "an in-memory image or figure object. SAME DOCUMENT, SAME NAME: "
            "re-attaching a filename stores the next VERSION of that artifact. Never "
            "put report_v2.png beside report.png, because a new name is a different "
            "document. Attach one or two artifacts per turn, and compose many images "
            "into ONE sheet."
            "\n\naudience routes it: 'both' (default), 'user' (human only) "
            "or 'model' (context only). A CSV/TSV becomes a transcript table whose "
            "rows stay out of the model's context. A *.pdf/*.html is a human-only "
            "document and refuses audience='model'. A script in an HTML page can still "
            "call vis.setAgentNote(text) to tell the model what the page shows. Only the "
            "Companion app runs it, so check window.vis first."
            "\n\nkind, media_type and filename override inference, and label is a "
            "one-line caption. A near-miss spelling FOLDS onto the keyword it meant, "
            "so the call does not fail. The folds are name/file_name/fname -> "
            "filename, path/file/src -> source, title/caption/description/alt -> "
            "label, mime/mime_type/content_type -> media_type and type -> kind. Naming "
            "one idea twice, the main name and an alias in the same call, is refused."
            "\n\nA FILE larger than 32 MiB is not copied: Vis keeps a REFERENCE to its "
            "path, stores no byte of it, and people stream it from disk. A reference "
            "is for people only, so it refuses audience='model', and read_attachment "
            "and show_attachment refuse it with its path; open the path itself. "
            "In-memory bytes larger than 32 MiB are refused: write them to a file first."
            "\n\nRaw result: the DESCRIPTOR dict of that artifact, with id, filename, "
            "version, media_type, kind, size and audience. A reference also has "
            "storage='reference' and path. Every read "
            "verb here takes it as its target, also in this same block. To link the "
            "artifact in a reply, write [label](attachment://<id>) with that id. People "
            "click the link to open it. A sandbox: or /mnt/data link opens nothing."
            "\n\nAPPS: attach(ui.app(title, *nodes)) opens an app, after "
            "`from blockether.vis import ui`. An app is a live view that "
            "stays in this session. It uses the same ui components, plus ui.diff and "
            "ui.thread. ui.scene(node_id, width, height, objects=[ui.scene.object(...)]) "
            "draws a 3D world from shapes, places and colors. "
            "ui.canvas(node_id, [ui.canvas.card(card_id, title, after=[...])]) draws "
            "a board with arrows that people can pan and zoom. People save drafts and "
            "send comments in the TUI and the Companion app.\n\nattach returns a View handle. Its submissions() "
            "reads the Send receipts, and reply(node_id, body, thread_id=, anchor=, item_id=, "
            "submission_id=) answers them. set_status(submission_id, status) moves a "
            "receipt, and archive() or close() ends the app. A Send reaches this "
            "session as a new turn that names the app and its receipt. attach(row) "
            "with the app row from list_attachments() gives the handle again."
            "\n\nNOTES: set_agent_note(text) tells the model the current state of the "
            "app, and a blank text removes it. The newest note of each open app and HTML "
            "page reaches session['apps'] with every user message.",
        ),
        (
            list_attachments,
            "Keys: name (one artifact's versions, oldest first)",
            "List the artifacts of this session, including the ones that this block "
            "attached. Given a filename, list the versions of that ONE artifact, "
            "oldest first."
            "\n\nRaw result: a list of descriptor dicts (id, filename, version, "
            "media_type, kind, size, audience, turn_id, is_pending, ...). It is [] "
            "when nothing was ever attached under that name.",
        ),
        (
            get_attachment,
            __vis_target_keys,
            "Get the descriptor of ONE artifact, never its bytes. target is the "
            "FILENAME you attached under, an id, or a descriptor that attach() "
            "returned. A filename means the latest cut, unless you name a version "
            "(negative counts back). A descriptor is one exact cut. Every read verb "
            "here uses the same addressing."
            "\n\nRaw result: one descriptor dict, without bytes. If nothing in this "
            "session has that target, you get a catchable host error.",
        ),
        (
            read_attachment,
            __vis_target_keys,
            "Get the raw BYTES of the artifact for Python. This is the only way to get "
            "them. The target works exactly as in get_attachment."
            "\n\nRaw result: bytes and nothing else, so printing this call never shows "
            "a metadata map that nobody asked for.",
        ),
        (
            show_attachment,
            __vis_target_keys,
            "Show a stored IMAGE to the model for exactly the NEXT request. After "
            "that, it is stored-only again, and nothing is stored twice. A local path "
            "is a source, not an attachment address, so use "
            "show_attachment(attach(path)). Images replay only while they fit the "
            "image budget of the request. This verb brings back an image that dropped "
            "out. The target works as in get_attachment."
            "\n\nAn image that this block attached for the model is already on the "
            "wire, so showing it does nothing."
            "\n\nRaw result: {id, filename, media_type, size} for the image now queued "
            "for the next request.",
        ),
    )

    g = globals()
    docs = g.setdefault("__vis_docs__", {})
    calls = g.setdefault("__vis_calls__", {})
    keys = g.setdefault("__vis_keys__", {})

    for fn, keyline, page in __vis_pages:
        name = fn.__name__
        g[name] = fn
        docs[name] = page
        calls[name] = __vis_call_line(fn)
        keys[name] = keyline
        # ONE text for one handle: `help(attach)` and `doc("attach")` read the
        # same string, so neither can go stale against the other.
        fn.__doc__ = page


__vis_install_attach__()
del __vis_install_attach__
