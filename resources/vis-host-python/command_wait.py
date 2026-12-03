def __vis_install_command_wait__():
    from math import isfinite

    scope = globals()
    deferred = scope["__vis_Call__"]
    host_task = scope["HostTask"]
    bash_task = scope["BashTask"]

    def _wait(handles, timeout):
        refs = [
            {"__vis_shell_task__": {"id": handle._id, "token": handle._generation}}
            if isinstance(handle, bash_task)
            else handle._wire_reference()
            if isinstance(handle, host_task)
            else None
            for handle in handles
        ]
        ask = scope["__vis_wait_first__"]
        reply = ask(refs, timeout)
        if "error" in reply:
            error = reply["error"]
            cls = {"TypeError": TypeError, "ValueError": ValueError}.get(
                error["kind"], RuntimeError
            )
            raise cls(error["message"])
        for index, info in zip(reply["done"], reply["finished"], strict=True):
            handle = handles[index]
            if info and info.get("snapshot") is not None:
                handle._set_snapshot(info["snapshot"])
            if info and "view" in info:
                scope["__vis_view_ready__"](handle._id, info["view"])
            handle._notify()
        return (
            {handles[index] for index in reply["done"]},
            {handles[index] for index in reply["pending"]},
        )

    def wait(handles, timeout=None):
        """Wait for the first handle to finish. Return two sets of handles: `done` and `pending`.

        Give one bash, app readiness or subagent handle, or a list of handles.
        `timeout` is in seconds; None waits without a limit, and a bash handle
        needs a timeout. An empty `done` set means the limit passed. This call
        does not cancel or read results. Check `done` before you call
        `handle.result()`. For app input, call `wait(app.changed())` and then
        `app.events()`.
        """
        handles = (
            tuple(handles)
            if isinstance(handles, (list, tuple, set, frozenset))
            else (handles,)
        )
        if isinstance(timeout, float) and not isfinite(timeout):
            timeout = str(timeout)  # JSON cannot carry non-finite numbers.
        return deferred(_wait, (handles, timeout), {}, "wait")

    def bind(fn, signature):
        name = fn.__name__
        scope[name] = fn
        scope.setdefault("__vis_docs__", {})[name] = fn.__doc__
        scope.setdefault("__vis_sigs__", {})[name] = signature

    bind(wait, "(handles, timeout=None)")
    scope.pop("run", None)


__vis_install_command_wait__()
del __vis_install_command_wait__
