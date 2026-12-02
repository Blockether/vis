def __vis_install_command_wait__():
    from math import isfinite

    scope = globals()
    drive = scope["__vis_drive__"]
    deferred = scope["__vis_Call__"]
    observe = scope["__vis_wait__"]
    host_task = scope["HostTask"]
    bash_task = scope["BashTask"]

    def check_timeout(timeout):
        if timeout is not None:
            timeout = float(timeout)
            if not isfinite(timeout) or timeout < 0:
                raise ValueError("timeout must be a finite, nonnegative number of seconds")
        return timeout

    def _wait(handles, timeout):
        if timeout == 0:
            done = {handle for handle in handles if handle.done()}
            return done, set(handles) - done
        return drive(observe(handles, timeout=timeout, return_when="FIRST_COMPLETED"))

    def wait(handles, timeout=None):
        """Wait for the first handle to finish. Return two sets of handles: `done` and `pending`.

        Give one bash, app readiness or subagent handle, or a list of handles.
        `timeout` is in seconds; None waits without a limit, and a bash handle
        needs a timeout. An empty `done` set means the limit passed. This call
        does not cancel or read results. Check `done` before you call
        `handle.result()`. For app input, call `wait(app.changed())` and then
        `app.events()`.
        """
        handles = tuple(handles) if isinstance(handles, (list, tuple, set, frozenset)) else (handles,)
        if not handles or not all(isinstance(handle, host_task) for handle in handles):
            raise TypeError("wait takes a host handle or a nonempty list of host handles")
        timeout = check_timeout(timeout)
        if timeout is None and any(isinstance(handle, bash_task) for handle in handles):
            raise TypeError("wait needs a timeout for a bash handle: wait(sh, timeout=seconds)")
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
