def __vis_install_command_wait__():
    from asyncio import timeout as deadline
    from math import isfinite
    from os import fsdecode
    from uuid import uuid4

    scope = globals()
    drive = scope["__vis_drive__"]
    deferred = scope["__vis_Call__"]
    observe = scope["__vis_wait__"]
    host_task = scope["HostTask"]

    def check_timeout(timeout):
        if timeout is not None:
            timeout = float(timeout)
            if not isfinite(timeout) or timeout < 0:
                raise ValueError("timeout must be a finite, nonnegative number of seconds")
        return timeout

    async def finish(cmd, cwd, timeout):
        # Give each run its own process, even if the same command already runs.
        sh = await scope["shell"](cmd, cwd=cwd, id=f"run-{uuid4().hex}")
        if timeout is None:
            return await sh

        # An owned wait lets Stop end the process. The timeout ends it too;
        # a nonzero program exit is still a normal result.
        try:
            async with deadline(timeout):
                return await sh
        except TimeoutError:
            if not sh.done():
                sh.cancel()
            raise

    def _run(cmd, cwd, timeout):
        return drive(finish(cmd, cwd, timeout))

    def run_command(cmd, cwd=None, timeout=None):
        """Run one command to its exit. Return the shell result (`status`, `exit`, `out`, `log_path`).

        `cwd` is a path or None. `timeout` is in seconds after the process starts;
        at that limit, stop the process and raise TimeoutError. Stop also ends the
        process. A nonzero exit code is data. Use shell() for a live handle.
        `a, b = gather(run_command(cmd_a), run_command(cmd_b))` runs both commands in parallel.
        """
        if not isinstance(cmd, str):
            raise TypeError("run_command takes one string command")
        args = (cmd, None if cwd is None else fsdecode(cwd), check_timeout(timeout))
        return deferred(_run, args, {}, "run_command")

    def _wait(handles, timeout):
        if timeout == 0:
            done = {handle for handle in handles if handle.done()}
            return done, set(handles) - done
        return drive(observe(handles, timeout=timeout, return_when="FIRST_COMPLETED"))

    def wait(handles, timeout=None):
        """Wait for the first handle to finish. Return two sets of handles: `done` and `pending`.

        Give one shell, app readiness or subagent handle, or a list of handles.
        `timeout` is in seconds; None waits without a limit. An empty `done` set
        means the limit passed. This call does not cancel or read results.
        Check `done` before you call `handle.result()`. For app input, call
        `wait(app.changed())` and then `app.events()`.
        """
        handles = tuple(handles) if isinstance(handles, (list, tuple, set, frozenset)) else (handles,)
        if not handles or not all(isinstance(handle, host_task) for handle in handles):
            raise TypeError("wait takes a host handle or a nonempty list of host handles")
        return deferred(_wait, (handles, check_timeout(timeout)), {}, "wait")

    def bind(fn, signature):
        name = fn.__name__
        scope[name] = fn
        scope.setdefault("__vis_docs__", {})[name] = fn.__doc__
        scope.setdefault("__vis_sigs__", {})[name] = signature

    bind(wait, "(handles, timeout=None)")
    if callable(scope.get("shell")):
        bind(run_command, "(cmd, cwd=None, timeout=None)")
    else:
        scope.pop("run_command", None)


__vis_install_command_wait__()
del __vis_install_command_wait__
