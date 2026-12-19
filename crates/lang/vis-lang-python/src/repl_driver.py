"""The eval server this extension keeps in a project interpreter.

One JSON request per line comes in on stdin, each answer replaces answer.json atomically. Globals live between evaluations, so this is a REPL and not a series
of scripts. User code never reaches the protocol channels: its stdin reads
nothing, and its stdout goes to the log on stderr.
"""

import _thread
import ast
import contextlib
import importlib
import importlib.machinery
import importlib.util
import io
import json
import linecache
import os
import pprint
import queue
import signal
import sys
import threading
import time
import traceback
import types
from pathlib import Path

_G = {"__name__": "__vis_repl__"}

_REQUESTS = os.fdopen(os.dup(0), "r", encoding="utf-8")
_ANSWER = os.path.join(os.environ["VIS_LANG_RENDEZVOUS"], "answer.json")
_null = os.open(os.devnull, os.O_RDONLY)
os.dup2(_null, 0)
os.close(_null)
os.dup2(2, 1)
with contextlib.suppress(AttributeError, ValueError, OSError):
    sys.stdout.reconfigure(line_buffering=True)

_busy = [False]
_EVAL_THREAD = threading.get_ident()


def _on_sigint(signum, frame):
    # Only an eval stops. A signal that arrives between requests is dropped.
    if _busy[0]:
        raise KeyboardInterrupt


signal.signal(signal.SIGINT, _on_sigint)


def _read_requests(inbox):
    for line in _REQUESTS:
        if line.strip() == "!":
            if _busy[0]:
                if hasattr(signal, "pthread_kill"):
                    signal.pthread_kill(_EVAL_THREAD, signal.SIGINT)
                else:
                    _thread.interrupt_main()
        else:
            inbox.put(line)
    inbox.put(None)


class _Capture(io.TextIOWrapper):
    # A real text stream, so code can call reconfigure() or write to .buffer.
    def __init__(self):
        super().__init__(
            io.BytesIO(),
            encoding="utf-8",
            errors="backslashreplace",
            newline="\n",
            write_through=True,
        )

    def getvalue(self):
        try:
            self.flush()
            return self.buffer.getvalue().decode("utf-8", "replace")
        except ValueError:
            return ""


def _repr(value):
    try:
        said = repr(value)
        # A long container reads better laid out by pprint, one item per line;
        # text stays one literal and a huge value keeps its plain repr.
        if 88 < len(said) <= 8000 and not isinstance(value, (str, bytes, bytearray)):
            said = pprint.pformat(value, width=88, sort_dicts=False)
    except Exception as ex:  # noqa: BLE001 - user-defined repr can raise any exception
        said = "<unreprable " + type(value).__name__ + ": " + str(ex) + ">"
    return said[:8000]


def _compile(code):
    """Compile both parts before running either, so a syntax error runs nothing."""
    module = ast.parse(code, "<repl>", "exec")
    last = None
    if module.body and isinstance(module.body[-1], ast.Expr):
        last = compile(ast.Expression(module.body.pop().value), "<repl>", "eval")
    return compile(module, "<repl>", "exec") if module.body else None, last


def _syntax_error(ex):
    if not isinstance(ex, SyntaxError):
        return None
    return {
        "line": ex.lineno or 0,
        "column": ex.offset or 0,
        "message": ex.msg or "invalid syntax",
    }


def _matches(req):
    root = Path(req["root"]).resolve()
    changed = {(root / path).resolve(): path for path in req["paths"]}
    matches = {}
    if changed:
        for name, module in tuple(sys.modules.items()):
            if not isinstance(module, types.ModuleType):
                continue
            origin = vars(module).get("__file__")
            if isinstance(origin, str) and (path := Path(origin).resolve()) in changed:
                matches[name] = changed[path]
    return matches


def _refresh(req):
    root = Path(req["root"]).resolve()
    names = list(dict.fromkeys(req["modules"]))
    matches = _matches(req)
    if not names:
        names = list(matches)
        if len(names) > 1:
            raise ValueError(
                f"Several loaded modules match the changes: {', '.join(names)}. "
                "No modules were reloaded."
            )

    # Compile all requested source before executing any of it. Read source
    # bytes directly: timestamp-based bytecode may still look fresh after an edit.
    prepared = []
    for name in names:
        module = sys.modules.get(name)
        if not isinstance(module, types.ModuleType):
            raise TypeError(f"{name} is not loaded in this REPL.")
        spec = vars(module).get("__spec__")
        loader = getattr(spec, "loader", None)
        if type(loader) is not importlib.machinery.SourceFileLoader:
            raise ValueError(f"{name} is not a plain Python source module.")
        path = Path(loader.path).resolve()
        if not path.is_relative_to(root):
            raise ValueError(f"{name} is outside the session root.")
        if not path.is_file():
            raise ValueError(
                f"Source for {name} is missing. Refresh cannot unload modules."
            )
        code = compile(path.read_bytes(), str(path), "exec")
        fresh = vars(importlib.util.module_from_spec(spec))
        prepared.append((name, module, code, fresh, vars(module).copy()))

    importlib.invalidate_caches()
    linecache.clearcache()
    try:
        for _, module, code, fresh, _ in prepared:
            namespace = vars(module)
            namespace.clear()
            namespace.update(fresh)
            exec(code, namespace)  # noqa: S102 - the user asked to reload this source
    except BaseException:
        # Restore every requested namespace. External effects and mutations remain.
        for _, module, _, _, saved in prepared:
            namespace = vars(module)
            namespace.clear()
            namespace.update(saved)
        print("Restored module names. Side effects and object mutations may remain.")
        raise
    for name in names:
        print(f"Reloaded {name}.")
    if not prepared:
        print("No loaded modules match the gateway snapshot.")
    print("Existing imports and instances can still refer to old code.")
    return [path for name, path in matches.items() if name not in names]


def _run(code, refresh=None, snapshot=None):
    out, err = _Capture(), _Capture()
    pending = []
    value, ok, exc, syntax = None, True, "", None
    _busy[0] = True
    try:
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
            if refresh is not None:
                pending = _refresh(refresh)
            else:
                if snapshot is not None:
                    try:
                        matches = _matches(snapshot) if snapshot.get("paths") is not None else None
                    except (OSError, RuntimeError, ValueError):
                        matches = None
                    if matches is None:
                        print("Before eval: loaded module history incomplete.")
                    elif matches:
                        print("Before eval: loaded modules with changed paths:", matches)
                try:
                    prefix, last = _compile(code)
                except SyntaxError as ex:
                    syntax = _syntax_error(ex)
                    raise
                if prefix is not None:
                    exec(prefix, _G)  # noqa: S102 - the REPL executes in the project interpreter
                if last is not None:
                    value = eval(last, _G)
    except BaseException as ex:  # noqa: BLE001 - report user errors, including SystemExit
        ok = False
        if syntax is None:
            exc = traceback.format_exc()
        else:
            exc = "".join(traceback.format_exception_only(type(ex), ex))
    finally:
        _busy[0] = False
    return {
        "ok": ok,
        "pending": pending,
        "out": out.getvalue(),
        "err": err.getvalue(),
        "value": (_repr(value) if value is not None else None),
        "type": (type(value).__name__ if value is not None else None),
        "exc": exc,
        "syntax": syntax,
    }


def _answer(res):
    with open(_ANSWER + ".tmp", "w", encoding="utf-8") as output:
        json.dump(res, output)
    # Windows can refuse to replace the reply while the worker is reading it.
    # Retry only a transient permission error; never run the request again.
    deadline = time.monotonic() + 1.0
    while True:
        try:
            os.replace(_ANSWER + ".tmp", _ANSWER)
            break
        except PermissionError:
            if time.monotonic() >= deadline:
                raise
            time.sleep(0.01)


def _serve(line):
    line = line.strip()
    if not line:
        return
    try:
        req = json.loads(line)
    except (ValueError, RecursionError):
        _answer({"ok": False, "exc": "bad request"})
        return
    if req.get("op") == "ping":
        res = {"ok": True, "pong": True}
    elif req.get("op") == "refresh":
        res = _run("", refresh=req)
    else:
        res = _run(req.get("code", ""), snapshot=req if "paths" in req else None)
    if "id" in req:
        res["id"] = req["id"]
    _answer(res)


# The REPL ends itself after VIS_LANG_IDLE_S seconds (default 900, 0 = never)
# without a request, but never while a request runs.
_activity = {"serving": False, "since": time.monotonic()}
_activity_gate = threading.Lock()


def _idle_limit():
    try:
        return max(0.0, float(os.environ.get("VIS_LANG_IDLE_S") or 900))
    except ValueError:
        return 900.0


def _mark(serving):
    with _activity_gate:
        _activity["serving"] = serving
        _activity["since"] = time.monotonic()


def _watch_idle(limit):
    while True:
        time.sleep(min(60.0, max(0.05, limit / 10)))
        with _activity_gate:
            if _activity["serving"] or time.monotonic() - _activity["since"] < limit:
                continue
            os.write(
                2,
                (
                    f"vis-lang-python: no request for {limit:g} s, so the REPL ends\n"
                ).encode(),
            )
            os._exit(0)


def _main():
    limit = _idle_limit()
    if limit > 0:
        threading.Thread(
            target=_watch_idle, args=(limit,), name="vis-repl-idle", daemon=True
        ).start()
    inbox = queue.SimpleQueue()
    threading.Thread(target=_read_requests, args=(inbox,), daemon=True).start()
    _answer({"ready": True})
    while (line := inbox.get()) is not None:
        _mark(True)
        try:
            _serve(line)
        except KeyboardInterrupt:
            # A late interrupt for an eval that already ended. The REPL lives on.
            pass
        finally:
            _mark(False)


_main()
