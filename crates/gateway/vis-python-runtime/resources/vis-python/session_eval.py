"""Native top-level await and print-first output for one eval."""

import ast
import builtins
import contextlib
import importlib
import inspect
import io
import json
import linecache
import os
import re
import sys
import textwrap
import threading
import traceback
import types
import weakref
from collections import deque
from itertools import islice
from pathlib import Path

from session_platform import WakeupPipe
from session_state import DECLARATIONS, TRACKED, declaration


def _load_asyncio():
    if os.name == "nt":
        # CPython opens a TCP socket as soon as _overlapped is imported.
        # LPAC denies that probe. Asyncio's scheduler does not use this module.
        def unavailable(name):
            if name.startswith("__"):
                raise AttributeError(name)
            raise NotImplementedError("Overlapped I/O is unavailable in Vis sessions.")

        stub = types.ModuleType("_overlapped")
        stub.__getattr__ = unavailable
        sys.modules.setdefault(stub.__name__, stub)
    return importlib.import_module("asyncio")


asyncio = _load_asyncio()


if os.name == "nt":
    from asyncio import windows_events

    class WakeupEvent(threading.Event):
        def select(self, timeout=None):
            self.wait(timeout)
            # Callbacks already enqueued will run in this iteration. A later
            # callback sets the event again before the next select.
            self.clear()
            return ()

    class Loop(asyncio.BaseEventLoop):
        def __init__(self):
            super().__init__()
            self._selector = WakeupEvent()

        def _write_to_self(self):
            self._selector.set()

        def _process_events(self, _events):
            pass

    def install_loop():
        """Make asyncio.run() use the session scheduler. Only a session process calls it."""
        if hasattr(windows_events, "_WindowsSelectorEventLoopPolicy"):
            policy = windows_events._WindowsSelectorEventLoopPolicy
            windows_events._DefaultEventLoopPolicy = policy
            asyncio.EventLoop = Loop
        else:
            policy = windows_events.WindowsSelectorEventLoopPolicy
            asyncio.DefaultEventLoopPolicy = policy
        policy._loop_factory = Loop

else:

    class Loop(asyncio.SelectorEventLoop):
        # Use a pipe in place of the selector loop's socketpair. The jail can
        # deny creation of all sockets.
        def _make_self_pipe(self):
            rd, wr = os.pipe()
            os.set_blocking(rd, False)
            os.set_blocking(wr, False)
            self._ssock = WakeupPipe(rd, "rb")
            self._csock = WakeupPipe(wr, "wb")
            self._internal_fds += 1
            self._add_reader(rd, self._read_from_self)

    def install_loop():
        """Keep the default loop: outside Windows, asyncio.run() needs no change."""


class SyncInterrupt:
    # Arm CPython from the reader. A guest back edge delivers cancellation even
    # when the event loop cannot run. Native stalls still need host teardown.
    TOOL = 4

    def __init__(self, namespace):
        self.namespace = namespace
        self.owner = threading.get_ident()
        self.armed = False
        sys.monitoring.use_tool_id(self.TOOL, "vis interrupt")
        sys.monitoring.register_callback(
            self.TOOL, sys.monitoring.events.JUMP, self.jump
        )

    def arm(self):
        self.armed = True
        sys.monitoring.set_events(self.TOOL, sys.monitoring.events.JUMP)

    def disarm(self):
        self.armed = False
        sys.monitoring.set_events(self.TOOL, 0)

    def jump(self, _code, offset, target):
        if (
            self.armed
            and target <= offset
            and threading.get_ident() == self.owner
            and sys._getframe(1).f_globals is self.namespace
        ):
            self.armed = False
            raise asyncio.CancelledError


def text_prefix(text, limit):
    # Slice before encoding so large guest writes do not allocate another copy.
    raw = text[:limit].encode("utf-8", "replace")
    return raw[:limit].decode("utf-8", "ignore")


class Output:
    def __init__(self, ident, limits, send):
        self.ident = ident
        self.limits = limits
        self.send = send
        self.seq = 0
        self.bytes = 0
        self.truncated = False
        self.attached = True
        self.lock = threading.RLock()
        self.busy = False
        self.deferred = deque()
        self.pending = []
        self.pending_bytes = 0
        self.stream = None

    def _flush(self):
        if self.pending:
            text = "".join(self.pending)
            self.pending.clear()
            self.pending_bytes = 0
            self._write(self.stream, text)

    def _submit(self, stream=None, text=None):
        # A finalizer can print while we encode a frame. Only the outer
        # writer can advance its sequence number or flush pending bytes.
        if self.busy:
            if len(self.deferred) < self.limits["output_events"]:
                self.deferred.append((stream, text))
            else:
                self.truncated = True
            return
        self.busy = True
        try:
            self._buffer(stream, text)
            while self.deferred:
                self._buffer(*self.deferred.popleft())
                if stream is None and not self.deferred:
                    self._flush()
        finally:
            self.busy = False

    def flush(self, *, blocking=True):
        if self.lock.acquire(blocking):
            try:
                self._submit()
            finally:
                self.lock.release()

    def detach(self):
        with self.lock:
            self._submit()
            self.attached = False

    def write(self, stream, text):
        with self.lock:
            self._submit(stream, text)
            return len(text)

    def _buffer(self, stream, text):
        if stream is None:
            return self._flush()
        if not self.attached or self.truncated or not text:
            return len(text)
        cap = self.limits["output_event_bytes"]
        if self.stream != stream or self.pending_bytes + len(text) >= cap:
            self._flush()
        if len(text) >= cap:
            return self._write(stream, text)
        self.stream = stream
        self.pending.append(text)
        self.pending_bytes += len(text.encode("utf-8", "replace"))
        if self.pending_bytes >= cap:
            self._flush()
        return len(text)

    def _write(self, stream, text):
        if not self.attached or self.truncated:
            return len(text)
        offset = 0
        while offset < len(text):
            size = min(
                self.limits["output_event_bytes"],
                self.limits["output_bytes"] - self.bytes,
            )
            if self.seq >= self.limits["output_events"] or size <= 0:
                break
            chunk = text_prefix(text[offset : offset + size], size)
            if not chunk or not self.send(
                {
                    "event": "output",
                    "eval": self.ident,
                    "seq": self.seq + 1,
                    "stream": stream,
                    "text": chunk,
                },
                output=True,
            ):
                break
            offset += len(chunk)
            self.seq += 1
            self.bytes += len(chunk.encode())
        self.truncated |= offset < len(text)
        return len(text)


class Stream(io.TextIOBase):
    encoding = "utf-8"
    errors = "replace"

    def __init__(self, output, name):
        self.output = output
        self.name = name

    def write(self, text):
        if not isinstance(text, str):
            raise TypeError("Output must be text.")
        return self.output.write(self.name, str.__str__(text))

    def flush(self):
        self.output.flush()

    def writable(self):
        return True


def span(source, first, last, start, end, *, characters=False):
    if not (first and last and 1 <= first <= last and start >= 0 and end >= 0):
        return None
    # Count CRLF widths, but not Unicode separators outside Python's grammar.
    offsets = {}
    cursor = byte_offset = 0
    breaks = re.finditer(r"\r\n|\r|\n", source)
    for number in range(1, last + 1):
        newline = next(breaks, None)
        line_end = newline.start() if newline else len(source)
        raw = source[cursor:line_end]
        if number in (first, last):
            for key, line, col in (("start", first, start), ("end", last, end)):
                if line == number:
                    size = (
                        len(raw[:col].encode())
                        if characters
                        else min(col, len(raw.encode()))
                    )
                    offsets[key] = byte_offset + size
        if number == last:
            offsets["end"] = max(offsets["start"], offsets["end"])
            return offsets
        if newline is None:
            return None
        byte_offset += len(raw.encode()) + len(newline.group())
        cursor = newline.end()


CONTINUATION = "unexpected character after line continuation character"
CONTINUATION_ADVICE = (
    "Outside a string, a line-continuation backslash must be followed immediately "
    "by a real newline. Use a new line between statements, not the characters \\n."
)


MAX_LINE_CHARS = 200
CONTEXT_LINES = 2
#: Code that the agent did not write: the standard library and this runtime.
FOREIGN = tuple(
    os.path.normcase(os.path.abspath(path)) + os.sep
    for path in (
        os.path.dirname(traceback.__file__),
        os.path.dirname(os.path.dirname(__file__)),
    )
)
INSTALLED = {"site-packages", "dist-packages"}


def own_code(filename):
    """True for an earlier block and for a file of the project."""
    if filename.startswith("<"):
        return filename.startswith(("<vis-eval-", "<vis-restore-"))
    return not os.path.isabs(filename) or (
        not os.path.normcase(os.path.abspath(filename)).startswith(FOREIGN)
        and INSTALLED.isdisjoint(Path(filename).parts)
    )


def shown_path(filename):
    """The path as the agent writes it: from the current directory when it is below it."""
    if not os.path.isabs(filename):
        return filename
    path = os.path.abspath(filename)
    with contextlib.suppress(OSError, ValueError):
        return os.path.relpath(path) if Path(path).is_relative_to(Path.cwd()) else path
    return path


def outside_code(name, filename, line, first, last, text=""):
    """The failed line and its neighbours from `first` to `last`, as data for the host."""
    linecache.checkcache(filename)
    lines = linecache.getlines(filename)
    if line <= len(lines):
        first = max(first, line - CONTEXT_LINES)
        rows = lines[first - 1 : min(last, line + CONTEXT_LINES)]
    else:
        first, rows = line, [text]
    code = {} if name == "<module>" else {"name": text_prefix(name, 1024)}
    if filename.startswith("<vis-"):
        # The line numbers of an earlier block name nothing that the agent sees.
        rows = textwrap.dedent("".join(rows)).splitlines()
        first, line = 1, line - first + 1
    else:
        code["path"] = text_prefix(shown_path(filename), 4096) or "<unknown>"
    text = "\n".join(row.rstrip()[:MAX_LINE_CHARS] for row in rows)
    return code | {
        "text": text_prefix(text, 4096),
        "start_line": first,
        "line": line,
    }


def failed_outside(error, filename):
    """The code that failed outside this block, or None.

    The span names only the call in this block. A helper of an earlier block, a
    project file and parsed text have the mistake somewhere else.
    """
    if (
        isinstance(error, SyntaxError)
        and type(error.filename) is str
        and type(error.lineno) is int
        and error.lineno > 0
    ):
        if error.filename == filename:
            return None
        text = error.text if type(error.text) is str else ""
        return outside_code(
            "<module>", error.filename, error.lineno, 1, sys.maxsize, text
        )
    calls = [
        (frame.f_code, line) for frame, line in traceback.walk_tb(error.__traceback__)
    ]
    inside = [at for at, (code, _) in enumerate(calls) if code.co_filename == filename]
    below = calls[inside[-1] + 1 :] if inside else calls
    for code, line in reversed(below):
        if line and own_code(code.co_filename):
            last = max((n for *_, n in code.co_lines() if n), default=line)
            return outside_code(
                code.co_name, code.co_filename, line, code.co_firstlineno, last
            )
    return None


def fault(error, source, filename, maximum, *, restored=False):
    code = getattr(error, "code", None)
    if type(code) is not str or not code or text_prefix(code, 128) != code:
        code = "syntax" if isinstance(error, SyntaxError) else "python"
    detail = error.msg if isinstance(error, SyntaxError) else str(error)
    if isinstance(error, SyntaxError) and CONTINUATION in (error.msg or ""):
        detail += ". " + CONTINUATION_ADVICE
    if restored and type(error) is NameError and error.name:
        detail += (
            ". This worker restored a checkpoint. Check globals() and the spelling. "
            "For a previous helper, redefine it or repeat its import once."
        )
    loc = None
    frames = traceback.extract_tb(error.__traceback__)
    if isinstance(error, SyntaxError) and error.filename == filename:
        start = (error.offset or 0) - 1
        last, end = error.end_lineno, (error.end_offset or 0) - 1
        if not last or end < 0:
            # Some errors have only a start.
            last, end = error.lineno, start
        loc = span(source, error.lineno, last, start, end, characters=True)
    else:
        for frame in frames:
            if (
                frame.filename == filename
                and frame.colno is not None
                and frame.end_colno is not None
            ):
                loc = span(
                    source, frame.lineno, frame.end_lineno, frame.colno, frame.end_colno
                )
        if (
            type(error) is AssertionError
            and not detail
            and loc
            and frames[-1].filename == filename
        ):
            detail = (
                source.encode()[loc["start"] : loc["end"]]
                .decode()
                .removeprefix("assert ")
            )
    message = f"{type(error).__name__}: {detail}"
    result: dict = {"code": code, "message": text_prefix(message, maximum) or "Error"}
    if outside := failed_outside(error, filename):
        result["outside"] = outside
    if loc is not None:
        result["span"] = loc
    # The host counts the whole fault as JSON, with each escape. More ends the session.
    size = maximum
    while size > 1 and len(json.dumps(result, ensure_ascii=False).encode()) > maximum:
        size //= 2
        result["message"] = text_prefix(message, size)
    return result


def remember_source(code, source):
    """Keep a block inspectable while any of its code objects is live."""
    filename = code.co_filename
    lines = [line + "\n" for line in source.splitlines()]
    entry = (len(source), None, lines, filename)
    linecache.cache[filename] = entry
    remaining = 0

    def release():
        nonlocal remaining
        remaining -= 1
        if not remaining and linecache.cache.get(filename) is entry:
            del linecache.cache[filename]

    stack = [code]
    while stack:
        item = stack.pop()
        stack.extend(c for c in item.co_consts if isinstance(c, types.CodeType))
        remaining += 1
        weakref.finalize(item, release)


def literal_span(source, node, value):
    """Only a verbatim, unprefixed string has a removable byte range."""
    if (
        not isinstance(node, ast.Constant)
        or type(value) is not str
        or node.value != value
        or not value
        or "\\" in value
    ):
        return None
    loc = span(
        source, node.lineno, node.end_lineno, node.col_offset, node.end_col_offset
    )
    if loc is None:
        return None
    start, end = loc["start"], loc["end"]
    raw = source.encode()[start:end]
    body = value.encode()
    for quote in (b"'", b'"', b"'''", b'"""'):
        if raw == quote + body + quote:
            return {"start": start + len(quote), "end": end - len(quote)}
    return None


def fold_span(program, caller, args):
    """Match the executing instruction, never another call with the same text."""
    if program is None or caller is None:
        return None
    code, tree, source = program
    if caller.f_code is not code or caller.f_lasti < 0:
        return None
    # CPython stores one source position per two-byte instruction unit.
    site = next(islice(code.co_positions(), caller.f_lasti // 2, None), None)
    for stmt in tree.body:
        if not isinstance(stmt, (ast.Expr, ast.Assign, ast.AnnAssign)):
            continue
        # An inlined comprehension can shadow the tool in this very frame.
        if any(isinstance(n, ast.comprehension) for n in ast.walk(stmt)):
            continue
        for node in ast.walk(stmt):
            if not (
                isinstance(node, ast.Call)
                and isinstance(node.func, ast.Name)
                and node.func.id == "fold_session"
                and len(node.args) + len(node.keywords) == 2
                and (node.lineno, node.end_lineno, node.col_offset, node.end_col_offset)
                == site
            ):
                continue
            fields: dict[str, ast.expr] = dict(
                zip(("key", "gist"), node.args, strict=False)
            )
            for kw in node.keywords:
                if kw.arg is None:
                    return None
                fields[kw.arg] = kw.value
            if fields.keys() != {"key", "gist"}:
                return None
            if literal_span(source, fields["key"], args.get("key")) is None:
                return None
            return literal_span(source, fields["gist"], args.get("gist"))
    return None


async def execute(source, filename, namespace, declared=None, *, active):
    tree = ast.parse(source, filename)
    code = compile(
        tree,
        filename,
        "exec",
        flags=ast.PyCF_ALLOW_TOP_LEVEL_AWAIT,
        dont_inherit=True,
    )
    remember_source(code, source)
    active.program = (code, tree, source)
    try:
        value = eval(code, namespace)
        if inspect.iscoroutine(value):
            await value
    finally:
        active.program = None
        # `declared` runs even when the block raised or was interrupted: the
        # statements before that point are bound all the same.
        if declared is not None:
            declared(tree, source)


#: Statements whose bodies still run in the module namespace.
COMPOUND = tuple(
    getattr(ast, name)
    for name in (
        "If",
        "Try",
        "TryStar",
        "With",
        "AsyncWith",
        "For",
        "AsyncFor",
        "While",
        "Match",
    )
    if hasattr(ast, name)
)


def _bodies(node):
    bodies = []
    for field in ("body", "orelse", "finalbody"):
        bodies.extend(getattr(node, field, None) or ())
    for handler in getattr(node, "handlers", None) or ():
        bodies.extend(handler.body)
    for case in getattr(node, "cases", None) or ():
        bodies.extend(case.body)
    return bodies


def _imports(node):
    if isinstance(node, ast.ImportFrom):
        if node.level:
            # A relative import needs the package this process may not be in.
            return
        # Only a relative import can have no module name.
        owner = sys.modules.get(node.module)  # pyright: ignore[reportArgumentType]
        if owner is None:
            return
        for alias in node.names:
            if alias.name == "*":
                continue
            yield (
                alias.asname or alias.name,
                "from "
                + (node.module or "")
                + " import "
                + alias.name
                + (" as " + alias.asname if alias.asname else ""),
                lambda value, owner=owner, member=alias.name: (
                    getattr(owner, member, None) is value
                ),
            )
        return
    for alias in node.names:
        root = alias.name.split(".")[0]
        yield (
            alias.asname or root,
            "import " + alias.name + (" as " + alias.asname if alias.asname else ""),
            lambda value, module=alias.name if alias.asname else root: (
                value is sys.modules.get(module)
            ),
        )


def _declared(node, source):
    """(kind, name, segment, expected) for each name `node` declares."""
    if isinstance(node, (ast.Import, ast.ImportFrom)):
        for name, segment, expected in _imports(node):
            if declaration(name, segment):
                yield "import", name, segment, expected
        return
    if node.decorator_list:
        # A decorator changes what the name holds, so it is not re-created.
        return
    segment = ast.get_source_segment(source, node)
    if segment and declaration(node.name, segment):
        yield "function", node.name, segment, node.lineno


def declarations(tree, source):
    """The declarations `tree` holds, in source order, reading into compounds."""
    pending = list(reversed(tree.body))
    while pending:
        node = pending.pop()
        if isinstance(node, DECLARATIONS):
            yield from _declared(node, source)
        elif isinstance(node, COMPOUND):
            pending.extend(reversed(_bodies(node)))


def _hold(value):
    # A weak reference, so a helper the session drops is not kept alive by the
    # record of its own source. A builtin function cannot be weakly
    # referenced and is immutable, so the value itself is the answer.
    try:
        return weakref.ref(value)
    except TypeError:
        return lambda: value


def _remember(tracked, kind, name, segment, value):
    tracked.pop(name, None)
    tracked[name] = (kind, segment, _hold(value))
    while len(tracked) > TRACKED:
        tracked.pop(next(iter(tracked)))


def record(namespace, tracked, tree, source, filename, reserved):
    """Remember the declarations a block bound, and only those.

    A name that a later block rebinds to something else stops matching its
    held value, so it is not captured again.
    """
    for kind, name, segment, expected in declarations(tree, source):
        if name in reserved or name.startswith("__") or name not in namespace:
            continue
        value = namespace[name]
        try:
            current = (
                # An import has a function here, and a helper has its line.
                expected(value)  # pyright: ignore[reportCallIssue]
                if kind == "import"
                else (
                    type(value) is types.FunctionType
                    and value.__code__.co_filename == filename
                    and value.__code__.co_firstlineno == expected
                    and value.__qualname__ == name
                )
            )
        except Exception:
            continue
        if current:
            _remember(tracked, kind, name, segment, value)


def restore_definitions(namespace, definitions, reserved, tracked):
    """Re-create saved imports and helpers; answer `{name: reason}` for failures.

    One declaration runs per entry and nothing else: the block that defined it
    is not replayed, so nothing it printed, wrote or called happens again. A
    name that already lives here, or that a tool now owns, is left alone, and a
    declaration that fails costs only its own name.
    """
    lost = {}
    for number, (name, segment) in enumerate(definitions):
        if name in reserved or name in namespace:
            continue
        try:
            tree = ast.parse(segment)
            # The same rules as capture, checked again on a payload from disk.
            if not declaration(name, segment):
                raise ValueError("The state entry is not one declaration.")
            node = tree.body[0]
            code = compile(tree, "<vis-restore-%d>" % number, "exec")
            remember_source(code, segment)
            exec(code, namespace)
        except (Exception, SystemExit) as error:
            lost[name] = type(error).__name__ + ": " + str(error)
            continue
        if name not in namespace:
            lost[name] = "The declaration bound no such name."
            continue
        kind = (
            "import" if isinstance(node, (ast.Import, ast.ImportFrom)) else "function"
        )
        _remember(tracked, kind, name, segment, namespace[name])
    return lost


@contextlib.contextmanager
def redirect(output):
    with (
        contextlib.redirect_stdout(Stream(output, "stdout")),
        contextlib.redirect_stderr(Stream(output, "stderr")),
    ):
        original = builtins.print
        try:
            yield
        finally:
            builtins.print = original


async def drain_tasks():
    current = asyncio.current_task()
    detached = asyncio.all_tasks() - {current}
    while detached:
        for task in detached:
            task.cancel()
        await asyncio.gather(*detached, return_exceptions=True)
        detached = asyncio.all_tasks() - {current}
