"""Run SDK operations and check extension output without a live engine."""

from __future__ import annotations

import asyncio
import json
import logging
import os
import shutil
import signal
import subprocess
import tempfile
import threading
import time
import uuid
from collections import deque
from collections.abc import (
    AsyncIterator,
    Callable,
    Iterable,
    Iterator,
    Mapping,
    Sequence,
    Set,
)
from contextlib import AbstractContextManager, suppress
from dataclasses import dataclass, field
from pathlib import Path
from queue import Empty, Full, Queue
from types import TracebackType
from typing import TYPE_CHECKING, Any, Literal, NamedTuple, TypedDict, TypeVar, cast

from blockether.vis import _binding, _contracts, _records, errors
from blockether.vis._backend import Args
from blockether.vis._binding import Binding, Flavor
from blockether.vis._wire import JSONValue, to_wire

if TYPE_CHECKING:
    from blockether.vis import types as _gateway_types

__all__ = ["LocalBackend", "LiveRecorder", "assert_tree", "assert_catalog", "bounds"]


def _json_text(value: Any) -> str:
    return json.dumps(to_wire(value), allow_nan=False)


def _json(value: Any) -> Any:
    return json.loads(_json_text(value))


@dataclass(frozen=True)
class _Listener:
    owner: str
    session: str | None
    pattern: str
    send: Callable[[dict[str, Any] | None], None]


@dataclass
class _Process:
    process: subprocess.Popen[bytes]
    output: Path
    session: str
    is_jailed: bool
    command: str
    cwd: Path
    deadline: float | None
    timed_out: bool = False
    lock: Any = field(default_factory=threading.Lock)


class _ShellWait(NamedTuple):
    request: Args
    binding: Binding
    result: asyncio.Future[dict[str, Any]]


class LocalBackend:
    """An explicit, isolated backend for tests that do not need a Vis engine.

    Files and shell output use a temporary directory. Shells run as the current
    user, not in a jail. Run only trusted test commands. Use a `with` block or
    call `close()` to stop shells and remove temporary files.
    """

    def __init__(self) -> None:
        self._temp = tempfile.TemporaryDirectory(prefix="vis-sdk-")
        self.root: Path = Path(self._temp.name).resolve()
        self._lock = threading.RLock()
        self._closed = False
        self._state: dict[str, dict[str, Any]] = {}
        self._secrets: dict[str, str] = {}
        self._answers: deque[dict[str, Any]] = deque()
        self._listeners: set[_Listener] = set()
        self._sessions: dict[str, dict[str, Any]] = {}
        self._views: dict[str, LiveRecorder] = {}
        self._view_keys: dict[tuple[str, str | None, str, str], LiveRecorder] = {}
        self._reload_hooks: dict[
            str, tuple[Callable[[dict[str, Any]], object], Binding]
        ] = {}
        self._shells: dict[str, _Process] = {}
        self._shell_waits: dict[
            asyncio.AbstractEventLoop, dict[tuple[str, int], _ShellWait]
        ] = {}
        self._attachments: dict[str, dict[str, Any]] = {}
        self._tools: dict[str, Callable[..., Any]] = {}
        self.notifications: list[dict[str, Any]] = []
        self.activities: list[dict[str, Any]] = []

    def __enter__(self) -> LocalBackend:
        self._check_open()
        return self

    def __exit__(self, *_exc: object) -> None:
        self.close()

    async def __aenter__(self) -> LocalBackend:
        return self.__enter__()

    async def __aexit__(self, *_exc: object) -> None:
        await self.aclose()

    def bind(
        self,
        *,
        owner: str = "test",
        session_id: str | None = None,
        flavor: Flavor = "host",
        call: Any = None,
    ) -> AbstractContextManager[Binding]:
        """Bind this backend for a block, optionally as a callback or async client."""
        with self._lock:
            self._check_open()
            if session_id is not None:
                self._sessions.setdefault(session_id, {"id": session_id})
        return _binding.bind(
            Binding(self, flavor, owner=owner, session_id=session_id, call=call)
        )

    def answer_with(self, values: Mapping[str, JSONValue] | None) -> None:
        """Queue a reply for the next ask. None means the person cancels."""
        with self._lock:
            self._answers.append(
                {
                    "is_submitted": values is not None,
                    "reason": "submitted" if values is not None else "cancelled",
                    "values": _json(values or {}),
                }
            )

    def contract_problems(self, name: str, definition: str, value: Any) -> list[str]:
        """Check a contract with the same validator that scripts use."""
        binding = _binding.current.get()
        if binding is not None and binding.flavor == "host":
            with _binding.narrow(flavor="sync"):
                return _contracts.problems(name, definition, value)
        return _contracts.problems(name, definition, value)

    def add_secret(self, plaintext: str) -> str:
        """Return a handle that the test can reveal or forget."""
        handle = f"vis-secret:{uuid.uuid4()}"
        with self._lock:
            self._secrets[handle] = plaintext
        return handle

    def add_tool(self, name: str, fn: Callable[..., Any]) -> None:
        """Register a test tool. An async call can also use an async tool."""
        with self._lock:
            self._tools[name] = fn

    def _check_open(self) -> None:
        if self._closed:
            raise errors.TransportError("the local backend is closed")

    def close(self) -> None:
        """Close every subscription, stop shells and remove temporary files."""
        with self._lock:
            if self._closed:
                return
            self._closed = True
            shells = tuple(self._shells.values())
            for listener in self._listeners:
                listener.send(None)
            self._listeners.clear()
            self._secrets.clear()
        for shell in shells:
            self._stop_local_process(shell)
            if shell.process.stdin is not None:
                shell.process.stdin.close()
        self._temp.cleanup()

    async def aclose(self) -> None:
        """Close the local backend without blocking the event loop."""
        await asyncio.to_thread(self.close)

    def _listen(
        self, args: Args, binding: Binding, send: Callable[..., None]
    ) -> _Listener:
        pattern = args["pattern"]
        _event_name("pattern", pattern)
        listener = _Listener(
            _binding.owner(binding), _event_session(args, binding), pattern, send
        )
        with self._lock:
            self._check_open()
            self._listeners.add(listener)
        return listener

    def stream(self, op: str, args: Args, binding: Binding) -> Iterator[Any]:
        """Read a stream of matching signals until closed."""
        if op in ("Session.events", "speech.events", "speech.transcription_events"):
            return
        if op != "events.subscribe":
            raise errors.VisError(f"{op} has no local stream")
        queue: Queue[dict[str, Any] | None] = Queue(
            maxsize=_contracts.definition("gateway", "bus_backlog")["maximum"]
        )

        def send(value: dict[str, Any] | None) -> None:
            if value is None and queue.full():
                # Closing must wake the reader even if the queue is full.
                with suppress(Empty):
                    queue.get_nowait()
            with suppress(Full):
                queue.put_nowait(value)

        listener = self._listen(args, binding, send)
        try:
            while (value := queue.get()) is not None:
                yield value
        finally:
            with self._lock:
                self._listeners.discard(listener)

    async def astream(
        self, op: str, args: Args, binding: Binding
    ) -> AsyncIterator[Any]:
        """Read a stream without a blocking thread. Cancellation ends the subscription."""
        if op in ("Session.events", "speech.events", "speech.transcription_events"):
            return
        if op != "events.subscribe":
            raise errors.VisError(f"{op} has no local stream")
        queue: asyncio.Queue[dict[str, Any] | None] = asyncio.Queue(
            maxsize=_contracts.definition("gateway", "bus_backlog")["maximum"]
        )
        loop = asyncio.get_running_loop()

        def offer(value: dict[str, Any] | None) -> None:
            if value is None and queue.full():
                queue.get_nowait()
            with suppress(asyncio.QueueFull):
                queue.put_nowait(value)

        def send(value: dict[str, Any] | None) -> None:
            with suppress(RuntimeError):
                loop.call_soon_threadsafe(offer, value)

        listener = self._listen(args, binding, send)
        try:
            while (value := await queue.get()) is not None:
                yield value
        finally:
            with self._lock:
                self._listeners.discard(listener)

    def _publish(self, args: Args, binding: Binding) -> int:
        topic = args["topic"]
        _event_name("topic", topic)
        if topic.startswith("vis."):
            raise errors.PermissionDenied("only Vis can publish topics below vis.")
        owner = _binding.owner(binding)
        session = _event_session(args, binding)
        signal = {
            "topic": topic,
            "scope": args["scope"],
            "data": _json(args["data"]),
            "published_at_ms": time.time_ns() // 1_000_000,
        }
        listeners = [
            listener
            for listener in self._listeners
            if listener.owner == owner
            and listener.session == session
            and _matches(listener.pattern, topic)
        ]
        for listener in listeners:
            listener.send(_json(signal))
        return len(listeners)

    def _workspace(self, session_id: str) -> Path:
        from hashlib import sha256

        root = self.root / "workspace" / sha256(session_id.encode()).hexdigest()
        root.mkdir(parents=True, exist_ok=True)
        return root

    def _path(self, session_id: str, value: str | os.PathLike[str]) -> Path:
        root = self._workspace(session_id)
        path = (root / value).resolve()
        if not path.is_relative_to(root):
            raise errors.PermissionDenied("path is outside the local session workspace")
        return path

    def _fs(self, op: str, args: Args, session_id: str) -> Any:
        if op in ("copy", "move"):
            src = self._path(session_id, args["src"])
            dst = self._path(session_id, args["dst"])
            if op == "move":
                src.replace(dst)
                return None
            shutil.copyfile(src, dst)
            return dst.stat().st_size
        path = self._path(session_id, args["path"])
        if op == "read":
            return path.read_bytes()
        if op == "read_text":
            return path.read_bytes().decode(args["encoding"])
        if op == "write":
            data = args["data"]
            with path.open("ab" if args["append"] else "wb") as f:
                return f.write(data.encode() if isinstance(data, str) else data)
        if op == "list":
            return [p.name for p in path.iterdir()]
        if op == "exists":
            return path.exists()
        if op == "stat":
            try:
                stat = path.stat()
            except FileNotFoundError:
                return None
            return {
                "kind": "directory" if path.is_dir() else "file",
                "size": stat.st_size,
                "mtime": stat.st_mtime,
            }
        if op == "mkdir":
            if path.is_dir():
                return False
            path.mkdir(parents=True)
            return True
        if op == "remove":
            try:
                if path.is_dir():
                    path.rmdir()
                else:
                    path.unlink()
            except FileNotFoundError:
                return False
            return True
        raise errors.NotSupported(f"fs.{op} has no local implementation")

    def _state_call(self, op: str, args: Args, binding: Binding) -> Any:
        store = self._state.setdefault(_binding.owner(binding), {})
        if op == "get":
            key = args["key"]
            return _json(store[key]) if key in store else args["default"]
        if op == "pop":
            return store.pop(args["key"], args["default"])
        if op == "keys":
            return list(store)
        if op == "items":
            return [(key, _json(value)) for key, value in store.items()]
        if op == "set":
            store[args["key"]] = _json(args["value"])
        elif op == "delete":
            store.pop(args["key"], None)
        elif op == "clear":
            store.clear()
        elif op == "update":
            store.update(_json(args["values"]))
        else:
            raise errors.NotSupported(f"state.{op} has no local implementation")
        return None

    def _shell(self, op: str, args: Args, binding: Binding) -> Any:
        if op == "Bash":
            if args["is_jailed"]:
                raise errors.PermissionDenied("LocalBackend cannot start jailed shells")
            session = args["session"]
            shell_id = args.get("id") or uuid.uuid4().hex
            if (previous := self._shells.get(shell_id)) is not None:
                if previous.session != session:
                    raise errors.PermissionDenied(
                        "the shell belongs to another session"
                    )
                if previous.process.poll() is None:
                    return self._shell_status(shell_id, previous)
                if previous.process.stdin is not None:
                    previous.process.stdin.close()
            output = self.root / (uuid.uuid4().hex + ".log")
            cwd = Path(args["cwd"] or ".").expanduser().resolve()
            command = args["command"]
            env = None
            if args["env"] is not None:
                env = os.environ.copy()
                for name, value in args["env"].items():
                    if value is None:
                        env.pop(name, None)
                    else:
                        env[name] = value
            with output.open("wb") as log:
                proc = subprocess.Popen(
                    [
                        "/bin/bash",
                        "-c"
                        if args["env"] is not None or shutil.which("bash") is None
                        else "-lc",
                        command,
                    ],
                    cwd=cwd,
                    env=env,
                    stdin=subprocess.PIPE
                    if args["stdin"] == "tty"
                    else subprocess.DEVNULL,
                    stdout=log,
                    stderr=subprocess.STDOUT,
                    start_new_session=True,
                )
            timeout = args["timeout"]
            record = _Process(
                proc,
                output,
                session,
                False,
                command,
                cwd,
                None if timeout is None else time.monotonic() + timeout,
            )
            self._shells[shell_id] = record
            return self._shell_status(shell_id, record)
        if op == "Bash.list":
            return [
                self._shell_status(key, value)
                for key, value in self._shells.items()
                if value.session == args["session"]
            ]
        shell_id = args["id"] if op == "Bash.attach" else args["self"]["id"]
        record = args.get("_record") or self._shells[shell_id]
        if op == "Bash.attach":
            if (
                record.session != _binding.session_id(binding)
                or args["is_jailed"] != record.is_jailed
            ):
                raise errors.PermissionDenied(
                    "the shell belongs to another session or capability"
                )
            return self._shell_status(shell_id, record)
        if (
            record.deadline is not None
            and time.monotonic() >= record.deadline
            and record.process.poll() is None
        ):
            record.timed_out = True
            record.process.kill()
            record.process.wait()
        if op == "Bash.poll" and record.process.poll() is None:
            return None
        if op == "Bash.stop":
            self._stop_local_process(record)
        if op == "Bash.type":
            pipe = record.process.stdin
            if pipe is None:
                raise errors.VisError("this shell has no input pipe")
            pipe.write(args["text"].encode())
            pipe.flush()
        if op == "Bash.logs":
            from blockether.vis._shell_windows import _read_log, _read_log_window

            data = record.output.read_bytes()
            spec = data, args["offset"], args["limit"], args["lines"]
            count = args["max_pages"]
            if count is None:
                tail, offset, cursor = _read_log(*spec)
            else:
                tail, offset, cursor = _read_log_window(
                    *spec, None if count == "all" else count
                )
            return {
                "id": shell_id,
                "stage": "logs",
                "exit": record.process.poll(),
                "out": tail,
                "offset": offset,
                "next_offset": cursor,
                "is_eof": cursor >= len(data),
            }
        return self._shell_status(shell_id, record)

    @staticmethod
    def _stop_local_process(record: _Process) -> None:
        with record.lock:
            if record.process.poll() is None:
                with suppress(ProcessLookupError):
                    os.killpg(record.process.pid, signal.SIGTERM)
                try:
                    record.process.wait(timeout=0.5)
                except subprocess.TimeoutExpired:
                    with suppress(ProcessLookupError):
                        os.killpg(record.process.pid, signal.SIGKILL)
                    record.process.wait()

    @staticmethod
    def _shell_status(shell_id: str, record: _Process) -> dict[str, Any]:
        code = record.process.poll()
        out = record.output.read_bytes().decode(errors="replace")
        return {
            "id": shell_id,
            "session_id": record.session,
            "status": "running" if code is None else "exited",
            "command": record.command,
            "cwd": str(record.cwd),
            "pid": record.process.pid,
            "exit": code,
            "out": out,
            "timed_out": record.timed_out,
            "is_eof": code is not None,
        }

    def _wait_shell(self, args: Args) -> dict[str, Any]:
        shell_id = args["self"]["id"]
        with self._lock:
            self._check_open()
            record = self._shells[shell_id]
        timeout = args["timeout"]
        caller_deadline = None if timeout is None else time.monotonic() + timeout
        deadlines = [x for x in (caller_deadline, record.deadline) if x is not None]
        try:
            record.process.wait(
                timeout=max(0, min(deadlines) - time.monotonic()) if deadlines else None
            )
        except subprocess.TimeoutExpired:
            if record.deadline is None or (
                caller_deadline is not None and caller_deadline < record.deadline
            ):
                raise errors.VisTimeout(
                    "timed out waiting for the local shell"
                ) from None
            with record.lock:
                record.timed_out = True
                if record.process.poll() is None:
                    record.process.kill()
                record.process.wait()
        return self._shell_status(shell_id, record)

    def _session(self, op: str, args: Args, binding: Binding) -> Any:
        if op == "list":
            search = (args["search"] or "").casefold()
            found = [
                value
                for key, value in self._sessions.items()
                if search in str(value.get("name", key)).casefold()
            ]
            offset = int(args["cursor"] or 0)
            limit = args["limit"]
            stop = len(found) if limit is None else offset + limit
            return {
                "sessions": _json(found[offset:stop]),
                "total": len(found),
                "limit": limit,
                "has_more": stop < len(found),
                "next_cursor": str(stop) if stop < len(found) else None,
            }
        if op in ("create", "restore", "fork"):
            session_id = uuid.uuid4().hex
            row = {
                "id": session_id,
                **{key: args[key] for key in ("provider", "model") if key in args},
            }
            self._sessions[session_id] = row
            return _json(row)
        if op == "options":
            return {"root": str(Path(args["project"]).resolve()), "channel": "app"}
        if op == "snapshot_manifest":
            from blockether.vis._backend._transport import snapshot_manifest

            return snapshot_manifest(args["data"])
        session_id = (
            _binding.session_id(binding)
            if op == "current"
            else args["id"]
            if op == "get"
            else args["self"]["id"]
        )
        if op in ("current", "get", "read"):
            return _json(self._sessions[session_id])
        if op == "update":
            self._sessions[session_id].update(_json(args["fields"]))
            return _json(self._sessions[session_id])
        if op == "delete":
            self._sessions.pop(session_id, None)
            return None
        if op == "turns":
            return []
        raise errors.NotSupported(f"Session.{op} has no local implementation")

    def live_view(self, view_id: str) -> LiveRecorder:
        """Return the recorder for simulating human actions on a local view."""
        with self._lock:
            return self._views[view_id]

    def reload(self) -> None:
        """Disconnect local apps and run their registered reload hooks."""
        with self._lock:
            self._check_open()
            apps = [
                recorder for recorder in self._view_keys.values() if not recorder._ended
            ]
            hooks = self._reload_hooks
            self._reload_hooks = {}
            for recorder in apps:
                with recorder._condition:
                    recorder._listener = None
                    recorder._observers.clear()
                    recorder._change_watches.notify(closed=True)
        for recorder in apps:
            if (hook := hooks.get(recorder.view_id)) is not None:
                callback, binding = hook
                with _binding.bind(binding):
                    try:
                        root = (
                            self._workspace(recorder._session)
                            if recorder._session
                            else self.root
                        )
                        callback(
                            {
                                "view_id": recorder.view_id,
                                "key": recorder._open_view()["key"],
                                "session_id": recorder._session,
                                "workspace_root": str(root),
                                "project_root": str(root),
                            }
                        )
                    except Exception:
                        logging.getLogger(__name__).exception(
                            "a local app reload hook failed"
                        )

    def _view(self, op: str, args: Args, binding: Binding) -> Any:
        from blockether.vis._entities.view import _EventRelay, _strip_validators

        session = args.get("session") or binding.session_id

        def listener(relay: _EventRelay) -> _WireListener:
            loop = args.get("_loop")

            def listen(event: dict[str, Any]) -> None:
                with _binding.bind(binding):
                    result = relay(event)
                    if result is not None and loop is not None:
                        running = None
                        with suppress(RuntimeError):
                            running = asyncio.get_running_loop()
                        if running is loop:
                            loop.create_task(result)
                        else:
                            asyncio.run_coroutine_threadsafe(result, loop).result()

            return listen

        if op in {"open", "attach"}:
            on_reload = args.get("on_reload")
            if op == "attach":
                app = args["app"]
                if not isinstance(app, Mapping):
                    raise TypeError(
                        "an app must be a ui.app declaration or an app attachment row"
                    )
                if (
                    app.get("media_type")
                    == _contracts.definition("view", "app_attachment")[
                        "contentMediaType"
                    ]
                ):
                    if on_reload is not None:
                        raise TypeError("on_reload needs the app declaration")
                    if not (view_id := str(app.get("view_id") or "").strip()):
                        raise ValueError("this app attachment row has no view_id")
                    record = self._view("get", {**args, "id": view_id}, binding)
                    if args["on_event"] is not None:
                        recorder = self.live_view(view_id)
                        relay = _EventRelay(args["on_event"], {})
                        with recorder._condition:
                            recorder._observers.append(listener(relay))
                            record.update(
                                _event_relay=relay,
                                _is_pushed=True,
                                events_cursor=recorder._cursor,
                            )
                    return record
                if app.get("placement") != "attachment":
                    raise TypeError(
                        "an app declaration needs placement 'attachment'; use ui.app"
                    )
                spec = dict(app)
                if on_reload is not None:
                    if not str(spec.get("key") or "").strip():
                        raise ValueError("on_reload needs an app with a key")
                    from blockether.vis._symbols import _app_hook_ref

                    _app_hook_ref("on_reload", on_reload)
            else:
                spec = {
                    **args["options"],
                    "title": args["title"],
                    "nodes": args["nodes"],
                    "placement": args["placement"],
                }
                if args["key"] is not None:
                    spec["key"] = args["key"]
            global_view = spec["placement"] == "global" or spec.get("scope") == "global"
            session = None if global_view else _binding.session_id(binding, session)
            flush_ms = spec.pop("flush_ms", None)
            if spec["placement"] == "session":
                spec["placement"] = "panel"
            elif spec["placement"] == "global":
                spec.update(placement="attachment", scope="global")
            spec["nodes"], validators = _strip_validators(spec["nodes"])
            relay = _EventRelay(args["on_event"], validators)
            listen = listener(relay)

            with self._lock:
                self._check_open()
                owner = _binding.owner(binding)
                key = spec.setdefault("key", uuid.uuid4().hex)
                ident = owner, session, spec["placement"], key
                recorder = self._view_keys.get(ident)
                if (
                    recorder is None
                    or recorder._ended
                    or spec["placement"] != "attachment"
                ):
                    recorder = LiveRecorder(view_id=uuid.uuid4().hex, extension=owner)
                    recorder._session = session
                    recorder._view_scope = "global" if global_view else "session"
                    opened = self._open_local_view(recorder, spec, validators, listen)
                    self._views[recorder.view_id] = recorder
                    if spec["placement"] == "attachment":
                        self._view_keys[ident] = recorder
                else:
                    opened = self._open_local_view(recorder, spec, validators, listen)
                if spec["placement"] == "attachment":
                    if on_reload is None:
                        self._reload_hooks.pop(recorder.view_id, None)
                    else:
                        self._reload_hooks[recorder.view_id] = (on_reload, binding)
            return {
                **opened,
                **self._view_info(recorder),
                "_event_relay": relay,
                "_is_pushed": True,
                "_flush_ms": flush_ms,
            }

        with self._lock:
            self._check_open()
            if op == "list":
                return [
                    self._view_info(recorder)
                    for recorder in self._views.values()
                    if recorder._view_scope == args["scope"]
                    and (
                        recorder._view_scope == "global" or recorder._session == session
                    )
                    and (args["archived"] or not recorder._archived)
                    and (
                        args["placement"] is None
                        or self._view_info(recorder)["placement"] == args["placement"]
                    )
                ]
            view_id = args["id"] if op == "get" else args["self"]["id"]
            recorder = self._views[view_id]
        if op == "get":
            if recorder._view_scope != "global" and recorder._session != session:
                raise KeyError(view_id)
            return self._view_info(recorder)
        if op == "action":
            return recorder._operator(args["action"])
        if op in {"reply", "set_status", "archive"}:
            return recorder._app_operation(op, args)
        envelope = {"op": op, "view_id": view_id}
        if op in {
            "update",
            "flush",
            "log",
            "add",
            "drop",
            "set_shortcuts",
            "set_agent_note",
        }:
            envelope["op"] = "patch"
            if "ops" in args:
                envelope["patch"] = {"ops": args["ops"]}
            else:
                envelope["nodes"] = args["nodes"]
            if "validators" in args:
                envelope["validators"] = args["validators"]
        elif op in {"state", "values", "submissions", "submission", "thread"}:
            envelope["op"] = "state"
        elif op == "_watch":
            envelope.update(
                op="watch", after=args["after"], after_seq=args["after_seq"]
            )
        elif op in {"_watch_result", "_unwatch"}:
            envelope.update(
                op="watch_result" if op == "_watch_result" else "unwatch",
                watch_id=args["watch_id"],
            )
            if op == "_watch_result":
                envelope["timeout_ms"] = args["wait_ms"]
        elif op in {"events", "changed", "run"}:
            envelope.update(
                op="events",
                after=args.get("after", 0),
                timeout_ms=args.get("wait_ms", 0),
                public_only=True,
            )
            if "after_seq" in args:
                envelope["after_seq"] = args["after_seq"]
        elif op == "_validated":
            envelope.update(
                op="validated", request_id=args["request_id"], errors=args["errors"]
            )
        elif op == "close":
            envelope["ending"] = {
                k: v for k, v in args.items() if k != "self" and v is not None
            }
        else:
            raise errors.NotSupported(f"View.{op} has no local implementation")
        return json.loads(recorder.live(_json_text(envelope)))

    @staticmethod
    def _open_local_view(
        recorder: LiveRecorder,
        spec: dict[str, Any],
        validators: Mapping[str, Any],
        listen: _WireListener,
    ) -> dict[str, Any]:
        return json.loads(
            recorder.live(
                _json_text(
                    {
                        "op": "open",
                        "view": spec,
                        "validators": list(validators),
                        "adopt": True,
                    }
                ),
                listen,
            )
        )

    @staticmethod
    def _view_info(recorder: LiveRecorder) -> dict[str, Any]:
        with recorder._condition:
            view = recorder._copy(recorder._open_view())
            placement = (
                "global"
                if recorder._view_scope == "global"
                else ("session" if view["placement"] == "panel" else view["placement"])
            )
            return {
                **view,
                "id": recorder.view_id,
                "session_id": recorder._session,
                "placement": placement,
                "is_open": not recorder._ended,
                "is_archived": recorder._archived,
                "result": recorder._result,
            }

    def _attachment(self, op: str, args: Args, binding: Binding) -> Any:
        if op in ("publish", "upload"):
            if op == "publish":
                _binding.call(binding)
            session_id = args.get("session") or _binding.session_id(binding)
            value = args["source"] if op == "publish" else args["content"]
            if isinstance(value, (str, os.PathLike)):
                value = Path(value).read_bytes()
            attachment_id = uuid.uuid4().hex
            filename = args.get("filename") or attachment_id
            row = {
                "id": attachment_id,
                "filename": filename,
                "name": filename,
                "session_id": session_id,
                "media_type": args.get("media_type"),
                "kind": args.get("kind"),
                "label": args.get("label"),
                "audience": args.get("audience"),
            }
            self._attachments[attachment_id] = {"row": row, "content": bytes(value)}
            return _json(row)
        if op == "list":
            return [
                _json(item["row"])
                for item in self._attachments.values()
                if item["row"]["session_id"] == args["session"]
                and (args["name"] is None or item["row"]["name"] == args["name"])
            ]
        attachment_id = args["target"] if op == "get" else args["self"]["id"]
        item = self._attachments[attachment_id]
        if op == "get" and args["session"] != item["row"]["session_id"]:
            raise KeyError(attachment_id)
        return item["content"] if op == "read" else _json(item["row"])

    def _poll_shells(
        self, requests: Sequence[_ShellWait]
    ) -> list[dict[str, Any] | Exception | None]:
        results = []
        with self._lock:
            for request, binding, _ in requests:
                try:
                    results.append(self.call("Bash.poll", request, binding))
                except Exception as error:
                    results.append(error)
        return results

    def call(self, op: str, args: Args, binding: Binding) -> Any:
        """Run one operation against test data."""
        if op == "Bash.wait":
            return self._wait_shell(args)
        if op == "tools.call":
            with self._lock:
                self._check_open()
                fn = self._tools[args["name"]]
            result = _records.invoke(fn, args["args"], args["kwargs"])
            if asyncio.iscoroutine(result):
                result.close()
                raise errors.WrongClient("use blockether.vis.aio for an async tool")
            return _records.callback_result(result, fixture=True)
        domain, _, name = op.partition(".")
        if domain == "View":
            return self._view(name, args, binding)
        with self._lock:
            self._check_open()
            if domain == "fs":
                return self._fs(name, args, args["session"])
            if domain == "state":
                return self._state_call(name, args, binding)
            if domain == "notify":
                scope = args["scope"] or ("session" if binding.session_id else "global")
                session = _event_session({"scope": scope}, binding)
                notice = {
                    **args,
                    "text": str(args["text"]),
                    "owner": _binding.owner(binding),
                    "session": session,
                    "scope": scope,
                    "level": name,
                }
                if notice_id := args["notice_id"]:
                    for index, prev in enumerate(self.notifications):
                        if (prev["notice_id"], prev["owner"], prev["session"]) == (
                            notice_id,
                            notice["owner"],
                            session,
                        ):
                            self.notifications[index] = notice
                            return None
                self.notifications.append(notice)
                return None
            if op == "events.publish":
                return self._publish(args, binding)
            if op == "hitl.ask":
                _binding.session_id(binding)
                _check_form_nodes(args["nodes"])
                reply = (
                    self._answers.popleft()
                    if self._answers
                    else {"is_submitted": False, "reason": "cancelled", "values": {}}
                )
                return dict(reply, request_id=uuid.uuid4().hex)
            if op == "hitl.pending":
                return []
            if op == "secrets.reveal":
                return self._secrets.get(args["handle"])
            if op == "secrets.forget":
                return self._secrets.pop(args["handle"], None) is not None
            if domain == "Session":
                return self._session(name, args, binding)
            if domain == "Bash":
                return self._shell(op, args, binding)
            if domain == "Attachment":
                return self._attachment(name, args, binding)
            if op == "activity.publish":
                _binding.call(binding)
                self.activities.append(_json(args["activity"].to_wire()))
                return True
            if op == "Group.council":
                return {"id": args["self"]["id"], "group_id": args["self"]["id"]}
            if op == "Setting.get":
                return args["self"].get("default")
            return self._local(op, args, binding)

    async def acall(self, op: str, args: Args, binding: Binding) -> Any:
        """Run a local operation without blocking the event loop."""
        if op == "tools.call":
            import inspect

            with self._lock:
                self._check_open()
                fn = self._tools[args["name"]]
            result = await asyncio.to_thread(
                _records.invoke, fn, args["args"], args["kwargs"]
            )
            return _records.callback_result(
                await result if inspect.isawaitable(result) else result, fixture=True
            )
        if op == "Bash.wait":
            return await self._await_shell(args, binding)
        if op in {"View.open", "View.attach"}:
            args = {**args, "_loop": asyncio.get_running_loop()}
        return await asyncio.to_thread(self.call, op, args, binding)

    async def _poll_shell_waits(
        self,
        loop: asyncio.AbstractEventLoop,
        pending: dict[tuple[str, int], _ShellWait],
    ) -> None:
        try:
            while pending:
                batch = tuple(pending.items())
                results = await asyncio.to_thread(
                    self._poll_shells, [wait for _, wait in batch]
                )
                for (key, wait), raw in zip(batch, results, strict=True):
                    if raw is None:
                        continue
                    del pending[key]
                    if isinstance(raw, Exception):
                        wait.result.set_exception(raw)
                    else:
                        wait.result.set_result(raw)
                if pending:
                    await asyncio.sleep(0.01)
        except Exception as error:
            for wait in pending.values():
                wait.result.set_exception(error)
        finally:
            with self._lock:
                del self._shell_waits[loop]
            for wait in pending.values():
                if not wait.result.done():
                    wait.result.cancel()

    async def _await_shell(self, args: Args, binding: Binding) -> dict[str, Any]:
        loop = asyncio.get_running_loop()
        with self._lock:
            self._check_open()
            shell_id = args["self"]["id"]
            record = self._shells.get(shell_id)
            key = shell_id, id(record)
            pending = self._shell_waits.get(loop)
            if pending is None:
                pending = self._shell_waits[loop] = {}
                loop.create_task(self._poll_shell_waits(loop, pending))
            wait = pending.get(key)
            if wait is None:
                result = loop.create_future()
                # A process can finish after all its waiters have timed out.
                result.add_done_callback(
                    lambda f: None if f.cancelled() else f.exception()
                )
                wait = pending[key] = _ShellWait(
                    {**args, "_record": record}, binding, result
                )
        try:
            return await asyncio.wait_for(asyncio.shield(wait.result), args["timeout"])
        except TimeoutError as error:
            raise errors.VisTimeout("timed out waiting for the local shell") from error

    def _local(self, op: str, args: Args, binding: Binding) -> Any:
        if op in ("context.workspace_root", "context.project_root"):
            return (
                self.root
                if binding.session_id is None
                else self._workspace(binding.session_id)
            )
        if op == "context.workspace_files":
            root = self._local("context.workspace_root", {}, binding)
            return sorted(p.relative_to(root) for p in root.rglob("*") if p.is_file())
        if op == "context.env":
            return os.getenv(args["name"], args["default"])
        if op == "context.provider":
            return (binding.call or {}).get("provider")
        if op == "context.is_detached":
            return bool(_binding.call(binding).get("is_detached"))
        if op == "context.call_env":
            return dict(_binding.call(binding).get("env") or {})
        if op == "context.run_in_thread":
            from blockether.vis.context import run_in_thread

            return run_in_thread(args["fn"], *args["args"])
        if op == "python.environment":
            return "project"
        if op == "python.dependency_sync":
            return "auto"
        if op == "python.runtime":
            import sys

            launcher = shutil.which("vis-agent")
            return {
                "launcher": [launcher] if launcher else [],
                "python_executable": sys.executable,
                "uv_executable": shutil.which("uv"),
                "shared_packages": self.root / "python",
            }
        if op == "tools.get":
            return args["name"]
        if op == "secrets.write_file":
            from blockether.vis.secrets import _write_private_file

            return _write_private_file(args["path"], args["text"])
        if op.startswith("hooks."):
            _binding.call(binding)
            from blockether.vis import hooks

            return getattr(hooks, "_" + op.split(".", 1)[1])(**args)
        if op.startswith("slash."):
            _binding.call(binding)
            from blockether.vis.slash import _result

            return _result("ok" if op == "slash.ok" else "error", **args)
        raise errors.NotSupported(f"{op} has no local implementation")


def _event_session(args: Args, binding: Binding) -> str | None:
    scope = args["scope"]
    if scope == "global":
        return None
    if scope == "session":
        return _binding.session_id(binding)
    raise ValueError("scope must be 'global' or 'session'")


def _event_name(kind: str, name: str) -> None:
    import re

    schema = _contracts.definition("gateway", f"bus_{kind}")
    if (
        not isinstance(name, str)
        or len(name) > schema["maxLength"]
        or not re.fullmatch(schema["pattern"], name)
    ):
        raise ValueError(f"invalid event {kind}: {name!r}")


def _matches(pattern: str, topic: str) -> bool:
    words, parts = pattern.split("."), topic.split(".")
    for index, token in enumerate(words):
        if token == "#":
            return True
        if index >= len(parts) or token not in ("*", parts[index]):
            return False
    return len(parts) == len(words)


def _check_form_nodes(nodes: Sequence[Mapping[str, Any]], path: str = "/nodes") -> None:
    for i, node in enumerate(nodes):
        at = f"{path}/{i}"
        kind = node.get("type")
        if complaint := _contracts.form_kind_error(kind, f"{at}/type"):
            raise ValueError(f"vis.hitl.ask() does not take {kind} nodes: {complaint}")
        if children := node.get("children"):
            _check_form_nodes(children, f"{at}/children")


_WireListener = Callable[[dict[str, Any]], None]


def _log_text(text: object) -> str:
    """Make terminal controls visible without interpreting or deleting log text."""
    from blockether.vis import _contracts

    return _contracts.log_text(text)


def _input_types() -> set[str]:
    """The type of each input component. The view schema owns the list."""
    from blockether.vis import _contracts

    return _contracts.input_types()


def _board_moved(
    issues: Mapping[str, dict[str, Any]], issue_id: str, column: str, index: int
) -> list[dict[str, Any]]:
    """The issues that change when `issue_id` goes to place `index` of `column`, as
    the host moves it: each issue of that column gets its place as its rank."""
    if issue_id not in issues:
        raise ValueError(f"the board has no issue {issue_id!r}")
    others = sorted(
        (
            one
            for one in issues.values()
            if one.get("column") == column and one["id"] != issue_id
        ),
        key=lambda one: one.get("rank", 0),
    )
    at = min(max(index, 0), len(others))
    order = others[:at] + [dict(issues[issue_id], column=column)] + others[at:]
    ranked = [dict(one, rank=rank) for rank, one in enumerate(order)]
    return [one for one in ranked if one != issues[one["id"]]]


def _view_watch_batch(
    envelope: dict[str, Any], read: Callable[[dict[str, JSONValue]], dict[str, Any]]
) -> _gateway_types.ViewWatchAwaitBatchReply:
    from blockether.vis._contracts import validate

    [requests] = validate("view", "watch_await_batch_request", envelope)["args"]
    replies: _gateway_types.ViewWatchAwaitBatchReply = []
    for watch_id, options in requests:
        try:
            answer = read(
                {
                    "op": "watch_result",
                    "watch_id": watch_id,
                    "view_id": options["view_id"],
                    "timeout_ms": 0,
                }
            )
        except RuntimeError as error:
            replies.append({"state": "failed", "error": str(error)})
        else:
            replies.append(
                {
                    "state": "done",
                    "value": cast(
                        "_gateway_types.ViewWatchAwaitBatchReplyVariantItem2Value",
                        answer,
                    ),
                }
                if answer
                else {"state": "running"}
            )
    return replies


class _LocalLiveWatches:
    """Readiness for hosts whose view is already in this Python process."""

    def __init__(
        self,
        condition: threading.Condition,
        readiness: Callable[[int, int], _ViewReadiness | None],
        closed_result: Callable[[], dict[str, JSONValue] | str | None],
    ) -> None:
        self._condition = condition
        self._readiness = readiness
        self._closed_result = closed_result
        self._watches = {}
        self._next_id = 0

    def call(self, envelope: Mapping[str, Any]) -> dict[str, Any]:
        op = envelope["op"]
        if op == "watch":
            baseline = (envelope["after_seq"], envelope["after"])
            if readiness := self._readiness(*baseline):
                return self._reply(readiness)
            self._next_id += 1
            watch_id = str(self._next_id)
            self._watches[watch_id] = (baseline, None)
            return {"watch_id": watch_id}
        watch_id = envelope["watch_id"]
        if op == "unwatch":
            self._watches.pop(watch_id, None)
            self._condition.notify_all()
            return {"readiness": "cancelled"}

        def ready() -> dict[str, JSONValue] | None:
            return self._watches.get(watch_id, ((), {"readiness": "closed"}))[1]

        if result := self._condition.wait_for(ready, envelope["timeout_ms"] / 1000):
            self._watches.pop(watch_id, None)
            return result
        return {}

    def _reply(self, ready: _ViewReadiness) -> dict[str, JSONValue]:
        answer: dict[str, JSONValue] = {"readiness": ready}
        if ready == "closed":
            answer["result"] = self._closed_result()
        return answer

    def notify(self, *, closed: bool = False) -> None:
        for watch_id, (baseline, result) in self._watches.items():
            if result is None:
                ready = "closed" if closed else self._readiness(*baseline)
                if ready:
                    self._watches[watch_id] = (baseline, self._reply(ready))
        self._condition.notify_all()


_ViewReadiness = Literal["changed", "event", "closed"]


class _DeliveringLock:
    """A reentrant lock that calls `on_free` each time its owner frees it fully.

    The recorder gives listener events there, outside its lock: a listener can take
    the app's own lock, which a producer thread holds while it waits for this lock.
    """

    def __init__(self, on_free: Callable[[], None]) -> None:
        import threading

        self._lock = threading.RLock()
        self._depth = 0
        self._on_free = on_free

    def acquire(self, blocking: bool = True, timeout: float = -1) -> bool:
        if self._lock.acquire(blocking, timeout):
            self._depth += 1
            return True
        return False

    __enter__ = acquire

    def release(self) -> None:
        self._depth -= 1
        is_free = self._depth == 0
        self._lock.release()
        if is_free:
            self._on_free()

    def __exit__(
        self,
        kind: type[BaseException] | None,
        error: BaseException | None,
        traceback: TracebackType | None,
    ) -> Literal[False]:
        try:
            self.release()
        except Exception as listener_error:
            if error is None:
                raise
            # The error of the `with` body goes on; the listener error is a note on it.
            error.add_note(f"a live listener also failed: {listener_error!r}")
        return False

    def locked(self) -> bool:
        return self._depth > 0

    def _is_owned(self) -> bool:
        return self._lock._is_owned()  # type: ignore[attr-defined]

    def _release_save(self) -> tuple[int, tuple[int, int]]:
        depth, self._depth = self._depth, 0
        return depth, self._lock._release_save()  # type: ignore[attr-defined]

    def _acquire_restore(self, saved: tuple[int, tuple[int, int]]) -> None:
        depth, inner = saved
        self._lock._acquire_restore(inner)  # type: ignore[attr-defined]
        self._depth = depth


_CopiedJSON = TypeVar("_CopiedJSON", bound="JSONValue")


class _RecordedPatch(TypedDict, total=False):
    ops: list[dict[str, JSONValue]]


class _RecordedEnvelope(TypedDict, total=False):
    op: str
    patch: _RecordedPatch


class LiveRecorder:
    """An isolated in-memory live host for testing any extension live view.

    ``live`` records only envelopes emitted by the extension. ``host_live`` and
    the ``select``/``close`` helpers simulate surface or human actions against the
    same materialized view without publishing fixture data into a Vis session.

    The recorder is strict: it checks each opened view and each patched view with
    the check that Vis uses. A fault of the whole view, or a patch that breaks a
    node, raises RuntimeError, as Vis does. A node fault in an opened view, which
    Vis shows as an error card, raises AssertionError, so a test fails there. ``view_json()`` gives the current view
    as JSON for ``python -m blockether.vis.live_check``. ``extension`` names the
    extension that owns the view: Vis writes it as the author of each message of the
    owner. Without it the author is the agent, as in Vis.
    """

    # How long a submit waits for the owner to judge its inputs, as in Vis.
    _validate_wait_s = 5.0

    def __init__(
        self,
        inner: Any = None,
        view_id: object = "test-live-view",
        extension: str | None = None,
    ) -> None:
        import threading

        from blockether.vis import _contracts

        # Listener events wait in the outbox of the thread that made them until that
        # thread frees the lock, so each event reaches the listener on its own thread.
        self._outbox = threading.local()
        self._condition = threading.Condition(_DeliveringLock(self._deliver))  # type: ignore[arg-type]
        self._change_watches = _LocalLiveWatches(
            self._condition, self._ready, lambda: self._result
        )
        self._inner = inner
        # Vis writes the owner extension, or the agent, on each message of the owner.
        self._author = _contracts.owner_author(extension)
        self.said: list[_RecordedEnvelope] = []
        self.view_id: str = str(view_id)
        self._view = None
        self._result = None
        self._ended = False
        self._archived = False
        self._session: str | None = None
        self._view_scope = "session"
        self._seq = 0
        self._events = []
        self._cursor = 0
        self._listener = None
        self._observers: list[_WireListener] = []

    def __getattr__(self, name: str) -> Any:
        return getattr(self._inner, name)

    @staticmethod
    def _copy(value: _CopiedJSON) -> _CopiedJSON:
        import json

        return json.loads(json.dumps(value))

    @staticmethod
    def _nodes(nodes: Iterable[dict[str, Any]] | None) -> Iterator[dict[str, Any]]:
        for node in nodes or []:
            yield node
            yield from LiveRecorder._nodes(node.get("children"))

    @staticmethod
    def _check_faults(view: object, *, is_patch: bool) -> None:
        """Raise as Vis for a view fault or a patch fault; fail the test for a node fault."""
        from blockether.vis import _contracts

        faults = _contracts.live_view_faults(view, is_declaration=not is_patch)
        if faults.view or (is_patch and faults.nodes):
            # Vis raises VisToolError, a RuntimeError, so the recorder does too.
            prefix = _contracts.PATCH_REFUSAL if is_patch else _contracts.VIEW_REFUSAL
            raise RuntimeError(prefix + "; ".join(faults.lines()))
        if faults.nodes:
            raise AssertionError(
                "Vis shows these nodes as error cards:\n"
                + "\n".join(faults.nodes.values())
            )

    def view_json(self) -> str:
        """The current view as JSON text, for example to save it for `live_check`."""
        import json

        return json.dumps(self._open_view(), indent=2, sort_keys=True)

    def _open_view(self) -> dict[str, Any]:
        """Return the materialized view; a test must open one first."""
        if self._view is None:
            raise AssertionError("no test live view is open")
        return self._view

    def node(self, node_id: str) -> dict[str, Any]:
        """Return one materialized node by id, at any depth."""
        return next(
            node
            for node in self._nodes(self._open_view().get("nodes"))
            if node.get("id") == node_id
        )

    def _materialize(self, view: dict[str, Any]) -> dict[str, Any]:
        from blockether.vis import _contracts

        view = self._copy(view)
        # The schema owns the defaults; the recorder adds only what the host writes.
        view["nodes"] = [_contracts.fill_live_node(n) for n in view.get("nodes") or []]
        for node in self._nodes(view.get("nodes")):
            _contracts.normalize_canvas_ids(node)
            _contracts.stamp_live_threads(node, int(time.time() * 1000), self._author)
            kind = node.get("type")
            if kind == "log":
                node["lines"] = [_log_text(line) for line in node.get("lines", [])]
                node["total_lines"] = len(node["lines"])
            elif kind == "image":
                self._check_image(node)
            elif kind == "button":
                complaint = _contracts.button_variant_error(node.get("variant"))
                if complaint:
                    # Vis raises VisToolError, a RuntimeError, so the recorder does too.
                    raise RuntimeError(f"button {node.get('id')} - {complaint}")
                node["clicks"] = 0
            elif kind == "card" and node.get("is_selectable"):
                node["clicks"] = 0
            elif kind in _contracts.input_types():
                node["is_secret"] = kind in _contracts.secret_input_types()
            elif kind == "scene":
                complaint = _contracts.scene_node(node)
                if complaint:
                    raise AssertionError(complaint)
            elif kind == "timeline":
                self._check_lanes(node)
        return view

    @staticmethod
    def _check_image(node: dict[str, Any]) -> None:
        # As the engine: the schema, then each picture, which takes its header size.
        # Vis raises VisToolError, a RuntimeError, so the recorder does too.
        from blockether.vis import _contracts

        found = _contracts.problems("view", "component", node)
        try:
            if found:
                raise ValueError(" ".join(found))
            node.update(_contracts.read_picture(node))
            if node.get("before") is not None:
                node["before"] = _contracts.read_picture(node["before"])
        except ValueError as error:
            raise RuntimeError(f"image {node.get('id')}: {error}") from None

    def _check_pictures(self) -> None:
        from blockether.vis import _contracts

        nodes = cast("list[dict[str, Any]]", self._open_view().get("nodes"))
        complaint = _contracts.picture_budget_error(
            nodes
        ) or _contracts.media_budget_error(nodes)
        if complaint:
            raise RuntimeError(complaint)

    @staticmethod
    def _check_lanes(node: dict[str, Any]) -> None:
        from blockether.vis import _contracts

        # Vis raises VisToolError, a RuntimeError, so the recorder does too.
        try:
            node["lanes"] = _contracts.checked_lanes(node.get("lanes") or [])
        except ValueError as error:
            raise RuntimeError(f"timeline {node.get('id')}: {error}") from None

    def picture(self) -> dict[str, Any]:
        """Return the terminal, layout-free picture surfaces and the model read."""
        from blockether.vis import _contracts

        picture = self._copy(cast("dict[str, Any]", self._view))
        picture.pop("seq", None)
        leaves = []
        for node in self._nodes(picture.get("nodes")):
            if _contracts.is_layout(node.get("type")):
                continue
            node.pop("selected_ids", None)
            node.pop("is_selectable", None)
            leaves.append(node)
        picture["nodes"] = leaves
        return picture

    def _ready(self, after_seq: int, after: int) -> _ViewReadiness | None:
        if self._ended:
            return "closed"
        if any(e["seq"] > after and e["type"] != "validate" for e in self._events):
            return "event"
        if self._seq > after_seq:
            return "changed"
        return None

    def host_live(self, envelope_json: str) -> str:
        """Apply an envelope without recording it as extension output."""
        import json

        envelope = json.loads(envelope_json)
        op = envelope.get("op")
        with self._condition:
            if op == "_task_await_batch":
                return json.dumps(
                    _view_watch_batch(envelope, self._change_watches.call)
                )
            if op in {"watch", "watch_result", "unwatch"}:
                return json.dumps(self._change_watches.call(envelope))
            if op == "events" and envelope.get("timeout_ms", 0) > 0:
                after = envelope.get("after", 0)
                self._condition.wait_for(
                    lambda: (
                        self._ended
                        or self._cursor > after
                        or self._seq != envelope.get("after_seq", self._seq)
                    ),
                    timeout=envelope["timeout_ms"] / 1000,
                )
            if op == "open":
                self._change_watches.notify(closed=True)
            answer = self._dispatch_live(envelope)
            if op in {"patch", "close", "validated"}:
                self._change_watches.notify()
            return answer

    def _operator(self, raw: Any) -> dict[str, Any]:
        action: dict[str, Any] = {"action": raw} if isinstance(raw, str) else dict(raw)
        _contracts.validate("view", "operator_action", action)
        kind: str = action.pop("action")
        base = {"view_id": self.view_id, "action": kind}
        with self._condition:
            if self._ended:
                return {**base, "is_accepted": False, "reason": "closed"}
            app = self._open_view()["placement"] == "attachment"
            if kind == "interrupt" and not app:
                self.close(note=action.get("note"), is_from_human=True)
                return {**base, "is_accepted": True}
            if app and self._listener is None and kind not in {"submit", "draft"}:
                return {**base, "is_accepted": False, "reason": "disconnected"}
            if kind == "connect" and app:
                return {**base, "is_accepted": True}
            handler = {
                "activate": self.activate,
                "change": self.change,
                "select": self.select,
                "move": self.move,
                "edit": self.edit,
                "shortcut": self.press_shortcut if app else None,
                "submit": self.submit,
                "draft": self._draft if app else None,
            }.get(kind)
            if handler is None:
                return {**base, "is_accepted": False, "reason": "unsupported"}
            if kind == "select":
                action["selected_ids"] = action.pop("item_ids")
            if kind == "submit" and app:
                result = self._submit_app(**action)
            else:
                result = handler(**action)
            return {**base, "is_accepted": result.get("is_open", True), **result}

    def _draft(
        self,
        node_id: str,
        body: str,
        thread_id: str | None = None,
        item_id: str | None = None,
        **fields: Any,
    ) -> dict[str, Any]:
        node = self.node(node_id)
        thread = self._app_thread(node, thread_id, item_id, fields.get("anchor"))
        thread["draft"] = body
        self._seq += 1
        self._open_view()["seq"] = self._seq
        self._event("draft", node_id, thread_id=thread["id"], item_id=item_id)
        return {"is_accepted": True, "node_id": node_id, "seq": self._seq}

    def _submit_app(
        self,
        values: Mapping[str, Any],
        node_id: str | None = None,
        idempotency_key: str | None = None,
        **fields: Any,
    ) -> dict[str, Any]:
        view = self._open_view()
        receipts = view.setdefault("submissions", [])
        token = idempotency_key or uuid.uuid4().hex
        for receipt in receipts:
            if receipt["idempotency_key"] == token:
                return {"is_accepted": True, "submission": self._copy(receipt)}
        if node_id is not None:
            return self.submit(node_id, values, idempotency_key=token)
        judged = self._declared.intersection(values)
        if judged and (errors := self._ask_owner("", judged, dict(values))):
            return {"is_accepted": False, "reason": "invalid", "errors": errors}
        return self._record_submission(node_id, values, token)

    def _record_submission(
        self, node_id: str | None, values: Mapping[str, Any], token: str
    ) -> dict[str, Any]:
        receipts = self._open_view().setdefault("submissions", [])
        for receipt in receipts:
            if receipt["idempotency_key"] == token:
                return {"is_accepted": True, "submission": self._copy(receipt)}
        now = time.time_ns() // 1_000_000
        receipt = {
            "id": uuid.uuid4().hex,
            "idempotency_key": token,
            "status": "accepted",
            "created_at": now,
            "updated_at": now,
            "values": [
                {"node_id": key, "value": value}
                for key, value in values.items()
                if not self.node(key).get("is_secret")
            ],
            "comments": [],
        }
        if node_id is not None:
            receipt["node_id"] = node_id
        _contracts.validate("view", "submission", receipt)
        receipts.append(self._copy(receipt))
        self._seq += 1
        self._open_view()["seq"] = self._seq
        self._event(
            "submit",
            node_id or "",
            values=dict(values),
            submission_id=receipt["id"],
            comments=[],
        )
        return {"is_accepted": True, "submission": receipt, "seq": self._seq}

    @staticmethod
    def _app_thread(
        node: dict[str, Any], thread_id: str | None, item_id: str | None, anchor: Any
    ) -> dict[str, Any]:
        if node["type"] == "thread" and thread_id in (None, node["id"]):
            return node
        if node["type"] in {"diff", "canvas"}:
            threads = node.setdefault("threads", [])
            for thread in threads:
                if thread["id"] == (thread_id or item_id):
                    return thread
            if thread_id is None and (anchor is not None or item_id is not None):
                thread = {"id": item_id or uuid.uuid4().hex, "messages": []}
                if item_id is not None:
                    thread["item_id"] = item_id
                if anchor is not None:
                    thread["anchor"] = anchor
                threads.append(thread)
                return thread
        raise KeyError(thread_id or node["id"])

    @staticmethod
    def _receipt(view: dict[str, Any], submission_id: str) -> dict[str, Any]:
        for receipt in view.get("submissions", []):
            if receipt["id"] == submission_id:
                return receipt
        raise KeyError(submission_id)

    @staticmethod
    def _advance(receipt: dict[str, Any], status: str, note: str | None = None) -> None:
        stages = _contracts.definition("view", "submission_status")["enum"]
        old = receipt["status"]
        if old not in {"answered", "failed"} and stages.index(status) > stages.index(
            old
        ):
            receipt.update(status=status, updated_at=time.time_ns() // 1_000_000)
            if note is not None:
                receipt["note"] = note
            _contracts.validate("view", "submission", receipt)

    def _app_operation(self, op: str, args: Args) -> dict[str, Any]:
        with self._condition:
            view = self._open_view()
            if view["placement"] != "attachment":
                raise errors.VisError(f"View.{op} needs an app")
            if op == "archive":
                self.close(reason="completed", summary="The owner archived the app.")
                self._archived = True
                return {
                    "view_id": self.view_id,
                    "is_open": False,
                    "is_closed": True,
                    "is_archived": True,
                    "result": self._result,
                }
            if self._ended:
                return {
                    "view_id": self.view_id,
                    "is_open": False,
                    "result": self._result,
                }
            candidate = self._copy(view)
            answer = {"view_id": self.view_id, "is_open": True}
            if op == "set_status":
                receipt = self._receipt(candidate, args["submission_id"])
                self._advance(receipt, args["status"], args["note"])
                answer["submission"] = receipt
            else:
                node = next(
                    node
                    for node in self._nodes(candidate["nodes"])
                    if node["id"] == args["node_id"]
                )
                thread = self._app_thread(
                    node, args["thread_id"], args["item_id"], args["anchor"]
                )
                message = {
                    "id": uuid.uuid4().hex,
                    "body": args["body"],
                    "author": self._author,
                    "created_at": time.time_ns() // 1_000_000,
                }
                if submission_id := args["submission_id"]:
                    message["submission_id"] = submission_id
                    receipt = self._receipt(candidate, submission_id)
                    self._advance(receipt, "answered")
                    answer["submission"] = receipt
                thread.setdefault("messages", []).append(message)
                answer.update(
                    node_id=node["id"], thread_id=thread["id"], message_id=message["id"]
                )
            self._check_faults(candidate, is_patch=True)
            if candidate != view:
                self._seq += 1
                candidate["seq"] = self._seq
                self._view = candidate
                self._change_watches.notify()
            return self._copy({**answer, "seq": self._seq})

    def _dispatch_live(self, envelope: dict[str, Any]) -> str:
        import json

        action = envelope.get("op")
        if action == "open":
            self._check_faults(envelope.get("view"), is_patch=False)
            spec = envelope["view"]
            if envelope.get("adopt") and self._view is not None and not self._ended:
                candidate = dict(self._view)
                for name in (
                    "title",
                    "description",
                    "shortcuts",
                    "header",
                    "icon",
                    "settings_name",
                ):
                    if name in spec:
                        candidate[name] = spec[name]
                    else:
                        candidate.pop(name, None)
                if candidate != self._view:
                    self._check_faults(candidate, is_patch=True)
                    self._seq += 1
                    candidate["seq"] = self._seq
                    self._view = candidate
                    self._change_watches.notify()
            else:
                self._view = self._materialize(spec)
                self._check_pictures()
                self._verdicts = {}
                self._result = None
                self._ended = False
                self._seq = 0
                self._view["seq"] = self._seq
            self._declared = set(envelope.get("validators") or [])
            answer = {
                "view_id": self.view_id,
                "is_open": True,
                "view": self._view,
                "events_cursor": self._cursor,
            }
        elif self._ended:
            answer = {"view_id": self.view_id, "is_open": False, "result": self._result}
        elif action == "patch":
            from blockether.vis import _contracts

            candidate = self._copy(self._open_view())
            if "nodes" in envelope:
                candidate = {
                    **candidate,
                    "nodes": self._materialize({"nodes": envelope["nodes"]})["nodes"],
                }
                self._check_faults(candidate, is_patch=True)
            else:
                refusal = _contracts.live_patch_refusal(
                    envelope.get("patch"), self.view_id, self._seq
                )
                if refusal:
                    raise RuntimeError(refusal)
                # As the host does: a refused patch leaves the view as it was.
                try:
                    _contracts.apply_live_ops(
                        candidate,
                        envelope["patch"]["ops"],
                        kept=lambda spec: self._materialize({"nodes": [spec]})["nodes"][
                            0
                        ],
                        at=int(time.time() * 1000),
                        author=self._author,
                    )
                except ValueError as error:
                    # Vis raises VisToolError, a RuntimeError, so the recorder does too.
                    raise RuntimeError(str(error)) from None
            before, self._view = self._view, candidate
            try:
                self._check_pictures()
            except Exception:
                self._view = before
                raise
            if "validators" in envelope:
                self._declared = set(envelope["validators"] or [])
            # As the host does: a validator stays only while its input is in the view.
            self._declared &= {
                str(node.get("id") or node.get("name"))
                for node in self._nodes(self._open_view().get("nodes"))
            }
            self._seq += 1
            self._open_view()["seq"] = self._seq
            answer = {"view_id": self.view_id, "is_open": True, "seq": self._seq}
        elif action == "state":
            answer = {"view_id": self.view_id, "is_open": True, "view": self._view}
        elif action == "events":
            after = envelope.get("after", 0)
            answer = {
                "view_id": self.view_id,
                "is_open": True,
                "cursor": self._cursor,
                "seq": self._seq,
                "events": [
                    e
                    for e in self._events
                    if e["seq"] > after
                    and (not envelope.get("public_only") or e["type"] != "validate")
                ],
            }
        elif action == "validations":
            questions = [e for e in self._events if e["type"] == "validate"]
            self._events = [e for e in self._events if e["type"] != "validate"]
            answer = {"validations": questions}
        elif action == "validated":
            request_id = str(envelope.get("request_id") or "")
            is_waiting = (
                request_id in self._verdicts and self._verdicts[request_id] is None
            )
            if is_waiting:
                self._verdicts[request_id] = dict(envelope.get("errors") or {})
            answer = {
                "view_id": self.view_id,
                "is_open": True,
                "is_accepted": is_waiting,
            }
        elif action == "close":
            ending = envelope.get("ending") or {}
            reason = ending.get("reason") or "completed"
            verdict = {
                "view_id": self.view_id,
                "reason": reason,
                "is_completed": reason == "completed",
                "is_from_human": False,
                "view": self.picture(),
                "elided": [],
            }
            verdict.update(
                {
                    k: self._copy(v)
                    for k, v in ending.items()
                    if k not in verdict and k != "model_result"
                }
            )
            self._result = ending.get("model_result", verdict)
            self._ended = True
            self._observers.clear()
            answer = {"view_id": self.view_id, "is_open": False, "result": self._result}
        else:
            raise AssertionError(f"unsupported test live envelope: {envelope!r}")
        return json.dumps(answer)

    def live(self, envelope_json: str, listener: _WireListener | None = None) -> str:
        """Record and apply one envelope emitted by the extension.

        A `listener` gets each simulated event of a panel view, as the
        host gives it to `on_event` callbacks.
        """
        import json

        if listener is not None:
            self._listener = listener
        self.said.append(json.loads(envelope_json))
        return self.host_live(envelope_json)

    def activate(self, node_id: str) -> dict[str, Any]:
        """Simulate an accepted operator press and wake state() waiters."""

        with self._condition:
            node = self.node(node_id)
            is_card = node.get("type") == "card" and node.get("is_selectable")
            is_dialog = node.get("type") == "dialog" and node.get("is_open")
            if (
                self._result is not None
                or (node.get("type") != "button" and not is_card and not is_dialog)
                or node.get("is_disabled")
            ):
                raise AssertionError(
                    "only an enabled button, a selectable card or an open dialog "
                    "in an open view can be activated"
                )
            # The host counts the press, or closes the dialog, before a callback sees
            # it: the callback can repaint the view and remove this node.
            change = (
                {"is_open": False}
                if is_dialog
                else {"clicks": node.get("clicks", 0) + 1}
            )
            answer = self._patch_ops([{"op": "set", "node_id": node_id, **change}])
            self._event("activate", node_id)
        return answer

    def press_shortcut(self, key: str) -> dict[str, Any]:
        """Simulate a press of app shortcut `key`, as a surface sends it.

        An `action` shortcut queues a `shortcut` event with `action` and `key`. A
        `node_id` shortcut presses that button or selectable card and answers its
        `node_id`; a disabled button answers `reason` `disabled`. An unbound key
        answers `reason` `unbound`; a closed app answers `closed`.
        """
        with self._condition:
            if self._result is not None:
                return {"is_accepted": False, "reason": "closed", "key": key}
            bound = next(
                (
                    s
                    for s in self._open_view().get("shortcuts") or []
                    if s.get("key") == key
                ),
                None,
            )
            if bound is None:
                return {"is_accepted": False, "reason": "unbound", "key": key}
            if bound.get("node_id") is not None:
                node_id = bound["node_id"]
                if self.node(node_id).get("is_disabled"):
                    return {"is_accepted": False, "reason": "disabled", "key": key}
                self.activate(node_id)
                return {"is_accepted": True, "key": key, "node_id": node_id}
            self._cursor += 1
            event = {
                "type": "shortcut",
                "action": bound["action"],
                "key": key,
                "seq": self._cursor,
            }
            self._events.append(event)
            if self._listener is not None:
                self._queue(self._listener, self._copy(event))
            for observer in self._observers:
                self._queue(observer, self._copy(event))
            self._change_watches.notify()
            return {"is_accepted": True, "key": key, "shortcut": bound["action"]}

    def _ask_owner(
        self, node_id: str, judged: Set[str], values: dict[str, JSONValue]
    ) -> dict[str, str]:
        """Ask the owner to judge a submit, as the host does, and answer the errors.

        The owner hears the `validate` question through its listener. Without an
        answer the submit is refused, as the host refuses it after its wait.
        """
        request_id = f"test-validate-{len(self._verdicts) + 1}"
        self._verdicts[request_id] = None
        question = {
            "type": "validate",
            "request_id": request_id,
            "node_id": node_id,
            "values": self._copy(values),
        }
        placement = (self._view or {}).get("placement", "inline")
        if self._listener is not None and placement != "inline":
            # The owner hears the question outside the recorder lock, as the host
            # pushes it: the listener can take the app's own lock, which a producer
            # thread holds while it waits for this lock. Then the submit waits for
            # the answer as long as the host waits.
            self._queue(self._listener, self._copy(question))
            saved = self._condition._release_save()  # type: ignore[attr-defined]
            try:
                self._deliver()
            finally:
                self._condition._acquire_restore(saved)  # type: ignore[attr-defined]
            self._condition.wait_for(
                lambda: self._verdicts.get(request_id) is not None,
                timeout=self._validate_wait_s,
            )
        errors = self._verdicts.pop(request_id, None)
        if errors is None:
            return {node_id: "The app did not answer. Try again."}
        return {k: v for k, v in errors.items() if k in judged and isinstance(v, str)}

    def _event(self, kind: str, node_id: object, **payload: object) -> None:
        with self._condition:
            self._cursor += 1
            event = {
                "type": kind,
                "node_id": str(node_id),
                "seq": self._cursor,
                **payload,
            }
            self._events.append(event)
            placement = (self._view or {}).get("placement", "inline")
            if self._listener is not None and placement != "inline":
                self._queue(self._listener, self._copy(event))
            for observer in self._observers:
                self._queue(observer, self._copy(event))
            self._change_watches.notify()

    def _queue(self, listener: _WireListener, event: dict[str, Any]) -> None:
        """Keep `event` for `listener` in the outbox of this thread."""
        items = getattr(self._outbox, "items", None)
        if items is None:
            items = self._outbox.items = []
        items.append((listener, event))

    def _deliver(self) -> None:
        """Give the events that this thread queued to the listener. The lock calls it
        on the thread that frees it, so another thread's events wait for that thread."""
        sent = getattr(self._outbox, "items", None) or []
        self._outbox.items = []
        # Every queued event arrives; the first listener error is raised after them.
        first = None
        for listener, event in sent:
            try:
                listener(event)
            except Exception as error:  # noqa: BLE001 - raised again below
                first = first or error
        if first is not None:
            raise first

    def _patch_ops(self, ops: Sequence[Mapping[str, object]]) -> dict[str, Any]:
        import json

        # A surface action has not committed until it queues its event. The
        # caller holds the condition and publishes readiness with that event.
        return json.loads(
            self._dispatch_live(
                {"op": "patch", "view_id": self.view_id, "patch": {"ops": ops}}
            )
        )

    def change(self, node_id: str, value: JSONValue) -> dict[str, Any]:
        """Simulate the human setting one input; queue its `change` event."""
        with self._condition:
            node = self.node(node_id)
            if self._result is not None or node.get("type") not in _input_types():
                raise AssertionError("only an input in an open view can change")
            if node.get("is_secret"):
                self._event("change", node_id, is_set=value is not None)
                return {"is_accepted": True, "node_id": str(node_id)}
            self._patch_ops(
                [{"op": "set-value", "node_id": str(node_id), "value": value}]
            )
            self._event("change", node_id, value=self._copy(value))
            return {"is_accepted": True, "node_id": str(node_id)}

    def submit(
        self,
        node_id: str,
        values: Mapping[str, JSONValue] | None = None,
        *,
        idempotency_key: str | None = None,
    ) -> dict[str, Any]:
        """Simulate a submit button: check its container and queue one `submit` event.

        A required input without a value gives field errors and changes nothing,
        like the host does.
        """
        with self._condition:
            button = self.node(node_id)
            if (
                self._result is not None
                or button.get("type") != "button"
                or button.get("action") != "submit"
            ):
                raise AssertionError("only a submit button in an open view can submit")
            if button.get("is_disabled"):
                return {"is_accepted": False, "reason": "disabled"}
            scope = [
                node
                for node in self._nodes(self._scope(str(node_id)))
                if node.get("type") in _input_types()
            ]
            given = dict(values or {})
            collected = {}
            errors = {}
            for node in scope:
                node_id_ = node["id"]
                value = given.get(node_id_, node.get("value"))
                if value in (None, "", []) and node.get("is_required"):
                    errors[node_id_] = "is required"
                elif node.get("is_secret"):
                    collected[node_id_] = (
                        None if value is None else f"vis-secret:test-{node_id_}"
                    )
                else:
                    collected[node_id_] = self._copy(value)
            if errors:
                return {"is_accepted": False, "reason": "invalid", "errors": errors}
            judged = {
                n["id"] for n in scope if n["id"] in getattr(self, "_declared", ())
            }
            if judged:
                plain = {n["id"]: given.get(n["id"], n.get("value")) for n in scope}
                errors = self._ask_owner(str(node_id), judged, plain)
                if errors:
                    return {"is_accepted": False, "reason": "invalid", "errors": errors}
            self._patch_ops(
                [
                    {
                        "op": "set",
                        "node_id": str(node_id),
                        "clicks": button.get("clicks", 0) + 1,
                    }
                ]
                + [
                    {
                        "op": "set-value",
                        "node_id": node["id"],
                        "value": collected[node["id"]],
                    }
                    for node in scope
                    if not node.get("is_secret")
                ]
            )
            if self._open_view()["placement"] == "attachment":
                return self._record_submission(
                    node_id, collected, idempotency_key or uuid.uuid4().hex
                )
            self._event("submit", node_id, values=collected)
            return {"is_accepted": True, "node_id": str(node_id)}

    def _scope(self, node_id: str) -> list[dict[str, Any]]:
        """The nodes that a submit button collects from its nearest layout."""
        from blockether.vis import _contracts

        def walk(
            scope: list[dict[str, Any]] | None, nodes: Iterable[dict[str, Any]] | None
        ) -> list[dict[str, Any]] | None:
            for node in nodes or []:
                if node.get("id") == node_id:
                    return scope
                children = node.get("children")
                if children:
                    next_scope = (
                        children if _contracts.is_layout(node.get("type")) else scope
                    )
                    found = walk(next_scope, children)
                    if found is not None:
                        return found
            return None

        nodes = self._open_view().get("nodes")
        return walk(nodes, nodes) or []

    def select(self, node_id: object, selected_ids: Iterable[object]) -> dict[str, Any]:
        """Simulate a surface selecting rows without recording extension output.

        An accepted selection queues a `select` event with `node_id` and `item_ids`.
        """
        with self._condition:
            ids = [str(one) for one in selected_ids]
            answer = self._patch_ops(
                [{"op": "set", "node_id": str(node_id), "selected_ids": ids}]
            )
            if not answer.get("error"):
                self._event("select", node_id, item_ids=ids)
            return answer

    def _board_refusal(
        self, node_id: str, item_id: str | None, column: str | None = None
    ) -> str | None:
        """Why the board `node_id` refuses a move or an edit, as the host says it, or None."""
        node = next(
            (
                one
                for one in self._nodes(self._open_view().get("nodes"))
                if one.get("id") == node_id
            ),
            None,
        )
        if node is None:
            return "unknown_node"
        if node.get("type") != "board":
            return "not_board"
        if not node.get("is_editable"):
            return "not_editable"
        if item_id is not None and item_id not in {
            one["id"] for one in node.get("issues") or []
        }:
            return "unknown_item"
        if column is not None and column not in {
            one["id"] for one in node.get("columns") or []
        }:
            return "unknown_column"
        return None

    def move(
        self, node_id: object, item_id: object, column: object, index: int
    ) -> dict[str, Any]:
        """Simulate a person moving a board issue, as the host does.

        An accepted move changes the ranks of the column and queues a `move` event.
        """
        node_id, item_id, column = str(node_id), str(item_id), str(column)
        with self._condition:
            if reason := self._board_refusal(node_id, item_id, column):
                return {"is_accepted": False, "reason": reason}
            issues = {one["id"]: one for one in self.node(node_id).get("issues") or []}
            changed = _board_moved(issues, item_id, column, int(index))
            if changed:
                answer = self._patch_ops(
                    [{"op": "append", "node_id": node_id, "issues": changed}]
                )
                if answer.get("error"):
                    return answer
            self._event(
                "move", node_id, item_id=item_id, column=column, index=int(index)
            )
            return {"is_accepted": True}

    def edit(
        self,
        node_id: object,
        values: Mapping[str, JSONValue],
        item_id: object = None,
        is_removed: bool = False,
    ) -> dict[str, Any]:
        """Simulate a person making, changing or deleting a board issue.

        The host changes nothing: an accepted edit queues an `edit` event for the owner.
        """
        node_id = str(node_id)
        item_id = None if item_id is None else str(item_id)
        if reason := self._board_refusal(node_id, item_id):
            return {"is_accepted": False, "reason": reason}
        if item_id is None and (
            is_removed or "title" not in values or "column" not in values
        ):
            return {"is_accepted": False, "reason": "missing_values"}
        payload: dict[str, Any] = {"values": dict(values)}
        if item_id is not None:
            payload["item_id"] = item_id
        if is_removed:
            payload["is_removed"] = True
        self._event("edit", node_id, **payload)
        return {"is_accepted": True}

    def close(
        self, reason: object = "interrupted", **ending: JSONValue
    ) -> dict[str, Any] | str | None:
        """Simulate an external close and return its terminal result."""
        import json

        answer = json.loads(
            self.host_live(
                json.dumps(
                    {
                        "op": "close",
                        "view_id": self.view_id,
                        "ending": {**ending, "reason": str(reason)},
                    }
                )
            )
        )
        return answer["result"]

    def ops(self) -> list[dict[str, Any]]:
        """Return recorded envelopes with their run-specific view id removed."""
        return [{k: v for k, v in one.items() if k != "view_id"} for one in self.said]

    def patched(self) -> list[dict[str, Any]]:
        """Return every patch op emitted by the extension, in order."""
        return [
            op
            for one in self.said
            if one.get("op") == "patch"
            for op in (one.get("patch") or {}).get("ops") or []
        ]


def assert_tree(actual: object, expected: object, path: str = "view") -> None:
    """Compare a nested golden and report the exact leaf that moved."""
    assert (path, type(expected)) == (path, type(actual))
    if isinstance(expected, dict):
        actual_dict = cast("dict[str, object]", actual)
        assert (path, sorted(expected)) == (path, sorted(actual_dict))
        for key, value in expected.items():
            assert_tree(actual_dict[key], value, f"{path}.{key}")
    elif isinstance(expected, list):
        actual_list = cast("list[object]", actual)
        assert (path, len(expected)) == (path, len(actual_list))
        for index, value in enumerate(expected):
            assert_tree(actual_list[index], value, f"{path}[{index}]")
    else:
        assert (path, expected) == (path, actual)


def assert_catalog(
    catalog: Any, *, names: Sequence[str], mutations: Sequence[str] = ()
) -> None:
    """Assert discovery parity and resolved types. Never invoke operations.

    Supply public callable names from actual registration or discovery, and expected
    mutation names. Test invocation, validation, IO and cancellation separately. Any and
    opaque types are allowed. Unresolved annotations fail with their path.
    """
    roots = catalog.spec()
    assert isinstance(roots, tuple), "Catalog.spec() lists the top-level specs"
    tools = tuple(
        tool
        for spec in roots
        for tool in (spec.members if hasattr(spec, "members") else (spec,))
    )
    actual_names = [tool.name for tool in tools]
    assert sorted(actual_names) == sorted(names), (
        "catalog names",
        actual_names,
        list(names),
    )
    actual_mutations = [tool.name for tool in tools if tool.tag == "mutation"]
    assert sorted(actual_mutations) == sorted(mutations), (
        "catalog mutations",
        actual_mutations,
        list(mutations),
    )

    def check_type(spec: Any, path: str) -> None:
        assert spec.kind != "unresolved", (path, "unresolved", spec.name)
        for argument in spec.arguments:
            check_type(argument, path + "[]")
        for item in spec.fields:
            check_type(item.type, path + "." + item.name)

    for tool in tools:
        document = catalog.help(tool.name)
        assert document.tool == tool.name, (tool.name, "help name")
        assert f"{tool.name}{tool.signature}" in document.text, (
            tool.name,
            "help signature",
        )
        assert tool.description in document.text, (tool.name, "help description")
        for parameter in tool.parameters:
            check_type(parameter.type, tool.name + "." + parameter.name)
        check_type(tool.returns, tool.name + ".returns")


def bounds(node_type: str) -> Iterator[tuple[str, str, int]]:
    """Yield `(field, keyword, limit)` for each schema bound of `node_type`.

    The keyword is `maxItems` for a list and `maxLength` for text. A test can give
    `limit + 1` items for each field and check that the view still passes the
    recorder. Raises ValueError for a node type that Vis does not know.
    """
    from blockether.vis import _contracts

    yield from ((b.field, b.keyword, b.limit) for b in _contracts.bounds(node_type))
