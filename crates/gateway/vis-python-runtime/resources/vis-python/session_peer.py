"""Direct session peer over inherited control pipes."""

from __future__ import annotations

import hashlib
import json
import math
import os
import re
import struct
import sys
import threading
import time
from collections import deque
from functools import partial
from pathlib import PurePath

SOURCE_DIR = os.path.dirname(os.path.realpath(__file__))
sys.path.insert(0, SOURCE_DIR)
try:
    from vis_bytecode import install

    install(SOURCE_DIR)
    from session_contract import CODEC, PARAM_KINDS
    from session_platform import Platform
    from vis_pipes import control_pipes
finally:
    del sys.path[0]

TYPE_CHECKING = False
if TYPE_CHECKING:
    from asyncio import AbstractEventLoop, Task
    from collections.abc import Callable, Collection, Iterable
    from collections.abc import Set as AbstractSet
    from types import FrameType
    from typing import BinaryIO, Literal, TypeAlias

    from blockether.vis import _types_generated as _types
    from blockether.vis._wire import JSONValue
    from session_contract import GuestValue, Namespace

    Limits: TypeAlias = _types.RuntimeSessionLimits
    Seal: TypeAlias = _types.RuntimeSessionBlob | _types.RuntimeSessionInvokeBlob
    Request: TypeAlias = (
        _types.RuntimeSessionHello
        | _types.RuntimeSessionConfigure
        | _types.RuntimeSessionEval
        | _types.RuntimeSessionInterrupt
        | _types.RuntimeSessionCapture
        | _types.RuntimeSessionRestore
        | _types.RuntimeSessionShutdown
    )
    Answer: TypeAlias = (
        _types.RuntimeSessionSuccessReply
        | _types.RuntimeSessionErrorReply
        | _types.RuntimeSessionInvokeBlobReply
    )
    Frame: TypeAlias = Request | Answer
    Received: TypeAlias = "tuple[Frame, InputStream | None]"
    Sent: TypeAlias = (
        _types.RuntimeSessionInvoke
        | _types.RuntimeSessionInvokeCancel
        | _types.RuntimeSessionOutput
        | _types.RuntimeSessionHelloReply
        | _types.RuntimeSessionEvalReply
        | _types.RuntimeSessionCaptureReply
        | _types.RuntimeSessionSuccessReply
        | _types.RuntimeSessionErrorReply
    )
    """A frame from this process to the host."""
    EvalValue: TypeAlias = _types.RuntimeSessionEvalReplyValue
    Outcome: TypeAlias = Literal["ok", "interrupted"] | _types.RuntimeSessionFault
    """How a block ended: with its status, or with its fault."""


def load_language() -> None:
    """Load eval and checkpoint code after hello, before dispatching guest work."""
    global asyncio, bindings, evaluation, processes, state, default_imports
    sys.path.insert(0, SOURCE_DIR)
    try:
        # First: on Windows it loads asyncio without the network probe, which a jail denies.
        import session_eval as evaluation

        # isort: split
        import base64
        import inspect
        import shlex
        from pathlib import Path

        import session_bindings as bindings
        import session_processes as processes
        import session_state as state

        asyncio = evaluation.asyncio
        evaluation.install_loop()
        default_imports = dict(
            asyncio=asyncio,
            base64=base64,
            inspect=inspect,
            json=json,
            os=os,
            re=re,
            shlex=shlex,
            Path=Path,
        )
    finally:
        del sys.path[0]


PEER_LIMITS: Limits = {
    "frame_bytes": 2 << 20,
    "depth": 64,
    "source_inline_bytes": 64 << 10,
    "source_bytes": 4 << 20,
    "args_bytes": 1 << 20,
    "tool_result_bytes": 1 << 20,
    "pending_invokes": 16,
    "metadata_bytes": 64 << 10,
    "configure_bytes": 256 << 10,
    "display_bytes": 64 << 10,
    "state_bytes": 256 << 20,
    "output_bytes": 8 << 20,
    "output_events": 2048,
    "output_event_bytes": 16 << 10,
    "pending_output_bytes": 2 << 20,
    "inbound_work_bytes": 8 << 20,
}


def by_key(limits: Limits) -> dict[str, int]:
    return {**limits}  # pyright: ignore[reportReturnType]  Each limit is an integer.


#: The most that a host can offer.
LIMITS = by_key(PEER_LIMITS) | {
    "frame_bytes": 20 << 20,
    "inbound_work_bytes": 32 << 20,
}
MAX_ID = (1 << 53) - 1
MAX_CONTROL = 20 << 20
BULK_BYTES = 64 << 10
BULK_HEADER = struct.Struct(">QI")
OPTIONAL = {"eval": {"name"}, "configure": {"tools"}}
FIELDS = {
    "hello": {"protocol_version", "role", "limits", "features"},
    "configure": {"revision", "context"},
    "eval": {"revision", "source"},
    "interrupt": {"eval", "reason"},
    "capture": {"sink"},
    "restore": {"source", "codec"},
    "shutdown": set(),
}
EXIT = os._exit
_HEX = re.compile(r"[0-9a-f]{64}").fullmatch


def require(condition: object) -> None:
    if not condition:
        raise ValueError("Invalid session frame.")


def shape(
    obj: object, required: AbstractSet[str], optional: Collection[str] = ()
) -> None:
    require(type(obj) is dict and required <= obj.keys() <= (required | set(optional)))


def number(value: object, lower: int, upper: int) -> None:
    require(type(value) is int and lower <= value <= upper)


def string(value: object, maximum: int, minimum: int = 1) -> None:
    require(type(value) is str and minimum <= len(value.encode("utf-8")) <= maximum)


def unique(pairs: list[tuple[str, GuestValue]]) -> dict[str, GuestValue]:
    obj: dict[str, GuestValue] = {}
    for key, value in pairs:
        require(key not in obj)
        obj[key] = value
    return obj


def finite(text: str) -> float:
    value = float(text)
    require(math.isfinite(value))
    return value


def encode(value: object) -> bytes:
    return json.dumps(
        value, ensure_ascii=False, allow_nan=False, separators=(",", ":")
    ).encode("utf-8")


def depth(value: GuestValue, maximum: int) -> None:
    if type(value) is dict:
        require(maximum > 0)
        for k, item in value.items():
            require(type(k) is str)
            k.encode("utf-8")
            depth(item, maximum - 1)
    elif type(value) in (list, tuple):
        require(maximum > 0)
        for item in value:
            depth(item, maximum - 1)
    elif type(value) is str:
        value.encode("utf-8")
    else:
        require(value is None or type(value) in (bool, float, int))


def too_large(maximum: int) -> ValueError:
    return ValueError(
        f"arguments exceed the {maximum} byte JSON limit;"
        " save large data to a file and pass its path"
    )


def invoke_args(args: object, limits: Limits) -> bytes | bytearray:
    maximum = limits["args_bytes"]
    remaining = maximum

    def charge(size: int) -> None:
        nonlocal remaining
        remaining -= size
        if remaining < 0:
            raise too_large(maximum)

    def normalize(value: GuestValue, levels: int) -> JSONValue:
        # Bound the copy even for repeated references to the same container. A
        # mapping that prints as a summary is still a mapping, so a tool result
        # handed back as an argument crosses like any other one.
        charge(1)
        if isinstance(value, (dict, list, tuple)):
            if levels <= 0:
                raise ValueError(f"JSON nesting exceeds {limits['depth'] - 1} levels")
            if isinstance(value, dict):
                result: dict[str, JSONValue] = {}
                for key, item in value.items():
                    if type(key) is not str:
                        raise TypeError("JSON object keys must be strings")
                    charge(len(key))
                    result[key] = normalize(item, levels - 1)
                return result
            return [normalize(item, levels - 1) for item in value]
        if isinstance(value, PurePath):
            value = str(value)
        if type(value) is str:
            charge(len(value))
        elif type(value) is int:
            # Even very large integers must count toward the small-call budget.
            charge(max(0, value.bit_length() // 4 - 1))
        elif type(value) is float:
            if not math.isfinite(value):
                raise ValueError("JSON numbers must be finite")
        elif value is not None and type(value) not in (int, bool):
            raise TypeError(f"{type(value).__name__} is not a JSON value")
        return value

    normalized = normalize(args, limits["depth"] - 1)
    # Use the C encoder for small calls. Keep incremental output for large
    # arguments and still enforce the exact limit after escaping UTF-8.
    if maximum - remaining <= 4096:
        raw = encode(normalized)
        if len(raw) > maximum:
            raise too_large(maximum)
        return raw
    encoder = json.JSONEncoder(
        ensure_ascii=False, allow_nan=False, separators=(",", ":")
    )
    remaining = maximum
    raw = bytearray()
    for chunk in encoder.iterencode(normalized):
        data = chunk.encode("utf-8")
        charge(len(data))
        raw.extend(data)
    return raw


def blob(obj: Seal, maximum: int) -> None:
    shape(obj, {"bytes", "sha256"})
    require(_HEX(obj["sha256"]))
    number(obj["bytes"], 0, maximum)


def parse(raw: bytes | bytearray, max_depth: int) -> GuestValue:
    value = json.loads(
        raw.decode("utf-8"),
        object_pairs_hook=unique,
        parse_constant=finite,
        parse_float=finite,
    )
    depth(value, max_depth)
    return value


def validate(frame: Frame, limits: Limits) -> None:
    require(type(frame) is dict)
    number(frame["id"], 1, MAX_ID)
    if "op" not in frame:
        if "error" in frame:
            shape(frame, {"id", "error"})
            err = frame["error"]
            shape(err, {"code", "message"}, {"data"})
            string(err["code"], 128)
            string(err["message"], limits["metadata_bytes"])
        elif "value_blob" in frame:
            shape(frame, {"id", "value_blob"})
            seal = frame["value_blob"]
            blob(seal, limits["tool_result_bytes"])
            require(seal["bytes"] > 0)
        else:
            shape(frame, {"id", "value"})
        return
    op = frame["op"]
    shape(frame, FIELDS[op] | {"id", "op"}, OPTIONAL.get(op, ()))
    if frame["op"] == "hello":
        number(frame["protocol_version"], 2, 2)
        require(frame["role"] == "session")
        shape(frame["limits"], LIMITS.keys())
        for key, offer in by_key(frame["limits"]).items():
            number(offer, 1, LIMITS[key])
        features = frame["features"]
        require(type(features) is list)
        require(len(features) <= 32)
        for feature in features:
            require(re.fullmatch(r"[a-z][a-z0-9-]{0,39}", feature) is not None)
        require(len(features) == len(set(features)))
    elif frame["op"] == "configure":
        number(frame["revision"], 1, MAX_ID)
        require(type(frame["context"]) is dict)
        require(len(encode(frame)) <= limits["configure_bytes"])
        if "tools" not in frame:
            return
        require(type(frame["tools"]) is list)
        for tool in frame["tools"]:
            shape(tool, {"id", "path", "params", "is_built_in"}, {"doc"})
            string(tool["id"], 128)
            require(
                type(tool["path"]) is list
                and tool["path"]
                and type(tool["params"]) is list
            )
            for part in tool["path"]:
                string(part, 128)
            if "doc" in tool:
                string(tool["doc"], 65536, 0)
            for param in tool["params"]:
                shape(param, {"name", "kind", "required"})
                string(param["name"], 128)
                require(
                    param["kind"] in PARAM_KINDS and type(param["required"]) is bool
                )
    elif frame["op"] == "eval":
        number(frame["revision"], 1, MAX_ID)
        if "name" in frame:
            string(frame["name"], 1024)
        source = frame["source"]
        require(type(source) is dict and len(source) == 1)
        if "text" in source:
            string(
                source["text"],
                min(limits["source_inline_bytes"], limits["source_bytes"]),
                0,
            )
        else:
            blob(source["blob"], limits["source_bytes"])
    elif frame["op"] == "interrupt":
        number(frame["eval"], 1, MAX_ID)
        require(frame["reason"] in ("deadline", "stop", "user"))
    elif frame["op"] == "capture":
        sink = frame["sink"]
        shape(sink, {"max_bytes"})
        number(sink["max_bytes"], 1, limits["state_bytes"])
    elif frame["op"] == "restore":
        blob(frame["source"], limits["state_bytes"])
        shape(frame["codec"], {"id", "version"})
        string(frame["codec"]["id"], 128)
        number(frame["codec"]["version"], 1, MAX_ID)


def blob_of(frame: Frame) -> Seal | None:
    """The seal of the bulk stream that follows this frame."""
    if "op" not in frame:
        return frame["value_blob"] if "value_blob" in frame else None
    if frame["op"] == "restore":
        return frame["source"]
    if frame["op"] == "eval" and "blob" in frame["source"]:
        return frame["source"]["blob"]
    return None


class Wire:
    def __init__(self, reader: BinaryIO, writer: BinaryIO) -> None:
        self.reader, self.writer = reader, writer
        self.input: InputStream | None = None
        self.bulk: bytes | None = None
        self.writing_since: float | None = None
        self.limits = PEER_LIMITS
        # A reply wakes the reader or event loop. Only outgoing work wakes
        # the writer. Both queues and interrupt handling share the same lock.
        lock = threading.RLock()
        self.changed = threading.Condition(lock)
        self.writable = threading.Condition(lock)
        self.incoming: deque[tuple[Frame, int, InputStream | None]] = deque()
        self.control: deque[tuple[bytes, bool]] = deque()
        self.ordered: deque[tuple[bytes, bool]] = deque()
        self.inbytes = self.ctrlbytes = self.outbytes = self.inbulk = 0
        # The loop of the eval, and the calls that read its replies and cancel it.
        self.attached: (
            tuple[AbstractEventLoop, Callable[[], None], Callable[[], None]] | None
        ) = None
        self.sync_interrupt: evaluation.SyncInterrupt | None = None
        self.output: evaluation.Output | None = None
        self.request_id = 0
        self.ticket: int | None = None
        self.interrupted = False
        self.shutdown = False

    def start(self) -> None:
        for run in (self.read, self.write, self.watch):
            threading.Thread(
                target=run, daemon=True, name=f"vis-{run.__name__}"
            ).start()

    def receive_chunk(self) -> None:
        ident, size = BULK_HEADER.unpack(self.reader.read(BULK_HEADER.size))
        with self.changed:
            stream = self.input
            require(stream is not None and stream.ident == ident and not stream.ended)
            assert stream is not None  # For type checkers: `require` does not narrow.
            require(size <= min(BULK_BYTES, stream.size - len(stream.data)))
        chunk = self.reader.read(size)
        require(len(chunk) == size)
        with self.changed:
            stream.data.extend(chunk)
            stream.ended = size == 0
            if stream.ended:
                self.input = None
                if self.incoming[0][2] is stream:
                    self.wake_reader()

    def wake_reader(self) -> None:
        if self.attached:
            loop, drain, _ = self.attached
            loop.call_soon_threadsafe(drain)
        self.changed.notify_all()

    def read(self) -> None:
        try:
            while first := self.reader.read(1):
                if first == b"\0":
                    self.receive_chunk()
                    continue
                limits = self.limits
                line = first + self.reader.readline(limits["frame_bytes"])
                require(line.endswith(b"\n") and len(line) <= limits["frame_bytes"])
                frame: Frame = parse(line, limits["depth"])
                validate(frame, limits)
                if "op" in frame:
                    require(frame["id"] > self.request_id)
                    require((frame["op"] == "hello") == (self.request_id == 0))
                    self.request_id = frame["id"]
                with self.changed:
                    if "op" in frame and frame["op"] == "interrupt":
                        self.interrupt(frame)
                        del line, frame
                        continue
                    source = blob_of(frame)
                    if "op" in frame and frame["op"] == "eval" and self.ticket is None:
                        self.ticket = frame["id"]
                    stream = None
                    if source is not None:
                        require(self.input is None)
                        self.inbulk += source["bytes"]
                        require(
                            self.inbulk
                            <= max(limits["state_bytes"], limits["inbound_work_bytes"])
                        )
                        stream = self.input = InputStream(frame["id"], source)
                    self.inbytes += len(line)
                    require(
                        len(self.incoming) < 128
                        and self.inbytes <= limits["inbound_work_bytes"]
                    )
                    wake = not self.incoming and stream is None
                    self.incoming.append((frame, len(line), stream))
                    if wake:
                        self.wake_reader()
                # The next read may block long after the queue has drained.
                del line, frame, source, stream
        except Exception as error:
            print(
                f"Session control reader: {type(error).__name__}", file=sys.__stderr__
            )
            EXIT(1)
        EXIT(1 if self.input is not None and not self.input.ended else 0)

    def ready(self) -> bool:
        return bool(self.incoming) and (
            (stream := self.incoming[0][2]) is None or stream.ended
        )

    def poll(self) -> Received | None:
        """The next frame with its bulk stream, or None when none is complete."""
        with self.changed:
            if not self.ready():
                return None
            frame, size, stream = self.incoming.popleft()
            self.inbytes -= size
            if stream is not None:
                self.inbulk -= stream.size
            return frame, stream

    def get(self) -> Received:
        """Wait for the next frame."""
        with self.changed:
            while (received := self.poll()) is None:
                self.changed.wait_for(self.ready)
            return received

    def interrupt(self, frame: _types.RuntimeSessionInterrupt) -> None:
        # Called on the reader under the condition lock, even during CPU stalls.
        accepted = frame["eval"] == self.ticket
        self.send(
            {"id": frame["id"], "value": "accepted" if accepted else "already_done"}
        )
        if accepted and not self.interrupted:
            self.interrupted = True
            if self.attached:
                loop, _, cancel = self.attached
                loop.call_soon_threadsafe(cancel)
            if self.sync_interrupt is not None:
                self.sync_interrupt.arm()

    def attach(
        self,
        loop: AbstractEventLoop,
        drain: Callable[[], None],
        cancel: Callable[[], None],
        sync_interrupt: evaluation.SyncInterrupt,
    ) -> None:
        with self.changed:
            self.attached = (loop, drain, cancel)
            if self.incoming:
                loop.call_soon(drain)
            if self.interrupted:
                cancel()
            else:
                self.sync_interrupt = sync_interrupt

    def disarm(self) -> bool:
        # Stop delivery before cleanup and serialize with the reader arming it.
        with self.changed:
            if self.sync_interrupt is not None:
                self.sync_interrupt.disarm()
                self.sync_interrupt = None
            return self.interrupted

    def retire(self, ident: int) -> bool:
        with self.changed:
            if self.ticket != ident:
                return False
            interrupted = self.interrupted
            self.attached = self.ticket = None
            self.interrupted = False
            return interrupted

    def send(
        self,
        frame: Sent,
        *,
        output: bool = False,
        fence: bool = False,
        args_json: bytes | bytearray | None = None,
    ) -> bool:
        """Queue a frame. `args_json` takes the place of the empty `args` of an `invoke`."""
        depth(frame, self.limits["depth"])
        header = encode(frame)
        if args_json is None:
            payload = header + b"\n"
        else:
            # invoke_args already checked depth (including this envelope) and bytes.
            head, _, tail = header.partition(b'"args":[]')
            payload = b"".join((head, b'"args":', args_json, tail, b"\n"))
        n = len(payload)
        with self.changed:
            if output:
                if (
                    n > self.limits["frame_bytes"]
                    or self.outbytes + n > self.limits["pending_output_bytes"]
                ):
                    return False
                self.outbytes += n
            else:
                if n > self.limits["frame_bytes"] or self.ctrlbytes + n > MAX_CONTROL:
                    EXIT(1)
                self.ctrlbytes += n
            channel = self.ordered if output or fence else self.control
            channel.append((payload, output))
            self.writable.notify()
        return True

    def write(self) -> None:
        try:
            while True:
                with self.writable:
                    self.writable.wait_for(
                        lambda: (
                            self.control or self.ordered or self.bulk or self.shutdown
                        )
                    )
                    channel = self.control or self.ordered
                    if channel:
                        data, output = channel.popleft()
                    elif self.bulk is not None:
                        data, output = self.bulk, None
                    else:
                        EXIT(0)
                    self.writing_since = time.monotonic()
                self.writer.write(data)
                self.writer.flush()
                with self.changed:
                    self.writing_since = None
                    if output is None:
                        self.bulk = None
                        self.changed.notify_all()
                    elif output:
                        self.outbytes -= len(data)
                    else:
                        self.ctrlbytes -= len(data)
                del data
        except Exception:
            EXIT(1)

    def watch(self) -> None:
        while True:
            time.sleep(0.1)
            # Even synchronous user code can block the eval loop between prints.
            if (output := self.output) is not None:
                output.flush(blocking=False)
            with self.changed:
                if (
                    self.writing_since is not None
                    and time.monotonic() - self.writing_since >= 4
                ):
                    EXIT(1)

    def send_bulk(
        self, ident: int, chunks: Iterable[bytes | bytearray], remaining: int
    ) -> None:
        # The checkpoint encoder yields one text for each variable. Keep one partial frame.
        pending = bytearray()
        for chunk in chunks:
            remaining -= len(chunk)
            if remaining < 0:
                raise ValueError("State exceeds the capture limit.")
            start = 0
            if pending:
                start = BULK_BYTES - len(pending)
                pending.extend(chunk[:start])
                if len(pending) < BULK_BYTES:
                    continue
                self.send_chunk(ident, pending)
                pending = bytearray()
            while start + BULK_BYTES <= len(chunk):
                self.send_chunk(ident, chunk[start : start + BULK_BYTES])
                start += BULK_BYTES
            pending.extend(chunk[start:])
        # The final partial frame and its terminator fit in one writer turn.
        self.send_chunk(ident, pending, final=True)

    def send_chunk(
        self, ident: int, payload: bytes | bytearray, *, final: bool = False
    ) -> None:
        data = b"\0" + BULK_HEADER.pack(ident, len(payload)) + payload
        if final and payload:
            data += b"\0" + BULK_HEADER.pack(ident, 0)
        with self.changed:
            self.bulk = data
            self.writable.notify()
            self.changed.wait_for(lambda: self.bulk is None)

    def finish(self) -> None:
        with self.changed:
            self.shutdown = True
            self.writable.notify()
            self.changed.wait_for(lambda: False)


class InputStream:
    def __init__(self, ident: int, seal: Seal) -> None:
        self.ident = ident
        self.size = seal["bytes"]
        self.digest = seal["sha256"]
        self.data = bytearray()
        self.ended = False

    def verified(self) -> bytearray:
        if (
            len(self.data) != self.size
            or hashlib.sha256(self.data).hexdigest() != self.digest
        ):
            raise ValueError("Bulk stream does not match its seal.")
        return self.data


class Fault(RuntimeError):
    def __init__(self, code: str, message: str) -> None:
        super().__init__(message)
        self.code = code


class Call:
    def __init__(self, loop: AbstractEventLoop, tool: str) -> None:
        self.tool = tool
        self.fold_span: _types.RuntimeSessionSpan | None = None
        self.result = bindings.InvokeFuture(loop)
        self.cancel_sent = False
        self.cancel_pending = False
        self.finished = False

    def settle(self) -> None:
        if self.finished and not self.cancel_pending:
            self.result.drained.set_result(None)


class Active:
    def __init__(self, ident: int, loop: evaluation.Loop, wire: Wire) -> None:
        self.ident = ident
        self.loop = loop
        self.output = wire.output = evaluation.Output(ident, wire.limits, wire.send)
        self.task: Task[Outcome] | None = None
        self.program: evaluation.Program | None = None
        self.calls: dict[int, Call] = {}
        # Calls past the pending limit wait here for a free slot.
        self.waiting: deque[tuple[Call, int, bytes | bytearray]] = deque()
        self.requests: dict[int, tuple[str, Call]] = {}
        self.progress = asyncio.Event()
        self.interrupted = False
        self.closing = False


class Peer:
    def __init__(self, wire: Wire, platform: Platform) -> None:
        self.wire = wire
        self.platform = platform
        self.hello = False
        self.active: Active | None = None
        self.revision = self.sent = 0
        self.reuse_tools = False
        self.catalog: bindings.Catalog | None = None
        self.namespace: Namespace = {"__name__": "__vis_session__"}
        self.injected: Namespace = dict(self.namespace)
        self.definitions: evaluation.Tracked = {}
        self.bound: state.Bound = {}
        self.kept: state.Kept = {}
        self.fresh = True
        self.owner = threading.get_ident()

    def accept(self, frame: Request) -> None:
        self.wire.send({"id": frame["id"], "value": {}})

    def reject(self, frame: Request, code: str, error: object) -> None:
        message = (
            evaluation.text_prefix(str(error), self.wire.limits["metadata_bytes"])
            or "Request failed."
        )
        self.wire.send({"id": frame["id"], "error": {"code": code, "message": message}})

    def next_id(self) -> int:
        if self.sent == MAX_ID:
            EXIT(1)
        self.sent += 1
        return self.sent

    def request(
        self,
        active: Active,
        pending: Call,
        frame: _types.RuntimeSessionInvoke | _types.RuntimeSessionInvokeCancel,
        *,
        bulk: bytes | bytearray | None = None,
        args_json: bytes | bytearray | None = None,
    ) -> int:
        ident = frame["id"]
        active.requests[ident] = (frame["op"], pending)
        if frame["op"] == "invoke":
            active.output.flush()
        self.wire.send(frame, args_json=args_json, fence=True)
        if bulk is not None:
            self.wire.send_bulk(ident, (bulk,), len(bulk))
        return ident

    def invoke(
        self,
        revision: int,
        tool: str,
        args: GuestValue,
        *,
        caller: FrameType | None = None,
    ) -> bindings.InvokeFuture:
        active, limits = self.active, self.wire.limits
        if (
            threading.get_ident() != self.owner
            or active is None
            or active.closing
            or active.interrupted
        ):
            raise Fault("state", "There is no active eval for this call.")
        if revision != self.revision:
            raise Fault("revision", "This binding is stale; use the current binding.")
        try:
            raw = invoke_args(args, limits)
        except (ValueError, TypeError, RecursionError) as error:
            raise Fault("invalid-args", f"{tool}: {error}.") from error
        call = Call(active.loop, tool)
        if tool == "fold_session" and caller is not None:
            installed = self.injected.get("fold_session")
            if (
                installed is not None
                and caller.f_globals.get("fold_session") is installed
            ):
                call.fold_span = evaluation.fold_span(active.program, caller, args)
        if len(active.calls) >= limits["pending_invokes"]:
            active.waiting.append((call, revision, raw))
            call.result.add_done_callback(
                lambda future: (
                    self.drop_waiting(active, call) if future.cancelled() else None
                )
            )
        else:
            self.send_call(active, call, revision, raw)
        return call.result

    def send_call(
        self, active: Active, call: Call, revision: int, raw: bytes | bytearray
    ) -> None:
        limits = self.wire.limits
        is_bulk = len(raw) > BULK_BYTES or len(raw) + 512 > limits["frame_bytes"]
        frame: _types.RuntimeSessionInvoke
        if is_bulk:
            digest = hashlib.sha256(raw).hexdigest()
            frame = {
                "id": self.next_id(),
                "op": "invoke",
                "eval": active.ident,
                "revision": revision,
                "tool": call.tool,
                "args_blob": {"bytes": len(raw), "sha256": digest},
            }
        else:
            frame = {
                "id": self.next_id(),
                "op": "invoke",
                "eval": active.ident,
                "revision": revision,
                "tool": call.tool,
                "args": [],  # `Wire.send` puts `raw` here.
            }
        if call.fold_span is not None:
            frame["fold_span"] = call.fold_span
        if is_bulk:
            ident = self.request(active, call, frame, bulk=raw)
        else:
            ident = self.request(active, call, frame, args_json=raw)
        active.calls[ident] = call
        call.result.add_done_callback(
            lambda future: (
                self.cancel_call(active, ident, call) if future.cancelled() else None
            )
        )

    def drop_waiting(self, active: Active, call: Call) -> None:
        """Forget a cancelled call that was never sent."""
        for item in active.waiting:
            if item[0] is call:
                active.waiting.remove(item)
                call.finished = True
                call.settle()
                return

    def send_waiting(self, active: Active) -> None:
        """Send queued calls while the pending lane has room."""
        while (
            active.waiting
            and not active.closing
            and len(active.calls) < self.wire.limits["pending_invokes"]
        ):
            call, revision, raw = active.waiting.popleft()
            if call.result.done():
                call.finished = True
                call.settle()
            else:
                self.send_call(active, call, revision, raw)

    def call_sync(
        self, tool: str, args: object, interruptible: bool = True
    ) -> GuestValue:
        """Call a bound tool from synchronous guest code and wait for its answer.

        The event loop is blocked here, so this thread reads the wire itself.
        A call that is not interruptible still finishes after an interrupt.
        """
        future = self.invoke(self.revision, tool, args)
        wire = self.wire
        while not future.done():
            with wire.changed:
                wire.changed.wait_for(
                    lambda: wire.ready() or (interruptible and wire.interrupted),
                    timeout=0.2,
                )
                interrupted = wire.interrupted and interruptible
            self.drain_wire()
            if interrupted and not future.done():
                future.cancel()
                raise asyncio.CancelledError
        return future.result()

    def cancel_call(self, active: Active, ident: int, call: Call) -> None:
        if self.active is active and ident in active.calls and not call.cancel_sent:
            call.cancel_sent = call.cancel_pending = True
            self.request(
                active,
                call,
                {
                    "id": self.next_id(),
                    "op": "invoke_cancel",
                    "eval": active.ident,
                    "call": ident,
                },
            )

    def completion(self, frame: Answer, stream: InputStream | None) -> None:
        active = self.active
        if active is None:
            EXIT(1)
        op, call = active.requests.pop(frame["id"])
        active.progress.set()
        if op == "invoke_cancel":
            require("value" in frame and frame["value"] in ("accepted", "already_done"))
            call.cancel_pending = False
            call.settle()
            return
        limits = self.wire.limits
        value = None
        if "error" in frame:
            require(len(encode(frame["error"])) <= limits["metadata_bytes"])
        elif "value" in frame:
            value = frame["value"]
            require(len(encode(value)) <= limits["tool_result_bytes"])
        else:
            assert stream is not None  # The reader opened it for the seal.
            value = parse(stream.verified(), limits["depth"])
        del active.calls[frame["id"]]
        self.send_waiting(active)
        if not call.result.done():
            if "error" in frame:
                error = frame["error"]
                call.result.set_exception(Fault(error["code"], error["message"]))
            else:
                try:
                    value = bindings.result(call.tool, value)
                except (OSError, ValueError, TypeError) as error:
                    call.result.set_exception(error)
                else:
                    call.result.set_result(value)
        call.finished = True
        call.settle()

    def cancel_eval(self, active: Active) -> None:
        active.interrupted = True
        assert active.task is not None  # The eval made it before attach().
        active.task.cancel()

    def drain_wire(self) -> None:
        try:
            while (received := self.wire.poll()) is not None:
                frame, stream = received
                if "op" not in frame:
                    self.completion(frame, stream)
                else:
                    self.reject(frame, "state", "The peer is not idle.")
        except Exception:
            EXIT(1)

    async def user_code(self, source: str, name: str) -> Outcome:
        active = self.active
        assert active is not None  # The eval made it before this task.
        # If the reader registered cancel before this check, do not start code.
        with self.wire.changed:
            if self.wire.interrupted:
                active.interrupted = True
                return "interrupted"
        filename = f"<vis-eval-{active.ident}:{name}>"
        try:
            await evaluation.execute(
                source,
                filename,
                self.namespace,
                partial(
                    evaluation.record,
                    self.namespace,
                    self.definitions,
                    filename=filename,
                    reserved=self.injected,
                ),
                active=active,
            )
        except asyncio.CancelledError:
            return "interrupted"
        except BaseException as error:
            return evaluation.fault(
                error,
                source,
                filename,
                self.wire.limits["metadata_bytes"],
            )
        return "ok"

    async def cleanup(self, active: Active) -> None:
        active.closing = True
        if len(asyncio.all_tasks()) > 1 or active.calls or active.waiting:
            if not active.interrupted:
                active.output.write(
                    "stderr", "[vis] Unfinished eval work was cancelled.\n"
                )
        while active.waiting:
            call = active.waiting.popleft()[0]
            call.result.cancel()
            call.finished = True
            call.settle()
        for ident, call in tuple(active.calls.items()):
            call.result.cancel()
            self.cancel_call(active, ident, call)
        await evaluation.drain_tasks()
        await active.loop.shutdown_asyncgens()
        await active.loop.shutdown_default_executor(timeout=1)
        await evaluation.drain_tasks()
        # Wait for both the original terminal and its cancel ack before proof.
        async with asyncio.timeout(1):
            while active.requests:
                await active.progress.wait()
                active.progress.clear()

    def evaluate(
        self, frame: _types.RuntimeSessionEval, stream: InputStream | None
    ) -> None:
        if self.wire.ticket != frame["id"]:
            self.reject(frame, "state", "Another eval was already admitted.")
            return
        if not self.revision or frame["revision"] != self.revision:
            self.wire.retire(frame["id"])
            self.reject(frame, "revision", "Configure the requested revision first.")
            return
        self.fresh = False
        source = frame["source"]
        if "blob" in source:
            assert stream is not None  # The reader opened it for the seal.
            try:
                text = stream.verified().decode("utf-8", "strict")
            except (OSError, ValueError) as error:
                self.wire.retire(frame["id"])
                self.reject(frame, "blob", error)
                return
        else:
            text = source["text"]
        loop = evaluation.Loop()
        active = self.active = Active(frame["id"], loop, self.wire)
        threads_before = set(threading.enumerate())
        policy = self.platform.policy
        policy.scan_boundary(True)
        name = frame.get("name", "<vis>")
        reusable = False
        result: Outcome
        try:
            with evaluation.redirect(active.output):
                active.task = loop.create_task(self.user_code(text, name))
                self.wire.attach(
                    loop,
                    self.drain_wire,
                    lambda: self.cancel_eval(active),
                    self.sync_interrupt,
                )
                try:
                    result = loop.run_until_complete(active.task)
                except asyncio.CancelledError:
                    result = "interrupted"
                finally:
                    active.interrupted = self.wire.disarm()
                if active.interrupted:
                    result = "interrupted"
                loop.set_task_factory(None)
                loop.run_until_complete(self.cleanup(active))
            with policy.threads:
                reusable = (
                    set(threading.enumerate()) <= threads_before
                    and policy.raw_threads == 0
                    and not asyncio.all_tasks(loop)
                )
        except BaseException:
            result = {
                "code": "runtime-lost",
                "message": "Eval cleanup could not be proved.",
            }
        finally:
            if self.wire.retire(frame["id"]):
                result = "interrupted"
            active.output.detach()
            self.wire.output = None
            policy.scan_boundary(False)
            loop.close()
            self.active = None
        value: EvalValue = {
            "status": result if isinstance(result, str) else "error",
            "reusable": reusable,
            "last_seq": active.output.seq,
            "truncated": active.output.truncated,
        }
        if not isinstance(result, str):
            value["fault"] = result
        self.wire.send({"id": frame["id"], "value": value}, fence=True)
        if not reusable:
            self.wire.finish()

    def active_imports(self) -> set[str]:
        """Only exclude defaults that the session has not rebound."""
        return {k for k, v in default_imports.items() if self.namespace.get(k) is v}

    def configure(self, frame: _types.RuntimeSessionConfigure) -> None:
        revision = frame["revision"]
        if revision <= self.revision:
            self.reject(frame, "revision", "Configure revisions must increase.")
            return
        try:
            catalog = (
                bindings.prepare(frame["tools"]) if "tools" in frame else self.catalog
            )
            if catalog is None:
                raise ValueError("Missing tool declarations.")
            imports = self.active_imports()
            retained = {
                k for k, v in self.injected.items() if self.namespace.get(k) is v
            }
            # A local assignment can shadow an installed tool until del removes it.
            # Only a new tool root can collide with an unrelated session variable.
            existing = self.namespace.keys() - self.injected.keys() - imports
            # New stubs expire aliases and discard edits to the old tool tree.
            names = bindings.build(catalog, revision, self.invoke, existing)
            read, write = self.platform.grants(frame["context"])
        except (ValueError, KeyError, TypeError) as error:
            self.reject(frame, "configure", error)
            return
        for key in (retained | imports) - {"__name__"}:
            self.namespace.pop(key, None)
        context = dict(
            __name__="__vis_session__",
            gather=bindings.gather,
            ctx=frame["context"],
        )
        self.injected = names | context
        self.namespace.update(context)
        for key, value in (default_imports | names).items():
            self.namespace.setdefault(key, value)
        self.platform.policy.read = read
        self.platform.policy.write = write
        ids = catalog.ids
        shell = processes.SERVICES <= ids
        processes.install(
            self.call_sync if shell else None,
            (lambda tool, args: self.invoke(self.revision, tool, args))
            if shell
            else None,
        )
        reader = "read_text" in ids
        bindings.history.install(
            (lambda args: self.invoke(self.revision, "read_text", args))
            if reader
            else None
        )
        if self.reuse_tools:
            self.catalog = catalog
        self.revision = revision
        self.accept(frame)

    def declare(self, definitions: list[tuple[str, str]]) -> Namespace:
        """Re-create the saved imports, helpers and classes."""
        # A saved declaration may intentionally shadow a default import.
        for name in self.active_imports().intersection(dict(definitions)):
            del self.namespace[name]
        evaluation.restore_definitions(
            self.namespace, definitions, self.injected, self.definitions
        )
        return self.namespace

    def transfer(
        self,
        frame: _types.RuntimeSessionCapture | _types.RuntimeSessionRestore,
        stream: InputStream | None,
    ) -> None:
        restore = frame["op"] == "restore"
        if not self.revision or restore and not self.fresh:
            self.reject(
                frame,
                "state",
                "Restore needs a fresh configured peer; capture needs configure.",
            )
            return
        try:
            if frame["op"] == "restore":
                self.fresh = False
                if frame["codec"] != CODEC:
                    raise ValueError("The state codec does not match this peer.")
                assert stream is not None  # The reader opened it for the seal.
                data = stream.verified()
                values, _ = state.restore(data, self.injected, self.declare)
                self.namespace.update(values)
                self.accept(frame)
            else:
                omissions: list[state.Omission] = []
                sink = frame["sink"]
                chunks = state.capture(
                    self.namespace,
                    self.injected.keys() | self.active_imports(),
                    sink["max_bytes"],
                    omissions,
                    self.wire.limits["metadata_bytes"],
                    definitions=self.definitions,
                    bound=self.bound,
                    kept=self.kept,
                )
                self.wire.send_bulk(frame["id"], chunks, sink["max_bytes"])
                self.wire.send({"id": frame["id"], "value": {"omissions": omissions}})
        except (ValueError, TypeError, RecursionError, OSError) as error:
            self.reject(frame, "codec" if restore else "blob", error)
            if restore:
                self.wire.finish()

    def greet(self, frame: _types.RuntimeSessionHello) -> None:
        """Agree on the features and on the lower one of each limit."""
        self.reuse_tools = "reuse-tools" in frame["features"]
        own = by_key(PEER_LIMITS)
        agreed = {
            key: min(offer, own[key]) for key, offer in by_key(frame["limits"]).items()
        }
        # validate() checked that the offer has each key and no other.
        self.wire.limits = agreed  # pyright: ignore[reportAttributeAccessIssue]
        value: _types.RuntimeSessionHelloReplyValue = {
            "protocol_version": 2,
            "role": "session",
            "features": ["reuse-tools"] if self.reuse_tools else [],
            "codec": CODEC,
            "limits": self.wire.limits,
        }
        self.wire.send({"id": frame["id"], "value": value})
        self.hello = True

    def run(self) -> None:
        self.wire.start()
        ready = False
        while True:
            frame, stream = self.wire.get()
            if "op" not in frame:
                EXIT(1)
            if not self.hello:
                if frame["op"] != "hello":
                    EXIT(1)
                self.greet(frame)
                del frame, stream
                continue
            if frame["op"] == "shutdown":
                self.accept(frame)
                self.wire.finish()
            if not ready:
                load_language()
                self.sync_interrupt = evaluation.SyncInterrupt(self.namespace)
                ready = True
            if frame["op"] == "configure":
                self.configure(frame)
            elif frame["op"] == "eval":
                self.evaluate(frame, stream)
            elif frame["op"] == "capture" or frame["op"] == "restore":
                self.transfer(frame, stream)
            else:
                EXIT(1)
            del frame, stream


def main() -> None:
    if (
        sys.implementation.name != "cpython"
        or sys.version_info < (3, 12)
        or "t" in getattr(sys, "abiflags", "")
        or not getattr(sys, "_is_gil_enabled", lambda: True)()
    ):
        raise RuntimeError("The session peer needs GIL-enabled CPython 3.12+.")
    (scratch,) = sys.argv[1:]
    reader, writer = control_pipes()
    platform = Platform(scratch, SOURCE_DIR)
    Peer(Wire(reader, writer), platform).run()


if __name__ == "__main__":
    main()
