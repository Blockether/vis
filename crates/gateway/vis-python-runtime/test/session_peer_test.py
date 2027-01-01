"""Run the direct interpreter against the shared Vis wire fixtures."""

import base64
import gc
import hashlib
import io
import json
import os
import queue
import struct
import subprocess
import sys
import tempfile
import threading
import unittest
import weakref
from pathlib import Path
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]
CONTRACT = ROOT.parents[2] / "contract"
FIXTURES = CONTRACT / "fixtures/runtime-session"
CODEC = {"id": "vis-python-data", "version": 1}
PEER_METADATA_BYTES = 64 << 10
SOCKET_TMP = None if os.name == "nt" else "/tmp"
SHELL = "powershell" if os.name == "nt" else "bash"


def fixtures(kind):
    return {
        name: case["frame"]
        for name, case in json.loads(
            (FIXTURES / f"{kind}.json").read_text(encoding="utf-8")
        ).items()
    }


REPLY_DEFS = {
    "hello": "hello_reply",
    "configure": "ack",
    "eval": "eval_reply",
    "interrupt": "cancel_reply",
    "capture": "capture_reply",
    "restore": "ack",
    "shutdown": "ack",
}


def schema_validator():
    from jsonschema import Draft202012Validator, ValidationError, validators
    from referencing import Registry, Resource

    def max_bytes(_validator, size, value, _schema):
        if isinstance(value, str) and len(value.encode("utf-8")) > size:
            yield ValidationError(f"Use at most {size} UTF-8 bytes.")

    schemas = [
        json.loads(file.read_text(encoding="utf-8"))
        for file in (CONTRACT / "schema").glob("*.json")
    ]
    registry = Registry().with_resources(
        (schema["$id"], Resource.from_contents(schema)) for schema in schemas
    )
    validator = validators.extend(Draft202012Validator, {"x-vis-max-bytes": max_bytes})

    def check(frame, definition=None, file="runtime-session"):
        uri = f"https://vis.blockether.com/schema/{file}.json"
        if definition:
            uri += f"#/$defs/{definition}"
        validator({"$ref": uri}, registry=registry).validate(frame)

    return check


SHELL_REQUESTS = {
    SHELL: "shell_start_request",
    f"{SHELL}_wait": "shell_wait_request",
    f"{SHELL}_operation": "shell_operation_request",
}
BULK_BYTES = 64 << 10
BULK_HEADER = struct.Struct(">QI")


class Host:
    def __init__(
        self, path, python=sys.executable, entry=None, check=None, prelude=None
    ):
        self.check = check
        self.requests = {}
        package = os.environ.get("VIS_PYTHON_SESSION_PACKAGE")
        root = Path(package).resolve() if package else ROOT / "resources"
        entry = entry or root / "vis-python/session_peer.py"
        command = [python, "-I", "-S", "-B"]
        if prelude:
            command += [
                "-c",
                prelude
                + "\nimport runpy, sys\nsys.argv.pop(0)\nrunpy.run_path(sys.argv[0], run_name='__main__')",
            ]
        self.process = subprocess.Popen(
            [*command, entry, str(path)],
            cwd=path,
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
        )
        self.frames = queue.Queue()
        self.timeout = 4
        self.reader = threading.Thread(target=self.read_frames, daemon=True)
        self.reader.start()

    def read_frames(self):
        stream = self.process.stdout
        try:
            while first := stream.read(1):
                if first == b"\0":
                    ident, size = BULK_HEADER.unpack(stream.read(BULK_HEADER.size))
                    assert size <= BULK_BYTES
                    data = stream.read(size)
                    assert len(data) == size
                    self.frames.put((ident, data))
                else:
                    line = first + stream.readline()
                    assert line.endswith(b"\n")
                    self.frames.put(json.loads(line))
        except Exception as error:
            self.frames.put(error)
        finally:
            self.frames.put(None)

    def send_raw(self, payload):
        self.process.stdin.write(payload)
        self.process.stdin.flush()

    def send(self, frame):
        if "op" in frame:
            self.requests[frame["id"]] = frame["op"]
        self.send_raw(json.dumps(frame).encode() + b"\n")

    def next_frame(self):
        try:
            frame = self.frames.get(timeout=self.timeout)
        except queue.Empty as error:
            raise TimeoutError("Peer did not send a frame.") from error
        if isinstance(frame, Exception):
            raise frame
        return frame

    def read(self):
        frame = self.next_frame()
        if self.check and frame is not None:
            definition = None
            if "value" in frame or "error" in frame:
                request = self.requests.pop(frame["id"])
                definition = "error_reply" if "error" in frame else REPLY_DEFS[request]
            self.check(frame, definition)
            if request := SHELL_REQUESTS.get(frame.get("tool")):
                self.check(frame["args"], request, "session-services")
        return frame

    def send_chunk(self, ident, data):
        self.send_raw(b"\0" + BULK_HEADER.pack(ident, len(data)) + data)

    def send_bulk(self, ident, data):
        for start in range(0, len(data), BULK_BYTES):
            self.send_chunk(ident, data[start : start + BULK_BYTES])
        self.send_chunk(ident, b"")

    def read_bulk(self, ident):
        result = bytearray()
        while True:
            got, data = self.next_frame()
            assert got == ident
            if not data:
                return result
            result.extend(data)

    def close(self):
        self.process.stdin.close()
        try:
            self.process.wait(timeout=1)
        except subprocess.TimeoutExpired:
            self.process.kill()
            self.process.wait()
        self.reader.join(timeout=1)
        self.process.stdout.close()


class IdlePeer(unittest.TestCase):
    def setUp(self):
        with patch.object(sys, "path", [str(ROOT / "resources/vis-python"), *sys.path]):
            import session_peer

        self.peer = session_peer

    def test_importing_session_modules_keeps_the_event_loop_of_the_process(self):
        script = """
import asyncio
import sys

def loop_type():
    async def current():
        return type(asyncio.get_running_loop())
    return asyncio.run(current())

before = loop_type()
asyncio.set_event_loop_policy(None)
sys.path.insert(0, sys.argv[1])
import session_bindings
assert loop_type() is before, loop_type()
"""
        result = subprocess.run(
            [
                sys.executable,
                "-W",
                "ignore::DeprecationWarning",
                "-c",
                script,
                str(ROOT / "resources/vis-python"),
            ],
            capture_output=True,
            text=True,
            timeout=30,
        )
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_nested_print_during_send_keeps_output_order(self):
        with patch.object(sys, "path", [str(ROOT / "resources/vis-python"), *sys.path]):
            import session_eval

        frames = []

        def send(frame, **kwargs):
            if not frames:
                frames.append(frame)
                output.write("stderr", "nested")
                output.flush()
            else:
                frames.append(frame)
            return True

        output = session_eval.Output(1, self.peer.PEER_LIMITS, send)
        output.write("stdout", "outer")
        thread = threading.Thread(target=output.detach, daemon=True)
        thread.start()
        thread.join(timeout=1)
        self.assertFalse(thread.is_alive())
        self.assertEqual(
            [(f["seq"], f["stream"], f["text"]) for f in frames],
            [(1, "stdout", "outer"), (2, "stderr", "nested")],
        )

    def test_reader_releases_consumed_stream_before_next_frame(self):
        source = {"bytes": 1, "sha256": hashlib.sha256(b"x").hexdigest()}
        frame = {"op": "restore", "id": 2, "source": source, "codec": CODEC}

        class Reader(io.BytesIO):
            def read(self, size):
                data = super().read(size)
                if size and not data:
                    stream = weakref.ref(wire.poll()[1])
                    gc.collect()
                    self.released = stream() is None
                return data

        reader = Reader(
            json.dumps(frame).encode()
            + b"\n\0"
            + BULK_HEADER.pack(2, 1)
            + b"x\0"
            + BULK_HEADER.pack(2, 0)
        )
        wire = self.peer.Wire(reader, None)
        wire.request_id = 1
        with (
            patch.object(self.peer, "EXIT", sys.exit),
            self.assertRaises(SystemExit) as end,
        ):
            wire.read()
        self.assertEqual(end.exception.code, 0)
        self.assertTrue(reader.released)

    def test_noninterruptible_call_waits_for_reply_after_interrupt(self):
        wire = self.peer.Wire(None, io.BytesIO())
        peer = self.peer.Peer(wire, None)
        wire.interrupted = True

        def wait(ready, timeout=None):
            self.assertFalse(ready())

        with (
            patch.object(peer, "invoke") as invoke,
            patch.object(wire.changed, "wait_for", wait),
        ):
            invoke.return_value.done.side_effect = [False, True]
            invoke.return_value.result.return_value = 42
            self.assertEqual(peer.call_sync("bash_wait", {}, False), 42)

    def test_writer_releases_payload_before_waiting(self):
        class Payload(bytearray):
            pass

        wire = self.peer.Wire(None, io.BytesIO())
        data = Payload(b"{}\n")
        ref = weakref.ref(data)
        wire.control.append((data, False))
        wire.ctrlbytes = len(data)
        del data

        def wait(ready):
            if not ready():
                gc.collect()
                wire.released = ref() is None
                raise SystemExit(0)

        with patch.object(wire.writable, "wait_for", wait):
            with self.assertRaises(SystemExit):
                wire.write()
        self.assertTrue(wire.released)

    def test_bulk_packs_fragments_and_streams_full_frames(self):
        wire = self.peer.Wire(None, None)
        frames = []

        def record(ident, data, *, final=False):
            frames.append((ident, bytes(data)))
            if final and data:
                frames.append((ident, b""))

        wire.send_chunk = record

        def chunks():
            yield b"a"
            yield b"b" * (BULK_BYTES - 1)
            self.assertEqual(len(frames), 1)
            yield b""
            yield b"c"
            yield b"d" * (2 * BULK_BYTES)
            self.assertEqual(len(frames), 3)
            yield b"e"

        wire.send_bulk(7, chunks(), 3 * BULK_BYTES + 2)
        self.assertEqual(
            frames,
            [
                (7, b"a" + b"b" * (BULK_BYTES - 1)),
                (7, b"c" + b"d" * (BULK_BYTES - 1)),
                (7, b"d" * BULK_BYTES),
                (7, b"de"),
                (7, b""),
            ],
        )

    def test_bulk_rejects_an_oversized_fragment_without_ending_the_stream(self):
        wire = self.peer.Wire(None, None)
        with patch.object(wire, "send_chunk") as send:
            with self.assertRaisesRegex(ValueError, "capture limit"):
                wire.send_bulk(7, [b"x" * BULK_BYTES, b"ab"], BULK_BYTES + 1)
            send.assert_called_once_with(7, b"x" * BULK_BYTES)

    def test_bulk_ends_empty_small_and_exact_frames_once(self):
        wire = self.peer.Wire(None, None)
        writes = []

        def consume(ready):
            writes.append(wire.bulk)
            wire.bulk = None
            self.assertTrue(ready())

        with patch.object(wire.changed, "wait_for", consume):
            for size in (0, 5, BULK_BYTES - 1, BULK_BYTES, BULK_BYTES + 1):
                with self.subTest(size=size):
                    data = b"x" * size
                    writes.clear()
                    wire.send_bulk(7, (data[:2], data[2:]), size)
                    expected = b"".join(
                        b"\0" + BULK_HEADER.pack(7, len(chunk)) + chunk
                        for offset in range(0, size, BULK_BYTES)
                        if (chunk := data[offset : offset + BULK_BYTES])
                    )
                    expected += b"\0" + BULK_HEADER.pack(7, 0)
                    self.assertEqual(b"".join(writes), expected)
                    self.assertEqual(len(writes), size // BULK_BYTES + 1)

    def test_large_args_still_obey_the_escaped_byte_limit(self):
        args = {"long": "ą\\\n" * 2048}
        size = len(self.peer.encode(args))
        limits = dict(self.peer.PEER_LIMITS, args_bytes=size)
        self.assertEqual(self.peer.invoke_args(args, limits), self.peer.encode(args))
        with self.assertRaises(ValueError):
            self.peer.invoke_args(args, dict(limits, args_bytes=size - 1))

    def test_inline_args_match_single_frame_encoding_and_limits(self):
        wire = self.peer.Wire(None, None)
        frame = {
            "id": 5,
            "op": "invoke",
            "eval": 1,
            "revision": 1,
            "tool": '"args":[]',
            "args": [],
            "fold_span": {"start": 1, "end": 2},
        }
        args = {"key": ['ł🚀\n"}', None, True, 12.5, '"args":[]']}
        size = len(self.peer.encode(args))
        limits = dict(wire.limits, args_bytes=size, depth=3)
        wire.send(frame, args_json=self.peer.invoke_args(args, limits))
        payload, output = wire.control.pop()
        self.assertFalse(output)
        self.assertEqual(payload, self.peer.encode(dict(frame, args=args)) + b"\n")
        self.assertEqual(wire.ctrlbytes, len(payload))
        for smaller in (dict(limits, depth=2), dict(limits, args_bytes=size - 1)):
            with self.assertRaises(ValueError):
                self.peer.invoke_args(args, smaller)

    def test_peer_releases_frame_before_waiting_for_more_work(self):
        class Frame(dict):
            pass

        class Wire:
            def start(self):
                pass

            def get(self):
                if hasattr(self, "previous"):
                    gc.collect()
                    self.released = self.previous() is None
                    raise StopIteration
                frame = Frame(op="restore")
                self.previous = weakref.ref(frame)
                return frame, None

        wire = Wire()
        peer = self.peer.Peer(wire, None)
        peer.hello = True
        peer.transfer = lambda frame, stream: None
        # On Windows the loop of a session would stay in this process. It opens no
        # connection, so a later test of the SDK could fail.
        with (
            patch("session_eval.install_loop") as install,
            self.assertRaises(StopIteration),
        ):
            peer.run()
        install.assert_called_once()
        self.assertTrue(wire.released)


class SessionPeer(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.valid = fixtures("valid")
        cls.invalid = fixtures("invalid")
        cls.check = staticmethod(schema_validator())

    def test_shared_valid_frames_match_the_schema(self):
        cases = json.loads((FIXTURES / "valid.json").read_text(encoding="utf-8"))
        for name, case in cases.items():
            with self.subTest(name=name):
                self.check(case["frame"], case.get("definition"))

    def host(self, *, hello=True, prelude=None):
        temp = tempfile.TemporaryDirectory(prefix="vis-peer-", dir=SOCKET_TMP)
        self.addCleanup(temp.cleanup)
        host = Host(Path(temp.name), check=self.check, prelude=prelude)
        self.addCleanup(host.close)
        if hello:
            host.send(self.valid["hello"])
            result = host.read()["value"]
            self.assertEqual(result["protocol_version"], 2)
            self.assertEqual(result["role"], "session")
            self.assertEqual(result["codec"], CODEC)
            self.assertEqual(result["features"], [])
            host.send(self.valid["configure"])
            self.assertEqual(host.read(), self.valid["configure ack"])
        return host

    def evaluate(self, host, ident, text, revision=1):
        host.send(
            dict(
                self.valid["inline eval"],
                id=ident,
                source={"text": text},
                revision=revision,
            )
        )

    def read_past_output(self, host, ident, outputs):
        while (frame := host.read()).get("event") == "output":
            self.assertEqual(frame["eval"], ident)
            self.assertEqual(frame["seq"], len(outputs) + 1)
            outputs.append(frame["text"])
        return frame

    def terminal(self, host, ident, outputs=None):
        if outputs is None:
            outputs = []
        frame = self.read_past_output(host, ident, outputs)
        self.assertEqual(frame["id"], ident)
        self.assertEqual(frame["value"]["last_seq"], len(outputs))
        return frame["value"], "".join(outputs)

    def test_the_evaluator_loads_before_the_first_asyncio(self):
        # On Windows, asyncio opens a socket at its import, and the evaluator prevents that.
        # An import sorter puts another module first, and then no jailed session starts there.
        prelude = """
import sys

def evaluator_first(event, args):
    if event == 'import' and args[0] == 'asyncio' and 'session_eval' not in sys.modules:
        raise ImportError('asyncio came before session_eval')

sys.addaudithook(evaluator_first)
"""
        host = self.host(prelude=prelude)
        self.evaluate(host, 3, "print(1)")
        term, output = self.terminal(host, 3)
        self.assertEqual(term["status"], "ok", term)
        self.assertEqual(output, "1\n")

    @unittest.skipUnless(os.name == "nt", "Windows LPAC startup")
    def test_windows_await_without_network_sockets(self):
        prelude = """
import sys

def deny_network(event, args):
    if event == 'import' and args[0] == '_overlapped':
        raise PermissionError('LPAC does not allow the Winsock probe')
    if event == 'socket.__new__':
        raise PermissionError('LPAC does not allow network sockets')

sys.addaudithook(deny_network)
"""
        host = self.host(prelude=prelude)
        self.evaluate(
            host,
            3,
            """
import asyncio
from threading import Thread
await asyncio.sleep(0.01)
result = []
thread = Thread(target=lambda: result.append(asyncio.run(asyncio.sleep(0, result=42))))
thread.start()
thread.join()
print(*result)
""",
        )
        term, output = self.terminal(host, 3)
        self.assertEqual(term["status"], "ok", term)
        self.assertEqual(output, "42\n")

    def test_prompt_recipes_run_against_session_bindings(self):
        answer = {"$text": {"ref": "a", "chars": 5, "preview": "hello"}}
        HISTORY = {
            "session": {"id": "s", "turn_count": 1},
            "turns": [{"position": 1, "answer": answer, "iterations": []}],
        }
        session = json.loads((ROOT / "package/session/vis-runtime.json").read_text())[
            "session"
        ]
        guides = session["presentation"]["guides"]

        def recipe(text, prefix):
            return next(
                part for part in text.split("`")[1::2] if part.startswith(prefix)
            )

        code = "\n".join(
            [
                recipe(session["prompts"]["core"], "tree, hits ="),
                recipe(guides["history"], "s = await read_session"),
                "x = s.turns[0].answer",
                "text = " + recipe(guides["history"], "await x.read()"),
                recipe(guides["council_lead"], "kids ="),
                recipe(guides["council_lead"], "watch ="),
                recipe(guides["council_lead"], "batch ="),
                recipe(guides["council_lead"], "await task.operation"),
                recipe(session["prompts"]["core"], "files = await grep("),
                recipe(session["prompts"]["core"], "hits = await grep("),
                recipe(session["prompts"]["core"], 'print("\\n".join(line for line in'),
                "print(tree, hits, s.turns[0].position, text, batch['done'])",
            ]
        )
        host = self.host()
        calls = [
            ("ls", ["paths", "options"], "files"),
            ("grep", ["query"], "hits"),
            ("read_session", [], HISTORY),
            ("read_text", ["ref", "from"], {"text": "hello", "next": None}),
            ("council.run", ["tasks"], [{"id": "child"}]),
            ("council.changed", [], {"id": "watch"}),
            ("task.wait", ["handles", "mode"], {"done": [0]}),
            ("task.operation", ["handle", "operation"], True),
        ]
        tools = [
            {
                "id": name,
                "path": name.split("."),
                "is_built_in": True,
                "params": [
                    {"name": p, "kind": "positional_or_keyword", "required": True}
                    for p in params
                ],
            }
            for name, params, _ in calls
        ]
        host.send(dict(self.valid["configure"], id=4, revision=2, tools=tools))
        self.assertEqual(host.read(), {"id": 4, "value": {}})
        self.evaluate(host, 5, code, revision=2)
        for name, _, reply in calls:
            request = host.read()
            assert request is not None
            self.assertEqual(request.get("tool"), name, request)
            if name == "ls":
                self.assertEqual(
                    request["args"], {"paths": "src", "options": {"depth": 2}}
                )
            if name == "grep":
                self.assertEqual(
                    request["args"],
                    {
                        "query": "TODO",
                        "paths": ["src"],
                        "include": ["*.py"],
                        "context": 0,
                        "limit": 30,
                    },
                )
            if name == "task.wait":
                self.assertEqual(
                    request["args"],
                    {"handles": [{"id": "child"}, {"id": "watch"}], "mode": "first"},
                )
            host.send({"id": request["id"], "value": reply})
        counts = host.read()
        assert counts is not None
        self.assertEqual(counts["tool"], "grep")
        self.assertEqual(
            counts["args"], {"query": ["TODO", "FIXME"], "is_files_only": True}
        )
        host.send({"id": counts["id"], "value": "counts"})
        outputs: list[str] = []
        kept = self.read_past_output(host, 5, outputs)
        self.assertEqual(kept["args"], {"query": "timeout", "paths": ["src"]})
        host.send({"id": kept["id"], "value": "a hit\na test hit\nb hit"})
        result, output = self.terminal(host, 5, outputs)
        self.assertEqual(
            output,
            "a hit\nb hit\nfiles a hit\na test hit\nb hit 1 hello [0]\n",
            result,
        )

    def test_mcp_tools_bind_natively_past_the_metadata_limit(self):
        host = self.host()
        doc = "Fetch messages.\n\n" + "x" * 2000
        tools = [
            {
                "id": f"imcp.tool_{n}",
                "path": ["imcp", f"tool_{n}"],
                "is_built_in": False,
                "params": [],
                "doc": doc,
            }
            for n in range(60)
        ]
        tools.append(
            {
                "id": "imcp.messages_fetch",
                "path": ["imcp", "messages_fetch"],
                "is_built_in": False,
                "params": [
                    {"name": "chat", "kind": "positional_or_keyword", "required": True},
                    {"name": "limit", "kind": "keyword_only", "required": False},
                    {"name": "extra", "kind": "var_keyword", "required": False},
                ],
                "doc": doc,
            }
        )
        tools.append(
            {
                "id": "apropos",
                "path": ["apropos"],
                "is_built_in": True,
                "params": [
                    {"name": n, "kind": "positional_or_keyword", "required": True}
                    for n in ("facts", "pattern")
                ],
            }
        )
        configure = dict(self.valid["configure"], id=4, revision=2, tools=tools)
        self.assertGreater(len(json.dumps(configure)), 64 << 10)
        host.send(configure)
        self.assertEqual(host.read(), {"id": 4, "value": {}})
        code = "r = await imcp.messages_fetch('c1', limit=5)\nprint(r)"
        self.evaluate(host, 5, code, revision=2)
        request = host.read()
        self.assertEqual(request["tool"], "imcp.messages_fetch")
        self.assertEqual(request["args"], {"chat": "c1", "limit": 5})
        host.send({"id": request["id"], "value": "ok"})
        result, output = self.terminal(host, 5)
        self.assertEqual(output, "ok\n", result)
        self.evaluate(host, 6, "await apropos('messages')", revision=2)
        request = host.read()
        self.assertEqual(request["tool"], "apropos")
        facts = json.loads(host.read_bulk(request["id"]))["facts"]
        self.assertIn("imcp.messages_fetch", facts["names"])
        self.assertTrue(
            facts["docs"]["imcp.messages_fetch"].startswith("Fetch messages.")
        )
        self.assertEqual(
            facts["sigs"]["imcp.messages_fetch"], "(chat, *, limit=None, **extra)"
        )

    def test_prompt_teaches_public_file_shell_and_async_calls(self):
        descriptor = json.loads((ROOT / "package/session/vis-runtime.json").read_text())
        prompts = descriptor["session"]["prompts"]
        for example in ("await show(", "await edit(", "(await doc(", "import once"):
            self.assertIn(example, prompts["core"])
        self.assertIn("print(sorted(globals()))", prompts["core"])
        self.assertIn("`print(inspect.signature(helper))`", prompts["core"])
        self.assertIn('ctx["filesystem"]', prompts["core"])
        self.assertIn('Path("~/file").expanduser()', prompts["core"])
        self.assertIn("files -> `grep`, `show`, `ls`", prompts["core"])
        self.assertIn("in a variable. Print only the lines", prompts["core"])
        for example in (
            'await gather({{shell}}("git status"), grep("TODO"))',
            "await {{shell}}(",
            "await r.wait()",
            "{{shell}}.wait([a,b], timeout=30)",
            "{{shell}}.list()",
        ):
            self.assertIn(example, prompts["capabilities"])
        self.assertIn(
            "r = await {{shell}}(command)`. `print(r)`", prompts["capabilities"]
        )
        self.assertIn("in r.stdout.splitlines()", prompts["capabilities"])

    def named_roots(self, names=("project", "library", "other")):
        """Named directories outside the scratch, each with one readable file."""
        base = tempfile.TemporaryDirectory(prefix="vis-roots-")
        self.addCleanup(base.cleanup)
        root = Path(base.name)
        for name in names:
            (root / name).mkdir()
            (root / name / "note.txt").write_text("read me", encoding="utf-8")
        return root, {name: {"path": str(root / name)} for name in names}

    def context(self, roots, grants, **extra):
        """The whole snapshot a configure carries before a block."""
        return {
            "session": {"id": "example", "root": "project", "runtime": "python"},
            "filesystem": roots,
            "access": {
                "jailed": False,
                "changes_require": "reload",
                "filesystem": grants,
            },
            "shells": {},
            "apps": {},
            "extensions": {},
            **extra,
        }

    def test_session_context_grants_the_named_roots(self):
        host = self.host()
        _, roots = self.named_roots()
        roots["library"]["metadata"] = {"label": "Library"}
        context = self.context(
            roots,
            {"project": "read-write", "library": "read-only"},
            extra_domain={"facts": [1, None]},
        )
        host.send(dict(self.valid["configure"], id=3, revision=2, context=context))
        self.assertEqual(host.read(), {"id": 3, "value": {}})
        self.evaluate(host, 4, "print(json.dumps(ctx))", revision=2)
        self.assertEqual(json.loads(self.terminal(host, 4)[1]), context)
        probe = """
def probe(name):
    path = Path(ctx["filesystem"][name]["path"], "note.txt")
    try:
        print(path.read_text())
        path.write_text("updated")
        print(path.read_text())
    except PermissionError:
        print("refused")
for name in ("project", "library", "other"):
    probe(name)
"""
        self.evaluate(host, 5, probe, revision=2)
        self.assertEqual(
            self.terminal(host, 5)[1], "read me\nupdated\nread me\nrefused\nrefused\n"
        )
        revoked = self.context(roots, {"project": "read-only"})
        host.send(dict(self.valid["configure"], id=6, revision=3, context=revoked))
        self.assertEqual(host.read(), {"id": 6, "value": {}})
        self.evaluate(host, 7, probe, revision=3)
        self.assertEqual(
            self.terminal(host, 7)[1], "updated\nrefused\nrefused\nrefused\n"
        )

    def test_malformed_capabilities_preserve_context_and_grants(self):
        host = self.host()
        root, roots = self.named_roots()
        good = self.context(roots, {"library": "read-only"})
        host.send(dict(self.valid["configure"], id=3, revision=2, context=good))
        self.assertEqual(host.read(), {"id": 3, "value": {}})
        bad = self.context(roots, {"project": "read-write"})
        cases = {
            "dangling grant": self.context(
                roots, {"project": "read-write", "missing": "read-only"}
            ),
            "unknown mode": self.context(roots, {"project": "read"}),
            "non-string mode": self.context(roots, {"project": []}),
            "invalid access": {**bad, "access": None},
            "invalid grants": {**bad, "access": {"filesystem": []}},
            "invalid filesystem": {**bad, "filesystem": None},
            "blank ID": self.context({" ": roots["project"]}, {" ": "read-write"}),
            "shared path": {**bad, "filesystem": {**roots, "other": roots["project"]}},
        }
        for row in (
            None,
            {},
            {"path": 1},
            {"path": "relative"},
            {"path": str(root) + "\0"},
        ):
            cases[f"invalid root {row!r}"] = {**bad, "filesystem": {"project": row}}
        probe = f"""
print(json.dumps(ctx))
print(Path({str(root / "library")!r}, "note.txt").read_text())
try:
    Path({str(root / "project")!r}, "note.txt").read_text()
except PermissionError:
    print("refused")
"""
        for i, (name, context) in enumerate(cases.items()):
            with self.subTest(name=name):
                request = 4 + 2 * i
                host.send(
                    dict(
                        self.valid["configure"], id=request, revision=3, context=context
                    )
                )
                reply = host.read()
                self.assertEqual(reply["id"], request)
                self.assertEqual(reply["error"]["code"], "configure")
                self.evaluate(host, request + 1, probe, revision=2)
                snapshot, *lines = self.terminal(host, request + 1)[1].splitlines()
                self.assertEqual(json.loads(snapshot), good)
                self.assertEqual(lines, ["read me", "refused"])

    def test_missing_grants_revoke_access_even_with_root_and_cwd(self):
        root, roots = self.named_roots()
        project = roots["project"]["path"]
        probe = f"print(Path({project!r}, 'note.txt').read_text())"
        for context in (
            {},
            {"filesystem": roots, "cwd": project},
            self.context(roots, {}),
        ):
            with self.subTest(context=context):
                host = self.host()
                good = self.context(roots, {"project": "read-only"})
                host.send(dict(self.valid["configure"], id=3, revision=2, context=good))
                self.assertEqual(host.read(), {"id": 3, "value": {}})
                self.evaluate(host, 4, probe, revision=2)
                self.assertEqual(self.terminal(host, 4)[1], "read me\n")
                host.send(
                    dict(self.valid["configure"], id=5, revision=3, context=context)
                )
                self.assertEqual(host.read(), {"id": 5, "value": {}})
                self.evaluate(host, 6, probe, revision=3)
                self.assertIn(
                    "PermissionError", str(self.terminal(host, 6)[0]["fault"])
                )

    def test_shell_lists_gets_and_removes_by_id(self):
        nl = chr(10)
        host = self.shell_host()
        name = SHELL
        self.evaluate(
            host,
            5,
            nl.join(
                [
                    f"ids = await {name}.list()",
                    f"job = await {name}.get('t7')",
                    "print(ids, job.returncode, job.stdout[4:])",
                    f"print(await {name}.remove('t7'))",
                ]
            ),
            revision=2,
        )
        listed = host.read()
        self.assertEqual(listed["tool"], f"{SHELL}_operation")
        self.assertEqual(listed["args"], {"operation": "list", "options": {}})
        host.send({"id": listed["id"], "value": ["t7", "t9"]})
        got = host.read()
        self.assertEqual(got["args"], {"operation": "get", "options": {"id": "t7"}})
        host.send(
            {
                "id": got["id"],
                "value": {
                    "id": "t7",
                    "token": "owned",
                    "snapshot": {"status": "running"},
                },
            }
        )
        logs = host.read()
        self.assertEqual(logs["args"]["handle"], {"id": "t7", "token": "owned"})
        self.assertEqual(
            logs["args"]["options"],
            {
                "stream": "stdout",
                "offset": 0,
                "limit": 256 * 1024,
            },
        )
        page = {"text": "the page", "next": 8, "size": 8}
        host.send({"id": logs["id"], "value": page})
        outputs = []
        removed = self.read_past_output(host, 5, outputs)
        self.assertEqual(
            removed["args"], {"operation": "remove", "options": {"id": "t7"}}
        )
        host.send({"id": removed["id"], "value": True})
        result, output = self.terminal(host, 5, outputs)
        self.assertEqual(
            output, nl.join(["['t7', 't9'] None page", "True"]) + nl, result
        )

    def test_shell_list_forwards_options_and_preserves_summary_objects(self):
        host = self.shell_host()
        name = SHELL
        code = f"""
print(json.dumps(await {name}.list(summary=True, status="running", limit=2, offset=3)))
print(await {name}.list(status="finished", limit=1, offset=0))
"""
        self.evaluate(host, 5, code, revision=2)
        summaries = [{"id": "t9", "status": "running", "started_at": 123, "exit": None}]
        outputs = []
        for options, rows in (
            (
                {"summary": True, "status": "running", "limit": 2, "offset": 3},
                summaries,
            ),
            ({"status": "finished", "limit": 1, "offset": 0}, ["t7"]),
        ):
            listed = self.read_past_output(host, 5, outputs)
            self.assertEqual(listed["tool"], f"{SHELL}_operation")
            self.assertEqual(listed["args"], {"operation": "list", "options": options})
            host.send({"id": listed["id"], "value": rows})
        summary, ids = self.terminal(host, 5, outputs)[1].splitlines()
        self.assertEqual(json.loads(summary), summaries)
        self.assertEqual(ids, "['t7']")

    def test_shell_list_leaves_option_validation_to_host(self):
        host = self.shell_host()
        host.check = None  # The options are wrong.
        name = SHELL
        options = {"status": "unknown", "limit": 0, "offset": -1}
        self.evaluate(host, 5, f"await {name}.list(**{options!r})", revision=2)
        listed = host.read()
        self.assertEqual(listed["args"], {"operation": "list", "options": options})
        error = {"code": "tool", "message": "Invalid list options."}
        host.send({"id": listed["id"], "error": error})
        result, _ = self.terminal(host, 5)
        self.assertIn(error["message"], result["fault"]["message"])

    def test_shell_list_rejects_ids_in_summary_mode(self):
        host = self.shell_host()
        name = SHELL
        self.evaluate(host, 5, f"await {name}.list(summary=True)", revision=2)
        listed = host.read()
        host.send({"id": listed["id"], "value": ["t7"]})
        result, _ = self.terminal(host, 5)
        self.assertIn("summary objects", result["fault"]["message"])

    def test_shell_refuses_a_service_that_answers_the_wrong_type(self):
        host = self.shell_host()
        name = SHELL
        self.evaluate(host, 5, f"await {name}.list()", revision=2)
        listed = host.read()
        host.send({"id": listed["id"], "value": ["t7", 9]})
        result, _ = self.terminal(host, 5)
        self.assertIn("exact task IDs", result["fault"]["message"])

    def test_imports_and_helpers_survive_blocks(self):
        host = self.host()
        self.evaluate(host, 3, "import math\nasync def poll(): return math.isqrt(81)")
        self.assertEqual(self.terminal(host, 3)[0]["status"], "ok")
        self.evaluate(host, 4, "print(await poll(), math.isqrt(16))")
        self.assertEqual(self.terminal(host, 4)[1], "9 4\n")

    def test_subscript_before_await_explains_how_to_slice(self):
        host = self.host()
        self.evaluate(
            host,
            3,
            """reply = demo.say('hello')
try:
    reply[:2]
except TypeError as error:
    print(error)
print((await reply)[:2])""",
        )
        call = host.read()
        host.send({"id": call["id"], "value": "hello"})
        result, output = self.terminal(host, 3)
        self.assertEqual(result["status"], "ok")
        self.assertIn("(await", output)
        self.assertTrue(output.endswith("he\n"))

    def test_namespace_stdout_and_utf8_fault(self):
        host = self.host()
        self.evaluate(host, 3, 'x = "hé"; print(x)')
        term, output = self.terminal(host, 3)
        self.assertEqual(output, "hé\n")
        self.assertEqual(term["status"], "ok")
        self.assertNotIn("value", term)
        self.evaluate(host, 4, "x")
        self.assertEqual(self.terminal(host, 4)[1], "")
        self.evaluate(host, 5, '"é"; x[99]')
        result, _ = self.terminal(host, 5)
        self.assertEqual(result["status"], "error")
        self.assertEqual(result["fault"]["span"], {"start": 6, "end": 11})
        self.evaluate(host, 6, '"é"\r\n"é"; x + )')
        result, _ = self.terminal(host, 6)
        self.assertEqual(result["fault"]["code"], "syntax")
        self.assertEqual(result["fault"]["span"], {"start": 16, "end": 16})

    def test_a_fault_names_the_failed_code_outside_the_block(self):
        host = self.host()

        def fault(ident, source):
            self.evaluate(host, ident, source)
            result, _ = self.terminal(host, ident)
            return result.get("fault")

        module = (
            "def outer(row):\n    return inner(row)\n\n\n"
            'def inner(row):\n    value = row["price"]\n    return value\n'
        )
        helper = "import json\ndef read(row):\n    size = len(row)\n    return row['price'] * size"
        files = {"helpmod.py": module, "broken.py": "a = 1\nb = = 2\n"}
        setup = f"for name, text in {files!r}.items():\n    open(name, 'w').write(text)"
        self.assertIsNone(
            fault(3, f"{helper}\n{setup}\nimport sys; sys.path.insert(0, '.')")
        )
        price = '    value = row["price"]'
        cases = [
            # A helper of an earlier block. Its line numbers mean nothing to the agent.
            (
                'read({"a": 1})',
                "KeyError: 'price'",
                {
                    "name": "read",
                    "text": helper.partition("\n")[2],
                    "start_line": 1,
                    "line": 3,
                },
            ),
            # The deepest line of an imported project file, not its caller.
            (
                'import helpmod; helpmod.outer({"a": 1})',
                "KeyError: 'price'",
                {
                    "name": "inner",
                    "path": "helpmod.py",
                    "text": f"def inner(row):\n{price}\n    return value",
                    "start_line": 5,
                    "line": 6,
                },
            ),
            # Source text that is not this block.
            (
                "import broken",
                "SyntaxError: invalid syntax",
                {
                    "path": "broken.py",
                    "text": "a = 1\nb = = 2",
                    "start_line": 1,
                    "line": 2,
                },
            ),
            # The agent repaired one line. The file on disk is what counts.
            (
                "Path('broken.py').write_text('a = 1\\nb = 2\\nc = = 3\\n')\nimport broken",
                "SyntaxError: invalid syntax",
                {
                    "path": "broken.py",
                    "text": "a = 1\nb = 2\nc = = 3",
                    "start_line": 1,
                    "line": 3,
                },
            ),
            (
                "import ast; ast.parse('a = 1\\nb = = 2')",
                "SyntaxError: invalid syntax",
                {"path": "<unknown>", "text": "b = = 2", "start_line": 2, "line": 2},
            ),
            (
                "import ast; ast.parse('b = = 2', '')",
                "SyntaxError: invalid syntax",
                {"path": "<unknown>", "text": "b = = 2", "start_line": 1, "line": 1},
            ),
            # The span of the block already names these places.
            ("1 / 0", "ZeroDivisionError: division by zero", None),
            (
                "def local():\n    return [][0]\nlocal()",
                "IndexError: list index out of range",
                None,
            ),
            # The code of a library says nothing about the mistake.
            (
                "json.loads('x')",
                "JSONDecodeError: Expecting value: line 1 column 1 (char 0)",
                None,
            ),
        ]
        for ident, (source, message, outside) in enumerate(cases, start=4):
            with self.subTest(source=source):
                result = fault(ident, source)
                self.assertEqual(result["message"], message)
                self.assertEqual(result.get("outside"), outside)
                self.assertIn("span", result)

    def test_a_very_long_error_fits_the_limit_of_the_host(self):
        host = self.host()
        limit = PEER_METADATA_BYTES
        for ident, text in enumerate(('"x" * 100_000', '"\\0" * 100_000'), start=3):
            self.evaluate(host, ident, f"raise ValueError({text})")
            fault = self.terminal(host, ident)[0]["fault"]
            size = len(json.dumps(fault, ensure_ascii=False).encode())
            self.assertLessEqual(size, limit)
            self.assertGreater(size, limit // 4)

    def test_a_syntax_error_without_an_end_keeps_its_place(self):
        # Python gives this error the end offset 0.
        host = self.host()
        self.evaluate(host, 3, "a = 1\nx = 1\\n y")
        result, _ = self.terminal(host, 3)
        self.assertEqual(result["fault"]["span"], {"start": 12, "end": 12})

    def test_eager_gather_order_and_interrupt_reuse(self):
        host = self.host()
        self.evaluate(
            host,
            3,
            'a = demo.say("first"); b = demo.say("second"); print(await gather(a, b))',
        )
        first, second = host.read(), host.read()
        self.assertEqual(first, dict(self.valid["invoke"], args={"value": "first"}))
        host.send({"id": second["id"], "value": "two"})
        host.send({"id": first["id"], "value": "one"})
        self.assertEqual(self.terminal(host, 3)[1], "['one', 'two']\n")
        self.evaluate(host, 4, 'saved = 42; await demo.say("park")')
        invoke = host.read()
        host.send(self.valid["interrupt"])
        self.assertEqual(host.read(), self.valid["interrupt reply"])
        cancel = host.read()
        self.assertEqual(cancel["call"], invoke["id"])
        host.send({"id": cancel["id"], "value": "accepted"})
        host.send(
            {
                "id": invoke["id"],
                "error": {"code": "cancelled", "message": "Cancelled."},
            }
        )
        result, _ = self.terminal(host, 4)
        self.assertEqual((result["status"], result["reusable"]), ("interrupted", True))
        self.evaluate(host, 6, "print(saved)")
        self.assertEqual(self.terminal(host, 6)[1], "42\n")

    def test_inherited_pipe_hello_with_all_sockets_denied(self):
        host = self.host(
            prelude="""
import sys

def deny_socket(event, args):
    if event == 'socket.__new__':
        raise PermissionError(event)

sys.addaudithook(deny_socket)
"""
        )
        self.evaluate(host, 3, "import os; os.write(1, b'not a frame'); print('frame')")
        self.assertEqual(self.terminal(host, 3)[1], "frame\n")
        host.send({"id": 4, "op": "shutdown"})
        self.assertEqual(host.read(), {"id": 4, "value": {}})
        self.assertIsNone(host.read())

    def test_language_result_prints_sdk_text_and_exposes_flat_fields(self):
        host = self.host()
        tool = {
            "id": "py.repl_status",
            "path": ["py", "repl_status"],
            "is_built_in": False,
            "params": [],
        }
        host.send(dict(self.valid["configure"], id=4, revision=2, tools=[tool]))
        self.assertEqual(host.read(), {"id": 4, "value": {}})
        self.evaluate(
            host,
            5,
            "r = await py.repl_status()\n"
            "print(r)\n"
            "print(r.state, r['state'], 'text' not in r and not hasattr(r, 'text'))",
            revision=2,
        )
        call = host.read()
        self.assertEqual(call["tool"], tool["id"])
        host.send(
            {
                "id": call["id"],
                "value": {"language": "python", "state": "ready", "text": "SDK ready"},
            }
        )
        term, output = self.terminal(host, 5)
        self.assertEqual(term["status"], "ok", term)
        self.assertEqual(output, "SDK ready\nready ready True\n")

    def test_invoke_accepts_paths_and_explains_invalid_arguments(self):
        host = self.host()
        self.evaluate(
            host,
            3,
            "from pathlib import Path\nawait demo.say({'files': [Path('lib.rs')]})",
        )
        call = host.read()
        self.assertEqual(call.get("args"), {"value": {"files": ["lib.rs"]}})
        host.send({"id": call["id"], "value": "ok"})
        self.terminal(host, 3)
        for ident, (arg, reason) in enumerate(
            [
                ("b'private'", "bytes"),
                ("'x' * 1048576", "1048576"),
                ("float('nan')", "finite"),
            ],
            start=4,
        ):
            self.evaluate(
                host,
                ident,
                f"try: await demo.say({arg})\nexcept Exception as e: print(e)",
            )
            message = self.terminal(host, ident)[1]
            self.assertIn("say:", message)
            self.assertIn(reason, message)
            self.assertNotIn("private", message)

    def test_calls_past_the_pending_limit_wait_for_a_free_slot(self):
        host = self.host()
        self.evaluate(host, 3, "print(await gather(*[demo.say(i) for i in range(20)]))")
        first = [host.read() for _ in range(16)]
        self.assertEqual([c["args"]["value"] for c in first], list(range(16)))
        for call in first:
            host.send({"id": call["id"], "value": call["args"]["value"]})
        for _ in range(4):
            call = host.read()
            self.assertEqual(call.get("op"), "invoke", call)
            host.send({"id": call["id"], "value": call["args"]["value"]})
        term, output = self.terminal(host, 3)
        self.assertEqual(term["status"], "ok", term)
        self.assertEqual(output, f"{list(range(20))}\n")

    def test_an_interrupt_drops_calls_that_wait_for_a_slot(self):
        host = self.host()
        self.evaluate(host, 3, "await gather(*[demo.say(i) for i in range(20)])")
        first = [host.read() for _ in range(16)]
        host.send({"id": 4, "op": "interrupt", "eval": 3, "reason": "user"})
        frames = []
        while len([f for f in frames if f.get("op") == "invoke_cancel"]) < 16:
            frame = host.read()
            frames.append(frame)
            if frame.get("op") == "invoke_cancel":
                host.send({"id": frame["id"], "value": "accepted"})
                host.send(
                    {
                        "id": frame["call"],
                        "error": {"code": "cancelled", "message": "x"},
                    }
                )
        self.assertFalse([f for f in frames if f.get("op") == "invoke"], frames)
        self.assertEqual(
            {f["call"] for f in frames if f.get("op") == "invoke_cancel"},
            {c["id"] for c in first},
        )
        term, _ = self.terminal(host, 3)
        self.assertEqual(term["status"], "interrupted", term)

    def test_large_tool_arguments_and_result_share_the_pipe(self):
        host = self.host()
        self.evaluate(host, 3, "print(len(await demo.say('x' * 70000)))")
        invoke = host.read()
        self.assertNotIn("args", invoke)
        raw = host.read_bulk(invoke["id"])
        self.assertEqual(len(json.loads(raw)["value"]), 70000)
        self.assertEqual(
            invoke["args_blob"],
            {"bytes": len(raw), "sha256": hashlib.sha256(raw).hexdigest()},
        )
        result = json.dumps("y" * 70000).encode()
        host.send(
            {
                "id": invoke["id"],
                "value_blob": {
                    "bytes": len(result),
                    "sha256": hashlib.sha256(result).hexdigest(),
                },
            }
        )
        host.send_bulk(invoke["id"], result)
        self.assertEqual(self.terminal(host, 3)[1], "70000\n")

    def test_bulk_chunks_use_the_contract_and_allow_control_between_chunks(self):
        pipe = json.loads((FIXTURES / "pipe.json").read_text(encoding="utf-8"))
        chunk = bytes.fromhex(pipe["chunk"]["frame_hex"])
        data = bytes.fromhex(pipe["chunk"]["data_hex"])
        end = bytes.fromhex(pipe["end"]["frame_hex"])
        host = self.host()
        host.send(
            {
                "id": 4,
                "op": "eval",
                "revision": 1,
                "source": {
                    "blob": {
                        "bytes": len(data),
                        "sha256": hashlib.sha256(data).hexdigest(),
                    }
                },
            }
        )
        host.send_raw(chunk)
        host.send({"id": 5, "op": "interrupt", "eval": 4, "reason": "user"})
        self.assertEqual(host.read(), {"id": 5, "value": "accepted"})
        host.send_raw(end)
        self.assertEqual(self.terminal(host, 4)[0]["status"], "interrupted")

    def test_oversize_chunk_is_fatal_before_reading_payload(self):
        pipe = json.loads((FIXTURES / "pipe.json").read_text(encoding="utf-8"))
        host = self.host()
        host.send(
            {
                "id": 4,
                "op": "eval",
                "revision": 1,
                "source": {"blob": {"bytes": 70000, "sha256": "0" * 64}},
            }
        )
        host.send_raw(bytes.fromhex(pipe["oversize_header_hex"]))
        self.assertIsNone(host.read())
        self.assertNotEqual(host.process.wait(timeout=1), 0)

    def test_restore_sealed_data_and_omit_code(self):
        host = self.host()
        self.evaluate(host, 3, 'saved = (b"hi", {3: "é"}); fun = lambda: None')
        self.terminal(host, 3)
        host.send({"id": 4, "op": "capture", "sink": {"max_bytes": 1024}})
        data = host.read_bulk(4)
        omissions = host.read()["value"]["omissions"]
        self.assertEqual([x["name"] for x in omissions], ["fun"])
        host = self.host()
        seal = {
            "bytes": len(data),
            "sha256": hashlib.sha256(data).hexdigest(),
        }
        host.send({"id": 3, "op": "restore", "source": seal, "codec": CODEC})
        host.send_bulk(3, data)
        self.assertEqual(host.read(), {"id": 3, "value": {}})
        self.evaluate(host, 4, "print(saved)")
        self.assertEqual(self.terminal(host, 4)[1], "(b'hi', {3: 'é'})\n")

        self.evaluate(host, 5, "fun()")
        fault = self.terminal(host, 5)[0]["fault"]
        self.assertIn("name 'fun' is not defined", fault["message"])
        self.evaluate(host, 6, "def fun(): return 42")
        self.assertEqual(self.terminal(host, 6)[0]["status"], "ok")
        self.evaluate(host, 7, "print(fun())")
        self.assertEqual(self.terminal(host, 7)[1], "42\n")

    def test_rejects_malformed_and_duplicate_frames(self):
        for name in (
            "wrong role",
            "unknown request",
            "unknown hello feature key",
            "unsafe id",
        ):
            with self.subTest(name=name):
                host = self.host(hello=False)
                host.send(self.invalid[name])
                self.assertIsNone(host.read())
        host = self.host()
        host.send_raw(b'{"id":3,"id":4,"op":"shutdown"}\n')
        self.assertIsNone(host.read())

    def test_package_has_only_peer_sources_and_relocatable_cache(self):
        with tempfile.TemporaryDirectory() as temp:
            package = Path(temp) / "package"
            subprocess.run(
                [sys.executable, ROOT / "build-package.py", "macos-arm64", package],
                check=True,
            )
            descriptor = json.loads((package / "vis-runtime.json").read_text())
            self.assertEqual(
                descriptor["version"], (ROOT / "VIS_PYTHON_VERSION").read_text().strip()
            )
            self.assertEqual(descriptor["protocols"], {"session": 2, "extension": 1})
            self.assertEqual(
                descriptor["session"]["state"],
                {
                    "format_id": CODEC["id"],
                    "format_version": CODEC["version"],
                },
            )
            self.assertEqual(
                {entry.name for entry in package.iterdir()},
                {
                    "LICENSE",
                    "extension",
                    "vis-runtime.json",
                    "vis-tests.json",
                    "vis-python",
                },
            )
            self.assertEqual(
                {entry.name for entry in (package / "vis-python").iterdir()},
                {
                    "__pycache__",
                    "session_peer.py",
                    "session_bindings.py",
                    "session_contract.py",
                    "session_display.py",
                    "session_history.py",
                    "session_eval.py",
                    "session_platform.py",
                    "session_policy.py",
                    "session_processes.py",
                    "session_source.py",
                    "session_state.py",
                    "vis_bytecode.py",
                    "vis_pipes.py",
                },
            )
            self.assertTrue((package / "extension/sdk-files.txt").is_file())
            package = package.rename(Path(temp) / "relocated")
            sources = package / "vis-python"
            (cache,) = (sources / "__pycache__").glob("session_eval.*.pyc")
            # Keep the checked header intact but make the body unreadable.
            cache.write_bytes(cache.read_bytes()[:16] + b"invalid")
            with tempfile.TemporaryDirectory(
                dir=SOCKET_TMP, prefix="vis-peer-"
            ) as scratch:
                host = Host(
                    Path(scratch), entry=sources / "session_peer.py", check=self.check
                )
                try:
                    host.send(self.valid["hello"])
                    self.assertEqual(host.read()["value"]["codec"], CODEC)
                    host.send(self.valid["configure"])
                    self.assertEqual(host.read(), self.valid["configure ack"])
                    self.evaluate(host, 3, "print('relocated')")
                    self.assertEqual(self.terminal(host, 3)[1], "relocated\n")
                    host.send({"id": 4, "op": "shutdown"})
                    self.assertEqual(host.read(), {"id": 4, "value": {}})
                    self.assertIsNone(host.read())
                finally:
                    host.close()

    def test_sync_loops_interrupt_and_keep_mutations(self):
        for loop in (
            "while True: pass",
            "while True: time.sleep(0.01)",
            "exec('while True: pass')",
        ):
            with self.subTest(loop=loop):
                host = self.host()
                self.evaluate(host, 3, "saved = 7")
                self.assertEqual(self.terminal(host, 3)[0]["status"], "ok")
                self.evaluate(
                    host,
                    4,
                    "import sys, time\nsaved = 9\nsys.stdout.write('entered')\n"
                    f"try:\n    {loop}\nexcept Exception:\n    saved = 0",
                )
                self.assertEqual(host.read()["text"], "entered")
                host.timeout = 0.25
                host.send(self.valid["interrupt"])
                self.assertEqual(host.read(), self.valid["interrupt reply"])
                result = host.read()["value"]
                self.assertEqual(
                    (result["status"], result["reusable"]), ("interrupted", True)
                )
                self.assertEqual(result["last_seq"], 1)
                host.timeout = 4
                self.evaluate(host, 6, "print(saved)")
                self.assertEqual(self.terminal(host, 6)[1], "9\n")

    def test_native_stall_acks_interrupt_without_claiming_reuse(self):
        host = self.host()
        self.evaluate(
            host, 4, "import sys, time; sys.stdout.write('entered'); time.sleep(10)"
        )
        self.assertEqual(host.read()["text"], "entered")
        host.send(self.valid["interrupt"])
        self.assertEqual(host.read(), self.valid["interrupt reply"])
        host.timeout = 0.1
        with self.assertRaises(TimeoutError):
            host.read()
        host.process.kill()
        self.assertIsNone(host.read())

    def test_gather_keeps_failures_in_their_slots_and_waits_for_siblings(self):
        host = self.host()
        self.evaluate(
            host,
            3,
            """
first, second = await gather(demo.say('fail'), demo.say('park'))
print(type(first).__name__, first, second)
""",
        )
        first, second = host.read(), host.read()
        host.send({"id": first["id"], "error": {"code": "tool", "message": "Failed."}})
        host.timeout = 0.1
        with self.assertRaises(TimeoutError):
            host.next_frame()
        host.timeout = 4
        host.send({"id": second["id"], "value": "ok"})
        result, output = self.terminal(host, 3)
        self.assertEqual(output, "Fault Failed. ok\n", result)

    def test_gather_reports_every_failure_in_argument_order(self):
        host = self.host()
        self.evaluate(
            host,
            3,
            """
first, second = await gather(demo.say('one'), demo.say('two'))
print(type(first).__name__, first.code, type(second).__name__, second.code)
""",
        )
        one, two = host.read(), host.read()
        host.send({"id": two["id"], "error": {"code": "limit", "message": "Full."}})
        host.send({"id": one["id"], "error": {"code": "tool", "message": "Failed."}})
        result, output = self.terminal(host, 3)
        self.assertEqual(result["status"], "ok", result)
        self.assertEqual(output, "Fault tool Fault limit\n")

    def test_gather_accepts_return_exceptions(self):
        host = self.host()
        self.evaluate(
            host,
            3,
            """
async def fail():
    raise ValueError('bad')
kept = await gather(fail(), return_exceptions=True)
try:
    await gather(demo.say('fail'), demo.say('park'), return_exceptions=False)
except Exception as error:
    print(kept, 'raised', error)
""",
        )
        first, second = host.read(), host.read()
        host.send({"id": first["id"], "error": {"code": "tool", "message": "Failed."}})
        cancel = host.read()
        self.assertEqual(cancel["call"], second["id"])
        host.send({"id": cancel["id"], "value": "accepted"})
        host.send(
            {
                "id": second["id"],
                "error": {"code": "cancelled", "message": "Cancelled."},
            }
        )
        result, output = self.terminal(host, 3)
        self.assertEqual(result["status"], "ok", result)
        self.assertEqual(output, "[ValueError('bad')] raised Failed.\n")

    def test_interrupt_cancels_and_drains_every_gather_sibling(self):
        host = self.host()
        self.evaluate(
            host,
            3,
            'saved = 1; print(await gather(demo.say("a"), demo.say("b")))',
        )
        first, second = host.read(), host.read()
        host.send(dict(self.valid["interrupt"], eval=3))
        self.assertEqual(host.read(), self.valid["interrupt reply"])
        cancels = [host.read(), host.read()]
        self.assertEqual(
            {cancel["call"] for cancel in cancels}, {first["id"], second["id"]}
        )
        for cancel in cancels:
            host.send({"id": cancel["id"], "value": "accepted"})
        for call in (first, second):
            host.send(
                {
                    "id": call["id"],
                    "error": {"code": "cancelled", "message": "Cancelled."},
                }
            )
        result, _ = self.terminal(host, 3)
        self.assertEqual((result["status"], result["reusable"]), ("interrupted", True))
        self.evaluate(host, 6, "print(saved)")
        self.assertEqual(self.terminal(host, 6)[1], "1\n")

    def test_gather_propagates_a_cancelled_sibling(self):
        host = self.host()
        self.evaluate(
            host,
            3,
            """
async def park():
    try:
        await asyncio.sleep(60)
    except asyncio.CancelledError:
        print('park stopped')
        raise
task = asyncio.ensure_future(park())
await asyncio.sleep(0)
task.cancel()
try:
    await gather(task, demo.say('x'))
except asyncio.CancelledError:
    print('stopped')
""",
        )
        invoke = host.read()
        host.send({"id": invoke["id"], "value": "x"})
        result, output = self.terminal(host, 3)
        self.assertEqual(output, "park stopped\nstopped\n", result)
        self.assertEqual(result["status"], "ok", result)

    def test_direct_gateway_http_explains_session_tools(self):
        host = self.host()
        self.evaluate(
            host,
            3,
            "import urllib.request; urllib.request.urlopen('http://127.0.0.1:7890/')",
        )
        result, _ = self.terminal(host, 3)
        message = result["fault"]["message"]
        self.assertIn("gateway", message)
        self.assertIn("py3", message)
        self.assertIn("apropos", message)

    def test_socket_and_subprocess_audit(self):
        host = self.host()
        self.evaluate(host, 3, "import socket; socket.socket()")
        result, _ = self.terminal(host, 3)
        self.assertIn("no network access", result["fault"]["message"])
        self.assertIn("gateway", result["fault"]["message"])
        self.evaluate(host, 4, 'import os; os.system("true")')
        result, _ = self.terminal(host, 4)
        self.assertIn("shell commands are off", result["fault"]["message"])
        native = (
            'import os; os.startfile("missing.txt")'
            if os.name == "nt"
            else "import os; os.fork()"
        )
        self.evaluate(host, 5, native)
        result, _ = self.terminal(host, 5)
        self.assertIn("starting a process is refused", result["fault"]["message"])
        self.evaluate(
            host, 6, 'import asyncio; await asyncio.create_subprocess_shell("true")'
        )
        result, _ = self.terminal(host, 6)
        self.assertIn("shell commands are off", result["fault"]["message"])

    def shell_host(self):
        host = self.host()

        def param(name):
            return {"name": name, "kind": "positional_or_keyword", "required": True}

        shell = [
            {
                "id": SHELL,
                "path": [SHELL],
                "is_built_in": True,
                "params": [param("options")],
            },
            {
                "id": f"{SHELL}_wait",
                "path": [f"{SHELL}_wait"],
                "is_built_in": True,
                "params": [
                    param("handles"),
                    param("timeout"),
                    dict(param("steerable"), required=False),
                ],
            },
            {
                "id": f"{SHELL}_operation",
                "path": [f"{SHELL}_operation"],
                "is_built_in": True,
                "params": [param("handle"), param("operation"), param("options")],
            },
        ]
        configure = self.valid["configure"]
        host.send(dict(configure, id=4, revision=2, tools=configure["tools"] + shell))
        self.assertEqual(host.read(), {"id": 4, "value": {}})
        return host

    def fold_host(self):
        host = self.host()
        fold = {
            "id": "fold_session",
            "path": ["fold_session"],
            "is_built_in": True,
            "params": [
                {"name": name, "kind": "positional_or_keyword", "required": True}
                for name in ("key", "gist")
            ],
        }
        host.send(dict(self.valid["configure"], id=3, revision=2, tools=[fold]))
        self.assertEqual(host.read(), {"id": 3, "value": {}})
        return host

    def test_fold_span_points_inside_the_executed_literal(self):
        host = self.fold_host()
        for ident, (prefix, gist, suffix) in enumerate(
            [
                ("x = 'Łódź'; await fold_session('t1', '", "Łódź", "'); x = 'Łódź'"),
                ('x = "🐍"\r\ny = await fold_session(\r\n "t1", """', "a;\nβ", '""")'),
                ("print(await fold_session(gist='''", "o'k", "''', key='t1'))"),
            ],
            4,
        ):
            with self.subTest(prefix=prefix):
                self.evaluate(host, ident, prefix + gist + suffix, revision=2)
                frame = host.read()
                host.send({"id": frame["id"], "value": "ok"})
                self.assertEqual(self.terminal(host, ident)[0]["status"], "ok")
                self.assertEqual(frame["args"], {"key": "t1", "gist": gist})
                self.assertEqual(
                    frame.get("fold_span"),
                    {
                        "start": len(prefix.encode()),
                        "end": len((prefix + gist).encode()),
                    },
                )

    def test_fold_span_requires_a_direct_call_and_plain_literals(self):
        host = self.fold_host()
        for ident, text in enumerate(
            [
                "note = 'fact'; await fold_session('t1', note)",
                "key = 't1'; await fold_session(key, 'fact')",
                "await fold_session('t1', 'fa' + 'ct')",
                "await fold_session('t1', 'fa' 'ct')",
                "await fold_session('t1', f'fact')",
                "await fold_session('t1', r'fact')",
                r"await fold_session('t1', 'fa\x63t')",
                "await fold_session('t1', *['fact'])",
                "await fold_session('t1', 'fact', *())",
                "alias = fold_session; await alias('t1', 'fact')",
                "async def commit():\n    return await fold_session('t1', 'fact')\n"
                "class User:\n    async def fold_session(self, key, text): return text\n"
                "session = User()\nawait commit(); await session.fold_session('t1', 'fact')",
                "await commit();\nif False: await fold_session('t1', 'fact')",
                "from functools import partial\n"
                "[await fold_session('t1', 'fact') for fold_session in [partial(fold_session)]]",
                "from functools import partial\n"
                "fold_session = partial(fold_session)\nawait fold_session('t1', 'fact')",
            ],
            4,
        ):
            with self.subTest(text=text):
                self.evaluate(host, ident, text, revision=2)
                frame = host.read()
                host.send({"id": frame["id"], "value": "ok"})
                self.assertEqual(self.terminal(host, ident)[0]["status"], "ok")
                self.assertEqual(frame["args"], {"key": "t1", "gist": "fact"})
                self.assertNotIn("fold_span", frame)

    def test_equal_fold_arguments_on_one_line_have_distinct_spans(self):
        host = self.fold_host()
        call = "fold_session('t1', 'same')"
        source = f"await gather({call}, {call})"
        self.evaluate(host, 4, source, revision=2)
        for offset in (source.index("same"), source.rindex("same")):
            frame = host.read()
            self.assertEqual(frame["fold_span"], {"start": offset, "end": offset + 4})
            host.send({"id": frame["id"], "value": "ok"})
        self.assertEqual(self.terminal(host, 4)[0]["status"], "ok")

    def test_queued_fold_keeps_its_span_on_bulk_invoke(self):
        host = self.fold_host()
        prefix = (
            b"pending = [fold_session('t1', str(i)) for i in range(16)]\n"
            b"await fold_session('t1', '"
        )
        gist = b"x" * 70_000
        source = prefix + gist + b"')\nawait gather(*pending)"
        seal = {"bytes": len(source), "sha256": hashlib.sha256(source).hexdigest()}
        host.send(
            dict(self.valid["blob eval"], id=4, revision=2, source={"blob": seal})
        )
        host.send_bulk(4, source)
        first = [host.read() for _ in range(16)]
        for invoke in first:
            self.assertNotIn("fold_span", invoke)
            host.send({"id": invoke["id"], "value": "ok"})
        frame = host.read()
        self.assertIn("args_blob", frame)
        args = json.loads(host.read_bulk(frame["id"]))
        self.assertEqual(args, {"key": "t1", "gist": gist.decode()})
        self.assertEqual(
            frame.get("fold_span"), {"start": len(prefix), "end": len(prefix + gist)}
        )
        host.send({"id": frame["id"], "value": "ok"})
        self.assertEqual(self.terminal(host, 4)[0]["status"], "ok")

    def test_session_tools_use_public_names_and_hide_transport_fields(self):
        host = self.host()
        tools = []
        for name, params in [
            ("fold_session", ["key", "gist"]),
            ("show", ["path"]),
            ("read_session", ["session_id"]),
            ("app.open", ["view"]),
            ("apropos", ["facts", "pattern"]),
        ]:
            tools.append(
                {
                    "id": name,
                    "path": name.split("."),
                    "is_built_in": True,
                    "params": [
                        {"name": k, "kind": "positional_or_keyword", "required": True}
                        for k in params
                    ],
                }
            )
        host.send(dict(self.valid["configure"], id=4, revision=2, tools=tools))
        self.assertEqual(host.read(), {"id": 4, "value": {}})
        manifest = json.loads((ROOT / "package/session/vis-runtime.json").read_text())
        example = manifest["session"]["presentation"]["fold_call"]
        fold = example.split("`")[1].replace("{scope}", '"t1"')
        self.evaluate(
            host,
            5,
            f"""assert 'session' not in globals()
{fold}
from pathlib import Path
a=await show(Path('foo'))
b=await read_session('id')
c=await app.open('view')
d=await apropos('show')
print(a,b,c,d,sep=chr(10))""",
            revision=2,
        )
        for tool, reply in zip(
            tools,
            [
                "folded",
                "file",
                "history",
                "opened",
                {
                    "value": ["show"],
                    "__vis_display__": "show",
                },
            ],
            strict=True,
        ):
            frame = host.read()
            self.assertEqual(frame["tool"], tool["id"])
            if frame["tool"] == "show":
                self.assertEqual(frame["args"], {"path": "foo"})
            if frame["tool"] == "apropos":
                self.assertIn("app.open", frame["args"]["facts"]["names"])
                self.assertEqual(frame["args"]["pattern"], "show")
            host.send({"id": frame["id"], "value": reply})
        result, output = self.terminal(host, 5)
        self.assertEqual(output, "file\nhistory\nopened\n['show']\n", result)

    def test_attach_takes_named_options_and_what_python_holds(self):
        host = self.host()
        param = {"kind": "positional_or_keyword", "required": True}
        named = {"kind": "keyword_only", "required": False}
        tool = {
            "id": "attach",
            "path": ["attach"],
            "is_built_in": True,
            "params": [
                {"name": "source", **param},
                {"name": "options", **param, "required": False},
                *(
                    {"name": name, **named}
                    for name in ("filename", "kind", "media_type")
                ),
            ],
        }
        host.send(dict(self.valid["configure"], id=4, revision=2, tools=[tool]))
        self.assertEqual(host.read(), {"id": 4, "value": {}})
        manual = (ROOT.parents[2] / "resources/vis-docs/python-sandbox.md").read_text()
        example = (
            manual.split("## Attachments")[1].split("```python\n")[1].split("```")[0]
        )
        encoded = {"base64": "eA=="}
        markdown = {
            "filename": "IMPLEMENTATION-search.md",
            "kind": "doc",
            "media_type": "text/markdown",
        }
        calls = [
            (example, {"source": encoded, **markdown}),
            (
                "await attach(Path('a.png'), filename='b.png')",
                {"source": "a.png", "filename": "b.png"},
            ),
            (
                "await attach(bytearray(b'x'), {'name': 'b.csv'})",
                {"source": encoded, "options": {"name": "b.csv"}},
            ),
            (
                "await attach(memoryview(b'x'))",
                {"source": encoded},
            ),
            (
                "await attach(Figure())",
                {"source": {"base64": "cG5n", "filename": "figure.png"}},
            ),
            (
                "await attach(Image())",
                {"source": {"base64": "aW1hZ2UucG5nIE5vbmU=", "filename": "image.png"}},
            ),
            (
                "await attach(Image(), filename='photo.jpg')",
                {
                    "source": {
                        "base64": "cGhvdG8uanBnIE5vbmU=",
                        "filename": "photo.jpg",
                    },
                    "filename": "photo.jpg",
                },
            ),
            (
                "await attach(Image(), {'name': 'photo'})",
                {
                    "source": {"base64": "cGhvdG8gUE5H", "filename": "photo"},
                    "options": {"name": "photo"},
                },
            ),
        ]
        setup = """report = "x"
from pathlib import Path
class Figure:
    def savefig(self, file, *, format): file.write(format.encode())
class Image:
    mode, size = "RGB", (1, 1)
    def save(self, file, format=None): file.write(f"{getattr(file, 'name', 'photo')} {format}".encode())
"""
        source = setup + "\n".join(code for code, _ in calls)
        self.evaluate(host, 5, source, revision=2)
        for code, args in calls:
            frame = host.read()
            self.assertEqual(frame.get("args"), args, code)
            host.send({"id": frame["id"], "value": {}})
        result, output = self.terminal(host, 5)
        self.assertEqual(result["status"], "ok", output)

    def test_attach_names_the_way_out_for_large_bytes(self):
        host = self.host()
        tool = {
            "id": "attach",
            "path": ["attach"],
            "is_built_in": True,
            "params": [
                {"name": "source", "kind": "positional_or_keyword", "required": True}
            ],
        }
        host.send(dict(self.valid["configure"], id=4, revision=2, tools=[tool]))
        self.assertEqual(host.read(), {"id": 4, "value": {}})
        self.evaluate(host, 5, "await attach(bytes(1 << 20))", revision=2)
        result, output = self.terminal(host, 5)
        self.assertEqual(result["status"], "error")
        self.assertIn(
            "save large data to a file and pass its path", json.dumps(result) + output
        )

    def test_attachment_chunks_return_bytes_that_print_short(self):
        host = self.host()
        tool = {
            "id": "read_attachment",
            "path": ["read_attachment"],
            "is_built_in": True,
            "params": [
                {"name": "target", "kind": "positional_or_keyword", "required": True}
            ],
        }
        host.send(dict(self.valid["configure"], id=4, revision=2, tools=[tool]))
        self.assertEqual(host.read(), {"id": 4, "value": {}})
        self.evaluate(host, 5, "print(await read_attachment('wav'))", revision=2)
        first = host.read()
        self.assertEqual(first["args"], {"target": "wav"})
        cursor = {"__vis_attachment_next__": first["id"]}
        host.send({"id": first["id"], "value": dict(cursor, data="YWJj")})
        second = host.read()
        self.assertEqual(second.get("args"), {"target": cursor})
        host.send({"id": second["id"], "value": "ZA=="})
        self.assertEqual(self.terminal(host, 5)[1], "abcd\n")

    def test_public_shell_yields_a_live_task(self):
        host = self.shell_host()
        name = SHELL
        self.evaluate(
            host,
            5,
            f"""assert 'session' not in globals()
job = await {name}('long')
assert job.returncode is None
assert job.stdout == 'so far'
done, pending = await {name}.wait([job],timeout=2)
assert done == [job] and not pending
print(job.returncode,job.stdout)
""",
            revision=2,
        )
        start = host.read()
        self.assertEqual(start.get("tool"), SHELL, start)
        host.send(
            {
                "id": start["id"],
                "value": {
                    "id": "t1",
                    "token": "owned",
                    "snapshot": {"status": "running"},
                },
            }
        )
        wait = host.read()
        self.assertEqual(wait["args"]["timeout"], 10)
        host.send(
            {"id": wait["id"], "value": {"done": [], "pending": [0], "finished": []}}
        )
        logs = host.read()
        self.assertEqual(logs["args"]["options"]["stream"], "stdout")
        page = {"text": "so far", "next": 6, "size": 6}
        host.send({"id": logs["id"], "value": page})
        wait = host.read()
        self.assertEqual(wait["args"]["timeout"], 2)
        host.send(
            {
                "id": wait["id"],
                "value": {
                    "done": [0],
                    "pending": [],
                    "finished": [
                        {"snapshot": {"status": "done", "exit": 0, "stdout": "ok"}}
                    ],
                },
            }
        )
        result, output = self.terminal(host, 5)
        self.assertEqual(output, "0 ok\n", result)

    def test_shell_steering_returns_pending_tasks_without_cancelling(self):
        host = self.shell_host()
        name = SHELL
        self.evaluate(
            host,
            5,
            f"""a = await {name}('long', wait=None)
assert a.returncode is None
b = await {name}('short', wait=0)
assert await b.wait(1200) is b and b.returncode is None
assert await {name}.wait([a, b]) == ([], [a, b])
assert await {name}.wait([a, b], mode='all') == ([b], [a])
await a.wait(1)
print(a.stdout, b.stdout)
""",
            revision=2,
        )

        def start(task):
            call = host.read()
            self.assertEqual(call.get("tool"), SHELL, call)
            value = {"id": task, "token": "k", "snapshot": {"status": "running"}}
            host.send({"id": call["id"], "value": value})

        def wait(ids, *, steered=False, finished=None):
            call = host.read()
            self.assertEqual(call.get("tool"), f"{SHELL}_wait", call)
            self.assertIs(call["args"]["steerable"], True)
            self.assertEqual(
                call["args"]["handles"], [{"id": i, "token": "k"} for i in ids]
            )
            pending = list(range(len(ids)))
            value = {"done": [], "pending": pending, "finished": []}
            if steered:
                value["steered"] = True
            if finished is not None:
                value["done"] = [pending.pop(ids.index(finished))]
                snapshot = {"status": "done", "exit": 0, "stdout": finished}
                value["finished"] = [{"snapshot": snapshot}]
            host.send({"id": call["id"], "value": value})

        start("a")
        wait("a")  # A normal 600-second slice expires. Keep waiting.
        wait("a", steered=True)
        start("b")
        wait("b", steered=True)
        wait("ab", steered=True)
        wait("ab", finished="b")
        wait("a", steered=True)
        wait("a", finished="a")
        result, output = self.terminal(host, 5)
        self.assertEqual(output, "a b\n", result)

    def reply_bytes(self, host, handle, stdout, stderr):
        streams = (
            (("out", stdout),)
            if stderr is None
            else (("stdout", stdout), ("stderr", stderr))
        )
        for stream, text in streams:
            request = host.read()
            self.assertEqual(request["tool"], f"{SHELL}_operation")
            self.assertEqual(
                request["args"],
                {
                    "handle": handle,
                    "operation": "read_bytes",
                    "options": {"stream": stream, "offset": 0},
                },
            )
            raw = text.encode()
            host.send(
                {
                    "id": request["id"],
                    "value": {
                        "base64": base64.b64encode(raw).decode(),
                        "next": len(raw),
                        "eof": True,
                    },
                }
            )

    def test_subprocess_yields_without_cancelling(self):
        host = self.shell_host()
        self.evaluate(
            host,
            5,
            "import subprocess;job=subprocess.run('literal name',capture_output=True);print(job.returncode)",
            revision=2,
        )
        start = host.read()
        self.assertEqual(start["args"]["options"], {"argv": ["literal name"]})
        host.send(
            {
                "id": start["id"],
                "value": {
                    "id": "t1",
                    "token": "owned",
                    "snapshot": {"status": "running"},
                },
            }
        )
        wait = host.read()
        self.assertEqual(wait["args"]["timeout"], 10)
        self.assertIs(wait["args"]["steerable"], True)
        host.send(
            {
                "id": wait["id"],
                "value": {"done": [], "pending": [0], "finished": [], "steered": True},
            }
        )
        result, output = self.terminal(host, 5)
        self.assertEqual(output, "None\n", result)

        self.evaluate(
            host, 6, "await job.wait();print(job.stdout,job.returncode)", revision=2
        )
        wait = host.read()
        self.assertEqual(wait["args"]["handles"], [{"id": "t1", "token": "owned"}])
        host.send(
            {
                "id": wait["id"],
                "value": {
                    "done": [0],
                    "pending": [],
                    "finished": [
                        {"snapshot": {"status": "exited", "exit": 0, "stdout": "ok"}}
                    ],
                },
            }
        )
        self.reply_bytes(host, {"id": "t1", "token": "owned"}, "ok", "")
        result, output = self.terminal(host, 6)
        self.assertEqual(output, "b'ok' 0\n", result)

    def test_subprocess_invalid_directory_is_a_file_error(self):
        host = self.shell_host()
        self.evaluate(
            host,
            5,
            "import subprocess;subprocess.run(['test'],cwd='missing')",
            revision=2,
        )
        start = host.read()
        host.send(
            {
                "id": start["id"],
                "value": {
                    "__vis_file_error__": {
                        "kind": "FileNotFoundError",
                        "message": "Missing cwd",
                    }
                },
            }
        )
        result, _ = self.terminal(host, 5)
        self.assertIn("Missing cwd", result["fault"]["message"])

    def test_subprocess_runs_as_a_session_shell_task(self):
        host = self.shell_host()
        handle = {"id": "t1", "token": "k"}
        done = {
            "status": "exited",
            "exit": 3,
            "pid": 123,
            "out": "hello\nerror\n",
            "stdout": "hello\n",
            "stderr": "error\n",
            "is_eof": True,
        }
        self.evaluate(
            host,
            5,
            "import subprocess\n"
            "r = subprocess.run(['echo', 'it s'], input='in', capture_output=True, text=True, cwd='w')\n"
            "print(r.returncode, repr(r.stdout), repr(r.stderr))",
            revision=2,
        )
        start = host.read()
        self.assertEqual(start["tool"], SHELL)
        self.assertEqual(
            start["args"],
            {"options": {"argv": ["echo", "it s"], "cwd": "w", "is_stdin_open": True}},
        )
        host.send(
            {"id": start["id"], "value": dict(handle, snapshot={"status": "running"})}
        )
        send = host.read()
        self.assertEqual(send["tool"], f"{SHELL}_operation")
        self.assertEqual(
            send["args"],
            {
                "handle": handle,
                "operation": "send",
                "options": {
                    "data": {"base64": base64.b64encode(b"in").decode()},
                    "is_last": True,
                },
            },
        )
        host.send({"id": send["id"], "value": {}})
        wait = host.read()
        self.assertEqual(wait["tool"], f"{SHELL}_wait")
        self.assertIs(wait["args"]["steerable"], True)
        self.assertEqual(wait["args"]["handles"], [handle])
        host.send(
            {"id": wait["id"], "value": {"done": [0], "finished": [{"snapshot": done}]}}
        )
        self.reply_bytes(host, handle, done["stdout"], done["stderr"])
        result, output = self.terminal(host, 5)
        self.assertEqual(output, "3 'hello\\n' 'error\\n'\n", result)
        self.evaluate(host, 6, "import os; print(os.system('true'))", revision=2)
        start = host.read()
        self.assertEqual(start["args"], {"options": {"command": "true"}})
        host.send(
            {
                "id": start["id"],
                "value": dict(
                    handle,
                    snapshot=dict(done, exit=0, out="hi\n", stdout="hi\n", stderr=""),
                ),
            }
        )
        self.reply_bytes(host, handle, "hi\n", "")
        result, output = self.terminal(host, 6)
        self.assertEqual(output, "hi\n0\n", result)
        self.evaluate(
            host,
            7,
            "import subprocess; subprocess.call('sleep 9', shell=True)",
            revision=2,
        )
        start = host.read()
        host.send(
            {"id": start["id"], "value": dict(handle, snapshot={"status": "running"})}
        )
        wait = host.read()
        self.assertEqual(wait["tool"], f"{SHELL}_wait")
        host.send(dict(self.valid["interrupt"], id=8, eval=7))
        self.assertEqual(host.read(), {"id": 8, "value": "accepted"})
        stop = host.read()
        self.assertEqual(stop["tool"], f"{SHELL}_operation")
        self.assertEqual(stop["args"]["operation"], "cancel")
        host.send({"id": stop["id"], "value": {}})
        cancel = host.read()
        self.assertEqual((cancel["op"], cancel["call"]), ("invoke_cancel", wait["id"]))
        host.send({"id": cancel["id"], "value": "accepted"})
        host.send(
            {"id": wait["id"], "error": {"code": "cancelled", "message": "Cancelled."}}
        )
        result, _ = self.terminal(host, 7)
        self.assertEqual(result["status"], "interrupted")

    def test_subprocess_live_input_pid_and_logs(self):
        host = self.shell_host()
        handle = {"id": "t1", "token": "k"}
        self.evaluate(
            host,
            5,
            "import subprocess\n"
            "p = subprocess.Popen('command', shell=True, stdin=subprocess.PIPE,\n"
            "                     stdout=subprocess.PIPE, stderr=subprocess.PIPE)\n"
            "assert p.pid == 123 and p.poll() is None\n"
            "assert p.stdin.write(b'first') == 5\n"
            "p.stdin.close()\n"
            "print(p.stdout.readline(), p.stderr.read(), p.wait())\n",
            revision=2,
        )
        start = host.read()
        self.assertEqual(
            start["args"], {"options": {"command": "command", "is_stdin_open": True}}
        )
        host.send(
            {
                "id": start["id"],
                "value": dict(handle, snapshot={"status": "running", "pid": 123}),
            }
        )
        poll = host.read()
        self.assertEqual(poll["args"], {"handles": [handle], "timeout": 0})
        host.send({"id": poll["id"], "value": {"done": [], "finished": []}})
        for text, last in [("first", False), ("", True)]:
            send = host.read()
            self.assertEqual(
                send["args"],
                {
                    "handle": handle,
                    "operation": "send",
                    "options": {
                        "data": {"base64": base64.b64encode(text.encode()).decode()},
                        "is_last": last,
                    },
                },
            )
            host.send({"id": send["id"], "value": {}})
        wait = host.read()
        self.assertEqual(wait["tool"], f"{SHELL}_wait")
        self.assertNotIn("steerable", wait["args"])
        done = {
            "status": "exited",
            "exit": 0,
            "pid": 123,
            "stdout": "prev",
            "stderr": "prev",
            "stdout_omitted_chars": 8,
            "stderr_omitted_chars": 8,
        }
        host.send({"id": wait["id"], "value": {"finished": [{"snapshot": done}]}})
        self.reply_bytes(host, handle, "output\nsecond\n", "error\n")
        result, output = self.terminal(host, 5)
        self.assertEqual(output, "b'output\\n' b'error\\n' 0\n", result)

    def test_subprocess_sinks_and_os_popen(self):
        host = self.shell_host()
        handle = {"id": "t1", "token": "k"}
        self.evaluate(
            host,
            5,
            "import io, os, subprocess as s, sys\n"
            "out, err = io.BytesIO(), io.StringIO()\n"
            "assert s.call('redirect', stdout=out, stderr=err) == 0\n"
            "assert out.getvalue() == b'output\\n' and err.getvalue() == 'error\\n'\n"
            "inherited_out, inherited_err = sys.stdout, sys.stderr\n"
            "sys.stdout, sys.stderr = io.StringIO(), io.StringIO()\n"
            "try:\n"
            "    s.call('inherit')\n"
            "    assert sys.stdout.getvalue() == 'output\\n'\n"
            "    assert sys.stderr.getvalue() == 'error\\n'\n"
            "finally:\n"
            "    sys.stdout, sys.stderr = inherited_out, inherited_err\n"
            "p = s.run('merge', stdout=s.PIPE, stderr=s.STDOUT)\n"
            "assert p.stdout == b'error\\noutput\\n' and p.stderr is None\n"
            "s.run('discard', stdout=s.DEVNULL, stderr=s.DEVNULL)\n"
            "with os.popen('read') as pipe:\n"
            "    assert pipe.read() == 'output\\n'\n"
            "with os.popen('write', 'w') as pipe:\n"
            "    pipe.write('text')\n"
            "print('ok')\n",
            revision=2,
        )
        done = {
            "status": "exited",
            "exit": 0,
            "pid": 123,
            "out": "error\noutput\n",
            "stdout": "output\n",
            "stderr": "error\n",
            "is_eof": True,
        }
        for command in ["redirect", "inherit", "merge", "discard", "read", "write"]:
            start = host.read()
            options = (
                {"command": command}
                if command in ("read", "write")
                else {"argv": [command]}
            )
            if command == "write":
                options["is_stdin_open"] = True
            self.assertEqual(start["args"], {"options": options})
            snap = done
            if command == "read":
                snap = dict(done, stderr="")
            if command == "write":
                snap = {"status": "running", "pid": 123}
            host.send({"id": start["id"], "value": dict(handle, snapshot=snap)})
            if command == "merge":
                self.reply_bytes(host, handle, snap["out"], None)
            if command in ("redirect", "inherit", "read"):
                self.reply_bytes(host, handle, snap["stdout"], snap["stderr"])
        for text, last in [("text", False), ("", True)]:
            send = host.read()
            self.assertEqual(
                send["args"]["options"],
                {
                    "data": {"base64": base64.b64encode(text.encode()).decode()},
                    "is_last": last,
                },
            )
            host.send({"id": send["id"], "value": {}})
        wait = host.read()
        host.send(
            {
                "id": wait["id"],
                "value": {"finished": [{"snapshot": dict(done, stdout="", stderr="")}]},
            }
        )
        self.reply_bytes(host, handle, "", "")
        result, output = self.terminal(host, 5)
        self.assertEqual(output, "ok\n", result)

    def test_async_subprocess_streams_and_cancellation(self):
        host = self.shell_host()
        handle = {"id": "t1", "token": "k"}
        self.evaluate(
            host,
            5,
            "import asyncio as a\n"
            "p = await a.create_subprocess_exec('echo', 'it s', stdin=a.subprocess.PIPE,\n"
            "    stdout=a.subprocess.PIPE, stderr=a.subprocess.PIPE)\n"
            "assert p.pid == 123 and p.returncode is None\n"
            "p.stdin.write(b'part')\n"
            "await p.stdin.drain()\n"
            "assert await p.communicate(b'end') == (b'output\\n', b'error\\n')\n"
            "assert p.returncode == await p.wait() == 0\n"
            "p = await a.subprocess.create_subprocess_shell('kill me', stdout=a.subprocess.PIPE)\n"
            "p.terminate()\n"
            "assert await p.stdout.readline() == b'partial\\n'\n"
            "assert await p.wait() == -9\n"
            "print('async ok')\n",
            revision=2,
        )
        for command in [["echo", "it s"], "kill me"]:
            start = host.read()
            self.assertEqual(start["tool"], SHELL)
            self.assertEqual(
                start["args"]["options"][
                    "command" if isinstance(command, str) else "argv"
                ],
                command,
            )
            host.send(
                {
                    "id": start["id"],
                    "value": dict(handle, snapshot={"status": "running", "pid": 123}),
                }
            )
            wait = host.read()
            self.assertEqual(wait["tool"], f"{SHELL}_wait")
            self.assertNotIn("steerable", wait["args"])
            if command == "kill me":
                stop = host.read()
                self.assertEqual(
                    stop["args"],
                    {"handle": handle, "operation": "cancel"},
                )
                host.send({"id": stop["id"], "value": True})
                done = {
                    "status": "stopped",
                    "exit": None,
                    "stdout": "partial\n",
                    "stderr": "",
                }
            else:
                for text, last in [("part", False), ("end", True)]:
                    send = host.read()
                    self.assertEqual(
                        send["args"],
                        {
                            "handle": handle,
                            "operation": "send",
                            "options": {
                                "data": {
                                    "base64": base64.b64encode(text.encode()).decode()
                                },
                                "is_last": last,
                            },
                        },
                    )
                    host.send({"id": send["id"], "value": {}})
                done = {
                    "status": "exited",
                    "exit": 0,
                    "stdout": "output\n",
                    "stderr": "error\n",
                }
            host.send({"id": wait["id"], "value": {"finished": [{"snapshot": done}]}})
            self.reply_bytes(host, handle, done["stdout"], done["stderr"])
        result, output = self.terminal(host, 5)
        self.assertEqual(output, "async ok\n", result)

    def test_refresh_preserves_a_helper_shadowing_an_existing_tool(self):
        host = self.host()
        configure = self.valid["configure"]
        tools = configure["tools"] + [
            {"path": ["edit"], "id": "edit", "is_built_in": True, "params": []}
        ]

        def refresh(ident, revision):
            host.send(dict(configure, id=ident, revision=revision, tools=tools))
            self.assertEqual(host.read(), {"id": ident, "value": {}})

        refresh(3, 2)
        self.evaluate(
            host, 4, "token = object()\nasync def edit(): return token", revision=2
        )
        self.terminal(host, 4)
        refresh(5, 3)
        refresh(6, 4)
        self.evaluate(host, 7, "print(await edit() is token); del edit", revision=4)
        self.assertEqual(self.terminal(host, 7)[1], "True\n")
        refresh(8, 5)
        self.evaluate(host, 9, "print(callable(edit))", revision=5)
        self.assertEqual(self.terminal(host, 9)[1], "True\n")

    def test_only_negotiated_peers_reuse_the_last_accepted_tools(self):
        def receive(client: Host):
            frame = client.read()
            assert isinstance(frame, dict)
            return frame

        update = self.valid["configure with retained tools"]
        plain = self.host()
        plain.send(update)
        self.assertEqual(receive(plain)["error"]["code"], "configure")

        host = self.host(hello=False)
        host.send(dict(self.valid["hello"], features=["reuse-tools"]))
        self.assertEqual(receive(host)["value"]["features"], ["reuse-tools"])
        host.send(dict(update, id=2, revision=1))
        self.assertEqual(receive(host)["error"]["code"], "configure")
        host.send(dict(self.valid["configure"], id=3))
        self.assertEqual(receive(host), {"id": 3, "value": {}})
        self.evaluate(host, 4, "alias = demo.say; demo.say = None; taken = 1")
        self.terminal(host, 4)
        collision = [
            {"id": "test", "path": ["taken"], "is_built_in": True, "params": []}
        ]
        host.send(dict(update, id=5, tools=collision))
        self.assertEqual(receive(host)["error"]["code"], "configure")
        host.send(dict(update, id=6))
        self.assertEqual(receive(host), {"id": 6, "value": {}})
        self.evaluate(host, 7, 'await alias("late")', revision=2)
        self.assertEqual(self.terminal(host, 7)[0]["fault"]["code"], "revision")
        self.evaluate(host, 8, 'print(await demo.say("now"))', revision=2)
        call = receive(host)
        self.assertEqual((call["tool"], call["revision"]), ("say", 2))
        host.send({"id": call["id"], "value": "ok"})
        self.assertEqual(self.terminal(host, 8)[1], "ok\n")
        host.send(dict(update, id=9, revision=3, tools=[]))
        self.assertEqual(receive(host), {"id": 9, "value": {}})
        host.send(dict(update, id=10, revision=4))
        self.assertEqual(receive(host), {"id": 10, "value": {}})
        self.evaluate(host, 11, 'print("demo" in globals())', revision=4)
        self.assertEqual(self.terminal(host, 11)[1], "False\n")

    def test_revision_collision_is_atomic_and_aliases_expire(self):
        host = self.host()
        self.evaluate(host, 3, "alias = demo.say; test_name = 7")
        self.terminal(host, 3)
        host.send(
            dict(
                self.valid["configure"],
                id=4,
                revision=2,
                tools=[
                    {
                        "path": ["test_name"],
                        "id": "collision",
                        "is_built_in": True,
                        "params": [],
                    }
                ],
            )
        )
        self.assertEqual(host.read()["error"]["code"], "configure")
        self.evaluate(host, 5, "print(test_name)")
        self.assertEqual(self.terminal(host, 5)[1], "7\n")
        host.send(dict(self.valid["configure"], id=6, revision=2))
        self.assertEqual(host.read(), {"id": 6, "value": {}})
        self.evaluate(host, 7, 'await alias("late")', revision=2)
        self.assertEqual(self.terminal(host, 7)[0]["fault"]["code"], "revision")

    def test_output_before_invoke_and_explicit_flush(self):
        host = self.host()
        self.evaluate(
            host,
            3,
            'print("one", flush=True); print("two"); await demo.say("word")',
        )
        output = []
        frame = self.read_past_output(host, 3, output)
        self.assertEqual("".join(output), "one\ntwo\n")
        self.assertIn("one\n", ["".join(output[:i]) for i in range(len(output))])
        self.assertEqual(frame["op"], "invoke")
        host.send({"id": frame["id"], "value": "ok"})
        self.assertEqual(host.read()["value"]["status"], "ok")

    def test_short_prints_share_output_events(self):
        host = self.host()
        self.evaluate(host, 3, "for i in range(2000): print(i)")
        result, output = self.terminal(host, 3)
        self.assertFalse(result["truncated"])
        self.assertEqual(output, "".join(f"{i}\n" for i in range(2000)))
        self.assertLess(result["last_seq"], 100)

    def test_output_is_utf8_bounded_and_terminal_fences_both_streams(self):
        host = self.host(hello=False)
        hello = self.valid["hello"]
        host.send(
            dict(
                hello,
                limits=dict(hello["limits"], output_bytes=10, output_event_bytes=5),
            )
        )
        host.read()
        host.send(self.valid["configure"])
        host.read()
        self.evaluate(
            host, 3, 'import sys; sys.stdout.write("ééé"); sys.stderr.write("hello!")'
        )
        frames = [host.read() for _ in range(4)]
        self.assertEqual(
            [(x["stream"], x["text"]) for x in frames[:3]],
            [
                ("stdout", "éé"),
                ("stdout", "é"),
                ("stderr", "hell"),
            ],
        )
        self.assertEqual(frames[3]["value"]["last_seq"], 3)
        self.assertTrue(frames[3]["value"]["truncated"])

    def test_bad_restore_seal_poisons_generation(self):
        host = self.host()
        host.send(
            {
                "id": 3,
                "op": "restore",
                "source": {
                    "bytes": 1,
                    "sha256": "a" * 64,
                },
                "codec": CODEC,
            }
        )
        host.send_bulk(3, b"x")
        self.assertEqual(host.read()["error"]["code"], "codec")
        self.assertIsNone(host.read())

    def test_blob_eval_validates_before_running(self):
        host = self.host()
        source = b'print("bulk")'
        frame = dict(
            self.valid["blob eval"],
            id=3,
            source={
                "blob": {
                    "bytes": len(source),
                    "sha256": hashlib.sha256(source).hexdigest(),
                }
            },
        )
        host.send(frame)
        host.send_bulk(3, source)
        self.assertEqual(self.terminal(host, 3)[1], "bulk\n")

    def test_joined_executor_work_allows_reuse(self):
        host = self.host()
        self.evaluate(
            host, 3, "import asyncio; saved = await asyncio.to_thread(sum, [1, 2])"
        )
        result, _ = self.terminal(host, 3)
        self.assertTrue(result["reusable"], result)
        self.evaluate(host, 4, "print(saved)")
        self.assertEqual(self.terminal(host, 4)[1], "3\n")

    def test_running_native_thread_does_not_get_reusable_proof(self):
        host = self.host()
        self.evaluate(
            host,
            3,
            "import threading; threading.Thread(target=threading.Event().wait, daemon=True).start()",
        )
        result, _ = self.terminal(host, 3)
        self.assertFalse(result["reusable"])
        self.assertIsNone(host.read())

    def test_loop_close_discards_late_callbacks(self):
        host = self.host()
        self.evaluate(
            host,
            3,
            "import asyncio; asyncio.get_running_loop().call_later(0.03, lambda: print('late'))",
        )
        self.assertTrue(self.terminal(host, 3)[0]["reusable"])
        self.evaluate(host, 4, "await asyncio.sleep(0.05); print('next')")
        self.assertEqual(self.terminal(host, 4)[1], "next\n")


class SessionStateRestore(unittest.TestCase):
    """A checkpoint re-creates stdlib imports and plain helpers, and runs nothing else."""

    @classmethod
    def setUpClass(cls):
        SessionPeer.setUpClass.__func__(cls)

    host = SessionPeer.host
    evaluate = SessionPeer.evaluate
    read_past_output = SessionPeer.read_past_output
    terminal = SessionPeer.terminal

    names = ["math", "namedtuple", "deco", "later", "twice"]
    block = (
        "import math\n"
        "from collections import namedtuple\n"
        "\n"
        'open("log.txt", "a").write("ran\\n")\n'
        "\n"
        "def deco(fn):\n"
        "    return fn\n"
        "\n"
        "@deco\n"
        "def answer():\n"
        "    return 7\n"
        "\n"
        "class Body:\n"
        '    open("log.txt", "a").write("body\\n")\n'
        "\n"
        'def touched(x=open("log.txt", "a").write("default\\n")):\n'
        "    return x\n"
        "\n"
        "async def later(x=1):\n"
        "    return x\n"
        "\n"
        "def twice(x=1, *, scale: int = 2):\n"
        "    return scale * x\n"
    )
    side_effects = "ran\nbody\ndefault\n"

    def seal(self, data):
        return {"bytes": len(data), "sha256": hashlib.sha256(data).hexdigest()}

    def capture(self, host, ident):
        host.send({"id": ident, "op": "capture", "sink": {"max_bytes": BULK_BYTES}})
        data = bytes(host.read_bulk(ident))
        omissions = host.read()["value"]["omissions"]
        return data, omissions

    def restore(self, host, ident, data):
        host.send(
            {"id": ident, "op": "restore", "source": self.seal(data), "codec": CODEC}
        )
        host.send_bulk(ident, data)
        return host.read()

    def definitions(self, data):
        header, _, rows = data.partition(b"\n")
        entries = json.loads(header)["definitions"]
        self.assertEqual([name for name, _ in entries], self.names)
        for name, segment in entries:
            self.assertNotIn("@", segment, name)
        return rows

    def fresh(self, data):
        host = self.host()
        self.assertEqual(self.restore(host, 3, data), {"id": 3, "value": {}})
        return host

    def test_capture_packs_json_tokens_and_restores_split_utf8(self):
        host = self.host()
        self.evaluate(host, 3, "a = '€' * 50000\nb = list(range(100))")
        self.assertEqual(self.terminal(host, 3)[0]["status"], "ok")
        host.send({"id": 4, "op": "capture", "sink": {"max_bytes": 3 * BULK_BYTES}})
        frames = [host.next_frame() for _ in range(3)]
        self.assertEqual([ident for ident, _ in frames], [4, 4, 4])
        self.assertEqual([len(data) for _, data in frames[:2]], [BULK_BYTES] * 2)
        self.assertTrue(0 < len(frames[2][1]) < BULK_BYTES)
        self.assertEqual(host.next_frame(), (4, b""))
        self.assertEqual(host.read(), {"id": 4, "value": {"omissions": []}})
        restored = self.fresh(b"".join(data for _, data in frames))
        self.evaluate(restored, 4, "print(a == '€' * 50000, b == list(range(100)))")
        self.assertEqual(self.terminal(restored, 4)[1], "True True\n")

    def test_new_tool_takes_its_name_without_losing_other_state(self):
        for saved in (
            b'{"definitions":[["demo","def demo(): return 1"]]}\n',
            b'["demo",1]\n',
        ):
            with self.subTest(saved=saved):
                host = self.fresh(saved + b'["kept",42]\n')
                self.evaluate(host, 4, "print(callable(demo.say), kept)")
                self.assertEqual(self.terminal(host, 4)[1], "True 42\n")

    # User report: an unknown name got extra advice after a restart.
    def test_an_unknown_name_has_the_plain_python_error(self):
        host = self.host()
        self.evaluate(host, 3, "folder = Path('/tmp/look')\nhandle = lambda: 1")
        self.assertEqual(self.terminal(host, 3)[0]["status"], "ok")
        fresh = self.fresh(self.capture(host, 4)[0])
        self.evaluate(fresh, 4, "print((folder / 'a.png').as_posix())")
        self.assertEqual(self.terminal(fresh, 4)[1], "/tmp/look/a.png\n")
        for ident, name in ((5, "handle"), (6, "typo")):
            self.evaluate(fresh, ident, name)
            self.assertEqual(
                self.terminal(fresh, ident)[0]["fault"]["message"],
                f"NameError: name '{name}' is not defined",
            )

    def test_session_classes_and_their_instances_restore(self):
        host = self.host()
        code = """
import dataclasses
from dataclasses import dataclass, field
from enum import Enum, auto
from typing import NamedTuple

class Color(Enum):
    RED = auto()

@dataclass(frozen=True)
class Point:
    x: int
    tags: list[str] = field(default_factory=list)
    note: str | None = None

    @property
    def double(self):
        return self.x * 2

class Pair(NamedTuple):
    a: int
    b: int

class Bag(dict):
    pass

def helper(rows: dict[str, int]): return rows

points = [Point(2, ["a"])]
color, pair, bag, table = Color.RED, Pair(1, 2), Bag(a=1), {"run": helper}
"""
        self.evaluate(host, 3, code)
        self.assertEqual(self.terminal(host, 3)[0]["status"], "ok")
        data, omissions = self.capture(host, 4)
        self.assertEqual(omissions, [])
        # Twice: a restored session must save its classes again.
        data, omissions = self.capture(self.fresh(data), 4)
        self.assertEqual(omissions, [])
        check = (
            "print(points == [Point(2, ['a'])], points[0].double, color is Color.RED,"
            " pair.b, type(bag) is Bag, table['run'] is helper)"
        )
        fresh = self.fresh(data)
        self.evaluate(fresh, 4, check)
        self.assertEqual(self.terminal(fresh, 4)[1], "True 4 True 2 True True\n")

    def test_helper_source_survives_restore(self):
        host = self.host()
        source = "def helper(x):\n    return x + 1"
        self.evaluate(host, 3, source)
        self.assertEqual(self.terminal(host, 3)[0]["status"], "ok")
        data, _ = self.capture(host, 4)
        for peer, ident in [(host, 5), (self.fresh(data), 4)]:
            with self.subTest(ident=ident):
                self.evaluate(peer, ident, "print(inspect.getsource(helper).strip())")
                result, output = self.terminal(peer, ident)
                self.assertEqual(output, source + "\n", result)

    def test_a_fault_names_the_restored_helper_that_failed(self):
        host = self.host()
        source = "def first(x):\n    return x['a']\ndef second(x):\n    return x['b']"
        self.evaluate(host, 3, source)
        self.assertEqual(self.terminal(host, 3)[0]["status"], "ok")
        fresh = self.fresh(self.capture(host, 4)[0])
        self.evaluate(fresh, 4, "second({})")
        self.assertEqual(
            self.terminal(fresh, 4)[0]["fault"]["outside"],
            {
                "name": "second",
                "text": "def second(x):\n    return x['b']",
                "start_line": 1,
                "line": 2,
            },
        )

    def test_default_imports_are_available_and_do_not_fill_checkpoints(self):
        host = self.host()
        code = """
assert base64.b64decode("Vmlz") == b"Vis"
def helper(x): return x
print(inspect.signature(helper))
print(json.dumps(re.findall('a', 'bat')), shlex.quote('ok'))
print(Path('test').name, bool(os.name), asyncio.get_running_loop().is_running())
"""
        self.evaluate(host, 3, code)
        result, output = self.terminal(host, 3)
        self.assertEqual(output, '(x)\n["a"] ok\ntest True True\n', result)
        data, omissions = self.capture(host, 4)
        self.assertEqual(omissions, [])
        self.assertNotIn(b"inspect", data)
        fresh = self.fresh(data)
        self.evaluate(fresh, 4, "print(inspect.signature(helper))")
        self.assertEqual(self.terminal(fresh, 4)[1], "(x)\n")

    def test_user_names_override_imports_across_refresh_and_restore(self):
        host = self.host()
        self.evaluate(host, 3, "json = 42\ndef inspect(): return json")
        self.assertEqual(self.terminal(host, 3)[0]["status"], "ok")
        host.send(dict(self.valid["configure"], id=4, revision=2))
        self.assertEqual(host.read(), {"id": 4, "value": {}})
        self.evaluate(host, 5, "print(inspect())", revision=2)
        self.assertEqual(self.terminal(host, 5)[1], "42\n")
        data, omissions = self.capture(host, 6)
        self.assertEqual(omissions, [])
        fresh = self.fresh(data)
        self.evaluate(fresh, 4, "print(inspect())")
        self.assertEqual(self.terminal(fresh, 4)[1], "42\n")

    def test_only_the_live_definition_returns(self):
        host = self.host()
        self.evaluate(
            host,
            3,
            """
import collections.abc
if True:
    def choose(): return 42
else:
    def choose(): return 0

def deleted(): pass
del deleted
""",
        )
        self.assertEqual(self.terminal(host, 3)[0]["status"], "ok")
        data, _ = self.capture(host, 4)
        fresh = self.fresh(data)
        self.evaluate(
            fresh,
            4,
            "print(choose(), 'deleted' in globals(), 'collections' in globals())",
        )
        self.assertEqual(self.terminal(fresh, 4)[1], "42 False True\n")

    def test_imports_and_helpers_restore_without_running_the_block(self):
        host = self.host()
        self.evaluate(host, 3, self.block)
        self.assertEqual(self.terminal(host, 3)[0]["status"], "ok")
        data, omissions = self.capture(host, 4)
        self.assertEqual(
            [item["name"] for item in omissions], ["answer", "Body", "touched"]
        )
        self.assertEqual(self.definitions(data), b"")

        fresh = self.fresh(data)
        self.evaluate(fresh, 4, "print(math.floor(2.7), twice(4), twice(3, scale=5))")
        self.assertEqual(self.terminal(fresh, 4)[1], "2 8 15\n")
        self.evaluate(fresh, 5, "print(await later(3))")
        self.assertEqual(self.terminal(fresh, 5)[1], "3\n")
        self.evaluate(fresh, 6, 'print(namedtuple("P", "a")(1).a)')
        self.assertEqual(self.terminal(fresh, 6)[1], "1\n")
        # The block's own directory: nothing here ran it a second time.
        self.evaluate(host, 7, 'print(open("log.txt").read())')
        self.assertEqual(self.terminal(host, 7)[1], self.side_effects + "\n")

        for ident, name in ((8, "answer"), (9, "Body"), (10, "touched")):
            self.evaluate(fresh, ident, name)
            fault = self.terminal(fresh, ident)[0]["fault"]
            self.assertIn(f"name '{name}' is not defined", fault["message"])

    def test_a_restored_session_captures_its_helpers_again(self):
        host = self.host()
        self.evaluate(host, 3, self.block)
        self.terminal(host, 3)
        data, _ = self.capture(host, 4)
        rows = self.definitions(data)
        again, omissions = self.capture(self.fresh(data), 4)
        self.assertEqual(omissions, [])
        self.assertEqual(self.definitions(again), rows)
        last = self.fresh(again)
        self.evaluate(last, 4, "print(twice(2), await later())")
        self.assertEqual(self.terminal(last, 4)[1], "4 1\n")

    def test_data_rows_restore_after_the_definitions_header(self):
        for payload in (
            b'{"definitions": []}\n["saved", ["bytes", "aGk="]]\n',
            b'["saved", ["bytes", "aGk="]]\n',
        ):
            with self.subTest(payload=payload):
                fresh = self.fresh(payload)
                self.evaluate(fresh, 4, "print(saved)")
                self.assertEqual(self.terminal(fresh, 4)[1], "b'hi'\n")

    def test_bad_definitions_header_is_refused(self):
        bad = {
            "extra import binding": b'{"definitions": [["math", "import math, json"]]}\n',
            "nothing is declared": b'{"definitions": [["x", "print(1)"]]}\n',
            "two declarations in one entry": (
                b'{"definitions": [["x", "import os; import sys"]]}\n'
            ),
            "duplicate name": (
                b'{"definitions": [["x", "import os"], ["x", "import sys"]]}\n'
            ),
            "reserved name": b'{"definitions": [["__name__", "import os"]]}\n',
            "relative import": b'{"definitions": [["x", "from . import y"]]}\n',
            "third party import": b'{"definitions": [["x", "import numpy"]]}\n',
            "decorated helper": (
                b'{"definitions": [["x", "@deco\\ndef x():\\n    return 1"]]}\n'
            ),
            "default that calls": (
                b'{"definitions": [["x", "def x(y=open(\\"w\\")):\\n    return y"]]}\n'
            ),
            "class body": (
                b'{"definitions": [["Body", "class Body:\\n    open(\\"w\\")"]]}\n'
            ),
            "extra header key": b'{"definitions": [], "values": []}\n',
        }
        for name, payload in bad.items():
            with self.subTest(name=name):
                host = self.host()
                reply = self.restore(host, 3, payload)
                self.assertEqual(reply["error"]["code"], "codec")
                self.assertIsNone(host.read())
