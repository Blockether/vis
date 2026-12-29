"""Run trusted session probes against a staged runtime, with no gateway or language SDK.

uv run --no-project tools/runtime-conformance.py PACKAGE [--spec vis-tests.json] [--interpreter PATH]
The package owns all source strings. See docs/runtime-conformance.md for the probe contract.
"""

import argparse
import json
import shutil
import subprocess
import tempfile
import threading
from pathlib import Path


def require(condition, detail):
    if not condition:
        raise ValueError(detail)


def exercise(peer, probes, cwd, descriptor):
    schema = (
        Path(__file__).resolve().parents[1] / "contract/schema/runtime-session.json"
    )
    defs = json.loads(schema.read_bytes())["$defs"]
    limits = {k: v["maximum"] for k, v in defs["limits"]["properties"].items()}

    def send(**frame):
        peer.stdin.write(json.dumps(frame).encode() + b"\n")
        peer.stdin.flush()

    def receive():
        line = peer.stdout.readline(limits["frame_bytes"] + 1)
        require(line.endswith(b"\n"), "Peer exited, timed out or exceeded frame size")
        return json.loads(line.decode())

    def request(index, op, **args):
        send(id=index, op=op, **args)
        reply = receive()
        require(reply.get("id") == index and "value" in reply, reply)
        return reply["value"]

    protocol = defs["hello"]["properties"]["protocol_version"]["const"]
    hello = request(
        1,
        "hello",
        protocol_version=protocol,
        role="session",
        limits=limits,
        features=[],
    )
    required = defs["hello_reply"]["properties"]["value"]["required"]
    require(
        set(hello) == set(required)
        and hello["protocol_version"] == protocol
        and hello["role"] == "session"
        and hello["features"] == [],
        hello,
    )
    codec = hello["codec"]
    require(
        set(codec) == {"id", "version"}
        and isinstance(codec["id"], str)
        and 0 < len(codec["id"].encode()) <= 128
        and type(codec["version"]) is int
        and 1 <= codec["version"] <= defs["id"]["maximum"],
        codec,
    )
    require(
        descriptor["protocols"]["session"] == protocol, "Unexpected session protocol"
    )
    state = descriptor["session"]["state"]
    require(
        codec == {"id": state["format_id"], "version": state["format_version"]}, codec
    )
    selected = hello["limits"]
    require(
        selected.keys() == limits.keys()
        and all(
            type(n) is int and 1 <= n <= limits[key] for key, n in selected.items()
        ),
        selected,
    )
    limits = selected
    echo = {
        "id": "echo",
        "path": ["demo", "echo"],
        "params": [{"name": "word", "kind": "positional_or_keyword", "required": True}],
        "is_built_in": False,
    }
    request(2, "configure", revision=1, context={"cwd": cwd}, tools=[echo])
    cases = {
        "unicode": [("stdout", "Ż🐈\n")],
        "streams": [("stdout", "out\n"), ("stderr", "err\n")],
        "worker": [("stdout", "worker\n")],
        "echo": [("stdout", "pong\n")],
        "source": [("stdout", "ok\n")],
        "fresh": [],
        "state": [],
        "fail": [],
        "read": [("stdout", "42\n")],
        "display": [],
        "interrupt": [("stdout", "ready\n")],
    }
    for index, (case, expected) in enumerate(cases.items(), 3):
        print("Checking", case, flush=True)
        send(
            id=index,
            op="eval",
            revision=1,
            source={"text": probes["read" if case == "fresh" else case]},
        )
        chunks = []
        seq = 0
        invoked = interrupted = acknowledged = False
        result = None
        while result is None or interrupted and not acknowledged:
            frame = receive()
            if frame.get("event") == "output":
                seq += 1
                require(
                    frame["eval"] == index
                    and frame["seq"] == seq <= limits["output_events"]
                    and result is None,
                    frame,
                )
                stream, text = frame["stream"], frame["text"]
                require(0 < len(text.encode()) <= limits["output_event_bytes"], frame)
                if chunks and chunks[-1][0] == stream:
                    text = chunks.pop()[1] + text
                chunks.append((stream, text))
                if case == "interrupt" and not interrupted and "\n" in text:
                    send(id=100, op="interrupt", eval=index, reason="user")
                    interrupted = True
            elif frame.get("op") == "invoke":
                require(
                    case == "echo"
                    and not invoked
                    and frame["eval"] == index
                    and frame["revision"] == 1
                    and frame["tool"] == "echo"
                    and frame["args"] == {"word": "ping"},
                    frame,
                )
                send(id=frame["id"], value="pong")
                invoked = True
            elif frame.get("id") == 100:
                require(
                    interrupted and not acknowledged and frame["value"] == "accepted",
                    frame,
                )
                acknowledged = True
            else:
                require(
                    frame.get("id") == index and result is None and "value" in frame,
                    frame,
                )
                result = frame["value"]
        status = {"fail": "error", "fresh": "error", "interrupt": "interrupted"}.get(
            case, "ok"
        )
        require(
            result["status"] == status
            and result["last_seq"] == seq
            and not result["truncated"],
            result,
        )
        require(
            invoked == (case == "echo") and interrupted == (case == "interrupt"), case
        )
        if status == "error":
            require(result.get("fault"), result)
        if case != "interrupt":
            require(result["reusable"] is True, result)
        if case == "display" and "display" not in result:
            expected = [("stdout", "42\n")]
        require([(s, t.replace("\r\n", "\n")) for s, t in chunks] == expected, chunks)
        if case == "display" and "display" in result:
            require(result["display"] == "42", result)
    request(101, "shutdown")
    require(peer.wait() == 0, "Session shutdown failed")


def check(package, spec=None, interpreter=None):
    root = package.resolve()
    descriptor = json.loads((root / "vis-runtime.json").read_bytes())
    probes = json.loads((spec or root / "vis-tests.json").read_bytes())["conformance"]
    with tempfile.TemporaryDirectory() as work:
        variables = {"runtime_dir": str(root), "scratch_dir": work}
        if "interpreter" in descriptor:
            token = descriptor["interpreter"]["token"]
            binary = shutil.which(interpreter or token)
            require(binary, f"Missing interpreter {token}")
            variables[token] = str(Path(binary).absolute())
        command = list(descriptor["commands"]["session"])
        for key, value in variables.items():
            command = [arg.replace("${" + key + "}", value) for arg in command]
        command[0] = str(root / command[0])
        with subprocess.Popen(
            command, cwd=work, stdin=subprocess.PIPE, stdout=subprocess.PIPE
        ) as peer:
            timer = threading.Timer(45, peer.kill)
            timer.start()
            try:
                exercise(peer, probes, work, descriptor)
            finally:
                timer.cancel()
                if peer.poll() is None:
                    peer.kill()


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("package", type=Path)
    parser.add_argument("--spec", type=Path)
    parser.add_argument("--interpreter")
    check(**vars(parser.parse_args()))
