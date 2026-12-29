"""Prove that a waiting extension lets its other work, a nested call and a cancel run.

The host of these tests answers a wait only after the other work arrived, so a worker
that blocks or polls cannot pass.
"""

import json
import os
import queue
import subprocess
import sys
import threading
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[1]
SOURCE = """
import asyncio
import sys

from blockether.vis import aio, ui


async def ask():
    asking = asyncio.create_task(
        aio.hitl.ask("Review", ui.plaintext("note", label="Note"))
    )
    await asyncio.sleep(0)
    await aio.state.set("step", "asked")
    return (await asking)["note"]


async def listen():
    async with aio.events.subscribe("board.*") as signals:
        hearing = asyncio.ensure_future(anext(signals))
        await asyncio.sleep(0)
        await aio.state.set("step", "subscribed")
        return (await hearing).data["card"]


async def leave():
    sys.exit(3)


async def version():
    return "1.0.0"
"""
TOOLS = ["ask", "listen", "leave", "version"]
CONTEXT = {"session": {"id": "s-1"}}


@pytest.fixture(scope="module")
def peer(tmp_path_factory):
    if package := os.environ.get("VIS_PYTHON_SESSION_PACKAGE"):
        return Path(package).resolve() / "extension/vis_extension_peer.py"
    package = tmp_path_factory.mktemp("extension-waits")
    subprocess.run(
        [sys.executable, ROOT / "scripts/stage-session-data.py", package], check=True
    )
    return package / "extension/vis_extension_peer.py"


class Host:
    """The gateway side of one connection."""

    def __init__(self, process, package):
        self.process = process
        self.owner = {} if package is None else {"package": package}
        self.frames = queue.Queue()
        self.asked = []
        self.ids = iter(range(1, 1000))
        threading.Thread(target=self.read, daemon=True).start()

    def read(self):
        for line in self.process.stdout:
            self.frames.put(json.loads(line))
        self.frames.put(None)

    def send(self, **frame):
        self.process.stdin.write(json.dumps(frame).encode() + b"\n")
        self.process.stdin.flush()

    def request(self, op, **fields):
        ident = next(self.ids)
        self.send(id=ident, op=op, **fields)
        return ident

    def call(self, target, call):
        return self.request(
            "call",
            target=target,
            kind="tool",
            call=call,
            arguments={},
            context=CONTEXT,
            **self.owner,
        )

    def reply(self, ident):
        """The next frame must be the reply to `ident`."""
        frame = self.frames.get(timeout=30)
        assert frame is not None, "the worker ended"
        assert ("op" in frame, frame["id"]) == (False, ident), frame
        return frame

    def ask(self, *path):
        """The next frame must ask for this service. Give its id."""
        frame = self.frames.get(timeout=30)
        assert frame is not None, "the worker ended"
        assert frame.get("op") == "host_call", frame
        service, payload = frame["service"], frame["payload"]
        self.asked.append((service, *path[1:]))
        assert service == path[0], frame
        if path[1:]:
            assert payload["op"] == path[1], frame
        return frame["id"]

    def answer(self, ident, value):
        self.send(id=ident, value=value)


@pytest.fixture(params=[None, "fixture"])
def host(request, peer, tmp_path):
    (tmp_path / "entry.py").write_text(SOURCE)
    with subprocess.Popen(
        [sys.executable, "-I", "-B", peer, "worker"],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
    ) as process:
        host = Host(process, request.param)
        try:
            host.reply(host.request("hello", role="extension", protocol_version=1))
            declaration = {"tools": [{"id": name} for name in TOOLS]}
            bound = host.request(
                "bind",
                package_dir=str(tmp_path),
                implementation="entry.py",
                declaration=declaration,
                prepared={},
                **host.owner,
            )
            assert host.reply(bound)["value"] == {"bound": TOOLS}
            yield host
            assert host.reply(host.request("stop"))["value"] is None
            assert process.wait(timeout=30) == 0
        finally:
            process.kill()


ANSWER = {"is_submitted": True, "values": {"note": "Yes"}}
SIGNAL = {
    "topic": "board.update",
    "data": {"card": 7},
    "scope": "session",
    "published_at": 1,
}


def open_wait(host, target, service, call="outer"):
    """Start a call and give its id and the id of its open wait."""
    ident = host.call(target, call)
    host.answer(host.ask(service, "open"), {"id": "receipt"})
    return ident, host.ask(service, "poll")


def test_an_input_waits_in_one_request_beside_other_work(host):
    call, wait = open_wait(host, "ask", "input-cancel")
    host.answer(host.ask("state-set"), None)
    host.answer(wait, ANSWER)
    assert host.reply(call)["value"] == "Yes"
    assert host.asked == [
        ("input-cancel", "open"),
        ("input-cancel", "poll"),
        ("state-set",),
    ]


def test_a_signal_waits_in_one_request_beside_other_work(host):
    call, wait = open_wait(host, "listen", "bus-subscribe")
    host.answer(host.ask("state-set"), None)
    host.answer(wait, {"signal": SIGNAL})
    host.answer(host.ask("bus-subscribe", "close"), {"is_closed": True})
    assert host.reply(call)["value"] == 7
    assert [ask[1:] for ask in host.asked].count(("poll",)) == 1


def test_a_nested_call_runs_while_the_parent_waits(host):
    call, wait = open_wait(host, "ask", "input-cancel")
    host.answer(host.ask("state-set"), None)
    nested = host.call("version", "inner")
    assert host.reply(nested)["value"] == "1.0.0"
    host.answer(wait, ANSWER)
    assert host.reply(call)["value"] == "Yes"


def test_a_cancel_ends_a_wait_at_once(host):
    call, _ = open_wait(host, "ask", "input-cancel")
    host.answer(host.ask("state-set"), None)
    cancel = host.request("cancel", call="outer", **host.owner)
    assert host.reply(cancel)["value"] is None
    assert host.reply(call)["error"]["code"] == "cancelled"
    # The lane serves the next call.
    assert host.reply(host.call("version", "next"))["value"] == "1.0.0"


def test_an_exit_ends_its_call_and_not_the_lane(host):
    assert host.reply(host.call("leave", "first"))["error"] == {
        "code": "extension-error",
        "message": "3",
    }
    assert host.reply(host.call("version", "next"))["value"] == "1.0.0"
