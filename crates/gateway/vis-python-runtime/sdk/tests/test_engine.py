"""Installed SDK against real HTTP engines and a deterministic model endpoint.

Set VIS_TEST_LOCAL_COMMAND to the engine argv. No gateway discovery, existing
sessions, remote models or user configuration are used. Only the model is a double.
"""

import asyncio
import inspect
import json
import os
import shutil
import signal
import threading
import time
from concurrent.futures import ThreadPoolExecutor
from contextlib import ExitStack, asynccontextmanager, closing
from contextvars import Context
from pathlib import Path

import httpx
import pytest
from blockether import vis
from blockether.vis import (
    AsyncClient,
    Client,
    Council,
    Group,
    Session,
    View,
    aio,
    errors,
    hitl,
    ui,
)
from blockether.vis.activity import ActivityProjection
from blockether.vis.transcript import TurnTranscript
from blockether.vis.types import Event
from sdk_fixture import PROVIDER_EXTENSION as PROVIDER_EXTENSION
from sdk_fixture import engine_command, real_client, write_config
from sdk_fixture import sdk_fixture as sdk_fixture


class ActivityFeed:
    """Give the whole Activity receipts that each event of a stream changes."""

    def __init__(self):
        self.turns = {}

    def __call__(self, event):
        if event.type not in ("step.updated", "block.updated"):
            return []
        held = self.turns.setdefault(event.turn_id, TurnTranscript(event.turn_id))
        held.apply(event)
        position = (
            event.data["step"]["position"]
            if event.type == "step.updated"
            else int(event.data["step_id"].rpartition(":")[2])
        )
        return [
            ActivityProjection.from_wire(block["activity"])
            for step in held.steps
            if step["position"] == position
            for block in step["blocks"]
            if block.get("activity")
        ]


def activity_rows(projection):
    """Include SDK child invocations inside a Python-execution row."""
    pending = list(projection.rows) if projection else []
    while pending:
        row = pending.pop()
        yield row
        pending.extend(row.children or ())


# An idle engine keeps its memory, and a test with its own engine adds to that.
# The snapshot test uses two shared engines at the same time.
SHARED_ENGINES = 2


@pytest.fixture(scope="module")
def engines(tmp_path_factory):
    """Engines that the tests of this module share.

    An engine start is most of the time of a test. Each Council toggle has one
    engine with its own home, started at its first use. A test still
    has its own project, model endpoint and sessions. At most `SHARED_ENGINES` run:
    a new one stops the engine that was idle for the longest time. The tests of one
    toggle stand together, so a run in file order starts each engine one time.
    """
    started = {}
    with ExitStack() as stack:

        def engine(council):
            key = council
            if key in started:
                home, client, process, stop = started.pop(key)
                if process.poll() is None and not client._backend._closed:
                    started[key] = home, client, process, stop
                    return home, client
                # This engine stopped: the next test gets a new one. The checks of
                # its stop still run, so a gateway that died by itself fails here.
                stop.close()
            if len(started) == SHARED_ENGINES:
                started.pop(next(iter(started)))[-1].close()
            home = tmp_path_factory.mktemp("home") / "home"
            processes = []
            stop = stack.enter_context(ExitStack())
            with pytest.MonkeyPatch.context() as patch:
                command = engine_command(patch, home)
                # An engine keeps the environment of its start: give it no
                # directory of the test that started it.
                patch.setenv("VIS_OUTSIDE_HOME", str(home.parent / "outside"))
                write_config(home, council=council)
                # Cached clients can close in a different order than they open.
                # Keep their context tokens out of the test runner's context.
                ctx = Context()
                service = real_client(
                    command,
                    tmp_path_factory.mktemp("engine"),
                    on_process=processes.append,
                )
                client = ctx.run(service.__enter__)
                stop.callback(ctx.run, service.__exit__, None, None, None)
            started[key] = home, client, processes[0], stop
            return home, client

        yield engine


def test_real_agent_tool_view_activity_and_cancellation(tmp_path, monkeypatch, engines):
    # This fixture has no user data; diagnose unsolicited stdout without allowing it.
    decode = json.loads

    def checked_json(data, *args, **kwargs):
        try:
            return decode(data, *args, **kwargs)
        except json.JSONDecodeError:
            pytest.fail(f"non-JSON fixture transport output: {data[:200]!r}")

    monkeypatch.setattr(json, "loads", checked_json)
    decode_event = Event.from_wire

    def checked_event(value):
        try:
            return decode_event(value)
        except errors.ProtocolError:
            pytest.fail(f"invalid fixture event: {value!r}")

    monkeypatch.setattr(Event, "from_wire", checked_event)
    with sdk_fixture(tmp_path, monkeypatch, engines=engines) as (
        client,
        work,
        requests,
    ):
        session = Session.create(title="SDK fixture", root=str(work))
        for mode in ("complete", "cancel", "complete"):
            turn = session.send(mode)
            seen = []
            pending_input = None
            progress_seen = False
            terminal_seen = False
            opened_views = {}
            closed_ids = set()
            feed = ActivityFeed()
            with session.events(
                cursor=turn.cursor, reconnects=0, idle_timeout=30
            ) as events:
                for event in events:
                    seen.append(event)
                    receipts = feed(event)
                    progress_seen |= any(
                        row.presentation
                        and row.presentation["summary"] == "Awaiting answer"
                        for receipt in receipts
                        for row in activity_rows(receipt)
                    )
                    if event.type == "step.updated" and event.data["step"].get("error"):
                        pytest.fail(f"fixture engine error: {str(event.data)[:1200]}")
                    if event.type == "view.open":
                        opened_views[event.view.kind] = event.view.view_id
                        if event.view.kind == "live":
                            assert any(
                                v.id == event.view.view_id
                                for v in View.list(session=session)
                            )
                        else:
                            assert any(
                                v.id == event.view.view_id
                                for v in hitl.pending(session=session)
                            )
                            pending_input = next(
                                item
                                for item in hitl.pending(session=session)
                                if item.id == event.view.view_id
                            )
                    # Activity frames coalesce. Keep the form pending until the
                    # intermediate presentation has crossed the transport.
                    if pending_input is not None and progress_seen:
                        if mode == "complete":
                            assert pending_input.reply({"name": "Ada"})["is_accepted"]
                        else:
                            turn.cancel()
                        pending_input = None
                    if event.type == "view.close":
                        closed_ids.add(event.view.view_id)
                    terminal_seen |= event.type in {
                        "turn.completed",
                        "turn.failed",
                        "turn.cancelled",
                        "turn.interrupted",
                    }
                    # Cancellation can end the turn before the worker closes its input.
                    if (
                        terminal_seen
                        and opened_views.keys() == {"input", "live"}
                        and closed_ids.issuperset(opened_views.values())
                    ):
                        break
                    assert len(seen) < 200, [e.type for e in seen]
            if "input" not in opened_views:
                pytest.fail(
                    "missing input View; fixture tool evidence: "
                    + repr(
                        [(e.type, e.data) for e in seen if e.type.startswith("block.")]
                    )[:3000]
                )
            closed_views = {
                e.view.kind: e.view.result for e in seen if e.type == "view.close"
            }
            assert set(closed_views) == {"input", "live"}, (
                mode,
                [(e.type, e.view.kind if e.view else None) for e in seen],
            )
            assert terminal_seen, (mode, [e.type for e in seen])
            assert closed_ids == set(opened_views.values())
            # Public close receipts must not disclose the form answer. HTTP
            # omits the live picture already delivered by open/patch.
            assert set(closed_views["input"].to_wire()) == {"reason"}
            assert closed_views["live"].view is None
            replay = ActivityFeed()
            receipts = [receipt for event in seen for receipt in replay(event)]
            rows = [row for receipt in receipts for row in activity_rows(receipt)]
            assert any(
                row.presentation
                and row.presentation["headline"] == "SDK flow"
                and row.presentation["summary"] == "Awaiting answer"
                for row in rows
            ), [(row.operation, row.state, row.presentation) for row in rows]
            assert any(
                row.presentation
                and row.presentation["content"]
                and row.presentation["content"][0]["type"] == "progress"
                for row in rows
            )
            result = turn.wait(timeout=30)
            assert result["status"] == (
                "completed" if mode == "complete" else "cancelled"
            ), result
            assert hitl.pending(session=session) == []
            assert View.list(session=session) == []
            if mode == "complete":
                assert any(e.type == "view.patch" for e in seen)
                assert any(receipt.counts.succeeded for receipt in receipts)
                assert any(
                    row.presentation
                    and row.presentation["summary"] == "success"
                    and row.presentation["content"][0]["text"] == "SDK stage: success"
                    for row in rows
                )
        assert len(requests) == 5
        for request in requests:
            assert request["_test_path"] == "/v1/chat/completions"
            headers = {
                key.lower(): value for key, value in request["_test_headers"].items()
            }
            assert headers["authorization"] == "Bearer fixture-provider"
            # Header maps follow whole-field precedence, not a deep merge.
            assert headers["x-sdk-preset"] == "kept"
            assert request["sdk_marker"] == {"keep_this_key": "preserved"}
        assert session.transcript().content
        assert len(session.turns()) == 3
        session.delete()


def test_real_agent_cancellation_reclaims_native_extension_wait(
    tmp_path, monkeypatch, engines
):
    code = "r = sdk_native_wait()\nprint(await r if hasattr(r, '__await__') else r)"
    with sdk_fixture(tmp_path, monkeypatch, tool_code=code, engines=engines) as (
        client,
        work,
        _,
    ):
        session = Session.create(root=str(work))
        turn = session.send("Cancel an extension blocked in C")
        pid = None
        feed = ActivityFeed()
        with session.events(cursor=turn.cursor, reconnects=0) as events:
            for event in events:
                for row in (r for a in feed(event) for r in activity_rows(a)):
                    presentation = row.presentation
                    if presentation and presentation["headline"] == "Native wait":
                        pid = int(presentation["summary"])
                        break
                if pid or event.type in {
                    "turn.completed",
                    "turn.failed",
                    "turn.cancelled",
                    "turn.interrupted",
                }:
                    break
        assert pid and pid != os.getpid(), "extension did not enter its native wait"
        turn.cancel()
        assert turn.wait(timeout=30)["status"] == "cancelled"
        deadline = time.monotonic() + 10
        while True:
            try:
                os.kill(pid, 0)
            except ProcessLookupError:
                break
            assert time.monotonic() < deadline, (
                "cancelled extension worker is still alive"
            )
            time.sleep(0.05)
        session.delete()


def hook_extension(index):
    """An extension with a fixed prompt and a context hook; the first adds a symbol."""
    declare = "ext.tool(hook_probe)" if index == 0 else ""
    return f"""from blockether.vis import Extension
def hook_ctx(env):
    return "Hook context {index}."
def hook_probe():
    "Return a marker from the trusted extension worker."
    return "EXT-ALIVE"
ext = Extension("hook-{index}", description="Hook fixture",
    alias="hook_{index}", ctx=hook_ctx, prompt="Hook prompt {index}.")
{declare}
"""


def test_real_cancel_during_stream_keeps_extension_hooks(tmp_path, monkeypatch):
    # Seven context hooks run as parallel futures (#465). A cancel while the model
    # streams must not stop the extension worker or interrupt those hooks.
    streaming = threading.Event()

    def stall(body):
        users = [m for m in body["messages"] if m.get("role") == "user"]
        if "STALL" not in str(users[-1:]):
            return False
        streaming.set()
        return True

    code = "r = hook_probe()\nprint('SANDBOX-OK', await r if hasattr(r, '__await__') else r)"
    with sdk_fixture(
        tmp_path,
        monkeypatch,
        tool_code=code,
        stall=stall,
        project_extensions={f"hooks_{i}.py": hook_extension(i) for i in range(7)},
    ) as (client, work, requests):
        session = Session.create(root=str(work))

        def python_turn(runs):
            assert session.send(f"RUN {runs}").wait(timeout=60)["status"] == "completed"
            seen = json.dumps(requests[-1]["messages"]).count("SANDBOX-OK EXT-ALIVE")
            assert seen == runs, requests[-1]["messages"][-3:]

        python_turn(1)
        for run in (2, 3, 4):
            streaming.clear()
            turn = session.send(f"STALL {run}")
            assert streaming.wait(120), "the model stream did not start"
            time.sleep(1.0)
            turn.cancel()
            assert turn.wait(timeout=60)["status"] == "cancelled"
            python_turn(run)
        # Read the log before the delete: closing a session stops hooks that still run.
        keys = ("retired", "ctx-failed", "ctx-contributions-failed", "prompt-failed")
        warnings = []
        for log in (tmp_path / "home").rglob("*.log"):
            lines = log.read_text(errors="replace").splitlines()
            # Keep the data and ctx lines and the events just before each warning.
            warnings += [
                "\n".join(lines[max(0, i - 6) : i + 3])
                for i, line in enumerate(lines)
                if any(k in line for k in keys)
            ]
        assert not warnings, "\n----\n".join(warnings)
        session.delete()


def test_real_council_disabled(tmp_path, monkeypatch, engines):
    with sdk_fixture(
        tmp_path,
        monkeypatch,
        # Subagents are also off, so the sandbox binds no Council name at all.
        tool_code=(
            "assert 'council' not in session\n"
            "try:\n"
            "    council\n"
            "except NameError:\n"
            "    print('Council tools are unavailable')\n"
        ),
        engines=engines,
    ) as (client, work, requests):
        session = Session.create(title="Council disabled", root=str(work))
        assert (
            session.send("Verify the default").wait(timeout=30)["status"] == "completed"
        )
        team = Council(session=session)
        with pytest.raises(errors.GatewayError) as refused:
            team.run(["Work"])
        assert refused.value.status == 409
        with pytest.raises(errors.GatewayError) as disabled:
            team.members()
        assert disabled.value.status == 409
        assert len(requests) == 2
        assert all(
            "## Council: messages" not in str(message.get("content", ""))
            for request in requests
            for message in request["messages"]
            if message["role"] == "system"
        )
        (turn,) = json.loads(session.transcript().content)["turns"]
        blocks = [block for step in turn["steps"] for block in step["blocks"]]
        assert [(block.get("error"), block.get("stdout")) for block in blocks] == [
            (None, "Council tools are unavailable\n")
        ]
        session.delete()


@pytest.mark.parametrize("respond", [True, False], ids=["handshake", "timeout"])
def test_real_mcp_stdio_probe_reclaims_process(tmp_path, monkeypatch, respond, engines):
    python = shutil.which("python3")
    if not python:
        pytest.skip("python3 is required for the stdio MCP fixture")
    server = Path(__file__).with_name("mcp_stdio.py")
    with sdk_fixture(tmp_path, monkeypatch, engines=engines) as (
        client,
        work,
        requests,
    ):
        marker = work / "mcp.pid"
        program = (
            "import os, pathlib, runpy, sys, time; "
            "pathlib.Path(sys.argv[1]).write_text(str(os.getpid())); "
            + (
                "runpy.run_path(sys.argv[2], run_name='__main__')"
                if respond
                else "time.sleep(60)"
            )
        )
        try:
            candidate = {
                "name": "sdk-process-cleanup",
                "server": {
                    "transport": "stdio",
                    "command": python,
                    "args": ["-c", program, str(marker), str(server)],
                    "timeout_ms": 1000,
                },
            }
            if respond:
                try:
                    result = client.routes.post_mcp_servers_test(body=candidate)
                except errors.GatewayError as refusal:
                    pytest.fail(f"MCP handshake failed: {refusal}")
                assert result["is_connected"] is True
                assert [tool["name"] for tool in result["tools"]] == ["echo"]
            else:
                with pytest.raises(errors.GatewayError) as failure:
                    client.routes.post_mcp_servers_test(body=candidate)
                assert failure.value.code == "timeout"
            assert marker.is_file(), "MCP fixture never started"
            pid = int(marker.read_text())
            deadline = time.monotonic() + 5
            while True:
                try:
                    os.kill(pid, 0)
                except ProcessLookupError:
                    break
                assert time.monotonic() < deadline, "MCP probe left its child alive"
                time.sleep(0.01)
            assert not requests
            assert not client.routes.get_mcp_servers()["servers"], (
                "Probe must not save a server"
            )
        finally:
            # Also reap a child when transport setup fails before returning a connection.
            deadline = time.monotonic() + 2
            while not marker.exists() and time.monotonic() < deadline:
                time.sleep(0.01)
            if marker.exists():
                try:
                    os.kill(int(marker.read_text()), signal.SIGKILL)
                except ProcessLookupError:
                    pass


def test_real_concurrent_sessions_keep_repeated_turns_isolated(
    tmp_path, monkeypatch, engines
):
    with sdk_fixture(
        tmp_path,
        monkeypatch,
        tool_code="print(sum(range(1000)))",
        engines=engines,
    ) as (client, work, requests):
        # SDK clients belong to one calling thread. Share only the fixture origin.
        url = client._backend._url
        markers = [f"isolated-sdk-project-{index}" for index in range(4)]
        ready = threading.Barrier(len(markers), timeout=30)

        def exercise(index):
            with Client.gateway(url, token="sdk-fixture-token", timeout=60):
                session = Session.create(root=str(work))
                try:
                    ready.wait()
                    for turn_index in range(3):
                        turn = session.send(
                            f"{markers[index]} turn {turn_index}: compute sum"
                        )
                        if index % 2 == 0:
                            with session.events(
                                cursor=turn.cursor, reconnects=0
                            ) as events:
                                for event in events:
                                    if event.type == "step.updated":
                                        step = event.data["step"]
                                        assert not step.get("error"), step
                                    if event.type in {
                                        "turn.completed",
                                        "turn.failed",
                                        "turn.cancelled",
                                        "turn.interrupted",
                                    }:
                                        assert event.type == "turn.completed", (
                                            event.data
                                        )
                                        break
                        assert turn.wait(timeout=60)["status"] == "completed"
                    transcript = str(session.transcript().content)
                    assert "499500" in transcript
                    assert all(
                        f"{markers[index]} turn {turn_index}" in transcript
                        for turn_index in range(3)
                    )
                    assert all(
                        marker not in transcript
                        for other, marker in enumerate(markers)
                        if other != index
                    )
                finally:
                    session.delete()

        with ThreadPoolExecutor(max_workers=len(markers)) as executor:
            list(executor.map(exercise, range(len(markers))))
        assert len(requests) == 24


def _last_user(body):
    """The text of the newest user message in a model request."""
    users = [m for m in body["messages"] if m["role"] == "user"]
    return json.dumps(users[-1]["content"]) if users else ""


def _asked_with(requests, request, marker):
    """True when the model request for `request` carried `marker` in its messages."""
    return any(
        request in _last_user(body) and marker in json.dumps(body["messages"])
        for body in requests
    )


def _finish(session, request, *, cancel=False, during=None):
    """Send `request` and return its status. Once a block runs, call `during`, then
    cancel the turn when `cancel` is true."""
    turn = session.send(request)
    if cancel:
        with session.events(cursor=turn.cursor, reconnects=0) as events:
            for event in events:
                if event.type.startswith("block."):
                    if during is not None:
                        during()
                    turn.cancel()
                    break
    return turn.wait(timeout=60)["status"]


def test_real_snapshot_continues_on_another_engine(tmp_path, monkeypatch, engines):
    # Two engines with their own homes, databases and model endpoints stand for two
    # computers (#405). B starts its own engine.
    seen = {}

    def code(_position):
        if "slow-turn" in _last_user(seen["now"][-1]):
            return "import asyncio\nawait asyncio.sleep(120)"
        return "print('noted')"

    def refuse(body):
        return "broken-turn" in _last_user(body)

    (tmp_path / "a").mkdir()
    (tmp_path / "b").mkdir()
    with (
        sdk_fixture(
            tmp_path / "a",
            monkeypatch,
            tool_code=code,
            refuse=refuse,
            engines=engines,
        ) as (a, a_work, a_requests),
        sdk_fixture(
            tmp_path / "b",
            monkeypatch,
            tool_code="print('noted')",
        ) as (b, b_work, b_requests),
    ):
        seen["now"] = a_requests
        with a.bind():
            original = Session.create(title="Durable talk", root=str(a_work))
            assert _finish(original, "remember the word ORCA-4127") == "completed"
            running = []
            assert (
                _finish(
                    original,
                    "slow-turn: wait",
                    cancel=True,
                    during=lambda: running.append(original.export()),
                )
                == "cancelled"
            )
            assert _finish(original, "broken-turn: fail") == "failed"
            snapshot = tmp_path / "talk.vissnap"
            snapshot.write_bytes(original.export())
            data = snapshot.read_bytes()
            assert Session.snapshot_manifest(data)["counts"]["turns"] == 3

        with b.bind():
            restored = Session.restore(data, root=str(b_work))
        with b.bind():
            listed = [row.id for row in Session.list(limit=20)["sessions"]]
        assert restored.id in listed
        assert restored.id != original.id
        with b.bind():
            assert [t["status"] for t in restored.turns()] == [
                "completed",
                "cancelled",
                "failed",
            ]
            assert restored.select_model("sdk-fixture", "sdk-test").model == "sdk-test"
            assert _finish(restored, "follow-up-on-b: which word?") == "completed"
            assert _asked_with(b_requests, "follow-up-on-b", "ORCA-4127")

            # A snapshot taken while a turn ran restores that turn as stopped and continues.
            paused = Session.restore(running[0], root=str(b_work))
            assert [t["status"] for t in paused.turns()] == ["completed", "cancelled"]
            assert _finish(paused, "follow-up-on-paused: which word?") == "completed"
            assert _asked_with(b_requests, "follow-up-on-paused", "ORCA-4127")

        # The same file restores again as a second session; a key restores it once.
        with b.bind():
            again = Session.restore(data, root=str(b_work))
        assert again.id != restored.id
        with b.bind():
            keyed = Session.restore(data, root=str(b_work), key="talk-1")
        with b.bind():
            assert Session.restore(data, root=str(b_work), key="talk-1").id == keyed.id

        # Reimport: the session that B continued goes back to A and continues there.
        with b.bind():
            moved = restored.export()
        with a.bind():
            back = Session.restore(moved, root=str(a_work))
        seen["now"] = a_requests
        with a.bind():
            assert len(back.turns()) == 4
            assert _finish(back, "follow-up-on-a: which word?") == "completed"
            assert _asked_with(a_requests, "follow-up-on-a", "ORCA-4127")
            assert _asked_with(a_requests, "follow-up-on-a", "follow-up-on-b")
        with a.bind():
            for session in (original, back):
                session.delete()
        with b.bind():
            for session in (restored, paused, again, keyed):
                session.delete()


def test_real_headless_restart_preserves_private_space(tmp_path, monkeypatch):
    home = tmp_path / "home"
    state = home / ".vis"
    monkeypatch.setenv("VIS_HOME", str(state))
    monkeypatch.setenv("CI", "true")
    slots = [
        state / name
        for name in (
            "installation.intent",
            "identity.sealed",
            "activation.pending",
            "installation.pins",
            "council-spaces.sqlite",
        )
    ]
    with sdk_fixture(tmp_path, monkeypatch) as (client, work, _):
        project = client.routes.post_projects(body={"name": "Private SDK project"})
        session = Session.create(title="Headless", root=str(work))
        session.update(project_id=project["id"])
        space = Group.create("Release", project_id=project["id"], color="blue")
        session.assign_group(space)
        space.update(archived=True)
        session_id, space_id = session.id, space.id

    command = engine_command(monkeypatch, home)
    # Exclusive creation also checks that first launch left each slot absent.
    for slot in slots:
        slot.mkdir()
    for _ in range(2):
        with real_client(command, work):
            restored = Session.get(session_id)
            group = restored.group()
            assert group is not None and group.id == space_id and group.is_archived
        for slot in slots:
            assert not list(slot.iterdir())


def test_real_session_group_reads_live_membership(tmp_path, monkeypatch, engines):
    with sdk_fixture(tmp_path, monkeypatch, engines=engines) as (client, work, _):
        session = Session.create(title="Private Space SDK", root=str(work))
        assert session.group() is None
        project = client.routes.post_projects(body={"name": "Private Space SDK"})
        session.update(project_id=project["id"])
        space = Group.create("Release", project_id=project["id"], color="blue")
        session.assign_group(space)
        assert session.group() == space
        space.update(archived=True)
        assert session.group().is_archived
        session.assign_group(None)
        assert session.group() is None


def test_real_council_roundtrip(tmp_path, monkeypatch, engines):
    # Real engine, SQLite and transports; the model barrier is the only scheduling double.
    ready, release = threading.Event(), threading.Event()

    def before_reply(_position):
        ready.set()
        assert release.wait(30), "SDK did not release the model fixture"

    with sdk_fixture(
        tmp_path,
        monkeypatch,
        council=True,
        tool_code=(
            "threads = await council.threads()\n"
            "entry = await council.publish('Host continuation', thread_id=threads['entries'][0]['thread_id'])\n"
            "assert (await council.get(entry['entry_id']))['source'] == 'host'\n"
            "print(ctx['council'])"
        ),
        before_reply=before_reply,
        engines=engines,
    ) as (client, work, requests):
        session = Session.create(title="Council SDK", root=str(work))
        project = client.routes.post_projects(body={"name": "Council SDK"})
        session.update(project_id=project["id"])
        readonly = Council(session=session)
        assert readonly.members() == []
        assert readonly.threads().entries == ()
        bound, entry = None, None
        for generation in range(2):
            ready.clear()
            release.clear()
            turn = session.send("Continue the fixture")
            try:
                assert ready.wait(30), "model request was not observed"
                active = Council(session=session)
                assert [member.session_id for member in active.members()] == [
                    session.id
                ]
                with pytest.raises(errors.GatewayError) as inactive:
                    readonly.publish("Must not bind an idle handle")
                assert inactive.value.status == 409
                for invalid in (
                    {"content": " "},
                    {"content": "é" * 32769},
                    {"content": "Valid", "title": "two\nlines"},
                ):
                    with pytest.raises(errors.GatewayError) as invalid_request:
                        active.publish(**invalid)
                    assert invalid_request.value.status == 400
                if generation == 0:
                    bound = active
                    entry = bound.publish(
                        "SDK conversation",
                        title="SDK\n",
                        ping="all",
                        idempotency_key="sdk-retry",
                    )
                    assert entry.title == "SDK"
                    assert (
                        entry.source == "sdk"
                        and entry.source_ref.session_id == session.id
                        and entry.ping == ()
                    )
                    assert entry.source_ref.session_state_id
                    assert entry.source_ref.turn == 1
                    assert entry.source_ref.iteration == 1
                    thread_id = bound.threads().entries[0].thread_id
                    assert thread_id == entry.thread_id
                    continuation = bound.publish(
                        "SDK continuation", thread_id=thread_id
                    )
                    first_page = bound.read(thread_id=thread_id, limit=1)
                    assert first_page.entries == (entry,) and first_page.has_more
                    assert bound.read(
                        thread_id=thread_id, after=first_page.after
                    ).entries == (continuation,)
                    assert bound.get(entry.entry_id) == entry
                else:
                    with pytest.raises(errors.GatewayError) as stale:
                        bound.publish("Must not rebind")
                    assert stale.value.status == 409
                    assert (
                        bound.publish(
                            "SDK conversation",
                            title="SDK",
                            ping="all",
                            idempotency_key="sdk-retry",
                        )
                        == entry
                    )
                    active.publish(
                        "New active generation",
                        thread_id=entry.thread_id,
                    )
            finally:
                release.set()
            operations = {}
            feed = ActivityFeed()
            with session.events(cursor=turn.cursor, reconnects=0) as events:
                for event in events:
                    for row in (r for a in feed(event) for r in activity_rows(a)):
                        if row.operation.startswith("council."):
                            operations[row.id] = row.operation
                    if event.type in {
                        "turn.completed",
                        "turn.failed",
                        "turn.cancelled",
                        "turn.interrupted",
                    }:
                        break
            # User request: the UI shows the Council, so a Council call has no row.
            assert operations == {}
            assert turn.wait(timeout=30)["status"] == "completed"
            assert (
                bound.publish(
                    "SDK conversation",
                    title="SDK",
                    ping="all",
                    idempotency_key="sdk-retry",
                )
                == entry
            )
            assert bound.members() == []
        assert (
            len(requests) == 4
        )  # No Council request started a turn or extra iteration.
        for request in requests:
            assert any(
                "## Council: messages" in str(message.get("content", ""))
                for message in request["messages"]
                if message["role"] == "system"
            )
        transcript = json.loads(session.transcript().content)
        assert f"'group': '{bound.group_id}'" in str(transcript)
        assert "council_publications" in str(transcript)
        host_entries = [
            row
            for row in bound.read(thread_id=entry.thread_id).entries
            if row.source == "host"
        ]
        assert len(host_entries) == 2
        assert all(row.source_ref.session_id == session.id for row in host_entries)
        assert [row.source_ref.turn for row in host_entries] == [1, 2]
        assert all(row.source_ref.iteration == 1 for row in host_entries)
        assert all(row.source_ref.session_turn_soul_id for row in host_entries)
        assert all(row.source_ref.session_turn_state_id for row in host_entries)
        assert all(row.source_ref.session_turn_iteration_id for row in host_entries)
        assert all(
            str(row.entry_id) in str(transcript)
            and row.source_ref.operation_id in str(transcript)
            for row in host_entries
        )
        assert len(session.turns()) == 2
        session.delete()
        client.routes.delete_project(project["id"])


def test_real_council_explicit_ping_wakes_an_idle_peer(tmp_path, monkeypatch, engines):
    ready, release = threading.Event(), threading.Event()

    def before_reply(position):
        if position == 1:
            ready.set()
            assert release.wait(30), "SDK did not release the author"

    def settled_turns(session, count):
        deadline = time.monotonic() + 30
        while True:
            turns = [row for row in session.turns() if row.get("council")]
            if len(turns) == count and all(
                row["status"] == "completed" for row in turns
            ):
                return turns
            assert time.monotonic() < deadline, ("peer did not settle", turns)
            time.sleep(0.05)

    with sdk_fixture(
        tmp_path,
        monkeypatch,
        council=True,
        tool_code="print('Council fixture')",
        before_reply=before_reply,
        engines=engines,
    ) as (client, work, requests):
        author = Session.create(title="Council author", root=str(work))
        peer = Session.create(title="Past parser research", root=str(work))
        turn = author.send("Ask the peer about its research")
        try:
            assert ready.wait(30), "author model request was not observed"
            conversation = Council(session=author)
            # "all" snapshots the ACTIVE peers, and an idle one is not among them.
            assert conversation.publish("Active peers only", ping="all").ping == ()
            assert peer.turns() == []
            entry = conversation.publish(
                "What did you learn about the parser?",
                ping=[peer.id, f"vis_session_id#{peer.id}"],
                idempotency_key="wake-once",
            )
            assert entry.ping == (peer.id,)
            assert Council(session=peer).get(entry.entry_id) == entry
            # An explicit ping resumes the idle peer of this group with its own context.
            turns = settled_turns(peer, 1)
            assert turns[-1]["council"]["entry_id"] == entry.entry_id
            # The repeated publication IS that entry, so it wakes nothing a second time.
            assert (
                conversation.publish(
                    entry.content,
                    ping=[peer.id],
                    idempotency_key="wake-once",
                )
                == entry
            )
            assert len([row for row in peer.turns() if row.get("council")]) == 1
        finally:
            release.set()
        assert turn.wait(timeout=30)["status"] == "completed"
        author.delete()
        peer.delete()


def test_real_council_reply_after_author_finishes_wakes_it(
    tmp_path, monkeypatch, engines
):
    author_ready, peer_ready = threading.Event(), threading.Event()
    release_author, release_peer = threading.Event(), threading.Event()

    def before_reply(position):
        if position == 1:
            author_ready.set()
            assert release_author.wait(30), "author was not released"
        elif position == 2:
            peer_ready.set()
            assert release_peer.wait(30), "peer was not released"

    def settled_turns(session, count):
        deadline = time.monotonic() + 30
        while True:
            turns = [row for row in session.turns() if row.get("council")]
            if len(turns) == count and all(
                row["status"] == "completed" for row in turns
            ):
                return turns
            assert time.monotonic() < deadline, ("session did not settle", turns)
            time.sleep(0.05)

    with sdk_fixture(
        tmp_path,
        monkeypatch,
        council=True,
        tool_code="print('Council fixture')",
        before_reply=before_reply,
        engines=engines,
    ) as (client, work, requests):
        author = Session.create(title="Council author", root=str(work))
        peer = Session.create(title="Council researcher", root=str(work))
        try:
            turn = author.send("Finish the initial research task")
            assert author_ready.wait(30), "author did not start"
            conversation = Council(session=author)
            entry = conversation.publish("Research question", ping=[peer.id])
            # The ping resumes the idle peer, which answers from inside its own turn.
            assert peer_ready.wait(30), "pinged peer did not start"
            release_author.set()
            assert turn.wait(timeout=30)["status"] == "completed"
            reply = Council(session=peer).publish(
                "Research findings",
                thread_id=entry.thread_id,
                ping=[author.id],
                idempotency_key="findings",
            )
            replies = [
                row
                for row in conversation.read(thread_id=entry.thread_id).entries
                if row.content == "Research findings"
            ]
            assert replies == [reply]
            assert reply.source == "sdk" and reply.ping == (author.id,)
            # The requester finished its turn; the reply still reaches it.
            assert settled_turns(author, 1)[-1]["council"]["entry_id"] == reply.entry_id
            assert len(author.turns()) == 2
            release_peer.set()
            assert settled_turns(peer, 1)[-1]["council"]["entry_id"] == entry.entry_id
            assert len(peer.turns()) == 1
        finally:
            release_author.set()
            release_peer.set()
            author.delete()
            peer.delete()


def test_real_council_managed_child_wakes_once(tmp_path, monkeypatch):
    hold, ready, release = threading.Event(), threading.Event(), threading.Event()

    def before_reply(position):
        if hold.is_set() and not ready.is_set():
            ready.set()
            assert release.wait(30), "parent was not released"

    def settled_turns(child, count):
        deadline = time.monotonic() + 30
        while True:
            turns = [row for row in child.turns() if row.get("council")]
            if len(turns) == count and all(
                row["status"] == "completed" for row in turns
            ):
                return turns
            assert time.monotonic() < deadline, ("managed child did not finish", turns)
            time.sleep(0.05)

    with sdk_fixture(
        tmp_path,
        monkeypatch,
        council=True,
        subagents=True,
        before_reply=before_reply,
        tool_code=(
            "if session['agent']['role'] == 'leader':\n"
            "    if '_fixture_child' not in globals():\n"
            "        [_fixture_child] = await council.run([{'task': 'Report fixture evidence', 'iteration_budget': 8}])\n"
            "        _fixture_result = await _fixture_child\n"
            "        print('Fixture child: ' + _fixture_result['session_id'])\n"
            "else:\n"
            "    for pending in session['council']['pending_replies']:\n"
            "        print(await council.publish('Fixture evidence', reply_to=pending['entry_id']))\n"
            "print('Managed Council fixture')"
        ),
    ) as (client, work, requests):
        parent = Session.create(title="Managed parent", root=str(work))
        turn = parent.send("Delegate a bounded task")
        assert turn.wait(timeout=30)["status"] == "completed"
        read = client.routes.get_session_turn_steps(parent.id, turn.id)
        children = [
            line.removeprefix("Fixture child: ")
            for step in read["steps"]
            for block in step["blocks"]
            for line in block.get("stdout", "").splitlines()
            if line.startswith("Fixture child: ")
        ]
        assert len(children) == 1
        child = Session.get(children[0])
        settled_turns(child, 1)
        hold.set()
        active = parent.send("Collect another child report")
        try:
            assert ready.wait(30), "parent model request was not observed"
            team = Council(session=parent)
            entry = team.publish(
                "Report again",
                ping=[child.id],
                idempotency_key="managed-wake",
            )
            turns = settled_turns(child, 2)
            assert turns[-1]["request"] == entry.content
            assert turns[-1]["council"]["entry_id"] == entry.entry_id
            assert (
                team.publish(
                    "Report again",
                    ping=[child.id],
                    idempotency_key="managed-wake",
                )
                == entry
            )
            assert len([row for row in child.turns() if row.get("council")]) == 2
        finally:
            release.set()
        assert active.wait(timeout=30)["status"] == "completed"
        child.delete()
        parent.delete()


@pytest.mark.parametrize("flavor", ["sync", "async"])
def test_real_gateway_watch_keeps_patch_before_close(
    tmp_path, monkeypatch, engines, flavor
):
    with sdk_fixture(tmp_path, monkeypatch, engines=engines) as (
        client,
        work,
        _,
    ):
        session = Session.create(title="Watch fixture", root=str(work))
        try:
            if flavor == "sync":
                with client.bind(session=session):
                    view = View.open("Watch", [ui.status("now", "Ready")])
                    watch = view.changed()
                    view.update(ui.status("now", "Changed"))
                    view.close()
                    assert watch.result(timeout=5) == "changed"
                    assert view.changed().result(timeout=5) == "closed"
                return

            async def exercise():
                async with AsyncClient.gateway(
                    client._backend._url, token="sdk-fixture-token"
                ) as async_client:
                    async with async_client.bind(session=session.id):
                        view = await aio.View.open("Watch", [ui.status("now", "Ready")])
                        armed = asyncio.Event()
                        request = async_client._backend._arequest

                        async def observe(method, path, *args):
                            reply = await request(method, path, *args)
                            if method == "POST" and path.endswith("/watch"):
                                armed.set()
                            return reply

                        with monkeypatch.context() as patch:
                            patch.setattr(async_client._backend, "_arequest", observe)
                            watch = asyncio.create_task(view.changed())
                            await asyncio.wait_for(armed.wait(), timeout=5)
                            await view.update(ui.status("now", "Changed"))
                            await view.close()
                            assert await asyncio.wait_for(watch, timeout=5) == "changed"
                            assert await view.changed() == "closed"

            asyncio.run(exercise())
        finally:
            session.delete()


def test_shortcuts_omit_optional_nulls_at_the_real_gateway(
    tmp_path, monkeypatch, engines
):
    with sdk_fixture(tmp_path, monkeypatch, engines=engines) as (
        client,
        work,
        _,
    ):
        session = Session.create(root=str(work))
        shortcut = {"key": "r", "action": "refresh", "node_id": None, "label": None}
        try:
            with client.bind(session=session):
                view = View.open(
                    "Shortcuts",
                    [ui.status("now", "Ready")],
                    placement="attachment",
                    shortcuts=[shortcut],
                )
                try:
                    view.set_shortcuts([shortcut])
                    with pytest.raises(errors.GatewayError, match="invalid-request"):
                        view.set_shortcuts([{**shortcut, "label": 3}])
                finally:
                    view.close()
        finally:
            session.delete()


def test_attach_and_raw_events_use_protocol_26(tmp_path, monkeypatch, engines):
    with sdk_fixture(tmp_path, monkeypatch, engines=engines) as (
        client,
        work,
        _,
    ):
        handshake = client.routes.get_capabilities()["protocol"]
        assert (
            handshake["protocol"],
            handshake["min_client"],
            handshake["min_gateway"],
        ) == (
            26,
            26,
            26,
        )
        old = httpx.get(
            f"{client._backend._url}/v1/attach",
            headers={
                "Authorization": "Bearer sdk-fixture-token",
                "X-Vis-Protocol": "25",
                "X-Vis-Min-Gateway-Protocol": "25",
            },
            timeout=30,
        )
        assert old.status_code == 426
        assert old.json()["error"]["type"] == "incompatible_protocol"

        session = Session.create(root=str(work))
        try:
            with closing(client.routes.get_attach(timeout=30)) as stream:
                ready = next(stream)
                assert ready["type"] == "stream.ready"
                assert client.routes.post_attach(
                    ready["stream_id"],
                    body={"attach": [{"session_id": session.id, "attach_id": 1}]},
                ) == {
                    "attached": [{"session_id": session.id, "attach_id": 1}],
                    "detached": [],
                    "missing": [],
                }
                attached = next(stream)
                assert attached["type"] == "session.attached"
                assert attached["session_id"] == session.id
                assert attached["reset"] is True

            with closing(session.events(cursor=2**53 - 1, idle_timeout=30)) as events:
                ready = next(events)
                gap = next(events)
            assert ready.type == "subscription.ready"
            assert (gap.type, gap.seq, gap.data["reason"]) == (
                "event.elided",
                ready.cursor,
                "replay_unavailable",
            )
        finally:
            session.delete()


@pytest.mark.parametrize("flavor", ["sync", "async"])
@pytest.mark.parametrize("failure", ["invalid_field", "project_conflict"])
def test_rejected_client_manifest_does_not_leave_a_session(
    tmp_path, monkeypatch, engines, flavor, failure
):
    if failure == "invalid_field":
        extension = vis.Extension(
            "bad-manifest",
            description="An invalid client extension.",
            permissions={"env": ["PRIVATE_SETTING"]},
        )
        message = r"invalid_client_extension\): A client extension cannot declare env\."
    else:
        extension = vis.Extension("sdk-fixture", description="A conflicting extension.")
        message = "client_extension_conflict"

    def read() -> None:
        """Read the fixture."""

    extension.tool(read, activity=vis.activity.Activity(label="Read"))
    with sdk_fixture(tmp_path, monkeypatch, engines=engines) as (
        client,
        work,
        _,
    ):

        def session_ids():
            return {
                session.id for session in Session.list(include_empty=True)["sessions"]
            }

        with closing(
            client.routes.get_attach(query={"fleet": True}, timeout=30)
        ) as events:
            assert next(events)["type"] == "stream.ready"
            before = session_ids()
            with pytest.raises(errors.GatewayError, match=message):
                if flavor == "sync":
                    with vis.Agent(work, client=client, extensions=[extension]):
                        pytest.fail("The gateway accepted the manifest")
                else:

                    async def exercise():
                        async with AsyncClient.gateway(
                            client._backend._url, token="sdk-fixture-token"
                        ) as async_client:
                            async with vis.AsyncAgent(
                                work, client=async_client, extensions=[extension]
                            ):
                                pytest.fail("The gateway accepted the manifest")

                    asyncio.run(exercise())
            assert session_ids() == before
            # A successful create marks the end of the assertion window.
            sentinel = Session.create(root=str(work))
            try:
                event = next(
                    event
                    for event in events
                    if event["type"] in {"session.created", "session.deleted"}
                )
                assert (event["type"], event["session_id"]) == (
                    "session.created",
                    sentinel.id,
                )
            finally:
                sentinel.delete()


async def _script_shell(api, call):
    shell = await call(api.Shell, 'read word; printf "result:%s" "$word"', is_tty=True)
    try:
        await call(shell.type, "fixture\n")
        result = await call(shell.wait, timeout=10)
        assert result.exit == 0
        assert "result:fixture" in (await call(shell.logs, 0))["out"]
    finally:
        if await call(shell.poll) is None:
            await call(shell.stop)

    shell = await call(api.Shell, "read word", is_tty=True)
    await call(shell.stop)
    async with asyncio.timeout(10):
        while (result := await call(shell.poll)) is None:
            await asyncio.sleep(0.02)
    assert result["status"] == "stopped"


async def _script_fs(api, call):
    source, copy, target = (Path("files") / name for name in ("one", "two", "three"))
    assert await call(api.fs.mkdir, source.parent)
    assert await call(api.fs.write, source, b"first\n") == 6
    assert await call(api.fs.read, source) == b"first\n"
    assert await call(api.fs.read_text, source) == "first\n"
    assert await call(api.fs.exists, source)
    info = await call(api.fs.stat, source)
    assert (info["kind"], info["size"]) == ("file", 6)
    assert await call(api.fs.copy, source, copy) == 6
    await call(api.fs.move, copy, target)
    assert sorted(await call(api.fs.list, source.parent)) == ["one", "three"]
    assert await call(api.fs.read, target) == b"first\n"
    assert await call(api.fs.remove, target)
    assert not await call(api.fs.exists, target)


async def _script_state(api, call):
    state = api.state
    await call(state.set, "one", {"n": 1})
    assert await call(state.get, "one") == {"n": 1}
    await call(state.update, {"one": 2, "two": None, "three": False})
    assert set(await call(state.keys)) == {"one", "two", "three"}
    assert dict(await call(state.items)) == {"one": 2, "two": None, "three": False}
    assert await call(state.pop, "two", "missing") is None
    assert await call(state.pop, "two", "missing") == "missing"
    await call(state.delete, "one")
    assert await call(state.get, "one", "missing") == "missing"
    await call(state.clear)
    assert await call(state.items) == []


async def _script_input(api, call, pending, reply):
    async def answer_request():
        async with asyncio.timeout(10):
            while not (requests := await pending()):
                await asyncio.sleep(0.02)
        [request] = requests
        assert request.title == "Read input"
        assert (await reply(request, {"value": "fixture-value"}))["is_accepted"]
        return request.id

    async with asyncio.TaskGroup() as tasks:
        ask = tasks.create_task(
            call(api.hitl.ask, "Read input", ui.password("value"), timeout=15)
        )
        request = tasks.create_task(answer_request())
    answer = ask.result()
    assert answer and answer.request_id == request.result()
    timeout = await call(api.hitl.ask, "No reply", ui.plaintext("value"), timeout=0.2)
    assert not timeout and timeout.reason == "timeout"
    assert await call(api.hitl.pending) == []
    return answer["value"]


async def _script_secrets(api, call, handle, work):
    value = await call(api.secrets.reveal, handle)
    assert value == "fixture-value"
    private = work / "private.txt"
    await call(api.secrets.write_file, private, value)
    assert private.read_text() == value
    assert private.stat().st_mode & 0o777 == 0o600
    assert await call(api.secrets.forget, handle)
    assert await call(api.secrets.reveal, handle) is None


async def _script_notify(api, call, session, flavor):
    async def notices(stream):
        seen = {}
        for _ in range(30):
            event = await call(next if flavor == "sync" else anext, stream)
            if event.type == "notification":
                seen[event.data["text"]] = event.data["level"]
                if len(seen) == 4:
                    return seen
        pytest.fail("Missing script notifications")

    levels = ("info", "success", "warn", "error")
    for level in levels:
        await call(getattr(api.notify, level), f"SDK {level}")
    # The gateway sends held notices to the next live listener, not the replay log.
    stream = session.events(reconnects=0, idle_timeout=5)
    try:
        assert await notices(stream) == {f"SDK {level}": level for level in levels}
    finally:
        await call(stream.close if flavor == "sync" else stream.aclose)


async def _script_events(api, call, flavor):
    stream = api.events.subscribe("fixture.*")
    read = asyncio.create_task(call(next if flavor == "sync" else anext, stream))
    try:
        async with asyncio.timeout(10):
            # The first read starts delivery. Publish until the reader is live.
            while not await call(api.events.publish, "fixture.changed", {"n": 1}):
                await asyncio.sleep(0.02)
            signal = await read
            assert (signal.topic, signal.data, signal.scope) == (
                "fixture.changed",
                {"n": 1},
                "session",
            )
    finally:
        if not read.done():
            # A live reader can still return after a failed assertion.
            await call(api.events.publish, "fixture.changed")
            await asyncio.wait_for(read, timeout=5)
        await call(stream.close if flavor == "sync" else stream.aclose)


async def _script_view(api, call):
    view = await call(api.View.open, "Script view", ui.status("sdk", "Ready"))
    try:
        assert view.id in {row.id for row in await call(api.View.list)}
    finally:
        await call(view.close)
    assert view.id not in {row.id for row in await call(api.View.list)}


@pytest.mark.parametrize("flavor", ["sync", "async"])
def test_real_script_sdk_families(tmp_path, monkeypatch, flavor, engines):
    @asynccontextmanager
    async def bind(client, session):
        if flavor == "sync":
            with client.bind(session=session):
                yield
        else:
            async with client.bind(session=session):
                yield

    async def exercise(client, work, reply_client):
        async def call(fn, *args, **kwargs):
            if flavor == "async":
                result = fn(*args, **kwargs)
                return await result if inspect.iscoroutine(result) else result
            return await asyncio.to_thread(fn, *args, **kwargs)

        api = aio if flavor == "async" else vis
        session = await call(api.Session.create, root=str(work))

        async def pending():
            with reply_client.bind(session=session.id):
                return await asyncio.to_thread(hitl.pending)

        async def reply(request, values):
            with reply_client.bind(session=session.id):
                return await asyncio.to_thread(request.reply, values)

        try:
            async with bind(client, session):
                await _script_shell(api, call)
                await _script_fs(api, call)
                await _script_state(api, call)
                handle = await _script_input(api, call, pending, reply)
                await _script_secrets(api, call, handle, work)
                await _script_events(api, call, flavor)
                await _script_notify(api, call, session, flavor)
                await _script_view(api, call)
        finally:
            await call(session.delete)

    with sdk_fixture(tmp_path, monkeypatch, engines=engines) as (
        client,
        work,
        _,
    ):
        url = client._backend._url
        if flavor == "sync":
            with (
                Client.gateway(url, token="sdk-fixture-token") as responder,
                client.bind(),
            ):
                asyncio.run(exercise(client, work, responder))
        else:

            async def async_gateway():
                async with AsyncClient.gateway(
                    url, token="sdk-fixture-token"
                ) as async_client:
                    await exercise(async_client, work, client)

            asyncio.run(async_gateway())
