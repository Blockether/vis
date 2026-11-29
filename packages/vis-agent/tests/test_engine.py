"""Installed SDK against real HTTP/stdio engines and a deterministic model endpoint.

Set VIS_TEST_LOCAL_COMMAND to the engine argv. No gateway discovery, existing
sessions, remote models or user configuration are used. Only the model is a double.
"""

import json
import os
import shlex
import shutil
import signal
import socket
import subprocess
import tempfile
import threading
import time
from concurrent.futures import ThreadPoolExecutor
from contextlib import ExitStack, contextmanager
from http.server import BaseHTTPRequestHandler
from itertools import count
from pathlib import Path

import pytest
from blockether.vis.engine import (
    Event,
    GatewayClient,
    GatewayError,
    ProtocolError,
    Sessions,
    _client,
    _local,
)
from local_http import LocalHTTPServer

EXTENSION = """import blockether.vis.extension as vis
def sdk_activity(phase, **_):
    return vis.ActivityPresentation("SDK flow", phase, (vis.ActivityText("SDK stage: " + phase),))

def sdk_flow(mode):
    "Run a deterministic tool, live View, form and state update."
    vis.activity.publish(vis.ActivityPresentation("SDK flow", "Awaiting answer", (vis.ActivityProgress("Waiting"),)))
    with vis.views.open("SDK flow", [vis.ui.status("now", "Waiting", tone="running")], flush_ms=0) as view:
        answer = vis.views.ask("SDK " + mode, [vis.ui.plaintext("name", label="Name", is_required=True)], timeout_ms=60000)
        if not answer:
            return {"reason": answer.reason}
        view.status("Answered", tone="ok")
        vis.state["name"] = answer["name"]
        return {"name": vis.state["name"]}

def sdk_native_wait(marker: str):
    "Wait inside C until cancellation reclaims this trusted extension worker."
    import _thread
    import os
    import threading
    from pathlib import Path
    # A raw `_thread` lock acquire stays in C. The runtime slices threading's
    # own waits, so a Condition wait would unwind on the interrupt.
    gate = threading.Lock()
    waiter = _thread.allocate_lock()
    waiter.acquire()
    def notify_waiting():
        with gate:
            Path(marker).write_text(str(os.getpid()))
    gate.acquire()
    threading.Thread(target=notify_waiting, daemon=True).start()
    gate.release()
    waiter.acquire(timeout=120)

vis.extension.register(vis.Extension(name="sdk-fixture", description="SDK integration fixture", alias="sdk",
    symbols=[vis.Symbol(sdk_flow, activity=vis.Activity(presenter="observation", label="SDK flow", render=sdk_activity)),
             vis.Symbol(sdk_native_wait)]))
"""


PROVIDER_EXTENSION = """import blockether.vis.extension as vis

def credential():
    return vis.ProviderCredential("fixture-provider", api_url=__MODEL_URL__,
        llm_headers=__CREDENTIAL_HEADERS__)

def enrich(provider, router_opts):
    return [vis.ProviderModel(m["name"], context=200000, is_tool_calls_supported=True)
            for m in provider["models"]]

vis.extension.register(vis.Extension(name="sdk-provider", description="Typed provider integration",
    providers=[vis.Provider("sdk-fixture", "SDK fixture", is_managed=__MANAGED__,
        preset=vis.ProviderPreset(base_url="http://127.0.0.1:1/v1", api_style="openai",
            default_models=["sdk-test"], llm_headers={"X-SDK-Preset": "kept"},
            extra_body={"sdk_marker": {"keep_this_key": "preserved"}}),
        get_token_fn=credential, status_fn=lambda: vis.ProviderStatus(True),
        enrich_models_fn=enrich)]))
"""


def activity_rows(projection):
    """Include SDK child invocations inside a Python-execution row."""
    pending = list(projection.rows) if projection else []
    while pending:
        row = pending.pop()
        yield row
        pending.extend(row.children or ())


@contextmanager
def model_endpoint(*, tool_code=None, before_reply=None, refuse=None, stall=None):
    requests = []
    positions = count(1)

    class Model(BaseHTTPRequestHandler):
        def log_message(self, *_):
            pass

        def do_POST(self):
            body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
            if refuse is not None and body.get("tools") and refuse(body):
                error = json.dumps({"error": {"message": "fixture refusal"}}).encode()
                self.send_response(400)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(error)))
                self.end_headers()
                self.wfile.write(error)
                return
            if stall is not None and body.get("tools") and stall(body):
                # Stream until the engine closes the connection.
                self.send_response(200)
                self.send_header("Content-Type", "text/event-stream")
                self.end_headers()
                value = {
                    "id": "fixture",
                    "object": "chat.completion.chunk",
                    "model": "sdk-test",
                    "choices": [{"index": 0, "delta": {"content": "."}}],
                }
                data = ("data: " + json.dumps(value) + "\n\n").encode()
                try:
                    for _ in range(600):
                        self.wfile.write(data)
                        self.wfile.flush()
                        time.sleep(0.1)
                except OSError:
                    pass
                return
            if not body.get("tools"):
                delta, finish = {"content": "SDK fixture"}, "stop"
            else:
                body["_test_headers"] = dict(self.headers)
                body["_test_path"] = self.path
                requests.append(body)
                position = next(positions)
                # The default flow completes, cancels without a final model reply,
                # then completes again in the same session.
                tool_reply = (
                    position in (1, 3, 4)
                    if tool_code is None
                    else body["messages"][-1]["role"] != "tool"
                )
                if tool_reply:
                    mode = "cancel" if position == 3 else "complete"
                    if before_reply is not None:
                        before_reply(position)
                    code = (
                        tool_code(position)
                        if callable(tool_code)
                        else tool_code
                        if tool_code is not None
                        else f"print(await sdk_flow({mode!r}))"
                    )
                    delta = {
                        "tool_calls": [
                            {
                                "index": 0,
                                "id": f"call_{position}",
                                "type": "function",
                                "function": {
                                    "name": "py3",
                                    "arguments": json.dumps({"code": code}),
                                },
                            }
                        ]
                    }
                    finish = "tool_calls"
                else:
                    delta, finish = {"content": "SDK flow completed"}, "stop"
            value = {
                "id": "fixture",
                "object": "chat.completion.chunk",
                "model": "sdk-test",
                "choices": [{"index": 0, "delta": delta, "finish_reason": finish}],
            }
            data = ("data: " + json.dumps(value) + "\n\ndata: [DONE]\n\n").encode()
            self.send_response(200)
            self.send_header("Content-Type", "text/event-stream")
            self.send_header("Content-Length", str(len(data)))
            self.end_headers()
            self.wfile.write(data)

    server = LocalHTTPServer(("127.0.0.1", 0), Model)
    thread = threading.Thread(target=server.serve_forever, args=(0.01,), daemon=True)
    thread.start()
    try:
        yield f"http://127.0.0.1:{server.server_port}/v1", requests
    finally:
        server.shutdown()
        server.server_close()
        thread.join(2)


@contextmanager
def real_client(transport, command, work, *, on_process=None):
    if transport == "stdio":
        engine = _local.StdioEngineClient(
            executable=command, root=work, timeout=60, startup_timeout=180
        )
        try:
            with engine:
                if on_process is not None:
                    on_process(engine._process)
                yield engine
        finally:
            engine.close()
            if engine._process is not None:
                assert engine._process.poll() is not None
            if engine._home is not None:
                assert not Path(engine._home.name).exists()
        return
    with socket.socket() as reservation:
        reservation.bind(("127.0.0.1", 0))
        port = reservation.getsockname()[1]
    token = work / "gateway-token"
    token.write_text("sdk-fixture-token")
    token.chmod(0o600)
    with tempfile.TemporaryFile() as output:
        process = subprocess.Popen(
            [
                *command,
                "gateway",
                "start",
                "--host",
                "127.0.0.1",
                "--port",
                str(port),
                "--db",
                str(work / "http.sqlite"),
                "--require-token",
                "--token-file",
                str(token),
            ],
            cwd=work,
            stdout=output,
            stderr=output,
            start_new_session=True,
        )
        try:
            deadline = time.monotonic() + 180
            while True:
                assert process.poll() is None, "fixture gateway exited before binding"
                try:
                    with socket.create_connection(("127.0.0.1", port), timeout=0.1):
                        break
                except OSError:
                    assert time.monotonic() < deadline, (
                        "fixture gateway startup timed out"
                    )
                    time.sleep(0.1)
            url = f"http://127.0.0.1:{port}"
            with pytest.raises(GatewayError) as unauthorized:
                GatewayClient(url, token="not-the-fixture-token").connect()
            assert unauthorized.value.status == 401
            with GatewayClient(url, token="sdk-fixture-token", timeout=60) as client:
                if on_process is not None:
                    on_process(process)
                yield client
            # SDK close releases its lease, not somebody else's server.
            assert process.poll() is None
        finally:
            try:
                os.killpg(process.pid, signal.SIGTERM)
            except ProcessLookupError:
                pass
            try:
                process.wait(10)
            except subprocess.TimeoutExpired:
                os.killpg(process.pid, signal.SIGKILL)
                process.wait(5)
        assert process.poll() is not None


def engine_command(patch, home):
    """Point this process and the engines that it starts at `home`. Return the argv."""
    raw = os.environ.get("VIS_TEST_LOCAL_COMMAND")
    if not raw:
        pytest.skip("set VIS_TEST_LOCAL_COMMAND to the actual engine argv")
    patch.setenv("HOME", str(home))
    patch.setenv("JAVA_TOOL_OPTIONS", f"-Duser.home={home}")
    patch.delenv("VIS_GATEWAY_URL", raising=False)
    command = shlex.split(raw)
    if len(command) == 1:
        command.append(f"-Duser.home={home}")
    return command


def write_config(home, transport, *, council=False, subagents=False):
    """Write the global configuration of an engine that is not started yet."""
    config = home / ".vis"
    config.mkdir(parents=True)
    (config / "config.yml").write_text(
        json.dumps(
            {
                "providers": [] if transport == "http" else [{"id": "sdk-fixture"}],
                "toggles": {"council": council, "subagents": subagents},
                "default_provider": "sdk-fixture",
                "default_model": "sdk-test",
            }
        )
    )


# An idle engine keeps its memory, and a test with its own engine adds to that.
# The snapshot test uses two shared engines at the same time.
SHARED_ENGINES = 2


@pytest.fixture(scope="module")
def engines(tmp_path_factory):
    """Engines that the tests of this module share.

    An engine start is most of the time of a test. Each pair of transport and Council
    toggle has one engine with its own home, started at its first use. A test still
    has its own project, model endpoint and sessions. At most `SHARED_ENGINES` run:
    a new one stops the engine that was idle for the longest time. The tests of one
    toggle stand together, so a run in file order starts each engine one time.
    """
    started = {}
    with ExitStack() as stack:

        def engine(transport, council):
            key = transport, council
            if key in started:
                home, client, process, stop = started.pop(key)
                if process.poll() is None and not client._closed:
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
                write_config(home, transport, council=council)
                client = stop.enter_context(
                    real_client(
                        transport,
                        command,
                        tmp_path_factory.mktemp("engine"),
                        on_process=processes.append,
                    )
                )
            started[key] = home, client, processes[0], stop
            return home, client

        yield engine


@contextmanager
def sdk_fixture(
    tmp_path,
    monkeypatch,
    transport,
    *,
    council=False,
    subagents=False,
    tool_code=None,
    before_reply=None,
    refuse=None,
    project_extensions=None,
    on_process=None,
    stall=None,
    engines=None,
):
    """Yield a client, a project and the model requests of one test.

    With `engines`, the client is the shared engine of this transport and Council
    toggle. Without it, the test starts and stops its own engine.
    """
    if engines is None:
        home = tmp_path / "home"
        command = engine_command(monkeypatch, home)
        write_config(home, transport, council=council, subagents=subagents)
    else:
        assert not subagents and on_process is None, (
            "a shared engine has no such option"
        )
        home, client = engines(transport, council)
        engine_command(monkeypatch, home)
    work = tmp_path / "project"
    extensions = work / ".vis" / "extensions"
    extensions.mkdir(parents=True)
    (extensions / "fixture.py").write_text(EXTENSION)
    for name, source in (project_extensions or {}).items():
        (extensions / name).write_text(source)
    with model_endpoint(
        tool_code=tool_code, before_reply=before_reply, refuse=refuse, stall=stall
    ) as (
        model_url,
        requests,
    ):
        managed = transport == "http"
        (extensions / "provider.py").write_text(
            PROVIDER_EXTENSION.replace("__MODEL_URL__", repr(model_url))
            .replace("__MANAGED__", repr(managed))
            .replace(
                "__CREDENTIAL_HEADERS__",
                repr(None if managed else {"X-SDK-Credential": "kept"}),
            )
        )
        if engines is not None:
            yield client, work, requests
            return
        with real_client(transport, command, work, on_process=on_process) as client:
            yield client, work, requests


@pytest.mark.parametrize("transport", ["stdio", "http"])
def test_real_agent_tool_view_activity_and_cancellation(
    tmp_path, monkeypatch, transport, engines
):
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
        except ProtocolError:
            pytest.fail(f"invalid fixture event: {value!r}")

    monkeypatch.setattr(Event, "from_wire", checked_event)
    managed = transport == "http"
    with sdk_fixture(tmp_path, monkeypatch, transport, engines=engines) as (
        client,
        work,
        requests,
    ):
        session = client.sessions.create(
            title="SDK fixture", root=str(work), channel="app"
        )
        for mode in ("complete", "cancel", "complete"):
            turn = session.send(mode)
            seen = []
            pending_input = None
            progress_seen = False
            with session.events(cursor=turn.cursor, reconnects=0) as events:
                for event in events:
                    seen.append(event)
                    progress_seen |= any(
                        row.presentation
                        and row.presentation["summary"] == "Awaiting answer"
                        for row in activity_rows(event.activity)
                    )
                    if event.type == "iteration.error":
                        pytest.fail(f"fixture engine error: {str(event.data)[:1200]}")
                    if event.type == "view.open":
                        if event.view.kind == "live":
                            assert any(
                                v.id == event.view.view_id for v in session.views.list()
                            )
                        else:
                            assert any(
                                v.id == event.view.view_id
                                for v in session.views.list_inputs()
                            )
                            pending_input = event.view.view_id
                    # Activity frames coalesce. Keep the form pending until the
                    # intermediate presentation has crossed the transport.
                    if pending_input is not None and progress_seen:
                        if mode == "complete":
                            assert session.views.reply(pending_input, {"name": "Ada"})[
                                "is_accepted"
                            ]
                        else:
                            turn.cancel()
                        pending_input = None
                    if event.type in {
                        "turn.completed",
                        "turn.failed",
                        "turn.cancelled",
                    }:
                        break
                    assert len(seen) < 200, [e.type for e in seen]
            if not any(e.type == "view.open" and e.view.kind == "input" for e in seen):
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
            # Public close receipts must not disclose the form answer. HTTP
            # omits the live picture already delivered by open/patch; stdio
            # polling reads the durable receipt, which retains that picture.
            assert set(closed_views["input"].to_wire()) == {"reason"}
            assert (closed_views["live"].view is None) == (transport == "http")
            rows = [row for event in seen for row in activity_rows(event.activity)]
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
            assert session.views.list_inputs() == []
            assert session.views.list() == []
            if mode == "complete":
                assert any(e.type == "view.patch" for e in seen)
                assert any(e.activity and e.activity.counts.succeeded for e in seen)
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
            header = "x-sdk-preset" if managed else "x-sdk-credential"
            assert headers[header] == "kept"
            assert request["sdk_marker"] == {"keep_this_key": "preserved"}
        assert session.transcript().content
        assert len(session.turns()) == 3
        session.delete()


@pytest.mark.parametrize("transport", ["stdio", "http"])
def test_real_agent_cancellation_reclaims_native_extension_wait(
    tmp_path, monkeypatch, transport, engines
):
    marker = tmp_path / "extension-worker.pid"
    code = f"print(await sdk_native_wait({str(marker)!r}))"
    with sdk_fixture(
        tmp_path, monkeypatch, transport, tool_code=code, engines=engines
    ) as (
        client,
        work,
        _,
    ):
        session = client.sessions.create(root=str(work), channel="app")
        turn = session.send("Cancel a trusted extension blocked in C")
        deadline = time.monotonic() + 60
        while True:
            pid_text = marker.read_text() if marker.exists() else ""
            if pid_text.isdigit():
                pid = int(pid_text)
                break
            assert time.monotonic() < deadline, (
                "extension did not enter its native wait"
            )
            time.sleep(0.05)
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
    """An extension with a context hook and a prompt hook; the first adds a symbol."""
    symbol = "symbols=[vis.Symbol(hook_probe)], " if index == 0 else ""
    return f"""import blockether.vis.extension as vis
def hook_ctx(env):
    return {{"hook_{index}": {{"ok": True}}}}
def hook_prompt(env):
    return "Hook prompt {index}."
def hook_probe():
    "Return a marker from the trusted extension worker."
    return "EXT-ALIVE"
vis.extension.register(vis.Extension(name="hook-{index}", description="Hook fixture",
    alias="hook_{index}", {symbol}ctx=hook_ctx, prompt=hook_prompt))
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
        "http",
        tool_code=code,
        stall=stall,
        project_extensions={f"hooks_{i}.py": hook_extension(i) for i in range(7)},
    ) as (client, work, requests):
        session = client.sessions.create(root=str(work), channel="app")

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


@pytest.mark.parametrize("transport", ["stdio", "http"])
def test_real_council_disabled(tmp_path, monkeypatch, transport, engines):
    with sdk_fixture(
        tmp_path,
        monkeypatch,
        transport,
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
        session = client.sessions.create(
            title="Council disabled", root=str(work), channel="app"
        )
        assert (
            session.send("Verify the default").wait(timeout=30)["status"] == "completed"
        )
        team = session.council()
        with pytest.raises(GatewayError) as refused:
            team.run(["Work"])
        assert refused.value.status == 409
        with pytest.raises(GatewayError) as disabled:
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
        forms = [form for row in turn["iterations"] for form in row.get("forms", ())]
        assert [(form.get("error"), form.get("stdout")) for form in forms] == [
            (None, "Council tools are unavailable\n")
        ]
        session.delete()


@pytest.mark.parametrize("transport", ["stdio", "http"])
@pytest.mark.parametrize("respond", [True, False], ids=["handshake", "timeout"])
def test_real_mcp_stdio_probe_reclaims_process(
    tmp_path, monkeypatch, transport, respond, engines
):
    python = shutil.which("python3")
    if not python:
        pytest.skip("python3 is required for the stdio MCP fixture")
    server = (
        Path(__file__).resolve().parents[3] / "test/resources/mcp/fake_mcp_server.py"
    )
    with sdk_fixture(tmp_path, monkeypatch, transport, engines=engines) as (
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
            # This isolated fixture has no user data. Keep response diagnostics
            # here without weakening GatewayError's production redaction.
            errors = []
            gateway_error = _client._gateway_error

            def capture_error(status, content, token=None):
                detail = content.decode("utf-8", errors="replace")
                errors.append(detail.replace(token, "[redacted]") if token else detail)
                return gateway_error(status, content, token)

            monkeypatch.setattr(_client, "_gateway_error", capture_error)
            monkeypatch.setattr(_local, "_gateway_error", capture_error)
            if respond:
                try:
                    result = client.routes.post_mcp_servers_test(body=candidate)
                except GatewayError:
                    pytest.fail(f"MCP handshake failed: {errors}")
                assert result["is_connected"] is True
                assert [tool["name"] for tool in result["tools"]] == ["echo"]
            else:
                with pytest.raises(GatewayError) as failure:
                    client.routes.post_mcp_servers_test(body=candidate)
                assert failure.value.code == "timeout", errors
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
        "http",
        tool_code="print(sum(range(1000)))",
        engines=engines,
    ) as (client, work, requests):
        # SDK clients belong to one calling thread. Share only the fixture origin.
        url = client._url
        markers = [f"isolated-sdk-project-{index}" for index in range(4)]
        ready = threading.Barrier(len(markers), timeout=30)

        def exercise(index):
            with GatewayClient(url, token="sdk-fixture-token", timeout=60) as peer:
                session = peer.sessions.create(root=str(work), channel="app")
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
                                    assert event.type != "iteration.error", event.data
                                    if event.type in {
                                        "turn.completed",
                                        "turn.failed",
                                        "turn.cancelled",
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
    # computers (#405). A runs over HTTP, B over stdio.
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
            "http",
            tool_code=code,
            refuse=refuse,
            engines=engines,
        ) as (a, a_work, a_requests),
        sdk_fixture(
            tmp_path / "b",
            monkeypatch,
            "stdio",
            tool_code="print('noted')",
            engines=engines,
        ) as (b, b_work, b_requests),
    ):
        seen["now"] = a_requests
        original = a.sessions.create(title="Durable talk", root=str(a_work))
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
        assert Sessions.snapshot_manifest(data)["counts"]["turns"] == 3

        restored = b.sessions.restore(data, root=str(b_work))
        listed = [row["id"] for row in b.sessions.list(limit=20)["sessions"]]
        assert restored.id in listed
        assert restored.id != original.id
        assert [t["status"] for t in restored.turns()] == [
            "completed",
            "cancelled",
            "failed",
        ]
        assert restored.model.set("sdk-fixture", "sdk-test").model == "sdk-test"
        assert _finish(restored, "follow-up-on-b: which word?") == "completed"
        assert _asked_with(b_requests, "follow-up-on-b", "ORCA-4127")

        # A snapshot taken while a turn ran restores that turn as stopped and continues.
        paused = b.sessions.restore(running[0], root=str(b_work))
        assert [t["status"] for t in paused.turns()] == ["completed", "cancelled"]
        assert _finish(paused, "follow-up-on-paused: which word?") == "completed"
        assert _asked_with(b_requests, "follow-up-on-paused", "ORCA-4127")

        # The same file restores again as a second session; a key restores it once.
        again = b.sessions.restore(data, root=str(b_work))
        assert again.id != restored.id
        keyed = b.sessions.restore(data, root=str(b_work), key="talk-1")
        assert b.sessions.restore(data, root=str(b_work), key="talk-1").id == keyed.id

        # Reimport: the session that B continued goes back to A and continues there.
        back = a.sessions.restore(restored.export(), root=str(a_work))
        seen["now"] = a_requests
        assert len(back.turns()) == 4
        assert _finish(back, "follow-up-on-a: which word?") == "completed"
        assert _asked_with(a_requests, "follow-up-on-a", "ORCA-4127")
        assert _asked_with(a_requests, "follow-up-on-a", "follow-up-on-b")
        for session in (original, restored, paused, again, keyed, back):
            session.delete()


@pytest.mark.parametrize("transport", ["stdio", "http"])
def test_real_council_roundtrip(tmp_path, monkeypatch, transport, engines):
    # Real engine, SQLite and transports; the model barrier is the only scheduling double.
    ready, release = threading.Event(), threading.Event()

    def before_reply(_position):
        ready.set()
        assert release.wait(30), "SDK did not release the model fixture"

    with sdk_fixture(
        tmp_path,
        monkeypatch,
        transport,
        council=True,
        tool_code=(
            "threads = await council.threads()\n"
            "entry = await council.publish('Host continuation', thread_id=threads['entries'][0]['thread_id'])\n"
            "assert (await council.get(entry['entry_id']))['source'] == 'host'\n"
            "print(session['council'])"
        ),
        before_reply=before_reply,
        engines=engines,
    ) as (client, work, requests):
        session = client.sessions.create(
            title="Council SDK", root=str(work), channel="app"
        )
        project = client.routes.post_projects(body={"name": "Council SDK"})
        session.update(project_id=project["id"])
        readonly = session.council()
        assert readonly.members() == ()
        assert readonly.threads().entries == ()
        bound, entry = None, None
        for generation in range(2):
            ready.clear()
            release.clear()
            turn = session.send("Continue the fixture")
            try:
                assert ready.wait(30), "model request was not observed"
                active = session.council()
                assert [member.session_id for member in active.members()] == [
                    session.id
                ]
                with pytest.raises(GatewayError) as inactive:
                    readonly.publish("Must not bind an idle handle")
                assert inactive.value.status == 409
                for invalid in (
                    {"content": " "},
                    {"content": "é" * 32769},
                    {"content": "Valid", "title": "two\nlines"},
                ):
                    with pytest.raises(GatewayError) as invalid_request:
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
                    with pytest.raises(GatewayError) as stale:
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
            with session.events(cursor=turn.cursor, reconnects=0) as events:
                for event in events:
                    for row in activity_rows(event.activity):
                        if row.operation.startswith("council."):
                            operations[row.id] = row.operation
                    if event.type in {
                        "turn.completed",
                        "turn.failed",
                        "turn.cancelled",
                    }:
                        break
            # User request: the team notes show each message, so a publication has no row.
            assert sorted(operations.values()) == [
                "council.get",
                "council.threads",
            ]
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
            assert bound.members() == ()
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
        assert "default_group_id" in str(transcript)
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


@pytest.mark.parametrize("transport", ["stdio", "http"])
def test_real_council_explicit_ping_wakes_an_idle_peer(
    tmp_path, monkeypatch, transport, engines
):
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
        transport,
        council=True,
        tool_code="print('Council fixture')",
        before_reply=before_reply,
        engines=engines,
    ) as (client, work, requests):
        author = client.sessions.create(
            title="Council author", root=str(work), channel="app"
        )
        peer = client.sessions.create(
            title="Past parser research", root=str(work), channel="app"
        )
        turn = author.send("Ask the peer about its research")
        try:
            assert ready.wait(30), "author model request was not observed"
            conversation = author.council()
            # "all" snapshots the ACTIVE peers, and an idle one is not among them.
            assert conversation.publish("Active peers only", ping="all").ping == ()
            assert peer.turns() == []
            entry = conversation.publish(
                "What did you learn about the parser?",
                ping=[peer.id, f"vis_session_id#{peer.id}"],
                idempotency_key="wake-once",
            )
            assert entry.ping == (peer.id,)
            assert peer.council().get(entry.entry_id) == entry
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


@pytest.mark.parametrize("transport", ["stdio", "http"])
def test_real_council_reply_after_author_finishes_wakes_it(
    tmp_path, monkeypatch, transport, engines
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
        transport,
        council=True,
        tool_code="print('Council fixture')",
        before_reply=before_reply,
        engines=engines,
    ) as (client, work, requests):
        author = client.sessions.create(
            title="Council author", root=str(work), channel="app"
        )
        peer = client.sessions.create(
            title="Council researcher", root=str(work), channel="app"
        )
        try:
            turn = author.send("Finish the initial research task")
            assert author_ready.wait(30), "author did not start"
            conversation = author.council()
            entry = conversation.publish("Research question", ping=[peer.id])
            # The ping resumes the idle peer, which answers from inside its own turn.
            assert peer_ready.wait(30), "pinged peer did not start"
            release_author.set()
            assert turn.wait(timeout=30)["status"] == "completed"
            reply = peer.council().publish(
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


@pytest.mark.parametrize("transport", ["stdio", "http"])
def test_real_council_managed_child_wakes_once(tmp_path, monkeypatch, transport):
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
        transport,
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
        parent = client.sessions.create(
            title="Managed parent", root=str(work), channel="app"
        )
        turn = parent.send("Delegate a bounded task")
        assert turn.wait(timeout=30)["status"] == "completed"
        trace = client.routes.get_session_turn_trace(parent.id, turn.id)
        children = [
            line.removeprefix("Fixture child: ")
            for row in trace["iterations"]
            for form in row.get("forms", ())
            for line in form.get("stdout", "").splitlines()
            if line.startswith("Fixture child: ")
        ]
        assert len(children) == 1
        child = client.sessions.handle(children[0])
        settled_turns(child, 1)
        hold.set()
        active = parent.send("Collect another child report")
        try:
            assert ready.wait(30), "parent model request was not observed"
            team = parent.council()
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
