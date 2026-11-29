"""Owned local-engine process lifecycle; real-engine coverage is explicitly selected."""

import os
import shlex

import pytest
from blockether.vis._contracts import definition
from blockether.vis.engine import TransportError
from blockether.vis.engine._local import StdioEngineClient

_PROTOCOL = definition("gateway", "handshake")["properties"]["protocol"]["const"]


def test_missing_executable_is_reported_without_a_live_process(tmp_path):
    engine = StdioEngineClient(executable=str(tmp_path / "missing"), root=tmp_path)
    with pytest.raises(
        TransportError, match="could not start local engine: .*No such file"
    ):
        engine.connect()
    engine.close()


def test_local_engine_starts_stdio_command(tmp_path):
    import json
    import sys

    hello = json.dumps({"protocol": _PROTOCOL})
    code = (
        "import sys; assert sys.argv[1:] == ['stdio']; "
        f"print({hello!r}, flush=True); sys.stdin.read()"
    )
    with StdioEngineClient(
        executable=[sys.executable, "-c", code], root=tmp_path
    ) as engine:
        assert engine._process.poll() is None


def test_real_local_engine(tmp_path, monkeypatch):
    command = os.environ.get("VIS_TEST_LOCAL_COMMAND")
    if not command:
        pytest.skip("set VIS_TEST_LOCAL_COMMAND to exercise the real Vis engine")
    home = tmp_path / "home"
    home.mkdir()
    monkeypatch.setenv("HOME", str(home))
    monkeypatch.setenv("JAVA_TOOL_OPTIONS", f"-Duser.home={home}")
    monkeypatch.delenv("VIS_GATEWAY_URL", raising=False)
    # A lifecycle test must not depend on the developer's login or provider config.
    import json

    from blockether.vis.engine import GatewayError

    config = tmp_path / ".vis"
    config.mkdir()
    (config / "config.yml").write_text(
        json.dumps(
            {
                "default_provider": "sdk-lifecycle",
                "default_model": "lifecycle-model",
                "providers": [
                    {
                        "id": "sdk-lifecycle",
                        "base_url": "http://127.0.0.1:1/v1",
                        "compatibility": "openai",
                        "models": [
                            {
                                "name": "lifecycle-model",
                                "context": 32000,
                                "output_limit": 4096,
                                "is_tool_calls_supported": True,
                            }
                        ],
                    }
                ],
            }
        )
    )
    with StdioEngineClient(
        executable=shlex.split(command), root=tmp_path, startup_timeout=180
    ) as engine:
        assert engine.routes.get_capabilities()["protocol"]["protocol"] > 0
        session = engine.sessions.create(title="SDK local test", root=str(tmp_path))
        assert session.read()["id"] == session.id
        assert session.turns() == []
        session.update(title="SDK updated")
        assert session.read()["title"] == "SDK updated"
        session.delete()
        with session.events() as events, pytest.raises(GatewayError) as failure:
            next(events)
        assert (failure.value.status, failure.value.code) == (404, "session-not-found")
        process = engine._process
    assert process.poll() is not None


@pytest.mark.parametrize(
    "code, error",
    [
        ("import time; time.sleep(30)", "timeout"),
        ("print('{\"protocol\": -1}', flush=True)", "protocol"),
        ('print("not json", flush=True)', "protocol"),
        ("pass", "transport"),
    ],
)
def test_startup_failure_closes_owned_process(tmp_path, code, error):
    import sys

    from blockether.vis.engine import ProtocolError, VisTimeout

    expected = {
        "timeout": VisTimeout,
        "protocol": ProtocolError,
        "transport": TransportError,
    }[error]
    engine = StdioEngineClient(
        executable=[sys.executable, "-c", code], root=tmp_path, startup_timeout=0.2
    )
    with pytest.raises(expected):
        engine.connect()
    assert engine._process.poll() is not None
    assert not os.path.exists(engine._home.name)


def test_startup_failure_reports_the_engine_exit_and_stderr(tmp_path):
    import sys

    # A launcher that cannot boot explains why only on stderr.
    code = (
        "import sys; sys.stderr.write('Execution error: stdio (No such file)\\n'); "
        "sys.exit(3)"
    )
    engine = StdioEngineClient(executable=[sys.executable, "-c", code], root=tmp_path)
    with pytest.raises(TransportError) as failure:
        engine.connect()
    message = str(failure.value)
    assert type(failure.value) is TransportError
    assert "local engine closed its output" in message
    assert "the engine exited with status 3" in message
    assert message.endswith("Execution error: stdio (No such file)")
    assert not os.path.exists(engine._home.name)


def test_engine_crash_reports_its_stderr(tmp_path):
    import json
    import sys

    hello = json.dumps({"protocol": _PROTOCOL})
    code = (
        f"import sys; print({hello!r}, flush=True); sys.stdin.readline(); "
        "sys.stderr.write('fatal: worker pool exhausted\\n'); sys.exit(5)"
    )
    with StdioEngineClient(
        executable=[sys.executable, "-c", code], root=tmp_path
    ) as engine:
        with pytest.raises(TransportError) as failure:
            engine.routes.get_capabilities()
        message = str(failure.value)
        assert "the engine exited with status 5" in message
        assert message.endswith("fatal: worker pool exhausted")


def test_engine_that_died_while_idle_reports_why(tmp_path):
    import json
    import sys

    from blockether.vis.engine import ProtocolError

    hello = json.dumps({"protocol": _PROTOCOL})
    code = (
        f"import sys; print({hello!r}, flush=True); "
        "sys.stderr.write('fatal: idle crash\\n'); sys.exit(9)"
    )
    with StdioEngineClient(
        executable=[sys.executable, "-c", code], root=tmp_path
    ) as engine:
        engine._process.wait(timeout=5)
        # The next request writes into a closed pipe before any reply is read.
        with pytest.raises(ProtocolError) as failure:
            engine.routes.get_capabilities()
        message = str(failure.value)
        assert "the engine exited with status 9" in message
        assert message.endswith("fatal: idle crash")


def test_engine_stderr_never_blocks_and_errors_quote_only_its_end(tmp_path):
    import json
    import sys

    hello = json.dumps({"protocol": _PROTOCOL})
    # More than a pipe buffer before the handshake: an undrained pipe would hang boot.
    code = (
        "import sys; sys.stderr.write('x' * 1048576 + '\\nlast words\\n'); "
        f"sys.stderr.flush(); print({hello!r}, flush=True); "
        "sys.stdin.readline(); sys.exit(7)"
    )
    with StdioEngineClient(
        executable=[sys.executable, "-c", code], root=tmp_path, startup_timeout=10
    ) as engine:
        with pytest.raises(TransportError) as failure:
            engine.routes.get_capabilities()
    message = str(failure.value)
    assert message.endswith(
        "the engine exited with status 7\nEngine stderr:\nlast words"
    )
    assert len(message) < 4500


@pytest.mark.parametrize("ignore_term", [False, True], ids=["term", "kill"])
def test_close_falls_back_to_owned_process_when_group_signal_is_denied(
    tmp_path, monkeypatch, ignore_term
):
    import json
    import signal
    import sys

    hello = json.dumps({"protocol": _PROTOCOL})
    code = f"""import signal, time
signal.signal(signal.SIGTERM, signal.SIG_IGN if {ignore_term!r} else signal.SIG_DFL)
print({hello!r}, flush=True)
time.sleep(60)
"""
    engine = StdioEngineClient(executable=[sys.executable, "-c", code], root=tmp_path)
    engine.connect()
    process = engine._process
    group_signals = []
    direct_signals = []
    send_signal = process.send_signal

    def denied(pgid, sig):
        assert pgid == process.pid
        assert os.getpgid(process.pid) == process.pid != os.getpgrp()
        group_signals.append(sig)
        raise PermissionError("group signal denied")

    def owned_signal(sig):
        direct_signals.append(sig)
        send_signal(sig)

    monkeypatch.setattr(os, "killpg", denied)
    monkeypatch.setattr(process, "send_signal", owned_signal)
    try:
        engine.close()
        expected = [signal.SIGTERM, signal.SIGKILL] if ignore_term else [signal.SIGTERM]
        assert group_signals == direct_signals == expected
        assert process.poll() is not None
        assert process.stdin.closed and process.stdout.closed
        assert not os.path.exists(engine._home.name)
        engine.close()
        assert group_signals == direct_signals == expected
    finally:
        if process.poll() is None:
            send_signal(signal.SIGKILL)
        process.wait(timeout=5)
        process.stdin.close()
        process.stdout.close()
        engine._home.cleanup()


def test_failed_close_is_terminal_but_cleanup_can_be_retried(tmp_path, monkeypatch):
    import json
    import signal
    import sys

    hello = json.dumps({"protocol": _PROTOCOL})
    code = f"import time; print({hello!r}, flush=True); time.sleep(60)"
    engine = StdioEngineClient(executable=[sys.executable, "-c", code], root=tmp_path)
    engine.connect()
    process = engine._process
    send_signal = process.send_signal

    def denied(*args):
        raise PermissionError("signal denied")

    try:
        with monkeypatch.context() as denied_signals:
            denied_signals.setattr(os, "killpg", denied)
            denied_signals.setattr(process, "send_signal", denied)
            with pytest.raises(PermissionError, match="signal denied"):
                engine.close()
        assert process.poll() is None
        assert os.path.exists(engine._home.name)
        with pytest.raises(TransportError, match="closed"):
            engine.connect()
        engine.close()
        assert process.poll() is not None
        assert process.stdin.closed and process.stdout.closed
        assert not os.path.exists(engine._home.name)
        engine.close()
    finally:
        if process.poll() is None:
            send_signal(signal.SIGKILL)
        process.wait(timeout=5)
        process.stdin.close()
        process.stdout.close()
        engine._home.cleanup()


def test_close_signals_owned_group_and_reaps_its_child(tmp_path):
    import json
    import signal
    import sys

    hello = json.dumps({"protocol": _PROTOCOL})
    stopped = tmp_path / "child-stopped"
    child_code = f"""import signal, sys, time
from pathlib import Path
def stop(sig, frame):
    Path({str(stopped)!r}).write_text("stopped")
    sys.exit(0)
signal.signal(signal.SIGTERM, stop)
print("ready", flush=True)
time.sleep(60)
"""
    code = f"""import signal, subprocess, sys, time
child = subprocess.Popen([sys.executable, "-c", {child_code!r}], stdout=subprocess.PIPE)
assert child.stdout.readline().strip() == b"ready"
def stop(sig, frame):
    child.wait(timeout=5)
    sys.exit(0)
signal.signal(signal.SIGTERM, stop)
print({hello!r}, flush=True)
time.sleep(60)
"""
    engine = StdioEngineClient(executable=[sys.executable, "-c", code], root=tmp_path)
    engine.connect()
    process = engine._process
    try:
        engine.close()
        assert process.returncode == 0
        assert stopped.read_text() == "stopped"
        assert process.stdin.closed and process.stdout.closed
        assert not os.path.exists(engine._home.name)
    finally:
        if process.poll() is None:
            os.killpg(process.pid, signal.SIGKILL)
        process.wait(timeout=5)
        process.stdin.close()
        process.stdout.close()
        engine._home.cleanup()


def test_request_timeout_preserves_error_and_closes_process(tmp_path):
    import json
    import sys

    from blockether.vis.engine import VisTimeout

    hello = json.dumps({"protocol": _PROTOCOL})
    code = f"import time; print({hello!r}, flush=True); time.sleep(30)"
    with StdioEngineClient(
        executable=[sys.executable, "-c", code], root=tmp_path, timeout=0.1
    ) as engine:
        with pytest.raises(VisTimeout):
            engine.routes.get_capabilities()
        assert engine._process.poll() is not None


def test_local_event_polling_uses_the_canonical_cursor_key(monkeypatch, tmp_path):
    engine = StdioEngineClient(executable="unused", root=tmp_path)
    calls = []

    def page(sid, *, query):
        calls.append(query)
        return {"events": [{"type": "turn.completed", "session_id": sid, "seq": 8}]}

    monkeypatch.setattr(engine.routes, "get_session_events_since", page)
    with engine.sessions.handle("s").events(cursor=7) as events:
        assert next(events).seq == 8
    # The SDK follows every frame, including a turn that settled between polls.
    assert calls == [{"cursor": 7, "replay": "full"}]
    engine.close()


@pytest.mark.parametrize("kind", ["session", "job"])
def test_local_event_polling_has_a_bounded_idle_timeout(monkeypatch, tmp_path, kind):
    from blockether.vis.engine import VisTimeout

    engine = StdioEngineClient(executable="unused", root=tmp_path, timeout=0.01)
    polls = []

    def page(*args, **kwargs):
        polls.append(1)
        if len(polls) > 1:
            raise AssertionError("polled after the idle deadline")
        return (
            {"events": []}
            if kind == "session"
            else {"id": "j", "phase": "running", "is_done": False}
        )

    monkeypatch.setattr(engine.routes, "get_session_events_since", page)
    monkeypatch.setattr(engine.routes, "get_speech_job", page)
    with (
        engine.sessions.handle("s").events()
        if kind == "session"
        else engine.speech.events("j") as events
    ):
        if kind == "job":
            assert next(events).phase == "running"
        with pytest.raises(VisTimeout):
            next(events)
    engine.close()


def test_quiet_local_event_polling_backs_off(monkeypatch, tmp_path):
    # Audit row 3: a quiet stream read a page 10 times a second.
    from blockether.vis.engine import VisTimeout

    engine = StdioEngineClient(executable="unused", root=tmp_path, timeout=1.6)
    polls = []

    def page(*args, **kwargs):
        polls.append(1)
        return {"events": []}

    monkeypatch.setattr(engine.routes, "get_session_events_since", page)
    with engine.sessions.handle("s").events() as events:
        with pytest.raises(VisTimeout):
            next(events)
    # Waits of 0.1, 0.2, 0.4, 0.8 and then 1 s; a fixed 0.1 s wait polls 16 times.
    assert len(polls) <= 6
    engine.close()


def test_invalid_local_event_does_not_advance_the_cursor(monkeypatch, tmp_path):
    from blockether.vis.engine import ProtocolError

    engine = StdioEngineClient(executable="unused", root=tmp_path)
    monkeypatch.setattr(
        engine.routes,
        "get_session_events_since",
        lambda *a, **k: {
            "events": [
                {"type": "block.activity", "session_id": "s", "seq": 8, "activity": {}}
            ]
        },
    )
    with engine.sessions.handle("s").events(cursor=7) as events:
        with pytest.raises(ProtocolError):
            next(events)
        assert events.cursor == 7
    engine.close()


@pytest.mark.parametrize(
    "scope,kind",
    [(scope, kind) for scope in ("", "session_") for kind in ("speech", "voice")],
)
def test_local_job_events_poll_the_canonical_resource(
    monkeypatch, tmp_path, scope, kind
):
    engine = StdioEngineClient(executable="unused", root=tmp_path)
    calls = []
    args = ("s", "j") if scope else ("j",)
    owner = engine.sessions.handle("s") if scope else engine
    if kind == "speech":
        events_of = owner.speech.events
    else:
        events_of = owner.speech.transcription_events

    def snapshot(*received, **kwargs):
        calls.append(received)
        return {"id": "j", "phase": "completed", "is_done": True}

    monkeypatch.setattr(engine.routes, f"get_{scope}{kind}_job", snapshot)
    with events_of("j") as events:
        result = list(events)
        assert result[0].id == "j"
        assert result[0].is_done
        assert result[0].type == ("speech.job" if kind == "speech" else "voice.job")
    assert calls == [args]
    assert not engine._streams
    engine.close()


def test_stream_protocol_failure_closes_the_owned_process(tmp_path):
    import sys

    from blockether.vis.engine import ProtocolError

    code = (
        f"import sys; print('{{\"protocol\": {_PROTOCOL}}}', flush=True); "
        "sys.stdin.readline(); print('not-json', flush=True); sys.stdin.read()"
    )
    with StdioEngineClient(
        executable=[sys.executable, "-c", code], root=tmp_path
    ) as engine:
        with engine.sessions.handle("s").events() as events:
            with pytest.raises(ProtocolError):
                next(events)
        assert engine._process.poll() is not None
        assert not os.path.exists(engine._home.name)


def test_local_errors_preserve_the_canonical_gateway_code(tmp_path):
    import base64
    import json
    import sys

    from blockether.vis.engine import GatewayError

    error = base64.b64encode(
        json.dumps({"error": {"type": "not_found"}}).encode()
    ).decode()
    hello = json.dumps({"protocol": _PROTOCOL})
    reply = json.dumps({"status": 404, "headers": {}, "content": error})
    code = f"import sys; print({hello!r}, flush=True); sys.stdin.readline(); print({reply!r}, flush=True); sys.stdin.read()"
    with StdioEngineClient(
        executable=[sys.executable, "-c", code], root=tmp_path
    ) as engine:
        with pytest.raises(GatewayError) as failure:
            engine.routes.get_session("s")
        assert failure.value.status == 404
        assert failure.value.code == "not_found"


def test_clients_are_siblings_without_http_state(tmp_path):
    from blockether.vis.engine import EngineClient, GatewayClient

    assert issubclass(StdioEngineClient, EngineClient)
    assert issubclass(GatewayClient, EngineClient)
    assert not issubclass(StdioEngineClient, GatewayClient)
    engine = StdioEngineClient(root=tmp_path)
    assert engine.timeout == 30
    assert engine._command == ["vis-agent"]
    for name in ("_url", "_token", "_opener", "_heartbeat", "_heartbeat_stop"):
        assert not hasattr(engine, name)
    engine.close()


def test_local_client_lease_uses_only_the_whitelisted_frame_header(tmp_path):
    import json
    import sys

    hello = json.dumps({"protocol": _PROTOCOL})
    code = f"""import base64, json, sys
print({hello!r}, flush=True)
for count, line in enumerate(sys.stdin, 1):
    request = json.loads(line)
    if request["route"] == "/v1/clients":
        assert request["method"] == "POST"
        assert "headers" not in request
        assert request["body"] == {{"kind": "python-sdk", "pid": {os.getpid()}}}
        value = {{"client_id": "local-owner"}}
    else:
        value = {{"request": request, "count": count}}
    content = base64.b64encode(json.dumps(value).encode()).decode()
    print(json.dumps({{"status": 200, "headers": {{}}, "content": content}}), flush=True)
"""
    with StdioEngineClient(
        executable=[sys.executable, "-c", code], root=tmp_path
    ) as engine:
        assert engine._ensure_client_lease() == "local-owner"
        assert engine._ensure_client_lease() == "local-owner"
        reply = engine.routes.get_capabilities()
        assert reply["count"] == 2
        assert reply["request"]["headers"] == {"x-vis-client-id": "local-owner"}
    with pytest.raises(TransportError, match="closed"):
        engine._ensure_client_lease()


def test_threads_sharing_an_engine_each_get_their_own_reply(tmp_path):
    import json
    import sys
    import threading

    hello = json.dumps({"protocol": _PROTOCOL})
    # The engine answers each frame with its route after a short delay, like a slow job.
    code = (
        "import base64, json, sys, time\n"
        f"print({hello!r}, flush=True)\n"
        "for line in sys.stdin:\n"
        "    route = json.loads(line)['route']\n"
        "    time.sleep(0.002)\n"
        "    content = base64.b64encode(route.encode()).decode()\n"
        "    print(json.dumps({'status': 200, 'headers': {}, 'content': content}), flush=True)\n"
    )
    wrong = []
    with StdioEngineClient(
        executable=[sys.executable, "-c", code], root=tmp_path
    ) as engine:

        def ask(worker):
            for i in range(25):
                route = f"/v1/probe/{worker}/{i}"
                with engine._open("GET", route) as reply:
                    if reply.read().decode() != route:
                        wrong.append(route)

        threads = [threading.Thread(target=ask, args=(w,)) for w in range(4)]
        for t in threads:
            t.start()
        for t in threads:
            t.join()
    assert wrong == []


def test_first_session_may_take_the_startup_deadline(tmp_path):
    import json
    import sys

    # The engine prepares Python extensions on the first session (#486).
    hello = json.dumps({"protocol": _PROTOCOL})
    code = f"""import base64, json, sys, time
print({hello!r}, flush=True)
for line in sys.stdin:
    if json.loads(line)["route"] == "/v1/sessions":
        time.sleep(1)
    content = base64.b64encode(json.dumps({{"id": "first"}}).encode()).decode()
    print(json.dumps({{"status": 200, "headers": {{}}, "content": content}}), flush=True)
"""
    with StdioEngineClient(
        executable=[sys.executable, "-c", code],
        root=tmp_path,
        timeout=0.3,
        startup_timeout=10,
    ) as engine:
        assert engine.sessions.create(root=str(tmp_path)).id == "first"


def _alive(pid):
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return False
    return True


def _wait_gone(pid, seconds=10):
    import time

    deadline = time.monotonic() + seconds
    while _alive(pid) and time.monotonic() < deadline:
        time.sleep(0.05)
    return not _alive(pid)


# An engine that does not stop on stdin EOF, like one busy with a slow shutdown.
_STUBBORN = "import time; print({hello!r}, flush=True); time.sleep(60)"


def test_collected_engine_stops_its_process_and_removes_its_directory(tmp_path):
    import gc
    import json
    import signal
    import sys

    code = _STUBBORN.format(hello=json.dumps({"protocol": _PROTOCOL}))
    engine = StdioEngineClient(executable=[sys.executable, "-c", code], root=tmp_path)
    engine.connect()
    process, home = engine._process, engine._home.name
    del engine
    gc.collect()
    try:
        assert process.poll() is not None
        assert not os.path.exists(home)
    finally:
        if process.poll() is None:
            os.killpg(process.pid, signal.SIGKILL)
            process.wait(timeout=5)


def test_engine_left_open_at_exit_stops_with_the_interpreter(tmp_path):
    import json
    import signal
    import subprocess
    import sys

    code = _STUBBORN.format(hello=json.dumps({"protocol": _PROTOCOL}))
    script = f"""import json
from blockether.vis.engine._local import StdioEngineClient
engine = StdioEngineClient(executable={[sys.executable, "-c", code]!r}, root={str(tmp_path)!r})
engine.connect()
print(json.dumps([engine._process.pid, engine._home.name]), flush=True)
"""
    result = subprocess.run(
        [sys.executable, "-c", script], capture_output=True, text=True, timeout=60
    )
    assert result.returncode == 0, result.stderr
    pid, home = json.loads(result.stdout)
    try:
        assert _wait_gone(pid)
        assert not os.path.exists(home)
    finally:
        if _alive(pid):
            os.killpg(pid, signal.SIGKILL)
