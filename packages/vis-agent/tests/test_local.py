"""Owned local-engine process lifecycle; real-engine coverage is explicitly selected."""

import os
import re
import shlex
import subprocess
from contextlib import closing
from pathlib import Path

import pytest
from blockether.vis import AsyncClient, Client, Session, aio, errors, speech
from blockether.vis._contracts import definition

_PROTOCOL = definition("gateway", "handshake")["properties"]["protocol"]["const"]


@pytest.fixture(autouse=True)
def owned_workers(monkeypatch):
    """Observe the child and its temporary directory at the process boundary."""
    start = subprocess.Popen
    workers = []

    def record(*args, **options):
        child = start(*args, **options)
        if db := (options.get("env") or {}).get("VIS_DB_PATH"):
            workers.append((child, Path(db).parent))
        return child

    monkeypatch.setattr(subprocess, "Popen", record)
    return workers


def with_lease(code):
    """Send a valid lease response before running the rest of a fake worker."""
    handshake = re.search(r"print\([^\n]*?protocol[^\n]*?flush=True\)", code)
    assert handshake is not None, code
    before, after = code[: handshake.end()], code[handshake.end() :]
    return (
        before
        + """
import base64, json, sys
lease = json.loads(sys.stdin.readline())
assert (lease['method'], lease['route']) == ('POST', '/v1/clients')
body = base64.b64encode(b'{"client_id":"lease"}').decode()
print(json.dumps({'status': 200, 'content': body}), flush=True)
"""
        + after.lstrip("; \n")
    )


def test_missing_executable_is_reported_without_a_live_process(tmp_path):
    engine = Client.stdio(executable=str(tmp_path / "missing"), root=tmp_path)
    with pytest.raises(
        errors.TransportError, match="could not start local engine: .*No such file"
    ):
        engine.connect()
    engine.close()


def test_local_engine_starts_stdio_command(owned_workers, tmp_path):
    import json
    import sys

    hello = json.dumps({"protocol": _PROTOCOL})
    code = (
        "import sys; assert sys.argv[1:] == ['stdio']; "
        f"print({hello!r}, flush=True); sys.stdin.read()"
    )
    with Client.stdio(
        executable=[sys.executable, "-c", with_lease(code)], root=tmp_path
    ):
        assert owned_workers[-1][0].poll() is None


def test_real_local_engine(owned_workers, tmp_path, monkeypatch):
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
    with Client.stdio(
        executable=shlex.split(command), root=tmp_path, startup_timeout=180
    ) as engine:
        assert engine.routes.get_capabilities()["protocol"]["protocol"] > 0
        session = Session.get(
            engine.routes.post_sessions(
                body={"title": "SDK local test", "root": str(tmp_path)}
            )["id"]
        )
        assert session.read()["id"] == session.id
        assert session.turns() == []
        session.update(title="SDK updated")
        assert session.read()["title"] == "SDK updated"
        session.delete()
        with (
            closing(session.events()) as events,
            pytest.raises(errors.GatewayError) as failure,
        ):
            next(events)
        assert (failure.value.status, failure.value.code) == (404, "session-not-found")
        process = owned_workers[-1][0]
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
def test_startup_failure_closes_owned_process(owned_workers, tmp_path, code, error):
    import sys

    expected = {
        "timeout": errors.VisTimeout,
        "protocol": errors.ProtocolError,
        "transport": errors.TransportError,
    }[error]
    engine = Client.stdio(
        executable=[sys.executable, "-c", code], root=tmp_path, startup_timeout=0.2
    )
    with pytest.raises(expected):
        engine.connect()
    assert owned_workers[-1][0].poll() is not None
    assert not os.path.exists(owned_workers[-1][1])


def test_startup_failure_reports_the_engine_exit_and_stderr(owned_workers, tmp_path):
    import sys

    # A launcher that cannot boot explains why only on stderr.
    code = (
        "import sys; sys.stderr.write('Execution error: stdio (No such file)\\n'); "
        "sys.exit(3)"
    )
    engine = Client.stdio(executable=[sys.executable, "-c", code], root=tmp_path)
    with pytest.raises(errors.TransportError) as failure:
        engine.connect()
    message = str(failure.value)
    assert type(failure.value) is errors.TransportError
    assert "local engine closed its output" in message
    assert "the engine exited with status 3" in message
    assert message.endswith("Execution error: stdio (No such file)")
    assert not os.path.exists(owned_workers[-1][1])


def test_engine_crash_reports_its_stderr(tmp_path):
    import json
    import sys

    hello = json.dumps({"protocol": _PROTOCOL})
    code = (
        f"import sys; print({hello!r}, flush=True); sys.stdin.readline(); "
        "sys.stderr.write('fatal: worker pool exhausted\\n'); sys.exit(5)"
    )
    with Client.stdio(
        executable=[sys.executable, "-c", with_lease(code)], root=tmp_path
    ) as engine:
        with pytest.raises(errors.TransportError) as failure:
            engine.routes.get_capabilities()
        message = str(failure.value)
        assert "the engine exited with status 5" in message
        assert message.endswith("fatal: worker pool exhausted")


def test_engine_that_died_while_idle_reports_why(owned_workers, tmp_path):
    import json
    import sys

    hello = json.dumps({"protocol": _PROTOCOL})
    code = (
        f"import sys; print({hello!r}, flush=True); "
        "sys.stderr.write('fatal: idle crash\\n'); sys.exit(9)"
    )
    with Client.stdio(
        executable=[sys.executable, "-c", with_lease(code)], root=tmp_path
    ) as engine:
        owned_workers[-1][0].wait(timeout=5)
        # The next request writes into a closed pipe before any reply is read.
        with pytest.raises(errors.ProtocolError) as failure:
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
    with Client.stdio(
        executable=[sys.executable, "-c", with_lease(code)],
        root=tmp_path,
        startup_timeout=10,
    ) as engine:
        with pytest.raises(errors.TransportError) as failure:
            engine.routes.get_capabilities()
    message = str(failure.value)
    assert message.endswith(
        "the engine exited with status 7\nEngine stderr:\nlast words"
    )
    assert len(message) < 4500


@pytest.mark.parametrize("ignore_term", [False, True], ids=["term", "kill"])
def test_close_falls_back_to_owned_process_when_group_signal_is_denied(
    owned_workers, tmp_path, monkeypatch, ignore_term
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
    engine = Client.stdio(
        executable=[sys.executable, "-c", with_lease(code)], root=tmp_path
    )
    engine.connect()
    process = owned_workers[-1][0]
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
        assert not os.path.exists(owned_workers[-1][1])
        engine.close()
        assert group_signals == direct_signals == expected
    finally:
        if process.poll() is None:
            send_signal(signal.SIGKILL)
        process.wait(timeout=5)
        process.stdin.close()
        process.stdout.close()


def test_failed_close_is_terminal_but_cleanup_can_be_retried(
    owned_workers, tmp_path, monkeypatch
):
    import json
    import signal
    import sys

    hello = json.dumps({"protocol": _PROTOCOL})
    code = f"import time; print({hello!r}, flush=True); time.sleep(60)"
    engine = Client.stdio(
        executable=[sys.executable, "-c", with_lease(code)], root=tmp_path
    )
    engine.connect()
    process = owned_workers[-1][0]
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
        assert os.path.exists(owned_workers[-1][1])
        with pytest.raises(errors.TransportError, match="closed"):
            engine.connect()
        engine.close()
        assert process.poll() is not None
        assert process.stdin.closed and process.stdout.closed
        assert not os.path.exists(owned_workers[-1][1])
        engine.close()
    finally:
        if process.poll() is None:
            send_signal(signal.SIGKILL)
        process.wait(timeout=5)
        process.stdin.close()
        process.stdout.close()


def test_close_signals_owned_group_and_reaps_its_child(owned_workers, tmp_path):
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
    engine = Client.stdio(
        executable=[sys.executable, "-c", with_lease(code)], root=tmp_path
    )
    engine.connect()
    process = owned_workers[-1][0]
    try:
        engine.close()
        assert process.returncode == 0
        assert stopped.read_text() == "stopped"
        assert process.stdin.closed and process.stdout.closed
        assert not os.path.exists(owned_workers[-1][1])
    finally:
        if process.poll() is None:
            os.killpg(process.pid, signal.SIGKILL)
        process.wait(timeout=5)
        process.stdin.close()
        process.stdout.close()


def test_request_timeout_preserves_error_and_closes_process(owned_workers, tmp_path):
    import json
    import sys

    hello = json.dumps({"protocol": _PROTOCOL})
    code = f"import time; print({hello!r}, flush=True); time.sleep(30)"
    with Client.stdio(
        executable=[sys.executable, "-c", with_lease(code)], root=tmp_path, timeout=0.1
    ) as engine:
        with pytest.raises(errors.VisTimeout):
            engine.routes.get_capabilities()
        assert owned_workers[-1][0].poll() is not None


def framed_worker(response):
    """Answer lease creation, then use the given code to answer each frame."""
    import sys

    code = f"""import base64, json, sys, time
from urllib.parse import parse_qs
print(json.dumps({{'protocol': {_PROTOCOL}}}), flush=True)
for line in sys.stdin:
    frame = json.loads(line)
    route = frame['route']
    if route == '/v1/clients':
        answer = {{'client_id': 'lease'}}
    elif route == '/v1/sessions/s':
        answer = {{'id': 's'}}
    else:
{response}
    data = base64.b64encode(json.dumps(answer).encode()).decode()
    print(json.dumps({{'status': 200, 'content': data}}), flush=True)
"""
    return [sys.executable, "-c", code]


def test_local_event_polling_uses_the_canonical_cursor_key(tmp_path):
    command = framed_worker("""        assert route == '/v1/sessions/s/events-since', frame
        assert parse_qs(frame['query'])['cursor'] == ['7'], frame
        answer = {'events': [{'type': 'turn.completed', 'session_id': 's', 'seq': 8}]}
""")
    with Client.stdio(executable=command, root=tmp_path):
        with closing(Session.get("s").events(cursor=7)) as stream:
            assert next(stream).seq == 8


@pytest.mark.parametrize("kind", ["session", "job"])
def test_local_event_polling_has_a_bounded_idle_timeout(tmp_path, kind):
    command = framed_worker("""        answer = {'events': []} if 'sessions' in route else {'id': 'j', 'phase': 'running', 'is_done': False}
""")
    with Client.stdio(executable=command, root=tmp_path):
        stream = (
            Session.get("s").events(idle_timeout=0.05)
            if kind == "session"
            else speech.events("j", idle_timeout=0.05)
        )
        with closing(stream):
            if kind == "job":
                assert next(stream).phase == "running"
            assert next(stream, None) is None


def test_quiet_local_event_polling_backs_off(tmp_path):
    # Audit row 3: a quiet stream read a page ten times a second.
    trace = tmp_path / "polls"
    command = framed_worker(f"""        with open({str(trace)!r}, 'a') as log:
            log.write('poll\\n')
        answer = {{'events': []}}
""")
    with Client.stdio(executable=command, root=tmp_path):
        with closing(Session.get("s").events(idle_timeout=1.6)) as stream:
            assert next(stream, None) is None
    assert len(trace.read_text().splitlines()) <= 6


def test_async_stdio_close_releases_an_unread_stream(tmp_path):
    import asyncio

    command = framed_worker("""        answer = {'events': [], 'cursor': 0}
""")

    async def exercise():
        async with AsyncClient.stdio(executable=command, root=tmp_path) as client:
            session = await aio.Session.get("s")
            stream = session.events()
            await client.close()
            assert not client._backend._streams
            assert await anext(stream, None) is None

    asyncio.run(exercise())


def test_invalid_local_event_does_not_advance_the_cursor(tmp_path):
    command = framed_worker("""        assert parse_qs(frame['query'])['cursor'] == ['7'], frame
        answer = {'events': [{'type': 'block.activity', 'session_id': 's', 'seq': 8, 'activity': {}}]}
""")
    with Client.stdio(executable=command, root=tmp_path):
        with (
            closing(Session.get("s").events(cursor=7)) as stream,
            pytest.raises(errors.ProtocolError),
        ):
            next(stream)


@pytest.mark.parametrize("kind", ["speech", "voice"])
def test_local_job_events_poll_the_canonical_resource(tmp_path, kind):
    command = framed_worker(f"""        assert route == '/v1/{kind}/jobs/j', frame
        answer = {{'id': 'j', 'phase': 'completed', 'is_done': True}}
""")
    with Client.stdio(executable=command, root=tmp_path):
        start = speech.events if kind == "speech" else speech.transcription_events
        with closing(start("j")) as events:
            [result] = list(events)
    assert result.id == "j"
    assert result.is_done
    assert result.type == ("speech.job" if kind == "speech" else "voice.job")


def test_stream_protocol_failure_closes_the_owned_process(owned_workers, tmp_path):
    import sys

    code = (
        f"import sys; print('{{\"protocol\": {_PROTOCOL}}}', flush=True); "
        "sys.stdin.readline(); print('not-json', flush=True); sys.stdin.read()"
    )
    with Client.stdio(
        executable=[sys.executable, "-c", with_lease(code)], root=tmp_path
    ) as engine:
        with pytest.raises(errors.ProtocolError):
            engine.routes.get_session("s")
        assert owned_workers[-1][0].poll() is not None
        assert not os.path.exists(owned_workers[-1][1])


def test_local_errors_preserve_the_canonical_gateway_code(tmp_path):
    import base64
    import json
    import sys

    error = base64.b64encode(
        json.dumps({"error": {"type": "not_found"}}).encode()
    ).decode()
    hello = json.dumps({"protocol": _PROTOCOL})
    reply = json.dumps({"status": 404, "headers": {}, "content": error})
    code = f"import sys; print({hello!r}, flush=True); sys.stdin.readline(); print({reply!r}, flush=True); sys.stdin.read()"
    with Client.stdio(
        executable=[sys.executable, "-c", with_lease(code)], root=tmp_path
    ) as engine:
        with pytest.raises(errors.GatewayError) as failure:
            engine.routes.get_session("s")
        assert failure.value.status == 404
        assert failure.value.code == "not_found"


def test_stdio_factory_needs_no_gateway_configuration(tmp_path):
    command = framed_worker("""        assert route == '/v1/capabilities', frame
        answer = {'status': 'ok'}
""")
    with Client.stdio(executable=command, root=tmp_path) as client:
        assert client.routes.get_capabilities() == {"status": "ok"}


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
        assert request["body"] == {{"kind": "python-sdk", "pid": {os.getpid()}, "name": "stdio-test"}}
        value = {{"client_id": "local-owner"}}
    else:
        value = {{"request": request, "count": count}}
    content = base64.b64encode(json.dumps(value).encode()).decode()
    print(json.dumps({{"status": 200, "headers": {{}}, "content": content}}), flush=True)
"""
    with Client.stdio(
        executable=[sys.executable, "-c", code], root=tmp_path, name="stdio-test"
    ) as engine:
        engine.connect()
        reply = engine.routes.get_capabilities()
        assert reply["count"] == 2
        assert reply["request"]["headers"] == {"x-vis-client-id": "local-owner"}
    with pytest.raises(errors.TransportError, match="closed"):
        engine.connect()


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
        "    answer = {'client_id': 'lease'} if route == '/v1/clients' else {'id': route.rsplit('/', 1)[-1]}\n"
        "    content = base64.b64encode(json.dumps(answer).encode()).decode()\n"
        "    print(json.dumps({'status': 200, 'headers': {}, 'content': content}), flush=True)\n"
    )
    wrong = []
    with Client.stdio(executable=[sys.executable, "-c", code], root=tmp_path) as engine:

        def ask(worker):
            for i in range(25):
                ident = f"{worker}-{i}"
                if engine.routes.get_session(ident)["id"] != ident:
                    wrong.append(ident)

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
    route = json.loads(line)["route"]
    if route == "/v1/sessions":
        time.sleep(1)
    answer = {{"client_id": "lease"}} if route == "/v1/clients" else {{"id": "first"}}
    content = base64.b64encode(json.dumps(answer).encode()).decode()
    print(json.dumps({{"status": 200, "headers": {{}}, "content": content}}), flush=True)
"""
    with Client.stdio(
        executable=[sys.executable, "-c", code],
        root=tmp_path,
        timeout=0.3,
        startup_timeout=10,
    ):
        assert Session.create().id == "first"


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


def test_collected_engine_stops_its_process_and_removes_its_directory(
    owned_workers, tmp_path
):
    import gc
    import json
    import signal
    import sys

    code = _STUBBORN.format(hello=json.dumps({"protocol": _PROTOCOL}))
    engine = Client.stdio(
        executable=[sys.executable, "-c", with_lease(code)], root=tmp_path
    )
    engine.connect()
    process, home = owned_workers[-1][0], owned_workers[-1][1]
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
    report = tmp_path / "worker.json"
    code = code.replace(
        "import time;",
        f"import json, os, time; from pathlib import Path; Path({str(report)!r}).write_text(json.dumps([os.getpid(), os.environ['VIS_DB_PATH']]));",
    )
    script = f"""from blockether.vis import Client
engine = Client.stdio(executable={[sys.executable, "-c", with_lease(code)]!r}, root={str(tmp_path)!r})
engine.connect()
"""
    result = subprocess.run(
        [sys.executable, "-c", script], capture_output=True, text=True, timeout=60
    )
    assert result.returncode == 0, result.stderr
    pid, db = json.loads(report.read_text())
    home = Path(db).parent
    try:
        assert _wait_gone(pid)
        assert not os.path.exists(home)
    finally:
        if _alive(pid):
            os.killpg(pid, signal.SIGKILL)
