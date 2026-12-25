"""Exercise AsyncClient over real loopback HTTP."""

import asyncio
import json
import subprocess
import sys
import threading
import time
from typing import Any
from urllib.parse import urlsplit

import pytest
import test_client
from blockether.vis import (
    _MODULES,
    AsyncAgent,
    AsyncClient,
    Extension,
    Session,
    activity,
    aio,
    errors,
    ui,
)
from blockether.vis._backend.gateway import _LEASE_POLICY
from local_http import LocalHTTPServer
from test_client import endpoint, shell_part
from test_client_v08 import _respond


def test_each_aio_submodule_can_be_the_first_import() -> None:
    # One process: each round forgets every SDK module before it imports the next.
    script = """
import importlib
import sys
for name in sys.argv[1:]:
    for loaded in [key for key in sys.modules if key.startswith("blockether")]:
        del sys.modules[loaded]
    module = importlib.import_module(f"blockether.vis.aio.{name}")
    from blockether.vis import aio
    assert module is getattr(aio, name), name
"""
    result = subprocess.run(
        [sys.executable, "-c", script, *sorted(_MODULES)],
        capture_output=True,
        text=True,
        timeout=60,
    )
    assert result.returncode == 0, result.stderr


def test_concurrent_requests_narrow_tasks_and_leave_no_keepalive_thread(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    class BurstServer(LocalHTTPServer):
        request_queue_size = 128

    monkeypatch.setattr(test_client, "LocalHTTPServer", BurstServer)
    monkeypatch.setitem(_LEASE_POLICY, "keepalive_ms", 25)

    async def exercise(url: str) -> tuple[float, int]:
        with pytest.raises(errors.NotBound):
            await aio.Session.get("unbound")
        async with AsyncClient.gateway(url, timeout=10) as client:
            with pytest.raises(errors.WrongClient, match="use blockether.vis.aio"):
                Session.get("wrong")
            with pytest.raises(errors.NoSession):
                await aio.Session.current()

            async def read(index: int) -> str:
                sid = f"session-{index}"
                async with client.bind(session=sid):
                    await asyncio.sleep(0)
                    assert (await aio.Session.current()).id == sid
                    return (await aio.Session.get(sid)).id

            start = time.monotonic()
            ids = await asyncio.gather(*(read(i) for i in range(50)))
            elapsed = time.monotonic() - start
            assert ids == [f"session-{i}" for i in range(50)]
            assert not any(
                thread.name == "vis-sdk-lease" for thread in threading.enumerate()
            )
            first = await aio.Session.get("one")
            async with client.bind(session=first):
                async with AsyncClient.gateway(url) as other:
                    with pytest.raises(errors.WrongClient):
                        async with other.bind(session=first):
                            pass
                assert (await aio.Session.current()).id == "one"
        with pytest.raises(errors.NotBound):
            await aio.Session.current()
        return elapsed, len(asyncio.all_tasks())

    with endpoint(_respond) as (url, seen):
        before = threading.active_count()
        elapsed, tasks = asyncio.run(exercise(url))
        deadline = time.monotonic() + 30
        while threading.active_count() > before and time.monotonic() < deadline:
            time.sleep(0.01)
        print(
            f"50 concurrent requests: {elapsed:.3f}s; tasks after close: {tasks}; thread delta: {threading.active_count() - before}"
        )
        assert tasks == 1
        assert threading.active_count() == before
        assert sum(path == "/v1/capabilities" for _, path, *_ in seen) >= 3


def test_cancelling_a_long_poll_closes_its_request_without_blocking_the_loop() -> None:
    entered = threading.Event()
    disconnected = threading.Event()
    stop = threading.Event()

    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        if not path.startswith("/v1/sessions/one/shell/task"):
            return _respond(method, path, body)

        def held(output: Any) -> None:
            output.write(b" ")
            output.flush()
            entered.set()
            try:
                while not stop.wait(0.02):
                    output.write(b" " * 32768)
                    output.flush()
            except ConnectionError:
                disconnected.set()

        return 200, held, "application/json"

    async def exercise(url: str) -> None:
        async with AsyncClient.gateway(url) as client:

            async def poll() -> None:
                async with client.bind(session="one"):
                    try:
                        await client._arequest(
                            "GET",
                            "/v1/sessions/:sid/shell/:shell-id",
                            path={"sid": "one", "shell-id": "task"},
                            query={"wait_ms": 5000},
                        )
                    finally:
                        assert (await aio.Session.current()).id == "one"

            request = asyncio.create_task(poll())
            ticks = 0
            while not entered.is_set() or ticks < 10:
                await asyncio.sleep(0.01)
                ticks += 1
                assert ticks < 200
            request.cancel()
            with pytest.raises(asyncio.CancelledError):
                await request
            assert (await aio.Session.get("after")).id == "after"
            deadline = time.monotonic() + 2
            while not disconnected.is_set() and time.monotonic() < deadline:
                await asyncio.sleep(0.01)
            assert disconnected.is_set()
            print(
                f"long poll: {ticks} probe ticks before cancellation; connection closed"
            )

    with endpoint(response) as (url, _):
        try:
            asyncio.run(exercise(url))
        finally:
            stop.set()


def test_closing_an_async_signal_iterator_closes_its_http_stream() -> None:
    stop = threading.Event()
    disconnected = threading.Event()

    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        if not path.startswith("/v1/events"):
            return _respond(method, path, body)

        def stream(output: Any) -> None:
            output.write(
                b'data: {"topic":"signal","scope":"global","published_at":1}\r\n\r\n'
            )
            output.flush()
            try:
                while not stop.wait(0.02):
                    output.write(b": ping\n\n")
                    output.flush()
            except ConnectionError:
                disconnected.set()

        return 200, stream, "text/event-stream"

    async def exercise(url: str) -> None:
        async with AsyncClient.gateway(url):
            stream = aio.events.subscribe("signal", scope="global")
            assert (await anext(stream)).topic == "signal"
            await stream.aclose()
            deadline = time.monotonic() + 30
            while not disconnected.is_set() and time.monotonic() < deadline:
                await asyncio.sleep(0.01)
            assert disconnected.is_set()

    with endpoint(response) as (url, _):
        try:
            asyncio.run(exercise(url))
        finally:
            stop.set()


def test_async_shells_wait_concurrently_in_one_bound_session(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    class BurstServer(LocalHTTPServer):
        request_queue_size = 64

    monkeypatch.setattr(test_client, "LocalHTTPServer", BurstServer)
    lock = threading.Lock()
    pending = high_water = 0

    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        nonlocal pending, high_water
        if path == "/v1/sessions/one/shell":
            command = json.loads(body)["command"]
            return 200, {
                "id": command,
                "name": command,
                "session_id": "one",
                "status": "running",
            }
        if path.startswith("/v1/sessions/one/shell/"):
            ident = path.rsplit("/", 1)[-1].split("?")[0]
            with lock:
                pending += 1
                high_water = max(high_water, pending)
            try:
                time.sleep(0.06)
                return 200, {
                    "id": ident,
                    "name": ident,
                    "session_id": "one",
                    "status": "exited",
                    "exit": 0,
                    "out": ident,
                }
            finally:
                with lock:
                    pending -= 1
        return _respond(method, path, body)

    async def exercise(url: str) -> None:
        async with AsyncClient.gateway(url) as client, client.bind(session="one"):
            start = time.monotonic()
            output = await asyncio.gather(
                *(aio.Shell(f"command-{i}").wait() for i in range(10))
            )
            elapsed = time.monotonic() - start
            assert [item.out for item in output] == [f"command-{i}" for i in range(10)]
            print(
                f"10 shell waits: {elapsed:.3f}s; peak simultaneous server polls: {high_water}"
            )
            assert high_water >= 2

    with endpoint(response) as (url, _):
        asyncio.run(exercise(url))


def test_async_view_callback_is_bound_and_stops_on_close() -> None:
    stop = threading.Event()
    disconnected = threading.Event()

    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        if method == "POST" and path == "/v1/sessions/one/views/live":
            return 200, {"view_id": "live", "events_cursor": 0, "is_open": True}
        if (
            path
            == "/v1/sessions/one/views/live/live/events?after=0&include_validations=true"
        ):

            def stream(output: Any) -> None:
                output.write(
                    b'event: view.event\ndata: {"type":"first"}\n\nevent: view.event\ndata: {"type":"second"}\n\n'
                )
                output.flush()
                try:
                    while not stop.wait(0.02):
                        output.write(b": ping\n\n")
                        output.flush()
                except ConnectionError:
                    disconnected.set()

            return 200, stream, "text/event-stream"
        if method == "POST" and path.endswith("/views/live/live/close"):
            return 200, {"view_id": "live", "is_open": False}
        return _respond(method, path, body)

    async def exercise(url: str) -> None:
        called = asyncio.Event()
        seen = []

        async def event(data: ui.ViewEvent) -> None:
            seen.append(((await aio.Session.current()).id, data.type))
            if data.type == "first":
                raise ValueError("skip a failing callback")
            called.set()

        async with AsyncClient.gateway(url) as client, client.bind(session="one"):
            view = await aio.View.open("Status", on_event=event)
            await asyncio.wait_for(called.wait(), 30)
            await view.close()
            assert seen == [("one", "first"), ("one", "second")]
            assert not any(
                task.get_name() == "vis-view-events" for task in asyncio.all_tasks()
            )
            for _ in range(100):
                if disconnected.is_set():
                    break
                await asyncio.sleep(0.02)
            assert disconnected.is_set()

    with endpoint(response) as (url, calls):
        try:
            asyncio.run(exercise(url))
        finally:
            stop.set()
        assert any(
            headers.get("Accept") == "text/event-stream" for _, _, headers, _ in calls
        )


def test_async_agent_callbacks_run_in_a_call_binding() -> None:
    extension = Extension(
        "bound-app", description="Read the session of this callback.", alias="bound_app"
    )
    seen = []

    @extension.tool(activity=activity.Activity(label="Check session"))
    async def active() -> str:
        """Read the current session ID."""
        assert await aio.context.call_env() == {}
        await aio.Attachment.publish(b"result", filename="result.txt")
        return await aio.tools.call("read_session", (), {})

    @extension.tool(activity=activity.Activity(label="Read session"))
    async def read_session() -> str:
        """Read the session ID in the nested tool."""
        return (await aio.Session.current()).id

    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        if path == "/v1/sessions":
            return 200, {"id": "agent"}
        if path.endswith("/client-extensions"):
            return 200, {}
        if path == "/v1/sessions/agent/turns":
            return 200, {"turn_id": "turn"}
        if path.endswith("/client-calls"):
            return 200, {
                "calls": [{"id": "call", "name": "active", "args": [], "kwargs": {}}]
            }
        if (
            path
            == "/v1/sessions/agent/attachments?filename=result.txt&media_type=text%2Fplain"
        ):
            assert body == b"result"
            return 201, {"upload_id": "result-file", "size": 6}
        if path.endswith("/client-calls/call/result"):
            seen.append(json.loads(body))
            return 200, {}
        if path.partition("?")[0].endswith("/turns/turn"):
            return 200, {"status": "completed"}
        return _respond(method, path, body)

    async def exercise(url: str) -> None:
        async with (
            AsyncClient.gateway(url) as client,
            AsyncAgent(project="/demo", client=client, extensions=[extension]) as agent,
        ):
            assert await agent.run("Read session") == {"status": "completed"}
            assert seen and all(
                item
                == {
                    "status": "success",
                    "result": "agent",
                    "attachments": ["result-file"],
                }
                for item in seen
            )

    with endpoint(response) as (url, _):
        asyncio.run(exercise(url))


def test_async_speech_returns_binary_audio_after_the_job() -> None:
    requests = []

    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        if path == "/v1/speech?engine=example":
            requests.append(path)
            assert json.loads(body) == {"text": "Hello", "voice": "demo"}
            return 202, {"id": "audio", "is_done": False}
        if path == "/v1/speech/jobs/audio/events":
            requests.append(path)
            job = {
                "id": "audio",
                "is_done": True,
                "phase": "done",
                "engine": "example",
            }
            return (
                200,
                f"event: speech.job\ndata: {json.dumps(job)}\n\n".encode(),
                "text/event-stream",
            )
        if path == "/v1/speech/jobs/audio/audio":
            requests.append(path)
            return 200, b"wave", "audio/wav"
        return _respond(method, path, body)

    async def exercise(url: str) -> None:
        async with AsyncClient.gateway(url):
            spoken = await aio.speech.speak("Hello", voice="demo", engine="example")
            assert (spoken.content, spoken.media_type, spoken.engine, spoken.voice) == (
                b"wave",
                "audio/wav",
                "example",
                "demo",
            )

    with endpoint(response) as (url, _):
        asyncio.run(exercise(url))
    assert len(requests) == 3


@pytest.mark.parametrize("async_close", [False, True], ids=["close", "aclose"])
def test_async_stream_close_during_eager_start_is_eof(async_close: bool) -> None:
    from blockether.vis._backend._streams import _AsyncStream, _Replay

    async def run() -> None:
        owners: set[_AsyncStream] = set()
        finished = asyncio.Event()

        async def source():
            try:
                if async_close:
                    await stream.aclose()
                else:
                    stream.close()
                await asyncio.Event().wait()
                yield "late"
            finally:
                finished.set()

        stream = _AsyncStream(source(), _Replay("Session.events", {}), owners)
        async with asyncio.timeout(30):
            assert await anext(stream, None) is None
        assert finished.is_set()
        assert not owners

    asyncio.run(run())


@pytest.mark.parametrize("close_client", [False, True], ids=["stream", "client"])
def test_async_signal_close_during_read_is_eof(close_client: bool) -> None:
    entered = threading.Event()
    done = threading.Event()

    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        if not path.startswith("/v1/events"):
            return _respond(method, path, body)

        def stream(output: Any) -> None:
            output.write(b": ready\n\n")
            output.flush()
            entered.set()
            done.wait(5)

        return 200, stream, "text/event-stream"

    async def exercise(url: str) -> None:
        async with AsyncClient.gateway(url) as client:
            stream = aio.events.subscribe("quiet", scope="global")
            reader = asyncio.create_task(anext(stream, None))
            try:
                assert await asyncio.to_thread(entered.wait, 2)
                if close_client:
                    await client.close()
                else:
                    assert await stream.aclose()
                    assert not await stream.aclose()
                assert await asyncio.wait_for(reader, 30) is None
                assert not client._backend._streams
            finally:
                reader.cancel()
                await asyncio.gather(reader, return_exceptions=True)

    with endpoint(response) as (url, _):
        try:
            asyncio.run(exercise(url))
        finally:
            done.set()


def test_async_run_in_thread_copies_context_without_blocking_the_loop() -> None:
    from contextvars import ContextVar

    value = ContextVar("value")
    started = threading.Event()
    release = threading.Event()

    def read() -> tuple[str, str]:
        started.set()
        assert release.wait(30), "the event loop cannot release the thread"
        return value.get(), threading.current_thread().name

    async def exercise() -> None:
        value.set("task-local")
        worker = asyncio.create_task(aio.context.run_in_thread(read))
        try:
            assert await asyncio.to_thread(started.wait, 1)
        finally:
            release.set()
        result, thread = await worker
        assert result == "task-local"
        assert thread != threading.current_thread().name

    asyncio.run(exercise())


def test_real_async_cancel_and_close(tmp_path, monkeypatch) -> None:
    from sdk_fixture import engine_command

    home = tmp_path / "home"
    command = engine_command(monkeypatch, home)
    config = home / ".vis"
    config.mkdir(parents=True)
    (config / "config.yml").write_text(
        json.dumps(
            {
                "default_provider": "sdk-fixture",
                "default_model": "sdk-test",
                "providers": [
                    {
                        "id": "sdk-fixture",
                        "base_url": "http://127.0.0.1:1/v1",
                        "compatibility": "openai",
                        "models": [
                            {
                                "name": "sdk-test",
                                "context": 32000,
                                "output_limit": 4096,
                                "is_tools_supported": True,
                            }
                        ],
                    }
                ],
            }
        )
    )
    work = tmp_path / "project"
    work.mkdir()
    options = {"executable": command, "startup_timeout": 180}
    client = AsyncClient.local(home=tmp_path / "service", **options)

    async def exercise() -> None:
        async with client:
            session = await aio.Session.create(title="Concurrent polls", root=str(work))
            async with client.bind(session=session):
                entered = asyncio.Event()

                async def received(response):
                    if response.request.url.path == "/v1/events":
                        entered.set()

                client._backend._pool.event_hooks["response"].append(received)
                stream = session.events()
                reader = asyncio.create_task(anext(stream))
                try:
                    await asyncio.wait_for(entered.wait(), 3)
                    reader.cancel()
                    with pytest.raises(asyncio.CancelledError):
                        await reader
                finally:
                    reader.cancel()
                    await asyncio.gather(reader, return_exceptions=True)
                    await stream.aclose()
            from blockether.vis._backend._service import _alive, _folder, _read

            record = _read(_folder(tmp_path / "service"))
            start = time.monotonic()
            await client.close()
            assert record is not None
            while _alive(record["pid"]):
                assert time.monotonic() - start < 6, "gateway still running"
                await asyncio.sleep(0.05)

    asyncio.run(exercise())


def test_async_shell_sends_pipe_flags_and_reads_whole_streams() -> None:
    texts = {"stdout": "line\n" * 100_000, "stderr": "error"}

    def response(method, path, body):
        if path == "/v1/sessions/one/shell":
            assert json.loads(body)["is_stdin_open"] is True
            return 200, {"id": "pipe", "session_id": "one", "status": "running"}
        if path == "/v1/sessions/one/shell/pipe/input":
            assert json.loads(body) == {"text": "", "is_enter": False, "is_last": True}
            return 200, {"id": "pipe", "status": "running"}
        if urlsplit(path).path == "/v1/sessions/one/shell/pipe/output":
            return 200, shell_part(texts, path)
        if urlsplit(path).path == "/v1/sessions/one/shell/pipe":
            return 200, {
                "id": "pipe",
                "session_id": "one",
                "status": "exited",
                "exit": 0,
                "stdout": "line … \n",
                "stderr": "error",
                "stdout_omitted_chars": 300_000,
                "stderr_omitted_chars": 0,
            }
        return _respond(method, path, body)

    async def exercise(url):
        async with AsyncClient.gateway(url) as client, client.bind(session="one"):
            shell = aio.Shell("cat", is_stdin_open=True)
            await shell.type("", is_enter=False, is_last=True)
            assert await shell.stdout == texts["stdout"]
            for result in (await shell.wait(timeout=30), await shell.poll()):
                assert (result.stdout, result.stderr) == (texts["stdout"], "error")
                assert "stdout_omitted_chars" not in result

    with endpoint(response) as (url, _):
        asyncio.run(exercise(url))
