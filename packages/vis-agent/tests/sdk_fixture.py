"""Isolated Vis clients and a deterministic loopback model for integration tests."""

import json
import os
import shlex
import signal
import socket
import subprocess
import tempfile
import threading
import time
from contextlib import contextmanager
from http.server import BaseHTTPRequestHandler
from itertools import count
from pathlib import Path

import httpx
import pytest
from blockether.vis import Client, errors
from local_http import LocalHTTPServer

EXTENSION = """from blockether.vis import Extension, View, activity, hitl, state, ui
ext = Extension("sdk-fixture", description="SDK integration fixture", alias="sdk")
def sdk_activity(phase, **_):
    return activity.ActivityPresentation("SDK flow", phase, (activity.ActivityText("SDK stage: " + phase),))

@ext.tool(activity=activity.Activity(presenter="observation", label="SDK flow", render=sdk_activity))
def sdk_flow(mode):
    "Run a deterministic tool, live View, form and state update."
    activity.publish(activity.ActivityPresentation("SDK flow", "Awaiting answer", (activity.ActivityProgress("Waiting"),)))
    with View.open("SDK flow", ui.status("now", "Waiting", tone="running"), flush_ms=0) as view:
        answer = hitl.ask("SDK " + mode, ui.plaintext("name", label="Name", is_required=True), timeout=60)
        if not answer:
            return {"reason": answer.reason}
        view.status("Answered", tone="ok")
        state.set("name", answer.values["name"])
        return {"name": state.get("name")}

@ext.tool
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

"""


PROVIDER_EXTENSION = """from blockether.vis import Extension
from blockether.vis.providers import ProviderCredential, ProviderModel, ProviderPreset, ProviderStatus

ext = Extension("sdk-provider", description="Typed provider integration")


def enrich(provider, router_opts):
    return [ProviderModel(m["name"], context=200000, is_tool_calls_supported=True)
            for m in provider["models"]]


@ext.provider("sdk-fixture", "SDK fixture", is_managed=__MANAGED__,
    preset=ProviderPreset(base_url="http://127.0.0.1:1/v1", api_style="openai",
        default_models=["sdk-test"], llm_headers={"X-SDK-Preset": "kept"},
        extra_body={"sdk_marker": {"keep_this_key": "preserved"}}),
    status_fn=lambda: ProviderStatus(True), enrich_models_fn=enrich)
def credential():
    return ProviderCredential("fixture-provider", api_url=__MODEL_URL__,
        llm_headers=__CREDENTIAL_HEADERS__)
"""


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
        engine = Client.stdio(
            executable=command, root=work, timeout=60, startup_timeout=180
        )
        process = None
        home = None
        try:
            with engine:
                # Observe the child only to verify its teardown, not to use the SDK.
                worker = engine._backend._engine
                process, home = worker._process, worker._home
                if on_process is not None:
                    on_process(process)
                yield engine
        finally:
            if process is not None:
                assert process.poll() is not None
            if home is not None:
                assert not Path(home.name).exists()
        return
    with socket.socket() as reservation:
        reservation.bind(("127.0.0.1", 0))
        port = reservation.getsockname()[1]
    token = work / "gateway-token"
    secret = "sdk-fixture-token"
    token.write_text(secret)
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
            url = f"http://127.0.0.1:{port}"
            deadline = time.monotonic() + 180
            # The gateway listens before the store is ready to serve requests.
            with httpx.Client(
                base_url=url,
                headers={"Authorization": f"Bearer {secret}"},
                timeout=1,
                trust_env=False,
            ) as probe:
                while True:
                    assert process.poll() is None, (
                        "fixture gateway exited before it was ready"
                    )
                    try:
                        reply = probe.get("/readyz")
                    except httpx.TransportError:
                        pass
                    else:
                        if reply.status_code != 503:
                            reply.raise_for_status()
                            break
                    assert time.monotonic() < deadline, (
                        "fixture gateway startup timed out"
                    )
                    time.sleep(0.1)
            with pytest.raises(errors.GatewayError) as unauthorized:
                Client.gateway(url, token="not-the-fixture-token").connect()
            assert unauthorized.value.status == 401
            with Client.gateway(url, token=secret, timeout=60) as client:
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
            with client.bind():
                yield client, work, requests
            return
        with real_client(transport, command, work, on_process=on_process) as client:
            yield client, work, requests
