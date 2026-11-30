"""Execute SDK recipes against HTTP doubles, native engines and opt-in live models."""

import asyncio
import json
import os
import re
import shlex
import subprocess
import sys
import textwrap
import time
from contextvars import Context
from pathlib import Path
from types import ModuleType
from urllib.parse import parse_qs, urlsplit

import pytest
from blockether.vis import Agent, AsyncClient, Client, Session, aio, contracts, testing
from sdk_fixture import real_client, sdk_fixture
from test_client import compatible, endpoint


def _recipe_source(name):
    """The source of the executable example `name` on a Python SDK page."""
    pattern = re.compile(rf"```python\n# {re.escape(name)}.py\n(.*?)\n```", re.S)
    docs = Path(__file__).parents[3] / "resources/vis-docs"
    # A recipe lives on a Python SDK page or in the Python variant of a merged
    # <topic>-api page. The HTTP variant never holds a Python fence.
    documents = sorted([*docs.glob("python-*.md"), *docs.glob("*-api.md")])
    matches = [match for doc in documents if (match := pattern.search(doc.read_text()))]
    assert matches, f"Missing executable example: {name}"
    return matches[0][1]


@pytest.fixture
def recipe(monkeypatch):
    def load(name):
        module = ModuleType(Path(name).name)
        monkeypatch.setitem(sys.modules, module.__name__, module)
        exec(compile(_recipe_source(name), name + ".py", "exec"), module.__dict__)
        return module

    return load


@pytest.fixture
def gateway():
    submissions = []
    result = {"turn_id": "turn-one", "status": "completed", "content": []}

    def respond(method, path, body):
        if response := compatible(method, path, body):
            return response
        if path == "/v1/sessions" and method == "POST":
            submissions.append(json.loads(body))
            return 201, {"id": "session-one"}
        if path == "/v1/sessions/session-one":
            return 200, {"id": "session-one"}
        if path == "/v1/sessions/session-one/seq":
            return 200, {"seq": 3}
        if path == "/v1/sessions/session-one/turns" and method == "POST":
            submissions.append(json.loads(body))
            return 202, {"turn_id": "turn-one", "status": "queued"}
        if path == "/v1/sessions/session-one/turns/turn-one":
            return 200, result
        if path.startswith("/v1/sessions/session-one/transcript"):
            return 200, b"# SDK session\n", "text/markdown"
        if path.startswith("/v1/events?"):
            assert parse_qs(urlsplit(path).query)["sids"] == ["session-one:3"]
            events = [
                {
                    "type": "subscription.ready",
                    "session_id": "session-one",
                    "cursor": 3,
                },
                {
                    "type": "turn.completed",
                    "session_id": "session-one",
                    "turn_id": "other-turn",
                    "seq": 4,
                },
                {
                    "type": "turn.completed",
                    "session_id": "session-one",
                    "turn_id": "turn-one",
                    "seq": 5,
                },
            ]
            frames = b"".join(
                ("data: " + json.dumps(event) + "\n\n").encode() for event in events
            )
            return 200, frames, "text/event-stream"
        raise AssertionError(f"Unexpected request: {method} {path}")

    with endpoint(respond) as (url, calls):
        yield url, calls, submissions, result


def connection_environment(monkeypatch, client, work):
    monkeypatch.setenv("VIS_GATEWAY_URL", client._backend._url)
    monkeypatch.setenv("VIS_GATEWAY_TOKEN", client._backend._token)
    monkeypatch.setenv("VIS_PROJECT_ROOT", str(work))


def test_view_receipt_recipe_decodes_saved_data_without_io(recipe, monkeypatch):
    def refuse(*_args, **_kwargs):
        pytest.fail("Reading a saved receipt must not start Vis or use the network")

    monkeypatch.setattr("socket.create_connection", refuse)
    monkeypatch.setattr(subprocess, "Popen", refuse)
    result = recipe("view_receipt").result
    assert result.view.nodes[0]["text"] == "Done"
    assert result.to_wire()["view"]["title"] == "Build"


def test_gateway_recipe_sends_a_task_and_releases_only_its_lease(
    recipe, gateway, monkeypatch, capsys
):
    url, calls, submissions, result = gateway
    result["content"] = [{"type": "text", "text": "Project summary"}]
    connection_environment(
        monkeypatch,
        Client.gateway(url, token="fixture-token"),
        "/srv/vis-project",
    )
    recipe("gateway_task").main()
    assert submissions[0] == {
        "root": "/srv/vis-project",
        "channel": "app",
    }
    assert submissions[1]["request"] == "Summarize this project without changing files."
    assert submissions[1]["idempotency_key"]
    assert calls[-1][:2] == ("DELETE", "/v1/clients/sdk-lease")
    create_headers = next(
        headers
        for method, path, headers, _ in calls
        if (method, path) == ("POST", "/v1/sessions")
    )
    assert {key.lower(): value for key, value in create_headers.items()}[
        "authorization"
    ] == "Bearer fixture-token"
    output = capsys.readouterr().out
    assert "Session: session-one" in output
    assert "Status: completed" in output
    assert "Project summary" in output
    assert "fixture-token" not in output


def test_structured_recipe_validates_a_gateway_result(recipe, gateway):
    url, calls, submissions, result = gateway
    result["content"] = [
        {"type": "prose", "markdown": '{"cents": 1200, "express": false}'}
    ]
    with Client.gateway(url, token="fixture-token") as client:
        with Agent("/srv/vis-project", client=client) as agent:
            quote = recipe("structured_quote").quote_delivery(agent)
            assert quote.cents == 1200
            assert quote.express is False
    assert '"cents"' in submissions[1]["request"]
    assert "JSON Schema" in submissions[1]["request"]
    assert sum(call[0] == "POST" and call[1].endswith("/turns") for call in calls) == 1


@pytest.mark.parametrize("status", ["failed", "cancelled", "suspended"])
def test_gateway_recipe_reports_noncompleted_status(
    recipe, gateway, monkeypatch, capsys, status
):
    url, calls, _, result = gateway
    result["status"] = status
    connection_environment(
        monkeypatch,
        Client.gateway(url, token="fixture-token"),
        "/srv/vis-project",
    )
    recipe("gateway_task").main()
    assert f"Status: {status}" in capsys.readouterr().out
    assert calls[-1][:2] == ("DELETE", "/v1/clients/sdk-lease")


def test_local_recipe_uses_default_project_and_closes_its_engine(
    recipe, gateway, monkeypatch, tmp_path, capsys
):
    url, calls, _, _ = gateway
    monkeypatch.chdir(tmp_path)

    def local_engine(*, root):
        assert root == "."
        client = Client.gateway(url)
        monkeypatch.setattr(
            client._backend,
            "session_options",
            lambda project: {"root": str(Path(project).resolve(strict=True))},
        )
        return client

    monkeypatch.setattr(Client, "stdio", staticmethod(local_engine))
    recipe("local_task").main()
    assert "Status: completed" in capsys.readouterr().out
    assert calls[-1][:2] == ("DELETE", "/v1/clients/sdk-lease")


def test_progress_recipe_replays_from_submission_and_stops_for_its_turn(
    recipe, gateway, capsys
):
    url, calls, _, _ = gateway
    with Client.gateway(url):
        conversation = Session.get("session-one")
        turn = conversation.send("Summarize")
        result = recipe("progress").watch_turn(conversation, turn)
        assert result["status"] == "completed"
    assert capsys.readouterr().out.splitlines() == [
        "subscription.ready",
        "turn.completed",
        "turn.completed",
    ]
    assert calls[-1][:2] == ("DELETE", "/v1/clients/sdk-lease")


def _quiet_events(*events):
    """Answer an SSE body with `events`, then stay quiet until the client leaves."""

    def write(out):
        for event in events:
            out.write(("data: " + json.dumps(event) + "\n\n").encode())
        out.flush()
        for _ in range(100):
            time.sleep(0.05)
            out.write(b": ping\n\n")
            out.flush()

    return write


def test_session_events_recipe_lists_empty_sessions_and_stops_when_quiet(
    recipe, capsys
):
    queries = []

    def respond(method, path, body):
        if response := compatible(method, path, body):
            return response
        if path == "/v1/sessions/session-one":
            return 200, {"id": "session-one"}
        if path.startswith("/v1/sessions?"):
            queries.append(parse_qs(urlsplit(path).query))
            return 200, {"sessions": [{"id": "session-one", "title": ""}]}
        if path.startswith("/v1/events?"):
            ready = {"type": "subscription.ready", "session_id": "session-one"}
            return 200, _quiet_events({**ready, "cursor": 0}), "text/event-stream"
        raise AssertionError(f"Unexpected request: {method} {path}")

    module = recipe("session_events")
    with endpoint(respond) as (url, _), Client.gateway(url):
        assert module.recent_session_ids() == ["session-one"]
        started = time.monotonic()
        module.print_events(Session.get("session-one"), seconds=0.3)
        assert time.monotonic() - started < 3
    assert queries == [{"limit": ["20"], "include_empty": ["true"]}]
    assert capsys.readouterr().out.splitlines() == ["subscription.ready"]


def test_async_recipe_returns_the_end_of_its_turn_or_none_when_quiet(recipe):
    turn_events = [
        {"type": "subscription.ready", "session_id": "session-one", "cursor": 3},
        {
            "type": "turn.completed",
            "session_id": "session-one",
            "turn_id": "other",
            "seq": 4,
        },
        {
            "type": "turn.failed",
            "session_id": "session-one",
            "turn_id": "turn-one",
            "seq": 5,
        },
    ]
    bodies = [turn_events, turn_events[:1]]

    def respond(method, path, body):
        if response := compatible(method, path, body):
            return response
        if path == "/v1/sessions/session-one":
            return 200, {"id": "session-one"}
        if path == "/v1/sessions/session-one/seq":
            return 200, {"seq": 3}
        if method == "POST" and path == "/v1/sessions/session-one/turns":
            return 202, {"turn_id": "turn-one", "status": "queued"}
        if path.startswith("/v1/events?"):
            return 200, _quiet_events(*bodies.pop(0)), "text/event-stream"
        raise AssertionError(f"Unexpected request: {method} {path}")

    follow = recipe("follow_async").follow

    async def check(url):
        async with AsyncClient.gateway(url) as client:
            conversation = await aio.Session.get("session-one")
            turn = await conversation.send("Summarize")
            assert await follow(conversation, turn) == "turn.failed"
            assert await follow(conversation, turn, seconds=0.3) is None
            assert not client._backend._streams

    with endpoint(respond) as (url, _):
        asyncio.run(check(url))


@pytest.mark.parametrize("transport", ["http", "stdio"])
def test_recipes_complete_against_real_engine(
    recipe, tmp_path, monkeypatch, capsys, transport
):
    with sdk_fixture(
        tmp_path, monkeypatch, transport, tool_code='print("Guide tool completed")'
    ) as (client, work, requests):
        monkeypatch.chdir(work)
        if transport == "http":
            connection_environment(monkeypatch, client, work)
            recipe("gateway_task").main()
        else:
            stdio = Client.stdio
            with monkeypatch.context() as local_patch:
                local_patch.setattr(
                    Client,
                    "stdio",
                    staticmethod(
                        lambda **opts: stdio(
                            executable=client._backend._engine._command, **opts
                        )
                    ),
                )
                Context().run(recipe("local_task").main)
        with Agent(work, client=client) as agent:
            session_id = agent.session.id
            first = agent.run("Run the guide fixture.")
            assert first["status"] == "completed"
            turn = agent.send("Run it again.")
            result = recipe("progress").watch_turn(agent.session, turn)
            assert result["status"] == "completed"
            assert (
                "SDK flow completed"
                in agent.session.transcript(format="md").content.decode()
            )
            if transport == "stdio":
                borrowed_process = agent.client._backend._engine._process
        if transport == "http":
            # Closing Agent must leave the existing gateway and saved session usable.
            with Client.gateway(client._backend._url, token=client._backend._token):
                saved = Session.get(session_id)
                assert (
                    "SDK flow completed"
                    in saved.transcript(format="md").content.decode()
                )
                assert (
                    saved.send("Continue after Agent closed.").wait(timeout=60)[
                        "status"
                    ]
                    == "completed"
                )
        else:
            assert borrowed_process.poll() is None
        output = capsys.readouterr().out
        assert "Status: completed" in output
        assert "SDK flow completed" in output
        conversation = Session.create(root=str(work))
        turn = conversation.send("Run the progress fixture.")
        result = recipe("progress").watch_turn(conversation, turn)
        assert result["status"] == "completed"
        assert requests


def test_capability_recipe_declares_local_function_and_activity(recipe):
    module = recipe("delivery_task")
    weights = []
    declaration = module.make_delivery_extension(weights).to_declaration()
    assert declaration["name"] == "delivery"
    (tool,) = declaration["symbols"]
    assert tool["contract"]["name"] == "delivery_quote"
    assert contracts.validate("symbol", tool["contract"], definition="callable")
    assert "express" in tool["doc"] and "False" in tool["doc"]
    assert tool["activity"]["label"] == "Quote delivery"
    assert tool["activity"]["show_start"] is False
    with testing.LocalBackend() as backend, backend.bind(call={"id": "quote"}):
        assert tool["fn"](1200, express=True) == 1200
        assert backend.activities == [
            {"headline": "Quote delivery", "summary": "1200 cents", "content": []}
        ]
    assert tool["fn"](1200) == 700
    assert tool["fn"](1) == 600
    assert tool["fn"](1000) == 600
    assert tool["fn"](1001) == 700
    assert weights == [1200, 1200, 1, 1000, 1001]
    for weight in (0, -1):
        with pytest.raises(ValueError, match="positive"):
            tool["fn"](weight)
    assert weights == [1200, 1200, 1, 1000, 1001]
    for phase in ("start", "failure"):
        assert module.quote_activity(phase=phase, result=None) is None


@pytest.mark.parametrize("transport", ["http", "stdio"])
def test_capability_recipe_runs_in_application(
    recipe, tmp_path, monkeypatch, capsys, transport
):
    code = """
print(apropos(r"^delivery_quote$"))
print(doc("delivery_quote"))
print("DELIVERY_QUOTE", await delivery_quote(1200, express=True))
try:
    await delivery_quote(0)
except Exception as error:
    print("INVALID_WEIGHT", "positive" in str(error))
"""
    with sdk_fixture(tmp_path, monkeypatch, transport, tool_code=code) as (
        client,
        work,
        requests,
    ):
        module = recipe("delivery_task")
        weights = []
        with Agent(
            work,
            client=client,
            extensions=[module.make_delivery_extension(weights)],
        ) as agent:
            result = module.quote_delivery(agent)
            assert result["status"] == "completed"
            assert weights == [1200]
        output = capsys.readouterr().out
        assert "Status: completed" in output
        tool_results = [
            message["content"]
            for request in requests
            for message in request["messages"]
            if message["role"] == "tool"
        ]
        assert tool_results, requests
        text = "\n".join(str(content) for content in tool_results)
        assert "DELIVERY_QUOTE 1200" in text
        assert "INVALID_WEIGHT True" in text
        assert "express" in text and "False" in text


@pytest.fixture
def live_project(tmp_path, monkeypatch):
    provider = os.environ.get("VIS_TEST_LIVE_PROVIDER")
    model = os.environ.get("VIS_TEST_LIVE_MODEL")
    if not (provider and model and os.environ.get("VIS_TEST_LOCAL_COMMAND")):
        pytest.skip(
            "live model calls require VIS_TEST_LIVE_PROVIDER, VIS_TEST_LIVE_MODEL and VIS_TEST_LOCAL_COMMAND"
        )
    work = tmp_path / "live-project"
    config = work / ".vis"
    config.mkdir(parents=True)
    (config / "config.yml").write_text(
        json.dumps(
            {
                "default_provider": provider,
                "default_model": model,
                "toggles": {"council": False},
            }
        )
    )
    # Gateway credentials and its database must not be part of the inspected project.
    state = tmp_path / "gateway-state"
    (state / ".vis").mkdir(parents=True)
    (state / ".vis/config.yml").write_text((config / "config.yml").read_text())
    (work / "README.md").write_text(
        "A disposable project for testing Vis SDK calls. No files should change.\n"
    )
    # Keep configured provider credentials, but do not inherit a dev launcher track.
    monkeypatch.setenv("VIS_HOME", str(tmp_path / "install-state"))
    monkeypatch.delenv("VIS_GATEWAY_URL", raising=False)
    monkeypatch.delenv("VIS_GATEWAY_TOKEN", raising=False)
    return work, shlex.split(os.environ["VIS_TEST_LOCAL_COMMAND"]), state


@pytest.mark.parametrize("transport", ["http", "stdio"])
def test_live_python_recipes(recipe, live_project, monkeypatch, capsys, transport):
    work, command, state = live_project
    monkeypatch.chdir(work)
    before = (work / "README.md").read_bytes()
    if transport == "stdio":
        # Execute the literal default launcher + project recipe, not an Agent double.
        assert len(command) == 1, (
            "the live quickstart test needs one installed launcher path"
        )
        monkeypatch.setenv(
            "PATH", str(Path(command[0]).parent) + os.pathsep + os.environ["PATH"]
        )
        recipe("local_task").main()
        with Agent() as agent:
            turn = agent.send(
                "Use Python to compute 7 * 6. Print the result, then reply SDK_GUIDE_OK 42. Do not read or change files."
            )
            result = recipe("progress").watch_turn(agent.session, turn)
            assert result["status"] == "completed"
            assert "SDK_GUIDE_OK 42" in json.dumps(result["content"])
    else:
        with real_client("http", command, state) as client:
            connection_environment(monkeypatch, client, work)
            recipe("gateway_task").main()
            with Agent(work, client=client) as agent:
                turn = agent.send(
                    "Use Python to compute 7 * 6. Print the result, then reply SDK_GUIDE_OK 42. Do not read or change files."
                )
                result = recipe("progress").watch_turn(agent.session, turn)
                assert result["status"] == "completed"
                assert "SDK_GUIDE_OK 42" in json.dumps(result["content"])
    output = capsys.readouterr().out
    assert "Status: completed" in output
    assert "sdk-fixture-token" not in output
    assert (work / "README.md").read_bytes() == before


@pytest.mark.parametrize("transport", ["http", "stdio"])
def test_live_agent_repairs_python_project(live_project, monkeypatch, transport):
    """Dogfood file inspection, editing and tests with a real provider, opt-in only."""
    work, command, state = live_project
    monkeypatch.chdir(work)
    (work / "README.md").write_text(
        "Repair invoices.py using test_invoices.py. Only paid invoices count. "
        "Use exact Decimal arithmetic, including negative adjustments. "
        "Return Decimal zero for empty input; accept any iterable.\n"
    )
    module = work / "invoices.py"
    module.write_text(
        "def invoice_total(rows):\n"
        "    return sum(float(row['amount']) for row in rows)\n"
    )
    tests = work / "test_invoices.py"
    tests.write_text(
        textwrap.dedent(
            """\
            import unittest
            from decimal import Decimal
            from invoices import invoice_total


            class InvoiceTests(unittest.TestCase):
                def test_paid_only(self):
                    rows = [
                        {"status": "paid", "amount": "19.95"},
                        {"status": "open", "amount": "100.00"},
                        {"status": "cancelled", "amount": "25.00"},
                        {"status": "paid", "amount": "0.05"},
                    ]
                    self.assertEqual(invoice_total(rows), Decimal("20.00"))

                def test_exact_decimal(self):
                    rows = [{"status": "paid", "amount": x} for x in ["0.10", "0.20"]]
                    result = invoice_total(rows)
                    self.assertIsInstance(result, Decimal)
                    self.assertEqual(result, Decimal("0.30"))

                def test_empty(self):
                    result = invoice_total([])
                    self.assertIsInstance(result, Decimal)
                    self.assertEqual(result, Decimal("0"))

                def test_iterable_and_adjustment(self):
                    rows = ({"status": "paid", "amount": x} for x in ["10.00", "-2.50"])
                    self.assertEqual(invoice_total(rows), Decimal("7.50"))
            """
        )
    )
    protected = {path: path.read_bytes() for path in [tests, work / "README.md"]}
    original = module.read_bytes()
    test_command = [sys.executable, "-m", "unittest", "-v"]
    baseline = subprocess.run(
        test_command, cwd=work, capture_output=True, text=True, timeout=15
    )
    assert baseline.returncode != 0 and "FAILED" in baseline.stderr
    with real_client(transport, command, state):
        session = Session.create(root=str(work), channel="app")
        try:
            turn = session.send(
                "Fix invoices.py to meet README.md and test_invoices.py. "
                "First run python -m unittest -v to reproduce the failures, then "
                "inspect and patch the implementation and rerun the tests. "
                "Modify only invoices.py. Do not change tests or config, install "
                "packages, commit, push, access the network, or read outside this project. "
                "Finish with a short explanation of the bug and the test result."
            )
            assert turn.wait(timeout=240)["status"] == "completed"
            assert module.read_bytes() != original
            assert all(
                path.read_bytes() == content for path, content in protected.items()
            )
            verified = subprocess.run(
                test_command, cwd=work, capture_output=True, text=True, timeout=15
            )
            assert verified.returncode == 0, verified.stdout + verified.stderr
            assert "Ran 4 tests" in verified.stderr
        finally:
            session.delete()


def test_native_guide_packages_and_runs(tmp_path, monkeypatch):
    binary = os.environ.get("VIS_TEST_NATIVE_BINARY")
    if not binary:
        pytest.skip("set VIS_TEST_NATIVE_BINARY to package an existing native build")
    repository = Path(__file__).parents[3]
    bundle = tmp_path / "bundle"
    archive = tmp_path / "vis-agent-local.tar.gz"
    staging = subprocess.run(
        [str(repository / "bin/stage-release-bundle"), binary, str(archive)],
        cwd=repository,
        env={**os.environ, "VIS_BUNDLE_DIR": str(bundle)},
        capture_output=True,
        text=True,
        timeout=180,
    )
    assert staging.returncode == 0, staging.stdout + staging.stderr
    assert archive.is_file()
    for name in [
        "vis-agent",
        "vis-agent-native",
        "vis-agent-native.build",
        "vis-agent-python",
    ]:
        assert (bundle / name).exists()
    home = tmp_path / "native-test-home"
    home.mkdir()
    launcher = bundle / "vis-agent"
    version = subprocess.run(
        [str(launcher), f"-Duser.home={home}", "--version"],
        env={
            **os.environ,
            "HOME": str(home),
            "VIS_HOME": str(home / ".vis"),
            "JAVA_CMD": str(tmp_path / "no-jvm"),
        },
        capture_output=True,
        text=True,
        timeout=30,
    )
    assert version.returncode == 0, version.stdout + version.stderr
    assert version.stdout.strip()
    monkeypatch.setenv("VIS_TEST_LOCAL_COMMAND", str(launcher))
    with sdk_fixture(
        tmp_path / "execution",
        monkeypatch,
        "stdio",
        tool_code='print("Packaged guide tool completed")',
    ) as (_, work, requests):
        turn = Session.create(root=str(work)).send("Run the packaged guide fixture.")
        assert turn.wait(timeout=60)["status"] == "completed"
        assert requests
