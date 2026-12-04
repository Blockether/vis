"""Check activity publication from compiled extension callbacks."""

from __future__ import annotations

import asyncio
import json
import subprocess
import sys
from dataclasses import dataclass
from textwrap import dedent
from typing import Annotated
from urllib.parse import parse_qs, urlsplit

import pytest
from blockether.vis import (
    Agent,
    AsyncAgent,
    AsyncClient,
    Client,
    Council,
    Extension,
    activity,
    aio,
    contracts,
    testing,
    tools,
    types,
)
from test_client import compatible, endpoint


@pytest.mark.skipif(
    sys.version_info < (3, 14), reason="Python 3.14 deferred annotations"
)
def test_deferred_annotations_do_not_run_when_compiling_tools():
    ext = Extension("worker", description="Run a task.")
    evaluated = []

    def annotate():
        evaluated.append(True)
        return str

    namespace = {"annotate": annotate}
    exec(
        compile(
            "def work(value: annotate()) -> annotate():\n"
            '    """Return a value."""\n'
            "    return value\n",
            "<deferred>",
            "exec",
            dont_inherit=True,
        ),
        namespace,
    )
    work = namespace["work"]
    assert work.__annotate__ is not None
    ext.tool(work)
    symbol = ext._compile()._spec()["symbols"][0]
    assert symbol["fn"]("done") == "done"
    assert evaluated == []


def test_aio_stubs_track_the_operation_declarations():
    run = subprocess.run(
        [sys.executable, "-m", "blockether.vis.aio._generate", "--check"],
        capture_output=True,
        text=True,
        check=False,
    )
    assert run.returncode == 0, run.stdout + run.stderr


def test_pyright_tracks_sync_and_async_operation_signatures(tmp_path):
    source = tmp_path / "operations.py"
    source.write_text("""from collections.abc import AsyncIterator
from pathlib import Path
from typing import assert_type
from blockether.vis import Council, aio, context, types


def sync(council: Council) -> None:
    assert_type(context.workspace_root(), Path)
    assert_type(council.get(1), types.CouncilEntry)
    assert_type(council.threads().entries[0], types.CouncilThread)
    council.get("wrong")  # error


async def async_(council: aio.Council, session: aio.Session) -> None:
    assert_type(await aio.context.workspace_root(), Path)
    assert_type(await council.wake("ping"), types.CouncilEntry)
    assert_type((await council.read()).entries[0], types.CouncilEntry)
    assert_type(session.events(), AsyncIterator[types.Event])
    assert_type(await aio.Session.get("session"), aio.Session)
    await council.read(limit="wrong")  # error
""")
    config = tmp_path / "pyrightconfig.json"
    config.write_text('{"typeCheckingMode": "strict", "pythonVersion": "3.12"}')
    run = subprocess.run(
        [
            sys.executable,
            "-m",
            "pyright",
            "--project",
            str(config),
            "--pythonpath",
            sys.executable,
            "--outputjson",
            str(source),
        ],
        capture_output=True,
        text=True,
        check=False,
    )
    assert run.returncode == 1, run.stdout + run.stderr
    errors = json.loads(run.stdout)["generalDiagnostics"]
    lines = [
        i
        for i, row in enumerate(source.read_text().splitlines())
        if row.endswith("# error")
    ]
    assert [(error["range"]["start"]["line"], error["rule"]) for error in errors] == [
        (line, "reportArgumentType") for line in lines
    ], run.stdout


@pytest.mark.parametrize("is_async", [False, True])
def test_council_pages_and_messages_keep_the_handle_binding(is_async):
    entry = {
        "entry_id": 2,
        "thread_id": 1,
        "group_id": "team",
        "content": "ping",
        "author_session_id": "agent",
        "created_at": 1,
        "source": "sdk",
        "ping": [],
    }
    thread = {
        "thread_id": 1,
        "title": "Task",
        "author_session_id": "agent",
        "created_at": 1,
    }
    requests = []

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        request = urlsplit(path)
        root = "/v1/sessions/agent/council"
        if not request.path.startswith(root):
            return 404, {}
        suffix = request.path[len(root) :]
        requests.append(
            (
                method,
                suffix,
                parse_qs(request.query),
                json.loads(body) if body else None,
            )
        )
        if suffix == "":
            return 200, {"default_group_id": "team", "activation_id": None}
        if suffix == "/entries/2" or method == "POST":
            return 200, entry
        return 200, {
            "entries": [thread if suffix == "/threads" else entry],
            "after": 2,
            "has_more": False,
        }

    async def exercise(url):
        async with AsyncClient.gateway(url) as client:
            async with client.bind(session="agent"):
                council = await aio.Council()
            assert (await council.get(2)).content == "ping"
            assert (await council.read(thread_id=1, after=1, limit=3)).entries[
                0
            ].entry_id == 2
            assert (await council.threads()).entries[0].title == "Task"
            assert (
                await council.publish("ping", idempotency_key="message")
            ).entry_id == 2
            assert (await council.wake("ping", idempotency_key="once")).thread_id == 1

    with endpoint(respond) as (url, _):
        if is_async:
            asyncio.run(exercise(url))
        else:
            with Client.gateway(url) as client:
                with client.bind(session="agent"):
                    council = Council()
                assert council.get(2).content == "ping"
                assert (
                    council.read(thread_id=1, after=1, limit=3).entries[0].entry_id == 2
                )
                assert council.threads().entries[0].title == "Task"
                assert council.publish("ping", idempotency_key="message").entry_id == 2
                assert council.wake("ping", idempotency_key="once").thread_id == 1
    assert requests == [
        ("GET", "", {}, None),
        ("GET", "/entries/2", {"group_id": ["team"]}, None),
        (
            "GET",
            "/entries",
            {"group_id": ["team"], "thread_id": ["1"], "after": ["1"], "limit": ["3"]},
            None,
        ),
        (
            "GET",
            "/threads",
            {"group_id": ["team"], "after": ["0"], "limit": ["50"]},
            None,
        ),
        (
            "POST",
            "/entries",
            {},
            {
                "group_id": "team",
                "activation_id": None,
                "content": "ping",
                "idempotency_key": "message",
            },
        ),
        (
            "POST",
            "/wake",
            {},
            {"group_id": "team", "content": "ping", "idempotency_key": "once"},
        ),
    ]


def render(phase, **_):
    return activity.ActivityPresentation(headline=phase, summary="Tool activity")


def test_tool_activity_uses_the_bound_backend():
    ext = Extension("worker", description="Run a task.")

    @ext.tool(activity=activity.Activity(render=render))
    def work() -> str:
        """Run a task."""
        assert activity.publish(render("working"))
        return "done"

    callback = ext._compile()._spec()["symbols"][0]["fn"]
    with testing.LocalBackend() as backend, backend.bind(call={"id": "call"}):
        assert callback() == "done"
        assert [row["headline"] for row in backend.activities] == [
            "start",
            "working",
            "success",
        ]


def test_end_only_method_activity_keeps_the_tool_error():
    ext = Extension("worker", description="Run a task.")

    class Worker:
        @ext.method(activity=activity.Activity(render=render, show_start=False))
        def work(self) -> None:
            """Run a task."""
            raise ValueError("task failed")

    ext.expose(Worker())
    callback = ext._compile()._spec()["symbols"][0]["methods"][0]["fn"]
    with testing.LocalBackend() as backend, backend.bind(call={"id": "call"}):
        with pytest.raises(ValueError, match="task failed"):
            callback()
        assert [row["headline"] for row in backend.activities] == ["failure"]


@pytest.mark.parametrize("is_async", [False, True])
@pytest.mark.parametrize("is_coroutine", [False, True])
def test_agent_publishes_compiled_tool_activity_before_the_receipt(
    is_async, is_coroutine
):
    ext = Extension("worker", description="Run a task.")

    def work() -> str:
        """Run a task."""
        return "done"

    async def awork() -> str:
        """Run a task."""
        return await asyncio.sleep(0, result="done")

    ext.tool(
        awork if is_coroutine else work,
        name="work",
        activity=activity.Activity(render=render),
    )
    seen = []

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions":
            return 201, {"id": "agent"}
        if path.endswith("/client-extensions"):
            return 200, {}
        if path.endswith("/turns"):
            return 202, {"turn_id": "turn"}
        if path.endswith("/client-calls"):
            return 200, {
                "calls": []
                if "receipt" in seen
                else [{"id": "call", "name": "work", "args": [], "kwargs": {}}]
            }
        if path.endswith("/call/activity"):
            seen.append(json.loads(body)["headline"])
            return 200, {"is_accepted": True}
        if path.endswith("/call/result"):
            assert json.loads(body) == {"status": "success", "result": "done"}
            seen.append("receipt")
            return 200, {"is_accepted": True}
        if path.endswith("/turns/turn"):
            return 200, {"status": "completed"}
        return 404, {}

    async def exercise(url):
        async with (
            AsyncClient.gateway(url) as client,
            AsyncAgent("/work", client=client, extensions=[ext]) as agent,
        ):
            await agent.run("Run a task")

    with endpoint(respond) as (url, _):
        if is_async:
            asyncio.run(exercise(url))
        else:
            with (
                Client.gateway(url) as client,
                Agent("/work", client=client, extensions=[ext]) as agent,
            ):
                agent.run("Run a task")
    assert seen == ["start", "success", "receipt"]


@dataclass(frozen=True)
class _ToolRow:
    id: str


@dataclass(frozen=True)
class _ToolRows:
    rows: Annotated[list[_ToolRow], types.Items]
    total: int


def _tool_rows() -> _ToolRows:
    """Return two rows."""
    return _ToolRows([_ToolRow("one"), _ToolRow("two")], 2)


def _read_rows(rows: _ToolRows) -> str:
    """Read the nested record as its declared dataclass."""
    assert type(rows) is _ToolRows and type(rows.rows[0]) is _ToolRow
    return rows.rows[-1].id


@pytest.mark.parametrize("transport", ["local", "http", "stdio"])
def test_tool_records_have_the_same_shape_on_each_backend(transport, tmp_path):
    def inspect_rows():
        value = tools.get("rows_source")()
        assert value[0].id == value.rows[0]["id"] == "one"
        assert len(value) == value["total"] == 2
        assert json.loads(json.dumps(value)) == {
            "rows": [{"id": "one"}, {"id": "two"}],
            "total": 2,
        }
        return tools.get("rows_read")(value)

    if transport == "local":
        with testing.LocalBackend() as backend, backend.bind(session_id="agent"):
            backend.add_tool("rows_source", _tool_rows)
            backend.add_tool("rows_read", _read_rows)
            assert inspect_rows() == "two"
        return

    ext = Extension("records", description="Read rows.")
    quiet = activity.Activity(label="Read rows", show_start=False)
    ext.tool(_tool_rows, name="rows_source", activity=quiet)
    ext.tool(_read_rows, name="rows_read", activity=quiet)

    @ext.tool(activity=quiet)
    def inspect_callback() -> str:
        """Check the records that other tools return."""
        return inspect_rows()

    call = {"id": "call", "name": "inspect_callback", "args": [], "kwargs": {}}
    responses = {
        ("GET", "/v1/capabilities"): (200, {"session_create_client_extensions": True}),
        ("POST", "/v1/clients"): (201, {"client_id": "sdk-lease"}),
        ("DELETE", "/v1/clients/sdk-lease"): (200, {"is_released": True}),
        ("POST", "/v1/sessions"): (201, {"id": "agent"}),
        ("PUT", "/v1/sessions/agent/client-extensions"): (200, {}),
        ("DELETE", "/v1/sessions/agent/client-extensions"): (200, {}),
        ("POST", "/v1/sessions/agent/turns"): (202, {"turn_id": "turn"}),
        ("GET", "/v1/sessions/agent/turns/turn"): (200, {"status": "completed"}),
    }
    receipt = {"status": "success", "result": "two"}
    accepted = tmp_path / "receipt.json"

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        path = urlsplit(path).path
        if path.endswith("/client-calls"):
            return 200, {"calls": [] if accepted.exists() else [call]}
        if path.endswith("/call/activity"):
            return 200, {"is_accepted": True}
        if path.endswith("/call/result"):
            accepted.write_bytes(body)
            return 200, {"is_accepted": True}
        return responses.get((method, path), (404, {}))

    if transport == "http":
        with endpoint(respond) as (url, _), Client.gateway(url) as client:
            with Agent(tmp_path, client=client, extensions=[ext]) as agent:
                agent.run("Read rows")
    else:
        protocol = contracts.definition(
            "gateway", "handshake", "properties", "protocol", "const"
        )
        code = dedent(f"""            import base64, json, sys
            from pathlib import Path
            print(json.dumps({{"protocol": {protocol!r}}}), flush=True)
            receipt = Path({str(accepted)!r})
            responses = {responses!r}
            for line in sys.stdin:
                request = json.loads(line)
                route = request["route"].split("?", 1)[0]
                if route.endswith("/client-calls"):
                    status, data = 200, {{"calls": [] if receipt.exists() else [{call!r}]}}
                elif route.endswith("/call/activity"):
                    status, data = 200, {{"is_accepted": True}}
                elif route.endswith("/call/result"):
                    receipt.write_text(json.dumps(request["body"]))
                    status, data = 200, {{"is_accepted": True}}
                else:
                    status, data = responses.get((request["method"], route), (404, {{}}))
                content = base64.b64encode(json.dumps(data).encode()).decode()
                print(json.dumps({{"status": status, "headers": {{}}, "content": content}}), flush=True)
            """)
        with Client.stdio(
            executable=[sys.executable, "-c", code], root=tmp_path
        ) as client:
            with Agent(tmp_path, client=client, extensions=[ext]) as agent:
                agent.run("Read rows")
    assert json.loads(accepted.read_text()) == receipt


def test_cyclic_tool_input_is_rejected_before_calling_the_tool():
    value = []
    value.append(value)
    with testing.LocalBackend() as backend, backend.bind(session_id="agent"):
        backend.add_tool("reject", lambda _: pytest.fail("tool was called"))
        with pytest.raises(ValueError, match="Circular reference detected"):
            tools.get("reject")(value)
