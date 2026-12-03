"""Check session creation, listing, and snapshots on both script transports."""

import asyncio
import base64
import hashlib
import io
import json
import subprocess
import sys
import threading
from pathlib import Path
from urllib.parse import parse_qs, urlsplit

import pytest
from blockether.vis import (
    Agent,
    AsyncAgent,
    AsyncClient,
    Client,
    Extension,
    Session,
    View,
    _contracts,
    aio,
    errors,
    types,
    ui,
)
from blockether.vis.activity import Activity
from jsonschema import validate
from test_client import compatible, endpoint

_SNAPSHOT = b"VISSNAP\0\xff\x04\x00"
_SESSION_PATH = "/v1/sessions"
_SCHEMA = json.loads(
    (
        Path(__file__).resolve().parents[2]
        / "vis-contract/resources/vis-contract/schema/gateway.json"
    ).read_text()
)["$defs"]
_TURN = {
    "turn_id": "turn",
    "session_id": "one",
    "status": "completed",
    "request_kind": "prompt",
    "created_at": 1,
    "content": [
        {"type": "conversation", "phase": "progress", "text": "Not an answer"},
        {"type": "conversation", "phase": "answer", "text": "First paragraph"},
        {"type": "conversation", "phase": "answer", "text": "Second paragraph"},
    ],
}
_CREATE_OPTIONS = {
    "root": "/workspace",
    "title": "Session name",
    "idempotency_key": "retry-key",
    "is_child": False,
}


def _respond(method, path, body):
    target = urlsplit(path)
    query = parse_qs(target.query.lower())
    if method == "POST" and target.path == _SESSION_PATH:
        options = json.loads(body)
        if options == {"model": "large"}:
            with pytest.raises(ValueError):
                _contracts.validate("gateway", "session_create_request", options)
            return 400, {"error": {"type": "invalid-request"}}
        _contracts.validate("gateway", "session_create_request", options)
        if options == {"is_child": True}:
            return 400, {"error": {"type": "invalid-request"}}
        assert options == _CREATE_OPTIONS
        return 201, {"id": "one"}
    if method == "PATCH" and target.path == f"{_SESSION_PATH}/one/model":
        options = json.loads(body)
        assert options == {"provider": "local", "model": 7}
        return 400, {"error": {"type": "invalid-request"}}
    if method == "GET" and target.path == _SESSION_PATH:
        rows = [{"id": "empty"}] if query.get("include_empty") == ["true"] else []
        return 200, {"sessions": rows}
    if method == "GET" and target.path == f"{_SESSION_PATH}/one/turns/turn":
        validate(_TURN, {**_SCHEMA["turn"], "$defs": _SCHEMA})
        return 200, _TURN
    if method == "GET" and target.path == f"{_SESSION_PATH}/one/snapshot":
        return 200, _SNAPSHOT, "application/octet-stream"
    return compatible(method, path, body)


def _stdio(responder) -> None:
    handshake = _SCHEMA["handshake"]["properties"]
    print(json.dumps({"protocol": handshake["protocol"]["const"]}), flush=True)
    for line in sys.stdin:
        frame = json.loads(line)
        path = frame["route"]
        if frame.get("query"):
            path += "?" + frame["query"]
        status, value, *media = responder(
            frame["method"], path, json.dumps(frame.get("body")).encode()
        )
        headers = {"content-type": media[0]} if media else {}
        data = value if isinstance(value, bytes) else json.dumps(value).encode()
        content = base64.b64encode(data).decode()
        print(
            json.dumps({"status": status, "headers": headers, "content": content}),
            flush=True,
        )


def _exercise(client):
    with client:
        with pytest.raises(errors.GatewayError, match="invalid-request"):
            Session.create(is_child=True)
        with pytest.raises(errors.GatewayError, match="invalid-request"):
            Session.create(model="large")
        session = Session.create(**_CREATE_OPTIONS)
        with pytest.raises(errors.GatewayError, match="invalid-request"):
            session.select_model("local", 7)
        page = Session.list(include_empty=True)
        assert [row.id for row in page["sessions"]] == ["empty"]
        assert Session.list()["sessions"] == []
        assert session.export() == _SNAPSHOT
        turn = session.turn("turn")
        assert turn == _TURN
        assert types.final_answer(turn) == "First paragraph\n\nSecond paragraph"


async def _aexercise(client):
    async with client:
        with pytest.raises(errors.GatewayError, match="invalid-request"):
            await aio.Session.create(is_child=True)
        with pytest.raises(errors.GatewayError, match="invalid-request"):
            await aio.Session.create(model="large")
        session = await aio.Session.create(**_CREATE_OPTIONS)
        with pytest.raises(errors.GatewayError, match="invalid-request"):
            await session.select_model("local", 7)
        page = await aio.Session.list(include_empty=True)
        assert [row.id for row in page["sessions"]] == ["empty"]
        assert (await aio.Session.list())["sessions"] == []
        assert await session.export() == _SNAPSHOT
        turn = await session.turn("turn")
        assert turn == _TURN
        assert types.final_answer(turn) == "First paragraph\n\nSecond paragraph"


@pytest.mark.parametrize("transport", ["http", "stdio"])
@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
def test_session_create_list_and_export(transport, is_async, tmp_path):
    sdk = AsyncClient if is_async else Client

    def exercise(client):
        if is_async:
            asyncio.run(_aexercise(client))
        else:
            _exercise(client)

    if transport == "http":
        with endpoint(_respond) as (url, _):
            exercise(sdk.gateway(url))
    else:
        exercise(sdk.stdio(executable=[sys.executable, __file__], root=tmp_path))


def _older_gateway(method, path, body):
    if path == _SESSION_PATH and method == "POST":
        options = json.loads(body)
        assert "client_extensions" not in options
        return 201, {"id": "plain-session"}
    result = compatible(method, path, body)
    if result is not None and path == "/v1/capabilities":
        result[1].pop("session_create_client_extensions", None)
    return result or (404, {})


@pytest.mark.parametrize("transport", ["http", "stdio"])
@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
def test_older_gateway_refuses_client_extensions_before_posting_a_session(
    transport, is_async, tmp_path
):
    extension = Extension("application", description="Read the application state.")

    @extension.tool(activity=Activity(label="Read state"))
    def remember():
        """Remember a value."""

    def exercise(client):
        with client:
            with pytest.raises(
                errors.NotSupported, match="client extensions on session creation"
            ):
                with Agent(tmp_path, client=client, extensions=[extension]):
                    pytest.fail("The old gateway ignored the manifest")
            with Agent(tmp_path, client=client) as agent:
                assert agent.session.id == "plain-session"

    async def aexercise(client):
        async with client:
            with pytest.raises(
                errors.NotSupported, match="client extensions on session creation"
            ):
                async with AsyncAgent(tmp_path, client=client, extensions=[extension]):
                    pytest.fail("The old gateway ignored the manifest")
            async with AsyncAgent(tmp_path, client=client) as agent:
                assert (await agent.session).id == "plain-session"

    sdk = AsyncClient if is_async else Client

    def run(client):
        if is_async:
            asyncio.run(aexercise(client))
        else:
            exercise(client)

    if transport == "http":
        with endpoint(_older_gateway) as (url, calls):
            run(sdk.gateway(url))
        assert [
            path
            for method, path, *_ in calls
            if method == "POST" and path == _SESSION_PATH
        ] == [_SESSION_PATH]
    else:
        executable = [sys.executable, __file__, "older"]
        run(sdk.stdio(executable=executable, root=tmp_path))


def _callback_responder(operation):
    pending = operation not in {"events", "wait"}
    polls = 0

    def respond(method, path, body):
        nonlocal pending, polls
        if (answer := compatible(method, path, body)) is not None:
            return answer
        if method == "POST" and path == _SESSION_PATH:
            return 201, {"id": "one"}
        if operation == "view":
            view_path = f"{_SESSION_PATH}/one/views/live"
            if method == "POST" and path == view_path:
                return 200, {
                    "view_id": "view",
                    "view": json.loads(body),
                    "is_open": True,
                }
            if urlsplit(path).path == f"{view_path}/view/events":
                event = {
                    "type": "select",
                    "seq": 1,
                    "at": 13,
                    "node_id": "jobs",
                    "item_ids": ["build"],
                }
                return 200, {"events": [event], "cursor": 1, "is_open": False}
        if path == f"{_SESSION_PATH}/one/seq":
            return 200, {"seq": 0}
        if method == "POST" and path == f"{_SESSION_PATH}/one/turns":
            return 202, {"turn_id": "turn", "status": "queued"}
        if path == f"{_SESSION_PATH}/one/turns/turn":
            polls += 1
            if polls == 1:
                pending = True
            return 200, {
                "turn_id": "turn",
                "status": "running" if pending else "completed",
            }
        if urlsplit(path).path == f"{_SESSION_PATH}/one/events-since":
            polls += 1
            if polls == 1:
                pending = True
            events = []
            if not pending:
                events.append(
                    {
                        "type": "turn.completed",
                        "session_id": "one",
                        "turn_id": "turn",
                        "seq": 1,
                    }
                )
            return 200, {"events": events, "cursor": len(events)}
        if path == f"{_SESSION_PATH}/one/client-extensions":
            return 200, {}
        if path == f"{_SESSION_PATH}/one/client-calls":
            calls = [{"id": "call", "name": "remember", "args": [], "kwargs": {}}]
            return 200, {"calls": calls if pending else []}
        if path == f"{_SESSION_PATH}/one/client-calls/call/result":
            assert json.loads(body) == {"status": "success", "result": "ready"}
            pending = False
            return 200, {}
        if method == "GET" and path in {_SESSION_PATH, f"{_SESSION_PATH}/one"}:
            if path == _SESSION_PATH:
                return 200, {"sessions": [{"id": "pending" if pending else "ready"}]}
            return 200, {"id": "one", "title": "Pending" if pending else "Ready"}
        return 404, {"error": {"type": "not_found"}}

    return respond


@pytest.mark.parametrize("transport", ["http", "stdio"])
@pytest.mark.parametrize("operation", ["read", "list", "events", "wait"])
@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
def test_session_requests_deliver_agent_callbacks(
    transport, operation, is_async, tmp_path
):
    caller = threading.get_ident()
    calls = []
    extension = Extension("application", description="Read the application state.")

    @extension.tool(activity=Activity(label="Read state", show_start=False))
    async def remember() -> str:
        """Return the application state."""
        calls.append(threading.get_ident())
        return "ready"

    def exercise(client):
        with client:
            with Agent(tmp_path, client=client, extensions=[extension]) as agent:
                stream = agent.session.events(idle_timeout=1)
                if operation == "events":
                    assert next(stream).type == "turn.completed"
                elif operation == "wait":
                    turn = agent.send("Remember the application state")
                    assert turn.wait(timeout=1)["status"] == "completed"
                elif operation == "read":
                    assert agent.session.read().title == "Ready"
                else:
                    assert Session.list()["sessions"][0].id == "ready"
            assert next(stream, None) is None

    async def aexercise(client):
        async with client:
            async with AsyncAgent(
                tmp_path, client=client, extensions=[extension]
            ) as agent:
                session = await agent.session
                stream = session.events(idle_timeout=1)
                if operation == "events":
                    assert (await anext(stream)).type == "turn.completed"
                elif operation == "wait":
                    turn = await agent.send("Remember the application state")
                    assert (await turn.wait(timeout=1))["status"] == "completed"
                elif operation == "read":
                    assert (await session.read()).title == "Ready"
                else:
                    assert (await aio.Session.list())["sessions"][0].id == "ready"
            assert await anext(stream, None) is None

    def run(client):
        if is_async:
            asyncio.run(aexercise(client))
        else:
            exercise(client)

    sdk = AsyncClient if is_async else Client
    if transport == "http":
        with endpoint(_callback_responder(operation)) as (url, _):
            run(sdk.gateway(url))
    else:
        executable = [sys.executable, __file__, "callbacks", operation]
        run(sdk.stdio(executable=executable, root=tmp_path))
    assert calls == [caller]


def test_sync_stdio_view_watches_while_agent_owns_callbacks(tmp_path):
    delivered = threading.Event()
    extension = Extension("application", description="Read the application state.")

    @extension.tool(activity=Activity(label="Read state"))
    def remember() -> str:
        """Return the application state."""
        return "ready"

    executable = [sys.executable, __file__, "callbacks", "view"]
    with Client.stdio(executable=executable, root=tmp_path) as client:
        with Agent(tmp_path, client=client, extensions=[extension]) as agent:
            with client.bind(session=agent.session.id):
                View.open(
                    "Jobs",
                    ui.table("jobs", columns=[ui.table.column("name", "Name")]),
                    on_event=lambda event: delivered.set(),
                )
                assert delivered.wait(2)


def test_async_stdio_refuses_callback_on_another_thread(tmp_path):
    calls = []
    extension = Extension("application", description="Read the application state.")

    @extension.tool(activity=Activity(label="Read state"))
    async def remember() -> str:
        """Return the application state."""
        calls.append(threading.get_ident())
        return "ready"

    async def exercise():
        executable = [sys.executable, __file__, "callbacks", "read"]
        async with AsyncClient.stdio(executable=executable, root=tmp_path) as client:
            async with AsyncAgent(
                tmp_path, client=client, extensions=[extension]
            ) as agent:
                session = await agent.session

                def read_elsewhere():
                    return asyncio.run(session.read())

                with pytest.raises(RuntimeError, match="calling thread"):
                    await asyncio.to_thread(read_elsewhere)
                assert calls == []
                assert (await session.read()).title == "Ready"
                assert calls == [threading.get_ident()]

    asyncio.run(exercise())


def test_final_answer_without_answer():
    assert types.final_answer({"content": _TURN["content"][:1]}) is None
    assert (
        types.final_answer({"content": [{"type": "prose", "markdown": "Old format"}]})
        == "Old format"
    )


@pytest.mark.parametrize(
    ("turn", "expected"),
    [
        (
            {
                "content": [
                    {"type": "prose", "markdown": "Early."},
                    {"type": "code", "code": "print(1)"},
                    {"type": "prose", "markdown": "Final."},
                ]
            },
            "Final.",
        ),
        ({"content": [{"type": "prose", "markdown": " "}]}, None),
        ({"content": [{"type": "code", "code": "print(1)"}]}, None),
        ({"status": "failed"}, None),
    ],
    ids=["last-prose", "blank-prose", "code-only", "failed-without-content"],
)
def test_final_answer_reads_legacy_prose(turn, expected):
    assert types.final_answer(turn) == expected


@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
def test_null_raw_query_is_omitted(is_async):
    def respond(method, path, body):
        if path == "/v1/sessions":
            return 200, {"sessions": []}
        return compatible(method, path, body)

    async def aexercise(client):
        assert await client.routes.get_sessions(query=None) == {"sessions": []}
        assert await client.routes.get_capabilities(query=None)
        await client.close()

    with endpoint(respond) as (url, calls):
        if is_async:
            asyncio.run(aexercise(AsyncClient.gateway(url)))
        else:
            with Client.gateway(url) as client:
                assert client.routes.get_sessions(query=None) == {"sessions": []}
                assert client.routes.get_capabilities(query=None)
        assert any(path == "/v1/sessions" for _, path, *_ in calls)


@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
def test_post_decision_model_streams_content(is_async):
    payload = b"archive" * 40000
    digest = hashlib.sha256(payload).hexdigest()
    model = {"model_ref": "test@bundle"}
    validate(model, _SCHEMA["decision_model"])
    reads = []

    class Source(io.BytesIO):
        def read(self, size=-1):
            assert 0 < size < len(payload)
            reads.append(size)
            return super().read(size)

    def respond(method, path, body):
        if path == "/v1/decisions/models":
            return 201, model
        return compatible(method, path, body)

    async def aexercise(url):
        async with AsyncClient.gateway(url) as client:
            with pytest.raises(ValueError, match="bounded stream"):
                await client.routes.post_decision_model(
                    content=Source(payload), sha256=digest, length=0
                )
            return await client.routes.post_decision_model(
                content=Source(payload), sha256=digest, length=len(payload)
            )

    with endpoint(respond) as (url, calls):
        if is_async:
            assert asyncio.run(aexercise(url)) == model
        else:
            with Client.gateway(url) as client:
                with pytest.raises(ValueError, match="bounded stream"):
                    client.routes.post_decision_model(
                        content=Source(payload), sha256=digest, length=0
                    )
                assert (
                    client.routes.post_decision_model(
                        content=Source(payload), sha256=digest, length=len(payload)
                    )
                    == model
                )
        [(method, _, headers, body)] = [
            call for call in calls if call[1] == "/v1/decisions/models"
        ]
    assert method == "POST"
    assert body == payload
    assert "Content-Length" not in headers
    assert headers["Transfer-Encoding"] == "chunked"
    assert headers["X-Content-SHA256"] == digest
    assert len(reads) > 2


@pytest.mark.parametrize("client_name", ["Client", "AsyncClient"])
def test_cold_stdio_does_not_load_legacy_client(client_name, tmp_path):
    source = """import asyncio
import sys

import blockether.vis

client_type = getattr(blockether.vis, sys.argv[1])
options = {"executable": [sys.executable, sys.argv[2]], "root": sys.argv[3]}

async def connect():
    async with client_type.stdio(**options):
        assert await blockether.vis.aio.Session.list() == {"sessions": []}

if client_type is blockether.vis.AsyncClient:
    asyncio.run(connect())
else:
    with client_type.stdio(**options):
        assert blockether.vis.Session.list() == {"sessions": []}

assert "blockether.vis._outside" not in sys.modules
"""
    result = subprocess.run(
        [sys.executable, "-c", source, client_name, __file__, str(tmp_path)],
        capture_output=True,
        text=True,
        timeout=20,
        check=False,
    )
    assert result.returncode == 0, result.stderr


if __name__ == "__main__":
    if "older" in sys.argv:
        _stdio(_older_gateway)
    else:
        _stdio(
            _callback_responder(sys.argv[2]) if "callbacks" in sys.argv else _respond
        )
