"""Check session creation, listing, and snapshots over HTTP."""

import asyncio
import json
import threading
from urllib.parse import parse_qs, urlsplit

import pytest
from blockether.vis import (
    Agent,
    AsyncAgent,
    AsyncClient,
    Client,
    Extension,
    Session,
    _contracts,
    aio,
    errors,
    types,
)
from blockether.vis.activity import Activity
from jsonschema import validate
from sdk_paths import CONTRACT
from test_client import compatible, endpoint

_SNAPSHOT = b"VISSNAP\0\xff\x04\x00"
_SESSION_PATH = "/v1/sessions"
_SCHEMA = json.loads((CONTRACT / "schema/gateway.json").read_text(encoding="utf-8"))[
    "$defs"
]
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
    "root": "/project",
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


@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
def test_session_create_list_and_export(is_async):
    sdk = AsyncClient if is_async else Client

    def exercise(client):
        if is_async:
            asyncio.run(_aexercise(client))
        else:
            _exercise(client)

    with endpoint(_respond) as (url, _):
        exercise(sdk.gateway(url))


def _older_gateway(method, path, body):
    if path == _SESSION_PATH and method == "POST":
        options = json.loads(body)
        assert "client_extensions" not in options
        return 201, {"id": "plain-session"}
    result = compatible(method, path, body)
    if result is not None and path == "/v1/capabilities":
        result[1].pop("session_create_client_extensions", None)
    return result or (404, {})


@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
def test_older_gateway_refuses_client_extensions_before_posting_a_session(
    is_async, tmp_path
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

    with endpoint(_older_gateway) as (url, calls):
        run(sdk.gateway(url))
    assert [
        path for method, path, *_ in calls if method == "POST" and path == _SESSION_PATH
    ] == [_SESSION_PATH]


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
        if method == "POST" and path == f"{_SESSION_PATH}/one/turns":
            return 202, {"turn_id": "turn", "status": "queued", "seq": 0}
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


@pytest.mark.parametrize("operation", ["read", "list", "events", "wait"])
@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
def test_session_requests_deliver_agent_callbacks(operation, is_async, tmp_path):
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
    with endpoint(_callback_responder(operation)) as (url, _):
        run(sdk.gateway(url))
    assert calls == [caller]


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
