"""Agent callback ownership through the public SDK and real loopback HTTP."""

import gc
import json
import threading
import weakref
from urllib.parse import unquote, urlsplit

import pytest
from blockether.vis import Agent, Client, Extension, contracts, errors
from blockether.vis.activity import Activity
from test_client import compatible, endpoint


def declaration(fn, name="application"):
    ext = Extension(name, description="Application-owned callbacks.", alias=name)
    ext.tool(fn, activity=Activity(label="Read state", show_start=False))
    return ext


@pytest.fixture
def gateway(request):
    state = {
        "owner_wait": getattr(request, "param", False),
        "turn_reads": 0,
        "hold_reads": 0,
        "owner_timeouts": 0,
        "callback_on_submit": False,
        "sessions": [],
        "manifests": {},
        "pending": {},
        "results": {},
        "result_bytes": {},
        "activity": {},
        "values": {},
        "reject": False,
        "reject_results": False,
        "reject_large_once": False,
        "busy": 0,
    }

    def validate_manifest(manifest):
        try:
            contracts.validate("gateway", manifest, definition="client_extensions")
        except ValueError as error:
            return 400, {
                "error": {
                    "type": "invalid_client_extension",
                    "message": str(error),
                }
            }
        specs = manifest["extensions"]
        if any(
            len({item[key] for item in specs}) != len(specs)
            for key in ("name", "alias")
        ):
            return 409, {
                "error": {
                    "type": "client_extension_conflict",
                    "message": "Extension or symbol name already exists",
                }
            }

    def respond(method, path, body):
        if result := compatible(method, path, body):
            if path == "/v1/capabilities" and state["owner_wait"]:
                result[1]["owner_turn_wait"] = True
            return result
        parts = [unquote(part) for part in urlsplit(path).path.split("/")]
        if parts[2] == "state":
            key = tuple(parts[3:])
            values = state["values"]
            if method == "PUT":
                values[key] = json.loads(body)["value"]
            return 200, {"found": key in values, "value": values.get(key)}
        if path == "/v1/sessions" and method == "POST":
            options = json.loads(body)
            if ("provider" in options) != ("model" in options):
                return 400, {
                    "error": {
                        "type": "invalid-request",
                        "message": "provider and model must be given together",
                    }
                }
            sid = f"session {len(state['sessions']) + 1}"
            if "client_extensions" in options:
                manifest = options["client_extensions"]
                if error := validate_manifest(manifest):
                    return error
                state["manifests"][sid] = manifest["extensions"]
            state["sessions"].append(sid)
            return 201, {"id": sid}
        sid = parts[3]
        suffix = parts[4:]
        if suffix == ["client-extensions"]:
            if method == "PUT":
                if state["busy"]:
                    state["busy"] -= 1
                    return 409, {
                        "error": {"type": "client_extension_busy", "message": "Busy"}
                    }
                if state["reject"]:
                    return 409, {
                        "error": {"type": "collision", "message": "Rejected append"}
                    }
                manifest = json.loads(body)
                if error := validate_manifest(manifest):
                    return error
                state["manifests"][sid] = manifest["extensions"]
                return 200, {"is_registered": True}
            state["manifests"].pop(sid, None)
            return 200, {"is_removed": True}
        if suffix == ["client-calls"]:
            return 200, {"calls": state["pending"].get(sid, [])}
        if len(suffix) == 3 and suffix[0] == "client-calls":
            if suffix[2] == "activity":
                state["activity"].setdefault(sid, []).append(json.loads(body))
            if suffix[2] == "result":
                if state["reject_large_once"]:
                    state["reject_large_once"] = False
                    return 413, {
                        "error": {
                            "type": "client_call_result_limit",
                            "message": "Too large",
                        }
                    }
                if state["reject_results"]:
                    return 503, {"error": {"type": "unavailable", "message": "Retry"}}
                state["result_bytes"].setdefault(sid, []).append(body)
                state["results"].setdefault(sid, []).append(json.loads(body))
                state["pending"][sid] = []
            return 200, {"is_accepted": True}
        if suffix == ["seq"]:
            return 200, {"seq": 0}
        if suffix == ["turns"]:
            if state["callback_on_submit"]:
                queue(state, sid)
            return 202, {"turn_id": "turn-one", "status": "queued"}
        if suffix == ["turns", "turn-one"]:
            pending = state["pending"].get(sid, [])
            query = urlsplit(path).query
            if query.startswith("owner_wait_ms="):
                assert state["owner_wait"]
                contracts.validate(
                    "gateway", int(query.split("=")[1]), definition="owner_turn_wait_ms"
                )
                if state["owner_timeouts"]:
                    state["owner_timeouts"] -= 1
                    return 204, b""
                if pending:
                    batch = {"calls": pending}
                    contracts.validate("gateway", batch, definition="client_calls")
                    return 202, batch
                status = "completed"
            else:
                state["turn_reads"] += 1
                status = (
                    "running"
                    if pending or state["turn_reads"] <= state["hold_reads"]
                    else "completed"
                )
            return 200, {"turn_id": "turn-one", "status": status, "content": []}
        if not suffix:
            return 200, {"id": sid, "title": "Application"}
        return 404, {"error": {"type": "not_found", "message": path}}

    state["response_bytes"] = []

    def measure(*args):
        status, value = respond(*args)
        state["response_bytes"].append(
            len(value) if isinstance(value, bytes) else len(json.dumps(value).encode())
        )
        return status, value

    with endpoint(measure) as (url, calls), Client.gateway(url) as client:
        state["url"] = url
        yield client, state, calls


def queue(state, sid, name="remember", value="Ada"):
    state["pending"][sid] = [
        {"id": "call /one", "name": name, "args": [value], "kwargs": {}}
    ]


@pytest.mark.parametrize(
    "gateway, requests, answer_bytes",
    [(False, 106, 3884), (True, 8, 381)],
    indirect=["gateway"],
)
def test_owner_wait_request_and_body_counts(
    gateway, requests, answer_bytes, monkeypatch
):
    # Keep the fixture's 50 legacy reads without a five-second test delay.
    from types import SimpleNamespace

    from blockether.vis._backend import _routes

    monkeypatch.setattr(
        _routes,
        "time",
        SimpleNamespace(sleep=lambda _: None, monotonic=_routes.time.monotonic),
    )
    client, state, calls = gateway
    state["hold_reads"] = 49
    state["callback_on_submit"] = True
    owner = threading.get_ident()
    seen = []

    def remember(value: str) -> str:
        """Record the callback thread."""
        seen.append((value, threading.get_ident()))
        return value.upper()

    with Agent("/work", client=client, extensions=[declaration(remember)]) as agent:
        assert agent.run("Remember Ada")["status"] == "completed"
        assert seen == [("Ada", owner)]
        assert state["turn_reads"] == (0 if state["owner_wait"] else 50)
        assert len(calls) == requests
        assert sum(state["response_bytes"]) == answer_bytes


@pytest.mark.parametrize("gateway", [True], indirect=True)
def test_session_read_still_services_callbacks_with_an_unrelated_wait_query(gateway):
    client, state, _ = gateway
    seen = []

    def remember(value: str) -> str:
        """Record the callback value."""
        seen.append(value)
        return value

    with Agent("/work", client=client, extensions=[declaration(remember)]) as agent:
        sid = agent.session.id
        queue(state, sid)
        assert client.routes.get_session(sid, query={"owner_wait_ms": 0})["id"] == sid
        assert seen == ["Ada"]


@pytest.mark.parametrize("gateway", [True], indirect=True)
def test_public_turn_route_decodes_owner_wait_responses(gateway):
    client, state, _ = gateway
    sid = "session 1"
    query = {"owner_wait_ms": 0}
    state["owner_timeouts"] = 1
    assert client.routes.get_session_turn(sid, "turn-one", query=query) is None
    queue(state, sid)
    batch = client.routes.get_session_turn(sid, "turn-one", query=query)
    contracts.validate("gateway", batch, definition="client_calls")
    assert batch == {"calls": state["pending"][sid]}
    state["pending"][sid] = []
    assert (
        client.routes.get_session_turn(sid, "turn-one", query=query)["status"]
        == "completed"
    )


@pytest.mark.parametrize("gateway", [True], indirect=True)
def test_async_owner_wait_services_callbacks_after_a_timeout(gateway):
    import asyncio

    from blockether.vis import aio

    _, state, calls = gateway
    state["owner_timeouts"] = 1
    state["callback_on_submit"] = True
    owner = threading.get_ident()
    seen = []

    async def remember(value: str) -> str:
        """Record the callback thread."""
        seen.append((value, threading.get_ident()))
        return value.upper()

    async def run():
        before = len(calls)
        async with aio.Client.gateway(state["url"]) as client:
            async with aio.Agent(
                "/work", client=client, extensions=[declaration(remember)]
            ) as agent:
                assert (await agent.run("Remember Ada"))["status"] == "completed"
                assert seen == [("Ada", owner)]
                assert sum("owner_wait_ms=" in path for _, path, *_ in calls) == 3
                assert (
                    sum(path == "/v1/capabilities" for _, path, *_ in calls[before:])
                    == 1
                )

    asyncio.run(run())


@pytest.mark.parametrize("pump", ["wait", "read"])
def test_constructor_extensions_pump_on_calling_thread_and_use_lease(gateway, pump):
    client, state, calls = gateway
    seen = []
    owner = threading.get_ident()

    def remember(value: str) -> str:
        """Remember a value in the calling application."""
        seen.append((value, threading.get_ident()))
        return value.upper()

    with Agent("/work", client=client, extensions=[declaration(remember)]) as agent:
        sid = agent.session.id
        contracts.validate(
            "gateway",
            {"extensions": state["manifests"][sid]},
            definition="client_extensions",
        )
        queue(state, sid)
        turn = agent.send("Remember Ada")
        if pump == "wait":
            assert turn.wait(timeout=1)["status"] == "completed"
        else:
            assert agent.session.read().id == sid
        assert seen == [("Ada", owner)]
        assert state["results"][sid] == [{"status": "success", "result": "ADA"}]
        callback_calls = [call for call in calls if "client-" in call[1]]
        assert sum(path == "/v1/capabilities" for _, path, *_ in calls) == 1
        assert any(
            "session%201/client-calls/call%20%2Fone/result" in call[1]
            for call in callback_calls
        )
        for call in callback_calls:
            headers = {key.lower(): value for key, value in call[2].items()}
            assert headers["x-vis-client-id"] == "sdk-lease"
    assert sid not in state["manifests"]
    assert not any(
        method == "DELETE" and path == "/v1/clients/sdk-lease"
        for method, path, *_ in calls
    )


def test_callback_receipt_encodes_once_and_requests_resolve_once(gateway, monkeypatch):
    from blockether.vis._backend import _callbacks
    from blockether.vis._backend import gateway as transport

    client, state, calls = gateway
    counts = {"encodes": 0, "resolves": 0}
    encode = _callbacks.compact_json_bytes
    resolve = transport.resolve

    def count_encode(value):
        if isinstance(value, dict) and value.get("status") == "success":
            counts["encodes"] += 1
        return encode(value)

    def count_resolve(*args, **kwargs):
        counts["resolves"] += 1
        return resolve(*args, **kwargs)

    monkeypatch.setattr(transport, "compact_json_bytes", count_encode)
    monkeypatch.setattr(_callbacks, "compact_json_bytes", count_encode)
    monkeypatch.setattr(transport, "resolve", count_resolve)

    def remember(value: str) -> str:
        """Return the input unchanged."""
        return value

    with Agent("/work", client=client, extensions=[declaration(remember)]) as agent:
        sid = agent.session.id
        queue(state, sid)
        before, resolved = len(calls), counts["resolves"]
        agent.session.read()
        assert len(calls) - before == counts["resolves"] - resolved == 3
        assert counts["encodes"] == 1
        assert state["result_bytes"][sid] == [b'{"result":"Ada","status":"success"}']


def test_callback_result_limit_counts_utf8_bytes_not_escaped_text(gateway):
    client, state, _ = gateway
    text = "é" * 200_000

    def remember(value: str) -> str:
        """Return a result with multibyte text."""
        return text

    with Agent("/work", client=client, extensions=[declaration(remember)]) as agent:
        sid = agent.session.id
        queue(state, sid)
        agent.send("Remember Ada").wait(timeout=1)
        assert state["results"][sid] == [{"status": "success", "result": text}]


@pytest.mark.parametrize("extra", [0, 1])
def test_callback_result_posts_the_same_bytes_checked_at_the_limit(
    gateway, extra, monkeypatch
):
    from types import SimpleNamespace

    from blockether.vis import _contracts
    from blockether.vis._backend._process import _Reply
    from blockether.vis._backend.stdio import StdioBackend

    client, state, _ = gateway
    limit = _contracts.definition("gateway", "client_call_result")["x-vis-max-bytes"]
    # Python and the JVM spell these floats differently. The HTTP entity and
    # stdio frame must preserve the spelling the SDK checked.
    raw = b'{"result":{"numbers":[' + b"1e-06," * 159_999 + b'1e-06],"pad":"'
    tail = b'"},"status":"success"}'
    expected = raw + b"x" * (limit - len(raw) - len(tail) + extra) + tail
    result = json.loads(expected)["result"]

    def remember(value: str) -> dict[str, object]:
        """Return a numeric callback result at the wire limit."""
        return result

    with Agent("/work", client=client, extensions=[declaration(remember)]) as agent:
        sid = agent.session.id
        queue(state, sid)
        agent.send("Remember Ada").wait(timeout=1)
        [actual] = state["result_bytes"][sid]
        if extra:
            assert json.loads(actual)["status"] == "failure"
        else:
            assert actual == expected
            backend = StdioBackend(name="test")
            engine = backend._engine
            monkeypatch.setattr(engine, "_process", SimpleNamespace(stdin=object()))
            monkeypatch.setattr(engine, "connect", lambda: None)
            frames = []

            def capture(data, deadline):
                frames.append(json.loads(data))
                return _Reply(200, b"{}", {})

            monkeypatch.setattr(engine, "_exchange_frame", capture)
            backend._exchange_raw(
                "POST",
                "/v1/sessions/:sid/client-calls/:call_id/result",
                path={"sid": sid, "call_id": "id"},
                body=actual,
            )
            assert frames[0]["body_json"] == actual.decode("utf-8")


def test_legacy_gateway_size_refusal_settles_without_running_callback_again(gateway):
    client, state, _ = gateway
    seen = []

    def remember(value: str) -> str:
        """Return the input once."""
        seen.append(value)
        return value

    with Agent("/work", client=client, extensions=[declaration(remember)]) as agent:
        sid = agent.session.id
        state["reject_large_once"] = True
        queue(state, sid)
        assert agent.send("Remember Ada").wait(timeout=1)["status"] == "completed"
        queue(state, sid)
        agent.session.read()
        assert seen == ["Ada"]
        assert len(state["results"][sid]) == 2
        assert state["results"][sid][0] == state["results"][sid][1]
        assert state["results"][sid][0]["error"]["type"] == "client_call_result_limit"


def test_callback_result_limit_does_not_apply_to_manifests_or_arguments(monkeypatch):
    from blockether.vis._backend import _callbacks

    monkeypatch.setattr(_callbacks, "_MAX_BYTES", 128)

    def remember(value: str) -> str:
        """Accept a large input and return a small result."""
        return value[0]

    client = _callbacks.ClientExtensions([declaration(remember)])
    call = {"id": "call", "name": "remember", "args": ["x" * 1024], "kwargs": {}}
    first = client.dispatch(call)
    assert json.loads(first) == {"status": "success", "result": "x"}
    assert client.dispatch(call) is first


@pytest.mark.parametrize("inside_context", [False, True])
def test_register_extensions_at_construction_and_update_the_live_manifest(
    gateway, inside_context
):
    client, state, _ = gateway

    def remember(value: str) -> str:
        """Return a supplied value."""
        return value

    def another(value: str) -> str:
        """Return a supplied value in upper case."""
        return value.upper()

    agent = Agent(
        "/work",
        client=client,
        extensions=[declaration(remember), declaration(another, "another")],
    )
    try:
        if inside_context:
            agent.__enter__()
        sid = agent.session.id
        manifest = state["manifests"][sid]
        assert [item["name"] for item in manifest] == ["application", "another"]
        client.routes.put_session_client_extensions(
            sid, body={"extensions": manifest[:1]}
        )
        agent.send("Start")
        # #488: an idle session accepts an updated manifest after its first request.
        client.routes.put_session_client_extensions(sid, body={"extensions": manifest})
        assert [item["name"] for item in state["manifests"][sid]] == [
            "application",
            "another",
        ]
        queue(state, sid, name="another")
        agent.session.read()
        assert state["results"][sid] == [{"status": "success", "result": "ADA"}]
    finally:
        agent.close()


def test_busy_session_refuses_a_manifest_update(gateway):
    client, state, calls = gateway

    def remember(value: str) -> str:
        """Return a supplied value."""
        return value

    with Agent("/work", client=client, extensions=[declaration(remember)]) as agent:
        sid = agent.session.id
        original = state["manifests"][sid]
        state["busy"] = 1
        candidate = [{**original[0], "prompt": "Use the new prompt."}]
        with pytest.raises(errors.GatewayError) as busy:
            client.routes.put_session_client_extensions(
                sid, body={"extensions": candidate}
            )
        assert (busy.value.status, busy.value.code) == (409, "client_extension_busy")
        assert state["manifests"][sid] == original
        assert len([call for call in calls if call[0] == "PUT"]) == 1


def test_update_extension_prompt_keeps_symbols_and_callbacks(gateway):
    client, state, _ = gateway

    def remember(value: str) -> str:
        """Return a supplied value."""
        return value

    with Agent("/work", client=client, extensions=[declaration(remember)]) as agent:
        sid = agent.session.id
        before = state["manifests"][sid][0]
        agent.send("Start")
        for manifest in ({**before, "prompt": "Use fresh data."}, before):
            client.routes.put_session_client_extensions(
                sid, body={"extensions": [manifest]}
            )
            assert state["manifests"][sid] == [manifest]
        queue(state, sid)
        agent.session.read()
        assert state["results"][sid] == [{"status": "success", "result": "Ada"}]


def test_agent_model_pins_the_conversation(gateway):
    client, _, calls = gateway
    with Agent("/work", client=client, provider="local", model="m1") as agent:
        _ = agent.session
    body = next(json.loads(c[3]) for c in calls if c[:2] == ("POST", "/v1/sessions"))
    assert (body["provider"], body["model"]) == ("local", "m1")
    with pytest.raises(errors.GatewayError, match="invalid-request"):
        with Agent("/work", client=client, model="m1"):
            pytest.fail("The gateway accepted half a model selection")
    body = json.loads([c[3] for c in calls if c[:2] == ("POST", "/v1/sessions")][-1])
    assert body["model"] == "m1" and "provider" not in body


def test_shared_layer_agents_isolate_callbacks_and_close_releases_references(gateway):
    client, state, _ = gateway
    seen = []

    def make_extension(label):
        def remember(value: str) -> str:
            """Remember a value in the owning application's list."""
            seen.append((label, value))
            return label

        return declaration(remember), weakref.ref(remember)

    first_extension, first_ref = make_extension("first")
    second_extension, _ = make_extension("second")
    first = Agent("/work", client=client, extensions=[first_extension])
    second = Agent("/work", client=client, extensions=[second_extension])
    del first_extension, second_extension
    try:
        first_sid, second_sid = first.session.id, second.session.id
        first_stream = first.session.events()
        second_stream = second.session.events()
        queue(state, first_sid)
        queue(state, second_sid)
        first.session.read()
        assert seen == [("first", "Ada")]
        first.close()
        gc.collect()
        assert first_ref() is None
        assert next(first_stream, None) is None
        assert first_sid not in state["manifests"]
        assert second_sid in state["manifests"]
        second.session.read()
        assert seen == [("first", "Ada"), ("second", "Ada")]
        second_stream.close()
    finally:
        first.close()
        second.close()


def test_invalid_constructor_extension_does_not_connect():
    with endpoint(lambda *_: pytest.fail("Invalid extension must not connect")) as (
        url,
        calls,
    ):
        client = Client.gateway(url)
        try:
            with pytest.raises(TypeError, match="Extension"):
                Agent("/work", client=client, extensions=[object()])
            assert calls == []
        finally:
            client.close()


def test_failed_manifest_update_preserves_registered_callback(gateway):
    client, state, _ = gateway

    def remember(value: str) -> str:
        """Return the original registered value."""
        return value

    with Agent("/work", client=client, extensions=[declaration(remember)]) as agent:
        sid = agent.session.id
        original = state["manifests"][sid]
        state["reject"] = True
        with pytest.raises(errors.GatewayError, match="collision"):
            client.routes.put_session_client_extensions(sid, body={"extensions": []})
        assert state["manifests"][sid] == original
        queue(state, sid)
        agent.session.read()
        assert state["results"][sid] == [{"status": "success", "result": "Ada"}]
