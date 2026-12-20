"""Public remote SDK, exercised through real loopback HTTP (never a user gateway)."""

import asyncio
import gzip
import json
import threading
import time
import zlib
from contextlib import aclosing, closing, contextmanager
from http.server import BaseHTTPRequestHandler
from types import SimpleNamespace
from urllib.parse import parse_qs, urlsplit

import pytest
from blockether.vis import (
    AsyncClient,
    Attachment,
    Client,
    Council,
    Group,
    Session,
    Shell,
    View,
    aio,
    brand,
    hitl,
    keybindings,
    machine,
    speech,
)
from blockether.vis._contracts import definition, schema
from blockether.vis.errors import (
    GatewayError,
    PermissionDenied,
    ProtocolError,
    TransportError,
    VisTimeout,
)
from blockether.vis.types import Event, JSONValue
from jsonschema import Draft202012Validator
from local_http import LocalHTTPServer
from sdk_paths import CONTRACT

_HANDSHAKE = definition("gateway", "handshake")["properties"]
_ROUTES = schema("gateway")["x-vis-routes"]
_LEASE_POLICY = schema("gateway")["x-vis-client-lease"]


@contextmanager
def endpoint(respond, *, handshake=False):
    calls = []

    class Handler(BaseHTTPRequestHandler):
        def log_message(self, *args):
            pass

        def handle_request(self):
            if self.headers.get("Transfer-Encoding", "").lower() == "chunked":
                chunks = []
                while True:
                    line = self.rfile.readline()
                    if not line:
                        return
                    size = int(line.split(b";", 1)[0], 16)
                    if not size:
                        while self.rfile.readline().strip():
                            pass
                        break
                    chunks.append(self.rfile.read(size))
                    assert self.rfile.read(2) == b"\r\n"
                body = b"".join(chunks)
            else:
                body = self.rfile.read(int(self.headers.get("Content-Length", "0")))
            setup = compatible(self.command, self.path, body) if handshake else None
            if setup is None:
                calls.append((self.command, self.path, dict(self.headers), body))
                result = respond(self.command, self.path, body)
            else:
                result = setup
            status, value = result[:2]
            kind = result[2] if len(result) > 2 else "application/json"
            extra = result[3] if len(result) > 3 else {}
            if callable(value):
                # A live body: the writer keeps the stream open until it returns.
                self.send_response(status)
                self.send_header("Content-Type", kind)
                self.send_header("Connection", "close")
                for name, text in extra.items():
                    self.send_header(name, text)
                self.end_headers()
                try:
                    value(self.wfile)
                except ConnectionError:
                    pass
                self.close_connection = True
                return
            data = value if isinstance(value, bytes) else json.dumps(value).encode()
            self.send_response(status)
            self.send_header("Content-Type", kind)
            self.send_header("Content-Length", str(len(data)))
            for name, text in extra.items():
                self.send_header(name, text)
            self.end_headers()
            try:
                self.wfile.write(data)
            except ConnectionError:
                pass

        do_GET = do_POST = do_PATCH = do_PUT = do_DELETE = handle_request

    server = LocalHTTPServer(("127.0.0.1", 0), Handler)
    thread = threading.Thread(target=server.serve_forever, args=(0.01,), daemon=True)
    thread.start()
    try:
        yield f"http://127.0.0.1:{server.server_port}", calls
    finally:
        server.shutdown()
        server.server_close()
        thread.join(2)


def _session(client, sid):
    with client.bind(session=sid):
        return Session.current()


def _create(client, **options):
    with client.bind():
        return Session.create(**options)


def _council(client, sid):
    with client.bind(session=sid):
        return Council()


def _turn(session, expected_id):
    from blockether.vis._agent import _turn_handle

    return _turn_handle(
        session._backend, session.id, {"turn_id": expected_id}, None, session._binding
    )


def compatible(method, path, body):
    if path == "/v1/capabilities":
        return 200, {
            "protocol": {
                "protocol": _HANDSHAKE["protocol"]["const"],
                "min_client": _HANDSHAKE["min_client"]["const"],
            },
            "session_create_client_extensions": True,
        }
    if path == "/v1/clients":
        return 201, {"client_id": "sdk-lease"}
    if path == "/v1/clients/sdk-lease":
        return 200, {"is_released": True}
    return None


def test_session_lifecycle_and_headers():
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions" and method == "POST":
            assert json.loads(body) == {"title": "Example", "root": "/work"}
            return 201, {"id": "session-one"}
        if path == "/v1/sessions/session-one/turns" and method == "POST":
            assert json.loads(body)["request"] == "Hello"
            assert json.loads(body)["idempotency_key"]
            return 202, {"turn_id": "turn-one", "status": "queued", "seq": 0}
        if path == "/v1/sessions/session-one/turns/turn-one":
            return 200, {"turn_id": "turn-one", "status": "completed", "content": []}
        if path.endswith("/cancel"):
            return 200, {"status": "cancelling"}
        if method == "DELETE":
            return 204, b""
        return 200, {"id": "session-one", "title": "Example"}

    with endpoint(respond) as (url, calls):
        with Client.gateway(url, token="test-credential") as client:
            session = _create(client, title="Example", root="/work")
            assert session.id == "session-one"
            assert session.read().title == "Example"
            turn = session.send("Hello")
            assert (turn.id, turn.cursor) == ("turn-one", 0)
            assert turn.wait(timeout=1)["status"] == "completed"
            assert turn.cancel()["status"] == "cancelling"
            session.delete()
        headers = {k.lower(): v for k, v in calls[2][2].items()}
        assert headers["authorization"] == "Bearer test-credential"
        assert headers["x-vis-protocol"] == str(_HANDSHAKE["protocol"]["const"])
        assert headers["x-vis-client-id"] == "sdk-lease"
        assert calls[-1][0:2] == ("DELETE", "/v1/clients/sdk-lease")
        assert not any(path.endswith("/seq") for _, path, *_ in calls)
        with pytest.raises(TransportError, match="closed"):
            session.read()


@pytest.mark.parametrize("protocol,minimum", [(24, 24), (99, 99), (None, 12)])
def test_incompatible_handshake_never_registers_a_client(protocol, minimum):
    with endpoint(
        lambda *_: (200, {"protocol": {"protocol": protocol, "min_client": minimum}})
    ) as (url, calls):
        with pytest.raises(ProtocolError):
            Client.gateway(url).connect()
        assert len(calls) == 1


def test_auth_error_is_typed_and_mutations_are_not_retried():
    with endpoint(
        lambda *_: (401, {"error": {"type": "unauthorized", "message": "sign in"}})
    ) as (url, calls):
        with pytest.raises(GatewayError) as error:
            Client.gateway(url, token="test-credential").connect()
        assert error.value.status == 401
        assert error.value.code == "unauthorized"
        assert "test-credential" not in repr(error.value)
        assert len(calls) == 1


def test_contract_call_encodes_identifiers_and_binary_payloads():
    def respond(method, path, body):
        return compatible(method, path, body) or (200, body, "application/octet-stream")

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        result = client._request(
            "POST",
            "/v1/sessions/:sid/attachments",
            path={"sid": "space /?#"},
            query={"filename": "a b.txt", "media_type": "text/plain"},
            content=b"hello",
        )
        assert result.content == b"hello"
        sent = urlsplit(calls[-1][1])
        assert sent.path == "/v1/sessions/space%20%2F%3F%23/attachments"
        assert parse_qs(sent.query)["filename"] == ["a b.txt"]
        count = len(calls)
        with pytest.raises(ValueError):
            client._request("POST", "/v1/admin/stop")
        with pytest.raises(ValueError):
            client._request("GET", "/v1/sessions/:sid", path={"sid": ".."})
        with pytest.raises(ValueError):
            client._request("GET", "/not-a-contract-route")
        assert len(calls) == count


def remote(url):
    """A client that takes its loopback test gateway for one across a network."""
    client = Client.gateway(url)
    # Treat loopback as remote without making an external network request.
    client._backend._is_remote = True
    return client


@pytest.mark.parametrize(
    "is_remote,announces", [(True, True), (True, False), (False, True)]
)
def test_only_a_remote_gateway_that_inflates_gets_compressed_bodies(
    is_remote, announces
):
    reply = {"text": "é✓𝛑 line\n" * 2000}
    sent = {"text": "✓ 𝛑 changed\n" * 2000}
    extra = {"Accept-Encoding": "gzip"} if announces else {}

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return (*result, "application/json", extra)
        if path == "/v1/events?sids=s%3A0&replay=full":
            event = {"type": "turn.delta", "session_id": "s", "seq": 1}
            return 200, frame(event), "text/event-stream"
        asked = calls[-1][2].get("Accept-Encoding", "")
        data = json.dumps(reply).encode()
        if "gzip" in asked:
            return (
                200,
                gzip.compress(data),
                "application/json",
                {
                    **extra,
                    "Content-Encoding": "gzip",
                },
            )
        return 200, data, "application/json", extra

    with endpoint(respond) as (url, calls):
        with remote(url) if is_remote else Client.gateway(url) as client:
            assert client.routes.patch_settings(body=sent) == reply
            with closing(_session(client, "s").events(reconnects=0)) as events:
                assert next(events).seq == 1
        patch = next(call for call in calls if call[0] == "PATCH")
        plain = json.dumps(sent).encode()
        if is_remote and announces:
            assert patch[2]["Content-Encoding"] == "gzip"
            assert len(patch[3]) < len(plain) // 10
            assert json.loads(gzip.decompress(patch[3])) == sent
        else:
            assert "Content-Encoding" not in patch[2]
            assert json.loads(patch[3]) == sent
        assert ("gzip" in patch[2].get("Accept-Encoding", "")) == is_remote
        stream = next(call for call in calls if call[1].startswith("/v1/events"))
        assert ("gzip" in stream[2].get("Accept-Encoding", "")) == is_remote


def test_a_remote_event_stream_is_compressed_and_gives_each_event_when_written():
    # The gateway sync-flushes each frame, so an event must not wait for the next.
    release, late = threading.Event(), []

    def write(out):
        pack = zlib.compressobj(wbits=31)
        for seq in (1, 2):
            event = {"type": "turn.delta", "session_id": "s", "seq": seq}
            out.write(pack.compress(frame(event)) + pack.flush(zlib.Z_SYNC_FLUSH))
            out.flush()
            if not release.wait(5):
                late.append(seq)

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        asked = "gzip" in calls[-1][2].get("Accept-Encoding", "")
        extra = {"Content-Encoding": "gzip"} if asked else {}
        return 200, write, "text/event-stream", extra

    with endpoint(respond) as (url, calls):
        with remote(url) as client:
            with closing(_session(client, "s").events(reconnects=0)) as events:
                assert next(events).seq == 1
                release.set()
                assert next(events).seq == 2
        assert not late
        stream = next(call for call in calls if call[1].startswith("/v1/events"))
        assert "gzip" in stream[2]["Accept-Encoding"]


@pytest.mark.parametrize(
    "marker, message, shown",
    [
        (True, "A client extension cannot declare env.", True),
        (None, "private gateway details", False),
        (1, "private gateway details", False),
        (True, "the caller token is private-token", False),
        (True, "with a control character\x1b", False),
    ],
)
def test_gateway_error_only_displays_public_text(marker, message, shown):
    from blockether.vis._backend._transport import _gateway_error

    content = json.dumps(
        {
            "error": {
                "type": "invalid_client_extension",
                "is_public": marker,
                "manifest_field": "env",
                "message": message,
            }
        }
    ).encode()
    error = _gateway_error(400, content, token="private-token")
    assert error.code == "invalid_client_extension"
    assert (message in str(error)) == shown


@pytest.mark.parametrize(
    "code, fields, guidance",
    [
        (
            "input-too-long",
            {"input_tokens": 9, "max_input_tokens": 8},
            "9 tokens; the per-question limit is 8. Shorten",
        ),
        (
            "invalid_client_extension",
            {"manifest_field": "env"},
            "Invalid client extension field: env.",
        ),
        ("shell-cwd-not-found", {}, "Shell cwd does not exist."),
    ],
)
def test_legacy_gateway_keeps_safe_guidance_but_never_displays_unmarked_text(
    code, fields, guidance
):
    from blockether.vis._backend._transport import _gateway_error

    error = {"type": code, "message": "private gateway details", **fields}
    legacy = _gateway_error(400, json.dumps({"error": error}).encode())
    assert guidance in str(legacy)
    assert "private gateway details" not in str(legacy)
    private = _gateway_error(
        400, json.dumps({"error": dict(error, is_public=False)}).encode()
    )
    assert str(private) == f"Gateway HTTP 400 ({code})"


def test_a_compressed_error_answer_keeps_its_type():
    error = {"error": {"type": "session-not-found", "message": "x" * 4000}}

    def respond(method, path, body):
        return compatible(method, path, body) or (
            404,
            gzip.compress(json.dumps(error).encode()),
            "application/json",
            {"Content-Encoding": "gzip"},
        )

    with endpoint(respond) as (url, _), remote(url) as client:
        with pytest.raises(GatewayError) as failure:
            _session(client, "s").read()
        assert failure.value.code == "session-not-found"


def test_form_and_live_actions_use_one_route():
    from test_views import fixtures

    samples = fixtures()

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path.endswith("?include=input_views"):
            return 200, {
                "input_views": {
                    "requests": [{**samples["input"], "session_id": "child"}]
                }
            }
        if path.endswith("?include=live_views"):
            return 200, {"live_views": {"views": [samples["live"]]}}
        assert path in {
            "/v1/sessions/session-one/views/input-one/actions",
            "/v1/sessions/session-one/views/live-one/actions",
        }
        return 200, {"is_accepted": True, **json.loads(body)}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        session = _session(client, "session-one")
        [pending] = hitl.pending(session=session)
        assert pending.id == "input-one"
        assert View.list(session=session)[0].id == "live-one"
        reply = pending.reply({"name": "Ada"})
        assert reply["values"] == {"name": "Ada"}
        assert View.list(session=session)[0].action(
            {"action": "interrupt", "note": "stop"}
        )["is_accepted"]


def test_a_refused_view_action_raises_its_reason_as_the_code():
    # A stale or closed app answers 409 with its action outcome, not the error envelope.
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if json.loads(body)["action"] == "activate":
            return 409, {
                "is_accepted": False,
                "reason": "disconnected",
                "node_id": "ship",
            }
        return 409, {"is_accepted": False, "reason": "Free text, not a token"}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        session = _session(client, "session-one")
        with pytest.raises(GatewayError) as error:
            client.routes.post_session_view(
                session.id, "app-one", body={"action": "activate", "node_id": "ship"}
            )
        assert (error.value.status, error.value.code) == (409, "disconnected")
        with pytest.raises(GatewayError) as error:
            client.routes.post_session_view(
                session.id, "app-one", body={"action": "interrupt", "note": "stop"}
            )
        assert (error.value.status, error.value.code) == (409, "http_error")
        assert "Free text" not in str(error.value)


def frame(value):
    return ("data: " + json.dumps(value) + "\n\n").encode()


@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
def test_attach_stream_preserves_compact_frames(is_async):
    ready = {"type": "stream.ready", "stream_id": "opaque"}
    patch = {"type": "block.activity", "row_ids": ["old"], "activity": {"rows": []}}

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        assert (method, path) == ("GET", "/v1/attach?fleet=true")
        return 200, frame(ready) + frame(patch), "text/event-stream"

    async def exercise_async(url):
        async with AsyncClient.gateway(url) as client:
            async with aclosing(
                client.routes.get_attach(query={"fleet": True})
            ) as stream:
                assert [event async for event in stream] == [ready, patch]

    with endpoint(respond) as (url, _):
        if is_async:
            asyncio.run(exercise_async(url))
        else:
            with Client.gateway(url) as client:
                assert list(client.routes.get_attach(query={"fleet": True})) == [
                    ready,
                    patch,
                ]


@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
def test_stream_resume_deduplicates_and_reports_a_gap_at_the_head(is_async):
    streams = []
    sid = "session-one"

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        query = parse_qs(urlsplit(path).query)
        streams.append((query["sids"][0], query["replay"][0]))
        if len(streams) == 1:
            data = [
                {"type": "subscription.ready", "session_id": sid, "cursor": 7},
                {"type": "turn.delta", "session_id": sid, "seq": 8},
                {"type": "turn.delta", "session_id": sid, "seq": 8},
            ]
        else:
            data = [
                {"type": "subscription.ready", "session_id": sid, "cursor": 0},
                {
                    "type": "event.elided",
                    "session_id": sid,
                    "seq": 0,
                    "event_type": "replay",
                    "reason": "replay_unavailable",
                },
                {"type": "turn.completed", "session_id": sid, "seq": 1},
            ]
        return 200, b": heartbeat\n\n" + b"".join(map(frame, data)), "text/event-stream"

    async def exercise_async(url):
        async with AsyncClient.gateway(url) as client, client.bind(session=sid):
            session = await aio.Session.current()
            async with aclosing(
                session.events(cursor=7, reconnects=1, retry_delay=0)
            ) as events:
                first = await anext(events)
                assert first.type == "subscription.ready"
                assert (await anext(events)).seq == 8
                assert (await anext(events)).cursor == 0
                gap = await anext(events)
                assert (gap.type, gap.seq, gap.data["reason"]) == (
                    "event.elided",
                    0,
                    "replay_unavailable",
                )
                assert (await anext(events)).seq == events.cursor == 1

    with endpoint(respond) as (url, _):
        if is_async:
            asyncio.run(exercise_async(url))
        else:
            with Client.gateway(url) as client:
                with closing(
                    _session(client, sid).events(cursor=7, reconnects=1, retry_delay=0)
                ) as events:
                    first = next(events)
                    assert first.type == "subscription.ready"
                    assert next(events).seq == 8
                    assert next(events).cursor == 0
                    gap = next(events)
                    assert (gap.type, gap.seq, gap.data["reason"]) == (
                        "event.elided",
                        0,
                        "replay_unavailable",
                    )
                    assert next(events).seq == events.cursor == 1
        # Every reconnect asks for the full stream, not only a settled turn's lifecycle.
        assert streams == [("session-one:7", "full"), ("session-one:8", "full")]


def test_activity_stream_decoder_matches_the_shared_fixture():

    from blockether.vis._backend._streams import _ActivityStreamDecoder

    fixture = json.loads(
        (CONTRACT / "fixtures/activity-stream.json").read_text(encoding="utf-8")
    )
    decoder = _ActivityStreamDecoder()
    assert [decoder(frame) for frame in fixture["frames"]] == fixture["events"]

    first = fixture["frames"][0]
    lost = {
        **first,
        "seq": first["seq"] + 1,
        "row_ids": ["a", "lost", "b"],
        "activity": {**first["activity"], "rows": []},
    }
    decoder = _ActivityStreamDecoder()
    decoder(first)
    assert [row["id"] for row in decoder(lost)["activity"]["rows"]] == ["a", "b"]


def test_compact_activity_frames_arrive_as_whole_receipts():
    from blockether.vis import _contracts
    from blockether.vis.activity import ActivityProjection

    sid = "session-one"
    whole = json.loads(
        (_contracts._DATA / "fixtures/activity.json").read_text(encoding="utf-8")
    )
    done = {**whole["rows"][1], "state": "succeeded"}
    settled = {
        **whole,
        "state": "succeeded",
        "counts": {"running": 0, "succeeded": 2, "failed": 0, "cancelled": 0},
        "rows": [whole["rows"][0], done],
    }
    form = {"session_id": sid, "turn_id": "t1", "iteration": 1, "form_index": 0}

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        data = [
            {"type": "subscription.ready", "session_id": sid, "cursor": 0},
            {"type": "block.activity", "seq": 1, **form, "activity": whole},
            {
                "type": "block.activity",
                "seq": 2,
                **form,
                "activity": {**settled, "rows": [done]},
                "row_ids": ["call-1", "call-2"],
            },
        ]
        return 200, b"".join(map(frame, data)), "text/event-stream"

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        with closing(_session(client, sid).events(reconnects=0)) as events:
            assert next(events).type == "subscription.ready"
            assert next(events).activity == ActivityProjection.from_wire(whole)
            second = next(events)
            assert second.activity == ActivityProjection.from_wire(settled)
            assert "row_ids" not in second.data


def test_stream_budget_and_malformed_frames_fail_visibly():
    def respond(method, path, body):
        return compatible(method, path, body) or (
            200,
            b"data: not-json\n\n",
            "text/event-stream",
        )

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        with closing(_session(client, "s").events(reconnects=0)) as events:
            with pytest.raises(ProtocolError):
                next(events)


def test_timeout_is_not_a_second_post():
    release = threading.Event()

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        release.wait(1)
        return 200, {}

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        try:
            with pytest.raises(VisTimeout):
                _create(client, title="slow", timeout=0.02)
            assert (
                sum(row[0] == "POST" and row[1] == "/v1/sessions" for row in calls) == 1
            )
        finally:
            release.set()


# Issue #493: the first session of a project waits for the load of its extensions.
def test_session_creation_outlives_the_request_timeout_of_the_client():
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if method == "POST" and path == "/v1/sessions":
            threading.Event().wait(0.6)
        return 200, {"id": "session-one"}

    with endpoint(respond) as (url, _), Client.gateway(url, timeout=0.2) as client:
        assert _create(client, title="cold").id == "session-one"


@pytest.mark.parametrize(
    "url",
    ["file:///tmp/vis", "https://name:password@example.com", "http://127.0.0.1?q=1"],
)
def test_endpoint_validation_happens_without_network(url):
    with pytest.raises(ValueError):
        Client.gateway(url)


def test_reconnect_exhaustion_and_client_close_release_streams():
    def respond(method, path, body):
        return compatible(method, path, body) or (200, b"", "text/event-stream")

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        stream = _session(client, "s").events(reconnects=1, retry_delay=0)
        with pytest.raises(TransportError, match="budget"):
            next(stream)
        assert sum("/v1/events?" in row[1] for row in calls) == 2
        stream.close()
        other = _session(client, "s").events()
        client.close()
        with pytest.raises(StopIteration):
            next(other)


@pytest.mark.parametrize("split", [False, True], ids=["whole", "split"])
def test_sse_frame_at_the_byte_limit_is_read_with_any_chunking(split):
    from blockether.vis._backend.gateway import _Frames

    event = {
        "schema": 1,
        "seq": 1,
        "session_id": "s",
        "ts": 0,
        "type": "session.title_updated",
        "title": "界",
    }

    def encode():
        data = json.dumps(
            event, sort_keys=True, ensure_ascii=False, separators=(",", ":")
        )
        return f"id: 1\nevent: {event['type']}\ndata: {data}\n\n".encode()

    gateway = schema("gateway")
    cap = gateway["x-vis-sse-frame-max-bytes"]
    event["title"] += "a" * (cap - len(encode()))
    Draft202012Validator({**gateway, "$ref": "#/$defs/session_event"}).validate(event)
    wire = encode()
    assert len(wire) == cap

    cuts = [0, len(wire)]
    if split:
        cuts[1:1] = [1, wire.index("界".encode()) + 1, cap // 2, cap - 1]
    reader = _Frames()
    decoded = [
        item
        for lo, hi in zip(cuts[:-1], cuts[1:], strict=True)
        for item in reader.feed(wire[lo:hi])
    ]
    assert decoded == [(event["type"], event)]


@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
def test_session_stream_does_not_read_past_a_throwing_consumer(is_async):
    streams = []

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        spec = parse_qs(urlsplit(path).query)["sids"][0]
        streams.append(spec)
        cursor = int(spec.rsplit(":", 1)[1])
        events = [
            {"type": "turn.progress", "session_id": "s", "seq": n}
            for n in range(cursor + 1, 3)
        ]
        return 200, b"".join(map(frame, events)), "text/event-stream"

    async def exercise_async(url):
        async with AsyncClient.gateway(url) as client, client.bind(session="s"):
            session = await aio.Session.current()
            async with aclosing(session.events(reconnects=1, retry_delay=0)) as events:
                with pytest.raises(RuntimeError, match="consumer failed"):
                    async for event in events:
                        assert event.seq == 1
                        raise RuntimeError("consumer failed")
                assert events.cursor == 1
            assert streams == ["s:0"]
            async with aclosing(
                session.events(cursor=events.cursor, reconnects=0)
            ) as resumed:
                assert (await anext(resumed)).seq == 2

    with endpoint(respond) as (url, _):
        if is_async:
            asyncio.run(exercise_async(url))
        else:
            with Client.gateway(url) as client:
                session = _session(client, "s")
                with session.events(reconnects=1, retry_delay=0) as events:
                    with pytest.raises(RuntimeError, match="consumer failed"):
                        for event in events:
                            assert event.seq == 1
                            raise RuntimeError("consumer failed")
                    assert events.cursor == 1
                assert streams == ["s:0"]
                with session.events(cursor=events.cursor, reconnects=0) as resumed:
                    assert next(resumed).seq == 2
    assert streams == ["s:0", "s:1"]


def test_oversized_frame_is_refused():
    def respond(method, path, body):
        return compatible(method, path, body) or (
            200,
            b"data: " + b"x" * schema("gateway")["x-vis-sse-frame-max-bytes"],
            "text/event-stream",
        )

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        with closing(_session(client, "s").events()) as stream:
            with pytest.raises(ProtocolError, match="1 MiB"):
                next(stream)


@pytest.mark.parametrize(
    "method,route,kwargs",
    [
        ("GET", "/v1/sessions", {"body": {}}),
        ("POST", "/v1/sessions", {"content": b"x"}),
        ("POST", "/v1/voice", {"body": {}}),
        ("POST", "/v1/voice", {"content": "not bytes"}),
        ("GET", "/v1/events", {}),
    ],
)
def test_route_payload_contract_is_checked_before_io(method, route, kwargs):
    with endpoint(lambda *_: (200, {})) as (url, calls):
        with pytest.raises(ValueError):
            Client.gateway(url)._request(method, route, **kwargs)
        assert calls == []


def test_session_binary_and_history_helpers():
    payload = b"\x00\xffexample"

    def respond(method, path, body):
        if method == "POST":
            assert body == payload
            query = parse_qs(urlsplit(path).query)
            assert query == {
                "filename": ["example.bin"],
                "media_type": ["application/octet-stream"],
            }
            return 201, {"upload_id": "upload-one", "size": len(body)}
        if "/attachments/" in path:
            return 200, payload, "application/octet-stream"
        if path.endswith("transcript.md"):
            return 200, b"# Example", "text/markdown"
        return 200, {"turns": [], "artifacts": []}

    with (
        endpoint(respond, handshake=True) as (url, calls),
        Client.gateway(url) as client,
    ):
        session = _session(client, "s")
        assert (
            Attachment.upload(
                payload,
                filename="example.bin",
                media_type="application/octet-stream",
                session=session,
            ).id
            == "upload-one"
        )
        assert (
            client.routes.get_session_iteration_attachments(
                "s", "iteration-one", 0
            ).content
            == payload
        )
        assert session.transcript(format="md").content == b"# Example"
        assert session.turns() == []
        assert session.artifacts() == {"turns": [], "artifacts": []}
        count = len(calls)
        with pytest.raises(ValueError):
            session.transcript(format="unknown")
        assert len(calls) == count


def test_live_voice_media_is_rejected_before_io():
    with endpoint(lambda *_: (200, {})) as (url, calls):
        client = Client.gateway(url)
        with pytest.raises(ValueError, match="WebSocket media is not supported"):
            client._request(
                "GET",
                "/v1/sessions/:sid/voice/live/:vid/media",
                path={"sid": "session-one", "vid": "voice-one"},
            )
        with pytest.raises(ValueError, match="WebSocket media is not supported"):
            client.routes.get_session_voice_live_media("session-one", "voice-one")
        assert calls == []


def test_live_voice_http_lifecycle_methods():
    with (
        endpoint(lambda *_: (200, {"ok": True}), handshake=True) as (url, calls),
        Client.gateway(url) as client,
    ):
        assert client.routes.get_voice_live_capabilities() == {"ok": True}
        assert client.routes.post_session_voice_live("s", body={"muted": True}) == {
            "ok": True
        }
        assert client.routes.get_session_voice_live("s", "v") == {"ok": True}
        assert client.routes.delete_session_voice_live("s", "v") == {"ok": True}
        assert [(method, path) for method, path, _, _ in calls] == [
            ("GET", "/v1/voice/live/capabilities"),
            ("POST", "/v1/sessions/s/voice/live"),
            ("GET", "/v1/sessions/s/voice/live/v"),
            ("DELETE", "/v1/sessions/s/voice/live/v"),
        ]


def test_every_non_streaming_sdk_operation_uses_the_canonical_contract():
    # This proves dispatch coverage, not the behavior of the real gateway handlers.
    connected = False

    def respond(method, path, body):
        if not connected and (setup := compatible(method, path, body)):
            return setup
        return 200, b"result", "application/octet-stream"

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        connected = True
        calls.clear()
        expected = 0
        for route in _ROUTES:
            if route["audience"] != "sdk":
                continue
            path = {
                s[1:]: "example" for s in route["path"].split("/") if s.startswith(":")
            }
            for method, operation in route["operations"].items():
                if operation["response"] in {"sse", "websocket"}:
                    continue
                kwargs = {}
                if operation["request"] == "json":
                    kwargs["body"] = {"example": True}
                elif operation["request"] == "binary":
                    kwargs["content"] = b"\x00\xff"
                result = client._request(
                    method.upper(), route["path"], path=path, **kwargs
                )
                assert result.content == b"result"
                assert calls[-1][0] == method.upper()
                expected += 1
        assert len(calls) == expected


@pytest.mark.parametrize("payload", [None, [], {}, {"id": ""}, {"id": 4}])
def test_malformed_session_creation_is_a_protocol_error(payload):
    with (
        endpoint(lambda *_: (201, payload), handshake=True) as (url, calls),
        Client.gateway(url) as client,
    ):
        with pytest.raises(ProtocolError):
            _create(client)
        assert len(calls) == 1  # A malformed reply must not repeat the mutation.


@pytest.mark.parametrize("bad_seq", [{}, {"seq": True}, {"seq": -1}])
def test_malformed_submission_cursor_is_not_retried(bad_seq):
    with (
        endpoint(lambda *_: (202, {"turn_id": "t", **bad_seq}), handshake=True) as (
            url,
            calls,
        ),
        Client.gateway(url) as client,
    ):
        with pytest.raises(ProtocolError, match="seq"):
            _session(client, "s").send("Hello")
        assert [call[0] for call in calls] == ["POST"]


@pytest.mark.parametrize(
    "options",
    [{"cursor": True}, {"cursor": 1.5}, {"reconnects": 1.5}, {"reconnects": True}],
)
def test_replay_options_require_integer_counts(options):
    client = Client.gateway("http://127.0.0.1:1")
    with pytest.raises(ValueError):
        _session(client, "s").events(**options)
    assert not client._backend._streams


@pytest.mark.parametrize("bad_id", [{}, {"turn_id": ""}, {"turn_id": 4}])
def test_malformed_turn_creation_is_not_retried(bad_id):
    with (
        endpoint(lambda *_: (202, {"seq": 0, **bad_id}), handshake=True) as (
            url,
            calls,
        ),
        Client.gateway(url) as client,
    ):
        with pytest.raises(ProtocolError, match="turn_id"):
            _session(client, "s").send("Hello")
        assert [call[0] for call in calls] == ["POST"]


@pytest.mark.parametrize("operation", ["turns", "views.list_inputs", "views.list"])
@pytest.mark.parametrize("payload", [None, [], {}])
def test_malformed_collection_responses_are_protocol_errors(operation, payload):
    with (
        endpoint(lambda *_: (200, payload), handshake=True) as (url, _),
        Client.gateway(url) as client,
    ):
        session = _session(client, "s")
        with client.bind(session=session), pytest.raises(ProtocolError):
            if operation == "turns":
                session.turns()
            elif operation == "views.list_inputs":
                hitl.pending()
            else:
                View.list()


@pytest.mark.parametrize("field", ["requests", "views"])
def test_malformed_view_records_are_protocol_errors(field):
    with (
        endpoint(lambda *_: (200, {field: [{"id": "incomplete"}]}), handshake=True) as (
            url,
            _,
        ),
        Client.gateway(url) as client,
    ):
        session = _session(client, "s")
        with client.bind(session=session), pytest.raises(ProtocolError):
            if field == "requests":
                hitl.pending()
            else:
                View.list()


@pytest.mark.parametrize("async_client", [False, True])
def test_session_run_long_polls_until_settled(async_client):
    queries = []

    def respond(method, path, body):
        if method == "POST":
            assert path == "/v1/sessions/s/turns"
            return 202, {"turn_id": "t", "status": "queued", "seq": 0}
        parsed = urlsplit(path)
        assert parsed.path == "/v1/sessions/s/turns/t"
        queries.append(parse_qs(parsed.query))
        return 200, {
            "turn_id": "t",
            "status": "completed" if len(queries) == 2 else "running",
        }

    async def run_async(url):
        async with AsyncClient.gateway(url) as client:
            async with client.bind(session="s"):
                session = await aio.Session.current()
                return await session.run("Hello", timeout=60)

    with endpoint(respond, handshake=True) as (url, calls):
        if async_client:
            result = asyncio.run(run_async(url))
        else:
            with Client.gateway(url) as client:
                result = _session(client, "s").run("Hello", timeout=60)
    assert result["status"] == "completed"
    assert queries == [{"wait_ms": ["30000"]}] * 2
    assert [method for method, *_ in calls] == ["POST", "GET", "GET"]


def test_malformed_turn_status_does_not_spin_until_timeout():
    def respond(method, path, body):
        return (
            (200, {"attach": {"epoch": "e", "cursor": 0}})
            if path.endswith("?include=queued")
            else (200, {})
        )

    with (
        endpoint(respond, handshake=True) as (url, calls),
        Client.gateway(url) as client,
    ):
        turn = _turn(_session(client, "s"), "t")
        with pytest.raises(ProtocolError, match="status"):
            turn.wait(timeout=1)
        assert [path for _, path, _, _ in calls] == [
            "/v1/sessions/s?include=queued",
            "/v1/sessions/s/turns/t",
        ]


def test_turn_wait_follows_the_event_stream_instead_of_polling():
    # Audit row 2: `Turn.wait` read the whole turn 10 times a second until it ended.
    reads = []

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if (method, path) == ("POST", "/v1/sessions/s/turns"):
            return 202, {"turn_id": "t", "status": "queued", "seq": 4}
        if path == "/v1/sessions/s/turns/t":
            reads.append(time.monotonic())
            # The turn runs for 0.5 s, then ends with its terminal event.
            status = "completed" if reads[-1] - reads[0] > 0.5 else "running"
            return 200, {"turn_id": "t", "status": status}
        if path.startswith("/v1/events?"):
            assert parse_qs(urlsplit(path).query)["sids"] == ["s:4"]
            time.sleep(0.6)
            data = [
                {"type": "subscription.ready", "session_id": "s", "cursor": 4},
                {"type": "turn.started", "session_id": "s", "seq": 5, "turn_id": "t"},
                {"type": "turn.completed", "session_id": "s", "seq": 6, "turn_id": "u"},
                {"type": "turn.completed", "session_id": "s", "seq": 7, "turn_id": "t"},
            ]
            frames = (b"data: " + json.dumps(e).encode() + b"\n\n" for e in data)
            return 200, b": ping\n\n" + b"".join(frames), "text/event-stream"
        return 404, {"error": {"code": "missing", "message": path}}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        assert (
            _session(client, "s").send("Hello").wait(timeout=2)["status"] == "completed"
        )
    assert len(reads) == 2


@pytest.mark.parametrize(
    "restarted, settlement_page", [(False, 1), (False, 2), (True, 1)]
)
def test_turn_wait_repairs_an_unproven_poll_page(restarted, settlement_page):
    pages = reads = 0

    def respond(method, path, body):
        nonlocal pages, reads
        if result := compatible(method, path, body):
            return result
        route = urlsplit(path).path
        if path.endswith("?include=queued"):
            return 200, {"attach": {"epoch": "e", "cursor": 41}}
        if route.endswith("/client-calls"):
            return 200, {"calls": []}
        if route.endswith("/turns/t"):
            reads += 1
            return 200, {"status": "sent" if pages >= settlement_page else "queued"}
        if route.endswith("/events-since"):
            assert parse_qs(urlsplit(path).query) == {"cursor": ["41"]}
            pages += 1
            if restarted:
                return 200, {
                    "events": [
                        {
                            "type": "event.elided",
                            "session_id": "s",
                            "seq": 3,
                            "event_type": "replay",
                            "reason": "replay_unavailable",
                        }
                    ],
                    "cursor": 3,
                }
            return 200, {"events": []}
        raise AssertionError(route)

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        session = _session(client, "s")
        from blockether.vis._backend._callbacks import ClientExtensions

        client._backend._client_extensions[session.id] = ClientExtensions()
        try:
            assert _turn(session, "t").wait(timeout=3)["status"] == "sent"
        finally:
            del client._backend._client_extensions[session.id]
    assert pages >= settlement_page
    assert reads == (2 if settlement_page == 1 else 3)


@pytest.mark.parametrize("code", [503, 403])
def test_task_observer_retries_only_transient_pages_from_its_cursor(code):
    from concurrent.futures import wait

    from test_agents import _task_page, council_compatible, task_status

    cursors = []
    detail = task_status("a1", "done", {"session_id": "child", "status": "completed"})
    running = task_status("a1", "running", {"session_id": "child", "status": "running"})

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        parsed = urlsplit(path)
        if parsed.path.endswith("/agents/run"):
            return 200, [{"id": "a1", "session_id": "child"}]
        if parsed.path.endswith("/events-since"):
            cursors.append(parse_qs(parsed.query)["cursor"][0])
            if len(cursors) == 1:
                return 200, {
                    "events": [
                        {
                            "type": "subscription.ready",
                            "session_id": "leader",
                            "cursor": 7,
                            "tasks": [running["task"]],
                            "tasks_seq": 7,
                        }
                    ],
                    "cursor": 7,
                }
            if len(cursors) == 2:
                return code, {
                    "error": {"type": "unavailable", "message": "unavailable"}
                }
            return _task_page([detail["task"]], after=8)
        if parsed.path.endswith("/tasks/a1"):
            return 200, detail
        raise AssertionError(parsed.path)

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        (child,) = _council(client, "leader").run(["work"])
        assert child in wait([child], timeout=3).done
        if code == 403:
            with pytest.raises(PermissionDenied) as raised:
                child.result()
            assert raised.value.status == code
        else:
            assert child.result().status == "completed"
    assert cursors == (["-1", "7"] if code == 403 else ["-1", "7", "7"])


def test_acknowledge_task_receipt_through_routes():
    from blockether.vis._contracts import validate

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        assert (method, path, body) == (
            "POST",
            "/v1/sessions/s/tasks/t/acknowledge",
            b"",
        )
        return 200, {"acknowledged": True}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        receipt = client.routes.post_session_task_acknowledge("s", "t")
        assert validate("gateway", "task_acknowledgement", receipt)["acknowledged"]


def test_turn_wait_repairs_an_elided_terminal_frame():
    reads = []
    streams = []

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions/s?include=queued":
            return 200, {"attach": {"epoch": "e", "cursor": 4}}
        if path == "/v1/sessions/s/turns/t":
            reads.append(path)
            return 200, {"status": "completed" if len(reads) > 1 else "running"}
        if path.startswith("/v1/events?"):
            streams.append(path)
            events = [
                {"type": "subscription.ready", "session_id": "s", "cursor": 4},
                {
                    "type": "event.elided",
                    "session_id": "s",
                    "seq": 5,
                    "turn_id": "t",
                    "event_type": "turn.completed",
                    "reason": "frame_size",
                },
            ]
            data = "".join(
                f"event: {e['type']}\ndata: {json.dumps(e)}\n\n" for e in events
            )
            return 200, data.encode(), "text/event-stream"
        return 404, {"error": {"message": path}}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        assert (
            _turn(_session(client, "s"), "t").wait(timeout=2)["status"] == "completed"
        )
    assert len(reads) == 2
    assert len(streams) == 1


def test_turn_wait_continues_when_a_proxy_ends_streams_that_made_progress():
    # A proxy with a stream time limit ends each connection. The wait failed after
    # 4 connections with "event reconnect budget exhausted" while the turn ran on.
    streams, state = [], {"is_quiet": False}

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions/s?include=queued":
            return 200, {"attach": {"epoch": "e", "cursor": 0}}
        if path == "/v1/sessions/s/turns/t":
            status = "completed" if len(streams) == 6 else "running"
            return 200, {"turn_id": "t", "status": status}
        if path.startswith("/v1/events?"):
            cursor = int(parse_qs(urlsplit(path).query)["sids"][0].split(":")[1])
            streams.append(cursor)
            data = [{"type": "subscription.ready", "session_id": "s", "cursor": cursor}]
            if not state["is_quiet"]:
                kind = "turn.completed" if len(streams) == 6 else "turn.delta"
                data.append(
                    {"type": kind, "session_id": "s", "seq": cursor + 1, "turn_id": "t"}
                )
            return 200, b"".join(map(frame, data)), "text/event-stream"
        return 404, {"error": {"code": "missing", "message": path}}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        turn = _turn(_session(client, "s"), "t")
        assert turn.wait(timeout=10)["status"] == "completed"
        assert streams == [0, 1, 2, 3, 4, 5]
        # Streams without a new event still use the budget: the wait ends.
        streams.clear()
        state["is_quiet"] = True
        with pytest.raises(TransportError, match="budget"):
            turn.wait(timeout=10)
        assert len(streams) == 4


def test_turn_wait_replays_sent_after_a_lost_live_notification():
    reads, streams = [], []
    receipt = {"turn_id": "t", "status": "sent", "into_turn_id": "r", "iteration": 2}

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path.endswith("?include=queued"):
            return 200, {"attach": {"epoch": "e", "cursor": 4}}
        if path.endswith("/turns/t"):
            reads.append(len(streams))
            return 200, receipt if streams else {"status": "queued"}
        if path.startswith("/v1/events?"):
            cursor = parse_qs(urlsplit(path).query)["sids"]
            streams.append(cursor)
            ready = {"type": "subscription.ready", "session_id": "s", "cursor": 4}
            sent = {
                "type": "turn.queued.sent",
                "session_id": "s",
                "seq": 5,
                "turn_id": "t",
            }
            # The turn sent after the record read, before the sink subscribed.
            return 200, frame(ready) + frame(sent), "text/event-stream"
        return 404, {"error": {"code": "missing"}}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        assert _turn(_session(client, "s"), "t").wait(timeout=2) == receipt
    assert streams == [["s:4"]]
    assert reads == [0, 1]


@pytest.mark.parametrize("reconnect", [False, True])
def test_turn_wait_reads_the_stored_turn_after_a_gap_or_reconnect(reconnect):
    receipt = {"turn_id": "t", "status": "sent", "into_turn_id": "r", "iteration": 2}
    reads, streams = [], []

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path.endswith("?include=queued"):
            return 200, {"attach": {"epoch": "e", "cursor": 41}}
        if path.endswith("/turns/t"):
            reads.append(path)
            return 200, receipt if len(reads) > 1 else {"status": "queued"}
        if path.startswith("/v1/events?"):
            assert parse_qs(urlsplit(path).query)["sids"] == ["s:41"]
            streams.append(path)
            ready = {
                "type": "subscription.ready",
                "session_id": "s",
                "cursor": 41 if reconnect else 0,
            }
            data = frame(ready)
            if not reconnect:
                data += frame(
                    {
                        "type": "event.elided",
                        "session_id": "s",
                        "seq": 0,
                        "event_type": "replay",
                        "reason": "replay_unavailable",
                    }
                )
            return 200, data, "text/event-stream"
        return 404, {"error": {"code": "missing"}}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        assert _turn(_session(client, "s"), "t").wait(timeout=2) == receipt
    assert len(reads) == 2
    assert len(streams) == (2 if reconnect else 1)


@pytest.mark.parametrize(
    ("kind", "reason"),
    [("session.deleted", "session-deleted"), ("turn.queued.deleted", "turn-deleted")],
)
def test_turn_wait_reports_deletion_without_reading_a_gone_record(kind, reason):
    reads = []

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path.endswith("?include=queued"):
            return 200, {"attach": {"epoch": "e", "cursor": 4}}
        if path.endswith("/turns/t"):
            reads.append(path)
            if len(reads) == 1:
                return 200, {"status": "queued"}
            return 404, {"error": {"type": "turn-not-found"}}
        if path.startswith("/v1/events?"):
            deleted = {"type": kind, "session_id": "s", "seq": 5}
            if kind == "turn.queued.deleted":
                deleted["turn_id"] = "t"
            return 200, frame(deleted), "text/event-stream"
        return 404, {"error": {"code": "missing"}}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        with pytest.raises(GatewayError) as exc:
            _turn(_session(client, "s"), "t").wait(timeout=2)
    assert (exc.value.status, exc.value.code) == (404, reason)
    assert len(reads) == 1


def test_attachments_cover_one_turn_several_turns_or_the_conversation():
    # A workflow passes the files of one step to the next step. Before, a program
    # had to map the ordinals of the artifact inventory to turns by itself.
    def row(turn, name, version=1, index=0):
        return {
            "index": index,
            "iteration_id": f"i{turn}",
            "attachment_id": f"a{turn}{index}",
            "kind": "file",
            "media_type": "text/markdown",
            "filename": name,
            "version": version,
            "audience": "both",
            "size": 6,
            "turn": turn,
            "turn_id": f"t{turn}",
        }

    rows = [row(1, "SPEC.md"), row(2, "PLAN.md"), row(3, "SPEC.md", 2, 1)]

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions/s/artifacts":
            return 200, {"artifacts": rows}
        if path == "/v1/sessions/s/turns":
            if method == "POST":
                return 202, {"turn_id": "t3", "status": "queued", "seq": 0}
            return 200, {"turns": [{"turn_id": f"t{n}"} for n in (1, 2, 3, 4)]}
        if path == "/v1/sessions/s/iterations/i3/attachments/1":
            return 200, b"# Spec", "text/markdown"
        return 404, {"error": {"code": "missing", "message": path}}

    def names(items):
        return [(item.filename, item.version) for item in items]

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        session = _session(client, "s")

        def list_files(turns=None):
            return Attachment.list(turns=turns, session=session)

        assert names(list_files()) == [
            ("SPEC.md", 1),
            ("PLAN.md", 1),
            ("SPEC.md", 2),
        ]
        assert names(list_files("t2")) == [("PLAN.md", 1)]
        assert names(list_files(0)) == [("SPEC.md", 1)]
        # The last turn made no file: the answer is empty, not the newest file.
        assert list_files(-1) == []
        assert names(list_files(["t1", _turn(session, "t3")])) == [
            ("SPEC.md", 1),
            ("SPEC.md", 2),
        ]
        newest = list_files(_turn(session, "t3"))[0]
        assert (newest.turn_id, newest.media_type, newest.size) == (
            "t3",
            "text/markdown",
            6,
        )
        assert newest.read() == b"# Spec"
        with pytest.raises(IndexError):
            list_files(7)
        with pytest.raises(TypeError, match="turn"):
            list_files(1.5)


def test_turn_wait_on_a_silent_stream_keeps_its_deadline():
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions/s?include=queued":
            return 200, {"attach": {"epoch": "e", "cursor": 0}}
        if path == "/v1/sessions/s/turns/t":
            return 200, {"turn_id": "t", "status": "running"}
        time.sleep(2)
        return 200, b": ping\n\n", "text/event-stream"

    with endpoint(respond) as (url, _), Client.gateway(url, timeout=30) as client:
        started = time.monotonic()
        with pytest.raises(VisTimeout, match="turn was not cancelled"):
            _turn(_session(client, "s"), "t").wait(timeout=0.5)
        assert time.monotonic() - started < 1.5


def test_dedicated_public_operations_replace_raw_call():
    with (
        endpoint(lambda *_: (200, {"models": []}), handshake=True) as (url, calls),
        Client.gateway(url) as client,
    ):
        assert not hasattr(client, "call")
        assert client.routes.get_models() == {"models": []}
        assert client.routes.get_provider_status("example") == {"models": []}
        assert calls[-1][1] == "/v1/providers/example/status"


def test_router_edit_returns_the_provider_fleet():
    edit: JSONValue = {
        "role": "thinking",
        "provider": "p",
        "setting": "reasoning_level",
        "value": "high",
    }
    fleet = {"providers": [{"id": "p"}]}
    with (
        endpoint(lambda *_: (200, fleet), handshake=True) as (url, calls),
        Client.gateway(url) as client,
    ):
        result = client.routes.patch_router(body=edit)
        assert calls[-1][:2] == ("PATCH", "/v1/router")
        sent = json.loads(calls[-1][3])
        Draft202012Validator(definition("gateway", "router_edit")).validate(sent)
        assert sent == edit
        Draft202012Validator(definition("gateway", "router_fleet")).validate(result)
        assert result == fleet


def test_remote_shell_reads_log_pages_without_a_local_path():
    def respond(method, path, body):
        if path == "/v1/sessions/s/shell":
            return 200, {"shell": [{"id": "build", "session_id": "s"}]}
        return 200, {
            "id": "build",
            "offset": 2,
            "next_offset": 4,
            "is_eof": True,
            "out": "abcd",
        }

    with (
        endpoint(respond, handshake=True) as (url, calls),
        Client.gateway(url) as client,
    ):
        with client.bind(session="s"):
            (handle,) = Shell.list()
            page = handle.logs(0, limit=2, stream="stderr", max_pages="all")
        method, path, _, _ = calls[-1]
        assert (method, urlsplit(path).path) == (
            "GET",
            "/v1/sessions/s/shell/build/log",
        )
        assert parse_qs(urlsplit(path).query) == {
            "start": ["0"],
            "limit": ["2"],
            "stream": ["stderr"],
            "max_pages": ["all"],
        }
        Draft202012Validator(definition("gateway", "shell_log_page")).validate(page)
        assert page["out"] == "abcd"
        assert page["next_offset"] == 4
        assert "log_path" not in page


def test_machine_order_preserves_request_and_response():
    body = {"machine_ids": ["new", "primary"]}
    reply = {"machine_ids": ["primary", "new"]}
    with (
        endpoint(lambda *_: (200, reply), handshake=True) as (url, calls),
        Client.gateway(url) as client,
    ):
        assert client.routes.post_machines_order(body=body) == reply
        assert calls[-1][:2] == ("POST", "/v1/machines/order")
        assert json.loads(calls[-1][3]) == body


def test_settings_batch_preserves_request_and_response():
    body = {
        "scope": "global",
        "revision": "a" * 64,
        "changes": [
            {"id": "refusal_fallback", "action": "value", "value": False},
            {"id": "provider_fallback", "action": "inherit"},
        ],
    }
    reply = {"revision": "b" * 64, "features": []}
    with (
        endpoint(lambda *_: (200, reply), handshake=True) as (url, calls),
        Client.gateway(url) as client,
    ):
        assert client.routes.patch_settings(body=body) == reply
        assert calls[-1][:2] == ("PATCH", "/v1/settings")
        assert json.loads(calls[-1][3]) == body


def test_setting_get_uses_bound_scope_and_preserves_item_errors():
    from blockether.vis._declare import Setting

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        parts = urlsplit(path)
        assert (method, parts.path) == ("GET", "/v1/settings")
        query = parse_qs(parts.query)
        if query == {"global_ids": ["speed"]}:
            item = {"setting": {"id": "speed", "value": 4}}
        elif query == {"ids": ["speed"], "scope": ["session"], "target_id": ["s"]}:
            item = {"setting": {"id": "speed", "value": 6}}
        else:
            assert query == {"global_ids": ["missing"]}
            item = {
                "status": 403,
                "error": {"type": "setting-denied", "message": "private"},
            }
            return 200, {"items": {"missing": item}}
        return 200, {"items": {"speed": item}}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        setting = Setting("example", "speed", 2)
        assert setting.get() == 4
        with client.bind(session="s"):
            assert setting.get() == 6
            with pytest.raises(PermissionDenied, match="setting-denied") as error:
                Setting("example", "missing", 2, scope="global").get()
            assert (error.value.status, error.value.code) == (403, "setting-denied")
            assert "private" not in str(error.value)


def test_automations_list_filters_by_id():
    def respond(method, path, body):
        return compatible(method, path, body) or (200, {"automations": [{"id": "a1"}]})

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        assert client.routes.get_automations(query={"id": "a1"}) == {
            "automations": [{"id": "a1"}]
        }
        assert calls[-1][:2] == ("GET", "/v1/automations?id=a1")
        assert not hasattr(client.routes, "get_automation")


def test_list_keybindings_reads_the_session_include():
    rows = [{"extension": "forge", "key": "d", "title": "Deploy"}]

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        assert (method, path) == ("GET", "/v1/sessions/s?include=keybindings")
        return 200, {"keybindings": {"keybindings": rows}}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        assert keybindings.list(session=_session(client, "s")) == rows


def test_extensions_reload_preserves_request_and_response():
    body = {"scope": "project", "target_id": "example-project"}
    reply = {"loaded": 1, "failed": 0}
    with (
        endpoint(lambda *_: (200, reply), handshake=True) as (url, calls),
        Client.gateway(url) as client,
    ):
        assert client.routes.post_extensions_reload(body=body) == reply
        assert calls[-1][:2] == ("POST", "/v1/extensions/reload")
        assert json.loads(calls[-1][3]) == body


def test_run_keybinding_sends_the_contract_body_and_reads_the_result():
    reply = {"status": "ok", "title": "Deployed"}
    with (
        endpoint(lambda *_: (200, reply), handshake=True) as (url, calls),
        Client.gateway(url) as client,
    ):
        session = _session(client, "s")
        assert keybindings.run("forge", "d", session=session) == reply
        assert calls[-1][:2] == ("POST", "/v1/sessions/s/keybindings/run")
        assert json.loads(calls[-1][3]) == {"extension": "forge", "key": "d"}
        keybindings.run("forge", "d", group="Release", session=session)
        assert json.loads(calls[-1][3]) == {
            "extension": "forge",
            "key": "d",
            "group": "Release",
        }


def test_dedicated_methods_cover_every_public_nonstreaming_operation():
    import inspect

    expected = {
        (method.upper(), route["path"])
        for route in _ROUTES
        if route["audience"] == "sdk" and not route["path"].startswith("/v1/clients")
        for method, op in route["operations"].items()
        if op["response"] not in {"sse", "websocket"}
    }
    seen = set()
    connected = False

    def respond(method, path, body):
        if not connected and (setup := compatible(method, path, body)):
            return setup
        return 200, {"ok": True}

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        connected = True
        calls.clear()
        for _, method in inspect.getmembers(client.routes, inspect.ismethod):
            words = (method.__doc__ or "").split()
            if len(words) < 2 or (words[0], words[1]) not in expected:
                continue
            signature = inspect.signature(method)
            assert signature.return_annotation is not inspect.Signature.empty
            assert all(
                p.annotation is not inspect.Parameter.empty
                for p in signature.parameters.values()
            )
            positional = [
                "example"
                for p in signature.parameters.values()
                if p.kind == p.POSITIONAL_OR_KEYWORD
            ]
            kwargs = {}
            if "body" in signature.parameters:
                kwargs["body"] = {}
            if "content" in signature.parameters:
                kwargs["content"] = b"example"
            method(*positional, **kwargs)
            assert calls[-1][0] == words[0]
            expected_path = "/".join(
                "example" if p.startswith(":") else p for p in words[1].split("/")
            )
            assert calls[-1][1].split("?")[0] == expected_path
            seen.add((words[0], words[1]))
    # Council intentionally lives on a session-bound handle rather than raw client mutations.
    entry = {
        "entry_id": 1,
        "thread_id": 1,
        "group_id": "G",
        "content": "Entry",
        "author_session_id": "example",
        "created_at": 1,
        "source": "sdk",
        "ping": [],
    }

    child = {
        "session_id": "child",
        "parent_id": "example",
        "leader_id": "example",
        "team_id": "task",
        "task": "Check the contract",
        "status": "running",
        "iteration_budget": 4,
        "iterations_used": 1,
        "provider": "fixture",
        "model": "small",
        "pending_input": False,
        "usage": None,
    }
    record = {"session_id": "child", "status": "completed", "answer": "Done"}

    from test_agents import task_status

    def council_response(method, path, body):
        if setup := compatible(method, path, body):
            return setup
        route = path.split("?")[0]
        if route.endswith("/council"):
            return 200, {"default_group_id": "G", "activation_id": "active"}
        if route.endswith("/timeline"):
            return 200, {
                "session_id": "child",
                "items": [{"at": 1, "kind": "finished", "status": "completed"}],
            }
        if route.endswith("/agents/run"):
            return 200, [{"id": "a1", "session_id": "child"}]
        if route.endswith("/council/changed"):
            return 200, {
                "id": "w1",
                "name": "council.changed()",
                "kind": "tool",
                "value": {"cursor": "next", "requests": [], "pings": []},
            }
        if route.endswith("/tasks/a1/acknowledge"):
            return 200, {"acknowledged": True}
        if route.endswith("/tasks/a1/cancel"):
            return 200, {"requested": False, "reason": "already_requested"}
        if route.endswith("/tasks/a1"):
            return 200, task_status("a1", "running", record, owner="example")
        if "/agents" in route:
            if route.endswith("/agents"):
                return 200, child
            return 200, [record]
        if route.endswith("/members"):
            return 200, []
        if route.endswith("/owners"):
            return 200, [
                {
                    "session_id": "other",
                    "paths": ["a.txt"],
                    "source": "journal",
                    "confidence": 0.9,
                    "last_change_at": 1,
                }
            ]
        if route.endswith("/1") or method == "POST":
            return 200, entry
        return 200, {"entries": [], "after": 0, "has_more": False}

    with endpoint(council_response) as (url, calls):
        client = Client.gateway(url)
        council = _council(client, "example")
        council.members()
        assert council.owners(["a.txt"], revision="HEAD")[0]["session_id"] == "other"
        council.threads()
        council.read()
        council.get(1)
        council.publish("Entry")
        council.wake("Finished")
        council.spawn("Check the contract")
        (task,) = council.run(["Check the contract"])
        assert not task.cancel()
        assert task.record().session_id == "child"
        assert council.changed().result()["cursor"] == "next"
        council.publish(
            "Check again",
            ping=["child"],
            files={"write": ["out.txt"]},
        )
        council.extend("child", 5)
        council.deny("child", "Not now")
        council.answer("child", "Use the fixture")
        council.grant("child", {"read_only": ["/tmp/x"]})
        assert council.timeline("child")["items"][0]["kind"] == "finished"
        client.close()
        seen.update(
            (
                method,
                path.split("?")[0]
                .replace("/example/", "/:sid/")
                .replace("/entries/1", "/entries/:entry-id")
                .replace("/agents/child/timeline", "/agents/:child-id/timeline")
                .replace("/tasks/a1", "/tasks/:task-id")
                .replace("/tasks/w1", "/tasks/:task-id"),
            )
            for method, path, _, _ in calls
            if "/council" in path or "/agents" in path or "/tasks" in path
        )
    assert seen == expected
    follow_up = [call for call in calls if call[1].endswith("/council/entries")][-1]
    assert "out.txt" in str(follow_up[3])
    owners = [call for call in calls if call[1].endswith("/council/owners")][-1]
    assert "a.txt" in str(owners[3]) and "HEAD" in str(owners[3])


@pytest.mark.parametrize(
    "operation,args,method,route,has_body",
    [
        ("get_automations", (), "GET", "/v1/automations", False),
        ("post_automations", (), "POST", "/v1/automations", True),
        ("get_automation_runs", (), "GET", "/v1/automations/runs", False),
        ("get_automation_run", ("r1",), "GET", "/v1/automations/runs/r1", False),
        ("patch_automation", ("a1",), "PATCH", "/v1/automations/a1", True),
        ("delete_automation", ("a1",), "DELETE", "/v1/automations/a1", False),
        ("post_automation_run", ("a1",), "POST", "/v1/automations/a1/run", False),
        (
            "post_automation_secrets",
            ("a1",),
            "POST",
            "/v1/automations/a1/secrets",
            True,
        ),
    ],
)
def test_automation_operations_preserve_path_query_and_payload(
    operation, args, method, route, has_body
):
    payload = {"name": "Morning report"}
    with (
        endpoint(lambda *_: (200, {"id": "a1"}), handshake=True) as (url, calls),
        Client.gateway(url) as client,
    ):
        options = {"query": {"limit": 5}, "timeout": 7}
        if has_body:
            options["body"] = payload
        result = getattr(client.routes, operation)(*args, **options)
        assert result == {"id": "a1"}
        assert calls[-1][:2] == (method, route + "?limit=5")
        assert (json.loads(calls[-1][3]) if has_body else calls[-1][3]) == (
            payload if has_body else b""
        )


def test_lease_is_renewed_while_idle_and_thread_stops(monkeypatch):
    monkeypatch.setitem(_LEASE_POLICY, "keepalive_ms", 20)
    renewed = threading.Event()
    caps = 0

    def respond(method, path, body):
        nonlocal caps
        if path == "/v1/capabilities":
            caps += 1
            if caps > 1:
                renewed.set()
        return compatible(method, path, body)

    with endpoint(respond) as (url, calls):
        client = Client.gateway(url).connect()
        try:
            assert renewed.wait(2), "an idle attached client must retain its lease"
            heartbeat = client._backend._heartbeat
        finally:
            client.close()
        assert not heartbeat.is_alive()
        assert calls[-1][:2] == ("DELETE", "/v1/clients/sdk-lease")
        assert len([c for c in calls if c[:2] == ("POST", "/v1/clients")]) == 1


def test_a_refused_keepalive_is_surfaced_without_sending_a_mutation(monkeypatch):
    monkeypatch.setitem(_LEASE_POLICY, "keepalive_ms", 20)
    caps = 0

    def respond(method, path, body):
        nonlocal caps
        if path == "/v1/capabilities":
            caps += 1
            if caps > 1:
                return 401, {"error": {"type": "unauthorized"}}
        return compatible(method, path, body) or (201, {"id": "unexpected"})

    with endpoint(respond) as (url, calls):
        with Client.gateway(url) as client:
            client._backend._heartbeat.join(2)
            with pytest.raises(TransportError, match="lease"):
                _create(client, title="must not be sent")
            with pytest.raises(TransportError, match="lease"):
                client.connect()
        assert not any(c[1] == "/v1/sessions" for c in calls)


def _eventually(predicate, seconds=2.0):
    deadline = time.monotonic() + seconds
    while not predicate():
        if time.monotonic() > deadline:
            return False
        time.sleep(0.005)
    return True


def _lease_of(call):
    return {name.lower(): value for name, value in call[2].items()}.get(
        "x-vis-client-id"
    )


def test_a_short_outage_keeps_the_lease(monkeypatch):
    # #8683: a keepalive in a gateway restart must not end a long-lived client.
    monkeypatch.setitem(_LEASE_POLICY, "keepalive_ms", 20)
    monkeypatch.setitem(_LEASE_POLICY, "touch_ms", 10)
    caps = 0

    def respond(method, path, body):
        nonlocal caps
        if path == "/v1/capabilities":
            caps += 1
            if 1 < caps <= 4:
                return 503, {"error": {"type": "unavailable"}}
        return compatible(method, path, body) or (200, {"id": "a1"})

    with endpoint(respond) as (url, calls):
        with Client.gateway(url) as client:
            assert _eventually(lambda: caps > 6), "the keepalive goes on"
            assert client._backend._heartbeat.is_alive()
            assert client.routes.post_automation_run("a1") == {"id": "a1"}
            run = next(c for c in calls if c[1] == "/v1/automations/a1/run")
            assert _lease_of(run) == "sdk-lease"
        assert len([c for c in calls if c[:2] == ("POST", "/v1/clients")]) == 1


def test_a_lease_that_the_gateway_lost_is_taken_again(monkeypatch):
    # #8683: a restarted gateway names the old lease, so the client takes a new one.
    monkeypatch.setitem(_LEASE_POLICY, "keepalive_ms", 20)
    unknown = _LEASE_POLICY["unknown_header"]
    leases = iter(["sdk-lease", "sdk-lease-2"])
    restarted = threading.Event()

    def respond(method, path, body):
        if path == "/v1/clients":
            result = 201, {"client_id": next(leases, "sdk-lease-3")}
        else:
            result = compatible(method, path, body) or (200, {"id": "a1"})
        if restarted.is_set():
            # The answer names the old lease, also to a request with the new one.
            return (*result, "application/json", {unknown: "sdk-lease"})
        return result

    with endpoint(respond) as (url, calls):
        client = Client.gateway(url).connect()
        try:
            restarted.set()
            assert _eventually(lambda: client._backend._lease == "sdk-lease-2")
            assert client.routes.post_automation_run("a1") == {"id": "a1"}
            run = next(c for c in calls if c[1] == "/v1/automations/a1/run")
            assert _lease_of(run) == "sdk-lease-2"
            time.sleep(0.1)
            assert client._backend._lease == "sdk-lease-2", (
                "a name of another lease is ignored"
            )
            assert client._backend._heartbeat.is_alive()
        finally:
            client.close()
        assert calls[-1][:2] == ("DELETE", "/v1/clients/sdk-lease-2")
        assert len([c for c in calls if c[:2] == ("POST", "/v1/clients")]) == 2


def test_a_lease_past_its_ttl_is_taken_again_when_the_gateway_answers(monkeypatch):
    # #8683: after a long outage the reaper retired the lease.
    monkeypatch.setitem(_LEASE_POLICY, "keepalive_ms", 20)
    monkeypatch.setitem(_LEASE_POLICY, "touch_ms", 10)
    monkeypatch.setitem(_LEASE_POLICY, "ttl_ms", 150)
    issued = []
    outage = threading.Event()

    def respond(method, path, body):
        if outage.is_set():
            return 503, {"error": {"type": "unavailable"}}
        if path == "/v1/clients":
            issued.append(f"sdk-lease-{len(issued) + 1}")
            return 201, {"client_id": issued[-1]}
        return compatible(method, path, body) or (200, {"id": "a1"})

    with endpoint(respond) as (url, calls):
        client = Client.gateway(url).connect()
        try:
            first = client._backend._lease
            outage.set()
            time.sleep(0.4)
            outage.clear()
            assert _eventually(lambda: client._backend._lease != first)
            assert client._backend._lease == issued[-1]
            assert client.routes.post_automation_run("a1") == {"id": "a1"}
        finally:
            client.close()


def test_a_lost_lease_with_application_extensions_is_surfaced(monkeypatch):
    # #8683: their registration belonged to the lost lease, so the client stops.
    monkeypatch.setitem(_LEASE_POLICY, "keepalive_ms", 20)
    unknown = _LEASE_POLICY["unknown_header"]
    restarted = threading.Event()

    def respond(method, path, body):
        result = compatible(method, path, body) or (201, {"id": "unexpected"})
        if restarted.is_set():
            return (*result, "application/json", {unknown: "sdk-lease"})
        return result

    with endpoint(respond) as (url, calls):
        with Client.gateway(url) as client:
            client._backend._client_extensions["s-1"] = SimpleNamespace(
                manifest=[{"name": "lookup"}], clear=lambda: None
            )
            restarted.set()
            client._backend._heartbeat.join(2)
            assert not client._backend._heartbeat.is_alive()
            with pytest.raises(TransportError, match="lease lost"):
                _create(client, title="must not be sent")
            with pytest.raises(TransportError, match="lease lost"):
                client.connect()
        assert not any(c[1] == "/v1/sessions" for c in calls)
        assert len([c for c in calls if c[:2] == ("POST", "/v1/clients")]) == 1


@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
@pytest.mark.parametrize("bound", [None, "session-one"])
@pytest.mark.parametrize(
    "name, resource, event_name",
    [
        ("events", "speech", "speech.job"),
        ("transcription_events", "voice", "voice.job"),
    ],
)
def test_all_job_streams_preserve_event_name_and_stop_on_terminal(
    is_async, bound, name, resource, event_name
):
    route = f"/v1/{resource}/jobs/job-one/events"

    def respond(verb, path, body):
        if result := compatible(verb, path, body):
            return result
        if verb != "GET" or path != route:
            return 404, {"error": f"unexpected {verb} {path}"}
        jobs = [
            {"id": "job-one", "phase": "running", "is_done": False},
            {"id": "job-one", "phase": "done", "is_done": True},
        ]
        return (
            200,
            b"".join(
                (f"event: {event_name}\ndata: " + json.dumps(job) + "\n\n").encode()
                for job in jobs
            ),
            "text/event-stream",
        )

    async def exercise_async(url):
        async with AsyncClient.gateway(url) as client, client.bind(session=bound):
            async with aclosing(
                getattr(aio.speech, name)("job-one", reconnects=0)
            ) as events:
                return [event async for event in events]

    with endpoint(respond) as (url, calls):
        if is_async:
            values = asyncio.run(exercise_async(url))
        else:
            with Client.gateway(url) as client, client.bind(session=bound):
                with closing(getattr(speech, name)("job-one", reconnects=0)) as events:
                    values = list(events)
        assert [v.type for v in values] == [event_name, event_name]
        assert values[-1].id == "job-one"
        assert values[-1].is_done
        assert sum(path == route for _, path, _, _ in calls) == 1


@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
@pytest.mark.parametrize(
    "name, resource", [("events", "speech"), ("transcription_events", "voice")]
)
def test_host_job_stream_stays_global_in_session_binding(is_async, name, resource):
    from base64 import b64encode

    from blockether.vis import _binding
    from blockether.vis._backend.host import HostBackend

    calls = []

    def request(frame):
        calls.append(json.loads(frame)["route"])
        job = json.dumps({"id": "job-one", "phase": "done", "is_done": True}).encode()
        return json.dumps({"status": 200, "content": b64encode(job).decode()})

    async def exercise_async():
        run = getattr(aio.speech, name)
        async with aclosing(run("job-one", reconnects=0)) as events:
            return [event async for event in events]

    backend = HostBackend(SimpleNamespace(request=request))
    with _binding.bind(_binding.Binding(backend, "host", session_id="session-one")):
        if is_async:
            values = asyncio.run(exercise_async())
        else:
            run = getattr(speech, name)
            with closing(run("job-one", reconnects=0)) as events:
                values = list(events)
    assert len(values) == 1 and values[0].is_done
    assert calls == [f"/v1/{resource}/jobs/job-one"]


@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
@pytest.mark.parametrize("sid", [None, "session-one"], ids=["global", "scoped"])
def test_job_stream_repairs_without_a_marker_id(is_async, sid):
    resource = "/v1/speech/jobs/job-one"

    def respond(verb, path, body):
        if result := compatible(verb, path, body):
            return result
        if path == resource + "/events":
            return (
                200,
                b'event: speech.job\ndata: {"is_elided":true}\n\n',
                "text/event-stream",
            )
        assert path == resource
        return 200, {"id": "job-one", "phase": "done", "is_done": True}

    async def exercise_async(url):
        async with AsyncClient.gateway(url) as client, client.bind(session=sid):
            async with aclosing(aio.speech.events("job-one", reconnects=0)) as events:
                return [event async for event in events]

    with endpoint(respond) as (url, calls):
        if is_async:
            jobs = asyncio.run(exercise_async(url))
        else:
            with Client.gateway(url) as client, client.bind(session=sid):
                with closing(speech.events("job-one", reconnects=0)) as events:
                    jobs = list(events)
        assert len(jobs) == 1 and jobs[0].is_done
        assert sum(path == resource for _, path, _, _ in calls) == 1


@pytest.mark.parametrize("incomplete", [False, True])
def test_activity_export_rejects_marked_partial_response(incomplete):
    # Regression #212: a transport can finish HTTP 200 after the stream was marked incomplete.
    text = b"ACTIVITY\n" + b"Complete retained operation details\n" * 3000
    if incomplete:
        text += b"\n\nINCOMPLETE EXPORT: Activity changed. Reload and retry.\n"
    route = "/v1/sessions/session-one/activity/history-one/export"

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        assert method == "GET" and path == route
        return 200, text, "text/plain; charset=utf-8"

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        if incomplete:
            with pytest.raises(ProtocolError, match="incomplete"):
                client.routes.get_session_activity_export("session-one", "history-one")
        else:
            response = client.routes.get_session_activity_export(
                "session-one", "history-one"
            )
            assert response.content == text
            assert len(response.content) > 65536
        assert len([c for c in calls if c[1] == route]) == 1


def _snapshot(manifest):
    head = json.dumps(manifest).encode()
    return (
        b"VISSNAP\0"
        + manifest["format_version"].to_bytes(4, "big")
        + len(head).to_bytes(4, "big")
        + head
        + b"x"
    )


def test_session_snapshot_export_and_restore_round_trip():
    data = _snapshot({"format_version": 4, "root_session_id": "S1"})

    def respond(method, path, body):
        if method == "GET":
            return 200, data, "application/octet-stream"
        return 201, {"id": "S2"}

    with (
        endpoint(respond, handshake=True) as (url, calls),
        Client.gateway(url) as client,
        client.bind(),
    ):
        assert _session(client, "S1").export() == data
        assert calls[-1][:2] == ("GET", "/v1/sessions/S1/snapshot")
        restored = Session.restore(data, group_id="G", key="k-1")
        assert restored.id == "S2"
        method, path, headers, body = calls[-1]
        assert (method, urlsplit(path).path) == ("POST", "/v1/sessions/actions/import")
        assert parse_qs(urlsplit(path).query) == {"group_id": ["G"], "key": ["k-1"]}
        assert body == data


def test_snapshot_info_reads_the_manifest_without_a_request():
    manifest = {"format_version": 4, "counts": {"sessions": 2}}
    with pytest.raises(ValueError, match="Unsupported"):
        Session.snapshot_manifest(_snapshot({"format_version": 3}))
    assert Session.snapshot_manifest(_snapshot(manifest)) == manifest
    assert asyncio.run(aio.Session.snapshot_manifest(_snapshot(manifest))) == manifest
    with pytest.raises(ValueError, match="not a Vis session snapshot"):
        Session.snapshot_manifest(b"not a snapshot")
    damaged = _snapshot(manifest)[:20]
    with pytest.raises(ValueError, match="damaged"):
        Session.snapshot_manifest(damaged)


def test_live_views_filter_by_placement_on_the_session_route():
    def respond(method, path, body):
        if path.startswith(("/v1/capabilities", "/v1/clients")):
            return compatible(method, path, body)
        return 200, {"live_views": {"views": []}}

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        assert View.list(placement="panel", session=_session(client, "s1")) == []
    sent = [
        (method, path)
        for method, path, _, _ in calls
        if not path.startswith(("/v1/capabilities", "/v1/clients"))
    ]
    assert sent == [("GET", "/v1/sessions/s1?include=live_views&placement=panel")]


def test_live_view_reads_one_app_and_the_archived_apps():
    # #421: a closed or archived app stays readable by its id.
    app = {
        "id": "app-1",
        "title": "Review",
        "nodes": [{"type": "thread", "id": "general", "messages": []}],
        "timeout_ms": 0,
        "channel_ids": ["tui"],
        "seq": 3,
        "created_at": 1,
        "placement": "attachment",
        "submissions": [],
        "is_archived": True,
        "is_closed": True,
    }

    def respond(method, path, body):
        if path.startswith(("/v1/capabilities", "/v1/clients")):
            return compatible(method, path, body)
        if path.startswith("/v1/sessions/s1/views/live/app-1"):
            return 200, {"view": app}
        return 200, {"live_views": {"views": [app]}}

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        session = _session(client, "s1")
        view = View.get("app-1", session=session)
        archived = View.list(placement="attachment", archived=True, session=session)
    assert (view.id, view.placement, view.is_archived, view.is_closed) == (
        "app-1",
        "attachment",
        True,
        True,
    )
    assert [item.id for item in archived] == ["app-1"]
    sent = [
        (method, path)
        for method, path, _, _ in calls
        if not path.startswith(("/v1/capabilities", "/v1/clients"))
    ]
    assert sent == [
        ("GET", "/v1/sessions/s1/views/live/app-1"),
        (
            "GET",
            "/v1/sessions/s1?include=live_views&placement=attachment&archived=true",
        ),
    ]


def test_global_apps_read_and_act_on_the_global_routes():
    # Global apps: a global app record carries scope, surfaces and settings keys;
    # a reader that did not know them could not read the app at all.
    app = {
        "id": "app-g",
        "title": "Build lights",
        "nodes": [{"type": "thread", "id": "general", "messages": []}],
        "timeout_ms": 0,
        "channel_ids": ["tui"],
        "seq": 2,
        "created_at": 1,
        "placement": "attachment",
        "key": "lights",
        "scope": "global",
        "is_persistent": False,
        "surfaces": {"inline": True, "session": "sidebar"},
        "settings_key": "app_ci_bot_lights",
        "shortcuts": [{"key": "r", "action": "refresh"}],
    }

    def respond(method, path, body):
        if path.startswith(("/v1/capabilities", "/v1/clients")):
            return compatible(method, path, body)
        if path.startswith("/v1/apps/app-g/actions"):
            action = json.loads(body)
            if action["action"] == "no-such-action":
                return 400, {
                    "error": {
                        "type": "vis/view-invalid-action",
                        "message": "unknown operator action",
                        "is_public": True,
                    }
                }
            return 200, {"is_accepted": True, **action}
        if path.startswith("/v1/apps/app-g"):
            return 200, {"view": app}
        return 200, {"views": [app]}

    with endpoint(respond) as (url, calls), Client.gateway(url):
        listed = View.list(scope="global", archived=True)
        view = View.get("app-g")
        answer = view.action({"action": "activate", "node_id": "general"})
        assert view.action("interrupt")["action"] == "interrupt"
        with pytest.raises(GatewayError, match="unknown operator action"):
            view.action("no-such-action")
    assert [item.id for item in listed] == ["app-g"]
    assert (view.scope, view.is_persistent, view.settings_key) == (
        "global",
        False,
        "app_ci_bot_lights",
    )
    assert answer["is_accepted"] and answer["node_id"] == "general"
    sent = [
        (method, path)
        for method, path, _, _ in calls
        if not path.startswith(("/v1/capabilities", "/v1/clients"))
    ]
    assert sent == [
        ("GET", "/v1/apps?archived=true"),
        ("GET", "/v1/apps/app-g"),
        ("POST", "/v1/apps/app-g/actions"),
        ("POST", "/v1/apps/app-g/actions"),
        ("POST", "/v1/apps/app-g/actions"),
    ]


def test_a_web_brand_is_checked_before_it_is_sent():
    def respond(method, path, body):
        if path.startswith(("/v1/capabilities", "/v1/clients")):
            return compatible(method, path, body)
        if method == "DELETE":
            return 204, b""
        return 200, json.loads(body) if body else {}

    link = {"icon": "git", "label": "Source", "href": "https://example.test/code"}
    with endpoint(respond) as (url, calls), Client.gateway(url):
        saved = brand.set(name="Acme", links=[link], theme={"base": "paper"})
        with pytest.raises(ValueError, match="href"):
            brand.set(href="javascript:alert(1)")
        with pytest.raises(ValueError, match="icon"):
            brand.set(links=[{**link, "icon": "no-such-icon"}])
        brand.clear()
        assert brand.get() == {}
    assert saved == {"name": "Acme", "links": [link], "theme": {"base": "paper"}}
    sent = [
        (method, path, body)
        for method, path, _, body in calls
        if not path.startswith(("/v1/capabilities", "/v1/clients"))
    ]
    assert [(method, path) for method, path, _ in sent] == [
        ("PUT", "/v1/web/brand"),
        ("DELETE", "/v1/web/brand"),
        ("GET", "/v1/web/brand"),
    ]
    assert json.loads(sent[0][2]) == saved


def test_group_is_get_or_create_and_sessions_join_it():
    held = []
    lost_race = {"left": 1}

    def respond(method, path, body):
        route = urlsplit(path).path
        if route == "/v1/session-groups" and method == "GET":
            if lost_race["left"]:
                return 200, {"project_id": "P", "groups": []}
            return 200, {"project_id": "P", "groups": held}
        if route == "/v1/session-groups":
            request = json.loads(body)
            if any(group["name"] == request["name"] for group in held):
                lost_race["left"] = 0
                return 409, {"error": {"code": "group-exists", "message": "x"}}
            held.append({"id": "G1", "project_id": "P", "archived_at": None, **request})
            lost_race["left"] = 0
            return 201, held[-1]
        if route == "/v1/sessions":
            return 201, {"id": "S1"}
        return 200, {"id": "S1", **json.loads(body)}

    with (
        endpoint(respond, handshake=True) as (url, calls),
        Client.gateway(url) as client,
        client.bind(),
    ):
        group = Group.ensure("Workflows", root="/srv/shop", color="blue")
        assert (group.id, group.name, group.color) == ("G1", "Workflows", "blue")
        assert json.loads(calls[-1][3]) == {
            "name": "Workflows",
            "root": "/srv/shop",
            "color": "blue",
        }
        # Another program created the group after the read: the 409 gives that group.
        lost_race["left"] = 1
        assert Group.ensure("Workflows", root="/srv/shop") == group
        assert [
            parse_qs(urlsplit(path).query)
            for method, path, _, _ in calls
            if method == "GET"
        ][-1] == {"root": ["/srv/shop"], "archived": ["include"]}
        session = _create(client, group=group, root="/srv/run-1", channel="app")
        assert json.loads(calls[-1][3]) == {
            "group_id": "G1",
            "root": "/srv/run-1",
            "channel": "app",
        }
        assert session.assign_group(None).group_id is None
        assert calls[-1][:2] == ("PUT", "/v1/sessions/S1/group")
        assert _session(client, "S1").assign_group("G1").group_id == "G1"
        with pytest.raises(ValueError, match="root or project_id"):
            Group.list()


def test_group_ensure_async_reuses_a_casefold_match_after_conflict():
    row = {"id": "G1", "project_id": "P", "name": "WORKFLOWS", "archived_at": 1}
    lost_race = False

    def respond(method, path, body):
        nonlocal lost_race
        parts = urlsplit(path)
        assert parts.path == "/v1/session-groups"
        if method == "POST":
            assert json.loads(body) == {"name": "Workflows", "project_id": "P"}
            lost_race = True
            return 409, {"error": {"type": "group-exists"}}
        assert parse_qs(parts.query) == {"project": ["P"], "archived": ["include"]}
        return 200, {"project_id": "P", "groups": [row] if lost_race else []}

    async def check(url):
        async with AsyncClient.gateway(url):
            group = await aio.Group.ensure("Workflows", project_id="P")
            assert group.id == "G1" and group.is_archived

    with endpoint(respond, handshake=True) as (url, calls):
        asyncio.run(check(url))
    assert [method for method, _, _, _ in calls] == ["GET", "POST", "GET"]


@pytest.mark.parametrize("asynchronous", [False, True])
@pytest.mark.parametrize("group_id", [None, "G1"])
def test_session_group_reads_live_membership_without_council(asynchronous, group_id):
    row = {"id": "G1", "project_id": "P", "name": "Release", "archived_at": 1}

    def respond(method, path, body):
        parts = urlsplit(path)
        if method == "GET" and parts.path == "/v1/sessions/S1":
            return 200, {"id": "S1", "project_id": "P", "group_id": group_id}
        if method == "GET" and parts.path == "/v1/session-groups":
            assert parse_qs(parts.query) == {"project": ["P"], "archived": ["include"]}
            return 200, {"project_id": "P", "groups": [{**row, "id": "other"}, row]}
        return 409, {"error": {"type": "disabled"}}

    def check(group):
        if group_id is None:
            assert group is None
        else:
            assert (
                group.id == group_id and group.name == "Release" and group.is_archived
            )

    async def acheck(url):
        async with AsyncClient.gateway(url) as client, client.bind(session="S1"):
            session = await aio.Session.current()
            check(await session.group())

    with endpoint(respond, handshake=True) as (url, calls):
        if asynchronous:
            asyncio.run(acheck(url))
        else:
            with Client.gateway(url) as client:
                check(_session(client, "S1").group())
    assert [urlsplit(path).path for _, path, _, _ in calls] == [
        "/v1/sessions/S1",
        *(["/v1/session-groups"] if group_id else []),
    ]


def test_agent_name_is_saved_locked_and_unlocked():
    held = {"name": "Vis", "locked": False}

    def respond(method, path, body):
        parts = urlsplit(path)
        if method == "POST" and parts.path == "/v1/settings":
            request = json.loads(body)
            if held["locked"] and "is_locked" not in request:
                return 409, {"error": {"type": "setting-locked", "message": "locked"}}
            held["name"] = request["value"]
            held["locked"] = request.get("is_locked", held["locked"])
        elif parts.path != "/v1/settings":
            return compatible(method, path, body)
        row = {"id": "agent_name", "type": "string", "value": held["name"]}
        return 200, {
            "items": {"agent_name": {"setting": row}}
        } if method == "GET" else row

    with (
        endpoint(respond, handshake=True) as (url, calls),
        Client.gateway(url) as client,
        client.bind(),
    ):
        assert machine.agent_name() == "Vis"
        assert parse_qs(urlsplit(calls[-1][1]).query) == {"global_ids": ["agent_name"]}
        assert machine.set_agent_name("  Ada ") == "Ada"
        assert json.loads(calls[-1][3]) == {
            "scope": "global",
            "id": "agent_name",
            "action": "value",
            "value": "Ada",
        }
        assert machine.set_agent_name("Acme", locked=True) == "Acme"
        assert json.loads(calls[-1][3])["is_locked"] is True
        # A rename without the lock argument is the rename of a client: refused.
        with pytest.raises(GatewayError) as error:
            machine.set_agent_name("Other")
        assert (error.value.status, error.value.code) == (409, "setting-locked")
        assert machine.agent_name() == "Acme"
        assert machine.set_agent_name("Acme", locked=False) == "Acme"
        assert json.loads(calls[-1][3])["is_locked"] is False
        assert machine.set_agent_name("Free") == "Free"
        with pytest.raises(TypeError, match="must be text"):
            machine.set_agent_name(7)
        with pytest.raises(TypeError, match="True, False or None"):
            machine.set_agent_name("Ada", locked="yes")


@pytest.mark.parametrize("environment", [None, "lambda-eu"])
def test_machine_name_reads_saves_and_removes_the_setting(environment):
    saved = {"name": None}

    def respond(method, path, body):
        parts = urlsplit(path)
        if method == "POST" and parts.path == "/v1/settings":
            request = json.loads(body)
            saved["name"] = request.get("value")
        elif parts.path != "/v1/settings":
            return compatible(method, path, body)
        row = {
            "id": "machine_name",
            "type": "string",
            "value": environment or saved["name"] or "",
        }
        return 200, {
            "items": {"machine_name": {"setting": row}}
        } if method == "GET" else row

    with (
        endpoint(respond, handshake=True) as (url, calls),
        Client.gateway(url) as client,
        client.bind(),
    ):
        assert machine.name() == environment
        assert parse_qs(urlsplit(calls[-1][1]).query) == {
            "global_ids": ["machine_name"]
        }
        # The environment of the gateway wins: the answer is the name in effect.
        assert machine.set_name("  Studio Mac ") == (environment or "Studio Mac")
        assert json.loads(calls[-1][3]) == {
            "scope": "global",
            "id": "machine_name",
            "action": "value",
            "value": "Studio Mac",
        }
        assert machine.name() == (environment or "Studio Mac")
        assert machine.clear_name() == environment
        assert json.loads(calls[-1][3]) == {
            "scope": "global",
            "id": "machine_name",
            "action": "inherit",
        }
        with pytest.raises(TypeError, match="text or None"):
            machine.set_name(7)


def _ready(sid="s"):
    event = {"type": "subscription.ready", "session_id": sid, "cursor": 0}
    return b"data: " + json.dumps(event).encode() + b"\n\n"


def _idle_stream(opened, heartbeat=None):
    """Answer an SSE route that sends `subscription.ready`, then stays quiet."""

    def write(out):
        out.write(_ready())
        out.flush()
        opened.set()
        for _ in range(300):
            time.sleep(0.05)
            if heartbeat is not None:
                out.write(heartbeat)
                out.flush()

    def respond(method, path, body):
        return compatible(method, path, body) or (200, write, "text/event-stream")

    return respond


def test_close_from_another_thread_stops_an_idle_stream_at_once():
    # #485: close from a timer thread returned only at the socket read timeout,
    # and the stream connected again after the close.
    opened = threading.Event()
    with endpoint(_idle_stream(opened)) as (url, calls):
        with Client.gateway(url, timeout=5) as client:
            seen = []
            with closing(_session(client, "s").events(retry_delay=0)) as events:
                timer = threading.Timer(0.3, events.close)
                timer.start()
                started = time.monotonic()
                seen.extend(event.type for event in events)
                elapsed = time.monotonic() - started
                timer.join()
                events.close()
            assert seen == ["subscription.ready"]
            assert elapsed < 1.5
            assert sum("/v1/events?" in row[1] for row in calls) == 1
            assert not client._backend._streams


@pytest.mark.parametrize("is_async", [False, True], ids=["sync", "async"])
def test_idle_timeout_ends_the_iteration_without_an_exception(is_async):
    # #485: a caller needs a documented way to stop a quiet stream.
    opened = threading.Event()
    respond = _idle_stream(opened, heartbeat=b": ping\n\n")

    async def exercise_async(url):
        async with (
            AsyncClient.gateway(url, timeout=5) as client,
            client.bind(session="s"),
        ):
            session = await aio.Session.current()
            async with aclosing(session.events(idle_timeout=0.4)) as stream:
                return [event.type async for event in stream]

    with endpoint(respond) as (url, _):
        started = time.monotonic()
        if is_async:
            seen = asyncio.run(exercise_async(url))
        else:
            with Client.gateway(url, timeout=5) as client:
                with closing(_session(client, "s").events(idle_timeout=0.4)) as events:
                    seen = [event.type for event in events]
        elapsed = time.monotonic() - started
        assert seen == ["subscription.ready"]
        assert 0.4 <= elapsed < 2


def test_task_events_and_ready_validate_rows_for_their_session():
    task = {
        "id": "t1",
        "session_id": "s1",
        "kind": "mcp",
        "name": "t1 server.read",
        "state": "running",
        "origin": {},
        "started_at": 1,
        "view_ids": [],
        "detached": False,
    }
    frame = {"type": "task.started", "session_id": "s1", "seq": 2, "task": task}
    assert Event.from_wire(frame).data["task"] == task
    ready = {
        "type": "subscription.ready",
        "session_id": "s1",
        "cursor": 1,
        "tasks_seq": 2,
        "tasks": [task],
    }
    assert Event.from_wire(ready).data == {"tasks_seq": 2, "tasks": [task]}
    with pytest.raises(ProtocolError, match="invalid Task event"):
        Event.from_wire({**frame, "task": {**task, "session_id": "s2"}})
    with pytest.raises(ProtocolError, match="invalid Task snapshot"):
        Event.from_wire({**ready, "tasks": [{**task, "kind": "not-a-task"}]})


def test_async_iteration_and_task_cancellation_close_the_stream():
    # #485: a cancelled async reader closes its own stream promptly.
    opened = threading.Event()
    broken_pipe = threading.Event()

    def respond(method, path, body):
        if setup := compatible(method, path, body):
            return setup

        def write(out):
            try:
                out.write(_ready())
                out.flush()
                opened.set()
                for _ in range(50):
                    time.sleep(0.02)
                    out.write(b": heartbeat\n\n")
                    out.flush()
            except ConnectionError:
                broken_pipe.set()

        return 200, write, "text/event-stream"

    async def check(url):
        async with (
            AsyncClient.gateway(url, timeout=5) as client,
            client.bind(session="s"),
        ):
            session = await aio.Session.current()
            seen = []
            first = asyncio.Event()

            async def receive():
                async with aclosing(session.events()) as stream:
                    async for event in stream:
                        seen.append(event.type)
                        first.set()

            task = asyncio.create_task(receive())
            try:
                await asyncio.wait_for(first.wait(), timeout=1)
            finally:
                task.cancel()
                with pytest.raises(asyncio.CancelledError):
                    await asyncio.wait_for(task, timeout=1)
            assert seen == ["subscription.ready"]
            assert await asyncio.to_thread(broken_pipe.wait, 1)

    with endpoint(respond) as (url, _):
        asyncio.run(check(url))


def test_async_client_close_releases_a_reading_stream():
    opened = threading.Event()
    respond = _idle_stream(opened, heartbeat=b": ping\n\n")

    async def exercise(url):
        async with (
            AsyncClient.gateway(url, timeout=5) as client,
            client.bind(session="s"),
        ):
            session = await aio.Session.current()
            stream = session.events()
            assert (await anext(stream)).type == "subscription.ready"
            reading = asyncio.create_task(anext(stream, None))
            await asyncio.sleep(0)
            await asyncio.wait_for(client.close(), timeout=1)
            assert await asyncio.wait_for(reading, timeout=1) is None
            assert not client._backend._streams

    with endpoint(respond) as (url, _):
        asyncio.run(exercise(url))
