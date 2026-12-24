"""Council's session-bound SDK, using the existing HTTP fixture."""

import base64
import json
from types import SimpleNamespace
from urllib.parse import urlsplit

import pytest
from blockether.vis import Client, Council, Model, Session, _binding, errors
from blockether.vis._backend.host import HostBackend
from blockether.vis._contracts import validate
from test_client import compatible, endpoint


def test_council_session_handle_and_thread_workflow():
    publications = []

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions/A/council":
            return 200, {"activation_id": "active-1", "space_ids": ["project-1"]}
        if method == "POST":
            request = json.loads(body)
            publications.append(request)
            validate("council", "publish", request)
            assert "?" not in path
            assert request["activation_id"] == "active-1"
            assert request["idempotency_key"]
            assert "author_session_id" not in request
            return 200, {
                "entry_id": 142,
                "thread_id": 142,
                "space_id": "project-1",
                "content": request["content"],
                "author_session_id": "A",
                "created_at": 1,
                "source": "sdk",
                "ping": [],
            }
        if "/threads" in path:
            return 200, {
                "entries": [
                    {
                        "thread_id": 142,
                        "title": "API",
                        "author_session_id": "A",
                        "created_at": 1,
                    }
                ],
                "after": 142,
                "has_more": False,
            }
        return 200, {"entries": [], "after": 0, "has_more": False}

    with (
        endpoint(respond) as (url, calls),
        Client.gateway(url) as client,
        client.bind(session="A"),
    ):
        council = Council()
        root = council.publish("API change", title="API\n")
        assert root.entry_id == root.thread_id == 142
        assert council.threads().entries[0].thread_id == root.thread_id
        assert council.read(thread_id=root.thread_id).entries == ()
        council.publish(
            "Works",
            thread_id=root.thread_id,
            ping=[],
            idempotency_key="retry",
        )
        common = {
            "activation_id": "active-1",
        }
        assert publications == [
            {
                **common,
                "space_id": "project-1",
                "content": "API change",
                "title": "API\n",
                "idempotency_key": publications[0]["idempotency_key"],
            },
            {
                **common,
                "content": "Works",
                "thread_id": root.thread_id,
                "ping": [],
                "idempotency_key": "retry",
            },
        ]
        with pytest.raises(ValueError, match="ping"):
            council.publish("Wrong", ping={"paths": ["a.txt"]})
        assert len(publications) == 2
        assert not hasattr(council, "owners")
        with pytest.raises(TypeError):
            council.publish("Wrong", parent_id=142)
        assert sum(path == "/v1/sessions/A/council" for _, path, _, _ in calls) == 1
        assert not any("/turns" in path for _, path, _, _ in calls)


@pytest.mark.parametrize("activation", [None, "ended-activation"])
def test_council_wakes_its_bound_session_between_turns(activation):
    # #202: a retained extension/SDK handle needs neither a target nor a fresh activation.
    publications = []

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions/A/council":
            return 200, {"activation_id": activation, "space_ids": ["G"]}
        assert method == "POST" and path == "/v1/sessions/A/council/wake"
        request = json.loads(body)
        validate("council", "wake", request)
        publications.append(request)
        return 200, {
            "entry_id": 1,
            "thread_id": 1,
            "space_id": "G",
            "content": request["content"],
            "author_session_id": "A",
            "created_at": 1,
            "source": "sdk",
            "ping": ["A"],
        }

    with (
        endpoint(respond) as (url, calls),
        Client.gateway(url) as client,
        client.bind(session="A"),
    ):
        council = Council()
        entry = council.wake("Build finished", idempotency_key="build-1")
        assert entry.ping == ("A",)
        assert council.wake("Build finished", idempotency_key="build-1") == entry
        assert (
            publications
            == [
                {
                    "content": "Build finished",
                    "space_id": "G",
                    "idempotency_key": "build-1",
                }
            ]
            * 2
        )
        assert sum(path == "/v1/sessions/A/council" for _, path, _, _ in calls) == 1
        with pytest.raises(TypeError):
            council.wake("Wrong target", session_id="B")


def test_council_explicit_group_and_read_only_handle():
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path.startswith("/v1/sessions/A/council?"):
            return 200, {"activation_id": None, "space_ids": ["G"]}
        return 200, {"entries": [], "after": 0, "has_more": False}

    with (
        endpoint(respond) as (url, calls),
        Client.gateway(url) as client,
        client.bind(session="A"),
    ):
        council = Council("G")
        assert not council.threads().has_more
        assert not council.read(after=4, limit=2).has_more
        assert all(
            "space_id=G" in path for _, path, _, _ in calls if "/council" in path
        )


@pytest.mark.parametrize("activation", [None, "original-run"])
def test_bound_default_group_is_not_resolved_again(activation):
    binding = {"activation_id": activation, "space_ids": ["original"]}

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions/A/council":
            return 200, dict(binding)
        return 200, {"entries": [], "after": 0, "has_more": False}

    with (
        endpoint(respond) as (url, calls),
        Client.gateway(url) as client,
        client.bind(session="A"),
    ):
        council = Council()
        assert any("/council" in path for _, path, _, _ in calls)
        binding.update(activation_id="later-run", space_ids=["later-space"])
        assert council.space_id == "original"
        council.read()
        council.threads()
        assert sum(path == "/v1/sessions/A/council" for _, path, _, _ in calls) == 1
        assert all(
            "space_id=original" in path
            for _, path, _, _ in calls
            if "/council/" in path
        )


def test_default_council_leaves_the_log_of_a_thread_to_the_gateway():
    spaces = ["G"]

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if urlsplit(path).path == "/v1/sessions/A/council":
            return 200, {"activation_id": None, "space_ids": spaces}
        return 200, {"entries": [], "after": 0, "has_more": False}

    with (
        endpoint(respond) as (url, calls),
        Client.gateway(url) as client,
        client.bind(session="A"),
    ):
        Council().read()
        assert "space_id=G" in calls[-1][1]
        Council().read(thread_id=7)
        assert "space_id" not in calls[-1][1]
        Council("G").read(thread_id=7)
        assert "space_id=G" in calls[-1][1]
        spaces.append("H")
        council = Council()
        assert council.space_id is None
        council.read()
        assert "space_id" not in calls[-1][1]


def _publish_stub(entry):
    def respond(method, path, body):
        if reply := compatible(method, path, body):
            return reply
        if path == "/v1/sessions/A/council":
            return 200, {"activation_id": "active", "space_ids": ["G"]}
        assert (method, path) == ("POST", "/v1/sessions/A/council/entries")
        assert "kind" not in json.loads(body)
        return 200, entry

    return respond


def test_entry_decoder_does_not_invent_missing_authorship():
    entry = {"entry_id": 1, "thread_id": 1, "space_id": "G", "content": "x"}
    with (
        endpoint(_publish_stub(entry)) as (url, _),
        Client.gateway(url) as client,
        client.bind(session="A"),
    ):
        with pytest.raises((ValueError, errors.ProtocolError)):
            Council().publish("x")


def test_publish_names_the_task_of_each_continued_subagent():
    entry = {
        "entry_id": 1,
        "thread_id": 1,
        "space_id": "session:A",
        "content": "Go on",
        "author_session_id": "A",
        "created_at": 1,
        "source": "sdk",
        "ping": ["child"],
        "tasks": [{"id": "a1", "session_id": "child"}],
    }
    with (
        endpoint(_publish_stub(entry)) as (url, _),
        Client.gateway(url) as client,
        client.bind(session="A"),
    ):
        receipt = Council().publish("Go on", ping=["child"])
        assert [(task.id, task.session_id) for task in receipt.tasks] == [
            ("a1", "child")
        ]


def test_required_reply_and_automatic_return_notification():
    publications = []

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions/A/council":
            return 200, {"activation_id": "active", "space_ids": ["G"]}
        request = json.loads(body)
        publications.append(request)
        validate("council", "publish", request)
        entry = {
            "entry_id": len(publications),
            "thread_id": 1,
            "space_id": "G",
            "content": request["content"],
            "author_session_id": "A",
            "created_at": 1,
            "source": "sdk",
            "ping": ["B"],
        }
        if request.get("reply_required"):
            entry.update(
                reply_required=True, replies=[{"session_id": "B", "state": "pending"}]
            )
        else:
            entry["reply_to"] = request["reply_to"]
        return 200, entry

    with (
        endpoint(respond) as (url, _),
        Client.gateway(url) as client,
        client.bind(session="A"),
    ):
        council = Council()
        request = council.publish("Evidence?", ping=["B"], reply_required=True)
        assert request.reply_required
        assert request.replies[0].state == "pending"
        reply = council.publish("Unknown", reply_to=request.entry_id)
        assert reply.reply_to == request.entry_id
        assert "ping" not in publications[1]
        assert "thread_id" not in publications[1]
        with pytest.raises(ValueError):
            council.publish("Wrong", reply_required="true")


def test_message_identifier_domains():
    wire = {
        "entry_id": 4,
        "thread_id": 4,
        "space_id": "G",
        "content": "Evidence and uncertainty",
        "author_session_id": "A",
        "created_at": 1,
        "source": "sdk",
        "ping": [],
    }
    with (
        endpoint(_publish_stub(wire)) as (url, _),
        Client.gateway(url) as client,
        client.bind(session="A"),
    ):
        council = Council()
        entry = council.publish("Evidence and uncertainty")
        assert entry.entry_id == entry.thread_id == 4
        with pytest.raises(TypeError):
            council.publish("Retired", kind="informational")
        for invalid in (None, 0, -1, True, 1.5, "4"):
            with pytest.raises((TypeError, ValueError)):
                council.get(invalid)
        wire["id"] = wire.pop("entry_id")
        with pytest.raises((ValueError, errors.ProtocolError)):
            council.publish("Old name")


@pytest.mark.parametrize("scope", [None, {"turn": 2, "iter": 3, "next_form": 4}])
def test_source_identity(scope):
    source = {
        "session_id": "session-soul",
        "scope": scope,
        "session_state_id": "session-state",
        "session_turn_soul_id": "turn-soul",
        "session_turn_state_id": "turn-state",
        "session_turn_iteration_id": "iteration",
        "tool_call_id": "call",
    }
    wire = {
        "entry_id": 8,
        "thread_id": 8,
        "space_id": None,
        "author_session_id": "session-soul",
        "content": "Python execution failed at t2/i3/f4",
        "created_at": 1,
        "source": "host",
        "source_ref": source,
        "ping": [],
    }
    with (
        endpoint(_publish_stub(wire)) as (url, _),
        Client.gateway(url) as client,
        client.bind(session="A"),
    ):
        entry = Council().publish("Failure")
    assert entry.source_ref.session_turn_soul_id == "turn-soul"
    assert entry.source_ref.session_turn_state_id == "turn-state"
    assert entry.source_ref.session_turn_iteration_id == "iteration"
    assert entry.source_ref.tool_call_id == "call"
    assert entry.source_ref.turn == (2 if scope else None)
    assert entry.source_ref.iteration == (3 if scope else None)
    assert entry.source_ref.form == (4 if scope else None)
    assert entry.space_id is None
    with pytest.raises(ValueError):
        validate(
            "council",
            "publish",
            {"content": "Report", "source_ref": source},
        )


def _host_reply(status, value):
    content = base64.b64encode(json.dumps(value).encode()).decode()
    headers = {"content-type": "application/json"}
    return json.dumps({"status": status, "headers": headers, "content": content})


def _host_binding(request, session_id=None):
    def contract_problems(name, definition, value):
        from blockether.vis._contracts import problems

        with _binding.bind(None):
            return problems(name, definition, json.loads(value))

    door = SimpleNamespace(request=request, contract_problems=contract_problems)
    return _binding.bind(
        _binding.Binding(HostBackend(door), "host", session_id=session_id)
    )


def test_extension_council_wakes_its_bound_session_through_the_host(monkeypatch):
    # #405: an extension uses the engine Council through its host door, without a token.

    frames = []

    def request(frame):
        frame = json.loads(frame)
        frames.append(frame)
        if frame["route"] == "/v1/sessions/A/council":
            return _host_reply(200, {"activation_id": None, "space_ids": ["G"]})
        validate("council", "wake", frame["body"])
        return _host_reply(
            200,
            {
                "entry_id": 1,
                "thread_id": 1,
                "space_id": "G",
                "content": frame["body"]["content"],
                "author_session_id": "A",
                "created_at": 1,
                "source": "sdk",
                "ping": ["A"],
            },
        )

    with _host_binding(request, "A"):
        entry = Council().wake("Build finished", idempotency_key="build-1")
        assert Session.current().id == "A"
    assert entry.ping == ("A",)
    assert [(frame["method"], frame["route"]) for frame in frames] == [
        ("GET", "/v1/sessions/A/council"),
        ("POST", "/v1/sessions/A/council/wake"),
    ]
    assert frames[1]["body"]["idempotency_key"] == "build-1"


def test_extension_host_refusal_raises_gateway_error(monkeypatch):
    # #405: the host refuses a change to a session that the extension does not own.

    refusal = {"error": {"type": "forbidden-session", "message": "Not yours"}}
    with (
        _host_binding(lambda frame: _host_reply(403, refusal)),
        pytest.raises(errors.PermissionDenied, match="forbidden-session"),
    ):
        Session.get("B")


def test_extension_sessions_create_and_models_go_through_the_host(monkeypatch):
    # #405: vis.sessions and vis.models send each SDK request through the host door.

    frames = []
    create_bodies = []
    session = {"id": "N", "title": None, "status": "idle"}

    def request(frame):
        frame = json.loads(frame)
        frames.append((frame["method"], frame["route"], frame.get("query")))
        if frame["method"] == "POST" and frame["route"] == "/v1/sessions":
            create_bodies.append(frame["body"])
            return _host_reply(201, session)
        if frame["route"] == "/v1/models":
            return _host_reply(200, {"models": []})
        raise AssertionError(frame)

    with _host_binding(request):
        assert Session.create().id == "N"
        assert Session.create(is_child=False).id == "N"
        assert Session.create(is_child=True).id == "N"
        assert Model.list() == []
    assert create_bodies == [{}, {"is_child": False}, {"is_child": True}]
    assert frames == [
        ("POST", "/v1/sessions", None),
        ("POST", "/v1/sessions", None),
        ("POST", "/v1/sessions", None),
        ("GET", "/v1/models", None),
    ]


@pytest.mark.parametrize("create_options", [{}, {"is_child": True}])
def test_extension_run_creates_a_session_and_runs_one_turn(monkeypatch, create_options):
    # #405: check that the session and turn options reach separate requests.

    replies = {
        ("POST", "/v1/sessions"): (201, {"id": "N"}),
        ("POST", "/v1/sessions/N/turns"): (200, {"turn_id": "T", "seq": 0}),
        ("GET", "/v1/sessions/N/turns/T"): (200, {"status": "completed"}),
    }
    bodies = {}

    def request(frame):
        frame = json.loads(frame)
        key = (frame["method"], frame["route"])
        if "body" in frame:
            bodies[key] = frame["body"]
        return _host_reply(*replies[key])

    with _host_binding(request):
        session = Session.create(provider="p", model="m", **create_options)
        turn = session.run("Do it", timeout=5, title="x")
    assert turn["status"] == "completed"
    assert bodies[("POST", "/v1/sessions")] == {
        "provider": "p",
        "model": "m",
        **create_options,
    }
    turn_body = bodies[("POST", "/v1/sessions/N/turns")]
    assert (turn_body["request"], turn_body["title"]) == ("Do it", "x")
    assert "is_child" not in turn_body


def test_extension_council_refuses_without_a_host_session():

    with _host_binding(None), pytest.raises(errors.NoSession):
        Council()


def test_ping_all_with_required_reply_shows_the_gateway_refusal():
    message = 'ping="all" cannot require a reply. Name the sessions that must answer: ping=[session_id, ...].'

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions/A/council":
            return 200, {"activation_id": "active", "space_ids": ["G"]}
        request = json.loads(body)
        assert request["ping"] == "all" and request["reply_required"] is True
        refusal = {"type": "invalid-request", "message": message, "is_public": True}
        return 400, {"error": refusal}

    with (
        endpoint(respond) as (url, _),
        Client.gateway(url) as client,
        client.bind(session="A"),
    ):
        with pytest.raises(errors.GatewayError, match=r"ping=\[session_id, \.\.\.\]"):
            Council().publish("Everyone answer", ping="all", reply_required=True)
