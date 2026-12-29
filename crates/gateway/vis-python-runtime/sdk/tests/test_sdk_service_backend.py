"""Check the runtime package SDK's call lifetime and wire payloads."""

import asyncio
import base64
import json
from concurrent.futures import ThreadPoolExecutor
from contextvars import copy_context
from threading import get_ident

import pytest
from blockether import vis
from blockether.vis import _binding, _contracts, aio, errors
from blockether.vis._backend._extension_services import ServiceBackend
from sdk_fixture import both
from test_agents import _task_page, council_compatible, task_status


def test_sdk_services_follow_the_active_call_only():
    backend = ServiceBackend()
    seen = []

    def exchange(call, service, payload):
        seen.append((call, service, payload))
        shape = _contracts.schema("extension-host")["x-vis-services"][service]
        assert not _contracts._local_problems(
            "extension-host", shape["payload"]["$ref"].split("/", 2)[2], payload
        )
        return None

    with pytest.raises(errors.NotBound):
        vis.state.get("message")
    with backend.activate("demo", {"call": "first"}, *both(exchange)):
        old = copy_context()
        assert vis.state.get("message", "missing") == "missing"
        asyncio.run(aio.state.set("message", {"text-with-dash": "Ada"}))
        with ThreadPoolExecutor(max_workers=1) as pool, pytest.raises(errors.NoCall):
            pool.submit(old.run, vis.state.get, "message").result()
    with pytest.raises(errors.NoCall):
        old.run(vis.state.get, "message")
    with backend.activate("demo", {"call": "next"}, *both(exchange)):
        with pytest.raises(errors.NoCall):
            old.run(vis.state.get, "message")
        assert vis.context.env("MISSING", "fallback") == "fallback"
    assert seen == [
        ("first", "state-get", {"key": "message"}),
        ("first", "state-set", {"key": "message", "value": {"text-with-dash": "Ada"}}),
        ("next", "env", "MISSING"),
    ]


def test_extension_call_context_carries_the_nested_session_id():
    backend = ServiceBackend()

    def exchange(*_args):
        return None

    with backend.activate("demo", {"call": "first"}, *both(exchange)):
        assert _binding.current.get().session_id is None
    with backend.activate(
        "demo", {"call": "next", "context": {"session": {"id": "s-1"}}}, *both(exchange)
    ):
        assert _binding.current.get().session_id == "s-1"


@pytest.mark.parametrize("is_async", [False, True])
def test_package_forms_relay_nested_validators_to_the_asking_call(is_async):
    backend = ServiceBackend()
    stages = []

    def exchange(call, service, payload):
        assert (call, service) == ("first", "input-cancel")
        operation = payload["op"]
        stages.append(operation)
        if operation == "open":
            assert payload["validators"] == {"note": 1}
            assert "validate" not in str(payload["request"])
            return {"id": "request"}
        assert payload["id"] == "request"
        if operation == "validate":
            assert payload["validation_id"] == "check"
            assert payload["verdict"] == "Try again"
            return {"is_validated": True}
        if "validate" not in stages:
            return {
                "validation": {
                    "id": "check",
                    "field": "note",
                    "index": 0,
                    "value": "No",
                    "values": {"note": "No"},
                }
            }
        return {"is_submitted": True, "values": {"note": "Yes"}}

    def check(value, values):
        assert value == values["note"] == "No"
        assert vis.context.call_env() == {"CHECK": "first"}
        return "Try again"

    def calls(call, service, payload):
        if service == "hook-env":
            return {"CHECK": call}
        return exchange(call, service, payload)

    field = vis.ui.plaintext("note", label="Note", validate=check)
    form = vis.ui.section("group", field)
    with backend.activate(
        "demo", {"call": "first", "context": {"session": {"id": "s-1"}}}, *both(calls)
    ):
        result = (
            asyncio.run(aio.hitl.ask("Review", form))
            if is_async
            else vis.hitl.ask("Review", form)
        )
        assert result["note"] == "Yes"
    assert stages == ["open", "poll", "validate", "poll"]


@pytest.mark.parametrize("is_async", [False, True])
def test_package_forms_keep_plain_input_receipts(is_async):
    backend = ServiceBackend()
    seen = []

    def exchange(call, service, payload):
        assert call == "first"
        assert service == "input-cancel"
        shape = _contracts.schema("extension-host")["x-vis-services"][service]
        assert not _contracts._local_problems(
            "extension-host", shape["payload"]["$ref"].split("/", 2)[2], payload
        )
        seen.append(payload["op"])
        if payload["op"] == "open":
            assert payload["request"]["nodes"][0]["name"] == "note"
            return {"id": "request"}
        assert payload["id"] == "request"
        return {"is_submitted": True, "values": {"note": "Yes"}}

    with backend.activate(
        "demo",
        {"call": "first", "context": {"session": {"id": "s-1"}}},
        *both(exchange),
    ):
        field = vis.ui.plaintext("note", label="Note")
        answer = (
            asyncio.run(aio.hitl.ask("Review", field))
            if is_async
            else vis.hitl.ask("Review", field)
        )
        assert answer.is_submitted
        assert answer["note"] == "Yes"
    assert seen == ["open", "poll"]


def test_package_view_calls_refuse_wrong_reload_handler_before_exchange():
    backend = ServiceBackend()

    def no_exchange(*_):
        pytest.fail("The worker must not send undeclared callbacks to Vis")

    def action(event):
        pass

    def open_another(app):
        pass

    backend.bind_view_actions(
        {"app_actions/send": action, "apps/another": open_another}
    )
    with backend.activate(
        "demo",
        {"call": "first", "context": {"session": {"id": "s-1"}}},
        *both(no_exchange),
    ):
        app = vis.ui.app("Review", vis.ui.button("send", "Send"), key="review")
        with pytest.raises(TypeError, match="app's declared open callback"):
            vis.View.attach(app, on_event=action, on_reload=open_another)
    with pytest.raises(LookupError, match="no longer listens"):
        backend.view_action("app_actions/send", {"event": {"view_id": "unknown"}})


def test_package_view_relay_dispatches_a_local_callback_in_a_new_call():
    backend = ServiceBackend()
    calls = []

    def exchange(call, service, payload):
        assert (call, service) == ("first", "live")
        assert payload["is_worker_listener"] is True
        assert "on_event" not in payload
        return {"view_id": "review-view", "is_open": True}

    context = {"session": {"id": "s-1"}}
    with backend.activate(
        "demo", {"call": "first", "context": context}, *both(exchange)
    ):
        app = vis.ui.app("Review", vis.ui.button("send", "Send"), key="review")
        vis.View.attach(app, on_event=lambda event: calls.append(event.node_id))
    payload = {"event": {"view_id": "review-view", "type": "click", "node_id": "send"}}
    with backend.activate(
        "demo", {"call": "next", "context": context}, *both(exchange)
    ):
        backend.view_action("view_event", payload)
        with pytest.raises(LookupError, match="no longer listens"):
            backend.view_action("app_actions/send", payload)
    assert calls == ["send"]


@pytest.mark.parametrize("is_async", [False, True])
def test_package_council_task_observer_uses_the_call_thread(is_async):
    backend = ServiceBackend()
    owner = get_ident()
    reads = []
    completed = task_status(
        "a1", "done", {"session_id": "child", "status": "completed"}
    )

    def exchange(call, service, payload):
        assert call == "first" and get_ident() == owner
        if service == "contract-problems":
            schema, rule, value = payload
            return _contracts._local_problems(schema, rule, value)
        assert service == "gateway-request"
        method, route = payload["method"], payload["route"]
        if compatible := council_compatible(method, route, payload.get("body")):
            status, value = compatible
        elif route.endswith("/agents/run"):
            status, value = 200, [{"id": "a1", "session_id": "child"}]
        elif route.endswith("/events-since"):
            reads.append(route)
            status, value = _task_page([completed["task"]])
        elif route.endswith("/tasks/a1"):
            status, value = 200, completed
        else:
            raise AssertionError(route)
        return {
            "status": status,
            "content": base64.b64encode(json.dumps(value).encode()).decode(),
        }

    async def run():
        (child,) = (
            await aio.Council().run(
                [{"title": "Check the contract", "task": "Check the contract"}]
            )
            if is_async
            else vis.Council().run(
                [{"title": "Check the contract", "task": "Check the contract"}]
            )
        )
        assert (await asyncio.wait_for(child, 3)).status == "completed"

    with backend.activate(
        "demo",
        {"call": "first", "context": {"session": {"id": "leader"}}},
        *both(exchange),
    ):
        with pytest.raises(errors.NotSupported, match=r"Use await aio\.Council\.run"):
            vis.Council().run(
                [{"title": "Check the contract", "task": "Check the contract"}]
            )
        asyncio.run(run())
    assert reads == ["/v1/sessions/leader/events-since"]
