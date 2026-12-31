"""Apps from an SDK program: the HTTP app door, app shortcuts and `run`.

A live recorder exercises the session and global producer routes over HTTP.
The tests do not start an engine or call a model.
"""

import asyncio
import json
import threading
import time
from queue import Empty, Queue

import pytest
from blockether.vis import AsyncClient, Client, View, aio, errors, ui
from blockether.vis._contracts import validate
from blockether.vis.testing import LiveRecorder, LocalBackend
from contract_requests import request_errors
from test_attachments import attachment_gateway as attachment_gateway
from test_attachments import invoke
from test_client import compatible, endpoint


class Gateway:
    """Translate public HTTP calls into human actions on a live recorder."""

    def __init__(self):
        self.engine = LiveRecorder(view_id="app-1")
        self.calls = []
        self.questions = Queue()
        self.opened = 0
        self.down = 0
        self.is_stale = False

    def attach(self, spec, *, owner=None, global_=False, **options):
        with self.client.bind(session=None if global_ else "s-1", extension=owner):
            return View.attach(spec, **options)

    def envelopes(self, op):
        return [row for row in self.calls if row["op"] == op]

    def _hear(self, event):
        if event["type"] == "validate":
            self.questions.put_nowait(event)

    def respond(self, method, path, raw):
        from urllib.parse import parse_qs, urlsplit

        if setup := compatible(method, path, raw):
            return setup
        route = urlsplit(path)
        query = parse_qs(route.query)
        body = json.loads(raw) if raw else {}
        base = (
            "/v1/views/live"
            if route.path.startswith("/v1/views/live")
            else "/v1/sessions/s-1/views/live"
        )
        tail = route.path.removeprefix(base).split("/")[1:]
        if not tail and method == "POST":
            envelope = {
                "op": "open",
                "view": {k: v for k, v in body.items() if k != "validators"},
                "validators": body.get("validators", []),
            }
            if envelope["view"].get("placement") == "global":
                envelope["view"].update(placement="attachment", scope="global")
            elif envelope["view"].get("placement") == "session":
                envelope["view"]["placement"] = "panel"
        elif tail[-1] == "events":
            envelope = {
                "op": "events",
                "after": int(query.get("after", [0])[0]),
                "timeout_ms": 0,
            }
        elif len(tail) >= 2 and tail[-2] == "watch":
            envelope = {
                "op": "unwatch" if method == "DELETE" else "watch_result",
                "watch_id": tail[-1],
                "timeout_ms": int(query.get("wait_ms", [0])[0]),
            }
        elif method == "PATCH":
            envelope = {
                "op": "patch",
                "patch": {"ops": body["ops"]},
                **({"validators": body["validators"]} if "validators" in body else {}),
            }
        elif tail[-1] == "close":
            envelope = {"op": "close", "ending": body}
        else:
            envelope = {"op": tail[-1], **body}
        self.calls.append(envelope)
        if self.down:
            self.down -= 1
            return 503, {
                "error": {
                    "type": "gateway-unavailable",
                    "message": "Temporarily unavailable",
                }
            }
        if self.is_stale and envelope["op"] == "events":
            return 404, {
                "error": {"type": "view-not-found", "message": "View not found"}
            }
        if envelope["op"] == "open":
            self.is_stale = False
        if envelope["op"] == "validated":
            self.engine.host_live(json.dumps(envelope))
            return 200, {"is_accepted": True}
        if envelope["op"] == "events":
            with_stream = query.get("include_validations") == ["true"]
            if with_stream:

                def write(out):
                    after = envelope["after"]
                    for _ in range(500):
                        data = json.loads(
                            self.engine.host_live(
                                json.dumps({**envelope, "after": after})
                            )
                        )
                        events = data.get("events", [])
                        while True:
                            try:
                                events.append(self.questions.get_nowait())
                            except Empty:
                                break
                        for event in events:
                            out.write(
                                b"event: view.event\ndata: "
                                + json.dumps(event).encode()
                                + b"\n\n"
                            )
                            out.flush()
                            after = event.get("seq", after)
                        if not data.get("is_open", True) or self.is_stale:
                            return
                        if not events:
                            out.write(b": ping\n\n")
                            out.flush()
                        time.sleep(0.01)

                return 200, write, "text/event-stream"
            return 200, json.loads(self.engine.host_live(json.dumps(envelope)))
        try:
            if envelope["op"] == "open":
                result = json.loads(self.engine.live(json.dumps(envelope), self._hear))
            else:
                result = json.loads(self.engine.host_live(json.dumps(envelope)))
        except (ValueError, RuntimeError, errors.VisError):
            if envelope["op"] not in {"open", "patch"}:
                raise
            return 400, {
                "error": {"type": "invalid-request", "message": "SDK request refused"}
            }
        if envelope["op"] == "open":
            answer = {
                "view_id": "app-1",
                "is_open": True,
                "events_cursor": self.engine._cursor,
                "view": {**json.loads(self.engine.view_json()), "id": "app-1"},
            }
            # `calls` holds an open before the engine has it. A press before that is lost.
            self.opened += 1
            return 201, answer
        if envelope["op"] == "state":
            return 200, {"view": json.loads(self.engine.view_json())}
        return 200, result


@pytest.fixture
def open_gateway():
    from contextlib import ExitStack

    with ExitStack() as scope:

        def create(factory=Gateway):
            gateway = factory()
            url, gateway.requests = scope.enter_context(endpoint(gateway.respond))
            gateway.client = Client.gateway(url).connect()
            scope.callback(gateway.client.close)
            return gateway

        yield create


def app(**options):
    return ui.app(
        "Review",
        ui.button("go", label="Go"),
        key="review",
        shortcuts=[ui.app.shortcut("r", "refresh", label="Refresh")],
        **options,
    )


def wait_for(predicate, seconds=30.0):
    deadline = time.monotonic() + seconds
    while time.monotonic() < deadline:
        if predicate():
            return True
        time.sleep(0.01)
    return False


def test_the_request_that_opens_an_app_follows_the_contract(open_gateway):
    gateway = open_gateway()
    spec = app(
        header=[ui.status("state", "Ready")],
        icon="review",
        settings_name="review",
        description="Diffs",
    )
    view = gateway.attach(spec, owner="bot")
    (sent,) = [
        (method, path, body)
        for method, path, _, body in gateway.requests
        if method == "POST" and path.endswith("/views/live")
    ]
    assert json.loads(sent[2])["shortcuts"][0]["key"] == "r"
    assert request_errors(*sent) == []
    view.close()


def test_shortcut_builder_follows_the_contract():
    for key in ("r", "A", "?", "Enter", "ArrowUp"):
        validate("view", "shortcut", ui.app.shortcut(key, "next"))
    pressed = ui.app.shortcut("Space", node_id="go", label="Press Go")
    assert pressed == {"key": "Space", "node_id": "go", "label": "Press Go"}
    validate("view", "shortcut", pressed)
    with pytest.raises(TypeError, match="list"):
        ui.app("Review", ui.button("go", label="Go"), shortcuts="r")


@pytest.mark.parametrize("is_patch", [False, True])
def test_invalid_builder_declaration_surfaces_gateway_message(open_gateway, is_patch):
    kind = "patch" if is_patch else "live-view"
    code = f"vis/view-invalid-{kind}"
    message = "node bad /variant - unknown button variant"

    class ViewGateway(Gateway):
        def respond(self, method, path, raw):
            if raw and b'"not-a-variant"' in raw:
                self.rejected = json.loads(raw)
                return 400, {
                    "error": {"type": code, "message": message, "is_public": True}
                }
            return super().respond(method, path, raw)

    gateway = open_gateway(ViewGateway)
    invalid = ui.button("bad", "Bad", variant="not-a-variant")
    if is_patch:
        view = gateway.attach(app())
        with pytest.raises(errors.GatewayError, match=message):
            view.add(invalid)
        assert gateway.rejected["ops"][0]["node_spec"] == invalid
        view.close()
    else:
        with gateway.client.bind(session="s-1"):
            with pytest.raises(errors.GatewayError, match=message):
                View.open("Invalid", invalid)
        assert gateway.rejected["nodes"] == [invalid]


def test_session_attach_opens_the_app_over_the_sdk_route(open_gateway):
    gateway = open_gateway()
    handle = gateway.attach(app(), owner="review-bot")
    assert isinstance(handle, View) and handle.id == "app-1"
    method, path, _, body = gateway.requests[2]
    assert (method, path) == ("POST", "/v1/sessions/s-1/views/live")
    assert json.loads(body)["shortcuts"] == [
        {"key": "r", "action": "refresh", "label": "Refresh"}
    ]
    handle.set_shortcuts([ui.app.shortcut("n", "next")])
    assert gateway.engine._view["shortcuts"] == [{"key": "n", "action": "next"}]
    handle.set_shortcuts([])
    assert "shortcuts" not in gateway.engine._view


def test_an_app_note_reaches_the_view_and_a_blank_text_removes_it(open_gateway):
    # The model reads the newest note of an app with the next user message.
    gateway = open_gateway()
    handle = gateway.attach(app(), owner="bot")
    handle.set_agent_note("  Card 3 is done  ")
    op = gateway.envelopes("patch")[-1]["patch"]["ops"][0]
    assert op == {"op": "agent-note", "text": "  Card 3 is done  "}
    validate("view", "live_op", op)
    assert gateway.engine._view["agent_note"] == "Card 3 is done"
    handle.set_agent_note(" ")
    assert "agent_note" not in gateway.engine._view
    sent = len(gateway.calls)
    with pytest.raises(errors.GatewayError, match="invalid-request"):
        handle.set_agent_note(3)
    with pytest.raises(errors.GatewayError, match="invalid-request"):
        handle.set_agent_note("x" * 4001)
    assert len(gateway.calls) == sent + 2
    handle.close()


def test_on_event_streams_on_a_daemon_thread_until_the_app_closes(open_gateway):
    gateway = open_gateway()
    before = set(threading.enumerate())
    seen = []
    handle = gateway.attach(app(), owner="bot", on_event=seen.append)
    poller = next(
        t for t in set(threading.enumerate()) - before if t.name == "vis-view-events"
    )
    assert poller.daemon
    assert gateway.engine.press_shortcut("r") == {
        "is_accepted": True,
        "action": "shortcut",
        "view_id": gateway.engine.view_id,
        "key": "r",
    }
    assert wait_for(lambda: seen)
    assert (seen[0].type, seen[0].action, seen[0].key) == ("shortcut", "refresh", "r")
    gateway.engine.activate("go")
    assert wait_for(lambda: len(seen) == 2)
    assert seen[1].type == "activate" and seen[1].node_id == "go"
    assert any(
        headers.get("Accept") == "text/event-stream"
        for _, path, headers, _ in gateway.requests
        if "/events?" in path
    )
    handle.close()
    poller.join(5)
    assert not poller.is_alive()


def test_a_failing_callback_is_logged_and_polling_goes_on(caplog, open_gateway):
    gateway = open_gateway()
    seen = []

    def callback(event):
        seen.append(event)
        if len(seen) == 1:
            raise RuntimeError("first event breaks")

    handle = gateway.attach(app(), owner="bot", on_event=callback)
    gateway.engine.press_shortcut("r")
    assert wait_for(lambda: seen)
    gateway.engine.press_shortcut("r")
    assert wait_for(lambda: len(seen) == 2)
    assert "an event callback failed" in caplog.text
    assert "first event breaks" in caplog.text
    # The person sees the failure in the Log panel of the app, with its trace.
    (entry,) = gateway.engine._view["log"]
    assert entry["level"] == "error" and "first event breaks" in entry["message"]
    assert "Traceback" in entry["detail"] and "callback" in entry["detail"]
    validate("view", "log_entry", entry)
    handle.close()


class LogRefusingGateway(Gateway):
    def _hear(self, event):
        if event["type"] == "validate":
            self.questions.put_nowait(event)

    def respond(self, method, path, raw):
        if method == "PATCH" and any(
            op["op"] == "log" for op in json.loads(raw)["ops"]
        ):
            return 503, {
                "error": {"type": "gateway-unavailable", "message": "Gateway is away"}
            }
        return super().respond(method, path, raw)


def test_a_failing_callback_whose_log_cannot_be_sent_stops_no_other_callback(
    caplog, open_gateway
):
    # CRAP audit A13: a failed log push must not raise out of the failure handler.
    gateway = open_gateway(LogRefusingGateway)
    second = []

    def breaks(event):
        raise RuntimeError("callback breaks")

    handle = gateway.attach(app(), owner="bot", on_event=breaks)
    handle.on_event(second.append)
    gateway.engine.press_shortcut("r")
    assert wait_for(lambda: second)
    gateway.engine.press_shortcut("r")
    assert wait_for(lambda: len(second) == 2)
    assert "did not reach its log" in caplog.text
    handle.close()


def test_a_long_log_detail_reaches_the_host_before_any_cut(open_gateway):
    # Review audit (goal 4b41c770): the SDK cut the detail to the entry bound and
    # dropped a `password=` label; the host then could not redact the value tail.
    gateway = open_gateway()
    handle = gateway.attach(app(), owner="bot")
    detail = "a" * 7990 + "password=" + "Z" * 400 + "b" * 7700
    handle.log("Failed", level="error", detail=detail).flush()
    op = gateway.envelopes("patch")[-1]["patch"]["ops"][-1]
    assert op["detail"] == detail
    validate("view", "live_op", op)
    handle.log("Huge", level="error", detail="c" * 100_000).flush()
    op = gateway.envelopes("patch")[-1]["patch"]["ops"][-1]
    validate("view", "live_op", op)
    handle.close()


def test_canvas_controls_reach_the_host_for_validation(open_gateway):
    gateway = open_gateway()
    handle = gateway.attach(ui.app("Board", ui.canvas("board")), owner="bot")
    with pytest.raises(errors.GatewayError, match="invalid-request"):
        handle["board"].set(pattern="stripes").flush()
    assert gateway.envelopes("patch")[-1]["patch"]["ops"][-1]["pattern"] == "stripes"
    handle.close()


def test_run_rejects_an_awaitable_return_value(open_gateway):
    gateway = open_gateway()
    handle = gateway.attach(app(), owner="bot")

    async def inappropriate(event):
        raise AssertionError("a synchronous callback must not run this coroutine")

    def callback(event):
        # This is a plain function, so registration-time detection alone cannot work.
        handle.close()
        return inappropriate(event)

    gateway.engine.press_shortcut("r")
    with pytest.raises(TypeError, match="returned an awaitable"):
        handle.run(callback)


@pytest.mark.parametrize("name", ["flush", "run"])
def test_async_app_calls_report_public_keyword_errors(name):
    args = (str,) if name == "run" else ()
    with LocalBackend() as backend, backend.bind(session_id="s-1"):
        handle = View.attach(app())
        with pytest.raises(TypeError) as sync_error:
            getattr(handle, name)(*args, unknown=True)
        handle.close()

    async def exercise():
        with LocalBackend() as backend, backend.bind(session_id="s-1"):
            handle = await aio.View.attach(app())
            with pytest.raises(TypeError) as async_error:
                await getattr(handle, name)(*args, unknown=True)
            await handle.close()
        return str(async_error.value)

    assert str(sync_error.value) == asyncio.run(exercise())
    assert f"View.{name}()" in str(sync_error.value)
    assert "unknown" in str(sync_error.value)


def test_run_serves_events_until_the_callback_returns_false(open_gateway):
    gateway = open_gateway()
    handle = gateway.attach(app(), owner="bot")
    threading.Timer(0.05, gateway.engine.press_shortcut, ["r"]).start()
    seen = []
    started = time.monotonic()
    served = handle.run(lambda event: seen.append(event.action) or False)
    assert time.monotonic() - started < 2
    assert (served, seen) == (1, ["refresh"])
    handle.close()
    assert handle.run(lambda event: None) == 0


def test_gateway_readiness_reuses_a_pending_handle_and_keeps_event_delivery(
    open_gateway,
):
    from concurrent.futures import wait

    gateway = open_gateway()
    view = gateway.attach(app(), owner="bot")
    first, second = view.changed(), view.changed()
    assert wait([first, second], timeout=0.02).not_done == {first, second}
    for _ in range(50):
        gateway.engine.press_shortcut("r")
    assert first.result(timeout=30) == second.result(timeout=30) == "event"
    events = view.events()
    assert len(events) == 50
    assert len({event.seq for event in events}) == 50
    assert view.events() == []
    assert len(gateway.envelopes("watch")) == 1
    pending = view.changed()
    assert pending.cancel()
    assert wait_for(lambda: gateway.envelopes("unwatch"))
    closing = view.changed()
    view.close()
    assert closing.result(timeout=30) == "closed"


def test_a_client_extension_callback_opens_its_app_over_the_session_door(
    attachment_gateway,
):
    receipt = invoke(attachment_gateway, lambda: View.attach(app()))
    assert receipt["status"] == "success", receipt
    assert any(
        method == "POST" and path == "/v1/sessions/s/views/live"
        for method, path, *_ in attachment_gateway[-1]
    )


def test_separate_app_wrappers_observe_the_same_owned_view(open_gateway):
    from concurrent.futures import wait

    gateway = open_gateway()
    # The recorder has one app. The two SDK wrappers mirror the same owned view.
    first = gateway.attach(app(), owner="bot")
    second = gateway.attach(app(), owner="bot")
    handles = {first.changed(), second.changed()}
    try:
        assert wait_for(lambda: gateway.envelopes("watch_result"))
        assert all(not handle.done() for handle in handles)
    finally:
        first.close()
    assert wait(handles, timeout=30).done == handles
    assert {handle.result() for handle in handles} == {"closed"}


def test_recorder_press_shortcut_refuses_unbound_keys_and_closed_apps():
    recorder = LiveRecorder(object())
    recorder.host_live(json.dumps({"op": "open", "view": app()}))
    assert recorder.press_shortcut("x") == {
        "is_accepted": False,
        "action": "shortcut",
        "view_id": "test-live-view",
        "reason": "unbound",
    }
    recorder.host_live(json.dumps({"op": "close", "view_id": "test-live-view"}))
    assert recorder.press_shortcut("r")["reason"] == "closed"


def test_recorder_press_shortcut_presses_a_node_like_the_engine():
    # Live apps D5: a node shortcut presses its node and answers the node id.
    view = app()
    view["nodes"].append(
        {"id": "off", "type": "button", "label": "Off", "is_disabled": True}
    )
    view["shortcuts"] = [
        {"key": "Enter", "node_id": "go"},
        {"key": "d", "node_id": "off"},
    ]
    recorder = LiveRecorder(object())
    recorder.host_live(json.dumps({"op": "open", "view": view}))
    pressed = {"action": "activate", "view_id": "test-live-view"}
    assert recorder.press_shortcut("Enter") == {
        "is_accepted": True,
        **pressed,
        "node_id": "go",
    }
    assert recorder.press_shortcut("d") == {
        "is_accepted": False,
        **pressed,
        "reason": "disabled",
    }
    assert [(e["type"], e["node_id"]) for e in recorder._events] == [("activate", "go")]
    assert recorder.node("go")["clicks"] == 1


def test_recorder_select_queues_one_select_event_with_the_row_ids():
    # Live apps D3: the owner hears an accepted selection.
    view = app()
    view["nodes"].append(
        {
            "id": "t",
            "type": "table",
            "is_selectable": True,
            "columns": [{"id": "n", "label": "N"}],
            "rows": [{"id": "r1", "cells": ["1"]}, {"id": "r2", "cells": ["2"]}],
        }
    )
    heard = []
    recorder = LiveRecorder(object())
    recorder.host_live(json.dumps({"op": "open", "view": view}))
    recorder._listener = heard.append
    recorder.select("t", ["r2"])
    assert [(e["type"], e["node_id"], e["item_ids"]) for e in recorder._events] == [
        ("select", "t", ["r2"])
    ]
    event = ui.ViewEvent._from_wire(heard[0])
    assert (event.type, event.node_id, event.item_ids) == ("select", "t", ["r2"])


def test_the_recorder_answers_and_tells_an_action_as_the_gateway():
    """Authors test against these records, so each one has the fields of the schema."""
    view = app()
    view["nodes"] += [
        {"id": "port", "type": "plaintext", "label": "Port"},
        {"id": "send", "type": "button", "label": "Send", "action": "submit"},
        {"id": "talk", "type": "thread", "messages": []},
    ]
    heard = []
    recorder = LiveRecorder(object())
    recorder._validate_wait_s = 0.01
    recorder.host_live(json.dumps({"op": "open", "view": view, "validators": ["port"]}))
    recorder._listener = heard.append
    answers = {
        "activate": recorder.activate("go"),
        "change": recorder.change("port", "80"),
        "shortcut": recorder.press_shortcut("r"),
        "draft": recorder._operator(
            {"action": "draft", "node_id": "talk", "body": "a"}
        ),
        "submit": recorder.submit("send"),
    }
    for action, answer in answers.items():
        validate("gateway", "view_outcome", answer)
        assert (answer["action"], answer["view_id"]) == (action, "test-live-view")
    assert "submit" not in [event["type"] for event in heard]
    assert [event["type"] for event in heard] == [
        "activate",
        "change",
        "shortcut",
        "draft",
        "validate",
    ]
    for event in heard:
        validate("gateway", "sdk_view_event", event)


def digits(value):
    return None if str(value).isdigit() else "must be digits"


def port_app():
    return ui.app(
        "Ports",
        ui.plaintext("port", label="Port", validate=digits),
        ui.button("send", label="Send", action="submit"),
        key="ports",
    )


def test_validators_run_in_the_extension_before_the_host_accepts_a_submit():
    # The validation function stays with the producer; only the node id crosses.
    with LocalBackend() as backend, backend.bind(session_id="s-1"):
        view = View.attach(port_app())
        recorder = backend.live_view(view.id)
        opened = recorder.said[0]
        assert opened["validators"] == ["port"]
        assert "validate" not in json.dumps(opened["view"])
        assert recorder.submit("send", {"port": "abc"}) == {
            "is_accepted": False,
            "action": "submit",
            "view_id": view.id,
            "reason": "invalid",
            "errors": {"port": "must be digits"},
        }
        assert recorder.submit("send", {"port": "8080"})["is_accepted"]
        assert all(event.type != "validate" for event in view.events())


def test_a_raising_or_false_validator_refuses_with_the_host_wording():
    def boom(value):
        raise RuntimeError("no network")

    with LocalBackend() as backend, backend.bind(session_id="s-1"):
        view = View.attach(
            ui.app(
                "Fields",
                ui.plaintext("a", label="A", validate=boom),
                ui.plaintext("b", label="B", validate=lambda v: False),
                ui.plaintext("c", label="C", validate=lambda v, values: None),
                ui.button("send", label="Send", action="submit"),
            )
        )
        result = backend.live_view(view.id).submit(
            "send", {"a": "x", "b": "y", "c": "z"}
        )
        assert result["errors"] == {
            "a": "could not be validated: no network",
            "b": "is not valid",
        }
        assert backend.live_view(view.id).submit("send", {"a": ""})["is_accepted"]


def test_the_app_door_answers_a_validate_question_and_never_calls_on_event(
    open_gateway,
):
    gateway = open_gateway()
    heard = []
    view = gateway.attach(port_app(), on_event=heard.append)
    assert gateway.engine.submit("send", {"port": "x1"})["errors"] == {
        "port": "must be digits"
    }
    (answer,) = gateway.envelopes("validated")
    assert answer["request_id"] and answer["errors"] == {"port": "must be digits"}
    assert heard == []
    view.close()


def test_a_submit_without_an_owner_answer_is_refused():
    recorder = LiveRecorder(object())
    recorder.host_live(
        json.dumps(
            {
                "op": "open",
                "validators": ["port"],
                "view": ui.app(
                    "Ports",
                    ui.plaintext("port", label="Port"),
                    ui.button("send", label="Send", action="submit"),
                    key="ports",
                ),
            }
        )
    )
    assert recorder.submit("send", {"port": "80"}) == {
        "is_accepted": False,
        "action": "submit",
        "view_id": "test-live-view",
        "reason": "invalid",
        "errors": {"send": "The app did not answer. Try again."},
    }


def test_a_submit_asks_the_owner_outside_the_recorder_lock():
    # The listener takes the app lock, as `Runner.dispatch` does, while a producer
    # holds that lock and patches: a question under the recorder lock hung both.
    recorder = LiveRecorder(object())
    recorder.host_live(
        json.dumps(
            {
                "op": "open",
                "validators": ["port"],
                "view": ui.app(
                    "Ports",
                    ui.plaintext("port", label="Port"),
                    ui.button("send", label="Send", action="submit"),
                    key="ports",
                ),
            }
        )
    )
    app_lock = threading.Lock()
    entered = threading.Event()

    def listener(event):
        if event["type"] == "validate":
            with app_lock:
                recorder.host_live(
                    json.dumps(
                        {
                            "op": "validated",
                            "request_id": event["request_id"],
                            "errors": {"port": "must be digits"},
                        }
                    )
                )

    def producer():
        with app_lock:
            entered.set()
            time.sleep(0.2)
            patch = {"ops": [{"op": "set", "node_id": "port", "label": "Port 2"}]}
            recorder.host_live(json.dumps({"op": "patch", "patch": patch}))

    recorder._listener = listener
    thread = threading.Thread(target=producer, daemon=True)
    thread.start()
    entered.wait(5)
    answers = []
    submitter = threading.Thread(
        target=lambda: answers.append(recorder.submit("send", {"port": "x"})),
        daemon=True,
    )
    submitter.start()
    submitter.join(5)
    thread.join(5)
    assert not submitter.is_alive() and not thread.is_alive(), "the recorder deadlocked"
    assert answers == [
        {
            "is_accepted": False,
            "action": "submit",
            "view_id": "test-live-view",
            "reason": "invalid",
            "errors": {"port": "must be digits"},
        }
    ]
    assert recorder.node("port")["label"] == "Port 2"


class RestartingGateway(Gateway):
    """A gateway that can restart: it drops its owner and starts its events at 0."""

    def __init__(self):
        super().__init__()
        self.down = 0
        self.is_stale = False

    def restart(self):
        with self.engine._condition:
            self.engine._events = []
            self.engine._cursor = 0
            self.down = 2
            self.is_stale = True


def test_an_adopting_owner_gets_no_old_event(monkeypatch, open_gateway):
    # Live apps D8: a second program that opens the same key reads from its open.
    gateway = open_gateway()
    first = gateway.attach(app(), owner="bot")
    for _ in range(3):
        gateway.engine.activate("go")
    seen = []
    gateway.attach(app(), owner="bot", on_event=seen.append)
    assert wait_for(lambda: gateway.envelopes("events"))
    assert gateway.envelopes("events")[0]["after"] == 3
    gateway.engine.activate("go")
    assert wait_for(lambda: seen)
    time.sleep(0.05)
    assert [e.type for e in seen] == ["activate"]
    first.close()


@pytest.mark.parametrize("flavor", ["sync", "async"])
def test_the_door_opens_a_keyed_app_again_after_a_restart(flavor, caplog, open_gateway):
    # Live apps D6: the poll waits for the gateway, opens the app again and reads
    # only the events after that open.
    if flavor == "async":

        async def exercise():
            gateway = RestartingGateway()
            seen = asyncio.Queue()
            with endpoint(gateway.respond) as (url, _):
                async with AsyncClient.gateway(url) as client:
                    async with client.bind(session="s-1", extension="bot"):
                        handle = await aio.View.attach(app(), on_event=seen.put_nowait)
                        gateway.engine.activate("go")
                        assert (
                            await asyncio.wait_for(seen.get(), 30)
                        ).type == "activate"
                        gateway.restart()
                        assert await asyncio.to_thread(
                            wait_for, lambda: gateway.opened == 2
                        )
                        assert (
                            gateway.envelopes("open")[1] == gateway.envelopes("open")[0]
                        )
                        gateway.engine.activate("go")
                        assert (
                            await asyncio.wait_for(seen.get(), 30)
                        ).type == "activate"
                        await handle.close()

        asyncio.run(exercise())
        assert "not reachable" in caplog.text
        return

    gateway = open_gateway(RestartingGateway)
    seen = []
    handle = gateway.attach(app(), owner="bot", on_event=seen.append)
    gateway.engine.activate("go")
    assert wait_for(lambda: len(seen) == 1)
    gateway.restart()
    assert wait_for(lambda: gateway.opened == 2)
    assert gateway.envelopes("open")[1] == gateway.envelopes("open")[0]
    gateway.engine.activate("go")
    assert wait_for(lambda: len(seen) == 2)
    assert [e.type for e in seen] == ["activate", "activate"]
    assert "not reachable" in caplog.text
    handle.set_shortcuts([ui.app.shortcut("n", "next")])
    assert gateway.engine._view["shortcuts"] == [{"key": "n", "action": "next"}]
    handle.close()


def test_a_keyless_app_stops_its_poll_after_a_restart(open_gateway):
    gateway = open_gateway(RestartingGateway)
    keyless = ui.app("Review", ui.button("go", label="Go"))
    before = set(threading.enumerate())
    gateway.attach(keyless, owner="bot", on_event=lambda e: None)
    poller = next(
        t for t in set(threading.enumerate()) - before if t.name == "vis-view-events"
    )
    gateway.restart()
    poller.join(5)
    assert not poller.is_alive()
    assert len(gateway.envelopes("open")) == 1


def test_the_poll_stops_when_its_client_has_ended(open_gateway):
    # #8683: a closed client, or one that lost its lease for good, never answers.
    gateway = open_gateway(RestartingGateway)
    before = set(threading.enumerate())
    gateway.attach(app(), owner="bot", on_event=lambda e: None)
    poller = next(
        t for t in set(threading.enumerate()) - before if t.name == "vis-view-events"
    )
    gateway.client.close()
    poller.join(5)
    assert not poller.is_alive()


def test_a_validated_input_added_by_patch_declares_its_validator(open_gateway):
    # Live apps D4b: validators follow the node tree, also after the open.
    gateway = open_gateway()
    recorder = gateway.engine
    handle = gateway.attach(
        ui.app("Ports", ui.button("send", label="Send", action="submit"), key="p"),
        on_event=lambda event: None,
    )
    handle.add(ui.plaintext("port", label="Port", validate=digits))
    patched = [e for e in gateway.calls if e["op"] == "patch"][-1]
    assert patched["validators"] == ["port"]
    assert "validate" not in json.dumps(patched["patch"])
    assert recorder.submit("send", {"port": "abc"})["errors"] == {
        "port": "must be digits"
    }
    handle.drop("port")
    assert [e for e in gateway.calls if e["op"] == "patch"][-1]["validators"] == []
    assert recorder.submit("send", {})["is_accepted"] is True


def test_a_dropped_container_drops_the_validators_of_its_inputs(open_gateway):
    # Live apps D4b: a container takes its validated inputs with it. An input that
    # comes back with the same id is not judged by the old validator.
    gateway = open_gateway()
    recorder = gateway.engine
    handle = gateway.attach(
        ui.app("Ports", ui.button("send", label="Send", action="submit"), key="p"),
        on_event=lambda event: None,
    )
    handle.add(
        ui.flex(
            "net",
            ui.plaintext("port", label="Port", validate=digits),
            ui.flex("deep", ui.plaintext("host", label="Host", validate=digits)),
        )
    )
    patches = lambda: [e for e in gateway.calls if e["op"] == "patch"]  # noqa: E731
    assert set(patches()[-1]["validators"]) == {"host", "port"}
    handle.drop("net")
    assert patches()[-1]["validators"] == []
    assert "port" not in handle and "host" not in handle
    handle.add(ui.plaintext("port", label="Port"))
    handle.add(ui.plaintext("zip", label="Zip", validate=digits))
    assert patches()[-1]["validators"] == ["zip"]
    assert recorder.submit("send", {"port": "abc"})["is_accepted"] is True


def test_the_door_opens_an_app_again_with_its_current_validators(
    monkeypatch, open_gateway
):
    gateway = open_gateway(RestartingGateway)
    handle = gateway.attach(app(), owner="bot", on_event=lambda e: None)
    handle.add(ui.plaintext("port", label="Port", validate=digits))
    assert gateway.envelopes("patch")[-1]["validators"] == ["port"]
    gateway.restart()
    assert wait_for(lambda: gateway.opened == 2)
    assert gateway.envelopes("open")[1]["validators"] == ["port"]
    handle.close()


def test_invalid_shortcuts_reach_the_host(open_gateway):
    r = ui.app.shortcut("r", "refresh")
    for shortcuts in (
        [r, r],
        [ui.app.shortcut("r")],
        [{"key": "r", "action": "a", "when": "x"}],
    ):
        gateway = open_gateway()
        declaration = ui.app("A", ui.button("go", label="Go"), shortcuts=shortcuts)
        with pytest.raises(errors.GatewayError, match="invalid-request"):
            gateway.attach(declaration)
        assert gateway.envelopes("open")[-1]["view"]["shortcuts"] == shortcuts
    gateway = open_gateway()
    handle = gateway.attach(app(), owner="bot")
    sent = len(gateway.calls)
    with pytest.raises(errors.GatewayError, match="invalid-request"):
        handle.set_shortcuts([r, r])
    assert len(gateway.calls) == sent + 1
    handle.close()


def test_attach_app_opens_a_global_app_over_the_global_door(open_gateway):
    # Global apps: an SDK program opens an app of no session through POST /v1/views/live.
    gateway = open_gateway()
    seen = []
    handle = gateway.attach(
        app(is_persistent=False, scope="global"),
        global_=True,
        owner="bot",
        on_event=seen.append,
    )
    assert isinstance(handle, View) and handle.id == "app-1"
    view = gateway.envelopes("open")[0]["view"]
    assert (view["scope"], view["key"], view["is_persistent"]) == (
        "global",
        "review",
        False,
    )
    assert gateway.requests[2][:2] == ("POST", "/v1/views/live")
    gateway.engine.press_shortcut("r")
    assert wait_for(lambda: seen)
    assert all(
        path.startswith("/v1/views/live")
        for _, path, _, _ in gateway.requests[2:]
        if not path.startswith("/v1/clients")
    )
    handle.close()


def test_attach_app_marks_a_declaration_global_and_refuses_a_session_app(open_gateway):
    gateway = open_gateway()
    gateway.attach(app(), owner="bot", global_=True).close()
    assert gateway.envelopes("open")[0]["view"]["scope"] == "global"
    sent = len(gateway.calls)
    with pytest.raises(ValueError, match="key"):
        gateway.attach(
            ui.app("Review", ui.button("go", label="Go")), owner="bot", global_=True
        )
    with pytest.raises(ValueError, match="only global"):
        gateway.attach(app(scope="session"), owner="bot", global_=True)
    assert len(gateway.calls) == sent
