"""A live table works in sync and async scripts over both transports."""

import asyncio
import inspect
import json
import sys
import threading
from urllib.parse import parse_qs, urlsplit

import pytest
from blockether.vis import AsyncClient, Client, View, aio, errors, testing, ui
from blockether.vis._contracts import validate
from test_client import endpoint
from test_client_v08 import _respond
from test_local import _PROTOCOL

ROOT = "/v1/sessions/one/views/live"
VALIDATE = {
    "type": "validate",
    "seq": 1,
    "at": 12,
    "request_id": "request",
    "values": {"port": "bad"},
}
EVENT = {"type": "select", "seq": 2, "at": 13, "node_id": "jobs", "item_ids": ["build"]}


def _answer(method, path, body, view):
    """The loopback producer reads the same wire requests in both transports."""
    target = urlsplit(path)
    if target.path == ROOT and method == "POST":
        validate("gateway", "sdk_view_open", body)
        if body["placement"] == "attachment":
            assert body["key"] == "app"
        else:
            assert body["validators"] == ["port"]
            assert "validate" not in body["nodes"][1]
        view.update(body, id="view", seq=0)
        return {"view_id": "view", "view": view, "is_open": True, "events_cursor": 0}
    if target.path == ROOT + "/view" and method == "PATCH":
        validate("gateway", "sdk_view_update", body)
        rows = {row["id"]: row for row in view["nodes"][0].get("rows", [])}
        for patch in body["ops"]:
            assert patch["op"] == "append" and patch["node_id"] == "jobs"
            rows.update((row["id"], row) for row in patch["rows"])
        view["nodes"][0]["rows"] = list(rows.values())
        view["seq"] += 1
        return {"is_open": True, "seq": view["seq"]}
    if target.path == ROOT + "/view/state":
        return {"view_id": "view", "is_open": True, "view": view}
    if target.path == ROOT + "/view/events":
        after = parse_qs(target.query).get("after", ["0"])[0]
        watch = parse_qs(target.query).get("include_validations") == ["true"]
        events = (
            [VALIDATE, EVENT] if watch and after == "0" and view.get("seq", 0) else []
        )
        return {
            "events": events,
            "cursor": 2 if events else int(after),
            "is_open": True,
            "seq": view.get("seq", 0),
        }
    if target.path == ROOT + "/view/validated":
        validate("gateway", "sdk_view_validation", body)
        assert body == {"request_id": "request", "errors": {"port": "Use digits"}}
        view["judged"] = True
        return {"is_accepted": True}
    if target.path == ROOT + "/view/close":
        if view["placement"] != "attachment":
            assert view["judged"]
        validate("gateway", "sdk_view_close", body)
        return {
            "view_id": "view",
            "is_open": False,
            "result": {"summary": body["summary"]},
        }
    return None


@pytest.fixture(params=["http", "stdio"])
def connect(request, tmp_path):
    if request.param == "http":
        view = {}
        changed = threading.Event()

        def response(method, path, body):
            if path == ROOT + "/view/events?after=0&include_validations=true":

                def stream(out):
                    if changed.wait(2):
                        for event in (VALIDATE, EVENT):
                            out.write(("data: " + json.dumps(event) + "\n\n").encode())
                            out.flush()

                return 200, stream, "text/event-stream"
            result = _answer(method, path, json.loads(body) if body else None, view)
            if method == "PATCH" and result is not None:
                changed.set()
            return (200, result) if result is not None else _respond(method, path, body)

        with endpoint(response) as (url, _):
            yield lambda cls: cls.gateway(url)
    else:
        module = __file__
        program = f"""
import base64, json, pathlib, runpy, sys
sys.path.insert(0, str(pathlib.Path({module!r}).parent))
answer = runpy.run_path({module!r})['_answer']
view = {{}}
print(json.dumps({{'protocol': {_PROTOCOL!r}}}), flush=True)
for line in sys.stdin:
    request = json.loads(line)
    route = request['route']
    query = request.get('query')
    if query:
        route += '?' + query
    body = ({{'client_id': 'lease'}} if route == '/v1/clients' else
            answer(request['method'], route, request.get('body'), view) or {{}})
    content = base64.b64encode(json.dumps(body).encode()).decode()
    print(json.dumps({{'status': 200, 'content': content}}), flush=True)
"""
        yield lambda cls: cls.stdio(
            executable=[sys.executable, "-c", program], root=tmp_path
        )


def _table():
    return ui.table(
        "jobs", columns=[ui.table.column("name", "Name")], is_selectable=True
    )


def _port():
    return ui.plaintext(
        "port",
        label="Port",
        validate=lambda value: None if value.isdigit() else "Use digits",
    )


def test_live_table_from_sync_script(connect):
    seen = []
    delivered = threading.Event()

    def event(value):
        seen.append(value)
        delivered.set()

    with connect(Client) as client, client.bind(session="one"):
        view = View.open("Jobs", _table(), _port(), on_event=event)
        table = view.node("jobs")
        assert isinstance(table, ui.Table)
        with view.batch():
            table.upsert("build", ["starting"])
            table.upsert("build", ["done"])
        assert view.state()["nodes"][0]["rows"] == [{"id": "build", "cells": ["done"]}]
        assert delivered.wait(3)
        assert seen == [ui.ViewEvent._from_wire(EVENT)]
        assert view.close(summary="Built") == {"summary": "Built"}
        assert view.close(summary="Ignored") == {"summary": "Built"}
        with pytest.raises(errors.ViewClosed):
            table.upsert("build", ["too late"])


def test_live_table_from_async_script(connect):
    async def exercise():
        seen = []
        delivered = asyncio.Event()

        async def event(value):
            seen.append(value)
            delivered.set()

        async with connect(AsyncClient) as client, client.bind(session="one"):
            view = await aio.View.open("Jobs", _table(), _port(), on_event=event)
            table = view.node("jobs")
            assert isinstance(table, ui.Table)
            async with view.batch():
                for value in ("starting", "done"):
                    result = table.upsert("build", [value])
                    assert inspect.isawaitable(result)
                    await result
            assert (await view.state())["nodes"][0]["rows"] == [
                {"id": "build", "cells": ["done"]}
            ]
            await asyncio.wait_for(delivered.wait(), 3)
            assert seen == [ui.ViewEvent._from_wire(EVENT)]
            assert await view.close(summary="Built") == {"summary": "Built"}
            with pytest.raises(errors.ViewClosed):
                await table.upsert("build", ["too late"])

    asyncio.run(exercise())


def test_attach_app_from_sync_script(connect):
    with connect(Client) as client, client.bind(session="one"):
        app = View.attach(ui.app("Jobs", _table(), key="app"))
        assert app.placement == "attachment"
        assert app.state()["nodes"][0]["id"] == "jobs"
        assert app.close(summary="Done") == {"summary": "Done"}


def test_attach_app_from_async_script(connect):
    async def exercise():
        async with connect(AsyncClient) as client, client.bind(session="one"):
            app = await aio.View.attach(ui.app("Jobs", _table(), key="app"))
            assert app.placement == "attachment"
            assert (await app.state())["nodes"][0]["id"] == "jobs"
            assert await app.close(summary="Done") == {"summary": "Done"}

    asyncio.run(exercise())


def test_reload_hook_is_refused_in_a_script(connect):
    with (
        connect(Client) as client,
        client.bind(session="one"),
        pytest.raises(TypeError, match="on_reload is only for an extension"),
    ):
        View.attach(ui.app("Jobs", _table()), on_reload=lambda app: None)


def test_local_attachment_keeps_receipts_and_replies():
    from blockether.vis.types import ViewOutcome

    seen = []
    with testing.LocalBackend() as backend, backend.bind(session_id="one"):
        app = View.attach(
            ui.app("Jobs", _port(), ui.thread("discussion"), key="app"),
            on_event=seen.append,
        )
        invalid = app.action({"action": "submit", "values": {"port": "bad"}})
        assert invalid["errors"] == {"port": "Use digits"}
        action = {
            "action": "submit",
            "values": {"port": "123"},
            "idempotency_key": "attempt-one",
        }
        sent: ViewOutcome = app.action(action)
        receipt = sent["submission"]
        validate("view", "submission", receipt)
        assert app.action(action)["submission"] == receipt
        assert app.events() == seen and seen[0].submission_id == receipt["id"]
        assert app.set_status(receipt["id"], "processing")["status"] == "processing"
        reply = app.reply("discussion", "Thanks", submission_id=receipt["id"])
        assert app.submission(receipt["id"])["status"] == "answered"
        assert app.thread("discussion")["messages"][0]["id"] == reply["message_id"]
        reopened = View.attach(
            ui.app("Updated title", _port(), ui.thread("discussion"), key="app")
        )
        assert reopened.id == app.id
        attachment = {"media_type": "application/vnd.vis.app+json", "view_id": app.id}
        observed = []
        assert View.attach(attachment, on_event=observed.append).id == reopened.id
        assert reopened.action({"action": "change", "node_id": "port", "value": "43"})[
            "is_accepted"
        ]
        assert observed[0].value == "43"
        assert reopened.state()["title"] == "Updated title"
        assert reopened.submission(receipt["id"])["status"] == "answered"
        assert reopened.thread("discussion")["messages"][0]["body"] == "Thanks"
        assert reopened.archive()["is_archived"]
        assert View.list() == []
        assert [a.id for a in View.list(archived=True)] == [app.id]


def test_local_async_view_validates_and_pushes_events():
    async def exercise():
        seen = asyncio.Queue()

        async def event(value):
            await seen.put(value)

        async with testing.LocalBackend() as backend:
            with backend.bind(session_id="one", flavor="async"):
                app = await aio.View.attach(ui.app("Jobs", _port()), on_event=event)
                denied = await app.action({"action": "submit", "values": {"port": "x"}})
                assert denied["errors"] == {"port": "Use digits"}
                sent = await app.action({"action": "submit", "values": {"port": "123"}})
                delivered = await asyncio.wait_for(seen.get(), 1)
                assert delivered.submission_id == sent["submission"]["id"]
                assert await app.events() == [delivered]
                assert (await app.close())["reason"] == "completed"

    asyncio.run(exercise())


def test_local_update_replaces_nodes_and_wakes_another_handle():
    with testing.LocalBackend() as backend, backend.bind(session_id="one"):
        writer = View.open("Jobs", ui.paragraph("state", "Waiting"))
        reader = View.get(writer.id)
        watch = reader.changed()
        writer.update(ui.paragraph("state", "Done"))
        assert watch.result(timeout=1) == "changed"
        assert reader.state()["nodes"][0]["text"] == "Done"


def test_view_registers_another_watch_while_the_poller_waits(monkeypatch):
    entered = threading.Event()
    release = threading.Event()
    registered = threading.Event()
    with testing.LocalBackend() as backend, backend.bind(session_id="one"):
        view = View.open("Jobs", ui.paragraph("state", "Waiting"))
        recorder = backend.live_view(view.id)
        send = recorder.live

        def blocked(text, listener=None):
            if json.loads(text)["op"] == "watch-result":
                entered.set()
                assert release.wait(5)
            return send(text, listener)

        def more():
            watches.extend(view.changed() for _ in range(32))
            registered.set()

        monkeypatch.setattr(recorder, "live", blocked)
        watches = [view.changed()]
        thread = threading.Thread(target=more)
        try:
            assert entered.wait(2)
            thread.start()
            assert registered.wait(2)
        finally:
            release.set()
            if thread.ident is not None:
                thread.join(3)
            view.close()
        assert {watch.result(timeout=2) for watch in watches} == {"closed"}


def test_view_drops_refused_patch_and_does_not_send_it_again(monkeypatch):
    with testing.LocalBackend() as backend, backend.bind(session_id="one"):
        with View.open("Jobs", ui.status("state", "Waiting"), flush_ms=0) as view:
            recorder = backend.live_view(view.id)
            send = recorder.live
            patches = []

            def refuse(text, listener=None):
                if json.loads(text)["op"] == "patch":
                    patches.append(text)
                    raise RuntimeError("patch refused")
                return send(text, listener)

            monkeypatch.setattr(recorder, "live", refuse)
            with pytest.raises(RuntimeError, match="patch refused"):
                view["state"].set("Changed")
            assert view.state()["nodes"][0]["text"] == "Waiting"
        assert len(patches) == 1


def _restore_local_app(row):
    View.attach(ui.app("After reload", ui.button("go", "Go"), key=row["key"]))


def test_local_reload_reopens_keyed_app_and_disconnects_apps_without_hook():
    with testing.LocalBackend() as backend, backend.bind(session_id="one"):
        hooked = View.attach(
            ui.app("Before reload", ui.button("go", "Go"), key="live"),
            on_reload=_restore_local_app,
        )
        abandoned = View.attach(ui.app("Abandoned", ui.button("go", "Go")))
        backend.reload()
        assert hooked.state()["title"] == "After reload"
        assert hooked.action({"action": "activate", "node_id": "go"})["is_accepted"]
        assert (
            abandoned.action({"action": "activate", "node_id": "go"})["reason"]
            == "disconnected"
        )


def test_local_inline_view_and_form_refusal():
    from blockether.vis import hitl

    with testing.LocalBackend() as backend, backend.bind(session_id="one"):
        with View.open(
            "Inline", ui.plaintext("name", value="Ada"), placement="inline"
        ) as view:
            assert view.values() == {"name": "Ada"}
        backend.answer_with({"name": "Ada"})
        with pytest.raises(ValueError, match="does not take menu nodes"):
            hitl.ask("Name", {"type": "menu"})
        assert hitl.ask("Name", ui.plaintext("name")).values == {"name": "Ada"}


def test_local_unjailed_shell_tracks_named_command_cwd_pid_and_exit(tmp_path):
    from blockether.vis import Bash

    with testing.LocalBackend() as backend, backend.bind(session_id="one"):
        command = "printf 'one\\ntwo\\n' > result; cat result"
        process = Bash(command, is_jailed=False, id="named", cwd=str(tmp_path))
        result = process.wait(2)
        assert (process.id, process.command, process.cwd) == (
            "named",
            command,
            str(tmp_path),
        )
        assert process.pid > 0
        assert result.status == "exited" and result.out.splitlines() == ["one", "two"]
        tail = process.logs(-1)
        assert (tail["out"], tail["offset"], tail["next_offset"], tail["is_eof"]) == (
            "two\n",
            4,
            8,
            True,
        )
        with pytest.raises(errors.PermissionDenied):
            Bash("true", is_jailed=True, cwd=str(tmp_path))
