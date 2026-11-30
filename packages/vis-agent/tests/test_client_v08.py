"""The sync script API binds the client and owns each HTTP stream."""

import asyncio
import hashlib
import json
import threading
from typing import Any

import pytest
from blockether.vis import (
    AsyncClient,
    Attachment,
    Client,
    Session,
    View,
    aio,
    context,
    errors,
    events,
    fs,
    hitl,
    hooks,
    sounds,
    state,
)
from test_client import compatible, endpoint


def _respond(method: str, path: str, body: bytes) -> tuple[Any, ...]:
    if answer := compatible(method, path, body):
        return answer
    if path.endswith("/workspace"):
        return 200, {"workspace": {"root": "/" + path.split("/")[3]}}
    if path.endswith("/fs/actions/read"):
        return 403, {"error": {"type": "fs-denied", "message": "never display this"}}
    return 200, {"id": path.rsplit("/", 1)[1]}


def test_binding_restores_the_outer_session_and_rejects_foreign_entities() -> None:
    with pytest.raises(errors.NotBound):
        Session.get("one")
    with endpoint(_respond) as (url, seen), Client.gateway(url) as one:
        with pytest.raises(errors.NoSession):
            context.workspace_root()
        with pytest.raises(errors.NoCall):
            hooks.block("outside a callback")
        first = Session.get("one")
        with one.bind(session=first):
            assert context.workspace_root().name == "one"
            with pytest.raises(LookupError), one.bind(session="two"):
                assert context.workspace_root().name == "two"
                raise LookupError
            assert Session.current().id == "one"
            with Client.gateway(url) as two:
                with pytest.raises(errors.WrongClient), two.bind(session=first):
                    pass
            with pytest.raises(errors.PermissionDenied, match="fs-denied") as error:
                fs.read("other.txt")
            assert "never display this" not in str(error.value)
    with pytest.raises(errors.NotBound):
        Session.get("one")
    assert (
        len([item for item in seen if item[:2] == ("DELETE", "/v1/clients/sdk-lease")])
        == 2
    )


def test_close_sync_stream_ends_the_http_exchange() -> None:
    disconnected = threading.Event()
    stop = threading.Event()

    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        if not path.startswith("/v1/events"):
            return _respond(method, path, body)

        def stream(output: Any) -> None:
            output.write(
                b'data: {"topic":"board.updated","data":{},"scope":"global","published_at_ms":1}\n\n'
            )
            output.flush()
            try:
                while not stop.wait(0.02):
                    output.write(b": ping\n\n")
                    output.flush()
            except (BrokenPipeError, ConnectionResetError):
                disconnected.set()

        return 200, stream, "text/event-stream"

    with endpoint(response) as (url, _), Client.gateway(url) as client:
        with client.bind(session="one"):
            stream = events.subscribe("board.*", scope="global")
            try:
                assert next(stream).topic == "board.updated"
                stream.close()
                assert disconnected.wait(2)
            finally:
                stop.set()


def test_attachment_get_and_read_keep_the_session_and_version() -> None:
    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        if path == "/v1/sessions/one/artifacts":
            return 200, {
                "artifacts": [
                    {
                        "attachment_id": f"a{version}",
                        "filename": "guide.pdf",
                        "version": version,
                        "iteration_id": "iteration",
                        "index": version - 1,
                        "turn_id": f"turn{version}",
                    }
                    for version in (1, 2)
                ]
            }
        if path == "/v1/sessions/one/turns":
            return 200, {"turns": [{"turn_id": f"turn{i}"} for i in (1, 2)]}
        if path == "/v1/sessions/one/iterations/iteration/attachments/0":
            return 200, b"file", "application/pdf"
        return _respond(method, path, body)

    with (
        endpoint(response) as (url, _),
        Client.gateway(url) as client,
        client.bind(session="one"),
    ):
        file = Attachment.get("guide.pdf", version=1)
        assert (file.id, file.session_id, file.version) == ("a1", "one", 1)
        assert file.read() == b"file"
        assert Attachment.get("guide.pdf").id == "a2"
        assert Attachment.list(name="other.pdf") == []
        assert [row.id for row in Attachment.list(turns=-1)] == ["a2"]


def test_state_get_distinguishes_null_from_missing() -> None:
    values = {}

    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        if path.startswith("/v1/state/"):
            key = path.rsplit("/", 1)[-1]
            if method == "PUT":
                values[key] = json.loads(body)["value"]
            return 200, {"found": key in values, "value": values.get(key)}
        return _respond(method, path, body)

    with endpoint(response) as (url, _), Client.gateway(url):
        assert state.get("count", 7) == 7
        state.set("count", None)
        assert state.get("count", 7) is None


def test_hitl_timeout_is_sent_in_milliseconds() -> None:
    opens = []

    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        if path == "/v1/sessions/one/views/input":
            opens.append(json.loads(body))
            return 201, {"request_id": "question"}
        if path.startswith("/v1/sessions/one/views/input/question"):
            return 200, {"answer": {"is_submitted": True}}
        return _respond(method, path, body)

    with (
        endpoint(response) as (url, _),
        Client.gateway(url) as client,
        client.bind(session="one"),
    ):
        assert hitl.ask("Question", timeout=1)
    assert opens == [{"title": "Question", "nodes": [], "timeout_ms": 1000}]


def test_sync_view_close_interrupts_the_sse_connection() -> None:
    stop = threading.Event()
    disconnected = threading.Event()
    called = threading.Event()

    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        if path == "/v1/sessions/one/views/live":
            return 200, {"view_id": "live", "events_cursor": 0}
        if path.endswith("/events?after=0&include_validations=true"):

            def stream(output: Any) -> None:
                output.write(b'data: {"type":"ready"}\n\n')
                output.flush()
                try:
                    while not stop.wait(0.02):
                        output.write(b": ping\n\n")
                        output.flush()
                except (BrokenPipeError, ConnectionResetError):
                    disconnected.set()

            return 200, stream, "text/event-stream"
        if method == "POST" and path.endswith("/live/live/close"):
            return 200, {"view_id": "live", "is_open": False}
        return _respond(method, path, body)

    with endpoint(response) as (url, seen):
        try:
            with Client.gateway(url) as client, client.bind(session="one"):
                view = View.open("Status", on_event=lambda _: called.set())
                assert called.wait(2)
                view.close()
                assert disconnected.wait(2)
        finally:
            stop.set()
    assert any(
        headers.get("Accept") == "text/event-stream" for _, _, headers, _ in seen
    )


def test_sound_presets_use_the_sound_settings_rows() -> None:
    enabled = {"id": "sounds", "enabled": True}
    presets = {
        "id": "sound_presets",
        "value": {"active": "Quiet", "custom": []},
        "editor_options": {"builtin": [{"id": "Quiet"}]},
    }

    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        if path == "/v1/settings/sounds?scope=global":
            return 200, enabled
        if path == "/v1/settings/sound_presets?scope=global":
            return 200, presets
        if path == "/v1/settings" and method == "POST":
            update = json.loads(body)
            if update["id"] == "sounds":
                enabled["enabled"] = update["value"]
            else:
                presets["value"] = update["value"]
            return 200, {}
        if path == "/v1/settings/sound_presets/preview":
            assert json.loads(body) == {"slot": "finish", "value": "Quiet"}
            return 200, {"is_played": True}
        return _respond(method, path, body)

    with endpoint(response) as (url, _), Client.gateway(url):
        saved = sounds.save_preset("Alert", finish="Quiet", activate=True)
        assert saved.active == "Alert" and saved.preset.finish == "Quiet"
        assert sounds.set(enabled=False).is_enabled is False
        assert sounds.preview("finish", "Quiet") is True
        assert sounds.delete_preset("Alert").active == "Quiet"


def test_low_level_archive_upload_supplies_its_digest() -> None:
    payload = b"archive bytes"

    def response(method: str, path: str, body: bytes) -> tuple[Any, ...]:
        if path == "/v1/decisions/models" and method == "POST":
            assert body == payload
            return 201, {"id": "model"}
        return _respond(method, path, body)

    with endpoint(response) as (url, calls), Client.gateway(url) as client:
        assert client.routes.post_decisions_models(content=payload)["id"] == "model"
    headers = next(
        headers
        for method, path, headers, _ in calls
        if (method, path) == ("POST", "/v1/decisions/models")
    )
    assert headers["X-Content-SHA256"] == hashlib.sha256(payload).hexdigest()
    assert headers["Content-Type"] == "application/zip"


@pytest.mark.parametrize("is_async", [False, True])
def test_pending_input_can_be_cancelled(is_async):
    request = {
        "id": "input",
        "title": "Input",
        "nodes": [{"id": "note", "type": "paragraph", "text": "Name"}],
        "submit_label": "Submit",
        "cancel_label": "Cancel",
        "is_cancellable": True,
        "timeout_ms": 1000,
        "created_at": 1,
    }
    outcome = {"is_accepted": True, "view_id": "input"}

    def respond(method, path, body):
        if answer := compatible(method, path, body):
            return answer
        if (method, path) == ("GET", "/v1/sessions/s1/views/input"):
            return 200, {"requests": [request]}
        if (method, path) == ("POST", "/v1/sessions/s1/views/input/actions"):
            assert json.loads(body) == {"action": "cancel"}
            return 200, outcome
        return 404, {}

    async def run(url):
        async with AsyncClient.gateway(url) as client:
            async with client.bind(session="s1"):
                handle = (await aio.hitl.pending())[0]
                assert await handle.cancel() == outcome

    with endpoint(respond) as (url, _):
        if is_async:
            asyncio.run(run(url))
        else:
            with Client.gateway(url) as client, client.bind(session="s1"):
                assert hitl.pending()[0].cancel() == outcome
