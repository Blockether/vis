"""Attachment publication and readers at the public session API."""

import json
from urllib.parse import parse_qs, urlsplit

import pytest
from blockether.vis import Agent, Attachment, Client, Extension, activity, errors
from test_client import compatible, endpoint

PNG = b"\x89PNG\r\n\x1a\n" + b"\0" * 16


@pytest.fixture
def attachment_gateway():
    rows = []
    contents = []
    pending = []
    receipts = []

    def respond(method, path, body):
        if reply := compatible(method, path, body):
            return reply
        route = urlsplit(path)
        match method, route.path:
            case "POST", "/v1/sessions":
                return 201, {"id": "s"}
            case "GET", "/v1/sessions/s/seq":
                return 200, {"seq": 0}
            case "PUT", "/v1/sessions/s/client-extensions":
                return 200, {"is_registered": True}
            case "DELETE", "/v1/sessions/s/client-extensions":
                return 200, {"is_removed": True}
            case "GET", "/v1/sessions/s/client-calls":
                return 200, {"calls": pending}
            case "POST", "/v1/sessions/s/client-calls/call/result":
                receipts.append(json.loads(body))
                pending.clear()
                return 200, {"is_accepted": True}
            case "POST", "/v1/sessions/s/turns":
                return 202, {"turn_id": "t", "status": "queued"}
            case "GET", "/v1/sessions/s/turns/t":
                return 200, {"turn_id": "t", "status": "completed", "content": []}
            case "POST", "/v1/sessions/s/attachments":
                query = {
                    key: values[0] for key, values in parse_qs(route.query).items()
                }
                name = query["filename"]
                index = len(rows)
                ident = f"attachment-{index}"
                rows.append(
                    {
                        "attachment_id": ident,
                        "iteration_id": "i",
                        "index": index,
                        "turn_id": "t",
                        "size": len(body),
                        **query,
                        "version": 1 + sum(row["filename"] == name for row in rows),
                        "kind": "image"
                        if query["media_type"].startswith("image/")
                        else "file",
                    }
                )
                contents.append(body)
                return 201, {"upload_id": ident}
            case "POST", "/v1/sessions/s/views/live":
                return 201, {
                    "view_id": "app-one",
                    "is_open": True,
                    "view": {"id": "app-one", **json.loads(body)},
                }
            case "GET", "/v1/sessions/s/artifacts":
                return 200, {"artifacts": rows}
            case "GET", route_path if route_path.startswith(
                "/v1/sessions/s/iterations/i/attachments/"
            ):
                index = int(route_path.rsplit("/", 1)[1])
                return 200, contents[index], rows[index]["media_type"]
        raise AssertionError((method, path))

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        yield client, pending, receipts, calls


def invoke(gateway, publish):
    client, pending, receipts, _ = gateway
    ext = Extension("publisher", description="Publish one result.")

    @ext.tool(activity=activity.Activity(label="Publish a result"))
    def run() -> None:
        """Publish one result from the current callback."""
        publish()

    with Agent("/work", client=client, extensions=[ext]) as agent:
        pending.append({"id": "call", "name": "run", "args": [], "kwargs": {}})
        agent.send("Publish the result").wait(timeout=2)
    return receipts[-1]


def test_attach_stores_a_path_and_returns_its_descriptor(tmp_path, attachment_gateway):
    source = tmp_path / "report.csv"
    source.write_text("a,b\n1,2\n", encoding="utf-8")

    def publish():
        row = Attachment.publish(source, label="Totals")
        assert (row.filename, row.media_type, row.label) == (
            "report.csv",
            "text/csv",
            "Totals",
        )
        persisted = Attachment.get(row.id)
        assert (persisted.version, persisted.kind) == (1, "file")
        assert persisted.read() == b"a,b\n1,2\n"

    receipt = invoke(attachment_gateway, publish)
    assert receipt["status"] == "success", receipt


def test_same_filename_adds_a_version_and_targets_resolve_it(attachment_gateway):
    def publish():
        first = Attachment.publish(PNG, filename="chart.png")
        second = Attachment.publish(PNG + b"x", filename="chart.png", audience="user")
        assert second.audience == "user"
        assert [row.version for row in Attachment.list(name="chart.png")] == [1, 2]
        latest = Attachment.get("chart.png")
        assert (latest.id, latest.kind, latest.version) == (second.id, "image", 2)
        assert Attachment.get("chart.png", version=-2).id == first.id
        assert Attachment.get(first.id).version == 1
        assert Attachment.get("chart.png", version=1).read() == PNG
        assert latest.show().id == second.id

    receipt = invoke(attachment_gateway, publish)
    assert receipt["status"] == "success", receipt


def test_attach_sends_the_explicit_media_type_and_bytes(attachment_gateway):
    def publish():
        file = Attachment.publish(
            b"data", filename="notes.txt", media_type="text/markdown"
        )
        assert (file.filename, file.media_type) == ("notes.txt", "text/markdown")

    receipt = invoke(attachment_gateway, publish)
    assert receipt == {
        "status": "success",
        "result": None,
        "attachments": ["attachment-0"],
    }
    [(method, path, _, body)] = [
        call
        for call in attachment_gateway[-1]
        if urlsplit(call[1]).path == "/v1/sessions/s/attachments"
    ]
    assert (method, body) == ("POST", b"data")
    assert parse_qs(urlsplit(path).query) == {
        "filename": ["notes.txt"],
        "media_type": ["text/markdown"],
    }


def test_attach_refuses_wrong_sources_and_options(tmp_path, attachment_gateway):
    def publish():
        with pytest.raises(TypeError, match="give a file path or bytes"):
            Attachment.publish(object())
        with pytest.raises(IsADirectoryError):
            Attachment.publish(tmp_path)
        with pytest.raises(FileNotFoundError, match="no such file"):
            Attachment.publish(tmp_path / "missing.png")
        with pytest.raises(ValueError, match="audience"):
            Attachment.publish(PNG, filename="a.png", audience="everyone")
        with pytest.raises((RuntimeError, ValueError), match="empty payload"):
            Attachment.publish(b"", filename="a.png")

    receipt = invoke(attachment_gateway, publish)
    assert receipt["status"] == "success", receipt
    assert not any(
        urlsplit(path).path == "/v1/sessions/s/attachments"
        for _, path, *_ in attachment_gateway[-1]
    )


def test_readers_name_an_unknown_target_and_a_non_image(attachment_gateway):
    def publish():
        Attachment.publish(b"text", filename="notes.txt")
        with pytest.raises(errors.GatewayError) as missing:
            Attachment.get("other.txt")
        assert (missing.value.status, missing.value.code) == (
            404,
            "attachment-not-found",
        )
        with pytest.raises(errors.GatewayError) as version:
            Attachment.get("notes.txt", version=3).read()
        assert version.value.status == 404
        with pytest.raises((TypeError, ValueError, RuntimeError), match="not an image"):
            Attachment.get("notes.txt").show()
        with pytest.raises((TypeError, ValueError), match="version must be an integer"):
            Attachment.get("notes.txt", version="first")

    receipt = invoke(attachment_gateway, publish)
    assert receipt["status"] == "success", receipt
