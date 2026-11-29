"""`vis.attachments.create` and the attachment readers, against the outside host."""

import base64
import json

import blockether.vis.extension as vis
import pytest
from blockether.vis import _outside

PNG = b"\x89PNG\r\n\x1a\n" + b"\0" * 16


@pytest.fixture(autouse=True)
def _empty_store(monkeypatch):
    monkeypatch.setattr(_outside, "_ARTIFACTS", [])
    monkeypatch.setattr(_outside, "_ARTIFACT_BYTES", {})
    monkeypatch.setattr(vis, "_host", _outside.host)


def test_attach_stores_a_path_and_returns_its_descriptor(tmp_path):
    source = tmp_path / "report.csv"
    source.write_text("a,b\n1,2\n", encoding="utf-8")

    row = vis.attachments.create(source, label="Totals")

    assert row["filename"] == "report.csv"
    assert row["version"] == 1
    assert row["media_type"] == "text/csv"
    assert row["kind"] == "file"
    assert row["size"] == 8
    assert vis.attachments.read(row) == b"a,b\n1,2\n"


def test_same_filename_adds_a_version_and_targets_resolve_it():
    first = vis.attachments.create(PNG, "chart.png")
    second = vis.attachments.create(PNG + b"x", "chart.png", audience="user")

    assert second["version"] == 2
    assert second["kind"] == "image"
    assert [r["version"] for r in vis.attachments.list("chart.png")] == [1, 2]
    assert vis.attachments.get("chart.png")["id"] == second["id"]
    assert vis.attachments.get("chart.png", version=-2)["id"] == first["id"]
    assert vis.attachments.get(first["id"])["version"] == 1
    assert vis.attachments.read("chart.png", 1) == PNG
    assert vis.attachments.show(second) == {
        "id": second["id"],
        "filename": "chart.png",
        "media_type": "image/png",
        "size": len(PNG) + 1,
    }


def test_attach_sends_one_options_map_to_the_host(monkeypatch):
    sent = []

    class Host:
        def attach(self, options):
            sent.append(options)
            return json.dumps(
                {"id": "a1", "filename": options["filename"], "media-type": "x/y"}
            )

    monkeypatch.setattr(vis, "_host", Host())

    # `.txt` maps to text/plain on every Python version; `.md` does not before 3.13.
    assert vis.attachments.create(b"data", "notes.txt", media_type="text/markdown") == {
        "id": "a1",
        "filename": "notes.txt",
        "media_type": "x/y",
    }
    assert sent == [
        {
            "base64": base64.b64encode(b"data").decode("ascii"),
            "filename": "notes.txt",
            "media_type": "text/markdown",
            "media_type_hint": "text/plain",
            "audience": "both",
        }
    ]


def test_attach_refuses_wrong_sources_and_options(tmp_path):
    with pytest.raises(TypeError, match="source must be a path"):
        vis.attachments.create(object())
    with pytest.raises(IsADirectoryError):
        vis.attachments.create(tmp_path)
    with pytest.raises(FileNotFoundError, match="no such file"):
        vis.attachments.create(tmp_path / "missing.png")
    with pytest.raises(ValueError, match="audience"):
        vis.attachments.create(PNG, "a.png", audience="everyone")
    with pytest.raises(RuntimeError, match="empty payload"):
        vis.attachments.create(b"", "a.png")


def test_readers_name_an_unknown_target_and_a_non_image():
    vis.attachments.create(b"text", "notes.txt")

    with pytest.raises(RuntimeError, match="unknown id or filename"):
        vis.attachments.get("other.txt")
    with pytest.raises(RuntimeError, match="has no version 3"):
        vis.attachments.read("notes.txt", 3)
    with pytest.raises(RuntimeError, match="not an image"):
        vis.attachments.show("notes.txt")
    assert vis.attachments.get("notes.txt", "1")["version"] == 1
    with pytest.raises(ValueError, match="version must be an integer"):
        vis.attachments.get("notes.txt", "first")
