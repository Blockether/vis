"""Check SDK attachment publication against the shared engine payloads."""

import json
from pathlib import Path
from runpy import run_path

import pytest
from blockether.vis import Attachment, View, ui
from blockether.vis.testing import LocalBackend
from test_attachments import attachment_gateway as attachment_gateway
from test_attachments import invoke

TABLE = json.loads(
    (
        Path(__file__).parents[3]
        / "packages/vis-contract/resources/vis-contract/fixtures/attachment-verbs.json"
    ).read_text(encoding="utf-8")
)
_CASES = {case["name"]: case for case in TABLE["cases"]}


def _file(gateway, source, **options):
    rows = []
    receipt = invoke(
        gateway, lambda: rows.append(Attachment.publish(source, **options))
    )
    assert receipt["status"] == "success", receipt
    return rows[0]


class Picture:
    """A Pillow image double: it refuses JPEG for a mode with alpha, as Pillow does."""

    size = (3, 2)

    def __init__(self, mode="RGBA"):
        self.mode = mode

    def convert(self, mode):
        return Picture(mode)

    def save(self, target, format="PNG"):
        if format == "JPEG" and self.mode not in ("RGB", "L"):
            raise OSError(f"cannot write mode {self.mode} as JPEG")
        target.write(b"\xff\xd8\xff\xe0" + bytes(32))


@pytest.mark.parametrize(
    "name",
    [
        "attach-bytes",
        "attach-kind",
        "attach-document-for-model",
        "attach-document-bytes",
        "attach-memoryview",
        "attach-bytearray",
        "attach-audience-none",
        "attach-document-name",
        "attach-document-type",
        "attach-document-default",
    ],
)
def test_attachment_publication_keeps_the_shared_receipt_fields(
    name, attachment_gateway
):
    case = _CASES[name]
    expected = case["expect"].get("value")
    supplied = {}

    def attach(source, filename, **options):
        supplied.update(options)
        if expected is not None:
            return _file(attachment_gateway, source, filename=filename, **options)
        return invoke(
            attachment_gateway,
            lambda: Attachment.publish(source, filename=filename, **options),
        )

    scope = {"attach": attach}
    exec("\n".join(case["code"]), scope)
    attachment = scope["out"]
    if expected is None:
        assert attachment["status"] == "failure"
        assert attachment["error"]["message"] == case["expect"]["message"]
        assert not any(
            path.startswith("/v1/sessions/s/attachments")
            for _, path, *_ in attachment_gateway[-1]
        )
        return
    assert (attachment.filename, attachment.media_type) == (
        expected["filename"],
        expected["media_type"],
    )
    assert attachment.kind == expected["kind"]
    if "audience" in supplied or expected["kind"] == "doc":
        assert attachment.audience == expected["audience"]
    if "label" in supplied:
        assert attachment.label == supplied["label"]


def test_attach_stores_an_image_with_alpha_as_jpeg(attachment_gateway):
    row = _file(attachment_gateway, Picture("RGBA"), filename="shot.jpg")
    assert row.media_type == "image/jpeg"
    assert any(
        body.startswith(b"\xff\xd8\xff") for _, _, _, body in attachment_gateway[-1]
    )


def test_attach_names_a_directory(tmp_path, attachment_gateway):
    def publish():
        with pytest.raises(IsADirectoryError) as refusal:
            Attachment.publish(tmp_path)
        assert (
            str(refusal.value) == f"attach: {tmp_path} is a directory - attach one file"
        )

    receipt = invoke(attachment_gateway, publish)
    assert receipt["status"] == "success", receipt


def test_attach_sends_a_caption_of_one_line(attachment_gateway):
    row = _file(
        attachment_gateway, b"x\n", filename="n.txt", label="Two\n  lines\t here "
    )
    assert row.label == "Two lines here"


def test_attach_writes_an_image_in_the_format_of_its_filename(attachment_gateway):
    asked = []

    class Recorder(Picture):
        def save(self, target, format="PNG"):
            asked.append(format)
            super().save(target, format)

    for name in ("a.gif", "a.webp", "a.bmp", "a.png", "a.jpeg"):
        _file(attachment_gateway, Recorder("RGB"), filename=name)

    assert asked == ["GIF", "WEBP", "BMP", "PNG", "JPEG"]


def test_attach_converts_only_a_mode_that_jpeg_refuses(attachment_gateway):
    saved = []

    class Recorder(Picture):
        def convert(self, mode):
            return Recorder(mode)

        def save(self, target, format="PNG"):
            saved.append((self.mode, format))
            super().save(target, format)

    for mode, name in (
        ("CMYK", "a.jpg"),
        ("1", "a.jpg"),
        ("L", "a.jpg"),
        ("RGB", "A.JPG"),
        ("RGBA", "a.png"),
        ("RGB", "a.tif"),
        ("RGB", "a.tiff"),
        ("RGB", "a.xyz"),
    ):
        _file(attachment_gateway, Recorder(mode), filename=name)

    assert saved == [
        ("RGB", "JPEG"),
        ("RGB", "JPEG"),
        ("L", "JPEG"),
        ("RGB", "JPEG"),
        ("RGBA", "PNG"),
        ("RGB", "TIFF"),
        ("RGB", "TIFF"),
        ("RGB", "PNG"),
    ]


def test_attach_saves_a_figure_as_png(attachment_gateway):
    asked = []

    class Figure:
        def savefig(self, target, format=None):
            asked.append(format)
            target.write(b"\x89PNG\r\n\x1a\n" + bytes(8))

    row = _file(attachment_gateway, Figure())

    assert [asked, row.filename, row.media_type] == [
        ["png"],
        "figure.png",
        "image/png",
    ]


def test_attach_reads_a_path_with_a_variable_or_a_home_prefix(
    tmp_path, monkeypatch, attachment_gateway
):
    (tmp_path / "notes.txt").write_text("words\n", encoding="utf-8")
    monkeypatch.setenv("ATTACH_PARITY_DIR", str(tmp_path))
    monkeypatch.setenv("HOME", str(tmp_path))

    def publish():
        for spelled in ("$ATTACH_PARITY_DIR/notes.txt", "~/notes.txt"):
            assert Attachment.get(Attachment.publish(spelled).id).read() == b"words\n"

    receipt = invoke(attachment_gateway, publish)
    assert receipt["status"] == "success", receipt


# The host keeps a reference to a file that is larger than its limit, and reads
# each other file.
def test_attach_sends_a_reference_only_above_the_limit_of_the_host(
    tmp_path, monkeypatch
):
    from base64 import b64decode

    from blockether.vis import _binding, _outside
    from blockether.vis._backend.host import HostBackend

    sent = []
    monkeypatch.setattr(_outside.host, "attachment_limit", lambda: 4096)
    for door in ("attach", "attach_reference"):
        monkeypatch.setattr(
            _outside.host,
            door,
            lambda options, door=door: (
                sent.append((door, options))
                or json.dumps({"filename": options["filename"]})
            ),
        )
    for size in (4096, 4097):
        (tmp_path / f"{size}.bin").write_bytes(bytes(size))
        with _binding.bind(
            _binding.Binding(HostBackend(_outside.host), "host", call="test")
        ):
            Attachment.publish(tmp_path / f"{size}.bin")

    (stored, whole), (reference, large) = sent
    assert [stored, len(b64decode(whole["base64"])), "path" in whole] == [
        "attach",
        4096,
        False,
    ]
    assert [reference, large["path"], "base64" in large] == [
        "attach_reference",
        str(tmp_path / "4097.bin"),
        False,
    ]


def test_an_app_takes_only_a_named_function_as_its_reload_hook():
    # A reload ends the process: Vis finds the hook by its name in the new code.
    with LocalBackend() as backend, backend.bind(session_id="review"):
        with pytest.raises(
            TypeError, match="on_reload must be a function at module level"
        ):
            View.attach(ui.app("Board", key="board"), on_reload=lambda app: None)


def test_an_app_names_the_arguments_that_it_refuses():
    with LocalBackend() as backend, backend.bind(session_id="review"):
        with pytest.raises(TypeError, match="filename"):
            View.attach(ui.app("Review"), filename="review.json")


def test_sandbox_attach_sends_unknown_options_to_the_host():
    shim = Path(__file__).parents[3] / "resources/vis-host-python/attach.py"
    calls = []

    def reply(request):
        calls.append(request)
        return json.dumps(
            {"error": {"kind": "TypeError", "message": "host refused option"}}
        )

    attach = run_path(str(shim), init_globals={"__vis_attach_page__": reply})["attach"]
    with pytest.raises(TypeError, match="host refused option"):
        attach("rows.txt", nonsense=1)
    assert len(calls) == 1
    assert calls[0]["path"] == "rows.txt"
    assert calls[0]["options"]["nonsense"] == 1


@pytest.mark.parametrize("hook", ["on_event", "on_reload"])
def test_sandbox_attach_refuses_app_callbacks(hook):
    shim = Path(__file__).parents[3] / "resources/vis-host-python/attach.py"
    calls = []

    def reply(request):
        calls.append(request)
        return json.dumps(
            {"error": {"kind": "TypeError", "message": "host refused hook"}}
        )

    attach = run_path(str(shim), init_globals={"__vis_attach_page__": reply})["attach"]
    with pytest.raises(TypeError, match="host refused hook"):
        attach(ui.app("Review"), **{hook: print})
    assert len(calls) == 1
    assert calls[0]["hooks"] == [hook]
    assert calls[0]["app"]["op"] == "open"


@pytest.mark.parametrize(
    "error, exception, message",
    [
        (
            {"version_error": "ValueError"},
            ValueError,
            "get_attachment: version must be an integer, got 'first'",
        ),
        (
            {"version_error": "TypeError"},
            TypeError,
            "get_attachment: version must be an integer, got 'first'",
        ),
        (
            {"version_error": "ValueError", "message": "Gateway refusal."},
            ValueError,
            "Gateway refusal.",
        ),
    ],
)
def test_sandbox_attachment_version_error_replies(error, exception, message):
    shim = Path(__file__).parents[3] / "resources/vis-host-python/attach.py"
    calls = []

    def reply(*args):
        calls.append(args)
        return error

    scope = run_path(str(shim), init_globals={"__vis_get_attachment__": reply})
    with pytest.raises(exception) as raised:
        scope["get_attachment"]("chart.png", "first")
    assert str(raised.value) == message
    assert calls == [("chart.png", "first", True)]
