"""Run the host Python shim's file primitives without starting the engine."""

import base64
import hashlib
import json
import runpy
import stat
import tempfile
from pathlib import Path

import pytest

PACKAGES = Path(__file__).resolve().parents[2]
FIXTURE = PACKAGES / "vis-contract/resources/vis-contract/fixtures/file-primitives.json"
SHIM = PACKAGES.parent / "resources/vis-host-python/file.py"
if not SHIM.is_file():
    pytest.skip("The host shim is not in this checkout.", allow_module_level=True)
CASES = json.loads(FIXTURE.read_text(encoding="utf-8"))["cases"]


def _bytes(data):
    return {"__vis_bytes__": base64.b64encode(data).decode("ascii")}


def _deny(*args, **kwargs):
    raise PermissionError("The filesystem policy denies this operation.")


@pytest.mark.parametrize("case", CASES, ids=lambda case: case["name"])
def test_file_primitives(case, tmp_path, monkeypatch):
    tool, source = case["tool"], case["source"]
    target = path = tmp_path / "rows.txt"
    replacement = tmp_path / "replacement.txt"
    other = tmp_path / "other.txt"
    text, size, mode = (source.get(key) for key in ("text", "size", "mode"))
    mutation = case.get("during_call")
    if text is not None:
        target.write_text(text, encoding="utf-8")
    if size is not None:
        with target.open("wb") as stream:
            stream.truncate(size)
    if source.get("state") == "directory":
        target.mkdir()
    if source.get("state") == "not-directory":
        target.touch()
        path = target / "inside.txt"
    if mode is not None:
        target.chmod(mode)
    if mutation == "replace":
        replacement.write_text(text, encoding="utf-8")
    if mutation == "retarget":
        path = tmp_path / "link.txt"
        path.symlink_to(target)
        other.write_text(text, encoding="utf-8")
        replacement.symlink_to(other)

    expected = case["expect"]
    pending = None
    observed = {}

    def reply(request):
        nonlocal pending
        arg = request["args"][0]
        if "__vis_file_pending__" in arg:
            if "path" not in arg:
                assert pending is None
                pending = request["args"][1:]
                return {"__vis_path__": True}
            assert pending == request["args"][1:]
            assert arg["path"] == str(path)
            return {
                "__vis_read__": {
                    "mode": "read" if tool == "show" else "write",
                    "limit": 16777216,
                    "path": str(path),
                    "input": str(path),
                }
            }
        assert pending is not None and pending == request["args"][1:]
        snapshot = arg["__vis_file__"]
        assert snapshot["path"] == str(path)
        state = observed["state"] = snapshot["state"]
        if size is not None:
            observed["size"] = snapshot["size"]
        if state != "ok":
            kind = {
                "missing": "FileNotFoundError",
                "directory": "IsADirectoryError",
                "large": "ValueError",
                "error": expected.get("error"),
            }[state]
            if state == "error":
                assert snapshot["error"]["kind"] == kind
            return {"__vis_file_error__": {"kind": kind, "message": state}}
        assert tool == "edit"
        assert snapshot["size"] == len(text.encode("utf-8"))
        assert snapshot["data"] == _bytes(text.encode("utf-8"))
        if mutation in {"replace", "retarget"}:
            replacement.replace(path)
        if mutation == "change":
            target.write_text("external", encoding="utf-8")
        return {
            "__vis_write__": {
                "path": str(path),
                "data": _bytes(b"new"),
                "expect": hashlib.sha256(text.encode("utf-8")).hexdigest(),
            },
            "value": {"value": "preview"},
        }

    if case.get("policy") == "exact":
        monkeypatch.setattr(tempfile, "mkstemp", _deny)
    monkeypatch.syspath_prepend(str(SHIM.parent))
    shim = runpy.run_path(
        str(SHIM),
        init_globals={
            "__vis_file_call__": reply,
            "__VisGrep__": str,
            "__VisResultStr__": str,
        },
    )
    with (
        open(target, encoding="utf-8")
        if text is not None
        else tempfile.TemporaryFile() as descriptor
    ):
        with monkeypatch.context() as policy:
            if case.get("policy") == "read-only":
                policy.setattr(Path, "open", _deny)
            if "error" in expected:
                with pytest.raises((OSError, ValueError, RuntimeError)) as caught:
                    shim[tool](path, *(() if tool == "show" else ("old", "new")))
                observed["error"] = type(caught.value).__name__
            else:
                assert shim[tool](path, "old", "new") == "preview"
        if text is not None:
            observed.update(
                at_path=path.read_text(encoding="utf-8"),
                on_descriptor=descriptor.read(),
            )
    if mode is not None:
        observed["mode"] = stat.S_IMODE(path.stat().st_mode)
    assert observed == expected
