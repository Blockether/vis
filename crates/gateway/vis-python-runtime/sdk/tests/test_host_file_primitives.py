"""Check that Python sends raw arguments and never opens a file for a tool."""

import json
import sys
from pathlib import Path

import pytest
from sdk_paths import RUNTIME

SHIM = RUNTIME / "resources/vis-host-python/file.py"
if not SHIM.is_file():
    pytest.skip("The host shim is not in this checkout.", allow_module_level=True)


def load_shim(monkeypatch, call):
    monkeypatch.syspath_prepend(str(SHIM.parent))
    # The shim folder is a tracked resource: write no bytecode cache into it.
    monkeypatch.setattr(sys, "dont_write_bytecode", True)
    scope = {
        "__vis_file_call__": call,
        "__vis_as_result__": lambda reply: reply["__vis_page__"]["text"],
        "__VisResultStr__": str,
    }
    exec(compile(SHIM.read_text(encoding="utf-8"), str(SHIM), "exec"), scope)
    return scope


@pytest.mark.parametrize("tool", ["show", "edit"])
@pytest.mark.parametrize("refused", [True, False])
def test_file_call_is_one_raw_request(tool, refused, monkeypatch):
    calls = []

    def reply(request):
        calls.append(json.loads(json.dumps(request)))
        if refused:
            return {
                "__vis_file_error__": {"kind": "PermissionError", "message": "blocked"}
            }
        if tool == "show":
            return {
                "__vis_page__": {
                    "text": "result",
                    "next_offset": None,
                    "next": None,
                    "data": {},
                }
            }
        return {"value": "result"}

    run = load_shim(monkeypatch, reply)[tool]
    path = Path("~/not-a-real-file.txt")
    args = (2, None) if tool == "show" else ([("old", "new")],)
    if refused:
        with pytest.raises(PermissionError, match="blocked"):
            run(path, *args)
    else:
        assert run(path, *args) == "result"
    tail = [2, None, {"limit": 250}] if tool == "show" else [[["old", "new"]], None]
    assert calls == [{"tool": tool, "args": [str(path), *tail], "kwargs": None}]


def test_legacy_invalid_path_restores_the_original_error(monkeypatch):
    original = LookupError("path conversion happened")

    class BadPath:
        def __fspath__(self):
            raise original

    error = {"kind": "TypeError", "message": "Change the path."}
    show = load_shim(monkeypatch, lambda _: {"__vis_file_error__": error})["show"]
    with pytest.raises(TypeError, match="Change the path"):
        show(BadPath())
    error["message"] = "Give a file path string."
    with pytest.raises(LookupError) as raised:
        show(BadPath())
    assert raised.value is original
