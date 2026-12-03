"""Check that a Python listing page delegates page count validation."""

import sys
from pathlib import Path

import pytest


@pytest.mark.parametrize("count", [None, 1, 0, -3, 0.5, "2", False])
def test_listing_window_passes_an_unchanged_replay_to_the_host(count, monkeypatch):
    shim = Path(__file__).parents[3] / "resources/vis-host-python/ls.py"
    if not shim.is_file():
        pytest.skip("The host shim is not in this checkout.")
    monkeypatch.setattr(sys, "dont_write_bytecode", True)
    monkeypatch.syspath_prepend(str(shim.parent))
    from vis_results import install

    replay = {"tool": "ls", "args": ["."], "kwargs": {"limit": 1}}
    window = {"door": "page.all", "replay": replay}
    received = []

    def reply(paths, args, opts):
        assert (paths, args, opts) == (".", (), {"limit": 1})
        return {
            "__vis_page__": {
                "text": "First page",
                "next": None,
                "next_offset": None,
                "data": {},
                "all": window,
            }
        }

    def page_call(request):
        received.append(request)
        n = request["max_pages"]
        if n is None or (type(n) is int and n > 0):
            return "Full window"
        return {
            "__vis_file_error__": {
                "kind": "ValueError",
                "message": "The page count must be positive.",
            }
        }

    class Display(dict):
        __vis_log_page__ = __vis_log_spec__ = __next__ = None

    scope = {
        "__VisGrep__": str,
        "__VisTextPage__": str,
        "__VisResultStr__": str,
        "__VisDict__": Display,
        "__VisResult__": Display,
        "__VisShell__": Display,
        "__vis_as_result__": str,
        "__vis_ls_page__": reply,
        "__vis_page_call__": page_call,
    }
    exec(compile(shim.read_text(), str(shim), "exec"), scope)
    install(scope)
    page = scope["ls"](".", limit=1)
    if count is None or (type(count) is int and count > 0):
        assert page.all(count) == "Full window"
    else:
        with pytest.raises(ValueError, match=r"^The page count must be positive\.$"):
            page.all(count)
    expected = count if count is None or isinstance(count, int) else False
    assert received == [{**window, "max_pages": expected}]
    assert type(received[0]["max_pages"]) is type(expected)
