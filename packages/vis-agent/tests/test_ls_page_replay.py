"""The listing shim passes the host page envelope to the runtime."""

import sys
from pathlib import Path
from runpy import run_path

import pytest


def test_listing_passes_the_host_page_to_the_runtime(monkeypatch):
    shim = Path(__file__).parents[3] / "resources/vis-host-python/ls.py"
    if not shim.is_file():
        pytest.skip("The host shim is not in this checkout.")
    monkeypatch.setattr(sys, "dont_write_bytecode", True)
    monkeypatch.syspath_prepend(str(shim.parent))
    window = {"door": "page_all", "token": "00000000-0000-4000-8000-000000000001"}
    reply = {
        "__vis_page__": {
            "text": "First page",
            "next": None,
            "next_offset": None,
            "data": {},
            "all": window,
        }
    }
    calls = []
    page = object()

    def call(paths, args, opts):
        calls.append((paths, args, opts))
        return reply

    def decode(value):
        assert value is reply
        return page

    guest = run_path(
        str(shim), init_globals={"__vis_ls_page__": call, "__vis_as_result__": decode}
    )
    assert guest["ls"](".", limit=1) is page
    assert calls == [(".", (), {"limit": 1})]
