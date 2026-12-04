"""Check the facts sent to the host discovery tools."""

import sys
from collections import namedtuple
from pathlib import Path

import pytest

SHIMS = Path(__file__).resolve().parents[3] / "resources/vis-host-python"
if not (SHIMS / "vis_introspection.py").is_file():
    pytest.skip("The host shims are not in this checkout.", allow_module_level=True)


def test_apropos_sends_only_search_facts(monkeypatch):
    monkeypatch.syspath_prepend(str(SHIMS))
    monkeypatch.setattr(sys, "dont_write_bytecode", True)
    import vis_introspection

    calls = []
    signature_reads = []

    def def_calls():
        signature_reads.append(True)
        return {"helper": "helper()"}

    def apropos(*args):
        calls.append(args)
        return {"value": [], "row_displays": [], "__vis_display__": ""}

    def doc(*args):
        calls.append(args)

    ns = {
        "__vis_AproposItem__": namedtuple("AproposItem", "type name body"),
        "__vis_apropos__": apropos,
        "__vis_doc__": doc,
        "__vis_def_calls__": def_calls,
        "__vis_def_docs__": lambda: {"helper": "Do a task."},
        "__vis_docs__": {"tool": "Search here."},
        "__vis_kinds__": {"tool": "tool"},
        "__vis_calls__": {"tool": "tool()"},
        "__vis_sigs__": {"tool": "()"},
        "__vis_keys__": {"tool": "No arguments."},
        "__vis_results__": {"tool": "One row."},
    }
    vis_introspection.install(ns)
    ns["apropos"]("^tool$")
    assert len(calls) == 1
    assert calls[0][0] == {
        "names": ["apropos", "doc"],
        "docs": {"tool": "Search here."},
        "kinds": {"tool": "tool"},
        "def_docs": {"helper": "Do a task."},
    }
    assert not signature_reads
    ns["doc"]("tool")
    assert len(calls) == 2
    assert calls[1][0]["calls"] == {"tool": "tool()"}
    assert calls[1][0]["def_calls"] == {"helper": "helper()"}
    assert len(signature_reads) == 1
