"""Public SDK domains share a lightweight PEP 420 parent without legacy aliases."""

import importlib
import sys
import types
from importlib.resources import files

import pytest
from blockether.vis.errors import ProtocolError
from blockether.vis.types import Event


def test_namespace_coexists_with_unrelated_modules(monkeypatch):
    unrelated = types.ModuleType("vis")
    sibling = types.ModuleType("blockether.unrelated")
    monkeypatch.setitem(sys.modules, "vis", unrelated)
    monkeypatch.setitem(sys.modules, "blockether.unrelated", sibling)
    parent = importlib.import_module("blockether")
    sdk = importlib.import_module("blockether.vis")
    assert parent.__spec__.origin is None
    assert sdk.__name__ == "blockether.vis"
    assert files(sdk).joinpath("py.typed").is_file()
    assert sys.modules["vis"] is unrelated
    assert sys.modules["blockether.unrelated"] is sibling


def test_engine_import_does_not_initialize_extension_host(tmp_path):
    import os
    import subprocess

    code = """
import sys
import blockether.vis
assert 'blockether.vis._outside' not in sys.modules
from blockether.vis import AsyncClient, Client, Extension, Session, state
from blockether.vis.types import Event, Response, Turn
assert callable(Client.local) and callable(AsyncClient.gateway)
assert callable(Session.get) and callable(state.get)
assert callable(Extension) and callable(Event.from_wire)
assert callable(Response) and callable(Turn)
assert 'blockether.vis._outside' not in sys.modules
assert not hasattr(blockether.vis, '_host')
"""
    result = subprocess.run(
        [sys.executable, "-c", code],
        cwd=tmp_path,
        env={**os.environ, "PYTHONPATH": os.pathsep.join(sys.path)},
        capture_output=True,
        text=True,
        timeout=20,
    )
    assert result.returncode == 0, result.stderr


def test_extension_worker_does_not_import_view_types_at_startup(tmp_path):
    import os
    import subprocess

    code = """
import sys
from blockether.vis import _binding, _declare, _logging, _records, _symbols, errors
from blockether.vis._backend.host import HostBackend
assert 'blockether.vis._entities.view' not in sys.modules
from blockether.vis import _shell_result
assert 'blockether.vis._types_generated' not in sys.modules
"""
    result = subprocess.run(
        [sys.executable, "-c", code],
        cwd=tmp_path,
        env={**os.environ, "PYTHONPATH": os.pathsep.join(sys.path)},
        capture_output=True,
        text=True,
        timeout=20,
    )
    assert result.returncode == 0, result.stderr


@pytest.mark.parametrize(
    "changes",
    [
        {"seq": True},
        {"seq": -1},
        {"seq": "1"},
        {"type": ""},
        {"session_id": None},
        {"turn_id": 1},
    ],
)
def test_event_boundary_rejects_invalid_envelopes(changes):
    with pytest.raises(ProtocolError):
        Event.from_wire({"type": "turn.delta", "session_id": "s", "seq": 1, **changes})
