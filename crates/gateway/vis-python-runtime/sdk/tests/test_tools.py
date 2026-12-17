"""`vis.tools` calls another active session tool and sends its arguments as data.

The Vis runtime builds the answer; `extension_tools_test.clj` checks it in the engine.

The old callback wire cases need a replacement at the host boundary.
"""

from __future__ import annotations

import dataclasses
import functools
from types import SimpleNamespace

import blockether.vis as vis
import pytest
from blockether.vis import _binding, _contracts, _outside, _record_wire, _symbols
from blockether.vis._backend.host import HostBackend
from blockether.vis.activity import ActivityGroup


def test_calls_the_tool_py3_names_and_answers_the_host_value():
    calls = []
    answer = object()

    def call_tool(*args, **kwargs):
        calls.append((args, kwargs))
        return answer

    with vis.testing.LocalBackend() as backend, backend.bind(session_id="test"):
        backend.add_tool("spel.reserve", call_tool)
        assert vis.tools.spel.reserve("x-login", profile="x-com") is answer
        assert vis.tools.get("spel.reserve")("x-login") is answer
    assert calls == [(("x-login",), {"profile": "x-com"}), (("x-login",), {})]
    assert repr(vis.tools.spel.reserve) == "<Vis tool spel.reserve>"


@dataclasses.dataclass(frozen=True)
class Status:
    """A model with derived data, as a project package defines it."""

    env: str
    phases: tuple[int, ...] = ()

    @property
    def next_phase(self) -> int:
        return len(self.phases) + 1

    @functools.cached_property
    def label(self) -> str:
        return self.env.lower()

    @property
    def _hidden(self) -> int:
        return 0

    def text_report(self) -> str:
        return f"STATUS: {self.env}"

    __str__ = text_report


def test_record_plan_is_local_and_never_reuses_values():
    from blockether.vis._records import encode

    @dataclasses.dataclass
    class Item:
        value: int

        @property
        def label(self):
            return self.value + 1

        def __str__(self):
            return str(self.value)

    rows = [Item(1), Item(2)]
    result = encode(rows)
    assert [row["__vis_text__"] for row in result] == ["1", "2"]
    assert [row["__vis_attrs__"]["label"] for row in result] == [2, 3]
    Item.extra = property(lambda self: self.value * 2)
    assert encode(rows)[1]["__vis_attrs__"]["extra"] == 4


def report(status: Status) -> str:
    return status.text_report()


def test_sends_model_properties_and_rebuilds_records_that_carry_them():
    # Regression #367: public properties travel as fields and do not block a rebuild.
    status = Status("DEV04", (1,))
    assert _record_wire._derived_names(Status) == ("next_phase", "label")
    assert _record_wire._derived_text(status) == "STATUS: DEV04"
    assert _record_wire._derived_names(ActivityGroup) == ()
    assert _record_wire._derived_text(ActivityGroup("g", "Run", ())) is None
    sent = {"env": "DEV04", "phases": [1], "next_phase": 2, "label": "dev04"}
    args, _ = _symbols._call_arguments(report, [sent], {})
    [record] = args
    assert isinstance(record, Status)
    assert (record.env, list(record.phases)) == ("DEV04", [1])
    with pytest.raises(TypeError, match="unknown fields other"):
        _symbols._call_arguments(report, [{**sent, "other": 1}], {})


def test_sends_dataclass_arguments_as_their_public_fields(monkeypatch):
    @dataclasses.dataclass(frozen=True)
    class Target:
        url: str
        _secret: str = "hidden"

    calls = []
    door = SimpleNamespace(
        call_tool=lambda tool, args, kwargs: calls.append((args, kwargs))
    )
    binding = _binding.Binding(
        HostBackend(door), "host", session_id="test", call="tool"
    )
    with _binding.bind(binding):
        assert (
            vis.tools.get("spel.open")("r-1", targets=(Target("https://x.com"),))
            is None
        )
    assert calls == [
        (
            ["r-1"],
            {
                "targets": [
                    {
                        "__vis_object__": "Target",
                        "__vis_attrs__": {"url": "https://x.com"},
                    }
                ]
            },
        )
    ]
    with _binding.bind(binding):
        assert vis.tools.get("spel.open")(SimpleNamespace(id="r-2", _x=1)) is None
    assert calls[-1] == ([{"id": "r-2"}], {})


def test_bash_binds_the_host_process_handle():
    seen = []

    def call_tool(tool, args, kwargs):
        seen.append((tool, args, kwargs))
        return _outside.shell({"command": args[0]})

    door = SimpleNamespace(call_tool=call_tool, shell_task=_outside.shell_task)
    binding = _binding.Binding(
        HostBackend(door), "host", session_id="test", call="tool"
    )
    with _binding.bind(binding):
        handle = vis.tools.bash("printf ready")
        try:
            result = handle.result(timeout=5)
            assert result.out == "ready"
            assert result.shell == "bash"
            assert (
                result["op"]
                == _contracts.definition("shell-result", "shell_result")["properties"][
                    "op"
                ]["const"]
            )
        finally:
            handle.cancel()
    assert seen == [("bash", ["printf ready"], {})]


def test_needs_a_tool_name():
    with vis.testing.LocalBackend() as backend, backend.bind(session_id="test"):
        with pytest.raises(ValueError, match="expected a tool name"):
            vis.tools.get("")
    with pytest.raises(AttributeError):
        _ = vis.tools._private


def test_refuses_outside_a_vis_session():
    with pytest.raises(vis.errors.NotBound, match="no Vis binding"):
        vis.tools.spel.reserve("x-login")
