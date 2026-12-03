"""A repair decision carries text and visible notes, not a file write."""

import pytest
from blockether.vis import hooks, testing


@pytest.fixture(autouse=True)
def hook_backend():
    with testing.LocalBackend().bind(call=object()):
        yield


def test_repair_is_a_pure_decision():
    assert hooks.repair("(a)\n", notes=["Added a closing parenthesis."]) == {
        "marker": "repair",
        "source": "(a)\n",
        "notes": ["Added a closing parenthesis."],
    }


def test_decision_builders_take_markers_from_the_gateway_schema(monkeypatch):
    monkeypatch.setattr(hooks, "rule", lambda name, key, *_: f"{name}/{key}")
    assert hooks.block("Stop")["marker"] == "gateway/hook_block"
    assert hooks.repair("x", notes=["Add x"])["marker"] == "gateway/hook_repair"
    assert hooks.env({"MODE": "dev"})["marker"] == "gateway/hook_env"


@pytest.mark.parametrize(
    "source,notes",
    [(None, ["Added a bracket."]), ("x", []), ("x", "note"), ("x", [""]), ("x", [1])],
)
def test_repair_rejects_invalid_decisions(source, notes):
    with pytest.raises((TypeError, ValueError)):
        hooks.repair(source, notes=notes)
