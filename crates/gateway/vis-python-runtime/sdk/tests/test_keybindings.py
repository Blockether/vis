"""TUI key bindings that an extension declares (live apps C3)."""

import pytest
from blockether.vis import Extension


def test_command_binding_spec_keeps_only_given_fields():
    ext = Extension("keys", description="Key bindings.")
    ext.keybinding("t", command="/test --fast", label="Run tests")
    assert ext._compile()._spec()["keybindings"][0] == {
        "marker": "keybinding",
        "key": "t",
        "command": "/test --fast",
        "label": "Run tests",
    }


def test_action_binding_moves_a_tui_verb():
    ext = Extension("keys", description="Key bindings.")
    ext.keybinding("N", action="new-session", group="Session")
    spec = ext._compile()._spec()["keybindings"][0]
    assert spec == {
        "marker": "keybinding",
        "key": "N",
        "action": "new-session",
        "group": "Session",
    }


def test_run_binding_hands_its_function_to_the_host():
    def deploy(ctx):
        return None

    ext = Extension("keys", description="Key bindings.")
    ext.keybinding("d", label="Deploy", group="Release")(deploy)
    spec = ext._compile()._spec()["keybindings"][0]
    assert spec == {
        "marker": "keybinding",
        "key": "d",
        "label": "Deploy",
        "group": "Release",
        "run": deploy,
    }


@pytest.mark.parametrize(
    ("args", "kwargs", "message"),
    [
        (("tt",), {"action": "new-session"}, "one printable ASCII character"),
        ((" ",), {"action": "new-session"}, "one printable ASCII character"),
        (("t",), {}, "exactly one of command"),
        (("t",), {"command": "/x", "label": "X", "action": "a"}, "exactly one"),
        (("t",), {"command": "test", "label": "X"}, "starts with '/'"),
        (("t",), {"command": "/" + "x" * 200, "label": "X"}, "at most 200"),
        (("t",), {"command": "/test"}, "requires label"),
        (("t",), {"action": "NewSession"}, "kebab case"),
        (("t",), {"command": "/test", "label": "x" * 41}, "at most 40"),
        (("t",), {"action": "new-session", "group": "x" * 25}, "at most 24"),
        (("t",), {"run": print}, "requires label"),
        (
            ("t",),
            {"run": print, "command": "/x", "label": "X"},
            "unexpected keyword argument",
        ),
        (("t",), {"run": "deploy", "label": "X"}, "callable"),
    ],
)
def test_binding_refuses_a_broken_field(args, kwargs, message):
    ext = Extension("keys", description="Key bindings.")
    fields = kwargs.copy()
    run = fields.pop("run", None)
    with pytest.raises((TypeError, ValueError), match=message):
        decorator = ext.keybinding(*args, **fields)
        if decorator is not None:
            decorator(run)
        elif run is not None:
            ext.keybinding(*args, **fields, run=run)
        ext._compile()._spec()


def test_extension_carries_its_bindings_in_order():
    ext = Extension("keys", description="Key bindings.")
    ext.keybinding("t", command="/test", label="Test")
    ext.keybinding("n", action="new-session")
    assert [b["key"] for b in ext._compile()._spec()["keybindings"]] == ["t", "n"]


def test_extension_refuses_a_value_that_is_no_binding():
    with pytest.raises(TypeError, match="Keybinding declarations"):
        Extension(
            name="keys", description="Key bindings.", keybindings=["t"]
        )._compile()._spec()
