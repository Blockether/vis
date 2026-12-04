"""Scoped declarations stay portable and never mutate settings during construction."""

import json
from itertools import combinations
from pathlib import Path

import pytest
from blockether.vis import Agent, Extension, testing
from test_agent_extension_lifecycle import gateway as gateway


def declaration(**fields):
    ext = Extension("settings-test", description="Settings test")
    name = fields.pop("id")
    handle = ext.setting(name, **fields)
    return ext._compile()._spec()["settings"][0], handle


def test_every_nonempty_scope_combination():
    schema = (
        Path(__file__).resolve().parents[2]
        / "vis-contract/resources/vis-contract/schema/toggle.json"
    )
    scopes = json.loads(schema.read_text())["$defs"]["scope"]["enum"]
    for size in range(1, len(scopes) + 1):
        for allowed in combinations(scopes, size):
            spec, _ = declaration(
                id="test_feature", label="Test feature", default=False, scopes=allowed
            )
            assert spec["scopes"] == list(allowed)
            assert spec["default"] is False


@pytest.mark.parametrize("scopes", [[], ["session", "session"], ["unknown"], "session"])
def test_invalid_scopes(scopes):
    with pytest.raises((ValueError, TypeError)):
        declaration(
            id="test_feature", label="Test feature", default=True, scopes=scopes
        )


def test_default_scope_and_outside_value():
    spec, setting = declaration(id="test_feature", label="Test feature", default=False)
    assert spec["scopes"] == ["global"]
    with testing.LocalBackend().bind():
        assert setting.get() is False


def test_enum_and_semantics():
    spec, _ = declaration(
        id="test_mode",
        label="Test mode",
        type="enum",
        default="on",
        choices=["off", "on"],
    )
    assert spec["choices"] == ["off", "on"]
    with pytest.raises(ValueError):
        declaration(
            id="test_mode",
            label="Test mode",
            type="enum",
            default="missing",
            choices=["off", "on"],
        )
    with pytest.raises(ValueError):
        declaration(id="test_mode", label="Test mode", default="on")


def test_text_and_secret_settings():
    spec, url = declaration(
        id="test_url",
        label="Test URL",
        type="string",
        default="",
        scopes=["global", "project"],
    )
    with testing.LocalBackend().bind():
        assert url.get() == ""
    assert "is_secret" not in spec
    token, _ = declaration(
        id="test_token", label="Test token", type="string", default="", is_secret=True
    )
    assert token["is_secret"] is True
    assert token["scopes"] == ["global"]
    with pytest.raises(ValueError):
        declaration(id="test_url", label="Test URL", type="string", default=1)
    with pytest.raises(ValueError):
        declaration(id="test_url", label="Test URL", type="string", default="a\nb")
    for wrong in ({"default": "x"}, {"default": "", "scopes": ["global", "project"]}):
        with pytest.raises(ValueError):
            declaration(
                id="test_token",
                label="Test token",
                type="string",
                is_secret=True,
                **wrong,
            )
    with pytest.raises(ValueError):
        declaration(id="test_flag", label="Test flag", default=False, is_secret=True)


def test_parent_nests_a_setting():
    parent, _ = declaration(id="test_feature", label="Test feature", default=True)
    child, _ = declaration(
        id="test_detail", label="Test detail", default=False, parent="test_feature"
    )
    assert "parent" not in parent
    assert child["parent"] == "test_feature"
    with pytest.raises(ValueError):
        declaration(id="test_detail", label="Test detail", default=False, parent=" ")


# Regression for #369: a setting declares a change hook that the host calls.
def test_on_change_declares_a_callable_hook():
    def record(old, new, scope):
        return None

    plain, _ = declaration(id="test_feature", label="Test feature", default=True)
    hooked, _ = declaration(
        id="test_feature", label="Test feature", default=True, on_change=record
    )
    assert "on_change" not in plain
    assert hooked["on_change"] is record
    with pytest.raises(TypeError):
        declaration(
            id="test_feature", label="Test feature", default=True, on_change="record"
        )


# Regression for #322 and #323: a 300-character description is valid, and a
# longer one names the setting, the field, the rule and the limit.
def test_description_limit_and_actionable_error():
    def mode(description):
        return declaration(
            id="steering_mode",
            label="Steering mode",
            type="enum",
            choices=["vibe", "control"],
            default="vibe",
            description=description,
        )

    assert mode("x" * 300)[0]["description"] == "x" * 300
    with pytest.raises(ValueError) as error:
        mode("x" * 301)
    assert str(error.value) == (
        "Invalid setting steering_mode: description is 301 characters; "
        "maximum is 300 (maxLength). Shorten the description."
    )
    with pytest.raises(ValueError, match="one line without line breaks"):
        mode("two\nlines")
    with pytest.raises(ValueError, match="minimum is 1"):
        mode("")


def test_application_bridge_rejects_host_only_settings_at_the_gateway(gateway):
    ext = Extension("settings-test", description="Settings test")
    ext.setting("test_feature", label="Test feature", default=True)
    from blockether.vis.errors import GatewayError

    client, state, _ = gateway
    with pytest.raises(GatewayError, match="invalid_client_extension"):
        with Agent("/work", client=client, extensions=[ext]):
            pytest.fail("The gateway accepted the declaration")
    assert state["manifests"] == {}


@pytest.mark.parametrize(
    "options",
    [
        {"read": lambda root: False},
        {"write": lambda root, value: None},
        {"read": False, "write": lambda root, value: None},
    ],
)
def test_external_setting_needs_both_callbacks(options):
    with pytest.raises(
        (TypeError, ValueError), match="read and write|dependentRequired"
    ):
        declaration(
            id="external_test",
            label="External",
            default=False,
            scopes=["project"],
            **options,
        )


def test_extension_compiles_once_and_batches_its_settings():
    from types import ModuleType, SimpleNamespace

    from blockether.vis import _binding
    from blockether.vis._backend.host import HostBackend
    from blockether.vis._declare import discover

    calls = []

    def validate(specs):
        calls.append([spec["id"] for spec in specs])
        return [{**spec, "scopes": ["global"]} for spec in specs]

    module = ModuleType("settings_test")
    extension = module.ext = Extension("settings-test", description="Settings test")
    for number in range(3):
        extension.setting(f"test_{number}", label="Test setting", default=True)
    host = HostBackend(SimpleNamespace(setting_declarations=validate))
    with _binding.bind(_binding.Binding(host, "host")):
        discover(module, resolve_env=lambda _: "{}")
        first = extension._compile()._spec()
        assert extension._compile()._spec() == first
        assert calls == [["test_0", "test_1", "test_2"]]
        first["settings"][0]["scopes"].append("project")
        assert extension._compile()._spec()["settings"][0]["scopes"] == ["global"]
        extension.setting("test_late", label="Late setting", default=False)
        extension.prompt = "New prompt."
        late = extension._compile()._spec()
        assert late["prompt"] == "New prompt."
        assert late["settings"][-1]["id"] == "test_late"
        assert calls[-1] == ["test_0", "test_1", "test_2", "test_late"]
        extension.prompt = "Changed prompt."
        assert extension._compile()._spec()["prompt"] == "Changed prompt."


def test_setting_declaration_keeps_the_host_error():
    from types import SimpleNamespace

    from blockether.vis import _binding
    from blockether.vis._backend.host import HostBackend

    def reject(specs):
        (spec,) = specs
        assert spec["default"] == "on"
        assert "is_persist" not in spec
        raise ValueError("Invalid setting: default must be true or false")

    door = SimpleNamespace(setting_declarations=reject)
    with _binding.bind(_binding.Binding(HostBackend(door), "host")):
        with pytest.raises(ValueError, match="default must be true or false"):
            declaration(id="external_test", label="Invalid", default="on")


def test_engine_free_host_still_rejects_an_invalid_default():
    from blockether.vis import _binding, _outside
    from blockether.vis._backend.host import HostBackend

    with _binding.bind(_binding.Binding(HostBackend(_outside.host), "host")):
        with pytest.raises(ValueError, match="boolean default"):
            declaration(id="external_test", label="Invalid", default="on")


def test_external_setting_rejects_an_async_read():
    # #477: `value()` cannot await, so it gave a coroutine where Settings gave the value.
    async def read(root):
        return True

    with pytest.raises(TypeError, match="read must not be async"):
        declaration(
            id="external_test",
            label="External",
            default=False,
            scopes=["project"],
            read=read,
            write=lambda root, value: None,
        )
