"""Instance declarations preserve the extension contract."""

from __future__ import annotations

import asyncio
import json
import os
import sys
from dataclasses import dataclass
from importlib import metadata
from types import ModuleType
from typing import Annotated

import pytest
from blockether.vis import Extension, Shell, _binding, _contracts, errors, hitl, testing
from blockether.vis._declare import discover, load_entry_point
from blockether.vis._ops import mirror_class
from blockether.vis.activity import Activity, ActivityPresentation
from blockether.vis.types import Answer, Catalog, Items, ShellResult


def greet(name: str) -> str:
    """Return a greeting for a name."""
    return f"Hello, {name}!"


def open_app(event):
    """Open the greeter app."""
    return event


def test_decorators_declare_tools_commands_and_app_callbacks():
    ext = Extension(
        "vis-greeter", description="Small greeting tools for Vis.", alias="greeter"
    )
    assert ext.tool(greet) is greet
    assert ext.slash("greet", description="Greet a person.")(greet) is greet
    assert (
        ext.app(placement="session", key="greet", title="Greeter")(open_app) is open_app
    )
    declaration = ext._compile()._spec()
    (tool,) = declaration["symbols"]
    assert tool["name"] == "greet" and tool["fn"]("Ada") == "Hello, Ada!"
    (command,) = declaration["slash_commands"]
    assert command["name"] == "greet" and command["run"]("Ada") == "Hello, Ada!"
    assert declaration["session_app"] == {
        "marker": "session_app",
        "key": "greet",
        "title": "Greeter",
        "open": f"{open_app.__module__}:open_app",
    }


def test_alias_defaults_to_the_normalized_name_when_tools_are_declared():
    module = ModuleType("greeter")
    module.ext = Extension("vis-team-greeter", description="Greet a team.")
    module.ext.tool(greet)

    assert discover(module)._compile()._spec()["alias"] == "team_greeter"


def test_discover_validates_and_resolves_environment_once(monkeypatch):
    module = ModuleType("greeter")
    name = "VIS_TEST_DECLARE_ENV"
    monkeypatch.delenv(name, raising=False)
    ext = Extension(
        "greeter", description="Greet a person.", permissions={"env": [name]}
    )
    module.ext = ext
    module.same_extension = ext
    calls = []

    def resolve(names):
        calls.append(json.loads(names))
        return json.dumps({name: "greeting"})

    assert name not in os.environ
    assert discover(module, resolve_env=resolve) is ext
    assert discover(module, resolve_env=resolve) is ext
    assert os.environ[name] == "greeting"
    assert calls == [[name]]


def test_discover_rejects_missing_and_ambiguous_declarations():
    module = ModuleType("greeter")
    with pytest.raises(errors.ExtensionNotFound, match="greeter"):
        discover(module)
    module.first = Extension("first", description="First extension.")
    module.second = Extension("second", description="Second extension.")
    with pytest.raises(errors.AmbiguousExtension, match="greeter"):
        discover(module)


@dataclass
class SearchResult:
    nodes: Annotated[list[str], Items]
    total: int


class Search:
    def search(self) -> SearchResult:
        """Find matching nodes."""
        return SearchResult(["Extension"], 1)


def test_catalog_reads_only_public_tool_metadata():
    ext = Extension(
        "vis-graphify",
        description="Search the graph.",
        permissions={"env": ["NO_READ"]},
    )
    ext.method(tag="verification")(Search.search)
    ext.expose(Search(), name="graph")

    @ext.tool(is_hidden=True)
    def hidden() -> None:
        """Do not include this tool in the catalog."""
        pytest.fail("catalog invoked a tool")

    @ext.provider("graph", "Graph")
    async def invalid_for_registration():
        pytest.fail("catalog invoked a provider callback")

    catalog = Catalog(ext)
    testing.assert_catalog(catalog, names=["graph.search"])
    tool = catalog.spec("graph.search")
    assert tool.tag == "verification" and tool.returns.sequence_field == "nodes"
    with pytest.raises(ValueError, match="Unknown catalog name"):
        catalog.spec("hidden")


def test_items_preserves_graphify_sequence_contract():
    new = Extension("vis-graphify", description="Search the graph.", alias="graphify")
    new.method(tag="verification")(Search.search)
    new.expose(Search(), name="graph")
    method = new._compile()._spec()["symbols"][0]["methods"][0]
    assert method["tag"] == "verification"
    contract = method["contract"]
    assert _contracts.validate("symbol", "declaration", contract) == contract
    returns = contract["returns"]
    assert returns["name"] == "SearchResult"
    assert returns["sequence_field"] == "nodes"
    assert [field["name"] for field in returns["fields"]] == ["nodes", "total"]
    assert method["fn"]().nodes == ["Extension"]


@pytest.mark.parametrize(
    ("annotations", "message"),
    [
        (
            {
                "first": Annotated[list[str], Items],
                "second": Annotated[tuple[str], Items],
            },
            "one",
        ),
        ({"text": Annotated[str, Items]}, "list or tuple"),
        ({"_hidden": Annotated[list[str], Items]}, "public"),
    ],
)
def test_items_rejects_invalid_backing_fields(annotations, message):
    result = dataclass(type("Result", (), {"__annotations__": annotations}))

    def search():
        """Find matching nodes."""

    search.__annotations__ = {"return": result}
    ext = Extension("search", description="Search the graph.", alias="graphify")
    ext.tool(search)
    with pytest.raises(TypeError, match=message):
        ext._compile()._spec()


def test_setting_uses_the_same_contract_and_reads_from_the_bound_backend():
    class SettingsBackend:
        def call(self, op, args, binding):
            assert op == "Setting.get"
            setting = args["self"]
            assert setting["default"] is True
            return values[setting["extension"], setting["name"]]

        async def acall(self, op, args, binding):
            return self.call(op, args, binding)

    values = {("greeter", "enabled"): False}
    ext = Extension("greeter", description="Greet a person.")
    enabled = ext.setting("enabled", label="Enable greetings", default=True)
    assert ext._compile()._spec()["settings"] == [
        {
            "id": "enabled",
            "label": "Enable greetings",
            "default": True,
            "type": "boolean",
            "scopes": ["global"],
        }
    ]
    with pytest.raises(errors.NotBound):
        enabled.get()
    with _binding.bind(_binding.Binding(SettingsBackend(), "sync")):
        assert enabled.get() is False
    with _binding.bind(_binding.Binding(SettingsBackend(), "async")):
        assert asyncio.run(mirror_class(type(enabled)).get(enabled)) is False


def test_entry_point_selects_an_extension_in_its_module(monkeypatch):
    module = ModuleType("greeter")
    module.ext = Extension("greeter", description="Greet a person.")
    module.other = Extension("other", description="Another extension.")
    monkeypatch.setitem(sys.modules, module.__name__, module)
    entries = metadata.EntryPoints(
        [
            metadata.EntryPoint("greet", "greeter:ext", "vis.extensions"),
            metadata.EntryPoint("greet", "greeter:other", "some.other.group"),
        ]
    )
    monkeypatch.setattr(metadata, "entry_points", entries.select)
    assert load_entry_point("greet") is module.ext
    with pytest.raises(errors.ExtensionNotFound, match="missing"):
        load_entry_point("missing")


def test_env_names_must_match_the_extension_contract():
    from blockether.vis import _contracts

    ext = Extension(
        "greeter", description="Greet a person.", permissions={"env": ["ÇA"]}
    )
    assert any(
        "env.0" in item
        for item in _contracts.problems("extension", "permissions", {"env": ["ÇA"]})
    )
    with pytest.raises(ValueError, match="environment variable names"):
        ext._compile()._spec()


def test_failed_validation_does_not_load_or_resolve_environment():
    module = ModuleType("greeter")
    module.ext = Extension("", description="Greet a person.")

    def fail_if_called(names):
        pytest.fail("Invalid declarations must not resolve environment variables")

    with pytest.raises(ValueError, match="requires name"):
        discover(module, resolve_env=fail_if_called)
    module.ext = Extension("greeter", description="Greet a person.")
    assert discover(module) is module.ext


def test_wire_result_exports_keep_their_type():
    with testing.LocalBackend() as backend, backend.bind(session_id="test"):
        backend.answer_with({"value": "reply"})
        answer = hitl.ask("Reply")
        assert isinstance(answer, Answer) and answer.values == {"value": "reply"}
        result = Shell("printf done").wait()
        assert isinstance(result, ShellResult) and result.out == "done"


def test_items_in_a_non_stringized_dataclass_annotation():
    namespace = {
        "__name__": __name__,
        "dataclass": dataclass,
        "Annotated": Annotated,
        "Items": Items,
    }
    exec(
        compile(
            "@dataclass\nclass Page:\n    rows: Annotated[tuple['Row', ...], Items]\n",
            "<items>",
            "exec",
            dont_inherit=True,
        ),
        namespace,
    )

    def search():
        """Return one page of rows."""

    search.__annotations__ = {"return": namespace["Page"]}
    ext = Extension("search", description="Find rows.", alias="find")
    ext.tool(search)
    contract = ext._compile()._spec()["symbols"][0]["contract"]
    assert contract["returns"]["sequence_field"] == "rows"
    assert _contracts.validate("symbol", "declaration", contract) == contract


def test_host_callback_decorators_keep_their_wire_declarations():
    def handle(event):
        """Handle one host event."""
        return event

    def token():
        """Read the provider token."""
        return None

    trigger = {"kind": "every", "seconds": 3600}
    ext = Extension("host", description="Handle host events.")
    ext.keybinding("h", label="Handle an event")(handle)
    ext.keybinding("n", action="new-session")
    ext.automation("hourly", triggers=[trigger])(handle)
    ext.hook(when="after", op="bash")(handle)
    ext.network_filter(handle)
    ext.provider("host", "Host")(token)
    ext.grant("~/tool", reason="Run the host tool.")
    spec = ext._compile()._spec()
    event = {"kind": "sample"}
    callback, builtin = spec["keybindings"]
    assert callback["key"] == "h" and callback["run"](event) == event
    assert builtin == {"marker": "keybinding", "key": "n", "action": "new-session"}
    (automation,) = spec["automations"]
    assert automation["key"] == "hourly" and automation["triggers"] == [trigger]
    assert automation["run"](event) == event
    (hook,) = spec["op_hooks"]
    assert hook["ops"] == ["bash"] and hook["phase"] == "after"
    assert hook["fn"](event) == event
    assert spec["network_filters"][0]["fn"](event) == event
    (provider,) = spec["providers"]
    assert provider["id"] == "host" and provider["get_token_fn"]() is None
    assert spec["grants"] == [
        {
            "marker": "grant",
            "path": "~/tool",
            "mode": "read",
            "reason": "Run the host tool.",
        }
    ]


def test_tool_activity_accepts_the_public_presentation():
    ext = Extension("greeter", description="Greet a person.", alias="greeter")

    def render(**event):
        return ActivityPresentation(headline=event["result"], summary="Greeting sent.")

    ext.tool(
        activity=Activity(label="Greet a person", render=render, show_start=False)
    )(greet)
    tool = ext._compile()._spec()["symbols"][0]
    assert (
        _contracts.validate("activity", "declaration", tool["activity"])
        == tool["activity"]
    )
    with testing.LocalBackend() as backend, backend.bind(call={}):
        assert tool["fn"]("Ada") == "Hello, Ada!"
        assert [row["headline"] for row in backend.activities] == ["Hello, Ada!"]


def test_a_discovered_automation_loads_without_jsonschema(monkeypatch):
    # The Python of an extension worker may not have it. The host checks the declaration.
    from blockether.vis._symbols import Automation

    def build():
        triggers = [{"kind": "every", "seconds": 3600}]
        return Automation(key="tick", run=print, triggers=triggers, doc="Tick.")

    _contracts._validator.cache_clear()
    monkeypatch.setitem(sys.modules, "jsonschema", None)
    with pytest.raises(ImportError):
        build()
    token = _contracts.host_checks.set(True)
    try:
        assert build().triggers == ({"kind": "every", "seconds": 3600},)
    finally:
        _contracts.host_checks.reset(token)
