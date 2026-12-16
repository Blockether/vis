"""Extension declarations work with the same API in a checkout and an installed wheel."""

import runpy
from dataclasses import FrozenInstanceError

import pytest
from blockether.vis import Extension


def test_declaration_has_no_register_step():
    ext = Extension("greeter", description="Greeting tools.")
    assert ext._compile()._spec()["name"] == "greeter"
    assert not hasattr(ext, "register")


def test_importable_extension_exposes_typed_tools(tmp_path):
    source = tmp_path / "greeter.py"
    source.write_text(
        "\n".join(
            [
                "from __future__ import annotations",
                "from dataclasses import dataclass",
                "from blockether.vis import Extension",
                "@dataclass(frozen=True)",
                "class Greeting:",
                '    """A greeting for one person."""',
                "    text: str",
                'ext = Extension("greeter", description="Greeting tools.", alias="greet")',
                "@ext.tool",
                "def greet(name: str, *, loud: bool = False) -> Greeting:",
                '    """Greet one person, optionally in uppercase."""',
                '    text = "Hello " + name',
                "    return Greeting(text.upper() if loud else text)",
            ]
        ),
        encoding="utf-8",
    )
    module = runpy.run_path(str(source))
    declaration = module["ext"]._compile()._spec()
    tool = declaration["symbols"][0]
    assert declaration["name"] == "greeter"
    assert tool["name"] == "greet"
    assert (
        tool["contract"]["description"] == "Greet one person, optionally in uppercase."
    )
    assert "loud: bool" in tool["doc"]
    assert tool["params"] == ["name"]
    # #197: the engine preserves keyword arguments rather than folding maps.
    result = tool["fn"]("Ada", loud=True)
    assert isinstance(result, module["Greeting"])
    assert result.text == "HELLO ADA"
    with pytest.raises(FrozenInstanceError):
        result.text = "changed"
    other = Extension("second", description="A second declaration.")
    assert other._compile()._spec()["name"] == "second"
    assert module["ext"]._compile()._spec()["name"] == "greeter"


def test_thin_entry_registers_tool_from_separate_package(tmp_path, monkeypatch):
    """The guide's thin entry registers and calls an ordinary package function."""
    import sys

    package = tmp_path / "einmal" / "src" / "einmal"
    package.mkdir(parents=True)
    (package / "__init__.py").write_text(
        'from __future__ import annotations\ndef status() -> str:\n    """Return the company integration status."""\n    return "ready"\n',
        encoding="utf-8",
    )
    entry = tmp_path / ".vis" / "extensions" / "einmal.py"
    entry.parent.mkdir(parents=True)
    entry.write_text(
        'from blockether.vis import Extension\nfrom einmal import status\next = Extension("einmal", description="Company tools.", alias="einmal")\next.tool(status)\n',
        encoding="utf-8",
    )
    monkeypatch.syspath_prepend(str(package.parent))
    monkeypatch.delitem(sys.modules, "einmal", raising=False)
    try:
        module = runpy.run_path(str(entry))
        assert module["status"]() == "ready"
        declaration = module["ext"]._compile()._spec()
        assert declaration["name"] == "einmal"
        tool = declaration["symbols"][0]
        assert tool["name"] == "status"
        assert (
            tool["contract"]["description"] == "Return the company integration status."
        )
        assert "Returns: str" in tool["doc"]
        assert tool["fn"]() == "ready"
    finally:
        sys.modules.pop("einmal", None)


@pytest.mark.parametrize("filename", ["issue176_demo.py", "issue176_bridge.py"])
def test_entrypoint_import_collision_has_actionable_error(
    tmp_path, monkeypatch, filename
):
    # Issue #176: an entrypoint can shadow the package imported by its tool.
    import sys

    package = tmp_path / "src" / "issue176_demo"
    package.mkdir(parents=True)
    (package / "__init__.py").write_text("", encoding="utf-8")
    (package / "core.py").write_text("VALUE = 'OK'\n", encoding="utf-8")
    entry = tmp_path / ".vis" / "extensions" / filename
    entry.parent.mkdir(parents=True)
    entry.write_text(
        "import importlib\nfrom blockether.vis import Extension\n"
        "ext = Extension('issue176-collision', description='Import collision fixture', alias='issue176_demo')\n"
        "@ext.tool\n"
        "def ping():\n"
        "    'Return the implementation value.'\n"
        "    return importlib.import_module('issue176_demo.core').VALUE\n",
        encoding="utf-8",
    )
    monkeypatch.syspath_prepend(str(package.parent))
    monkeypatch.syspath_prepend(str(entry.parent))
    module_names = ("issue176_demo", "issue176_demo.core")
    for name in module_names:
        monkeypatch.delitem(sys.modules, name, raising=False)
    try:
        module = runpy.run_path(str(entry))
        declaration = module["ext"]._compile()._spec()
        ping = declaration["symbols"][0]["fn"]
        import_path = list(sys.path)
        for _ in range(2):
            if filename == "issue176_demo.py":
                with pytest.raises(ModuleNotFoundError, match="issue176_demo"):
                    ping()
            else:
                assert ping() == "OK"
            assert module["ext"]._compile()._spec()["name"] == declaration["name"]
            assert declaration["alias"] == "issue176_demo"
            assert sys.path == import_path
    finally:
        for name in module_names:
            sys.modules.pop(name, None)


def test_object_tools_keep_method_metadata_and_raise_normally():
    ext = Extension("tools", description="Example tools.", alias="tools")

    class Tools:
        @ext.method(tag="mutation", is_hidden=True)
        def save(self, value: str) -> str:
            """Save a nonempty value."""
            if not value:
                raise ValueError("value is empty")
            return value

        def _private(self):
            raise AssertionError("private method must not be exposed")

    ext.expose(Tools(), name="tools")
    namespace = ext._compile()._spec()["symbols"][0]
    assert namespace["marker"] == "namespace"
    assert len(namespace["methods"]) == 1
    method = namespace["methods"][0]
    assert namespace["name"] + "." + method["name"] == "tools.save"
    assert method["tag"] == "mutation"
    assert method["hidden"] is True
    assert method["fn"]("value") == "value"
    with pytest.raises(ValueError, match="value is empty"):
        method["fn"]("")


@pytest.mark.parametrize(
    "kwargs, message",
    [
        ({"name": "", "description": "Tools."}, "requires name"),
        ({"name": "tools", "description": ""}, "requires description"),
        (
            {"name": "tools", "description": "Tools.", "symbols": [object()]},
            "must contain Symbol declarations",
        ),
        ({"name": "tools", "description": "Tools.", "ctx": {}}, "must be a callable"),
        (
            {"name": "tools", "description": "Tools.", "permissions": {"env": "TOKEN"}},
            "must be a list",
        ),
    ],
)
def test_invalid_declarations_fail_before_registration(kwargs, message):
    with pytest.raises((TypeError, ValueError), match=message):
        Extension(**kwargs)._compile()._spec()


@pytest.mark.parametrize("kwargs", [{"name": "tools"}, {"description": "Tools"}])
def test_required_declaration_fields_are_constructor_arguments(kwargs):
    with pytest.raises(TypeError, match="required .*argument"):
        Extension(**kwargs)


def test_extension_activity_example_runs_with_the_installed_sdk(monkeypatch):
    import sys
    import types

    example = """
from __future__ import annotations

from dataclasses import dataclass
from blockether.vis import Extension, activity

ext = Extension("greeter", description="Greeting tools.", alias="greeter")

@dataclass(frozen=True, slots=True)
class Greeting:
    text: str


def greeting_activity(phase, result, **_) -> activity.ActivityPresentation:
    return activity.ActivityPresentation(
        "Greeting", phase,
        (activity.ActivityText(result.text if phase == "success" else "Preparing reply"),),
    )


@ext.tool(activity=activity.Activity(render=greeting_activity))
def greet(name: str) -> Greeting:
    \"\"\"Greet one person and return a typed result.\"\"\"
    activity.publish(activity.ActivityPresentation(
        "Greeting", "Preparing reply", (activity.ActivityProgress("Working"),),
    ))
    return Greeting(f"Hello, {name}!")
"""
    from blockether.vis import testing

    module = types.ModuleType("sdk_readme_example")
    monkeypatch.setitem(sys.modules, module.__name__, module)
    exec(compile(example, "extension_activity_example", "exec"), module.__dict__)
    backend = testing.LocalBackend()
    assert backend.activities == []
    with backend.bind(call=object()):
        tool = module.ext._compile()._spec()["symbols"][0]
        result = tool["fn"]("Ada")
    assert isinstance(result, module.Greeting)
    assert result.text == "Hello, Ada!"
    assert [update["summary"] for update in backend.activities] == [
        "start",
        "Preparing reply",
        "success",
    ]
    assert module.greeting_activity("success", result).to_wire()["content"] == [
        {"type": "text", "text": result.text}
    ]


def test_sdk_readme_links_to_documentation_site():
    from pathlib import Path

    readme = (Path(__file__).parents[1] / "README.md").read_text(encoding="utf-8")
    # #176: extension authoring examples live in examples/greeter and test_authoring.py.
    # The SDK quickstart may still show how to run a local agent.
    assert "[Documentation](https://vis.blockether.com)" in readme
    assert "pip install vis-agent" in readme
