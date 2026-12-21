"""Issue #176: the authoring pages use one executable package, not drifting snippets."""

import asyncio
import json
import re
import runpy
import sys
from dataclasses import FrozenInstanceError
from types import ModuleType

import pytest
from blockether.vis import Extension, _contracts, extension_package, testing
from blockether.vis.types import Catalog
from sdk_paths import SDK, VIS, call_example

REPOSITORY = VIS
EXAMPLE = SDK / "examples/greeter"
DOCS = REPOSITORY / "resources/vis-docs"


@pytest.mark.parametrize(
    "page, source, language",
    [
        ("extension-design.md", "extension.py", "python"),
        ("extension-design.md", "src/vis_greeter/__init__.py", "python"),
        ("extension-packages.md", "pyproject.toml", "toml"),
    ],
)
def test_example_snippets_match_the_tested_source(page, source, language):
    snippet = (EXAMPLE / source).read_text(encoding="utf-8").rstrip()
    document = (DOCS / page).read_text(encoding="utf-8")
    # The pinned manual can predate the async handler contract.
    assert (
        f"```{language}\n{snippet}\n```" in document
        or f"```{language}\n{snippet.replace('async def hello(', 'def hello(')}\n```"
        in document
    )


def test_example_manifest_registration_and_domain_behavior(monkeypatch):
    monkeypatch.syspath_prepend(str(EXAMPLE / "src"))
    metadata = extension_package.inspect_source(EXAMPLE)
    assert metadata["name"] == "vis-greeter"
    package = json.loads((EXAMPLE / "vis-extension.json").read_text(encoding="utf-8"))
    assert package["implementations"] == {"python": "extension.py"}
    assert metadata["skills"] == [{"path": "skills/greeting", "settings": True}]
    entry = runpy.run_path(str(EXAMPLE / "extension.py"))
    declaration = entry["ext"]._compile()._spec()
    tool = declaration["symbols"][0]["methods"][0]
    assert tool["contract"]["name"] == "greet.hello"
    assert _contracts.validate("symbol", "callable", tool["contract"])
    assert "Unicode code points" in tool["doc"]
    assert tool["activity"]["label"] == "Greet person"
    assert tool["activity"]["show_start"] is False
    assert _contracts.validate("activity", "declaration", tool["activity"])
    result = asyncio.run(tool["fn"]("Ada"))
    assert result.text == "Hello, Ada!"
    update = entry["greeting_activity"](phase="success", result=result).to_wire()
    assert update["headline"] == "Greet person"
    assert update["content"] == [{"type": "text", "text": "Hello, Ada!"}]
    domain_tests = runpy.run_path(str(EXAMPLE / "tests/test_greeter.py"))
    for name, test in domain_tests.items():
        if name.startswith("test_"):
            test()


def test_cross_module_wrapper_preserves_result_types(monkeypatch):
    # #179: compile a wrapper separately from the returned record type.
    sources = {
        "decorators": """
from functools import wraps

def forward(fn):
    @wraps(fn)
    def wrapped(*args, **kwargs):
        return fn(*args, **kwargs)
    return wrapped
""",
        "tools": """
from __future__ import annotations
from dataclasses import dataclass
from decorators import forward

@dataclass(frozen=True)
class Result:
    text: str

class Tools:
    @forward
    def read(self, text: str = 'ready') -> tuple[Result, ...]:
        \"""Read the supplied text.\"""
        return (Result(text),)
""",
    }
    modules = {}
    for name, source in sources.items():
        module = ModuleType(name)
        monkeypatch.setitem(sys.modules, name, module)
        exec(compile(source, f"{name}.py", "exec", dont_inherit=True), module.__dict__)
        modules[name] = module

    tools = modules["tools"].Tools()
    ext = Extension("tools", description="Read test data.")
    ext.expose(tools, name="tools")
    contract = ext._compile()._spec()["symbols"][0]["methods"][0]["contract"]
    assert _contracts.validate("symbol", "callable", contract) == contract
    assert contract["signature"] == "(text: str = 'ready') -> tuple['Result', ...]"
    result_type = contract["returns"]
    assert result_type["name"] == "tuple"
    assert result_type["variadic"] is True
    (record,) = result_type["arguments"]
    assert record["kind"] == "record"
    assert record["name"] == "Result"
    (text,) = record["fields"]
    assert text["name"] == "text"
    assert text["type"] == {"kind": "scalar", "name": "str"}
    result = tools.read()
    assert result[0].text == "ready"
    with pytest.raises(FrozenInstanceError):
        result[0].text = "changed"


@pytest.mark.parametrize("page", ["extension-development.md", "extension-packages.md"])
def test_documented_package_entry_owns_its_end_only_activity(monkeypatch, page):
    domain_source = re.search(
        r"```python\n# einmal/src/einmal/__init__\.py\n(.*?)\n```",
        (DOCS / "extension-development.md").read_text(encoding="utf-8"),
        re.S,
    )[1]
    domain = ModuleType("einmal")
    monkeypatch.setitem(sys.modules, "einmal", domain)
    exec(compile(domain_source, "einmal/__init__.py", "exec"), domain.__dict__)
    entry_source = re.search(
        r"```python\n# \.vis/extensions/einmal_tools\.py\n(.*?)\n```",
        (DOCS / page).read_text(encoding="utf-8"),
        re.S,
    )[1]
    namespace = {}
    exec(compile(entry_source, page, "exec"), namespace)
    (tool,) = namespace["ext"]._compile()._spec()["symbols"]
    assert tool["activity"]["show_start"] is False
    assert tool["activity"]["label"] == "Check integration status"
    result = call_example(tool["fn"])
    assert result == "ready"
    assert namespace["status_activity"](phase="success", result=result).to_wire() == {
        "headline": "Check integration status",
        "summary": "Status: ready",
        "content": [],
    }


def test_quickstart_runs_as_one_project_extension(monkeypatch):
    document = (DOCS / "extending.md").read_text(encoding="utf-8")
    match = re.search(
        r"```python\n# \.vis/extensions/greeting_tools\.py\n(.*?)\n```",
        document,
        re.S,
    )
    assert match, "The first-extension tutorial must include the complete entry file"
    module = ModuleType("greeting_tools")
    monkeypatch.setitem(sys.modules, module.__name__, module)
    exec(
        compile(match[1], "greeting_tools.py", "exec", dont_inherit=True),
        module.__dict__,
    )
    declaration = module.ext._compile()._spec()
    assert declaration["name"] == "greeting"
    (tool,) = declaration["symbols"]
    assert tool["contract"]["name"] == "hello"
    assert _contracts.validate("symbol", "callable", tool["contract"])
    # #232: prose explains behavior; the generated contract supplies call structure.
    assert "Greet one person without sending a message." in tool["doc"]
    assert "uppercase: bool (keyword_only; default False)" in tool["doc"]
    assert call_example(module.hello, " Ada ") == "Hello, Ada!"
    assert call_example(module.hello, "Ada", uppercase=True) == "HELLO, ADA!"
    with pytest.raises(ValueError, match="blank"):
        call_example(module.hello, " ")


def test_greeter_derives_call_shape_with_a_semantic_only_docstring(monkeypatch):
    # #232: a short method docstring must preserve discovery, types and omission.
    monkeypatch.syspath_prepend(str(EXAMPLE / "src"))
    from vis_greeter import Greeter

    greeter = Greeter()
    ext = Extension("vis-greeter", description="Greet a person.")
    ext.expose(greeter, name="greet")
    catalog = Catalog(ext)
    contract = ext._compile()._spec()["symbols"][0]["methods"][0]["contract"]
    spec = catalog.spec("greet.hello")
    document = catalog.help("greet.hello").text
    assert "Preserves capitalization unless uppercase is requested." in spec.description
    assert "False" not in spec.description
    assert (
        spec.signature
        == contract["signature"]
        == "(name: str, *, uppercase: bool = False) -> 'Greeting'"
    )
    name, uppercase = spec.parameters
    assert name.required and name.type.name == "str"
    assert uppercase.kind == "keyword_only" and uppercase.type.name == "bool"
    assert uppercase.has_default and not uppercase.required
    assert not uppercase.default_is_none
    assert spec.returns.name == "Greeting"
    assert [field.name for field in spec.returns.fields] == ["text", "characters"]
    assert (
        "greet.hello(name: str, *, uppercase: bool = False) -> 'Greeting'" in document
    )
    assert "Effect: observation" in document
    assert "uppercase: bool (keyword_only; default False)" in document
    assert "Returns: Greeting" in document
    assert "Unicode code points" in document
    testing.assert_catalog(catalog, names=["greet.hello"])
    assert asyncio.run(greeter.hello("Ada")).text == "Hello, Ada!"
    assert asyncio.run(greeter.hello("Ada", uppercase=True)).text == "HELLO, ADA!"
    with pytest.raises(TypeError):
        greeter.hello("Ada", True)


def test_documented_provider_loads_without_network_or_login(monkeypatch):
    document = (DOCS / "provider-extensions.md").read_text(encoding="utf-8")
    source = re.search(r"```python\n(.*?)\n```", document, re.S)[1]
    monkeypatch.delenv("EXAMPLE_API_KEY", raising=False)
    namespace = {}
    exec(compile(source, "example_provider.py", "exec"), namespace)
    assert namespace["ext"]._compile()._spec()["name"] == "provider-example"
    assert namespace["credential"]() is None
    assert not namespace["status"]().is_authenticated
    monkeypatch.setenv("EXAMPLE_API_KEY", "public-test-fixture")
    assert namespace["credential"]().token == "public-test-fixture"
    assert namespace["status"]().is_authenticated
