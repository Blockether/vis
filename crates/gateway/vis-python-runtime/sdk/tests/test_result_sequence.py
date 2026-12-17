"""Issue #256: collection behavior is declared, never inferred from methods."""

import sys
from dataclasses import dataclass, make_dataclass
from types import ModuleType
from typing import Annotated

import pytest
from blockether.vis import Extension, _contracts
from blockether.vis.types import Catalog, Items
from sdk_paths import VIS, call_example


@dataclass(frozen=True, slots=True)
class Page:
    title: str


def declare(fn):
    ext = Extension("sequences", description="Sequence tools.", alias="sequences")
    ext.tool(fn)
    return ext


def test_sequence_declaration_is_inert_and_describes_the_backing_field():
    @dataclass(frozen=True, slots=True)
    class PageList:
        results: Annotated[tuple[Page, ...], Items]
        total: int

        def __iter__(self):
            raise AssertionError("Original methods must not run during discovery")

    def search() -> PageList:
        """Search one page of results."""
        pytest.fail("Discovery executed a tool")

    search.__annotations__ = {"return": PageList}
    ext = declare(search)
    symbol = ext._compile()._spec()["symbols"][0]
    contract = symbol["contract"]
    assert contract["returns"]["sequence_field"] == "results"
    assert _contracts.validate("symbol", "declaration", contract) == contract
    assert "Sequence over results" in symbol["doc"]
    assert Catalog(ext).spec("search").returns.sequence_field == "results"
    with pytest.raises(AssertionError, match="Original methods"):
        iter(PageList((), 0))


def test_text_sequence_in_main_without_module_cache_entry(monkeypatch):
    import __main__

    from blockether.vis._records import callback_result
    from blockether.vis._symbols import _contract_type

    Result = make_dataclass("Result", [("x", "Marked[list[int], Projection]")])

    Result.__module__ = "__main__"
    monkeypatch.setattr(__main__, "Marked", Annotated, raising=False)
    monkeypatch.setattr(__main__, "Projection", Items, raising=False)
    # MicroPython exposes __main__ but omits it from sys.modules.
    monkeypatch.delitem(sys.modules, "__main__")
    assert list(callback_result(Result([2]))) == [2]
    assert _contract_type(Result, {}).get("sequence_field") == "x"


def test_plain_records_and_subclasses_do_not_opt_in_implicitly():
    @dataclass
    class Plain:
        results: list[Page]

        def __iter__(self):
            return iter(self.results)

    def plain() -> Plain:
        """Return an ordinary record."""

    plain.__annotations__ = {"return": Plain}
    assert (
        "sequence_field"
        not in declare(plain)._compile()._spec()["symbols"][0]["contract"]["returns"]
    )
    assert Catalog(declare(plain)).spec("plain").returns.sequence_field is None

    @dataclass
    class Child(Plain):
        pass

    def child() -> Child:
        """Return a subclass without its own opt-in."""

    child.__annotations__ = {"return": Child}
    assert (
        "sequence_field"
        not in declare(child)._compile()._spec()["symbols"][0]["contract"]["returns"]
    )


@pytest.mark.parametrize("invalid", ["private", "scalar", "multiple"])
def test_sequence_requires_one_public_list_or_tuple_field(invalid):
    fields = {
        "private": [("_private", Annotated[list[str], Items])],
        "scalar": [("item", Annotated[str, Items])],
        "multiple": [
            ("first", Annotated[list[str], Items]),
            ("second", Annotated[list[str], Items]),
        ],
    }
    result = make_dataclass("Result", fields[invalid])

    def search():
        """Read results."""

    search.__annotations__ = {"return": result}
    with pytest.raises((TypeError, ValueError), match="field|list or tuple"):
        declare(search)._compile()._spec()


def test_canonical_schema_refuses_sequence_metadata_on_non_records():
    for value in (
        {"kind": "scalar", "name": "str", "sequence_field": "results"},
        {"kind": "record", "name": "Bad", "fields": [], "sequence_field": "_private"},
        {"kind": "record", "name": "Bad", "fields": [], "sequence_field": ""},
    ):
        with pytest.raises(ValueError):
            _contracts.validate("symbol", "type", value)


def test_generated_docs_distinguish_same_named_records_with_different_behavior():
    plain = make_dataclass("Pages", [("results", list[Page])])
    marked = make_dataclass("Pages", [("results", Annotated[list[Page], Items])])

    def search():
        """Return two different models with the same fields."""

    search.__annotations__ = {"return": tuple[plain, marked]}
    document = declare(search)._compile()._spec()["symbols"][0]["doc"]
    assert "Pages:" in document and "Pages [2]:" in document
    assert document.count("Sequence over results") == 1


def test_sequence_guide_example_executes_without_a_host(monkeypatch):
    repository = VIS
    guide = (repository / "resources/vis-docs/extension-api.md").read_text(
        encoding="utf-8"
    )
    section = guide.split("### Field-backed sequences", 1)[1]
    example = section.split("```python\n", 1)[1].split("```", 1)[0]
    module = ModuleType("sequence_guide")
    monkeypatch.setitem(sys.modules, module.__name__, module)
    module.ext = Extension("stock", description="Stock tools.", alias="stock")
    exec(
        compile(
            "from __future__ import annotations\n" + example,
            "sequence guide",
            "exec",
            dont_inherit=True,
        ),
        vars(module),
    )
    assert Catalog(module.ext).spec("stock").returns.sequence_field == "parts"
    assert call_example(module.stock).parts == ["gear", "shaft"]
