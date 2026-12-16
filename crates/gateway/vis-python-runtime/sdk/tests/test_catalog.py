"""Issue #203: typed discovery is derived, inert, immutable and registration-aligned."""

from __future__ import annotations

from dataclasses import FrozenInstanceError, dataclass, field
from functools import wraps
from typing import Annotated, Literal

import pytest
from blockether.vis import Extension, activity, testing
from blockether.vis.types import Catalog, HelpDocument, NamespaceSpec, ToolSpec


@dataclass(frozen=True, slots=True)
class Reading:
    """An observed value, not a success-shaped error."""

    value: Annotated[int, "Number of completed items."]
    labels: tuple[str, ...] = field(default_factory=lambda: pytest.fail("factory ran"))


class Items:
    def write(self, value: int, /, *, note: str | None = None) -> Reading:
        """Write one value. Requires a nonnegative count; raises ValueError otherwise."""
        return Reading(value, ())

    def read(
        self, *labels: str, mode: Literal["short", "full"] = "short", **flags: bool
    ) -> Reading:
        """Read the current count. Does not change stored state."""
        pytest.fail("read executed during discovery")

    def internal(self) -> None:
        """Not part of public discovery."""
        pytest.fail("hidden tool ran")


class Store:
    def __init__(self):
        self.items = Items()


@pytest.fixture
def extension():
    ext = Extension("catalog-test", description="Catalog test.")
    ext.method(tag="mutation")(Items.write)
    ext.method(is_hidden=True)(Items.internal)
    ext.expose(Store(), name="store")
    return ext


def test_catalog_preserves_contract_shape_and_nested_public_names(extension):
    catalog = Catalog(extension)
    (namespace,) = catalog.spec()
    assert isinstance(namespace, NamespaceSpec)
    assert namespace.name == "store"
    assert [tool.name for tool in namespace.members] == [
        "store.items.read",
        "store.items.write",
    ]
    assert catalog.spec("store.items").members == namespace.members
    write = catalog.spec("store.items.write")
    assert isinstance(write, ToolSpec)
    raw = next(
        item["contract"]
        for item in extension._compile()._spec()["symbols"][0]["methods"]
        if item["contract"]["name"] == write.name
    )
    assert (write.version, write.signature, write.tag) == (
        raw["version"],
        raw["signature"],
        "mutation",
    )
    count, note = write.parameters
    assert (count.kind, count.required, count.has_default) == (
        "positional_only",
        True,
        False,
    )
    assert (note.kind, note.required, note.has_default, note.default_is_none) == (
        "keyword_only",
        False,
        True,
        True,
    )
    assert note.type.kind == "union"
    assert write.returns.kind == "record"
    assert write.returns.fields[0].type.description == "Number of completed items."
    assert write.returns.fields[1].has_default is True
    assert write.returns.fields[1].type.variadic is True
    assert "Literal['short', 'full']" in catalog.help("store.items.read").text
    read = catalog.spec("store.items.read")
    assert [parameter.kind for parameter in read.parameters] == [
        "var_positional",
        "keyword_only",
        "var_keyword",
    ]
    assert read.parameters[1].type.values == ("short", "full")
    assert read.parameters[1].default_is_none is False
    assert read.parameters[1].default_source == "'short'"
    assert note.default_source == "None" and count.default_source is None
    assert "default 'short'" in catalog.help("store.items.read").text


def test_catalog_values_are_deeply_immutable_snapshots(extension):
    catalog = Catalog(extension)
    tool = catalog.spec("store.items.write")
    with pytest.raises(FrozenInstanceError):
        tool.name = "changed"
    with pytest.raises(FrozenInstanceError):
        tool.parameters[0].type.name = "changed"
    with pytest.raises(FrozenInstanceError):
        tool.returns.fields[0].required = False

    @extension.tool
    def later():
        """Return no data."""

    assert Catalog(extension).spec("later").name == "later"
    with pytest.raises(ValueError, match="Unknown catalog name"):
        catalog.spec("later")
    assert len(catalog.spec("store").members) == 2


def test_generated_help_shares_registered_doc_and_omission_semantics(extension):
    catalog = Catalog(extension)
    help_doc = catalog.help("store.items.write")
    assert isinstance(help_doc, HelpDocument)
    assert help_doc.tool == "store.items.write"
    registered = next(
        item
        for item in extension._compile()._spec()["symbols"][0]["methods"]
        if item["name"] == "items.write"
    )
    assert registered["doc"] in help_doc.text
    assert "positional_only; required" in help_doc.text
    assert "keyword_only; default None" in help_doc.text
    assert "Effect: mutation" in help_doc.text
    assert "Number of completed items" in help_doc.text
    assert "store.items.read" in catalog.help("store").text
    assert "store.items.internal" not in catalog.help("store").text


@pytest.mark.parametrize("name", ["missing", "store.items.internal", "", "write"])
def test_unknown_or_hidden_names_fail_explicitly(extension, name):
    catalog = Catalog(extension)
    for lookup in (catalog.spec, catalog.help):
        with pytest.raises(ValueError, match="Unknown catalog name"):
            lookup(name)


@pytest.mark.parametrize("value", [42, {}, []])
def test_wrong_lookup_types_fail_before_any_operation(extension, value):
    for lookup in (Catalog(extension).spec, Catalog(extension).help):
        with pytest.raises(TypeError):
            lookup(value)
    with pytest.raises(TypeError):
        Catalog(extension).help(None)


def test_empty_hidden_and_duplicate_declarations(extension):
    empty = Extension("empty", description="No public tools.")
    assert Catalog(empty).spec() == ()
    empty.tool(Items().internal, is_hidden=True)
    assert Catalog(empty).spec() == ()
    extension.expose(Store(), name="store")
    with pytest.raises(ValueError, match="Duplicate"):
        Catalog(extension)
    for invalid in ("store", [object()], object()):
        with pytest.raises(TypeError):
            Catalog(invalid)


def test_opaque_defaults_and_annotations_are_never_evaluated():
    class Secret:
        def __repr__(self):
            pytest.fail("default repr ran")

    def evaluate():
        pytest.fail("annotation evaluated")

    def read(token=Secret(), *, other="private-default") -> evaluate():
        """Read without inspecting opaque defaults."""
        pytest.fail("operation ran")

    ext = Extension("catalog-test", description="Catalog test.")
    ext.tool(read)
    catalog = Catalog(ext)
    assert catalog.spec("read").returns.kind == "unresolved"
    assert "private-default" in repr(catalog.spec()) + catalog.help("read").text
    assert catalog.spec("read").parameters[0].default_source is None
    assert catalog.spec("read").parameters[1].default_source == "'private-default'"
    assert "default omitted" in catalog.help("read").text
    with pytest.raises(AssertionError, match="unresolved"):
        testing.assert_catalog(catalog, names=["read"])


def test_contract_verification_checks_public_names_tags_types_and_help(extension):
    catalog = Catalog(extension)
    names = ["store.items.read", "store.items.write"]
    testing.assert_catalog(catalog, names=names, mutations=["store.items.write"])
    with pytest.raises(AssertionError, match="names"):
        testing.assert_catalog(
            catalog, names=names[:1], mutations=["store.items.write"]
        )
    with pytest.raises(AssertionError, match="mutation"):
        testing.assert_catalog(catalog, names=names)


def test_wrapped_methods_keep_annotations_and_actual_registered_invocation():
    @wraps(Items.write)
    def wrapped(*args, **kwargs):
        return Items.write(*args, **kwargs)

    class Wrapped:
        write = wrapped

    ext = Extension("catalog-test", description="Catalog test.", alias="wrapped")
    ext.method(tag="mutation")(wrapped)
    ext.expose(Wrapped(), name="wrapped")
    catalog = Catalog(ext)
    assert catalog.spec("wrapped.write").returns.fields[0].name == "value"
    registered = ext._compile()._spec()["symbols"][0]["methods"][0]
    assert registered["fn"](4, note=None) == Reading(4, ())
    with pytest.raises(TypeError):
        registered["fn"](4, "not keyword-only")


def test_catalog_methods_have_explicit_end_only_activity(extension):
    catalog = Catalog(extension)
    for method, value in (
        (catalog.spec, catalog.spec()),
        (catalog.help, catalog.help("store")),
    ):
        presentation_spec = method.__vis_symbol_activity__
        assert presentation_spec.show_start is False
        for phase in ("start", "success", "failure"):
            presentation = presentation_spec.render(
                phase=phase, result=value, error=RuntimeError("lookup failed")
            )
            assert isinstance(presentation, activity.ActivityPresentation)
            if phase == "failure":
                assert "lookup failed" in str(presentation)
        assert "0" in presentation_spec.render(phase="success", result=()).summary
