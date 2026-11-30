"""Issue #256: explicit sequence declarations across the real extension boundary."""

from __future__ import annotations

from dataclasses import dataclass
from typing import Annotated

from blockether import vis
from blockether.vis.types import Items

ext = vis.Extension(
    "sequence-probe",
    alias="sequence_probe",
    description="Field-backed sequence boundary fixture",
)


@dataclass(frozen=True, slots=True)
class Page:
    title: str


@dataclass(frozen=True, slots=True)
class PageList:
    results: Annotated[tuple[Page, ...], Items]
    total: int
    _private: str = "not exported"

    def __iter__(self):
        raise AssertionError("Original iterator executed")

    def __len__(self):
        raise AssertionError("Original length executed")

    def remote_only(self):
        raise AssertionError("Original method executed")


@dataclass(frozen=True, slots=True)
class Plain:
    results: tuple[Page, ...]

    def __iter__(self):
        return iter(self.results)


@dataclass(frozen=True, slots=True)
class UndeclaredPages(PageList):
    results: tuple[Page, ...]


@dataclass(frozen=True, slots=True)
class Report:
    pages: PageList
    plain: Plain
    undeclared: UndeclaredPages


@ext.tool(activity=vis.activity.Activity(label="Search fixture pages", show_start=False))
def sequence_probe_search(empty: bool = False, as_list: bool = False) -> PageList:
    """Return received pages, with a total that includes unreceived pages."""
    items = () if empty else (Page("First"), Page("Second"))
    return PageList(list(items) if as_list else items, 20)


@ext.tool(activity=vis.activity.Activity(label="Read nested fixture", show_start=False))
def sequence_probe_nested() -> Report:
    """Return nested collections alongside ordinary records."""
    return Report(sequence_probe_search(), Plain(()), UndeclaredPages((), 0))


@ext.tool(activity=vis.activity.Activity(label="Validate fixture sequence", show_start=False))
def sequence_probe_invalid(kind: str) -> PageList:
    """Refuse lazy or unsupported backing values without iterating them."""

    def lazy():
        raise AssertionError("Lazy iterator consumed")
        yield

    class TrapList(list):
        def __iter__(self):
            raise AssertionError("List subclass iterator consumed")

    values = {
        "none": None,
        "mapping": {},
        "text": "abc",
        "set": {1},
        "lazy": lazy(),
        "subclass": TrapList(),
    }
    return PageList(values[kind], 0)
