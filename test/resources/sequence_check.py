# Issue #256: runs unchanged in a JVM worker and the native binary's py3.
# Sandbox blocks allow top-level await and inject the declared tools plus doc().
# ruff: noqa: F704, F821
import collections.abc

for as_list in (False, True):
    r = await sequence_probe_search(as_list=as_list)
    assert [page.title for page in r] == ["First", "Second"]
    assert len(r) == 2 and bool(r) and r.total == 20
    assert r[0] is r.results[0] and r[-1] is r.results[-1]
    assert r[:] == r.results and r[::-1] == r.results[::-1]
    assert r[0]["title"] == "First" and isinstance(r[0], collections.abc.Mapping)
    assert r["results"] is r.results and r["total"] == 20
    assert not hasattr(r, "remote_only") and not hasattr(r, "_private")
    assert not hasattr(r, "__dict__")
    # Issue #259: an unknown attribute shows the record's shape instead of a bare AttributeError.
    try:
        _ = r.methods
    except AttributeError as error:
        assert "PageList has no field 'methods'" in str(error), str(error)
        _, marker, shape = str(error).partition("Shape: {")
        assert marker and shape.endswith("}"), str(error)
        assert set(shape[:-1].split(", ")) == {"results: list[2]", "total: int"}, str(error)
    else:
        raise AssertionError("Unknown attribute allowed")
    try:
        r[0] = None
    except TypeError:
        pass
    else:
        raise AssertionError("Item assignment allowed")
    try:
        r.results = []
    except AttributeError:
        pass
    else:
        raise AssertionError("Field assignment allowed")

empty = await sequence_probe_search(True)
assert not empty and len(empty) == 0 and list(empty) == []
report = await sequence_probe_nested()
assert report.pages[0].title == "First" and len(report.pages) == 2
for plain in (report.plain, report.undeclared):
    assert plain.results == [] and plain["results"] == [] and bool(plain)
    # An undeclared record iterates over its field names, as a dictionary does, never over rows.
    assert list(plain) == list(plain.keys()) and "results" in plain

for kind in ("none", "mapping", "text", "set", "lazy", "subclass"):
    try:
        await sequence_probe_invalid(kind)
    except (TypeError, RuntimeError) as error:
        # A package call does not disclose private messages from its extension worker.
        if "code" in (getattr(error, "vis_data", None) or {}):
            assert error.vis_data["code"] == "tool_failed", str(error)
        else:
            assert "must contain a built-in list or tuple" in str(error), str(error)
    else:
        raise AssertionError("Invalid sequence field accepted")

assert sequence_probe_search.contract["returns"]["sequence_field"] == "results"
assert "Sequence over results" in doc("sequence_probe_search")
print("Field-backed sequences verified")
