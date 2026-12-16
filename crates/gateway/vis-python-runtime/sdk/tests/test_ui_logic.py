"""Client logic is sent as JSON, not run by the SDK."""

import json

from blockether.vis import View, ui
from sdk_paths import CONTRACT


def test_builders_reproduce_the_live_logic_fixture():
    fixture = json.loads(
        (CONTRACT / "fixtures/live-logic.json").read_text(encoding="utf-8")
    )
    view = fixture["view"]

    def build(node):
        kind = node["type"]
        node_id = node["id"]
        spec = {
            k: v for k, v in node.items() if k not in {"type", "id", "name", "children"}
        }
        children = [build(child) for child in node.get("children", [])]
        if kind == "paragraph":
            return ui.paragraph(node_id, spec.pop("text"), **spec)
        if kind == "each":
            return ui.each(
                node_id, spec.pop("items"), spec.pop("key"), *children, **spec
            )
        if kind == "dialog":
            return ui.dialog(node_id, spec.pop("label"), *children, **spec)
        return getattr(ui, kind)(node_id, *children, **spec)

    app = ui.app(view["title"], *map(build, view["nodes"]), state=view["state"])
    assert json.loads(json.dumps(app)) == {
        **view,
        "placement": "attachment",
        "nodes": _declaration_nodes(view["nodes"]),
    }


def _declaration_nodes(nodes):
    """Select gets its ID on open; skeleton declares its default variant."""
    result = []
    for node in nodes:
        node = dict(node)
        if "children" in node:
            node["children"] = _declaration_nodes(node["children"])
        if node["type"] == "select":
            del node["id"]
        if node["type"] == "skeleton":
            node.setdefault("variant", "text")
        result.append(node)
    return result


def test_view_open_passes_client_state_to_the_host(monkeypatch):
    import blockether.vis as vis
    from blockether.vis import _outside
    from blockether.vis._backend.host import HostBackend
    from blockether.vis._binding import Binding, bind

    monkeypatch.setenv("VIS_OUTSIDE_EXTENSION", "test")
    requests = []

    class Door:
        def live(self, payload, *args):
            requests.append(json.loads(payload))
            return _outside.host.live(payload, *args)

    with bind(Binding(HostBackend(Door()), "host", owner="test", session_id="test")):
        view = View.open("State", vis.ui.skeleton("loading"), state={"ready": False})
        try:
            request = next(row for row in requests if row.get("op") == "open")
            assert request["view"]["state"] == {"ready": False}
        finally:
            view.close()


def test_expression_fixtures_cross_the_sdk_without_interpretation():
    fixture = json.loads(
        (CONTRACT / "fixtures/expr-cases.json").read_text(encoding="utf-8")
    )
    for case in fixture["cases"] + fixture["errors"]:
        expr = case["expr"]
        node = ui.avatar("person", "Ada", size="small", when=expr, bind={"text": expr})
        assert node["when"] == expr, case["name"]
        assert node["bind"] == {"text": expr}, case["name"]
    for case in fixture["actions"] + fixture["action_errors"]:
        assert ui.button("go", "Go", on=case["on"])["on"] == case["on"], case["name"]


def test_null_condition_differs_from_an_omitted_condition():
    assert "when" not in ui.skeleton("loading")
    assert "items" not in ui.listing("list", items=None)
    assert ui.skeleton("loading", when=None) == {
        "id": "loading",
        "type": "skeleton",
        "lines": 3,
        "variant": "text",
        "when": None,
    }
    assert ui.each("rows", None, "/id", ui.paragraph("row", "Row"))["items"] is None
