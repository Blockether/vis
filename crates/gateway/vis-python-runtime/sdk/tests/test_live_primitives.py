"""The full live vocabulary crosses both SDK hosts without losing content."""

import json
from concurrent.futures import ThreadPoolExecutor, wait

import blockether.vis as vis
import pytest
from blockether.vis import _contracts, _outside
from sdk_paths import CONTRACT, VIS


@pytest.fixture(autouse=True)
def backend(request, monkeypatch):
    params = getattr(getattr(request.node, "callspec", None), "params", {})
    if params.get("host_kind") == "outside":
        from blockether.vis._backend.host import HostBackend
        from blockether.vis._binding import Binding, bind

        monkeypatch.setenv("VIS_OUTSIDE_EXTENSION", "test")
        with bind(
            Binding(HostBackend(_outside.host), "host", owner="test", session_id="test")
        ):
            yield
        return
    with vis.testing.LocalBackend() as local, local.bind(session_id="test"):
        yield local


def presentation():
    return [
        *[
            vis.ui.heading(f"h{level}", f"Heading {level}", level=level)
            for level in range(1, 7)
        ],
        vis.ui.paragraph("prose", "A **paragraph**"),
        vis.ui.code("code", "  <button>\n", language="html"),
        *[
            vis.ui.spinner(variant, variant, variant=variant)
            for variant in ("braille", "dots", "line", "pulse")
        ],
        vis.ui.collapsible(
            "details",
            "Details",
            vis.ui.button("go", "Go"),
            vis.ui.output("a", lines=["retained"]),
            vis.ui.output("b", lines=["independent"], default_expanded=True),
        ),
    ]


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_builders_and_mutations(monkeypatch, host_kind):
    assert vis.ui.heading("Form title") == {"type": "heading", "text": "Form title"}
    assert vis.ui.paragraph("Form prose") == {"type": "paragraph", "text": "Form prose"}
    with vis.View.open("Presentation", *presentation(), flush_ms=0) as view:
        view["h1"].set("Updated", level=2)
        view["prose"].set("Changed paragraph")
        view["code"].set("")
        view["braille"].set("Done", variant="pulse", is_active=False)
        view["go"].set(is_disabled=True)
        view["a"].write("new line")
        nodes = {n["id"]: n for n in view.state()["nodes"]}
        assert nodes["h1"]["level"] == 2
        assert nodes["code"]["text"] == ""
        assert nodes["braille"]["is_active"] is False
        children = {n["id"]: n for n in nodes["details"]["children"]}
        assert children["go"]["clicks"] == 0
        assert children["go"]["is_disabled"] is True
        assert children["a"]["lines"] == ["retained", "new line"]
        assert children["b"]["lines"] == ["independent"]


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_an_app_keeps_its_note_for_the_model(monkeypatch, host_kind):
    app = vis.View.attach(vis.ui.app("Board", vis.ui.button("go", "Go")))
    app.set_agent_note(" Card 3 is done ")
    assert app.state()["agent_note"] == "Card 3 is done"
    app.set_agent_note(" ")
    assert "agent_note" not in app.state()
    app.close()


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_an_app_log_keeps_its_newest_entries_in_order(monkeypatch, host_kind):
    # The Log panel of the TUI and the Companion reads `live_view.log`.
    most = _contracts.definition("view", "live_view")["properties"]["log"]["maxItems"]
    app = vis.View.attach(vis.ui.app("Board", vis.ui.button("go", "Go")))
    app.log("  Checks failed  ", level="error", detail="Traceback ...")
    for n in range(most):
        app.log(f"step {n}", level="debug")
    log = app.state()["log"]
    assert len(log) == most
    assert [e["seq"] for e in log] == list(range(2, most + 2))
    assert log[-1]["message"] == f"step {most - 1}" and log[-1]["source"] == "app"
    for entry in log:
        _contracts.validate("view", "log_entry", entry)
    app.close()


def test_the_log_rule_cuts_long_text_and_takes_only_app_entries():
    rule = _contracts.definition("view", "log_entry")["properties"]
    most = rule["message"]["maxLength"]
    app = {"placement": "attachment"}
    entry = _contracts.append_log(
        app, {"level": "warn", "message": "x" * (most + 5)}, at=7, source="host"
    )
    assert len(entry["message"]) == most and entry["message"].endswith("\u2026")
    assert (entry["seq"], entry["at"], entry["source"]) == (1, 7, "host")
    with pytest.raises(ValueError, match="only an app"):
        _contracts.append_log({}, {"level": "info", "message": "m"}, at=1, source="app")
    with pytest.raises(ValueError, match="level"):
        _contracts.append_log(
            app, {"level": "loud", "message": "m"}, at=1, source="app"
        )
    with pytest.raises(ValueError, match="log level"):
        vis.View.attach(vis.ui.app("Board", vis.ui.button("go", "Go"))).log("m", "loud")


def test_operator_presses_wake_the_producer_and_are_counted(backend):
    with vis.View.open("Actions", *[vis.ui.button("go", "Go")], flush_ms=0) as view:
        recorder = backend.live_view(view.id)
        with ThreadPoolExecutor(max_workers=4) as pool:
            list(pool.map(lambda _: recorder.activate("go"), range(20)))
        watch = view.changed()
        assert wait([watch], timeout=1).done == {watch}
        assert watch.result() in ("changed", "event")
        assert view.state()["nodes"][0]["clicks"] == 20
        view["go"].set(is_disabled=True)
        with pytest.raises(AssertionError):
            recorder.activate("go")
    with pytest.raises(AssertionError):
        recorder.activate("go")


def test_shared_fixture_covers_every_primitive_and_spinner():
    fixture = (
        CONTRACT / "fixtures/live-primitives.json"
    )
    from blockether.vis._contracts import definition

    nodes = []

    def collect(items):
        for node in items:
            nodes.append(node)
            collect(node.get("children", []))

    collect(json.loads(fixture.read_text(encoding="utf-8"))["nodes"])
    logic = CONTRACT / "fixtures/live-logic.json"
    collect(json.loads(logic.read_text(encoding="utf-8"))["view"]["nodes"])
    branches = definition("view", "component")["oneOf"]
    inputs = {
        branch["properties"]["type"]["const"]
        for branch in branches
        if "name" in branch["required"]
    }
    assert {n["type"] for n in nodes} - inputs == {
        branch["properties"]["type"]["const"] for branch in branches
    } - inputs
    assert {n["type"] for n in nodes} & inputs, "the fixture shows one input"
    assert {n["variant"] for n in nodes if n["type"] == "spinner"} == {
        branch["const"] for branch in definition("view", "spinner_variant")["oneOf"]
    }


def test_documented_review_example_accepts_a_real_operator_press(monkeypatch, backend):
    import re

    document = VIS / "resources/vis-docs/live-views.md"
    example = next(
        block
        for block in re.findall(
            r"```python\n(.*?)\n```", document.read_text(encoding="utf-8"), re.S
        )
        if "Tests passed" in block and "View.open" in block
    )

    recorded = []
    changed = vis.View.changed

    def press_while_waiting(view):
        recorder = backend.live_view(view.id)
        recorded.append(recorder)
        watch = changed(view)
        if not recorder.node("continue")["clicks"]:
            recorder.activate("continue")
        return watch

    monkeypatch.setattr(vis.View, "changed", press_while_waiting)
    # Extension code has no top-level await: compile it as a plain module.
    exec(compile(example, str(document), "exec"), {"vis": vis})
    recorder = recorded[-1]
    assert recorder.node("waiting")["is_active"] is False
    assert recorder.node("continue")["is_disabled"] is True
    assert recorder.node("tests")["lines"] == ["Tests passed"]


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
@pytest.mark.parametrize(
    ("node", "expected"),
    [
        ({"id": "x", "type": "heading", "text": "Title"}, {"level": 2}),
        (
            {"id": "x", "type": "spinner"},
            {"text": "Working", "variant": "braille", "is_active": True},
        ),
        (
            {"id": "x", "type": "button", "label": "Go"},
            {"clicks": 0, "is_disabled": False},
        ),
    ],
)
def test_raw_declarations_receive_engine_defaults(
    monkeypatch, host_kind, node, expected
):
    with vis.View.open("Defaults", *[node], flush_ms=0) as view:
        actual = view.state()["nodes"][0]
        assert expected.items() <= actual.items()


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_table_replace_keeps_selection_of_rows_that_remain(monkeypatch, host_kind):
    # #428: a clear-then-upsert refresh lost the selection on the engine, while
    # these test hosts kept it. Replace swaps the rows and prunes in one step.
    table = vis.ui.table(
        "chats",
        columns=[vis.ui.table.column("chat", "Chat")],
        rows=[vis.ui.table.row("a", ["A"]), vis.ui.table.row("b", ["B"])],
        is_selectable=True,
    )
    with vis.View.open("Chats", *[table], flush_ms=0) as view:
        chats = view["chats"]
        chats.select("a", "b")
        chats.replace([vis.ui.table.row("c", ["C"]), vis.ui.table.row("b", ["B*"])])
        node = view.state()["nodes"][0]
        assert [(row["id"], row["cells"]) for row in node["rows"]] == [
            ("c", ["C"]),
            ("b", ["B*"]),
        ]
        assert node["selected_ids"] == ["b"]
        chats.clear()
        assert view.state()["nodes"][0]["selected_ids"] == []
        chats.replace([])
        assert view.state()["nodes"][0]["rows"] == []
        with pytest.raises(TypeError, match=r"table\.row"):
            chats.replace([("d", ["D"])])


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_scene_changes_merge_onto_their_objects(monkeypatch, host_kind):
    # A game tick sends only what moved. Two changes to one object in one batch
    # must not drop the keys of the first, and a new object needs its mesh.
    scene = vis.ui.scene(
        "world",
        16,
        9,
        objects=[vis.ui.scene.object("ship", "cone", x=8, y=4, color="#88c0d0")],
    )
    with vis.View.open("Game", *[scene], flush_ms=10000) as view:
        world = view["world"]
        with view.batch():
            world.put("ship", x=9)
            world.put("ship", rz=30)
            world.mesh("shard", [(0, 1, 0), (-1, -1, 0), (1, -1, 0)], [(0, 1, 2)])
            world.put("rock", mesh="shard", x=2)
        ship = world.objects["ship"]
        assert (ship["x"], ship["y"], ship["rz"], ship["color"]) == (
            9,
            4,
            30,
            "#88c0d0",
        )
        assert world.objects["rock"]["scale"] == 1
        with pytest.raises(Exception, match="mesh"):
            world.put("ghost", x=1)
            view.flush()


def test_batch_sends_each_change_in_order(backend, monkeypatch):
    seen = []
    call = backend.call

    def record(op, args, binding):
        if op == "View.flush":
            seen.append(args["ops"])
        return call(op, args, binding)

    monkeypatch.setattr(backend, "call", record)
    with vis.View.open("Status", vis.ui.heading("h", "Original")) as view:
        with view.batch():
            view["h"].set("First")
            view["h"].set("Second")
    assert seen == [
        [
            {"op": "set", "node_id": "h", "text": "First"},
            {"op": "set", "node_id": "h", "text": "Second"},
        ]
    ]


@pytest.mark.parametrize("alternating_level", [False, True])
def test_adjacent_unbatched_sets_share_one_request_without_crossing_other_ops(
    backend, monkeypatch, alternating_level
):
    seen = []
    call = backend.call

    def record(op, args, binding):
        if op == "View.flush":
            seen.append(args["ops"])
        return call(op, args, binding)

    monkeypatch.setattr(backend, "call", record)
    monkeypatch.setattr(vis.View, "_since_ms", staticmethod(lambda _: 0.0))
    with vis.View.open(
        "Status", vis.ui.heading("h", "Original"), vis.ui.heading("other", "Other")
    ) as view:
        for i in range(400):
            if alternating_level and i % 2 == 0:
                view["h"].set(f"{i:03d}", level=2)
            else:
                view["h"].set(f"{i:03d}")
        view.flush()
        view["h"].set("First")
        view["other"].set("Other")
        view["h"].set("Last")
        view.flush()
    final = {"op": "set", "node_id": "h", "text": "399"}
    if alternating_level:
        final["level"] = 2
    assert seen == [
        [final],
        [
            {"op": "set", "node_id": "h", "text": "First"},
            {"op": "set", "node_id": "other", "text": "Other"},
            {"op": "set", "node_id": "h", "text": "Last"},
        ],
    ]


def _canvas_fixture():
    path = CONTRACT / "fixtures/live-primitives.json"
    return next(
        node
        for node in json.loads(path.read_text(encoding="utf-8"))["nodes"]
        if node["id"] == "canvas"
    )


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_canvas_builds_and_updates_the_shared_board(monkeypatch, tmp_path, host_kind):
    import base64

    fixture = _canvas_fixture()
    cards = []
    for expected in fixture["cards"]:
        spec = dict(expected)
        item_id, title, kind = (
            spec.pop("id"),
            spec.pop("title"),
            spec.pop("kind", "card"),
        )
        edges = [dict(edge) for edge in spec.pop("edges", [])]
        if "picture" in spec:
            picture = spec.pop("picture")
            path = tmp_path / "board.png"
            path.write_bytes(base64.b64decode(picture["data"]))
            spec["picture"] = vis.ui.canvas.picture(
                path, alt=picture["alt"], fit=picture["fit"]
            )
        if edges:
            spec["after"] = [
                vis.ui.canvas.edge(edge.pop("from"), **edge) for edge in edges
            ]
        cards.append(getattr(vis.ui.canvas, kind)(item_id, title, **spec))

    node = vis.ui.canvas(
        "canvas",
        cards,
        **{k: v for k, v in fixture.items() if k not in ("id", "type", "cards")},
    )
    assert node == fixture
    with vis.View.open("Release", *[node], flush_ms=0) as view:
        board = view["canvas"]
        expected_cards = {card["id"]: card for card in cards}
        assert board.cards == expected_cards
        assert [(one["id"], one["item_id"]) for one in board.threads] == [
            (one["id"], one["item_id"]) for one in fixture["threads"]
        ]
        board.set(flow="down", pattern="grid")
        board.frame("design", "Design", parent="checks")
        board.shape("sketch", "Sketch", shape="rectangle", parent="design")
        board.note("review-note", "Review", parent="design")
        board.text("footnote", "Footnote", parent="design")
        state = view.state()["nodes"][0]
        _contracts.validate("view", "component", state)
        assert (state["flow"], state["pattern"]) == ("down", "grid")
        assert board.cards["design"]["parent"] == "checks"
        for item_id, kind in [
            ("sketch", "shape"),
            ("review-note", "note"),
            ("footnote", "text"),
        ]:
            assert board.cards[item_id]["kind"] == kind
            assert board.cards[item_id]["parent"] == "design"


@pytest.mark.parametrize(
    "build, field",
    [
        (lambda: vis.ui.canvas("board", flow="back"), "flow"),
        (lambda: vis.ui.canvas.shape("item", "Item", shape="star"), "shape"),
        (lambda: vis.ui.canvas.card("item", "Item", progress=2), "progress"),
        (
            lambda: vis.ui.canvas.card(
                "item",
                "Item",
                media={"kind": "video", "alt": "Demo", "url": "file:///demo.mp4"},
            ),
            "url",
        ),
    ],
)
def test_canvas_host_checks_declaration(build, field):
    node = build()
    if node.get("type") != "canvas":
        node = vis.ui.canvas("board", [node])
    with pytest.raises(AssertionError, match=field):
        with vis.View.open("Canvas", node):
            pass


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
@pytest.mark.parametrize(
    "build, path",
    [
        (lambda: vis.ui.canvas("bad", flow="back"), "/flow"),
        (lambda: vis.ui.table("bad", columns=[{"id": "a"}]), "/columns/0"),
        (
            lambda: vis.ui.timeline(
                "bad", lanes=[{"id": "a", "label": "A", "start": 9, "end": 3}]
            ),
            "/lanes/0",
        ),
    ],
)
def test_view_open_reports_declaration_faults_not_the_builder(
    monkeypatch, host_kind, build, path
):
    # The builder only makes the declaration. View.open is the validation
    # boundary; the outside host and engine show a card for the invalid node.
    # The strict recorder raises at that same boundary instead.
    node = build()
    if host_kind == "recorder":
        with pytest.raises(AssertionError, match=path):
            vis.View.open("Status", node)
    else:
        with vis.View.open("Status", node) as view:
            card = view.state()["nodes"][0]
        assert card["type"] == "status"
        assert path in card["text"]


def test_canvas_edge_preserves_the_route_for_host_validation():
    assert vis.ui.canvas.edge("item", route="zigzag")["route"] == "zigzag"


@pytest.mark.parametrize(
    "build, argument",
    [
        (lambda: vis.ui.canvas.card("item", "Item", after=4), "after"),
        (
            lambda: vis.ui.canvas.card("item", "Item", after=[None, False]),
            r"after\[0\]",
        ),
        (
            lambda: vis.ui.canvas.card("item", "Item", after=["ok", False]),
            r"after\[1\]",
        ),
        (lambda: vis.ui.canvas("board", cards=False), "cards"),
        (lambda: vis.ui.canvas("board", threads=4), "threads"),
    ],
)
def test_canvas_names_invalid_collections_and_sources(build, argument):
    with pytest.raises(TypeError, match=argument):
        build()


def test_canvas_edge_refuses_a_second_source():
    with pytest.raises(ValueError, match="from"):
        vis.ui.canvas.edge("item", **{"from": "other"})


def test_canvas_host_rejects_host_only_picture_bytes():
    picture = {"alt": "Board", "media_type": "image/png", "bytes": 32}
    card = vis.ui.canvas.card("n", "Board", picture=picture)
    with pytest.raises(AssertionError, match=r"/cards/0/picture/bytes .*\(readOnly\)"):
        with vis.View.open("Canvas", vis.ui.canvas("board", [card])):
            pass


@pytest.mark.parametrize(
    ("kind", "spec", "path"),
    [
        ("shape", {"shape": "star"}, "shape"),
        (
            "card",
            {"media": {"kind": "video", "url": "file:///demo.mp4", "alt": "Demo"}},
            "media/url",
        ),
        (
            "card",
            {"picture": {"alt": "Board", "media_type": "image/png", "data": "!"}},
            "picture",
        ),
    ],
)
def test_canvas_host_reports_the_raw_canvas_fault(kind, spec, path):
    item = getattr(vis.ui.canvas, kind)("n", "Board", **spec)
    with pytest.raises(AssertionError, match=f"node n /cards/0/{path} - "):
        with vis.View.open("Canvas", vis.ui.canvas("n", [item])):
            pass


def test_canvas_host_checks_an_edited_builder_value():
    canvas = vis.ui.canvas
    edge = canvas.edge("source", route="curve")
    card = canvas.card("target", "Target", after=edge)
    edge["route"] = "zigzag"
    with pytest.raises(AssertionError, match=r"/cards/0/edges/0/route"):
        with vis.View.open("Canvas", canvas("board", [card])):
            pass


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_canvas_threads_follow_item_updates(monkeypatch, host_kind):
    fixture = _canvas_fixture()
    with vis.View.open("Review", *[fixture], flush_ms=0) as view:
        board = view["canvas"]
        by_id = {thread["id"]: thread for thread in board.threads}
        board.resolve("contract-first")
        resolved = next(t for t in board.threads if t["id"] == "contract-first")
        assert resolved == dict(by_id["contract-first"], is_resolved=True)
        board.card("build", "Build again")
        assert next(t for t in board.threads if t["id"] == "contract-first") == resolved
        board.remove("build")
        assert [t["id"] for t in board.threads] == ["two-machines"]
        board.remove("two-machines")
        assert board.threads == []
        assert "tests" in board.cards
    with vis.View.open("Review", *[fixture], flush_ms=0) as view:
        board = view["canvas"]
        board.clear()
        assert board.cards == {} and board.threads == []


def test_canvas_picture_preserves_the_description_for_host_validation():
    import base64

    picture = next(
        card["picture"] for card in _canvas_fixture()["cards"] if "picture" in card
    )
    node = vis.ui.canvas.picture(base64.b64decode(picture["data"]), alt="   ")
    assert node["alt"] == "   "


def test_canvas_pictures_count_toward_the_view_limit():
    import base64

    picture = dict(
        next(
            card["picture"] for card in _canvas_fixture()["cards"] if "picture" in card
        )
    )
    picture_rule = _contracts.definition("view", "picture")
    most = picture_rule["properties"]["data"]["maxLength"] // 4 * 3 - 2
    data = base64.b64decode(picture["data"]).ljust(most, b"\0")
    budget = _contracts.definition("view", "live_view")["x-vis-max-picture-bytes"]
    count = budget // most + 1
    picture = vis.ui.canvas.picture(data, alt=picture["alt"])
    cards = [
        vis.ui.canvas.card(str(i), "Preview", picture=picture) for i in range(count)
    ]
    faults = _contracts.live_view_faults(
        {"title": "Board", "nodes": [vis.ui.canvas("board", cards)]}
    )
    assert any(
        line.startswith("/nodes ") and line.endswith("(x-vis-max-picture-bytes)")
        for line in faults.view
    )


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_canvas_draws_arrows_from_after_and_moves_its_camera(monkeypatch, host_kind):
    # An extension draws its own graph: a card names the cards that it comes
    # after. A second put of one card must replace it, not add a twin, and a
    # removed card must leave the selection.
    canvas = vis.ui.canvas(
        "flow",
        [
            vis.ui.canvas.card("plan", "Plan", tone="ok"),
            vis.ui.canvas.card("build", "Build", after="plan"),
        ],
        is_selectable=True,
    )
    with vis.View.open("Flow", *[canvas], flush_ms=10000) as view:
        flow = view["flow"]
        assert flow.cards["build"]["edges"] == [{"from": "plan"}]
        with view.batch():
            flow.card("build", "Build", tone="running", after=["plan"])
            flow.card(
                "ship",
                "Ship",
                after=["plan", vis.ui.canvas.edge("build", is_active=True)],
            )
            flow.select("build")
            flow.focus("ship", zoom=1.5)
        assert list(flow.cards) == ["plan", "build", "ship"]
        assert flow.cards["build"]["tone"] == "running"
        assert flow.cards["ship"]["edges"] == [
            {"from": "plan"},
            {"from": "build", "is_active": True},
        ]
        state = next(one for one in view.state()["nodes"] if one["id"] == "flow")
        assert (state["focus"], state["zoom"]) == ("ship", 1.5)
        flow.remove("build")
        flow.fit()
        view.flush()
        assert flow.selected_ids == []
        state = next(one for one in view.state()["nodes"] if one["id"] == "flow")
        assert (state["focus"], state["zoom"]) == ("", 0)
        with pytest.raises(Exception, match="names no card of the canvas"):
            flow.select("ghost")
            view.flush()


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_canvas_batch_clears_selection_when_it_disables_selection(
    monkeypatch, host_kind
):
    canvas = vis.ui.canvas(
        "board",
        [vis.ui.canvas.card("plan", "Plan")],
        is_selectable=True,
        selected_ids=["plan"],
    )
    with vis.View.open("Board", *[canvas], flush_ms=10000) as view:
        board = view["board"]
        assert board.selected_ids == ["plan"]
        with view.batch():
            board.set(is_selectable=False)
            board.set(is_selectable=True)
        assert board.selected_ids == []


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_a_batch_keeps_a_set_after_its_container_comes_again(monkeypatch, host_kind):
    # The last set moved before the drop of the group,
    # so the app kept the text of the added group.

    def box(text):
        return vis.ui.section("box", vis.ui.paragraph("note", text))

    with vis.View.open("Notes", *[box("zero")], flush_ms=10000) as view:
        with view.batch():
            view["note"].set("one")
            view.drop("box")
            view.add(box("two"))
            view["note"].set("three")
        (group,) = view.state()["nodes"]
        assert group["children"][0]["text"] == "three"


def test_table_builder_refuses_text_columns():
    # #428: text columns passed every SDK check and failed only when a real app opened.
    with pytest.raises(
        TypeError,
        match=r"columns\[1\] is 'Category'.*table\.column\('category', 'Category'\)",
    ):
        vis.ui.table("chats", columns=[vis.ui.table.column("chat", "Chat"), "Category"])


def test_button_variant_is_kept_when_supplied():
    assert vis.ui.button("save", "Save", variant="primary")["variant"] == "primary"
    assert "variant" not in vis.ui.button("save", "Save")


def test_outside_shows_an_unknown_button_variant_as_an_error_card():
    # #430: outside Vis a raw button with a typo variant was accepted.
    button = {"id": "drop", "type": "button", "label": "Drop", "variant": "danger"}
    view = {"title": "Rows", "nodes": [button]}
    opened = json.loads(_outside.live(json.dumps({"op": "open", "view": view})))
    card = opened["view"]["nodes"][0]
    assert (card["id"], card["type"], card["tone"]) == ("drop", "status", "error")
    assert "primary, secondary, destructive (enum)" in card["text"]


def test_recorder_refuses_a_live_layout_without_an_id(monkeypatch):
    # #428: the recorder hid the buttons of an unnamed group; the engine refuses it.
    # Vis raises VisToolError, a RuntimeError, so the recorder must raise one too.
    with pytest.raises(RuntimeError, match="node needs an id"):
        with vis.View.open(
            "Chats",
            *[
                vis.ui.flex(
                    vis.ui.button("save", "Save"), direction="row", is_wrapping=True
                )
            ],
            flush_ms=0,
        ):
            pass


def test_outside_refuses_a_live_layout_without_an_id():
    # #428: outside Vis the refusal named no fix for an unnamed group.
    view = {
        "title": "Chats",
        "nodes": [
            vis.ui.flex(
                vis.ui.button("save", "Save"), direction="row", is_wrapping=True
            )
        ],
    }
    with pytest.raises(RuntimeError, match="node needs an id"):
        _outside.live(json.dumps({"op": "open", "view": view}))


def test_outside_refused_patch_leaves_state_unchanged():
    opened = json.loads(
        _outside.live(
            json.dumps(
                {
                    "op": "open",
                    "view": {"title": "Atomic update", "nodes": presentation()},
                }
            )
        )
    )
    view_id = opened["view_id"]
    try:
        with pytest.raises(_outside.Refused):
            _outside.live(
                json.dumps(
                    {
                        "op": "patch",
                        "view_id": view_id,
                        "patch": {
                            "ops": [
                                {
                                    "op": "set",
                                    "node_id": "code",
                                    "text": "must not be committed",
                                },
                                {"op": "set", "node_id": "h1", "level": 0},
                            ]
                        },
                    }
                )
            )
        current = json.loads(
            _outside.live(json.dumps({"op": "state", "view_id": view_id}))
        )
        assert current["view"] == opened["view"]
    finally:
        _outside.live(json.dumps({"op": "close", "view_id": view_id}))


@pytest.mark.parametrize(
    "invalid",
    [
        {"id": "x", "type": "button", "label": "Go", "clicks": 10},
        {"id": "x", "type": "code", "text": "literal", "language": 4},
    ],
)
@pytest.mark.parametrize("host_kind", ["outside"])
def test_outside_shows_invalid_primitive_declarations_as_error_cards(
    invalid, host_kind
):
    with vis.View.open(
        "Invalid", *[vis.ui.collapsible("section", "Section", invalid)], flush_ms=0
    ) as view:
        card = view.state()["nodes"][0]["children"][0]
    assert (card["id"], card["type"], card["tone"]) == ("x", "status", "error")


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_styled_output_appends_preserve_plain_text_and_chunk_tones(
    monkeypatch, host_kind
):
    # #209: style is metadata, never an ANSI/HTML interpreter or rewritten history.
    with vis.View.open(
        "Styled output", *[vis.ui.output("log", window_lines=3)], flush_ms=10000
    ) as view:
        view.write("first")
        with view.batch():
            view.write("WARN low space", tone="warn")
            view.write("ERROR <script>literal</script>", tone="error")
            view.write("last")
        node = view.state()["nodes"][0]
        assert node["lines"] == [
            "WARN low space",
            "ERROR <script>literal</script>",
            "last",
        ]
        assert node["line_tones"] == ["warn", "error", None]
        assert node["total_lines"] == 4
        result = view.close()
        assert result["view"]["nodes"][0] == node


def test_log_controls_are_visible_and_styles_are_closed(capsys):
    with vis.View.open("Safe output", *[vis.ui.output("log")], flush_ms=0) as view:
        view.write("error\x1b[2J\x1b]8;;javascript:alert(1)\x07", tone="error")
        line = view.state()["nodes"][0]["lines"][0]
        assert line == r"error\u001b[2J\u001b]8;;javascript:alert(1)\u0007"
        assert "\x1b" not in capsys.readouterr().err
        with pytest.raises(RuntimeError, match=r"/ops/0/tone.*enum"):
            view.write("invalid", tone="red;url(javascript:alert(1))")
        view["log"].clear()
        view.write("plain")
        node = view.state()["nodes"][0]
        assert node["lines"] == ["plain"]
        assert not any(node.get("line_tones", []))


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_divider_is_static_and_retained(monkeypatch, host_kind):
    divider = vis.ui.divider("section-break")
    assert divider == {"id": "section-break", "type": "divider"}
    with vis.View.open(
        "Build sections", *[vis.ui.paragraph("before", "Build finished")], flush_ms=0
    ) as view:
        view.add(divider, after="before")
        assert view["section-break"].type == "divider"
        for verb in ("set", "write", "clear", "remove", "add", "select"):
            assert not hasattr(view["section-break"], verb)
        assert view.state()["nodes"][1] == divider
        view.drop("section-break")
        assert len(view.state()["nodes"]) == 1
        view.add(
            vis.ui.flex("results", divider, vis.ui.paragraph("after", "Review results"))
        )
        assert view.state()["nodes"][1]["children"][0] == divider
        receipt = view.close()
        assert receipt["view"]["nodes"][1] == divider


@pytest.mark.parametrize(
    "extra",
    [{"label": "Section"}, {"text": "---"}, {"tone": "idle"}, {"style": "dashed"}],
)
def test_outside_divider_rejects_content_and_style(extra):
    opened = json.loads(
        _outside.live(
            json.dumps(
                {
                    "op": "open",
                    "view": {
                        "title": "Invalid divider",
                        "nodes": [{"id": "break", "type": "divider", **extra}],
                    },
                }
            )
        )
    )
    card = opened["view"]["nodes"][0]
    assert (card["type"], card["tone"]) == ("status", "error")
    assert "additionalProperties" in card["text"]


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_divider_refuses_mutation(host_kind):
    host = (
        _outside.live
        if host_kind == "outside"
        else vis.testing.LiveRecorder().host_live
    )
    # Vis raises VisToolError, a RuntimeError, so the recorder does too.
    refused = _outside.Refused if host_kind == "outside" else RuntimeError
    divider = {"id": "break", "type": "divider"}
    opened = json.loads(
        host(
            json.dumps(
                {"op": "open", "view": {"title": "Static divider", "nodes": [divider]}}
            )
        )
    )
    view_id = opened["view_id"]
    try:
        for operation in (
            {"op": "set"},
            {"op": "set", "label": "Title"},
            {"op": "append", "lines": ["line"]},
            {"op": "clear"},
            {"op": "remove", "item_ids": ["x"]},
        ):
            with pytest.raises(refused):
                host(
                    json.dumps(
                        {
                            "op": "patch",
                            "view_id": view_id,
                            "patch": {"ops": [{"node_id": "break", **operation}]},
                        }
                    )
                )
            state = json.loads(host(json.dumps({"op": "state", "view_id": view_id})))
            assert state["view"]["nodes"][0] == divider
    finally:
        host(json.dumps({"op": "close", "view_id": view_id}))


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_a_blank_detail_clears_the_status_line(monkeypatch, host_kind):
    # Issue #255: a poller with nothing to add this round sent detail="" and the
    # host refused the whole patch, so a finished operation looked failed.
    with vis.View.open(
        "Poll", *[vis.ui.status("state", "Polling", detail="attempt 1")], flush_ms=0
    ) as view:
        assert view.state()["nodes"][0]["detail"] == "attempt 1"
        view["state"].set("Polling", detail="")
        assert "detail" not in view.state()["nodes"][0]


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_a_patch_reaches_a_node_in_wrapped_flex_and_grid(monkeypatch, host_kind):
    layout = vis.ui.grid(
        "page",
        vis.ui.flex(
            "commands",
            vis.ui.button("run", "Run", is_growing=True),
            direction="row",
            is_wrapping=True,
            gap="xs",
            align="end",
            justify="between",
        ),
        columns=3,
        min_width="sm",
        gap="lg",
    )
    with vis.View.open("Layout", *[layout], flush_ms=0) as view:
        view["run"].set(is_disabled=True)
        node = view.state()["nodes"][0]
        _contracts.validate("view", "component", node)
        command = node["children"][0]["children"][0]
        assert command["is_disabled"] and command["is_growing"]


@pytest.mark.parametrize(
    "options", [{"is_wrapping": True}, {"is_wrapping": False}, {"justify": "between"}]
)
def test_column_flex_preserves_options_for_host_validation(options):
    layout = vis.ui.flex("layout", vis.ui.button("save", "Save"), **options)
    assert {key: layout[key] for key in options} == options


def test_an_empty_layout_is_refused_where_it_was_written():
    # Issue #255: the builder used to send an empty layout to the host.
    for build in (
        lambda: vis.ui.flex("targets"),
        lambda: vis.ui.flex(direction="row"),
        lambda: vis.ui.grid(),
        lambda: vis.ui.section("actions"),
        lambda: vis.ui.collapsible("targets", "Targets"),
        lambda: vis.ui.dialog("confirm", "Confirm"),
        lambda: vis.ui.menu("actions", "Actions"),
    ):
        with pytest.raises(ValueError, match="at least one node"):
            build()


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_step_updates_carry_the_label_the_schema_requires(monkeypatch, host_kind):
    # The watch view sent a counter update without its label, and the host
    # refused it. The recorder now refuses the same patch, as the View schema says.
    node = vis.ui.steps("plan", steps=[{"id": "build", "label": "Build"}])
    with vis.View.open("Plan", node, flush_ms=0) as view:
        with pytest.raises(RuntimeError, match="label"):
            view["plan"]._op("append", steps=[{"id": "build", "tone": "ok"}])
        view["plan"].set("build", "Build", tone="ok")
        steps = view.state()["nodes"][0]["steps"]
        assert steps[0]["label"] == "Build" and steps[0]["tone"] == "ok"


@pytest.mark.parametrize("many", [False, True])
def test_a_toggle_in_a_diff_changes_values_and_rejects_unknown_options(backend, many):
    initial = ["side"] if many else "side"
    chosen = ["side", "unified"] if many else "unified"
    diff = vis.ui.diff(
        "diff",
        "",
        children=[
            vis.ui.toggle(
                "mode",
                [vis.ui.toggle.option("side", "Side by side", icon="more"), "unified"],
                value=initial,
                is_multiple=many,
            )
        ],
    )
    app = vis.View.attach(vis.ui.app("Review", diff, flush_ms=0))
    recorder = backend.live_view(app.id)
    app["mode"].set_label("Diff mode")
    assert app.values() == {"mode": initial}
    assert recorder.change("mode", chosen)["is_accepted"]
    assert [(e.node_id, e.value) for e in app.events()] == [("mode", chosen)]
    with pytest.raises(RuntimeError, match="domain"):
        app["mode"].set(["missing"] if many else ["side"])
    assert app["mode"].value == chosen
    assert recorder.node("mode")["label"] == "Diff mode"
    app.close()


def test_nested_menu_action_and_dialog_close_reach_owner(backend):
    menu = vis.ui.menu(
        "actions",
        "Actions",
        vis.ui.menu("scope", "Scope", vis.ui.button("run", "Run")),
        vis.ui.divider("separator"),
        vis.ui.button("quit", "Quit"),
    )
    dialog = vis.ui.dialog(
        "details", "Details", vis.ui.paragraph("about", "Information"), is_open=True
    )
    app = vis.View.attach(vis.ui.app("Example", dialog, header=[menu], flush_ms=0))
    recorder = backend.live_view(app.id)
    app["scope"].set(label="Choose scope")
    app["details"].set(description="More information")
    recorder.activate("run")
    recorder.activate("details")
    assert [(e.type, e.node_id) for e in app.events()] == [
        ("activate", "run"),
        ("activate", "details"),
    ]
    assert recorder.node("scope")["label"] == "Choose scope"
    assert recorder.node("details")["description"] == "More information"
    assert recorder.node("details")["is_open"] is False
    app.close()


def _form_nodes():
    return [
        vis.ui.heading("title", "Deploy", level=2),
        vis.ui.section(
            "deploy-form",
            vis.ui.plaintext("target", label="Target", is_required=True),
            vis.ui.password("token", label="Token"),
            vis.ui.slider("pct", min=0, max=10),
            vis.ui.button("apply", "Apply", action="submit"),
            label="Target",
        ),
        vis.ui.card("plan-small", "Small", text="2 CPU", meta="$5", is_selectable=True),
    ]


def test_a_full_form_runs_inside_a_live_view(backend):
    seen = []
    with vis.View.open(
        "Deploy", *_form_nodes(), placement="session", key="deploy"
    ) as view:
        recorder = backend.live_view(view.id)
        view.on_event(seen.append)
        opened = recorder.said[0]["view"]
        assert (opened["placement"], opened["key"]) == ("panel", "deploy")
        assert opened["nodes"][1]["children"][0]["name"] == "target"
        assert set(view.values()) == {"target", "pct"}, "a secret input stays out"
        assert recorder.submit("apply")["errors"] == {"target": "is required"}
        assert view.events() == []
        recorder.change("target", "db-2")
        recorder.change("token", "fixture-live-secret")
        assert recorder.submit("apply", {"token": "fixture-live-secret"})["is_accepted"]
        recorder.activate("plan-small")
        events = view.events()
        assert [(e.type, e.node_id) for e in events] == [
            ("change", "target"),
            ("change", "token"),
            ("submit", "apply"),
            ("activate", "plan-small"),
        ]
        assert events[1].is_set is True and events[1].value is None
        assert events[2].values["target"] == "db-2"
        assert events[2].values["token"].startswith("vis-secret:")
        assert seen == events
        assert view["target"].value == "db-2"
        assert view["token"].value is None
        assert view["apply"].clicks == 1
        assert view["plan-small"].clicks == 1
        view["target"].set("db-3")
        assert view.values()["target"] == "db-3"
        assert view.events() == []
        assert "fixture-live-secret" not in json.dumps(recorder.picture())
    assert view.result["is_completed"] is True


def test_a_live_form_outside_vis_has_values_and_no_events(monkeypatch):
    nodes = [
        vis.ui.plaintext("target", label="Target", value="db-2"),
        vis.ui.button("apply", "Apply", action="submit"),
    ]
    with vis.View.open("Deploy", *nodes, placement="inline") as view:
        assert view.values() == {"target": "db-2"}
        view["target"].set("db-3")
        assert view["target"].value == "db-3"
        assert view.events() == []


def test_toggle_option_uses_the_contract_icon_vocabulary():
    option = vis.ui.toggle.option("side", "Side by side", icon="columns")
    node = vis.ui.toggle("mode", [option, "unified"], label="Mode")
    assert _contracts.live_node_lines(node) == []
    wrong = vis.ui.toggle.option("side", "Side by side", icon="not-an-icon")
    assert vis.ui.toggle("mode", [wrong, "unified"])["options"][0] == wrong


def test_ask_sends_one_component_tree():
    class RecordingBackend(vis.testing.LocalBackend):
        def call(self, op, args, binding):
            if op == "hitl.ask":
                self.nodes = args["nodes"]
            return super().call(op, args, binding)

    with RecordingBackend() as backend, backend.bind(session_id="test"):
        vis.hitl.ask(
            "Deploy",
            vis.ui.section("g", vis.ui.plaintext("a"), label="Group"),
            vis.ui.card("c", "Card"),
        )
        assert backend.nodes[0]["children"] == [{"type": "plaintext", "name": "a"}]
        assert backend.nodes[1] == {"type": "card", "id": "c", "title": "Card"}


ASK_CASES = json.loads(
    (_contracts._DATA / "fixtures" / "view.json").read_text(encoding="utf-8")
)


@pytest.mark.parametrize("case", ASK_CASES["form_refusals"], ids=lambda f: f["name"])
def test_ask_rejects_live_view_controls_with_the_contract_diagnostic(case):
    with pytest.raises(ValueError, match="does not take") as exc:
        vis.hitl.ask(ASK_CASES["input"]["title"], *case["nodes"])
    assert str(exc.value).endswith(case["error"])


def test_a_panel_view_pushes_events_to_its_open_callback(backend):
    seen = []
    nodes = [vis.ui.button("go", "Rerun")]
    with vis.View.open(
        "Build", *nodes, placement="session", key="build", on_event=seen.append
    ) as view:
        recorder = backend.live_view(view.id)
        recorder.activate("go")
        assert [(e.type, e.node_id) for e in seen] == [("activate", "go")]
        assert [e.node_id for e in view.events()] == ["go"]
        assert len(seen) == 1, "a pushed event reaches each callback once"


def _fixture_timeline():
    fixture = CONTRACT / "fixtures/live-primitives.json"
    nodes = json.loads(fixture.read_text(encoding="utf-8"))["nodes"]
    return next(node for node in nodes if node["type"] == "timeline")


def test_timeline_host_fills_defaults_and_checks_the_lanes():
    lane = {"id": "a", "label": "A", "start": 5}
    node = vis.ui.timeline("jobs", lanes=[lane], label="Jobs")
    assert node["lanes"] == [lane]
    with vis.View.open("Jobs", node) as view:
        kept = view.state()["nodes"][0]
        _contracts.validate("view", "component", kept)
        assert kept["lanes"] == [dict(lane, tone="idle")]
    for lanes, reason in (
        ([{"id": "a", "label": "A", "start": 9, "end": 3}], "ends before it starts"),
        (
            [
                {"id": "a", "label": "A", "start": 1},
                {"id": "a", "label": "B", "start": 2},
            ],
            'two items have the id "a"',
        ),
        ([{"id": "a", "label": "A", "start": 1.5}], "expected integer, got number"),
        ([{"id": "a", "label": "A", "start": True}], "expected integer, got boolean"),
        ([{"id": "a", "start": 1}], 'missing required property "label"'),
        (["a"], "string"),
    ):
        node = vis.ui.timeline("jobs", lanes=lanes)
        with pytest.raises(AssertionError, match=reason):
            with vis.View.open("Jobs", node):
                pass


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_timeline_ops_follow_the_steps_rules(monkeypatch, host_kind):
    fixture = _fixture_timeline()
    with vis.View.open("Jobs", *[fixture], flush_ms=0) as view:
        jobs = view["timeline"]
        assert isinstance(jobs, vis.ui.Timeline)
        assert view.state()["nodes"][0]["lanes"] == fixture["lanes"]
        # An append upserts by id: the lane keeps its place and is replaced whole.
        jobs.set("test", "Run tests", 1767225620000, end=1767225700000, tone="ok")
        jobs.set("lint", "Lint", 1767225630000)
        lanes = view.state()["nodes"][0]["lanes"]
        assert [lane["id"] for lane in lanes] == ["build", "test", "lint"]
        assert lanes[1] == {
            "id": "test",
            "label": "Run tests",
            "tone": "ok",
            "start": 1767225620000,
            "end": 1767225700000,
        }
        assert lanes[2]["tone"] == "idle"
        jobs.remove("build")
        assert [lane["id"] for lane in view.state()["nodes"][0]["lanes"]] == [
            "test",
            "lint",
        ]
        jobs._op("set", lanes=[{"id": "x", "label": "X", "tone": "warn", "start": 1}])
        assert [lane["id"] for lane in view.state()["nodes"][0]["lanes"]] == ["x"]
        jobs.clear()
        assert view.state()["nodes"][0]["lanes"] == []


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_timeline_hosts_refuse_what_the_engine_refuses(monkeypatch, host_kind):
    from blockether.vis._contracts import definition

    branch = next(
        b
        for b in definition("view", "component")["oneOf"]
        if b["properties"]["type"].get("const") == "timeline"
    )
    limit = branch["properties"]["lanes"]["maxItems"]
    late = {"id": "a", "label": "A", "tone": "ok", "start": 9, "end": 3}
    with vis.View.open(
        "Jobs", *[vis.ui.timeline("jobs", lanes=[])], flush_ms=0
    ) as view:
        jobs = view["jobs"]
        with pytest.raises(RuntimeError, match="ends before it starts"):
            jobs.set("a", "A", 9, end=3)
        for op in (
            {"lanes": [late]},
            {"lanes": [{**late, "id": str(i), "end": 10} for i in range(limit + 1)]},
        ):
            with pytest.raises(RuntimeError):
                jobs._op("append", **op)
                view.flush()
        with pytest.raises(RuntimeError, match="ends before it starts"):
            jobs._op("set", lanes=[late])
            view.flush()
    # An opened view shows the node as an error card; the recorder fails on it.
    bad = [vis.ui.timeline("j", lanes=[late])]
    if host_kind == "recorder":
        with pytest.raises(AssertionError, match="ends before it starts"):
            vis.View.open("Jobs", *bad, flush_ms=0)
    else:
        with vis.View.open("Jobs", *bad, flush_ms=0) as view:
            card = view.state()["nodes"][0]
        assert card["type"] == "status"
        assert "ends before it starts" in card["text"]


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_badge_list_and_chart_ops_upsert_by_id(monkeypatch, host_kind):
    nodes = [
        vis.ui.badge("tags", [{"id": "a", "label": "Alpha", "tone": "ok"}]),
        vis.ui.listing("todo", [{"id": "x", "text": "First"}]),
        vis.ui.chart(
            "load",
            [{"id": "api", "label": "API", "values": [1, 2]}],
            categories=["Mon", "Tue"],
        ),
    ]
    with vis.View.open("New nodes", *nodes, flush_ms=0) as view:
        tags, todo, load = view["tags"], view["todo"], view["load"]
        assert isinstance(tags, vis.ui.Badge)
        assert isinstance(todo, vis.ui.List)
        assert isinstance(load, vis.ui.Chart)

        def state(node_id):
            return next(n for n in view.state()["nodes"] if n["id"] == node_id)

        assert state("todo")["is_ordered"] is False
        assert state("load")["kind"] == "bar"
        # An append upserts by id: a held badge keeps its place and is replaced whole.
        tags.set("b", "Beta", tone="warn")
        tags.set("a", "Alpha 2")
        assert state("tags")["badges"] == [
            {"id": "a", "label": "Alpha 2"},
            {"id": "b", "label": "Beta", "tone": "warn"},
        ]
        todo.set("y", "Second", detail="Soon")
        todo.order()
        assert state("todo")["is_ordered"] is True
        assert state("todo")["items"][1] == {
            "id": "y",
            "text": "Second",
            "detail": "Soon",
        }
        load.set("web", "Web", [3, 4], tone="ok")
        load.configure(kind="line")
        assert state("load")["kind"] == "line"
        assert [one["id"] for one in state("load")["series"]] == ["api", "web"]
        load.remove("api")
        assert [one["id"] for one in state("load")["series"]] == ["web"]
        tags.clear()
        assert state("tags")["badges"] == []
        with pytest.raises(RuntimeError):
            load.configure(kind="pie")
            view.flush()


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_a_datetime_input_holds_a_value_to_its_mode_and_bounds(monkeypatch, host_kind):
    node = vis.ui.datetime("due", "date", min="2026-01-01", max="2026-12-31")
    with vis.View.open("When", *[node], flush_ms=0) as view:
        due = view["due"]
        assert view.state()["nodes"][0]["mode"] == "date"
        due.set("2026-03-14")
        assert due.value == "2026-03-14"
        for late in ("2027-01-01", "09:30"):
            with pytest.raises(RuntimeError, match="outside the domain"):
                due.set(late)
                view.flush()


LOG_CASES = json.loads(
    (CONTRACT / "fixtures/app-log.json").read_text(encoding="utf-8")
)["cases"]


def _fixture_text(value):
    if isinstance(value, list):
        return "".join(_fixture_text(part) for part in value)
    if isinstance(value, dict):
        return value["repeat"] * value["times"]
    return value


@pytest.mark.parametrize("case", LOG_CASES, ids=lambda c: c["name"])
def test_the_app_log_follows_the_shared_fixture(case):
    # One cut rule for the engine and the SDK (audit M5): app-log.json.
    view = {
        "placement": "attachment",
        "log": [
            {"seq": n, "at": 0, "level": "info", "source": "app", "message": f"e{n}"}
            for n in range(1, case["prefill"] + 1)
        ],
    }
    entry = {k: _fixture_text(v) for k, v in case["entry"].items()}
    _contracts.append_log(view, entry, at=entry.pop("at"), source=entry.pop("source"))
    expect, last = case["expect"], view["log"][-1]
    assert (len(view["log"]), view["log"][0]["seq"]) == (
        expect["count"],
        expect["first_seq"],
    )
    for key, want in expect.get("last", {}).items():
        if not isinstance(want, dict):
            assert last[key] == want, key
            continue
        text = last[key]
        assert len(text) == want.get("length", len(text)), key
        assert text.startswith(want.get("starts", "")), key
        assert text.endswith(want.get("ends", "")), key
        assert want.get("contains", "") in text, key
    assert not set(expect.get("absent", [])) & set(last)
    _contracts.validate("view", "log_entry", last)


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_canvas_resolve_keeps_a_message_posted_before_the_write(monkeypatch, host_kind):
    fixture = _canvas_fixture()
    with vis.View.open("Review", *[fixture], flush_ms=0) as view:
        board = view["canvas"]
        current = next(t for t in board.threads if t["id"] == "contract-first")
        message = {
            "id": "late",
            "body": "Late reply",
            "created_at": 1,
            "author": {"kind": "extension", "name": "test"},
        }
        push = view._push

        def post_then_resolve(op):
            push(
                {
                    "op": "thread",
                    "node_id": "canvas",
                    "thread": {
                        **current,
                        "messages": [*current["messages"], message],
                    },
                }
            )
            return push(op)

        with monkeypatch.context() as patch:
            patch.setattr(view, "_push", post_then_resolve)
            board.resolve("contract-first")
        board.resolve("contract-first", is_resolved=False)
        reopened = next(t for t in board.threads if t["id"] == "contract-first")
        assert reopened["is_resolved"] is False
        assert reopened["messages"] == [*current["messages"], message]


def test_canvas_after_uses_the_last_arrow_for_a_source():
    canvas = vis.ui.canvas
    edge = canvas.edge("start", label="Changed")
    card = canvas.card("finish", "Finish", after=["start", "other", edge])
    assert card["edges"] == [edge, {"from": "other"}]


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_canvas_removes_a_card_by_its_normalized_id(monkeypatch, host_kind):
    canvas = vis.ui.canvas("board", [vis.ui.canvas.card(" a ", "A")])
    with vis.View.open("Board", *[canvas], flush_ms=0) as view:
        board = view["board"]
        board.remove("a")
        assert board.cards == {}


@pytest.mark.parametrize("host_kind", ["outside", "recorder"])
def test_live_sort_declarations(host_kind):
    button = vis.ui.button(
        "sort", "Sort by name", is_local=True, on=[{"$sort": ["/sort", "name"]}]
    )
    items = {"$lit": [{"id": "a", "name": "A"}]}
    sort = {"state": "/sort", "keys": {"name": {"path": "/name"}}}
    each = vis.ui.each(
        "items",
        items,
        "/id",
        vis.ui.button("open", "Open"),
        sort=sort,
        is_reorderable=True,
    )
    table = vis.ui.table(
        "table",
        [vis.ui.table.column("name", "Name")],
        is_sortable=True,
        is_reorderable=True,
    )
    with vis.View.open("Lists", button, each, table, state={"sort": None}) as view:
        buttons, lists, tables = view.state()["nodes"]
        assert buttons["is_local"] is True
        assert buttons["on"] == [{"$sort": ["/sort", "name"]}]
        assert lists["sort"] == sort
        assert lists["items"] == items
        assert lists["is_reorderable"] is True
        assert tables["is_sortable"] is True
        assert tables["is_reorderable"] is True


@pytest.mark.parametrize("before_id", ["b", None])
def test_view_reorder_event_keeps_item_and_destination(before_id):
    wire = {
        "type": "reorder",
        "seq": 1,
        "at": 0,
        "node_id": "list",
        "item_id": "a",
        "before_id": before_id,
    }
    _contracts.validate("gateway", "sdk_view_event", wire)
    event = vis.ui.ViewEvent._from_wire(wire)
    assert (event.type, event.node_id, event.item_id, event.before_id) == (
        "reorder",
        "list",
        "a",
        before_id,
    )


def test_view_activate_event_keeps_template_and_copy():
    copy = {"each_id": "list", "key": "path/with/slashes"}
    wire = {"type": "activate", "seq": 1, "at": 0, "node_id": "open", "copy": copy}
    _contracts.validate("gateway", "sdk_view_event", wire)
    event = vis.ui.ViewEvent._from_wire(wire)
    assert (event.type, event.node_id, event.copy) == ("activate", "open", copy)
