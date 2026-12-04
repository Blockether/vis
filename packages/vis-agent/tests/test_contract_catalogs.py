"""The SDK reads its vocabulary from the vis-contract schemas, not from a copy."""

import copy
import json
import sys
import types
import typing
from pathlib import Path

import blockether.vis as sdk
import pytest
from blockether.vis import (
    Agent,
    Client,
    Extension,
    Session,
    View,
    _contracts,
    _outside,
    providers,
    python,
    testing,
    ui,
)
from blockether.vis import activity as vis
from blockether.vis import types as sdk_types
from blockether.vis.activity import ActivityProjection
from test_agent_extension_lifecycle import gateway as gateway
from test_client import compatible, endpoint


def _add_input(monkeypatch, kind, *, like):
    """Add input component `kind` to the view schema, shaped as `like`."""
    union = _contracts.definition("view", "component")
    branch = copy.deepcopy(_contracts.component_variant(like)[1])
    branch["properties"]["type"]["const"] = kind
    monkeypatch.setitem(union, "oneOf", [*union["oneOf"], branch])


def test_activity_takes_each_presenter_of_the_schema(monkeypatch):
    presenter = _contracts.definition("activity", "presenter")
    for name in presenter["enum"]:
        assert vis.Activity(presenter=name).presenter == name
    monkeypatch.setitem(presenter, "enum", [*presenter["enum"], "chart"])
    assert vis.Activity(presenter="chart").presenter == "chart"
    with pytest.raises(ValueError, match="unknown Activity presenter"):
        vis.Activity(presenter="nope")


def test_the_default_presenter_is_in_the_schema_and_needs_no_schema_read(monkeypatch):
    # The SDK import builds activities. It must not load the contract reader there.
    default = vis.Activity().presenter
    assert default in _contracts.definition("activity", "presenter")["enum"]

    def refuse(*_):
        raise AssertionError("the default presenter read the schema")

    monkeypatch.setattr(_contracts, "definition", refuse)
    monkeypatch.setattr(_contracts, "schema", refuse)
    assert vis.Activity().presenter == default


def test_the_sdk_import_reads_no_schema(monkeypatch):
    # A worker runs the SDK source for each extension. The source declares tools with
    # an Activity and a tag, and these must not read a schema there.
    def refuse(*_):
        raise AssertionError("the SDK import read a schema")

    monkeypatch.setattr(_contracts, "definition", refuse)
    monkeypatch.setattr(_contracts, "schema", refuse)
    source = Path(sdk.__file__)
    module = types.ModuleType("blockether.vis._import_probe")
    module.__package__ = "blockether.vis"
    module.__file__ = str(source)
    monkeypatch.setitem(sys.modules, module.__name__, module)
    exec(compile(source.read_text(encoding="utf-8"), str(source), "exec"), vars(module))
    module.__name__ = sdk.__name__
    ext = module.Extension("example", description="Declare one tool.")

    @ext.tool(activity=module.activity.Activity())
    def check():
        """Check one component."""


def test_each_activity_that_the_sdk_declares_passes_the_schema_checks():
    ext = Extension("example", description="Declare one tool.")

    @ext.tool(activity=vis.Activity(presenter="tests", label="Run tests"))
    def check():
        """Check one component."""

    declared = ext._compile()._spec()["symbols"][0]["activity"]
    assert _contracts.validate("activity", "declaration", declared) == declared


def test_an_app_row_is_known_by_the_media_type_of_the_schema(monkeypatch):
    row = _contracts.definition("view", "app_attachment")
    monkeypatch.setitem(row, "contentMediaType", "application/x-next-app+json")
    with testing.LocalBackend() as backend, backend.bind(session_id="s"):
        view = View.attach(ui.app("Review", ui.thread("notes"), key="review"))
        assert view.id
        assert View.list(placement="attachment")[0].id == view.id


def test_a_view_reads_each_input_type_of_the_schema(monkeypatch):
    _add_input(monkeypatch, "color", like="plaintext")
    _add_input(monkeypatch, "pin", like="password")
    with testing.LocalBackend() as backend, backend.bind(session_id="s"):
        view = View.open("Inputs", ui.plaintext("tint", label="Tint", value="red"))
        view.state = lambda: {
            "nodes": [
                {"type": "color", "id": "tint", "value": "red", "is_secret": False},
                {"type": "pin", "id": "code", "value": "1234", "is_secret": True},
            ]
        }
        assert view.values() == {"tint": "red"}
        assert isinstance(view.node("tint"), ui.Input)
    assert _contracts.secret_input_types() == {"otp", "password", "pin"}


def test_the_outside_host_and_the_sdk_share_one_input_derivation():
    assert _outside._FIELD_SCHEMAS == _contracts.input_branches()
    assert _contracts.input_types() == {
        "checkbox",
        "datetime",
        "multiline",
        "otp",
        "password",
        "plaintext",
        "range",
        "select",
        "toggle",
    }


def test_each_schema_component_has_a_live_handle():
    # A handle class is Python code, so the schema cannot own this table.
    layout = {
        branch["properties"]["type"]["const"]
        for branch in _contracts.definition("view", "component")["oneOf"]
        if "children" in branch["properties"]
    }
    known = {
        branch["properties"]["type"]["const"]
        for branch in _contracts.definition("view", "component")["oneOf"]
    }
    assert set(ui._LIVE_NODES) | _contracts.input_types() | layout == known
    assert not set(ui._LIVE_NODES) & _contracts.input_types()


def _content_line_stream():
    lines = next(
        branch["properties"]["lines"]
        for branch in _contracts.definition("activity", "content")["items"]["oneOf"]
        if "lines" in branch["properties"]
        and "stream" in branch["properties"]["lines"]["items"].get("properties", {})
    )
    return lines["items"]["properties"]["stream"]


# A type checker reads a Literal from the source, so each one stays a literal.
@pytest.mark.parametrize(
    ("literal", "rule"),
    [
        (
            lambda: typing.get_type_hints(vis.ActivityTerminalLine)["stream"],
            _content_line_stream,
        ),
        (
            lambda: typing.get_type_hints(vis.ActivitySection)["summary_format"],
            lambda: _contracts.definition("activity", "text_format"),
        ),
        (
            lambda: typing.get_type_hints(vis.ActivityPresentation)["verdict"],
            lambda: _contracts.definition("activity", "verdict"),
        ),
        (lambda: ui.LogTone, lambda: _contracts.definition("view", "tone")),
        (
            lambda: typing.get_type_hints(sdk_types.TypeSpec)["kind"],
            lambda: _contracts.definition("symbol", "type")["properties"]["kind"],
        ),
        (
            lambda: typing.get_type_hints(sdk_types.ParameterSpec)["kind"],
            lambda: _contracts.definition("symbol", "parameter")["properties"]["kind"],
        ),
        (
            lambda: typing.get_type_hints(python.environment)["return"],
            lambda: _contracts.definition("config", "python")["properties"][
                "environment"
            ],
        ),
        (
            lambda: typing.get_type_hints(python.dependency_sync)["return"],
            lambda: _contracts.definition("config", "python")["properties"][
                "dependency_sync"
            ],
        ),
    ],
)
def test_a_literal_type_names_the_values_of_its_schema(literal, rule):
    def values(hint):
        options = typing.get_args(hint)
        if typing.get_origin(hint) is typing.Literal:
            return set(options)
        return set().union(*(values(option) for option in options))

    assert values(literal()) == set(rule()["enum"])


def test_a_symbol_tag_literal_names_the_values_of_its_schema():
    tags = _contracts.definition("symbol", "callable")["properties"]["tag"]["enum"]
    assert set(typing.get_args(sdk_types.ToolTag)) == set(tags)


def _more(monkeypatch, rule, *names):
    """Add `names` to the enum of `rule`."""
    monkeypatch.setitem(rule, "enum", [*rule["enum"], *names])


def test_an_activity_takes_each_verdict_format_and_stream_of_the_schema(monkeypatch):
    _more(monkeypatch, _contracts.definition("activity", "verdict"), "skipped")
    _more(monkeypatch, _contracts.definition("activity", "text_format"), "rich")
    _more(monkeypatch, _content_line_stream(), "log")
    assert (
        vis.ActivityPresentation("Run", "Done", verdict="skipped").verdict == "skipped"
    )
    assert (
        vis.ActivitySection("Run", "Done", summary_format="rich").to_wire()[
            "summary_format"
        ]
        == "rich"
    )
    assert vis.ActivityTerminalLine("line", "log").stream == "log"
    with pytest.raises(ValueError, match="must be passed, failed or skipped"):
        vis.ActivityPresentation("Run", "Done", verdict="nope")
    with pytest.raises(ValueError, match="must be stdout, stderr or log"):
        vis.ActivityTerminalLine("line", "nope")
    with pytest.raises(ValueError, match="summary_format"):
        vis.ActivitySection("Run", "Done", summary_format="nope")


def test_a_tool_takes_each_tag_of_the_schema(monkeypatch):
    def check():
        """Check one component."""

    _more(
        monkeypatch,
        _contracts.definition("symbol", "callable")["properties"]["tag"],
        "audit",
    )
    ext = Extension("checks", description="Check one component.")
    ext.tool(check, tag="audit")
    assert ext._compile()._spec()["symbols"][0]["tag"] == "audit"
    invalid = Extension("invalid", description="Check one component.")
    invalid.tool(check, tag="nope")
    with pytest.raises((TypeError, ValueError), match="audit"):
        invalid._compile()._spec()


def test_a_log_takes_each_tone_of_the_schema(monkeypatch):
    _more(monkeypatch, _contracts.definition("view", "tone"), "muted")

    class OutputBackend(testing.LocalBackend):
        def call(self, op, args, binding):
            if op == "View.flush":
                self.patch = args["ops"]
                return {"is_open": True}
            return super().call(op, args, binding)

    with OutputBackend() as backend, backend.bind(session_id="s"):
        view = View.open("Log", ui.output("log"))
        log = view.node("log")
        log.write("line", tone="muted")
        assert backend.patch == [
            {"lines": ["line"], "tone": "muted", "op": "append", "node_id": "log"}
        ]
        with pytest.raises(ValueError, match="running, warn.*muted"):
            log.write("line", tone="nope")


def test_a_provider_value_takes_each_name_of_the_schemas(monkeypatch):
    window = _contracts.definition("provider", "window")["properties"]
    _more(monkeypatch, window["unit"], "decade")
    _more(
        monkeypatch, _contracts.definition("config", "apiStyle")["oneOf"][0], "wire-9"
    )
    assert (
        providers.ProviderLimitWindow("rolling", unit="decade", size=1).unit == "decade"
    )
    assert providers.ProviderPreset(api_style="wire-9").api_style == "wire-9"
    with pytest.raises(ValueError):
        providers.ProviderLimitWindow("rolling", unit="nope", size=1)
    with pytest.raises(ValueError):
        providers.ProviderPreset(api_style="nope")


def _block(kind, *path):
    rule = next(
        branch["properties"]
        for branch in _contracts.definition("activity", "content")["items"]["oneOf"]
        if branch["properties"]["type"]["const"] == kind
    )
    for key in path:
        rule = rule[key]
    return rule


def _field(definition, field):
    return _contracts.definition("activity", definition)["properties"][field]


def _section(field):
    return _field("section", field)


_MEDIA = {
    "file": vis.ActivityFile,
    "image": vis.ActivityImage,
    "video": vis.ActivityVideo,
    "audio": vis.ActivityAudio,
}

# Each row: the rule, its key, a builder that takes a size, the bound in the error text.
_BOUNDS = {
    "code language": (
        lambda: _block("code", "language"),
        "maxLength",
        lambda size: vis.ActivityCode("x", "l" * size),
        "at most {} characters",
    ),
    "diff language": (
        lambda: _block("diff", "language"),
        "maxLength",
        lambda size: vis.ActivityDiff("x", "l" * size),
        "at most {} characters",
    ),
    **{
        f"{kind} attachment id": (
            lambda kind=kind: _block(kind, "attachment_id"),
            "maxLength",
            lambda size, block=block: block("a" * size, "label"),
            "at most {} characters",
        )
        for kind, block in _MEDIA.items()
    },
    **{
        f"{kind} label": (
            lambda kind=kind: _block(kind, "label"),
            "maxLength",
            lambda size, block=block: block("id", "l" * size),
            "at most {} characters",
        )
        for kind, block in _MEDIA.items()
    },
    "progress label": (
        lambda: _block("progress", "label"),
        "maxLength",
        lambda size: vis.ActivityProgress("l" * size),
        "at most {} characters",
    ),
    "terminal line": (
        lambda: _block("terminal", "lines", "items", "properties", "text"),
        "maxLength",
        lambda size: vis.ActivityTerminalLine("x" * size),
        "at most {} characters",
    ),
    "terminal stages": (
        lambda: _block("terminal", "command"),
        "maxItems",
        lambda size: vis.ActivityTerminal(("ls",) * size),
        "1 to {} nonempty stages",
    ),
    "terminal stage": (
        lambda: _block("terminal", "command", "items"),
        "maxLength",
        lambda size: vis.ActivityTerminal(("x" * size,)),
        "nonempty stages",
    ),
    "terminal lines": (
        lambda: _block("terminal", "lines"),
        "maxItems",
        lambda size: vis.ActivityTerminal(("ls",), ("x",) * size),
        "at most {} lines",
    ),
    "headline": (
        lambda: _section("headline"),
        "maxLength",
        lambda size: vis.ActivitySection("h" * size, "Done"),
        "at most {} characters",
    ),
    "summary": (
        lambda: _section("summary"),
        "maxLength",
        lambda size: vis.ActivitySection("Run", "s" * size),
        "at most {} characters",
    ),
    "summary bytes": (
        lambda: _section("summary"),
        "x-vis-max-bytes",
        lambda size: vis.ActivitySection("Run", "s" * size),
        "at most {} UTF-8 bytes",
    ),
    "outcome": (
        lambda: _section("summary"),
        "maxLength",
        lambda size: vis.ActivityPresentation("Run", "", outcome="o" * size),
        "Activity outcome must be text of at most {} characters",
    ),
    "aside": (
        lambda: _field("presentation", "aside"),
        "maxLength",
        lambda size: vis.ActivityPresentation("Run", "Done", aside="a" * size),
        "at most {} characters",
    ),
    "handle id": (
        lambda: _contracts.definition("activity", "handle_id"),
        "maxLength",
        lambda size: vis.ActivityPresentation("Run", "Done", handle_id="i" * size),
        "at most {} characters",
    ),
    "handle id bytes": (
        lambda: _contracts.definition("activity", "handle_id"),
        "x-vis-max-bytes",
        lambda size: vis.ActivityPresentation("Run", "Done", handle_id="i" * size),
        "and {} UTF-8 bytes",
    ),
    "label": (
        lambda: _field("declaration", "label"),
        "maxLength",
        lambda size: vis.Activity(label="l" * size),
        "at most {} characters",
    ),
}


@pytest.mark.parametrize("name", _BOUNDS)
def test_an_activity_bound_is_the_bound_of_the_schema(monkeypatch, name):
    rule, key, build, text = _BOUNDS[name]
    monkeypatch.setitem(rule(), key, 3)
    build(3)
    with pytest.raises(ValueError, match=text.format(3)):
        build(4)


def test_an_activity_label_grows_with_the_schema(monkeypatch):
    label = _field("declaration", "label")
    with pytest.raises(ValueError, match=f"at most {label['maxLength']} characters"):
        vis.Activity(label="l" * 150)
    monkeypatch.setitem(label, "maxLength", 200)
    assert len(vis.Activity(label="l" * 150).label) == 150
    with pytest.raises(ValueError, match="at most 200 characters"):
        vis.Activity(label="l" * 201)


def test_a_projection_reads_the_byte_bound_of_the_schema(monkeypatch):
    fixture = json.loads((_contracts._DATA / "fixtures/activity.json").read_text())
    fixture["rows"][0]["presentation"] = vis.ActivityPresentation(
        "Run", "ten bytes!"
    ).to_wire()
    assert ActivityProjection.from_wire(fixture).to_wire() == fixture
    monkeypatch.setitem(_section("summary"), "x-vis-max-bytes", 9)
    with pytest.raises(ValueError, match="exceeds bound"):
        ActivityProjection.from_wire(fixture)


def test_a_goal_is_checked_by_the_bounds_of_the_schema_before_the_network(monkeypatch):
    rules = _contracts.definition("gateway", "session_goal")["properties"]
    monkeypatch.setitem(rules["objective"], "maxLength", 10)
    monkeypatch.setitem(rules["iteration_budget"], "maximum", 7)

    def respond(method, path, body):
        return compatible(method, path, body) or (200, {"id": "s1"})

    with endpoint(respond) as (url, calls), Client.gateway(url):
        session = Session.get("s1")
        sent = len(calls)
        with pytest.raises(ValueError, match="goal objective length"):
            session.goal("x" * 11)
        with pytest.raises(ValueError, match="goal iteration budget"):
            session.goal("work", iteration_budget=8)
        assert len(calls) == sent


def test_each_view_event_of_the_gateway_has_a_view_definition():
    events = {
        branch["const"]
        for branch in _contracts.definition("gateway", "session_event_type")["oneOf"]
        if branch["const"].startswith("view.")
    }
    assert {f"view.{name}" for name in ("open", "patch", "close")} == events
    view = _contracts.schema("view")["$defs"]
    for event in events:
        assert f"{event.split('.')[1]}_event" in view


def test_the_gateway_checks_the_count_of_client_extensions(monkeypatch, gateway):
    def read() -> list:
        """Read the state."""
        return []

    manifest = _contracts.rule(
        "gateway", "client_extensions", "properties", "extensions"
    )
    monkeypatch.setitem(manifest, "maxItems", 1)
    two = []
    for name in ("one", "two"):
        ext = Extension(name, description="Application-owned tools.", alias=name)
        ext.tool(read, name=name, activity=vis.Activity(label="Read"))
        two.append(ext)

    client, server, calls = gateway
    with Agent("/work", client=client, extensions=two[:1]):
        assert len(server["manifests"]) == 1
    with pytest.raises(sdk.errors.GatewayError, match="invalid_client_extension"):
        with Agent("/work", client=client, extensions=two):
            pytest.fail("The gateway accepted too many extensions")
    registered = [
        json.loads(body)["client_extensions"]["extensions"]
        for method, path, _, body in calls
        if method == "POST" and path == "/v1/sessions"
    ]
    assert [len(manifest) for manifest in registered] == [1, 2]


def test_an_extension_takes_the_prompt_audiences_of_the_schema(monkeypatch, gateway):
    def read() -> list:
        """Read the state."""
        return []

    def declaration(audience):
        ext = Extension(
            "one",
            description="Application-owned tools.",
            alias="one",
            prompt="Read the state first.",
            prompt_audience=audience,
        )
        ext.tool(read, activity=vis.Activity(label="Read"))
        return ext

    audiences = _contracts.rule(
        "gateway", "client_extensions", "properties", "extensions", "items"
    )["properties"]["prompt_audience"]
    # The engine reads this field of the manifest. Without it, each session gets the prompt.
    client, server, _ = gateway
    for audience in ("leader", "subagent", "all"):
        with Agent("/work", client=client, extensions=[declaration(audience)]) as agent:
            manifest = server["manifests"][agent.session.id][0]
            if audience == "all":
                assert "prompt_audience" not in manifest
            else:
                assert manifest["prompt_audience"] == audience
    monkeypatch.setitem(audiences, "enum", ["all"])
    with pytest.raises(ValueError, match="prompt_audience must be one of: all$"):
        declaration("leader")._compile()._spec()
