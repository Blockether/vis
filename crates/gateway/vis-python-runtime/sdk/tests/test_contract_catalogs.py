"""The SDK reads its vocabulary from the vis-contract schemas, not from a copy."""

import ast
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
    providers,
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
    output = next(
        branch["properties"]["output"]
        for branch in _contracts.definition("activity", "block")["oneOf"]
        if "output" in branch["properties"]
    )
    return output["items"]["properties"]["stream"]


# A type checker reads a Literal from the source, so each one stays a literal.
@pytest.mark.parametrize(
    ("literal", "rule"),
    [
        (
            lambda: typing.get_type_hints(vis.ActivityShellLine)["stream"],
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
            lambda: _contracts.definition("common", "parameter_kind"),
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
    assert vis.ActivityShellLine("line", "log").stream == "log"
    with pytest.raises(ValueError, match="must be passed, failed or skipped"):
        vis.ActivityPresentation("Run", "Done", verdict="nope")
    with pytest.raises(ValueError, match="must be stdout, stderr or log"):
        vis.ActivityShellLine("line", "nope")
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


def test_log_tone_is_sent_to_the_host_for_validation():
    class OutputBackend(testing.LocalBackend):
        def call(self, op, args, binding):
            if op == "View.flush":
                self.patch = args["ops"]
                return {"is_open": True}
            return super().call(op, args, binding)

    with OutputBackend() as backend, backend.bind(session_id="s"):
        view = View.open("Log", ui.output("log"))
        log = view.node("log")
        log.write("line", tone="nope")
        assert backend.patch == [
            {"lines": ["line"], "tone": "nope", "op": "append", "node_id": "log"}
        ]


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
        for branch in _contracts.definition("activity", "block")["oneOf"]
        if branch["properties"]["type"]["const"] == kind
    )
    for key in path:
        rule = rule[key]
    return rule


def _field(definition, field):
    return _contracts.definition("activity", definition)["properties"][field]


def _section(field):
    return _field("section", field)


_MEDIA = {"file": vis.ActivityFile}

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
    "shell line": (
        lambda: _block("shell", "output"),
        "x-vis-max-line-length",
        lambda size: vis.ActivityShellLine("x" * size),
        "at most {} characters",
    ),
    "shell stages": (
        lambda: _block("shell", "command"),
        "maxItems",
        lambda size: vis.ActivityShell(("ls",) * size),
        "1 to {} nonempty stages",
    ),
    "shell stage": (
        lambda: _block("shell", "command", "items"),
        "maxLength",
        lambda size: vis.ActivityShell(("x" * size,)),
        "nonempty stages",
    ),
    "shell lines": (
        lambda: _block("shell", "output"),
        "x-vis-max-lines",
        lambda size: vis.ActivityShell(("ls",), ("x",) * size),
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


def test_a_projection_reads_the_byte_bound_of_the_schema(monkeypatch):
    fixture = json.loads(
        (_contracts._DATA / "fixtures/activity.json").read_text(encoding="utf-8")
    )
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


def test_a_checked_definition_has_its_own_type():
    """`validate` gives a type for the definitions that the SDK reads from an answer."""
    source = ast.parse(Path(_contracts.__file__).read_text(encoding="utf-8"))
    found = 0
    for node in source.body:
        if not isinstance(node, ast.FunctionDef) or node.name != "validate":
            continue
        words = [ast.unparse(arg.annotation) for arg in node.args.args[:2]]
        if not all(word.startswith("Literal[") for word in words):
            continue
        name, definition = (
            ast.literal_eval(word.removeprefix("Literal")).pop() for word in words
        )

        def named(key, schema=name):
            prefix = "" if schema == "gateway" else schema
            return f"_types.{prefix}_{key}".title().replace("_", "")

        items = _contracts.definition(name, definition).get("items", {})
        one = items.get("$ref", "").rpartition("/")[2]
        answer = ast.unparse(node.returns).replace("_types", "Types")
        assert answer in (named(definition), f"list[{named(one)}]")
        found += 1
    assert found
