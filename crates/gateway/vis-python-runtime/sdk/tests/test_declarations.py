"""Extension declarations and typed Activity records at the wire boundary."""

from dataclasses import FrozenInstanceError, fields, is_dataclass

import pytest
from blockether.vis import Extension, _contracts, activity, hooks, providers, testing


def greet(name: str, *, loud: bool = False):
    """Greet one person."""
    return name.upper() if loud else name


def test_extension_declaration_keeps_callback_arguments_and_wire_records():
    extension = Extension(
        "greeter",
        description="Greeting tools",
        permissions={"env": ["SDK_EXAMPLE_ENV"]},
    )
    extension.tool(greet)
    extension.provider("example", "Example")(lambda: None)
    extension.slash("greet")(greet)
    extension.hook(op="bash", when="before")(lambda event: None)
    extension.network_filter(lambda request: request)
    wire = extension._compile()._spec()
    assert wire["symbols"][0]["marker"] == "symbol"
    # #197: the bridge preserves real keywords, not a trailing positional map.
    assert wire["symbols"][0]["fn"]("Ada", loud=True) == "ADA"
    assert wire["symbols"][0]["fn"]("Ada") == "Ada"
    with pytest.raises(TypeError):
        wire["symbols"][0]["fn"]("Ada", {"loud": True})
    assert wire["providers"][0]["marker"] == "provider"
    assert wire["slash_commands"][0]["marker"] == "slash"
    assert wire["slash_commands"][0]["saveable"] is False
    assert wire["op_hooks"][0]["ops"] == ["bash"]
    assert wire["network_filters"][0]["marker"] == "network_filter"


# Regression for #360: a slash command declares whether a client saves it as a prompt.
def test_slash_command_saveable_flag():
    extension = Extension("greeter", description="Greeting tools")
    extension.slash("greet")(greet)
    extension.slash("goal", saveable=True)(greet)
    default, saved = extension._compile()._spec()["slash_commands"]
    assert default["saveable"] is False
    assert saved["saveable"] is True
    extension.slash("invalid", saveable="yes")(greet)
    with pytest.raises(TypeError, match="saveable must be a bool"):
        extension._compile()._spec()


@pytest.mark.parametrize(
    "field",
    ["symbols", "providers", "slash_commands", "op_hooks", "network_filters"],
)
def test_declarations_refuse_untyped_children(field):
    with pytest.raises(TypeError):
        Extension("typed", description="Typed", **{field: [{}]})._compile()._spec()


@pytest.mark.parametrize(
    "class_name, kwargs",
    [
        ("ActivityHeading", {"text": "Build"}),
        ("ActivityText", {"text": "Working"}),
        ("ActivityMarkdown", {"text": "**Result**"}),
        ("ActivityCode", {"text": "print(1)", "language": "python"}),
        ("ActivityDiff", {"text": "+new", "language": "diff"}),
        ("ActivityTable", {"columns": ["name"], "rows": [["one"]]}),
        ("ActivityImage", {"attachment_id": "attachment-1", "label": "Image"}),
        ("ActivityVideo", {"attachment_id": "attachment-1", "label": "Video"}),
        ("ActivityAudio", {"attachment_id": "attachment-1", "label": "Audio"}),
        ("ActivityFile", {"attachment_id": "attachment-1", "label": "File"}),
        ("ActivityProgress", {"label": "Building"}),
        ("ActivityProgress", {"label": "Building", "value": 1, "total": 2}),
        ("ActivityShell", {"command": ["npm test"]}),
        (
            "ActivityShell",
            {
                "command": ["cd app", "&& npm test", "| tail -8"],
                "lines": ["ok\tdone", activity.ActivityShellLine("bad", "stderr")],
                "omitted_lines": 3,
                "exit": 1,
            },
        ),
    ],
)
def test_activity_blocks_are_immutable_and_match_canonical_schema(class_name, kwargs):
    block = getattr(activity, class_name)(**kwargs)
    assert is_dataclass(block)
    assert not hasattr(block, "__dict__")
    wire = block.to_wire()
    assert _contracts.validate("activity", "content", [wire]) == [wire]
    for field in fields(block):
        with pytest.raises(FrozenInstanceError):
            setattr(block, field.name, getattr(block, field.name))
    if class_name == "ActivityTable":
        kwargs["rows"][0][0] = "changed"
        assert block.rows == (("one",),)
        assert block.to_wire()["rows"] == [["one"]]


@pytest.mark.parametrize(
    "class_name, kwargs",
    [
        ("ActivityText", {"text": 7}),
        ("ActivityImage", {"attachment_id": " ", "label": "Image"}),
        ("ActivityProgress", {"label": "Work", "value": 1}),
        ("ActivityProgress", {"label": "Work", "value": True, "total": 2}),
        ("ActivityProgress", {"label": "Work", "value": 3, "total": 2}),
        ("ActivityProgress", {"label": "Work", "value": float("nan"), "total": 2}),
        ("ActivityTable", {"columns": ["a"], "rows": [["a", "b"]]}),
        ("ActivityShell", {"command": []}),
        ("ActivityShell", {"command": [""]}),
        ("ActivityShell", {"command": ["ls"], "lines": ["a\nb"]}),
        ("ActivityShell", {"command": ["ls"], "lines": ["\x1b[31mred"]}),
        ("ActivityShell", {"command": ["ls"], "omitted_lines": -1}),
        ("ActivityShell", {"command": ["ls"], "exit": True}),
        ("ActivityShellLine", {"text": "x", "stream": "stdin"}),
    ],
)
def test_invalid_activity_blocks_are_refused(class_name, kwargs):
    with pytest.raises((TypeError, ValueError)):
        getattr(activity, class_name)(**kwargs)


def test_activity_publish_is_typed_and_preserves_backend_result():
    class RefusesActivity(testing.LocalBackend):
        def call(self, op, args, binding):
            if op == "activity.publish":
                return False
            return super().call(op, args, binding)

    view = activity.ActivityPresentation(
        "Build", "1 of 2", (activity.ActivityProgress("Build", value=1, total=2),)
    )
    with testing.LocalBackend() as backend, backend.bind(call={}):
        assert activity.publish(view)
        assert backend.activities == [view.to_wire()]
        first = backend.activities[0]
        with pytest.raises((TypeError, ValueError)):
            activity.publish({"type": "text", "text": "retired raw block"})
        assert len(backend.activities) == 1
        assert activity.publish(activity.ActivityPresentation("Build", "Complete"))
        assert backend.activities[-1]["content"] == []
    assert _contracts.validate("activity", "presentation", first) == first
    with RefusesActivity() as backend, backend.bind(call={}):
        assert not activity.publish(view)


def test_activity_presentation_outcome_and_aside_match_canonical_schema():
    view = activity.ActivityPresentation(
        "npm test",
        "",
        (
            activity.ActivityShell(
                ("npm test",),
                ("41 passed", "done", activity.ActivityShellLine("slow", "stderr")),
                exit=0,
            ),
        ),
        outcome="41 passed",
        aside="~/vis",
    )
    wire = view.to_wire()
    assert wire["outcome"] == "41 passed"
    assert wire["aside"] == "~/vis"
    assert wire["content"][0]["output"] == [
        {"stream": "stdout", "text": "41 passed\ndone"},
        {"stream": "stderr", "text": "slow"},
    ]
    assert _contracts.validate("activity", "presentation", wire) == wire
    for kwargs in ({"outcome": "a\nb"}, {"aside": ""}, {"aside": "x" * 129}):
        with pytest.raises(ValueError):
            activity.ActivityPresentation("Run", "", (), **kwargs)


@pytest.mark.parametrize(
    "summary_format", [None, *_contracts.definition("activity", "text_format")["enum"]]
)
def test_presentation_summary_format_is_explicit_and_portable(summary_format):
    # Regression #254: Markdown links need explicit format metadata, not guessing.
    summary = "Issues: [#252](https://github.com/Blockether/vis/issues/252)"
    section = activity.ActivitySection(
        "Matches", summary, summary_format=summary_format
    )
    view = activity.ActivityPresentation(
        "Find issues", summary, (), (section,), summary_format=summary_format
    )
    wire = view.to_wire()
    assert wire["summary"] == summary
    assert wire["sections"][0]["summary"] == summary
    assert _contracts.validate("activity", "presentation", wire) == wire
    if summary_format is None:
        assert "summary_format" not in wire
        assert "summary_format" not in wire["sections"][0]
    else:
        assert wire["summary_format"] == summary_format
        assert wire["sections"][0]["summary_format"] == summary_format


@pytest.mark.parametrize(
    "record", [activity.ActivitySection, activity.ActivityPresentation]
)
@pytest.mark.parametrize("summary", ["two\nlines", "é" * 257])
def test_markdown_summary_keeps_one_line_byte_limit(record, summary):
    with pytest.raises(ValueError):
        record("Issues", summary, summary_format="markdown")


@pytest.mark.parametrize(
    "record", [activity.ActivitySection, activity.ActivityPresentation]
)
@pytest.mark.parametrize("summary_format", ["html", 7])
def test_invalid_summary_format_is_refused(record, summary_format):
    with pytest.raises(ValueError):
        record("Issues", "", summary_format=summary_format)


@pytest.mark.parametrize(
    "kwargs",
    [
        {"headline": "two\nlines", "summary": ""},
        {"headline": "Build", "summary": "two\rlines"},
        {"headline": "Build", "summary": "é" * 257},
        {"headline": "", "summary": "Ready"},
        {
            "headline": "Build",
            "summary": "",
            "sections": [activity.ActivityPresentation("nested", "")],
        },
    ],
)
def test_presentation_refuses_multiline_or_invalid_structure(kwargs):
    with pytest.raises((ValueError, TypeError)):
        activity.ActivityPresentation(**kwargs)


def test_presentation_sections_are_typed_immutable_and_portable():
    blocks = [activity.ActivityText("Details")]
    sections = [activity.ActivitySection("src", "2 files", blocks)]
    view = activity.ActivityPresentation(
        "Listed 1 directory", "2 files", sections=sections
    )
    blocks.clear()
    sections.clear()
    wire = view.to_wire()
    assert len(wire["sections"][0]["content"]) == 1
    assert _contracts.validate("activity", "presentation", wire) == wire
    wire["sections"][0]["summary"] = "changed"
    assert view.sections[0].summary == "2 files"
    with pytest.raises(FrozenInstanceError):
        view.summary = "changed"


@pytest.mark.parametrize(
    "ops, phase",
    [
        (["fs_access", "bash"], "before"),
        (["fs_access"], "after"),
        (["bash"], "during"),
    ],
)
def test_gate_declarations_reject_invalid_execution_semantics(ops, phase):
    extension = Extension("gate", description="Check host operations.")
    extension.hook(op=ops, when=phase)(lambda event: None)
    with pytest.raises(ValueError):
        extension._compile()._spec()


def test_async_hook_cannot_gate_file_access():
    extension = Extension("gate", description="Check host operations.")
    extension.hook(op="fs_access", when="before", is_async=True)(lambda event: None)
    with pytest.raises(ValueError, match="gate.*asynchronous"):
        extension._compile()._spec()


@pytest.mark.parametrize("variables", [{}, ["A"], {"": "x"}, {"A=B": "x"}, {"A": 1}])
def test_hook_variables_reject_what_no_process_can_receive(variables):
    with testing.LocalBackend() as backend, backend.bind(call={}):
        with pytest.raises(ValueError):
            hooks.env(variables)


def test_declaration_snapshots_collections_and_provider_config():
    body = {"models": [{"name": "example", "flags": ["tool"]}]}
    preset = providers.ProviderPreset(extra_body=body)
    extension = Extension("snapshot", description="Snapshot", alias="snap")
    extension.tool(greet)
    extension.provider("example", "Example", preset=preset, is_managed=True)(
        lambda: None
    )
    body["models"][0]["flags"].append("changed")
    with pytest.raises(TypeError):
        preset.extra_body["models"][0]["name"] = "changed"
    wire = extension._compile()._spec()
    assert len(wire["symbols"]) == 1
    assert wire["providers"][0]["is_managed"] is True
    assert wire["providers"][0]["preset"]["extra_body"] == {
        "models": [{"name": "example", "flags": ["tool"]}]
    }
    wire["providers"][0]["preset"]["extra_body"]["models"].clear()
    assert preset.extra_body["models"][0]["name"] == "example"


# Regression for #394: an extension declares its toolchain paths as typed grants.
def test_grant_declarations_reach_the_wire(tmp_path):
    extension = Extension("tools", description="Tools")
    extension.grant(tmp_path, "read_write", reason="Cache")
    extension.grant("/opt/jdk", reason="JDK")
    assert extension._compile()._spec()["grants"] == [
        {
            "marker": "grant",
            "path": str(tmp_path),
            "mode": "read_write",
            "reason": "Cache",
        },
        {"marker": "grant", "path": "/opt/jdk", "mode": "read", "reason": "JDK"},
    ]
    for mode, reason, message in [("write", "JDK", "mode"), ("read", " ", "reason")]:
        invalid = Extension("tools", description="Tools")
        invalid.grant("/opt/jdk", mode, reason=reason)
        with pytest.raises(ValueError, match=message):
            invalid._compile()._spec()
    with pytest.raises(TypeError):
        extension.grant("/opt/jdk")


def test_permissions_reach_the_manifest_in_one_object(tmp_path):
    extension = Extension(
        "tools",
        description="Tools",
        permissions={
            "files": [{"path": "/opt/jdk", "mode": "read", "reason": "JDK"}],
            "env": ["TOOLS_TOKEN", "TOOLS_TOKEN"],
            "executables": {
                "git": {"reason": "Read history.", "network": ["github.com"]}
            },
        },
    )
    extension.grant(tmp_path, "read_write", reason="Cache")
    declaration = extension.to_declaration()
    assert not {"env", "grants", "executables", "unjailed"} & set(declaration)
    assert declaration["permissions"] == {
        "files": [
            {"path": "/opt/jdk", "mode": "read", "reason": "JDK"},
            {"path": str(tmp_path), "mode": "read_write", "reason": "Cache"},
        ],
        "env": ["TOOLS_TOKEN"],
        "executables": {"git": {"reason": "Read history.", "network": ["github.com"]}},
    }
    assert "permissions" not in Extension("bare", description="Bare").to_declaration()


@pytest.mark.parametrize(
    "permissions, message",
    [
        ({"grants": []}, "only files, env and executables"),
        ({"files": [{"path": "/opt", "mode": "write", "reason": "x"}]}, "mode"),
        ({"executables": {"git": {"jail": False}}}, "executables"),
        ({"executables": {"bad name": {"reason": "x"}}}, "executables"),
        ({"executables": ["git"]}, "map program names"),
    ],
)
def test_permissions_refuse_unknown_or_invalid_entries(permissions, message):
    with pytest.raises(ValueError, match=message):
        Extension("tools", description="Tools", permissions=permissions)._compile()
