"""Check that package metadata and Python bindings have separate owners."""

import asyncio
import subprocess
import sys
from dataclasses import dataclass
from typing import Annotated

import pytest
from blockether.vis import Extension
from blockether.vis._extension_bindings import PackageBindings, current
from blockether.vis._records import encode
from blockether.vis._symbols import _app_hook_ref
from blockether.vis.activity import Activity
from blockether.vis.types import Catalog, Items


def descriptor(*, tools=(), **rows):
    return {
        "contract_version": 2,
        "name": "vis-example",
        "version": "1.0.0",
        "description": "Read an example.",
        "category": "tools",
        "implementations": {"python": "extension.py"},
        "tools": list(tools),
        "prompt": "Use the example tools.",
        **rows,
    }


def tool(id="echo", **rows):
    return {
        "id": id,
        "doc": "Return the value.",
        "parameters": [],
        "result": {"type": "string"},
        **rows,
    }


def test_bind_reply_keeps_grants_out_of_the_declaration_and_sends_no_prompt(tmp_path):
    extension = Extension(declaration=descriptor(prompt="Common text."))
    extension.grant(tmp_path, reason="Read the toolchain.")
    declaration = extension.to_declaration()
    reply = extension._bind_reply()

    assert declaration["prompt"] == "Common text."
    assert "grants" not in declaration and "permissions" not in declaration
    assert reply == {
        "bound": [],
        "grants": [
            {"path": str(tmp_path), "mode": "read", "reason": "Read the toolchain."}
        ],
    }
    with pytest.raises(RuntimeError, match="bind"):
        extension.grant(tmp_path, reason="Too late.")


def test_bind_reply_lists_only_implemented_callbacks():
    extension = Extension(
        declaration=descriptor(
            implementations={"python": "extension.py", "other": "entry#example"},
            tools=[tool()],
            context={"handler": "make_context"},
            slash_commands=[{"name": "review", "handler": "review"}],
        )
    )

    @extension.tool
    def echo():
        return "value"

    @extension.callback("context")
    def make_context(env):
        return {}

    assert extension.to_declaration()["slash_commands"][0]["name"] == "review"
    assert extension._bind_reply()["bound"] == ["context", "echo"]


def test_catalog_reads_the_frozen_json_without_running_code():
    data = descriptor(
        tools=[
            tool(
                parameters=[
                    {
                        "name": "text",
                        "type": "string",
                        "required": False,
                        "default": "x",
                    }
                ]
            )
        ]
    )
    ext = Extension(declaration=data)
    data["tools"][0]["doc"] = "Changed after construction."

    @ext.tool
    def echo(text="x"):
        """Never used as tool metadata."""
        raise AssertionError("Catalog must not run a tool")

    assert ext.to_declaration()["tools"][0]["doc"] == "Return the value."
    cat = Catalog(ext)
    assert (
        cat.help("echo").text == "echo(*, text: str = 'x') -> str\n\nReturn the value."
    )
    assert cat.spec("echo").parameters[0].default_source == "'x'"


def test_catalog_projects_a_shared_result_schema_to_a_record():
    data = descriptor(
        tools=[tool(result={"$ref": "#/$defs/Entries"})],
        **{
            "$defs": {
                "Entries": {
                    "type": "object",
                    "title": "Entries",
                    "x-vis-sequence-field": "items",
                    "properties": {
                        "items": {"type": "array", "items": {"type": "string"}}
                    },
                    "required": ["items"],
                }
            }
        },
    )
    ext = Extension(declaration=data)

    @ext.tool
    def echo():
        return {"items": []}

    result = Catalog(ext).spec("echo").returns
    assert result.sequence_field == "items"
    assert result.fields[0].required
    assert result.fields[0].type.arguments[0].name == "str"
    assert "-> 'Entries'" in Catalog(ext).help("echo").text


@pytest.mark.parametrize(
    "message, functions",
    [
        ("Missing.*echo", []),
        ("Duplicate.*echo", [lambda: "a", lambda: "b"]),
        ("Unknown.*other", [lambda: "a"]),
    ],
)
def test_binding_parity(message, functions):
    ext = Extension(declaration=descriptor(tools=[tool()]))
    with pytest.raises(ValueError, match=message):
        for fn in functions:
            ext.tool(name="other" if "Unknown" in message else "echo")(fn)
        ext.to_declaration()


@pytest.mark.parametrize(
    "fn, diagnostic",
    [
        (lambda b, a=1: None, "expected parameter"),
        (lambda a, /, b=1: None, "positional-or-keyword"),
        (lambda *, a, b=1: None, "parameter 'a' must be positional-or-keyword"),
        (lambda a, *b: None, "keyword-only"),
        (lambda a, **b: None, "keyword-only"),
        (lambda a, b: None, "requiredness"),
        (lambda a, b=True: None, "default differs"),
        (lambda a: None, "parameter count"),
        (lambda a, b=1, c=None: None, "parameter count"),
    ],
)
def test_signature_parity(fn, diagnostic):
    data = descriptor(
        tools=[
            tool(
                parameters=[
                    {"name": "a", "type": "integer", "required": True},
                    {"name": "b", "type": "integer", "required": False, "default": 1},
                ]
            )
        ]
    )
    ext = Extension(declaration=data)
    with pytest.raises(TypeError, match=f"echo.*{diagnostic}"):
        ext.tool(name="echo")(fn)


def test_parameter_requiredness_sets_the_calling_rule():
    data = descriptor(
        tools=[
            tool(
                parameters=[
                    {"name": "text", "type": "string", "required": True},
                    {
                        "name": "end",
                        "type": "string",
                        "required": False,
                        "default": "!",
                    },
                    {"name": "prefix", "type": "string", "required": True},
                ]
            )
        ]
    )
    ext = Extension(declaration=data)

    @ext.tool
    def echo(text, prefix, *, end="!"):
        return prefix + text + end

    cat = Catalog(ext)
    assert cat.help("echo").text.startswith(
        "echo(text: str, prefix: str, *, end: str = '!') -> str"
    )
    _, callbacks = ext._declaration()
    assert callbacks["tool:echo"]("Ada", "Hi ") == "Hi Ada!"


def test_object_ingress_binds_group_calls_by_canonical_name():
    row = tool(
        "greet",
        parameters=[
            {"name": "parts", "type": "array", "required": False, "default": []},
            {"name": "name", "type": "string", "required": True, "aliases": ["who"]},
            {
                "name": "label",
                "type": ["string", "null"],
                "required": False,
                "default": "Hi",
            },
        ],
    )
    package = PackageBindings(
        descriptor(groups=[{"namespace": "helpers", "methods": [row]}])
    )
    token = current.set(package)
    try:
        ext = Extension()
    finally:
        current.reset(token)

    class Helpers:
        @ext.method
        async def greet(self, name, *, parts=(), label="Hi"):
            await asyncio.sleep(0)
            return name, parts, label

    ext.expose(Helpers(), name="helpers")
    _, callbacks = ext._declaration()
    assert asyncio.run(package.invoke_tool("helpers.greet", {"name": "Ada"})) == (
        "Ada",
        (),
        "Hi",
    )
    assert asyncio.run(
        package.invoke_tool("helpers.greet", {"label": None, "name": "Ada"})
    ) == ("Ada", (), None)
    assert asyncio.run(callbacks["tool:helpers.greet"](who="Ada")) == ("Ada", (), "Hi")
    for args in ({}, {"who": "Ada"}, {"name": "Ada", "extra": True}):
        with pytest.raises(TypeError):
            package.invoke_tool("helpers.greet", args)


def test_declaration_projects_keyword_only_parameters():
    ext = Extension("legacy", description="Keep named parameters.")

    @ext.tool
    def echo(text: str, *, prefix: str, end: str = "!") -> str:
        """Return the greeting."""
        return prefix + text + end

    rows = ext.to_declaration()["tools"][0]["parameters"]
    assert all("keyword_only" not in row for row in rows)
    assert Catalog(ext).spec("echo").parameters[1].kind == "keyword_only"


def test_aliases_map_to_the_canonical_parameter_without_changing_help():
    data = descriptor(
        tools=[
            tool(
                parameters=[
                    {
                        "name": "text",
                        "type": "string",
                        "required": True,
                        "aliases": ["value", "message"],
                    }
                ]
            )
        ]
    )
    ext = Extension(declaration=data)

    @ext.tool
    def echo(text):
        return text

    cat = Catalog(ext)
    assert cat.help("echo").text.startswith("echo(text: str) -> str")
    assert [row.name for row in cat.spec("echo").parameters] == ["text"]
    _, callbacks = ext._declaration()
    run = next(iter(callbacks.values()))
    assert run(value="one") == "one"
    assert run(message="two") == "two"
    assert run(text="three") == "three"
    for args, kwargs in [
        ((), {"value": "one", "text": "two"}),
        (("one",), {"value": "two"}),
        ((), {"value": "one", "message": "two"}),
    ]:
        with pytest.raises(TypeError, match="echo.*alias.*text"):
            run(*args, **kwargs)


def test_signature_rejects_an_explicit_alias_even_if_the_parameter_count_differs():
    ext = Extension(
        declaration=descriptor(
            tools=[
                tool(
                    parameters=[
                        {
                            "name": "text",
                            "type": "string",
                            "required": True,
                            "aliases": ["value"],
                        }
                    ]
                )
            ]
        )
    )
    with pytest.raises(
        TypeError, match="echo.*'value' is an alias.*remove it; the SDK maps the alias"
    ):
        ext.tool(name="echo")(lambda text, *, value=None: text)


@pytest.mark.parametrize(
    "kind, declared, implementation, matches",
    [
        ("array", [], (), True),
        ("array", [[1], {"parts": ["a", "b"]}], ([1], {"parts": ("a", "b")}), True),
        ("array", [1], (True,), False),
        ("array", [1], (1.0,), False),
        ("array", ["a"], ("a", "b"), False),
        ("object", {"parts": [1]}, {"parts": (1,)}, True),
        ("object", {"parts": [1]}, {"parts": [1.0]}, False),
        ("integer", 1, True, False),
        ("integer", 1, 1.0, False),
        ("number", 1, 1.0, True),
        (["null", "number"], 1.0, 1, True),
        ("number", 1, True, False),
    ],
)
def test_defaults_compare_json_values(kind, declared, implementation, matches):
    ext = Extension(
        declaration=descriptor(
            tools=[
                tool(
                    parameters=[
                        {
                            "name": "value",
                            "type": kind,
                            "required": False,
                            "default": declared,
                        }
                    ]
                )
            ]
        )
    )

    def echo(value=implementation):
        return value

    if matches:
        ext.tool(echo)
        _, callbacks = ext._declaration()
        assert next(iter(callbacks.values()))() is implementation
    else:
        with pytest.raises(TypeError, match="echo.*default differs for 'value'"):
            ext.tool(echo)


def test_groups_resolve_only_declared_methods_and_keep_descriptors():
    data = descriptor(
        groups=[
            {
                "namespace": "helpers",
                "methods": [
                    tool("public_named"),
                    tool("class_name"),
                    tool("kind"),
                ],
            }
        ]
    )
    ext = Extension(declaration=data)

    class Base:
        @ext.method
        def public_named(self):
            return "state"

    class Helpers(Base):
        @classmethod
        def class_name(cls):
            return cls.__name__

        @ext.method
        @staticmethod
        def kind():
            return "kind"

        @property
        def ignored(self):
            raise AssertionError("Do not resolve descriptors outside the declaration")

    ext.expose(Helpers(), name="helpers")
    _, callbacks = ext._declaration()
    assert [fn() for fn in callbacks.values()] == ["state", "Helpers", "kind"]
    assert [row.name for row in Catalog(ext).spec("helpers").members] == [
        "helpers.class_name",
        "helpers.kind",
        "helpers.public_named",
    ]


def test_activity_and_sequence_record_keep_their_python_implementation():
    data = descriptor(
        tools=[tool(activity={"presenter": "generic", "show_start": False})]
    )
    ext = Extension(declaration=data)
    phases = []

    @dataclass(frozen=True)
    class Entry:
        name: str

    @dataclass(frozen=True)
    class Entries:
        items: Annotated[list[Entry | str], Items]

    def show(*, phase, **_):
        phases.append(phase)

    @ext.tool(activity=Activity(render=show))
    def echo():
        return Entries([Entry("Ada"), "ready"])

    _, callbacks = ext._declaration()
    value = encode(next(iter(callbacks.values()))())
    assert phases == ["success"]
    assert value["__vis_sequence_field__"] == "items"
    assert value["__vis_attrs__"]["items"][0]["__vis_attrs__"] == {"name": "Ada"}


def test_callback_slots_and_app_names_do_not_change_on_reload():
    data = descriptor(
        hooks=[
            {
                "id": "check",
                "handler": "before_tool",
                "phase": "before",
                "ops": ["bash"],
            }
        ],
        activation={"handler": "active"},
        slash_commands=[{"name": "test", "handler": "test_command"}],
        providers=[
            {
                "id": "provider",
                "label": "Provider",
                "callbacks": {"get_token_fn": "token"},
            }
        ],
        settings=[
            {
                "id": "show",
                "label": "Show",
                "type": "boolean",
                "default": True,
                "scopes": ["user"],
                "on_change": "change",
            }
        ],
        apps=[
            {
                "placement": "session",
                "key": "open",
                "title": "Open",
                "handler": "open_app",
            }
        ],
        app_actions=[{"id": "refresh", "handler": "refresh_app"}],
        automations=[
            {
                "key": "night",
                "name": "Night",
                "handler": "run",
                "triggers": [{"kind": "once", "at": "2030-01-01T00:00:00Z"}],
            }
        ],
        network_filters=[{"id": "filter", "handler": "filter_request"}],
    )

    def load(value):
        package = PackageBindings(data)
        token = current.set(package)
        try:
            ext = Extension()

            def callback(*args):
                return value

            ext.hook("check")(callback)
            ext.callback("activation")(callback)
            ext.slash("test")(callback)
            ext.provider("provider")(callback)
            assert ext.setting("show", on_change=callback)._data["default"] is True
            ext.app(key="open")(callback)
            ext.automation("night")(callback)
            ext.network_filter(id="filter")(callback)

            @ext.app_action("refresh")
            def refresh():
                return value

            ext.to_declaration()
            return package, _app_hook_ref("Reload", refresh)
        finally:
            current.reset(token)

    old, ref = load("old")
    new, new_ref = load("new")
    assert ref == new_ref
    assert old.app_hooks[ref]() == "old"
    assert new.app_hooks[ref]() == "new"
    assert old.callbacks.keys() == new.callbacks.keys()


# MicroPython has none of the modules in `absent`. Only `Generic` takes type
# arguments there, and `TypedDict` is only a base. It loads each module below.
SMALL_RUNTIME = """
import builtins, typing
def arguments(cls, params, of=typing._generic_class_getitem):
    if cls is not typing.Generic and cls.__module__.startswith("blockether.vis"):
        raise TypeError(f"{cls.__name__}[...] at import")
    return of(cls, params)
typing._generic_class_getitem = arguments
def typed_dict(*args, **kwargs):
    raise TypeError(f"TypedDict({args[0]!r}, ...) at import")
typed_dict.__mro_entries__ = typing.TypedDict.__mro_entries__
typing.TypedDict = typed_dict
absent = {"abc", "concurrent", "copy", "enum", "gzip", "itertools", "logging", "mimetypes"}
absent |= {"queue", "secrets", "shutil", "urllib"}
load = builtins.__import__
def guarded(name, globals=None, locals=None, fromlist=(), level=0):
    owner = (globals or {}).get("__name__", "")
    if level == 0 and owner.startswith("blockether.vis") and name.partition(".")[0] in absent:
        raise ImportError(f"{owner} loads {name}")
    return load(name, globals, locals, fromlist, level)
builtins.__import__ = guarded
from blockether.vis import Extension, _binding, _extension_bindings, activity, errors
from blockether.vis import _declare, _extension_contract, fs, hitl, tools
from blockether.vis import _activity_runtime, _attachments, _extension_refs, _host_protocol
from blockether.vis import _local_shell, _models, _ui_runtime, _ui_types
from blockether.vis import access, brand, hooks, keybindings, live_check, machine, notify
from blockether.vis import providers, python, secrets, slash, sounds, speech, state
from blockether.vis._backend import _callbacks, _extension_waits, _native_auth
from blockether.vis._backend import _package_streams, _transport_types
from blockether.vis._entities import history, shell, voice
"""


def test_an_extension_loads_the_sdk_in_a_runtime_with_few_modules():
    loaded = subprocess.run(
        [sys.executable, "-c", SMALL_RUNTIME],
        capture_output=True,
        text=True,
        check=False,
    )
    assert loaded.returncode == 0, loaded.stderr
