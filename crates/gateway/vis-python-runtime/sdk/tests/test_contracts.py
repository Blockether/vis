"""Canonical JSON Schemas validate payloads, not parallel vocabulary catalogs."""

from __future__ import annotations

import ast
import asyncio
import inspect
import json
import keyword
import re
import textwrap
from pathlib import Path

import pytest
from blockether.vis import AsyncClient, Client, Session, _contracts, aio
from blockether.vis.types import DecisionRequest
from jsonschema import Draft202012Validator
from sdk_paths import CONTRACT
from test_client import compatible, endpoint


def test_schemas_are_the_only_contract_resources():
    assert not list(_contracts._DATA.glob("*.json"))
    assert set(_contracts._SCHEMA_NAMES) == {
        path.stem for path in (_contracts._DATA / "schema").glob("*.json")
    }
    for name in _contracts._SCHEMA_NAMES:
        source = _contracts.schema(name)
        assert source == json.loads(
            (_contracts._DATA / "schema" / f"{name}.json").read_text(encoding="utf-8")
        )
        Draft202012Validator.check_schema(source)
    for retired in ("CONTRACT", "OPS", "VERSION", "GATEWAY", "VIEW", "ACTIVITY"):
        assert not hasattr(_contracts, retired)


def test_gateway_schema_has_no_duplicate_object_keys():
    def unique_keys(pairs):
        result = {}
        for key, value in pairs:
            assert key not in result, f"Duplicate gateway schema key: {key}"
            result[key] = value
        return result

    json.loads(
        (_contracts._DATA / "schema/gateway.json").read_text(encoding="utf-8"),
        object_pairs_hook=unique_keys,
    )


def test_extension_package_v2_uses_the_shared_schema():
    fixtures = CONTRACT / "fixtures"
    valid = json.loads((fixtures / "extension-v2.json").read_text(encoding="utf-8"))
    invalid = json.loads(
        (fixtures / "extension-v2-invalid.json").read_text(encoding="utf-8")
    )
    runtime = json.loads(
        (fixtures / "extension-declaration.json").read_text(encoding="utf-8")
    )
    assert _contracts.problems("extension", None, valid) == []
    assert _contracts.problems("extension", None, runtime) == []
    for label, descriptor in invalid.items():
        assert _contracts.problems("extension", None, descriptor), label


def test_extension_package_definitions():
    path = CONTRACT / "fixtures/extension-definitions.json"
    value = json.loads(path.read_text(encoding="utf-8"))
    assert _contracts.problems("extension", None, value) == []
    value["tools"][0]["result"]["$ref"] = "#/$defs/Absent"
    assert any(
        "lookup" in msg and "#/$defs/Absent" in msg
        for msg in _contracts.problems("extension", None, value)
    )
    value["tools"][0]["result"]["$ref"] = "#/$defs/LookupResult"
    value["$defs"]["LookupResult"] = {"allOf": [{"$ref": "#/$defs/UserName"}]}
    value["$defs"]["UserName"] = {"$ref": "#/$defs/LookupResult"}
    assert any("cycle" in msg for msg in _contracts.problems("extension", None, value))


def test_python_extension_emits_a_json_declaration():
    from blockether import vis

    ext = vis.Extension("greeter", description="Say hello.", prompt="Use greet.")

    @ext.tool
    def greet(name: str) -> str:
        """Greet a person."""
        return f"Hello, {name}!"

    @ext.slash("hello")
    def slash(args):
        return args

    value = ext.to_declaration()
    assert _contracts.problems("extension", None, value) == []
    assert json.loads(json.dumps(value)) == value
    assert ext.to_declaration() == value
    assert value["prompt"] == "Use greet."
    assert value["tools"][0]["id"] == "greet"
    assert value["tools"][0]["parameters"] == [
        {"name": "name", "type": "string", "required": True}
    ]
    assert "handler" not in value["tools"][0]
    assert isinstance(value["slash_commands"][0]["handler"], str)


def _open_fixture_app(payload):
    return payload


def test_python_contributions_use_the_shared_callback_rows():
    from blockether import vis

    ext = vis.Extension("fixture", description="Describe the extension.")

    def callback(*args):
        """Run the fixture callback."""

    ext.hook(when="before", op="eval")(callback)
    ext.app(placement="session", key="home", title="Home", roles=["leader"])(
        _open_fixture_app
    )
    ext.keybinding("h", label="Hello")(callback)
    ext.keybinding("n", action="new-session")
    ext.automation("daily", triggers=[{"kind": "every", "seconds": 86400}])(callback)
    ext.provider("demo", "Demo")(callback)
    ext.network_filter(callback)
    ext.setting(
        "theme", label="Theme", type="string", default="dark", on_change=callback
    )

    value, callbacks = ext._declaration()
    assert _contracts.problems("extension", None, value) == []
    assert json.loads(json.dumps(value)) == value
    assert value["apps"][0]["handler"].endswith(":_open_fixture_app")
    ids = [
        value[field][0]["handler"]
        for field in ("hooks", "keybindings", "automations", "network_filters")
    ] + [
        value["providers"][0]["callbacks"]["get_token_fn"],
        value["settings"][0]["on_change"],
    ]
    assert len(set(ids)) == len(ids)
    assert all(callable(callbacks[handler]) for handler in ids)


def test_native_preload_accepts_names_but_not_qualified_vars():
    assert _contracts.problems("native-preload", None, ["example.my-module"]) == []
    assert _contracts.problems("native-preload", None, ["example.my-module/start!"])


def test_gateway_routes_and_lease_policy_are_shared():
    gateway = _contracts.schema("gateway")
    routes = gateway["x-vis-routes"]
    operations = [
        operation for route in routes for operation in route["operations"].values()
    ]
    by_path = {route["path"]: route for route in routes}
    lease = gateway["x-vis-client-lease"]
    assert 0 < lease["touch_ms"] < lease["keepalive_ms"] < lease["ttl_ms"]
    assert 0 < lease["keepalive_timeout_ms"] < lease["keepalive_ms"]
    assert len(by_path) == len(routes)
    assert all(
        operation["tag"] in {"observation", "mutation"} for operation in operations
    )
    assert (
        by_path["/v1/sessions/:sid/council/changed"]["operations"]["post"]["tag"]
        == "observation"
    )
    assert {operation["request"] for operation in operations} <= {
        "none",
        "json",
        "binary",
    }

    def same_transport(actual, expected):
        return {key: actual.get(key) for key in expected} == expected

    assert same_transport(
        by_path["/v1/decisions/models"]["operations"]["get"],
        {
            "request": "none",
            "response": "json",
            "response_schema": "decision_models",
        },
    )
    assert same_transport(
        by_path["/v1/decisions/models/:model-ref"]["operations"]["get"],
        {
            "request": "none",
            "response": "json",
            "response_schema": "decision_model",
        },
    )
    assert set(by_path["/v1/decisions/models"]["operations"]) == {"get"}
    assert not any(
        path.startswith(("/v1/decisions/aliases/", "/v1/decisions/training/"))
        for path in by_path
    )
    assert same_transport(
        by_path["/v1/systemone"]["operations"]["post"],
        {
            "request": "json",
            "response": "json",
            "response_schema": "decision_answer",
            "request_schema": "decision_request",
        },
    )
    assert same_transport(
        by_path["/v1/speech/voices"]["operations"]["post"],
        {
            "request": "binary",
            "response": "json",
            "response_schema": "speech_voice",
            "extension": "callback",
        },
    )
    assert same_transport(
        by_path["/v1/speech/voices/:voice-id"]["operations"]["patch"],
        {
            "request": "json",
            "response": "json",
            "response_schema": "speech_voice",
            "extension": "callback",
        },
    )
    assert same_transport(
        by_path["/v1/settings"]["operations"]["patch"],
        {
            "request": "json",
            "response": "json",
            "request_schema": "settings_batch",
            "response_schema": "settings",
        },
    )
    assert same_transport(
        by_path["/v1/extensions/reload"]["operations"]["post"],
        {
            "request": "json",
            "response": "json",
            "request_schema": "settings_target",
            "response_schema": "extension_reload",
        },
    )
    assert by_path["/v1/events"]["operations"]["get"]["response"] == "sse"
    assert same_transport(
        by_path["/v1/sessions/:sid/voice/live/:vid/media"]["operations"]["get"],
        {
            "request": "none",
            "response": "websocket",
        },
    )


def test_public_contracts_export_media_type():
    from blockether.vis import contracts

    assert contracts.media_type(b"OggS", "audio") == "audio/ogg"
    assert contracts.media_type(b"not media", "audio") is None


def test_gateway_envelopes_validate_real_payloads():
    fields = _contracts.definition("gateway", "handshake")["properties"]
    handshake = {
        key: value["const"] for key, value in fields.items() if "const" in value
    }
    handshake.update(version="1.0.0", build="fixture", dev=False)
    assert _contracts.validate("gateway", "handshake", handshake) is handshake
    with pytest.raises(ValueError):
        _contracts.validate("gateway", "handshake", {"keys": {"version": "version"}})
    error = {"error": {"type": "missing", "message": "Not found"}}
    assert _contracts.validate("gateway", "error_response", error) is error
    with pytest.raises(ValueError):
        _contracts.validate("gateway", "error_response", {"error": {"message": 7}})


def test_extension_readiness_progress_matches_the_gateway_contract():
    payload = {
        "turn_id": "turn-1",
        "progress": "extension-readiness",
        "extension_wait": {
            "stage": "preparing",
            "started_at": 1000,
            "package": "vis-spel",
        },
    }
    assert _contracts.validate("gateway", "turn_progress_payload", payload) is payload
    with pytest.raises(ValueError):
        _contracts.validate(
            "gateway",
            "turn_progress_payload",
            {
                **payload,
                "extension_wait": {**payload["extension_wait"], "path": "/tmp"},
            },
        )


@pytest.mark.parametrize(
    "name",
    [
        "ops",
        "live",
        "shell",
        "version",
        "python-host",
        "../view",
        "https://example.com/schema",
    ],
)
def test_schema_refuses_unknown_names(name):
    with pytest.raises(ValueError):
        _contracts.schema(name)


def test_payload_free_validation():
    declaration = {"presenter": "tests", "label": "Checking"}
    assert _contracts.validate("activity", "declaration", declaration) is declaration
    for bad in (
        {"presenter": "unknown"},
        {"presenter": "tests", "label": "one\ntwo"},
        {"presenter": "tests", "secret": "do-not-echo"},
    ):
        with pytest.raises(ValueError) as error:
            _contracts.validate("activity", "declaration", bad)
        assert "do-not-echo" not in str(error.value)
    with pytest.raises(
        ValueError, match=r": label does not match the pattern .* \(pattern\)"
    ):
        _contracts.validate(
            "activity", "declaration", {"presenter": "tests", "label": "one\ntwo"}
        )
    with pytest.raises(ValueError):
        _contracts.validate("view", "missing-definition", {})


def test_extension_declarations_use_the_canonical_config_contract():
    declaration = {
        "extensions": {
            "vis-tools": {
                "source": "https://github.com/example/vis-tools",
                "subdirectory": "extensions/vis-tools",
                "version": "0.1.0",
            }
        }
    }
    assert _contracts.validate("config", "config", declaration) is declaration
    for spec in (
        {},
        {"source": "./tools", "trust": True},
        {"source": "./tools", "revision": "main"},
        {"source": "./tools", "version": "1.0.0", "revision": "a" * 40},
    ):
        with pytest.raises(ValueError):
            _contracts.validate("config", "config", {"extensions": {"vis-tools": spec}})


@pytest.mark.parametrize(
    "block",
    [
        {
            "id": "c",
            "type": "conversation",
            "text": "The work is ready.",
            "phase": "answer",
        },
        {
            "id": "p",
            "type": "conversation",
            "text": "I will check.",
            "phase": "progress",
        },
        {"id": "v", "type": "visual", "markdown": "```mermaid\ngraph TD; A-->B\n```"},
        {"id": "s", "type": "silence", "reason": "user_requested"},
    ],
)
def test_handsfree_content_resolves_the_registered_voice_schema(block):
    assert _contracts.validate("content", "block", block) == block


@pytest.mark.parametrize(
    "text", ["", " ", "x" * 401, "**Markup**", "https://example.com"]
)
def test_handsfree_conversation_rejects_invalid_speech(text):
    with pytest.raises(ValueError, match="invalid content.block contract"):
        _contracts.validate(
            "content",
            "block",
            {"id": "c", "type": "conversation", "text": text, "phase": "answer"},
        )


# Generated SDK response types (#487).

_SCALARS = {
    "string": "str",
    "integer": "int",
    "number": "float",
    "boolean": "bool",
    "null": "None",
}


def _camel(name):
    return "".join(
        part[:1].upper() + part[1:] for part in re.split(r"[^0-9A-Za-z]+", name) if part
    )


# Keep these wire names distinct from the SDK handles and result records.
_RECORD_NAMES = frozenset(
    {
        "Agents",
        "CouncilEntry",
        "CouncilMember",
        "CouncilThread",
        "Session",
        "SessionGroup",
        "SessionModel",
        "Transcript",
        "Turn",
    }
)


class _Renderer:
    """Renders gateway response schemas as Python TypedDict source."""

    def __init__(self, gateway, documents):
        self.gateway = gateway
        self.documents = documents
        self.blocks = {}
        self.order = []
        self.document = None
        self.classes = _RECORD_NAMES
        self.has_cursor_page = False

    def written(self, title):
        """The name that the source gives `title`. An SDK class name gets `Record`."""
        return title + "Record" if title in self.classes else title

    def target(self, ref):
        document, _, pointer = ref.partition("#")
        document = document or self.document
        node = self.documents[document] if document else self.gateway
        if pointer:
            for part in pointer.removeprefix("/").split("/"):
                node = node[part]
        return node

    def type_of(self, node, hint):
        if node is True or not node:
            return "JSONValue"
        if "$ref" in node:
            ref = node["$ref"]
            document, _, pointer = ref.partition("#")
            if ref == "#":
                return self.type_of(self.target(ref), hint)
            if pointer.startswith("/$defs/") and "/" not in pointer[7:]:
                return self.named(pointer[7:], document or self.document)
            target = self.target(ref)
            if (
                document
                and not pointer
                and target.get("title")
                and target.get("properties")
            ):
                previous = self.document
                self.document = document
                try:
                    return self.typed_dict(_camel(target["title"]), target)
                finally:
                    self.document = previous
            return self.foreign(target)
        if isinstance(node.get("const"), str):
            return f"Literal[{json.dumps(node['const'])}]"
        if type(node.get("const")) is bool:
            return f"Literal[{node['const']}]"
        if "const" in node:
            return _SCALARS.get(
                type(node["const"]).__name__.replace("int", "integer"), "JSONValue"
            )
        if "enum" in node:
            values = node["enum"]
            if all(value is None or isinstance(value, str) for value in values):
                strings = [json.dumps(value) for value in values if value is not None]
                members = ["Literal[" + ", ".join(strings) + "]"] if strings else []
                return " | ".join([*members, *(["None"] if None in values else [])])
            return "JSONValue"
        for key in ("anyOf", "oneOf"):
            if key in node:
                return self.union(
                    self.type_of(
                        branch, hint + (str(index + 1) if len(node[key]) > 1 else "")
                    )
                    for index, branch in enumerate(node[key])
                )
        kind = node.get("type")
        if isinstance(kind, list):
            return self.union(self.type_of({**node, "type": one}, hint) for one in kind)
        if kind == "array":
            return f"list[{self.type_of(node.get('items', {}), hint + 'Item')}]"
        if kind == "object":
            if node.get("properties"):
                return self.typed_dict(hint, node)
            return "dict[str, JSONValue]"
        return _SCALARS.get(kind, "JSONValue")

    def foreign(self, node):
        """A definition of another schema document, as its plain JSON shape."""
        kind = node.get("type")
        if kind == "array":
            return "list[dict[str, JSONValue]]"
        if kind == "object":
            return "dict[str, JSONValue]"
        return "JSONValue"

    def union(self, members):
        unique = []
        for member in members:
            for part in member.split(" | "):
                if part not in unique:
                    unique.append(part)
        if "JSONValue" in unique:
            return "JSONValue"
        literals = [part[8:-1] for part in unique if part.startswith("Literal[")]
        others = [part for part in unique if not part.startswith("Literal[")]
        if len(literals) > 1:
            others.insert(0, "Literal[" + ", ".join(literals) + "]")
        else:
            others = unique
        return " | ".join(others)

    def named(self, name, document=None):
        """The type name of definition `name`; another document prefixes its name."""
        prefix = document.removesuffix(".json") + "_" if document else ""
        title = _camel(prefix + name)
        source = self.documents[document] if document else self.gateway
        node = source["$defs"][name]
        target, _, pointer = node.get("$ref", "").partition("#")
        if (
            target
            and set(node) == {"$ref"}
            and _camel(target.removesuffix(".json") + "_" + pointer[7:]) == title
        ):
            # A wrapper of a definition with the same name is that definition.
            return self.named(pointer[7:], target)
        if title not in self.blocks:
            self.blocks[title] = None
            outer, self.document = self.document, document
            try:
                if node.get("type") == "object" and node.get("properties"):
                    self.typed_dict(title, node)
                else:
                    rendered = self.type_of(node, title + "Variant")
                    self.blocks[title] = _wrapped(
                        f"{self.written(title)}: TypeAlias = ", rendered, ""
                    )
                    self.order.append(title)
            finally:
                self.document = outer
        return self.written(title)

    def object_fields(self, node):
        """Collect fields from the object and its local allOf schemas."""
        required = set(node.get("required", []))
        properties = dict(node.get("properties", {}))
        for member in node.get("allOf", ()):
            if "$ref" in member and not member["$ref"].startswith("#/"):
                continue
            part = self.target(member["$ref"]) if "$ref" in member else member
            fields, keys = self.object_fields(part)
            required.update(keys)
            for key, value in fields.items():
                properties.setdefault(key, value)
        return properties, required

    def typed_dict(self, title, node):
        # Use the same record for a provider and model pair across the schemas.
        agents = self.documents["agents.json"]["$defs"]
        if title != "AgentsModelPair" and node == agents["model_pair"]:
            return self.named("model_pair", "agents.json")
        speech = self.gateway["$defs"]["speech_voices"]["properties"]
        voice = speech["voices"]["items"]
        if title in {"SpeechVoicesEngine", "SpeechVoicesVoicesItem"} and node == voice:
            return self.typed_dict("SpeechVoiceLabel", voice)
        name = self.written(title)
        if self.blocks.get(title):
            return name
        self.blocks[title] = "pending"
        properties, required = self.object_fields(node)
        rows = []
        for key, value in properties.items():
            kind = self.type_of(value, title + _camel(key))
            rows.append((key, kind if key in required else f"NotRequired[{kind}]"))
        field_types = dict(rows)
        entries = field_types.get("entries", "")
        if (
            field_types.keys() == {"entries", "after", "has_more"}
            and field_types["after"] == "CouncilCursor"
            and field_types["has_more"] == "bool"
            and entries.startswith("list[")
        ):
            if not self.has_cursor_page:
                self.blocks["CursorPage"] = (
                    '_Row = TypeVar("_Row")\n\n\n'
                    "class CursorPage(TypedDict, Generic[_Row]):\n"
                    "    entries: list[_Row]\n"
                    "    after: CouncilCursor\n"
                    "    has_more: bool\n"
                )
                self.order.append("CursorPage")
                self.has_cursor_page = True
            self.blocks[title] = f"{name}: TypeAlias = CursorPage[{entries[5:-1]}]\n"
            self.order.append(title)
            return name
        doc = node.get("description", "").strip()
        if any(not key.isidentifier() or keyword.iskeyword(key) for key, _ in rows):
            fields = "".join(
                f"        {json.dumps(key)}: {json.dumps(kind)},\n"
                for key, kind in rows
            )
            text = f"{name} = TypedDict(\n    {json.dumps(name)},\n    {{\n{fields}    }},\n)\n"
        else:
            body = "".join(_wrapped(f"{key}: ", kind, "    ") for key, kind in rows)
            text = f"class {name}(TypedDict):\n"
            if doc:
                lines = textwrap.wrap(doc, 80)
                text += (
                    '    """'
                    + "\n    ".join(lines)
                    + ("\n    " if len(lines) > 1 else "")
                    + '"""\n\n'
                )
            text += body
        self.blocks[title] = text
        self.order.append(title)
        return name


def _wrapped(prefix, kind, indent):
    """One annotated line, split in the ruff style when it is too long."""
    line = f"{indent}{prefix}{kind}"
    if len(line) <= 88:
        return line + "\n"
    if "Literal[" not in kind:
        if kind.startswith("list[") and kind.endswith("]"):
            rows = f"\n{indent}    | ".join(kind[5:-1].split(" | "))
            return f"{indent}{prefix}list[\n{indent}    {rows}\n{indent}]\n"
        rows = f"\n{indent}    | ".join(kind.split(" | "))
        return f"{indent}{prefix}(\n{indent}    {rows}\n{indent})\n"
    head, _, rest = kind.partition("Literal[")
    values, _, tail = rest.partition("]")
    inner = indent + "    "
    if head.endswith(" | ") and not tail:
        rows = "".join(f"{inner}    {value},\n" for value in values.split(", "))
        alternatives = f"\n{inner}| ".join(head[:-3].split(" | "))
        return f"{indent}{prefix}(\n{inner}{alternatives}\n{inner}| Literal[\n{rows}{inner}]\n{indent})\n"
    if (head, tail) in {
        ("NotRequired[", "]"),
        ("NotRequired[", " | None]"),
        ("NotRequired[list[", " | None]]"),
        ("NotRequired[list[", "] | None]"),
    }:
        nested = head.endswith("list[")
        level = inner + "    " if nested else inner
        rows = "".join(f"{level}    {value},\n" for value in values.split(", "))
        text = f"{level}Literal[\n{rows}{level}]\n"
        if tail.startswith(" | None"):
            text += f"{level}| None\n"
        if nested:
            text = f"{inner}list[\n{text}{inner}]\n"
        if tail.startswith("] | None"):
            text += f"{inner}| None\n"
        return f"{indent}{prefix}NotRequired[\n{text}{indent}]\n"
    rows = "".join(f"{inner}{value},\n" for value in values.split(", "))
    return f"{indent}{prefix}{head}Literal[\n{rows}{indent}]{tail}\n"


def render_types(gateway, documents):
    """The source of `_types_generated.py` for the gateway wire schemas."""
    renderer = _Renderer(gateway, documents)
    routes = {}
    for route in gateway["x-vis-routes"]:
        for method, operation in route["operations"].items():
            if "response_schema" in operation:
                name = renderer.named(operation["response_schema"])
                routes[f"{method.upper()} {route['path']}"] = name
            for status, variant in operation.get("statuses", {}).items():
                if status.startswith("2") and "schema" in variant:
                    renderer.named(variant["schema"])
    renderer.named("decision_request")
    renderer.named("client_call_result")
    renderer.named("subscription_ready")
    renderer.named("parameter", "extension.json")
    head = (
        '"""Generated wire types. Do not edit.\n\n'
        "These types come from the schemas in `vis-contract/schema/`.\n"
        "Run `python tests/test_contracts.py` in `sdk/` to\n"
        'write this file again.\n"""\n\n'
        "from __future__ import annotations\n\n"
        "from typing import (\n"
        "    TYPE_CHECKING,\n"
        "    Generic,\n"
        "    Literal,\n"
        "    NotRequired,\n"
        "    TypeAlias,\n"
        "    TypedDict,\n"
        "    TypeVar,\n"
        ")\n\n"
        "from blockether.vis._wire import JSONValue as JSONValue"
    )
    events = _EventRenderer(renderer).render()
    blocks = "\n\n".join(renderer.blocks[title] for title in renderer.order)
    table = "".join(
        f"    {json.dumps(key)}: {json.dumps(value)},\n"
        for key, value in sorted(routes.items())
    )
    return (
        f"{head}\n\n{blocks}\n\n"
        "RESPONSE_TYPES: dict[str, str] = {\n" + table + "}\n"
        '"""The response type name of each `METHOD path`."""\n'
        f"\n\n{events}"
    )


# The keys that `Event.from_wire` keeps out of `Event.data`.
_EVENT_ENVELOPE = ("type", "session_id", "seq", "cursor", "turn_id")
_VIEW_FIELDS = ("kind", "view_id", "view", "patch", "result", "first_seq")


class _EventRenderer:
    """Renders one `Event` type for each session event type (#487).

    Each type gets a TypedDict of its `Event.data` and an `Event` subclass for
    type checkers only, so a check of `event.type` narrows `event.data`.
    """

    def __init__(self, renderer):
        self.renderer = renderer

    def resolve(self, node):
        """The payload object schema of `node` and its document."""
        document = None
        while "$ref" in node:
            target, _, _ = node["$ref"].partition("#")
            document = target or document
            self.renderer.document, outer = document, self.renderer.document
            try:
                node = self.renderer.target(node["$ref"])
            finally:
                self.renderer.document = outer
        return node, document

    def data_type(self, event_type, payload_name):
        node, document = self.resolve(self.renderer.gateway["$defs"][payload_name])
        branches = node.get("oneOf", [node])
        properties, required = {}, None
        for branch in branches:
            properties.update(branch.get("properties", {}))
            names = set(branch.get("required", []))
            required = names if required is None else required & names
        dropped = set(_EVENT_ENVELOPE)
        if event_type == "block.activity":
            dropped.add("activity")
        if event_type.startswith("view."):
            dropped.update(_VIEW_FIELDS)
        kept = {key: value for key, value in properties.items() if key not in dropped}
        if event_type != "subscription.ready":
            kept |= {"schema": {"type": "integer"}, "ts": {"type": "integer"}}
            required = (required or set()) | {"schema", "ts"}
        title = _camel(event_type) + "Data"
        assert title not in self.renderer.blocks, title
        self.renderer.document, outer = document, self.renderer.document
        try:
            title = self.renderer.typed_dict(
                title,
                {
                    "description": f"The `data` of an event of type `{event_type}`.",
                    "properties": kept,
                    "required": sorted(required or ()),
                },
            )
        finally:
            self.renderer.document = outer
        return title, "turn_id" in (required_of(node) & set(properties))

    def render(self):
        definitions = self.renderer.gateway["$defs"]
        variants = definitions["session_event_type"]["oneOf"]
        classes, names = [], []
        for variant in variants:
            event_type = variant["const"]
            name = event_type.replace(".", "_")
            envelope = definitions.get(name, {})
            if (
                event_type != "subscription.ready"
                and envelope.get("properties", {}).get("type", {}).get("const")
                == event_type
                and "schema" not in envelope["required"]
            ):
                # A control frame has its own envelope. It is not a raw event.
                self.renderer.named(name)
                continue
            data, has_turn = self.data_type(event_type, variant["x-vis-payload"])
            name = _camel(event_type) + "Event"
            assert name not in self.renderer.blocks, name
            rows = [f"type: Literal[{json.dumps(event_type)}]"]
            rows.append(
                "cursor: int" if event_type == "subscription.ready" else "seq: int"
            )
            if has_turn:
                rows.append("turn_id: str")
            rows.append(f"data: {data}")
            if event_type == "block.activity":
                rows.append("activity: ActivityProjection")
            if event_type.startswith("view."):
                rows.append("view: ViewJournalEvent")
            body = "".join(f"        {row}\n" for row in rows)
            classes.append(
                f"    class {name}(Event):\n"
                f'        """An event of type `{event_type}`."""\n\n{body}'
            )
            names.append(name)
        union = "".join(f"        | {name}\n" for name in names)[10:]
        return (
            "if TYPE_CHECKING:\n"
            "    from blockether.vis._backend._transport import Event\n"
            "    from blockether.vis._backend._transport_types import ViewJournalEvent\n"
            "    from blockether.vis.activity import ActivityProjection\n\n"
            + "\n".join(classes)
            + "\n    StreamEvent: TypeAlias = (\n        "
            + union
            + "    )\n"
            '    """An event of a session stream. Check `type` to narrow `data`."""\n'
        )


def required_of(node):
    """The keys that each branch of `node` requires."""
    required = None
    for branch in node.get("oneOf", [node]):
        names = set(branch.get("required", []))
        required = names if required is None else required & names
    return required or set()


_TYPES = Path(__file__).parents[1] / "src/blockether/vis/_types_generated.py"


def _rendered_types():
    """The `_types_generated.py` source for the shipped gateway schema."""
    documents = {
        f"{name}.json": _contracts.schema(name) for name in _contracts._SCHEMA_NAMES
    }
    return render_types(_contracts.schema("gateway"), documents)


def test_response_types_are_current_with_the_gateway_schema():
    # A route response schema that changes without this module gives the SDK stale types.
    assert _TYPES.read_text(encoding="utf-8") == _rendered_types(), (
        "Run `python tests/test_contracts.py` in sdk/."
    )


def _generated_response_types():
    module = ast.parse(_TYPES.read_text(encoding="utf-8"))
    return next(
        ast.literal_eval(node.value)
        for node in module.body
        if isinstance(node, ast.AnnAssign) and node.target.id == "RESPONSE_TYPES"
    )


def test_each_json_route_has_a_response_type():
    module = ast.parse(_TYPES.read_text(encoding="utf-8"))
    names = {node.name for node in module.body if isinstance(node, ast.ClassDef)}
    names.update(
        node.target.id for node in module.body if isinstance(node, ast.AnnAssign)
    )
    names.update(
        target.id
        for node in module.body
        if isinstance(node, ast.Assign)
        and isinstance(node.value, ast.Call)
        and isinstance(node.value.func, ast.Name)
        and node.value.func.id == "TypedDict"
        for target in node.targets
        if isinstance(target, ast.Name)
    )
    responses = _generated_response_types()
    for route in _contracts.schema("gateway")["x-vis-routes"]:
        for method, operation in route["operations"].items():
            if operation["response"] == "json":
                assert responses[f"{method.upper()} {route['path']}"] in names


if __name__ == "__main__":
    _TYPES.write_text(_rendered_types(), encoding="utf-8")


def _public_route_methods():
    client = Client.gateway("http://127.0.0.1:1")
    methods = {}
    for name in dir(client.routes):
        if name.startswith("_"):
            continue
        method = getattr(client.routes, name)
        match = re.match(
            r"(GET|POST|PUT|PATCH|DELETE) (/\S+)", inspect.getdoc(method) or ""
        )
        if match:
            methods[" ".join(match.groups())] = method
    return methods


def test_sdk_route_answers_follow_the_wire_contract():
    operations = {
        f"{method.upper()} {route['path']}": operation
        for route in _contracts.schema("gateway")["x-vis-routes"]
        for method, operation in route["operations"].items()
    }
    responses = _generated_response_types()
    for key, method in _public_route_methods().items():
        declaration = operations[key]
        if declaration["response"] != "json":
            continue
        annotation = inspect.signature(method).return_annotation
        expected = "_types." + responses[key]
        variants = declaration.get("statuses", {})
        if any("media" in variant for variant in variants.values()):
            expected = "_client.Response | " + expected
        primary = declaration["response_schema"]
        definition = _contracts.schema("gateway")["$defs"].get(primary, {})
        covered = {primary} | {
            branch["$ref"].removeprefix("#/$defs/")
            for branch in definition.get("oneOf", [])
            if branch.get("$ref", "").startswith("#/$defs/")
        }
        schemas = dict.fromkeys(
            variant["schema"]
            for status, variant in sorted(variants.items())
            if status.startswith("2")
            and "schema" in variant
            and variant["schema"] not in covered
        )
        expected += "".join(" | _types." + _camel(shape) for shape in schemas)
        assert annotation == expected, key


@pytest.mark.parametrize(
    "route,args", [("post_speech", ()), ("post_session_speech", ("sid",))]
)
def test_speech_route_decodes_only_a_job_as_json(route, args):
    from blockether.vis.types import Response

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if json.loads(body)["text"] == "Short":
            return 200, b"RIFF", "audio/wav"
        return 202, {"status": "running"}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        speak = getattr(client.routes, route)
        audio = speak(*args, body={"text": "Short"})
        assert isinstance(audio, Response) and audio.content == b"RIFF"
        assert speak(*args, body={"text": "Long"}) == {"status": "running"}


@pytest.mark.parametrize(
    "body",
    [
        pytest.param(
            {
                "model": "d1-3B",
                "state": None,
                "images": ["data:image/png;base64,AA=="],
                "questions": {
                    "animal": {
                        "type": "choice",
                        "instructions": "Identify the animal.",
                        "criteria": ["cat", "dog"],
                    }
                },
            },
            id="image-and-question",
        ),
        pytest.param(
            {
                "model": "d1-omni-600M",
                "state": None,
                "files": ["data:audio/wav;base64,AA=="],
                "task": "routing",
                "criteria": ["speech", "music"],
            },
            id="audio-and-task",
        ),
    ],
)
def test_systemone_sends_multimedia_decision_requests(body: DecisionRequest):
    model = body.get("model")
    assert model is not None
    answer = {
        "model": model,
        "routing": {"model": model, "model_ref": model, "precision": "int8"},
        "answers": {},
        "usage": {},
    }
    _contracts.validate("gateway", "decision_answer", answer)

    def respond(method, path, raw):
        if result := compatible(method, path, raw):
            return result
        assert (method, path) == ("POST", "/v1/systemone")
        payload = json.loads(raw)
        assert payload == body
        _contracts.validate("gateway", "decision_request", payload)
        return 200, answer

    async def infer_async(url):
        async with AsyncClient.gateway(url) as client:
            assert await client.routes.post_systemone(body=body) == answer

    with endpoint(respond) as (url, _):
        with Client.gateway(url) as client:
            assert client.routes.post_systemone(body=body) == answer
        asyncio.run(infer_async(url))


def test_delete_project_decodes_only_the_recursive_answer():
    result = {"project_id": "p", "deleted_session_ids": ["s"], "session_count": 1}

    def respond(method, path, body):
        if answer := compatible(method, path, body):
            return answer
        assert method == "DELETE"
        if path == "/v1/projects/p?is_recursive=true":
            return 200, result
        assert path == "/v1/projects/p"
        return 204, b"", "application/json"

    async def delete_async(url):
        async with AsyncClient.gateway(url) as client:
            assert await client.routes.delete_project("p") is None
            assert (
                await client.routes.delete_project("p", query={"is_recursive": True})
                == result
            )

    _contracts.validate("gateway", "project_delete_result", result)
    with endpoint(respond) as (url, _):
        with Client.gateway(url) as client:
            assert client.routes.delete_project("p") is None
            assert (
                client.routes.delete_project("p", query={"is_recursive": "true"})
                == result
            )
        asyncio.run(delete_async(url))


def test_session_create_sends_gateway_project_options():
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        assert (method, path) == ("POST", "/v1/sessions")
        options = json.loads(body)
        _contracts.validate("gateway", "session_create_request", options)
        assert options == {"root": "/project", "channel": "app"}
        return 201, {"id": "created"}

    async def create_async(url):
        async with AsyncClient.gateway(url):
            options = await aio.Session.options("/project")
            assert (await aio.Session.create(**options)).id == "created"

    with endpoint(respond) as (url, _):
        with Client.gateway(url):
            assert Session.create(**Session.options("/project")).id == "created"
        asyncio.run(create_async(url))


def test_session_alert_sends_question_filter():
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        assert (method, path) == ("GET", "/v1/sessions/session/alert?reason=question")
        return 200, {"reason": "question"}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        assert client.routes.get_session_alert("session", reason="question") == {
            "reason": "question"
        }


def test_raw_sdk_sends_none_query_as_omitted():
    def respond(method, path, body):
        return compatible(method, path, body) or (200, {"sessions": []})

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        assert client.routes.get_sessions(query=None) == {"sessions": []}
        assert any(path == "/v1/sessions" for _, path, *_ in calls)


def test_task_accepts_owner_ended_cancellation():
    task = json.loads(
        (CONTRACT / "fixtures/task-owner-ended.json").read_text(encoding="utf-8")
    )
    Draft202012Validator(_contracts.schema("task")).validate(task)
    assert task["cancel_reason"] == "owner_ended"
