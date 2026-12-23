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


def test_public_contracts_export_media_type():
    from blockether.vis import contracts

    assert contracts.media_type(b"OggS", "audio") == "audio/ogg"
    assert contracts.media_type(b"not media", "audio") is None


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


@pytest.mark.parametrize("text", ["", "x" * 401, "**Markup**", "https://example.com"])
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
_KINDS = (*_SCALARS, "array", "object")
_KIND_OF = {
    str: {"string"},
    int: {"integer", "number"},
    float: {"number"},
    bool: {"boolean"},
    type(None): {"null"},
    list: {"array"},
    dict: {"object"},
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


class SchemaFormError(Exception):
    """A schema construct that the generator cannot turn into its true type."""


# Keys that describe a value and never limit it.
_NOTES = frozenset(
    {
        "$comment",
        "$defs",
        "$id",
        "$schema",
        "contentEncoding",
        "default",
        "description",
        "examples",
        "format",
        "readOnly",
        "title",
    }
)
# Keys that limit a value inside its type. A Python type cannot say them.
_BOUNDS = frozenset(
    {
        "exclusiveMaximum",
        "exclusiveMinimum",
        "maxItems",
        "maxLength",
        "maxProperties",
        "maximum",
        "minItems",
        "minLength",
        "minProperties",
        "minimum",
        "pattern",
        "multipleOf",
        "uniqueItems",
    }
)
# Keys that tie fields together. The type stays right but says less than the schema.
_CONDITIONS = frozenset({"dependentRequired", "else", "if", "not", "then"})
_SHAPE = frozenset(
    {
        "$ref",
        "additionalProperties",
        "allOf",
        "anyOf",
        "const",
        "enum",
        "items",
        "oneOf",
        "properties",
        "propertyNames",
        "required",
        "type",
    }
)
_UNIONS = ("anyOf", "oneOf")


def _absolute(node, document):
    """A copy of `node` in which each `$ref` names its document."""
    if isinstance(node, list):
        return [_absolute(item, document) for item in node]
    if not isinstance(node, dict):
        return node
    copy = {key: _absolute(value, document) for key, value in node.items()}
    if isinstance(copy.get("$ref"), str) and copy["$ref"].startswith("#"):
        copy["$ref"] = document + copy["$ref"]
    return copy


def _shape(node):
    """`node` without the keys that do not change its Python type."""
    if isinstance(node, list):
        return [_shape(item) for item in node]
    if not isinstance(node, dict):
        return node
    shape = {}
    for key, value in node.items():
        if key in ("properties", "additionalProperties", "items"):
            named = key == "properties"
            shape[key] = (
                {name: _shape(field) for name, field in value.items()}
                if named
                else _shape(value)
            )
        elif key == "required":
            shape[key] = sorted(value)
        elif key in _SHAPE:
            shape[key] = _shape(value) if key in ("allOf", *_UNIONS) else value
    return shape


def _forbidden(node):
    """The keys that `not` keeps out of an object, or None for another rule."""
    rule = node.get("not", {})
    rules = rule["anyOf"] if set(rule) == {"anyOf"} else [rule] if rule else []
    if all(set(one) == {"required"} and len(one["required"]) == 1 for one in rules):
        return {one["required"][0] for one in rules}
    return None


def _split(kind, separator):
    """Split a type at `separator`, but not inside brackets or quotes."""
    parts, depth, quoted, start, index = [], 0, False, 0, 0
    while index < len(kind):
        char = kind[index]
        if quoted:
            if char == "\\":
                index += 1
            elif char == '"':
                quoted = False
        elif char == '"':
            quoted = True
        elif char in "[]":
            depth += 1 if char == "[" else -1
        elif depth == 0 and kind.startswith(separator, index):
            parts.append(kind[start:index])
            index += len(separator)
            start = index
            continue
        index += 1
    return [*parts, kind[start:]]


class _Renderer:
    """Renders gateway response schemas as Python TypedDict source.

    A construct without a rule here is a `SchemaFormError` with its schema path.
    `open` holds the path of each place where the schema itself allows any JSON.
    `loose` holds the path of each rule between fields that a type cannot say.
    """

    def __init__(self, gateway, documents):
        documents = {**documents, "gateway.json": gateway}
        self.documents = {
            name: _absolute(document, name) for name, document in documents.items()
        }
        self.gateway = self.documents["gateway.json"]
        self.blocks = {}
        self.order = []
        self.shapes = {}
        self.classes = _RECORD_NAMES
        self.has_cursor_page = False
        self.open = {}
        self.loose = {}
        # The path of each schema node. The node keeps its id in use.
        self.paths = {}
        for name, document in self.documents.items():
            self.index(document, name + "#")

    def index(self, node, path):
        if isinstance(node, dict):
            self.paths[id(node)] = (path, node)
            for key, value in node.items():
                self.index(value, f"{path}/{key}")
        elif isinstance(node, list):
            for position, value in enumerate(node):
                self.index(value, f"{path}/{position}")

    def path(self, node):
        return self.paths[id(node)][0] if id(node) in self.paths else "?"

    def derived(self, node, source):
        """Give a node that the generator built the path of its source."""
        if id(node) not in self.paths:
            self.paths[id(node)] = (self.path(source), node)
        return node

    def fail(self, node, reason):
        raise SchemaFormError(f"{self.path(node)}: {reason}")

    def written(self, title):
        """The name that the source gives `title`. An SDK class name gets `Record`."""
        return title + "Record" if title in self.classes else title

    def target(self, ref):
        document, _, pointer = ref.partition("#")
        node = self.documents[document]
        for part in pointer.split("/")[1:]:
            part = part.replace("~1", "/").replace("~0", "~")
            node = node[int(part) if isinstance(node, list) else part]
        return node

    # Combine the parts of one value: `$ref` with other keys, `allOf` and unions.

    def check(self, node):
        """Refuse a key without a rule. Note the rules that the type cannot say."""
        if not isinstance(node, dict):
            raise SchemaFormError(f"A schema must be an object, not {node!r}")
        for key in node:
            if not (
                key in _NOTES
                or key in _BOUNDS
                or key in _CONDITIONS
                or key in _SHAPE
                or key.startswith("x-")
            ):
                self.fail(node, f"no rule for `{key}`")

    def loosen(self, node, fields):
        """Note the rules between `fields`. A rule may not add a field."""
        rules = sorted(_CONDITIONS & node.keys())
        needed = len(node.get("required", ()))
        if fields and node.get("minProperties", 0) > needed:
            rules.append("minProperties")
        if node.get("maxProperties", len(fields)) < len(fields):
            rules.append("maxProperties")
        if not rules:
            return
        for key in ("then", "else"):
            branch = node.get(key, {})
            new = {*branch.get("properties", ()), *branch.get("required", ())}
            if new - fields.keys():
                self.fail(node, f"`{key}` adds {sorted(new - fields.keys())}")
        self.loose[self.path(node)] = rules

    def whole(self, node):
        """`node` as one plain schema, one `$ref`, or one union of schemas."""
        if node is True:
            return {}
        self.check(node)
        parts = [
            {key: value for key, value in node.items() if key not in ("$ref", "allOf")}
        ]
        self.derived(parts[0], node)
        if "$ref" in node and len(node) > 1:
            parts.append(self.derived({"$ref": node["$ref"]}, node))
        elif "allOf" not in node:
            parts = [node]
        parts += node.get("allOf", [])
        merged = parts[0]
        for part in parts[1:]:
            both = self.both(merged, part)
            if both is None:
                self.fail(node, "no value can match each part of this schema")
            merged = both
        if merged is not node and "description" in node and "$ref" not in merged:
            described = {**merged, "description": node["description"]}
            merged = self.derived(described, merged)
        return self.spread(merged)

    def spread(self, node):
        """Put the keys beside a union into each branch of the union."""
        union = next((key for key in _UNIONS if key in node), None)
        rest = {key: value for key, value in node.items() if key != union}
        if union is None or not _SHAPE & rest.keys():
            return node
        if union == "anyOf" and "oneOf" in node:
            self.fail(node, "`anyOf` and `oneOf` together")
        self.derived(rest, node)
        branches = []
        for index, branch in enumerate(node[union]):
            both = self.both(rest, branch)
            if both is None:
                continue
            if union == "oneOf" and "required" in both and "properties" in both:
                # No other branch may match, so its only extra key must be absent.
                absent = set()
                for other, sibling in enumerate(node[union]):
                    if other != index and set(sibling) == {"required"}:
                        extra = set(sibling["required"]) - set(both["required"])
                        absent |= extra if len(extra) == 1 else set()
                both = self.without(both, absent)
            branches.append(both)
        if not branches:
            self.fail(node, f"no branch of `{union}` can match")
        return self.derived({union: branches}, node)

    def without(self, node, absent):
        fields = {k: v for k, v in node["properties"].items() if k not in absent}
        if len(fields) == len(node["properties"]):
            return node
        return self.derived({**node, "properties": fields}, node)

    def both(self, one, two):
        """The schema of the values that match `one` and `two`, or None."""
        self.check(one)
        self.check(two)
        for left, right in ((one, two), (two, one)):
            if not _SHAPE & right.keys() and not _forbidden(right):
                if _CONDITIONS & right.keys() and "$ref" not in left:
                    self.loosen(right, left.get("properties", {}))
                return left
        for left, right in ((one, two), (two, one)):
            if "$ref" not in left:
                continue
            if left["$ref"] == right.get("$ref"):
                return left
            target = self.target(left["$ref"])
            union = next((key for key in _UNIONS if key in target), None)
            if union and not _SHAPE & (target.keys() - {union}):
                refs = [
                    self.derived({"$ref": f"{left['$ref']}/{union}/{index}"}, left)
                    for index in range(len(target[union]))
                ]
                kept = [both for ref in refs if (both := self.both(ref, right))]
                return self.derived({union: kept}, right) if kept else None
            target = self.whole(target)
            both = self.both(target, right)
            # A type with the same fields keeps its name.
            return left if both and _shape(both) == _shape(target) else both
        if "allOf" in one or "allOf" in two:
            return self.both(self.whole(one), self.whole(two))
        for left, right in ((one, two), (two, one)):
            if union := next((key for key in _UNIONS if key in left), None):
                if any(key in right for key in _UNIONS):
                    self.fail(right, "a union in a union with other keys")
                left = self.spread(left)
                kept = [both for x in left[union] if (both := self.both(x, right))]
                return self.derived({union: kept}, left) if kept else None
        return self.joined(one, two)

    def joined(self, one, two):
        merged = {k: v for k, v in {**two, **one}.items() if k not in _CONDITIONS}
        self.derived(merged, one if "properties" in one else two)
        if "type" in one and "type" in two:
            kinds = [x["type"] for x in (one, two)]
            lists = [kind if isinstance(kind, list) else [kind] for kind in kinds]
            shared = [
                kind
                for kind in lists[0]
                if kind in lists[1] or (kind == "integer" and "number" in lists[1])
            ]
            if "number" in lists[0] and "integer" in lists[1]:
                shared.append("integer")
            if not shared:
                return None
            merged["type"] = shared if len(shared) > 1 else shared[0]
        values = [
            [node["const"]] if "const" in node else node["enum"]
            for node in (one, two)
            if "const" in node or "enum" in node
        ]
        if len(values) == 2:
            shared = [value for value in values[0] if value in values[1]]
            if not shared:
                return None
            merged.pop("const", None)
            merged.pop("enum", None)
            merged |= {"const": shared[0]} if len(shared) == 1 else {"enum": shared}
        if "items" in one and "items" in two:
            items = self.both(one["items"], two["items"])
            if items is None:
                self.fail(one, "`items` cannot match")
            merged["items"] = items
        if "propertyNames" in one and "propertyNames" in two:
            self.fail(one, "two rules for `propertyNames`")
        if isinstance(one.get("additionalProperties"), dict) and isinstance(
            two.get("additionalProperties"), dict
        ):
            self.fail(one, "two types for `additionalProperties`")
        if False in (one.get("additionalProperties"), two.get("additionalProperties")):
            merged["additionalProperties"] = False
        required = {*one.get("required", ()), *two.get("required", ())}
        if required:
            merged["required"] = sorted(required)
        if "properties" in one or "properties" in two:
            fields = self.fields(one, two, required)
            if fields is None:
                return None
            merged["properties"] = fields
            is_closed = merged.get("additionalProperties") is False
            if is_closed and required - fields.keys():
                return None
        elif _CONDITIONS & (one.keys() | two.keys()):
            self.loosen(one, {})
            self.loosen(two, {})
        return merged

    def fields(self, one, two, required):
        """The fields of an object that matches `one` and `two`, or None."""
        left, right = one.get("properties", {}), two.get("properties", {})
        fields = {}
        for key in {**left, **right}:
            closed = any(
                node.get("additionalProperties") is False
                and key not in node.get("properties", {})
                for node in (one, two)
            )
            if key in left and key in right:
                field = self.both(left[key], right[key])
            else:
                field = left[key] if key in left else right[key]
            if closed or field is None:
                if key in required:
                    return None
            else:
                fields[key] = field
        for node in (one, two):
            absent = _forbidden(node)
            if absent is None:
                self.loosen(node, fields)
            elif absent & required:
                return None
            else:
                fields = {k: v for k, v in fields.items() if k not in absent}
            if node.get("maxProperties") == len(required):
                fields = {k: v for k, v in fields.items() if k in required}
        return fields

    # Write the type of one plain schema.

    def anything(self, node, kind="JSONValue"):
        """A place where the schema allows any JSON."""
        self.open.setdefault(self.path(node), set()).add(kind)
        return kind

    def type_of(self, node, hint):
        source = node
        node = self.whole(node)
        if source is not True:
            self.derived(node, source)
        if "$ref" in node:
            return self.ref_type(node["$ref"])
        if "const" in node or "enum" in node:
            return self.literal(node)
        for key in _UNIONS:
            if key in node:
                return self.union(
                    self.type_of(
                        branch, hint + (str(index + 1) if len(node[key]) > 1 else "")
                    )
                    for index, branch in enumerate(node[key])
                )
        kind = node.get("type")
        if kind is None and node.get("not", {}).keys() == {"type"}:
            absent = node["not"]["type"]
            kind = [one for one in _KINDS if one != absent]
        if isinstance(kind, list):
            return self.union(
                self.type_of(self.derived({**node, "type": one}, node), hint)
                for one in kind
            )
        if kind == "array":
            if "items" not in node:
                return self.anything(node, "list[JSONValue]")
            return f"list[{self.type_of(node['items'], hint + 'Item')}]"
        if kind == "object":
            return self.object_type(node, hint)
        if kind in _SCALARS:
            return _SCALARS[kind]
        if kind is not None:
            self.fail(node, f"no rule for type {kind!r}")
        if "properties" in node or "required" in node:
            self.fail(node, "`properties` without `type`")
        return self.anything(node)

    def object_type(self, node, hint):
        extra = node.get("additionalProperties", True)
        if node.get("properties") or extra is False:
            if isinstance(extra, dict):
                self.fail(node, "typed extra keys beside `properties`")
            return self.typed_dict(hint, node)
        if node.get("required"):
            self.fail(node, "a required key without a schema")
        key, names = "str", node.get("propertyNames", {})
        if "$ref" in names:
            names = self.target(names["$ref"])
        if "enum" in names:
            key = self.literal(names)
        if extra is True:
            return self.anything(node, f"dict[{key}, JSONValue]")
        return f"dict[{key}, {self.type_of(extra, hint + 'Value')}]"

    def literal(self, node):
        values = [node["const"]] if "const" in node else node["enum"]
        if "type" in node:
            kinds = node["type"] if isinstance(node["type"], list) else [node["type"]]
            values = [value for value in values if _KIND_OF[type(value)] & {*kinds}]
        if not values:
            self.fail(node, "no value can match each part of this schema")
        literals = []
        for value in values:
            if value is None:
                continue
            if not isinstance(value, (str, int)):
                self.fail(node, f"no literal type for {value!r}")
            literals.append(
                json.dumps(value) if isinstance(value, str) else repr(value)
            )
        members = ["Literal[" + ", ".join(literals) + "]"] if literals else []
        return " | ".join([*members, *(["None"] if None in values else [])])

    def ref_type(self, ref):
        document, _, pointer = ref.partition("#")
        parts = pointer.split("/")[1:]
        if len(parts) == 2 and parts[0] == "$defs":
            return self.named(parts[1], document)
        target = self.target(ref)
        if not parts:
            return self.type_of(target, _camel(target.get("title", document[:-5])))
        return self.type_of(target, self.hint(document, parts))

    def hint(self, document, parts):
        """The name that a value gets where its own definition holds it."""
        root = self.documents[document]
        if parts[0] == "$defs":
            title, node = self.title(parts[1], document), root["$defs"][parts[1]]
            parts = parts[2:]
            if not self.is_record(node):
                title += "Variant"
        else:
            title, node = _camel(root.get("title", document[:-5])), root
        while parts:
            key, *parts = parts
            node = node[key]
            if key == "items":
                title += "Item"
            elif key == "additionalProperties":
                title += "Value"
            elif key == "properties":
                node, title = node[parts[0]], title + _camel(parts[0])
                parts = parts[1:]
            elif key in _UNIONS:
                title += str(int(parts[0]) + 1) if len(node) > 1 else ""
                node, parts = node[int(parts[0])], parts[1:]
            else:
                self.fail(node, f"no rule for a `$ref` through `{key}`")
        return title

    def is_record(self, node):
        node = self.whole(node)
        return node.get("type") == "object" and (
            bool(node.get("properties")) or node.get("additionalProperties") is False
        )

    def union(self, members):
        unique = []
        for member in members:
            for part in _split(member, " | "):
                if part not in unique:
                    unique.append(part)
        if "JSONValue" in unique:
            return "JSONValue"
        literals = [part[8:-1] for part in unique if part.startswith("Literal[")]
        others = [part for part in unique if not part.startswith("Literal[")]
        if len(literals) > 1:
            values = dict.fromkeys(
                value for literal in literals for value in _split(literal, ", ")
            )
            others.insert(0, "Literal[" + ", ".join(values) + "]")
        else:
            others = unique
        return " | ".join(others)

    def title(self, name, document):
        """The type name of a definition. Another document prefixes its name."""
        prefix = "" if document == "gateway.json" else document[:-5] + "_"
        return _camel(prefix + name)

    def named(self, name, document="gateway.json"):
        """The type name of definition `name`."""
        title = self.title(name, document)
        node = self.documents[document]["$defs"][name]
        target, _, pointer = node.get("$ref", "").partition("#")
        if (
            target not in ("", document)
            and set(node) == {"$ref"}
            and pointer.startswith("/$defs/")
            and self.title(pointer[7:], target) == title
        ):
            # A wrapper of a definition with the same name is that definition.
            return self.named(pointer[7:], target)
        if title not in self.blocks:
            self.blocks[title] = None
            if self.is_record(node):
                self.typed_dict(title, self.whole(node))
            else:
                rendered = self.type_of(node, title + "Variant")
                self.blocks[title] = _wrapped(
                    f"{self.written(title)}: TypeAlias = ", rendered, ""
                )
                self.order.append(title)
        return self.written(title)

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
        shape = _shape(node)
        if self.shapes.setdefault(title, shape) != shape:
            self.fail(node, f"two schemas want the name {title}")
        if self.blocks.get(title):
            return name
        self.blocks[title] = "pending"
        properties, required = node.get("properties", {}), node.get("required", ())
        if undeclared := set(required) - properties.keys():
            self.fail(node, f"no schema for the required {sorted(undeclared)}")
        self.loosen(node, properties)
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
                    + ('"""\n\n' if rows else '"""\n')
                )
            text += body or ("" if doc else "    pass\n")
        self.blocks[title] = text
        self.order.append(title)
        return name


def _wrapped(prefix, kind, indent):
    """One annotated line, split in the ruff style when it is too long."""
    return _broken(kind, indent, prefix) + "\n"


def _broken(kind, indent, lead, tail="", is_enclosed=False):
    line = f"{indent}{lead}{kind}{tail}"
    if len(line) <= 88:
        return line
    inner = indent + "    "
    members = _split(kind, " | ")
    if len(members) > 1:
        at = indent if is_enclosed else inner
        text = at + kind
        if len(text) > 88:
            text = "\n".join(
                _broken(member, at, "| " if index else "")
                for index, member in enumerate(members)
            )
        return text if is_enclosed else f"{indent}{lead}(\n{text}\n{indent}){tail}"
    head, bracket, rest = kind.partition("[")
    if not bracket:
        return line
    values = _split(rest[:-1], ", ")
    if len(values) == 1:
        text = _broken(values[0], inner, "", is_enclosed=True)
    else:
        text = "\n".join(_broken(value, inner, "", ",") for value in values)
    return f"{indent}{lead}{head}[\n{text}\n{indent}]{tail}"


def render_types(renderer):
    """The source of `_types_generated.py` for the gateway wire schemas."""
    gateway = renderer.gateway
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
        """The payload object schema of `node`."""
        while "$ref" in node:
            node = self.renderer.target(node["$ref"])
        return node

    def data_type(self, event_type, payload_name):
        node = self.resolve(self.renderer.gateway["$defs"][payload_name])
        dropped = set(_EVENT_ENVELOPE)
        if event_type.startswith("view."):
            dropped.update(_VIEW_FIELDS)
        kept, properties, required = {}, set(), None
        for branch in node.get("oneOf", [node]):
            branch = self.renderer.whole(branch)
            for key, value in branch.get("properties", {}).items():
                properties.add(key)
                if key not in dropped and kept.setdefault(key, value) != value:
                    self.renderer.fail(value, f"{event_type} has two types for {key}")
            names = set(branch.get("required", []))
            required = names if required is None else required & names
        required &= kept.keys()
        if event_type != "subscription.ready":
            kept |= {"schema": {"type": "integer"}, "ts": {"type": "integer"}}
            required |= {"schema", "ts"}
        title = _camel(event_type) + "Data"
        assert title not in self.renderer.blocks, title
        title = self.renderer.typed_dict(
            title,
            {
                "description": f"The `data` of an event of type `{event_type}`.",
                "properties": kept,
                "required": sorted(required),
            },
        )
        return title, "turn_id" in (required_of(node) & properties)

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
            "    from blockether.vis._backend._transport_types import ViewJournalEvent\n\n"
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


def _renderer_of_the_contract():
    documents = {
        f"{name}.json": _contracts.schema(name) for name in _contracts._SCHEMA_NAMES
    }
    renderer = _Renderer(_contracts.schema("gateway"), documents)
    render_types(renderer)
    return renderer


def _rendered_types():
    """The `_types_generated.py` source for the shipped gateway schema."""
    documents = {
        f"{name}.json": _contracts.schema(name) for name in _contracts._SCHEMA_NAMES
    }
    return render_types(_Renderer(_contracts.schema("gateway"), documents))


def test_response_types_are_current_with_the_gateway_schema():
    # A route response schema that changes without this module gives the SDK stale types.
    assert _TYPES.read_text(encoding="utf-8") == _rendered_types(), (
        "Run `python tests/test_contracts.py` in sdk/."
    )


# The places where the schema itself allows any JSON, by reason. A new open place fails
# the test below: give it a schema, or a reason here.
_OPEN = {
    "The person, the extension or the model chooses this data.": """
        extension.json#/$defs/parameter/properties/default
        gateway.json#/$defs/app_door_answer
        gateway.json#/$defs/client_call_result/oneOf/0/properties/result
        gateway.json#/$defs/client_calls/properties/calls/items/properties/args
        gateway.json#/$defs/client_calls/properties/calls/items/properties/kwargs
        gateway.json#/$defs/decision_request/properties/questions/additionalProperties/oneOf/0/properties/instructions
        gateway.json#/$defs/decision_request/properties/questions/additionalProperties/oneOf/1/properties/instructions
        gateway.json#/$defs/decision_request/properties/questions/additionalProperties/oneOf/2/properties/instructions
        gateway.json#/$defs/decision_request/properties/state
        gateway.json#/$defs/sdk_state_entries/properties/value
        gateway.json#/$defs/sdk_state_entry/properties/value
        gateway.json#/$defs/sdk_value/properties/value
        gateway.json#/$defs/setting/properties/own_value
        gateway.json#/$defs/setting_value
        gateway.json#/$defs/turn_start_data
        view.json#/$defs/view_state
    """,
    "The engine adds fields, so a client reads only the fields that it knows.": """
        gateway.json#/$defs/context_updated_payload/properties/utilization
    """,
    "Another standard owns this shape.": """
        gateway.json#/$defs/mcp_app_rpc_answer/oneOf/0/properties/result
        gateway.json#/$defs/openapi_document/properties/info
        gateway.json#/$defs/openapi_document/properties/paths
    """,
    "The gateway compiles this expression and refuses an unknown one.": """
        view.json#/$defs/action/oneOf/0/properties/$set
        view.json#/$defs/action/oneOf/2/properties/$sort
        view.json#/$defs/expr
    """,
    "Schema gap: the type of a form default and its checks is in another schema.": """
        view.json#/$defs/component/oneOf/17/properties/default
        view.json#/$defs/component/oneOf/17/properties/validate/items
        view.json#/$defs/component/oneOf/32/properties/default
        view.json#/$defs/component/oneOf/32/properties/validate/items
        view.json#/$defs/component/oneOf/33/properties/validate/items
        view.json#/$defs/component/oneOf/34/properties/default
        view.json#/$defs/component/oneOf/34/properties/validate/items
        view.json#/$defs/component/oneOf/35/properties/default
        view.json#/$defs/component/oneOf/35/properties/validate/items
        view.json#/$defs/component/oneOf/36/properties/default
        view.json#/$defs/component/oneOf/36/properties/validate/items
        view.json#/$defs/component/oneOf/37/properties/default
        view.json#/$defs/component/oneOf/37/properties/validate/items
        view.json#/$defs/component/oneOf/38/properties/default
        view.json#/$defs/component/oneOf/38/properties/validate/items
        view.json#/$defs/component/oneOf/39/properties/default
        view.json#/$defs/component/oneOf/39/properties/validate/items
    """,
    "Schema gap: the gateway knows this shape, but the schema says only `object`.": """
        agents.json#/$defs/agent/properties/usage
        gateway.json#/$defs/activity_page
        gateway.json#/$defs/app_list/properties/views/items
        gateway.json#/$defs/app_view/oneOf/0/properties/view
        gateway.json#/$defs/client_lease/properties/extensions/properties/packages
        gateway.json#/$defs/decision_answer/properties/answers
        gateway.json#/$defs/decision_answer/properties/usage
        gateway.json#/$defs/device_registered/properties/device
        gateway.json#/$defs/device_registered/properties/push
        gateway.json#/$defs/device_test/properties/results/items
        gateway.json#/$defs/devices/properties/devices/items
        gateway.json#/$defs/devices/properties/push
        gateway.json#/$defs/models_catalog/properties/models/items
        gateway.json#/$defs/provider_presets/properties/presets/items
        gateway.json#/$defs/router_fleet/properties/providers/items
        gateway.json#/$defs/session/properties/response_controls/properties/detail
        gateway.json#/$defs/session_artifacts/properties/artifacts/items
        gateway.json#/$defs/session_context
        gateway.json#/$defs/session_history/properties/matches/items
        gateway.json#/$defs/session_history/properties/session
        gateway.json#/$defs/session_history/properties/turns/items
        gateway.json#/$defs/session_resources/properties/resources/items
        gateway.json#/$defs/session_suggestions/items
        gateway.json#/$defs/setting/properties/editor_options
        gateway.json#/$defs/settings/properties/lineage/items
        gateway.json#/$defs/speech_voice/properties/voice
        gateway.json#/$defs/step/properties/attachments/items
        gateway.json#/$defs/step/properties/error
        gateway.json#/$defs/step/properties/user_input/items/properties/attachment_previews/items
        gateway.json#/$defs/step_block/properties/render_segments
        gateway.json#/$defs/step_block/properties/result_detail
        gateway.json#/$defs/step_block/properties/tag
        gateway.json#/$defs/trace_run/properties/error
        gateway.json#/$defs/turn/properties/content/items
        gateway.json#/$defs/turn_attachments/properties/attachments/items
        gateway.json#/$defs/turn_queued_deleted_payload/properties/attachments/items
        gateway.json#/$defs/turn_queued_payload/properties/attachment_previews/items
        gateway.json#/$defs/turn_queued_updated_payload/properties/attachment_previews/items
        gateway.json#/$defs/view_requests/properties/requests/items
        provider.json#/$defs/limit_row/properties/subject
        provider.json#/$defs/report/properties/error/properties/data
    """,
}


def test_each_open_place_in_the_types_has_a_reason():
    reasons = {path: why for why, paths in _OPEN.items() for path in paths.split()}
    assert set(_renderer_of_the_contract().open) == set(reasons)


# Rules between the fields of one object. The type has the true fields, but it also
# takes a value that breaks the rule. A new rule fails the test below.
_LOOSE = {
    "activity.json#/$defs/content/items/oneOf/14": ["dependentRequired"],
    "automations.json#/$defs/webhook_filter": ["minProperties", "maxProperties"],
    "extension.json#/$defs/parameter/allOf/0": ["if", "then"],
    "gateway.json#/$defs/decision_request": ["if", "not", "then"],
    "gateway.json#/$defs/decision_request/allOf/0": ["if", "then"],
    "gateway.json#/$defs/decision_request/allOf/1": ["if", "then"],
    "gateway.json#/$defs/error_response/properties/error/oneOf/1": ["not"],
    "gateway.json#/$defs/session_attached": ["else", "if", "then"],
    "gateway.json#/$defs/settings_target/allOf/0": ["else", "if", "then"],
    "gateway.json#/$defs/view_outcome": ["else", "if", "then"],
    "provider.json#/$defs/limit_footer_cell": ["dependentRequired"],
    "provider.json#/$defs/reset_credits": ["else", "if", "then"],
    "task.json#/$defs/cancel": ["else", "if", "then"],
    "toggle.json#/$defs/contribution/allOf/0": ["if", "then"],
    "toggle.json#/$defs/contribution/allOf/1": ["if", "then"],
    "toggle.json#/$defs/contribution/allOf/2": ["if", "then"],
    "toggle.json#/$defs/contribution/allOf/3": ["if", "then"],
    "view.json#/$defs/component/oneOf/28": ["else", "if", "then"],
    "view.json#/$defs/component/oneOf/28/allOf/0": ["if", "then"],
    "view.json#/$defs/component/oneOf/28/allOf/1": ["if", "then"],
    "view.json#/$defs/component/oneOf/39": ["else", "if", "then"],
    "view.json#/$defs/media": ["else", "if", "then"],
    "voice.json#/$defs/speech_text/allOf/1": ["not"],
    "voice.json#/$defs/speech_text/allOf/2": ["not"],
    "voice.json#/$defs/speech_text/allOf/3": ["not"],
}


def test_each_rule_that_a_type_cannot_say_is_known():
    assert _renderer_of_the_contract().loose == _LOOSE


def _source_of(shape, **definitions):
    """The type source of a definition `shape` in a schema of its own."""
    documents = {
        f"{name}.json": _contracts.schema(name) for name in _contracts._SCHEMA_NAMES
    }
    documents["case.json"] = {"$defs": {"shape": shape, **definitions}}
    renderer = _Renderer(_contracts.schema("gateway"), documents)
    renderer.named("shape", "case.json")
    return "\n".join(renderer.blocks[title] for title in renderer.order)


_TEXT = {"type": "string"}
_AGENT = {
    "type": "object",
    "properties": {
        "id": _TEXT,
        "turn_ids": {"type": "array", "items": _TEXT},
        "status": {"enum": ["running", "failed"]},
        "usage": {"type": "object", "properties": {"tokens": {"type": "integer"}}},
    },
}


def _record(field, **keys):
    return {"type": "object", "properties": {"value": field}, **keys}


@pytest.mark.parametrize(
    ("field", "kind"),
    [
        ({"$ref": "#/$defs/agent/properties/id"}, "str"),
        ({"$ref": "#/$defs/agent/properties/turn_ids"}, "list[str]"),
        (
            {"$ref": "#/$defs/agent/properties/status"},
            'Literal["running", "failed"]',
        ),
        ({"$ref": "#/$defs/agent/properties/usage"}, "CaseAgentUsage"),
        ({"$ref": "#/$defs/name", "maxLength": 9}, "CaseName"),
        ({"allOf": [{"$ref": "#/$defs/name"}], "maxLength": 9}, "CaseName"),
        ({"allOf": [{"type": "string"}, {"enum": ["a", 1]}]}, 'Literal["a"]'),
        ({"type": "object", "additionalProperties": _TEXT}, "dict[str, str]"),
        (
            {
                "type": "object",
                "propertyNames": {"enum": ["a", "b"]},
                "additionalProperties": {"type": ["string", "null"]},
            },
            'dict[Literal["a", "b"], str | None]',
        ),
        (
            {
                "allOf": [
                    {"$ref": "#/$defs/part"},
                    {"properties": {"type": {"enum": ["image"]}}},
                ]
            },
            "CasePartVariant1",
        ),
        ({"enum": [1, 2]}, "Literal[1, 2]"),
        ({"const": 4}, "Literal[4]"),
        (
            {"not": {"type": "null"}},
            "str | int | float | bool | list[JSONValue] | dict[str, JSONValue]",
        ),
        ({}, "JSONValue"),
    ],
)
def test_a_construct_gives_its_true_type(field, kind):
    image, text = (
        {
            "type": "object",
            "properties": {"type": {"const": one}},
            "required": ["type"],
        }
        for one in ("image", "text")
    )
    source = _source_of(
        _record(field, required=["value"]),
        agent=_AGENT,
        name=_TEXT,
        part={"oneOf": [image, text]},
    )
    assert f"    value: {kind}\n" in source


def test_required_fields_of_a_union_stay_required():
    source = _source_of(
        {
            "type": "object",
            "required": ["key"],
            "properties": {"key": _TEXT, "run": _TEXT, "command": _TEXT},
            "oneOf": [{"required": ["run"]}, {"required": ["command"]}],
        }
    )
    assert source == (
        "class CaseShapeVariant1(TypedDict):\n    key: str\n    run: str\n\n"
        "class CaseShapeVariant2(TypedDict):\n    key: str\n    command: str\n\n"
        "CaseShape: TypeAlias = CaseShapeVariant1 | CaseShapeVariant2\n"
    )


def test_all_of_adds_its_fields_from_another_document():
    source = _source_of(
        {
            **_record(_TEXT),
            "allOf": [
                {"$ref": "gateway.json#/$defs/settings_target"},
                {"required": ["value"]},
            ],
        }
    )
    assert "    value: str\n" in source
    assert "    scope: ToggleScope\n" in source


@pytest.mark.parametrize(
    ("field", "reason"),
    [
        ({"type": "array", "prefixItems": [_TEXT]}, "no rule for `prefixItems`"),
        ({"type": "object", "patternProperties": {"a": _TEXT}}, "no rule for"),
        ({"type": "text"}, "no rule for type 'text'"),
        ({"const": {"a": 1}}, "no literal type"),
        ({"properties": {"a": _TEXT}}, "`properties` without `type`"),
        ({"type": "object", "required": ["a"]}, "a required key without a schema"),
        (
            {**_record(_TEXT), "additionalProperties": _TEXT},
            "typed extra keys beside `properties`",
        ),
        (
            {**_record(_TEXT), "if": {}, "then": {"properties": {"new": _TEXT}}},
            r"`then` adds \['new'\]",
        ),
        ({"allOf": [{"type": "string"}, {"type": "integer"}]}, "no value can match"),
        ({"type": "string", "enum": [1]}, "no value can match"),
        (
            {
                **_record(_TEXT, required=["value"]),
                "allOf": [{"$ref": "gateway.json#/$defs/session_team"}],
            },
            "no value can match",
        ),
    ],
)
def test_a_construct_without_a_true_type_is_an_error_with_its_path(field, reason):
    with pytest.raises(SchemaFormError, match=reason) as error:
        _source_of(_record(field))
    assert str(error.value).startswith("case.json#/$defs/shape/properties/value")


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


def test_task_accepts_owner_ended_cancellation():
    task = json.loads(
        (CONTRACT / "fixtures/task-owner-ended.json").read_text(encoding="utf-8")
    )
    Draft202012Validator(_contracts.schema("task")).validate(task)
    assert task["cancel_reason"] == "owner_ended"
