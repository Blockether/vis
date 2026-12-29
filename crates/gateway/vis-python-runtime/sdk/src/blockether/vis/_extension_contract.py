"""Project a compiled Python extension to the shared JSON declaration."""

from __future__ import annotations

import json
from hashlib import sha256
from os import PathLike, fspath
from typing import TYPE_CHECKING, Literal, NotRequired, TypeAlias, TypedDict, cast

from ._records import encode_declaration
from ._wire import AuthorValue, JSONValue, _LazyModule

if TYPE_CHECKING:
    from collections.abc import Callable, Mapping

    from . import _types_generated as _types
    from ._symbols import _NamespaceSpec, _SymbolSpec

    class _GrantSpec(TypedDict):
        path: str | PathLike[str]
        mode: str
        reason: str

    class CompiledSpec(TypedDict):
        """A compiled extension: its fields, and a row for each record in them."""

        name: str
        description: str
        version: str | None
        kind: str | None
        alias: str | None
        activation: Callable[..., object] | None
        ctx: Callable[..., object] | None
        symbols: list[_SymbolSpec | _NamespaceSpec]
        prompt: str | None
        prompt_audience: str
        slash_commands: list[dict[str, object]]
        keybindings: list[dict[str, object]]
        session_app: dict[str, object] | None
        global_app: dict[str, object] | None
        automations: list[dict[str, object]]
        op_hooks: list[dict[str, object]]
        providers: list[dict[str, object]]
        network_filters: list[dict[str, object]]
        settings: list[dict[str, object]]
        env: list[str]
        grants: list[dict[str, object]]
        executables: Mapping[str, _types.ExtensionExecutable]

else:
    _types = _LazyModule("blockether.vis._types_generated")

_Table: TypeAlias = Literal[
    "slash_commands", "keybindings", "automations", "network_filters", "settings"
]
"""A field that is a list of rows both in the extension and in its declaration."""
Callbacks: TypeAlias = "dict[str, Callable[..., object]]"
"""The callbacks of an extension by their stable IDs."""


class _Implementations(TypedDict, total=False):
    python: str


# The root of `extension.json`. The generator has no type for an object that names some keys
# and gives the others a type, as `implementations` does. A test compares the keys.
ExtensionDeclaration = TypedDict(
    "ExtensionDeclaration",
    {
        "$defs": NotRequired[dict[str, JSONValue]],
        "contract_version": Literal[1, 2],
        "name": str,
        "description": str,
        "version": NotRequired[str],
        "category": NotRequired[str],
        "alias": NotRequired[str],
        "activation": NotRequired["_types.ExtensionCallback"],
        "context": NotRequired["_types.ExtensionCallback"],
        "prompt": NotRequired[str],
        "prompt_audience": NotRequired[str],
        "hooks": NotRequired["list[_types.ExtensionHook]"],
        "slash_commands": NotRequired["list[_types.ExtensionSlashCommand]"],
        "keybindings": NotRequired["list[_types.ExtensionKeybinding]"],
        "settings": NotRequired["list[_types.ExtensionSetting]"],
        "permissions": NotRequired["_types.ExtensionPermissions"],
        "skills": NotRequired[list[JSONValue]],
        "tools": "list[_types.ExtensionTool]",
        "groups": NotRequired["list[_types.ExtensionToolGroup]"],
        "implementations": _Implementations,
        "runtime": NotRequired[str],
        "apps": NotRequired["list[_types.ExtensionApp]"],
        "app_actions": NotRequired["list[_types.ExtensionAppAction]"],
        "automations": NotRequired["list[_types.ExtensionAutomation]"],
        "providers": NotRequired["list[_types.ExtensionProvider]"],
        "network_filters": NotRequired["list[_types.ExtensionNetworkFilter]"],
    },
)

_PROVIDER_FIELDS = ("id", "label", "preset", "is_managed")
_SCALAR_TYPES: dict[str, _types.ExtensionJsonType] = {
    "bool": "boolean",
    "int": "integer",
    "float": "number",
    "str": "string",
}
_JSON_TYPES: list[_types.ExtensionJsonType] = [
    "null",
    "boolean",
    "integer",
    "number",
    "string",
    "array",
    "object",
]


def _type_summary(
    spec: _types.SymbolType,
) -> _types.ExtensionJsonType | list[_types.ExtensionJsonType]:
    """Use a coarse JSON type where Python typing supplies one."""
    kind, name = spec["kind"], spec["name"]
    if kind == "null":
        return "null"
    if kind == "record":
        return "object"
    if kind == "scalar" and name in _SCALAR_TYPES:
        return _SCALAR_TYPES[name]
    if kind == "generic":
        if name in {"list", "tuple", "set", "frozenset", "Sequence", "Iterable"}:
            return "array"
        if name in {"dict", "Mapping"}:
            return "object"
    if kind == "union":
        types: list[_types.ExtensionJsonType] = []
        for item in spec.get("arguments", ()):
            found = _type_summary(item)
            types.extend([found] if isinstance(found, str) else found)
        types = list(dict.fromkeys(types))
        return types[0] if len(types) == 1 else types
    return list(_JSON_TYPES)


def project(spec: CompiledSpec) -> tuple[ExtensionDeclaration, Callbacks]:
    """Return JSON rows and a private table of callbacks by stable ID."""
    callbacks: Callbacks = {}

    def seal(callback: object, *site: object) -> str:
        cid = "py_" + sha256(json.dumps(site).encode()).hexdigest()
        callbacks[cid] = cast("Callable[..., object]", callback)
        return cid

    def tool(value: _SymbolSpec, group: str | None = None) -> _types.ExtensionTool:
        name, signature = value["name"], value["contract"]
        target = name if group is None else f"{group}.{name}"
        callbacks[f"tool:{target}"] = value["fn"]
        row: _types.ExtensionTool = {
            "id": name,
            "doc": value["doc"],
            "parameters": [
                {
                    "name": p["name"],
                    "type": _type_summary(p["type"]),
                    "required": p["required"],
                }
                for p in signature["parameters"]
            ],
            # Python rebuilds typed results at the SDK boundary. The runtime has no
            # separate JSON Schema check for those results.
            "result": True,
            "contract": signature,
            "tag": signature["tag"],
            "hidden": value["hidden"],
        }
        if activity := value.get("activity"):
            row["activity"] = activity
        if (detachable := value.get("detachable")) is not None:
            row["detachable"] = detachable
        return row

    def rows(
        field: _Table | Literal["op_hooks", "grants"],
        *callback_keys: str,
        key: str | None = None,
    ) -> list[AuthorValue]:
        result: list[AuthorValue] = []
        for index, value in enumerate(spec[field]):
            site = value[key] if key else index
            result.append(
                {
                    k if k not in {"fn", "run"} else "handler": seal(v, field, site, k)
                    if k in callback_keys
                    else v
                    for k, v in value.items()
                    if k != "marker" and v is not None
                }
            )
        return result

    result: ExtensionDeclaration = {
        "contract_version": 2,
        "runtime": "python",
        "implementations": {"python": "extension.py"},
        "name": spec["name"],
        "description": spec["description"],
        "tools": [],
    }
    for key in ("version", "alias"):
        if (text := spec[key]) is not None:
            result[key] = text
    if spec["kind"] is not None:
        result["category"] = spec["kind"]
    for value in spec["symbols"]:
        if value["marker"] == "namespace":
            group = value["name"]
            result.setdefault("groups", []).append(
                {
                    "namespace": group,
                    "methods": [tool(method, group) for method in value["methods"]],
                }
            )
        else:
            result["tools"].append(tool(value))

    for canonical, old in (("activation", "activation"), ("context", "ctx")):
        if spec[old] is not None:
            result[canonical] = {"handler": seal(spec[old], canonical)}
    if spec["prompt"] is not None:
        result["prompt"] = spec["prompt"]
    if spec["prompt_audience"] != "all":
        result["prompt_audience"] = spec["prompt_audience"]

    if spec["op_hooks"]:
        result["hooks"] = [
            cast("_types.ExtensionHook", {"id": f"hook_{i}", **value})
            for i, value in enumerate(rows("op_hooks", "fn"))
        ]
    tables: tuple[tuple[_Table, tuple[str, ...], str | None], ...] = (
        ("slash_commands", ("run",), "name"),
        ("keybindings", ("run",), "key"),
        ("settings", ("on_change", "read", "write"), "id"),
        ("network_filters", ("fn",), None),
        ("automations", ("run",), "key"),
    )
    for field, keys, key in tables:
        if spec[field]:
            result[field] = rows(field, *keys, key=key)
    if spec["providers"]:
        result["providers"] = [
            cast(
                "_types.ExtensionProvider",
                {
                    **{k: value[k] for k in _PROVIDER_FIELDS if value[k] is not None},
                    "callbacks": {
                        k: seal(fn, "provider", value["id"], k)
                        for k, fn in value.items()
                        if k != "marker"
                        and k not in _PROVIDER_FIELDS
                        and fn is not None
                    },
                },
            )
            for value in spec["providers"]
        ]
    for placement, value in (
        ("session", spec["session_app"]),
        ("global", spec["global_app"]),
    ):
        if value:
            app = {
                **{k: v for k, v in value.items() if k not in {"marker", "open"}},
                "placement": placement,
                "handler": value["open"],
            }
            result.setdefault("apps", []).append(cast("_types.ExtensionApp", app))
    permissions: _types.ExtensionPermissions = {}
    if spec["grants"]:
        permissions["files"] = [
            cast("_types.ExtensionGrant", dict(value, path=fspath(value["path"])))
            for value in rows("grants")
        ]
    if spec["env"]:
        permissions["env"] = list(dict.fromkeys(spec["env"]))
    if spec["executables"]:
        permissions["executables"] = dict(spec["executables"])
    if permissions:
        result["permissions"] = permissions
    return encode_declaration(result), callbacks
