"""Project a compiled Python extension to the shared JSON declaration."""

from __future__ import annotations

import json
from hashlib import sha256
from os import fspath
from typing import Any

from ._records import encode_declaration

_PROVIDER_FIELDS = ("id", "label", "preset", "is_managed")
_SCALAR_TYPES = {
    "bool": "boolean",
    "int": "integer",
    "float": "number",
    "str": "string",
}
_JSON_TYPES = ["null", "boolean", "integer", "number", "string", "array", "object"]


def _type_summary(spec: dict[str, Any]) -> str | list[str]:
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
        types = []
        for item in spec["arguments"]:
            found = _type_summary(item)
            types.extend([found] if isinstance(found, str) else found)
        types = list(dict.fromkeys(types))
        return types[0] if len(types) == 1 else types
    return list(_JSON_TYPES)


def project(spec: dict[str, Any]) -> tuple[dict[str, Any], dict[str, Any]]:
    """Return JSON rows and a private table of callbacks by stable ID."""
    callbacks: dict[str, Any] = {}

    def seal(callback: Any, *site: Any) -> str:
        cid = "py_" + sha256(json.dumps(site).encode()).hexdigest()
        callbacks[cid] = callback
        return cid

    def tool(value: dict[str, Any], group: str | None = None) -> dict[str, Any]:
        name, signature = value["name"], value["contract"]
        target = name if group is None else f"{group}.{name}"
        callbacks[f"tool:{target}"] = value["fn"]
        return {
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
            **{
                k: value[k]
                for k in ("tag", "hidden", "activity", "detachable")
                if value.get(k) is not None
            },
        }

    def rows(
        field: str, *callback_keys: str, key: str | None = None
    ) -> list[dict[str, Any]]:
        result = []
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

    result: dict[str, Any] = {
        "contract_version": 2,
        "runtime": "python",
        "implementations": {"python": "extension.py"},
        "name": spec["name"],
        "description": spec["description"],
        "tools": [],
    }
    for key in ("version", "alias"):
        if spec[key] is not None:
            result[key] = spec[key]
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
    if isinstance(prompt := spec["prompt"], str):
        result["prompt"] = prompt
        if spec["prompt_audience"] != "all":
            result["prompt_audience"] = spec["prompt_audience"]
    elif prompt is not None:
        result["prompt"] = {
            "handler": seal(prompt, "prompt"),
            "audience": spec["prompt_audience"],
        }

    if spec["op_hooks"]:
        result["hooks"] = [
            {"id": f"hook_{i}", **value}
            for i, value in enumerate(rows("op_hooks", "fn"))
        ]
    for field, keys, key in (
        ("slash_commands", ("run",), "name"),
        ("keybindings", ("run",), "key"),
        ("settings", ("on_change", "read", "write"), "id"),
        ("network_filters", ("fn",), None),
        ("automations", ("run",), "key"),
    ):
        if spec[field]:
            result[field] = rows(field, *keys, key=key)
    if spec["providers"]:
        result["providers"] = [
            {
                **{k: value[k] for k in _PROVIDER_FIELDS if value[k] is not None},
                "callbacks": {
                    k: seal(fn, "provider", value["id"], k)
                    for k, fn in value.items()
                    if k != "marker" and k not in _PROVIDER_FIELDS and fn is not None
                },
            }
            for value in spec["providers"]
        ]
    for placement in ("session", "global"):
        if value := spec[f"{placement}_app"]:
            result.setdefault("apps", []).append(
                {
                    **{k: v for k, v in value.items() if k not in {"marker", "open"}},
                    "placement": placement,
                    "handler": value["open"],
                }
            )
    permissions: dict[str, Any] = {}
    if spec["grants"]:
        permissions["files"] = [
            dict(value, path=fspath(value["path"])) for value in rows("grants")
        ]
    if spec["env"]:
        permissions["env"] = list(dict.fromkeys(spec["env"]))
    if spec["executables"]:
        permissions["executables"] = dict(spec["executables"])
    if permissions:
        result["permissions"] = permissions
    return encode_declaration(result), callbacks
