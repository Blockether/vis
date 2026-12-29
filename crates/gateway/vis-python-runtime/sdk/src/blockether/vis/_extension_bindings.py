"""Bind a validated package descriptor without deriving metadata from its code."""

from __future__ import annotations

import json
from collections.abc import Callable, Mapping, Sequence
from contextvars import ContextVar
from functools import cached_property, wraps
from hashlib import sha256
from inspect import (
    Parameter,
    Signature,
    _ParameterKind,
    getattr_static,
    iscoroutinefunction,
    isfunction,
    unwrap,
)
from keyword import iskeyword
from pathlib import PurePosixPath
from typing import TYPE_CHECKING, TypeAlias, cast

from ._activity_runtime import activity_call
from ._symbols import (
    _call_arguments,
    _contract_type_source,
    _default_source,
    _inert_signature,
    _require_sync,
    _SignatureSource,
)
from ._wire import (
    AuthorValue,
    FrozenObject,
    Namespace,
    OpenObject,
    apply,
    freeze,
    to_wire,
)
from .activity import Activity

if TYPE_CHECKING:
    from . import _types_generated as _types
    from ._extension_contract import Callbacks
    from ._symbols import _CatalogSpec, _CatalogSymbol, _MethodEntry
    from ._wire import JSONValue
_Site = tuple[str, str, str]
_Arguments: TypeAlias = dict[str, AuthorValue]
_Keywords: TypeAlias = "Callable[[Sequence[object], _Arguments], _Arguments]"
current: ContextVar[PackageBindings | None] = ContextVar(
    "vis.package_bindings", default=None
)
_ANY: _types.SymbolType = {"kind": "any", "name": "Any"}
_SCALARS = {"boolean": "bool", "integer": "int", "number": "float", "string": "str"}


def _type(shape: object, defs: Mapping[str, JSONValue]) -> _types.SymbolType:
    """Project JSON Schema into the types shown by Catalog and help."""
    remaining = 512

    def project(shape: object, seen: frozenset[str], depth: int) -> _types.SymbolType:
        nonlocal remaining
        remaining -= 1
        if not isinstance(shape, Mapping) or remaining < 0 or depth > 12:
            return _ANY.copy()

        def child(value: object) -> _types.SymbolType:
            return project(value, seen, depth + 1)

        ref = shape.get("$ref")
        if isinstance(ref, str) and ref.startswith("#/$defs/"):
            name = ref.removeprefix("#/$defs/").replace("~1", "/").replace("~0", "~")
            target = defs.get(name)
            if ref in seen:
                return {"kind": "reference", "name": name}
            if target is not None:
                return project(target, seen | {ref}, depth + 1)
        kind = shape.get("type")
        variants = shape.get("anyOf", shape.get("oneOf"))
        result: _types.SymbolType
        if isinstance(variants, (list, tuple)) and len(variants) >= 2:
            result = {
                "kind": "union",
                "name": "Union",
                "arguments": [child(item) for item in variants[:32]],
            }
        elif isinstance(kind, (list, tuple)):
            result = {
                "kind": "union",
                "name": "Union",
                "arguments": [child({"type": item}) for item in kind],
            }
        elif isinstance(kind, str) and kind in _SCALARS:
            result = {"kind": "scalar", "name": _SCALARS[kind]}
        elif kind == "null":
            result = {"kind": "null", "name": "None"}
        elif kind == "array":
            result = {
                "kind": "generic",
                "name": "list",
                "arguments": [child(shape.get("items"))],
            }
        elif kind == "object":
            props = shape.get("properties")
            title = shape.get("title")
            if isinstance(title, str) and title.strip() and isinstance(props, Mapping):
                required = shape.get("required", ())
                result = {
                    "kind": "record",
                    "name": title,
                    "fields": [
                        {
                            "name": key,
                            "type": child(value),
                            "required": key in required,
                            "has_default": isinstance(value, Mapping)
                            and "default" in value,
                            "default_is_none": isinstance(value, Mapping)
                            and "default" in value
                            and value["default"] is None,
                        }
                        for key, value in list(props.items())[:128]
                    ],
                }
                sequence = shape.get("x-vis-sequence-field")
                if isinstance(sequence, str) and sequence in props:
                    result["sequence_field"] = sequence
            else:
                result = {
                    "kind": "generic",
                    "name": "dict",
                    "arguments": [{"kind": "scalar", "name": "str"}, _ANY.copy()],
                }
        else:
            result = _ANY.copy()
        if "description" in shape:
            result["description"] = shape["description"]
        return result

    return project(shape, frozenset(), 0)


def _contract(
    row: _types.ExtensionTool, name: str, defs: Mapping[str, JSONValue]
) -> _types.SymbolCallable:
    """Use canonical rows for the symbol shape and signature."""
    parameters: list[_types.SymbolParameter] = []
    signature: list[Parameter] = []
    for p in _ordered_parameters(row["parameters"]):
        key, required = p["name"], p["required"]
        if not key.isidentifier() or iskeyword(key):
            raise ValueError(f"Tool {name!r}: invalid Python parameter {key!r}")
        if required == ("default" in p):
            raise ValueError(
                f"Tool {name!r}: parameter {key!r} must have a default only if optional"
            )
        default = _default_source(p.get("default")) if not required else None
        if not required and default is None:
            raise ValueError(f"Tool {name!r}: unsupported default for {key!r}")
        kind = _parameter_kind(p)
        value_type = _type({"type": p["type"]}, defs)
        if "doc" in p:
            value_type["description"] = p["doc"]
        parameters.append(
            {
                "name": key,
                "type": value_type,
                "kind": cast("_types.CommonParameterKind", kind.name.lower()),
                "required": required,
                "has_default": not required,
                "default_is_none": default == "None",
                "default_source": default,
            }
        )
        signature.append(
            Parameter(
                key,
                kind,
                default=Parameter.empty if required else _SignatureSource(default),
                annotation=_SignatureSource(_contract_type_source(value_type)),
            )
        )
    returns = _type(row["result"], defs)
    try:
        text = str(
            Signature(
                signature,
                return_annotation=_SignatureSource(_contract_type_source(returns)),
            )
        )
    except ValueError as error:
        raise ValueError(f"Tool {name!r}: {error}") from None
    return {
        "version": 1,
        "name": name,
        "tag": row.get("tag", "observation"),
        "description": row["doc"],
        "signature": text,
        "parameters": parameters,
        "returns": returns,
    }


def _id(site: _Site) -> str:
    kind, target, _ = site
    if kind == "tool":
        return f"tool:{target}"
    return "bind_" + sha256(json.dumps(site).encode()).hexdigest()


def _json_default_matches(
    actual: AuthorValue, expected: JSONValue, *, is_number: bool = False
) -> bool:
    if type(expected) is list:
        return (
            type(actual) in (list, tuple)
            and len(actual) == len(expected)
            and all(
                _json_default_matches(a, b)
                for a, b in zip(actual, expected, strict=True)
            )
        )
    if is_number and type(actual) in (int, float) and type(expected) in (int, float):
        return actual == expected
    if type(expected) is dict:
        return (
            type(actual) is dict
            and all(type(key) is str for key in actual)
            and actual.keys() == expected.keys()
            and all(_json_default_matches(actual[k], v) for k, v in expected.items())
        )
    return type(actual) is type(expected) and actual == expected


def _ordered_parameters(
    rows: list[_types.ExtensionParameter],
) -> list[_types.ExtensionParameter]:
    """Keep declaration order within the required and optional parts."""
    return sorted(rows, key=lambda row: not row["required"])


def _parameter_kind(row: _types.ExtensionParameter) -> _ParameterKind:
    return (
        Parameter.KEYWORD_ONLY
        if not row["required"]
        else Parameter.POSITIONAL_OR_KEYWORD
    )


def _check_signature(
    name: str,
    fn: Callable[..., object],
    rows: list[_types.ExtensionParameter],
    aliases: Mapping[str, str],
) -> None:
    try:
        actual = tuple(_inert_signature(fn).parameters.values())
    except (TypeError, ValueError) as error:
        raise TypeError(
            f"Tool {name!r}: cannot inspect its signature: {error}"
        ) from None
    for item in actual:
        if item.name in aliases:
            raise TypeError(
                f"Tool {name!r}: parameter {item.name!r} is an alias for "
                f"{aliases[item.name]!r}; remove it; the SDK maps the alias"
            )
    if len(actual) != len(rows):
        raise TypeError(
            f"Tool {name!r}: signature does not match the declared parameter count"
        )
    for item, row in zip(actual, _ordered_parameters(rows), strict=True):
        expected = _parameter_kind(row)
        if item.kind not in {expected, Parameter.POSITIONAL_OR_KEYWORD}:
            kind = expected.name.lower().replace("_", "-")
            raise TypeError(f"Tool {name!r}: parameter {item.name!r} must be {kind}")
        if item.name != row["name"]:
            raise TypeError(
                f"Tool {name!r}: expected parameter {row['name']!r}, found {item.name!r}"
            )
        if (item.default is Parameter.empty) != row["required"]:
            raise TypeError(f"Tool {name!r}: requiredness differs for {item.name!r}")
        types = row["type"]
        if not row["required"] and not _json_default_matches(
            item.default,
            row.get("default"),
            is_number=(
                types == "number" if isinstance(types, str) else "number" in types
            ),
        ):
            raise TypeError(f"Tool {name!r}: default differs for {item.name!r}")


def _aliases(name: str, rows: list[_types.ExtensionParameter]) -> dict[str, str]:
    aliases: dict[str, str] = {}
    canonical = {row["name"] for row in rows}
    for row in rows:
        for alias in row.get("aliases", ()):
            if alias in canonical or alias in aliases:
                raise ValueError(
                    f"Tool {name!r}: duplicate parameter or alias {alias!r}"
                )
            aliases[alias] = row["name"]
    return aliases


def _alias_keywords(
    name: str, rows: list[_types.ExtensionParameter], aliases: Mapping[str, str]
) -> _Keywords:
    """Use canonical names before inspecting or invoking the handler."""
    positions = {
        row["name"]: i for i, row in enumerate(r for r in rows if r["required"])
    }

    def keywords(args: Sequence[object], kwargs: _Arguments) -> _Arguments:
        if aliases.keys().isdisjoint(kwargs):
            return kwargs
        result = dict(kwargs)
        for alias, canonical in aliases.items():
            if alias not in kwargs:
                continue
            if canonical in result or positions.get(canonical, len(args)) < len(args):
                raise TypeError(
                    f"Tool {name!r}: alias {alias!r} and another value both supply "
                    f"parameter {canonical!r}"
                )
            result[canonical] = result.pop(alias)
        return result

    return keywords


def _wrap_aliases(
    fn: Callable[..., object], keywords: _Keywords
) -> Callable[..., object]:
    """Use the alias checks also when Python calls the binding without a host."""

    if iscoroutinefunction(fn):

        @wraps(fn)
        async def acall(*args: object, **kwargs: object) -> object:
            return await fn(*args, **keywords(args, kwargs))

        return acall

    @wraps(fn)
    def call(*args: object, **kwargs: object) -> object:
        return fn(*args, **keywords(args, kwargs))

    return call


def _member(obj: object, path: str) -> tuple[AuthorValue, Callable[..., object]]:
    """Resolve only the named path and bind only standard method descriptors."""
    value: AuthorValue = obj
    for part in path.split("."):
        if not part.isidentifier() or part.startswith("_"):
            raise AttributeError(path)
        owner = type(value)
        raw = getattr_static(value, part)
        cls_value = getattr_static(owner, part, None)
        if isinstance(raw, (staticmethod, classmethod)):
            value = raw.__get__(value, owner)
        elif isfunction(raw) and cls_value is raw:
            try:
                own = object.__getattribute__(value, "__dict__")
            except AttributeError:
                own = {}
            value = raw if part in own else raw.__get__(value, owner)
        elif getattr_static(type(raw), "__get__", None) is not None:
            raise AttributeError(path)
        else:
            value = raw
    return value, getattr(value, "__func__", value)


def tool_arguments(
    target: str, rows: list[_types.ExtensionParameter], arguments: _Arguments
) -> tuple[list[AuthorValue], _Arguments]:
    """Split canonical wire arguments into required positions and optional keywords."""
    if not isinstance(arguments, dict):
        raise TypeError(f"Tool {target!r}: give an object of arguments")
    unknown = arguments.keys() - {row["name"] for row in rows}
    if unknown:
        raise TypeError(f"Tool {target!r}: unknown parameter {min(unknown)!r}")
    args: list[AuthorValue] = []
    kwargs: _Arguments = {}
    for row in rows:
        key = row["name"]
        if row.get("required"):
            if key not in arguments:
                raise TypeError(f"Tool {target!r}: missing required parameter {key!r}")
            args.append(arguments[key])
        elif key in arguments:
            kwargs[key] = arguments[key]
    return args, kwargs


class PackageBindings:
    """One frozen descriptor and the callbacks supplied by one entry module."""

    def __init__(self, declaration: _types.Extension) -> None:
        implementation = declaration.get("implementations", {}).get("python", "")
        entry = PurePosixPath(implementation if isinstance(implementation, str) else "")
        if (
            declaration.get("contract_version") != 2
            or entry.is_absolute()
            or ".." in entry.parts
            or "#" in implementation
            or entry.suffix != ".py"
        ):
            raise ValueError(
                "A Python binding needs a version 2 descriptor with a Python entry"
            )
        self.declaration = cast("FrozenObject", freeze(declaration))
        self._finished = False
        self.grants: list[_types.ExtensionGrant] = []
        self.slots: dict[_Site, str] = {}
        self.targets: dict[str, str] = {}
        self.tools: dict[_Site, _types.ExtensionTool] = {}
        self.callbacks: Callbacks = {}
        self.keyword_maps: dict[str, _Keywords] = {}
        self.app_hooks: Callbacks = {}
        self.exposed: Namespace = {}

    @cached_property
    def normalized(self) -> _types.Extension:
        """Project the descriptor on first use by an SDK extension."""
        return self._normalize(cast("_types.Extension", to_wire(self.declaration)))

    def add_grant(self, grant: _types.ExtensionGrant) -> None:
        if self._finished:
            raise RuntimeError("Call Extension.grant during package bind")
        self.grants.append(grant)

    def _normalize(self, data: _types.Extension) -> _types.Extension:
        tables = cast("OpenObject", data)
        defs = data.get("$defs", {})
        data["runtime"] = "python"
        data.setdefault("alias", data["name"].removeprefix("vis-").replace("-", "_"))

        def rewrite(
            row: OpenObject,
            field: str,
            kind: str,
            name: str,
            target: str,
            *,
            app: bool = False,
        ) -> None:
            handler = row.get(field)
            if handler is None:
                return
            site = (kind, name, field)
            if site in self.slots:
                raise ValueError(f"Duplicate Python slot {kind} {name!r} ({field})")
            self.slots[site] = handler
            cid = _id(site)
            self.targets[cid] = target
            row[field] = ("vis-json:" if app else "") + cid

        def tool(row: _types.ExtensionTool, group: str | None = None) -> None:
            name = row["id"] if group is None else f"{group}.{row['id']}"
            row.setdefault("tag", "observation")
            row["contract"] = _contract(row, name, defs)
            if aliases := _aliases(name, row["parameters"]):
                self.keyword_maps[_id(("tool", name, "handler"))] = _alias_keywords(
                    name, row["parameters"], aliases
                )
            site = ("tool", name, "handler")
            self.slots[site] = row["id"]
            self.tools[site] = row
            self.targets[_id(site)] = name

        for row in data["tools"]:
            tool(row)
        for group in data.get("groups", []):
            for row in group["methods"]:
                tool(row, group["namespace"])
        for kind in ("activation", "context", "prompt"):
            if isinstance(tables.get(kind), dict):
                rewrite(tables[kind], "handler", kind, kind, kind)
        for field, kind, key in (
            ("hooks", "hook", "id"),
            ("slash_commands", "slash", "name"),
            ("keybindings", "keybinding", "key"),
            ("automations", "automation", "key"),
            ("apps", "app", "key"),
            ("app_actions", "app_action", "id"),
            ("network_filters", "network_filter", "id"),
        ):
            for index, row in enumerate(tables.get(field, [])):
                name = row.get(key, row.get("handler", ""))
                target = f"{field}/{index if kind == 'network_filter' else name}"
                rewrite(
                    row,
                    "handler",
                    kind,
                    name,
                    target,
                    app=kind in {"app", "app_action"},
                )
        for row in tables.get("settings", []):
            if "validate_fn" in row:
                raise ValueError(
                    f"Setting {row['id']!r}: Python does not support validate_fn"
                )
            for slot in ("on_change", "read", "write"):
                rewrite(row, slot, "setting", row["id"], f"settings/{row['id']}/{slot}")
        for row in tables.get("providers", []):
            for slot in row.get("callbacks", {}):
                rewrite(
                    row["callbacks"],
                    slot,
                    "provider",
                    row["id"],
                    f"providers/{row['id']}/{slot}",
                )
        return data

    def bind(
        self,
        kind: str,
        fn: Callable[..., object],
        *,
        name: str | None = None,
        slot: str = "handler",
        activity: Activity | None = None,
    ) -> None:
        _ = self.normalized
        label = name if name is not None else getattr(fn, "__name__", "<callback>")
        if name is not None and (kind, name, slot) in self.slots:
            sites = [(kind, name, slot)]
        else:
            sites = [
                site
                for site, handler in self.slots.items()
                if site[0] == kind and site[2] == slot and handler == label
            ]
        if len(sites) != 1:
            issue = "Unknown" if not sites else "Ambiguous"
            raise ValueError(f"{issue} Python binding for {kind} {label!r} ({slot})")
        self._bind(sites[0], fn, activity)

    def _bind(
        self, site: _Site, fn: Callable[..., object], activity: Activity | None
    ) -> None:
        cid = _id(site)
        kind, name, slot = site
        if cid in self.callbacks:
            raise ValueError(f"Duplicate Python binding for {kind} {name!r} ({slot})")
        if not callable(fn):
            raise TypeError(
                f"Python binding for {kind} {name!r} ({slot}) must be callable"
            )
        if kind == "setting" and slot == "read":
            _require_sync(fn, f"Python setting {name!r} read")
        if kind in {"app", "app_action"}:
            _require_sync(fn, f"Python {kind} {name!r}")
            self.app_hooks["vis-json:" + cid] = fn
        if row := self.tools.get(site):
            rows = row["parameters"]
            _check_signature(name, fn, rows, _aliases(name, rows))
            if activity is not None and activity.render is not None:
                fn = activity_call(
                    fn,
                    apply(
                        Activity, {**row.get("activity", {}), "render": activity.render}
                    ),
                )
        if keywords := self.keyword_maps.get(cid):
            fn = _wrap_aliases(fn, keywords)
        self.callbacks[cid] = fn

    def expose(self, name: str, obj: object) -> None:
        if not any(
            group["namespace"] == name for group in self.declaration.get("groups", ())
        ):
            raise ValueError(f"Unknown Python tool group {name!r}")
        if name in self.exposed:
            raise ValueError(f"Duplicate Python tool group {name!r}")
        self.exposed[name] = obj

    def finish(self, methods: Mapping[int, _MethodEntry]) -> None:
        if self._finished:
            return
        used = set()
        for group in self.normalized.get("groups", ()):
            name = group["namespace"]
            if name not in self.exposed:
                continue
            for row in group["methods"]:
                site = ("tool", f"{name}.{row['id']}", "handler")
                path = self.slots[site]
                try:
                    fn, raw = _member(self.exposed[name], path)
                except AttributeError:
                    raise ValueError(
                        f"Missing Python binding for tool {site[1]!r}: no method {path!r}"
                    ) from None
                found = unwrap(raw, stop=lambda cb: id(cb) in methods)
                metadata = methods.get(id(found))
                if metadata is not None:
                    used.add(id(found))
                self._bind(site, fn, metadata[3] if metadata else None)
        for key in methods.keys() - used:
            fn = methods[key][0]
            raise ValueError(f"Unknown Python binding for method {fn.__qualname__!r}")
        missing = [
            f"{kind} {name!r} ({slot})"
            for kind, name, slot in self.tools
            if _id((kind, name, slot)) not in self.callbacks
        ]
        if missing:
            raise ValueError("Missing Python binding for " + ", ".join(missing))
        self._finished = True

    def tool_targets(self) -> list[str]:
        """List the declared IDs of the bound tools."""
        return [
            self.targets[_id(site)]
            for site in self.tools
            if _id(site) in self.callbacks
        ]

    def invoke_tool(self, target: str, arguments: _Arguments) -> AuthorValue:
        """Call a tool with one object of canonical names, without filling defaults."""
        site = ("tool", target, "handler")
        rows = self.tools[site]["parameters"]
        args, kwargs = tool_arguments(target, rows, arguments)
        fn = self.callbacks[_id(site)]
        positional, named = _call_arguments(fn, args, kwargs)
        return fn(*positional, **named)

    def tool_specs(self) -> tuple[_CatalogSpec, ...]:
        def symbol(row: _types.ExtensionTool) -> _CatalogSymbol:
            return {
                "name": row["id"],
                "marker": "symbol",
                "doc": row["doc"],
                "hidden": row.get("hidden", False),
                "contract": cast("_types.SymbolCallable", row.get("contract")),
            }

        return (
            *(symbol(row) for row in self.normalized["tools"]),
            *(
                {
                    "marker": "namespace",
                    "name": group["namespace"],
                    "methods": [symbol(row) for row in group["methods"]],
                }
                for group in self.normalized.get("groups", [])
            ),
        )
