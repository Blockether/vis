"""Local operations for generated declaration builders."""

from __future__ import annotations

import base64
import re
from collections.abc import Callable, Mapping, Sequence
from functools import cache
from os import PathLike
from pathlib import Path
from typing import Any, Never

import blockether.vis as _vis
from blockether.vis import _contracts
from blockether.vis._ui_types import CanvasValue


def _source_rule(rule: str) -> dict[str, Any]:
    return _contracts.definition("view", rule)["x-vis-source"]


def _source_bytes(rule: str, source: object) -> bytes:
    options = _source_rule(rule)
    limit = _contracts.rule("view", rule, "properties", "data", "maxLength") // 4 * 3
    if isinstance(source, (bytes, bytearray, memoryview)):
        data = bytes(source)
    elif isinstance(source, (str, PathLike)):
        path = Path(source)
        size = path.stat().st_size
        if size > limit:
            display = str(path if options.get("normalize_path") else source)
            raise ValueError(
                options["file_limit"].format(path=repr(display), size=size, limit=limit)
            )
        data = path.read_bytes()
    else:
        raise TypeError(options["input_type"])
    if len(data) > limit:
        raise ValueError(options["bytes_limit"].format(size=len(data), limit=limit))
    return data


def _media_fault(code: str, **fields: object) -> ValueError:
    return ValueError(
        _contracts.schema("view")["x-vis-media-errors"][code].format(**fields)
    )


def probe_media(rule: str, data: Any) -> str | None:
    """Find a media type from no more than the probe length."""
    sample = bytes(data[: _source_rule(rule)["probe_bytes"]])
    return _contracts.picture_type(sample)


def _source_plan(
    name: str, inputs: dict[str, Any], operations: dict[str, Callable[..., Any]]
) -> Any:
    """Read an ordered plan from the view contract."""

    def value(term: Any, fields: dict[str, Any]) -> Any:
        if isinstance(term, str) and term.startswith("$"):
            return fields[term[1:]]
        if isinstance(term, dict):
            return {
                key: field
                for key, expression in term.items()
                if (field := value(expression, fields)) is not None
            }
        if isinstance(term, list):
            op, *args = term
            if op == "if":
                return value(args[1] if value(args[0], fields) else args[2], fields)
            if op == "plan":
                return run(args, fields.copy())
            if op == "present":
                return value(args[0], fields) is not None
            return operations[op](*(value(arg, fields) for arg in args))
        return term

    def run(rows: list[Any], fields: dict[str, Any]) -> Any:
        result = None
        for key, expression in rows:
            result = value(expression, fields)
            if key:
                fields[key] = result
        return result

    return run(_contracts.schema("view")["x-vis-source-plans"][name], inputs)


def _kind(media_type: str | None) -> str | None:
    return media_type.split("/", 1)[0] if media_type is not None else None


def _matches(rule: str, types: list[str], data: bytes, kind: str | None) -> list[str]:
    groups = [kind] if kind is not None else dict.fromkeys(map(_kind, types))
    return [
        found
        for group in groups
        if (
            found := next(
                (
                    t
                    for t in types
                    if _kind(t) == group and _contracts.matches_magic(data, t, rule)
                ),
                None,
            )
        )
        is not None
    ]


def source_fields(
    rule: str, source: object, kind: str | None = None, media_type: str | None = None
) -> dict[str, Any]:
    """Resolve one source to wire fields, with the checks of its media rule."""
    options = _source_rule(rule)
    types = _contracts.rule("view", rule, "properties", "media_type", "enum")

    def fault(code: str, fields: dict[str, Any] | None = None) -> Never:
        raise _media_fault(
            code, rule=options["error_name"], types=", ".join(types), **(fields or {})
        )

    return _source_plan(
        rule,
        {"requested": media_type, "kind": kind},
        {
            "read": lambda: _source_bytes(rule, source),
            "url": lambda: (
                source
                if isinstance(source, str) and re.match(options["url_pattern"], source)
                else None
            ),
            "valid_type": lambda requested: requested is None or requested in types,
            "kind": _kind,
            "magic": lambda data, requested: _contracts.matches_magic(
                data, requested, rule
            ),
            "matches": lambda data, group: _matches(rule, types, data, group),
            "compatible": lambda given, found: given is None or given == found,
            "first": lambda matches: next(iter(matches), None),
            "many": lambda matches: len(matches) > 1,
            "join": lambda sep, matches: sep.join(matches),
            "fault": fault,
            "base64": _base64,
            "picture": _contracts.read_picture,
        },
    )


def _base64(data: bytes) -> str:
    return base64.b64encode(data).decode("ascii")


@cache
def _text_rule(component: str, field: str) -> dict[str, Any]:
    found = _contracts.component_variant(component)
    if found is None:
        raise LookupError(component)
    return found[1]["properties"][field]


def check_text(component: str, field: str, value: object) -> None:
    """Check a required nonblank text field of a node."""
    rule = _text_rule(component, field)
    if (
        not isinstance(value, str)
        or not value.strip()
        or not rule["minLength"] <= len(value) <= rule["maxLength"]
    ):
        raise ValueError(
            rule["x-vis-source-text"].format(
                min=rule["minLength"], max=rule["maxLength"]
            )
        )


def add_comparison(
    fields: dict[str, Any],
    rule: str,
    field: str,
    source: object,
    kind_field: str | None = None,
) -> None:
    """Add the comparison source, using the same kind as the main source."""
    if source is not None:
        if isinstance(source, Mapping) and _source_rule(rule).get("read_size"):
            fields[field] = _contracts.read_picture(dict(source))
        else:
            kind = fields.get(kind_field) if kind_field is not None else None
            comparison = source_fields(rule, source, kind)
            if kind_field is not None:
                comparison.pop(kind_field, None)
            fields[field] = comparison


def checked_value(
    kind: str, shape: str, fields: dict[str, Any], optional: list[str]
) -> CanvasValue:
    """Check the wire fields before marking the value as checked."""
    wire = {
        key: value
        for key, value in fields.items()
        if value is not None or key not in optional
    }
    return CanvasValue(kind, _contracts.validate("view", shape, wire))


def _field_fault(shape: str, code: str, **fields: object) -> str:
    return _contracts.schema("view")["x-vis-declaration-errors"][shape][code].format(
        **fields
    )


def _arrow_items(
    sources: list[Any], key: str, invalid: Callable[[int], Never]
) -> list[dict[str, Any]]:
    items = []
    for index, source in enumerate(sources):
        if isinstance(source, str):
            items.append({key: source})
        elif isinstance(source, Mapping):
            items.append(source if isinstance(source, dict) else dict(source))
        else:
            invalid(index)
    return items


def _last_by_text_key(items: list[dict[str, Any]], key: str) -> list[dict[str, Any]]:
    if all(isinstance(item.get(key), str) for item in items):
        return list(
            {_contracts.trim_live_id(item[key]): item for item in items}.values()
        )
    return items


def expand_edges(
    spec: Mapping[str, Any],
    sources: Any,
    argument: str,
    edges: str,
    source_key: str,
    shape: str,
) -> dict[str, Any]:
    """Allow one source or many; keep the last arrow for each source ID."""
    fields = dict(spec)
    if sources is None:
        return fields

    def fault(code: str, values: dict[str, Any]) -> Never:
        raise ValueError(_field_fault(shape, code, **values))

    def invalid(index: int) -> Never:
        raise TypeError(_field_fault(shape, "item", argument=argument, index=index))

    fields[edges] = (
        _source_plan(
            "arrows",
            {
                "sources": sources,
                "explicit": fields.get(edges),
                "argument": argument,
                "field": edges,
                "key": source_key,
            },
            {
                "type": lambda value, *kinds: any(
                    isinstance(value, {"string": str, "object": Mapping}[kind])
                    for kind in kinds
                ),
                "one": lambda value: [value],
                "collection": lambda value, name: _vis.ui._canvas_list(
                    value, name, _field_fault(shape, "collection", argument=name)
                ),
                "items": lambda values, key, _: _arrow_items(values, key, invalid),
                "last_by_text_key": _last_by_text_key,
                "fault": fault,
            },
        )
        or None
    )
    return fields


def checked_item(
    kind: str,
    item_id: object,
    fields: dict[str, Any],
    text: dict[str, object],
    picture_key: str,
    edge_key: str,
    source_key: str,
    container: str,
    collection: str,
) -> CanvasValue:
    """Check the item in its container; do not check unchanged child data again."""
    # The check marker belongs to the original value, not its plain dict copy.
    picture = fields.get(picture_key)
    checked = CanvasValue.checked(picture, "picture")
    if isinstance(picture, Mapping):
        fields[picture_key] = dict(picture)
    item = _vis.ui._live_item(
        item_id, dict(fields, **{key: str(value) for key, value in text.items()})
    )
    declaration = dict(item)
    if checked:
        declaration.pop(picture_key)
    edges = item.get(edge_key)
    if isinstance(edges, (list, tuple)):
        declaration[edge_key] = [
            {source_key: edge[source_key]}
            if CanvasValue.checked(edge, "edge")
            else edge
            for edge in edges
        ]
    _vis.ui._check_canvas_node(
        _vis.ui._live_node(container, item_id, {collection: [declaration]})
    )
    return CanvasValue(kind, item)


def prepend_nodes(
    request: dict[str, Any], values: Any, nodes: str, ids: str, shape: str
) -> None:
    """Prepend nodes with IDs to the body and store their IDs in order."""
    if values is None:
        return
    values = list(values)
    for index, node in enumerate(values):
        if isinstance(node, dict) and "id" not in node:
            filled = _contracts.fill_live_node(node)
            if "id" in filled:
                values[index] = dict(node, id=filled["id"])
    if not all(isinstance(node, dict) and node.get("id") for node in values):
        raise ValueError(_field_fault(shape, "header"))
    request[nodes] = values + request[nodes]
    request[ids] = [str(node["id"]) for node in values]


def put_enum(
    request: dict[str, Any], field: str, value: Any, enum: str, shape: str
) -> None:
    """Check an optional enumeration field before adding it."""
    if value is not None:
        values = _contracts.definition("view", enum)["enum"]
        if value not in values:
            raise ValueError(
                _field_fault(shape, "enum", field=field, values=", ".join(values))
            )
        request[field] = value


def checked_mapping(field: str, value: Any, shape: str) -> dict[str, Any]:
    """Copy a closed map with optional Boolean or enumeration properties."""
    rules = _contracts.definition("view", shape)["properties"]
    if not isinstance(value, dict) or set(value) - set(rules):
        raise TypeError(
            _field_fault(shape, "shape", field=field, keys=" and ".join(sorted(rules)))
        )
    for key, rule in rules.items():
        if key not in value:
            continue
        if rule.get("type") == "boolean" and not isinstance(value[key], bool):
            raise TypeError(_field_fault(shape, "boolean", field=field, key=key))
        if "enum" in rule and value[key] not in rule["enum"]:
            raise TypeError(
                _field_fault(
                    shape, "enum", field=field, key=key, values=", ".join(rule["enum"])
                )
            )
    return dict(value)


def put_dependent_fields(
    request: dict[str, Any],
    field: str,
    value: Any,
    enum: str,
    flag: str,
    enabled: Any,
    key: object,
    shape: str,
    required_for: str,
) -> None:
    """Check an optional flag and a required key controlled by an enum value."""
    put_enum(request, field, value, enum, shape)
    fields = {"field": field, "value": required_for, "flag": flag}
    if enabled is not None:
        if not isinstance(enabled, bool):
            raise TypeError(_field_fault(shape, "flag_type", field=flag))
        if value != required_for:
            raise ValueError(_field_fault(shape, "flag_value", **fields))
        request[flag] = enabled
    if value == required_for and (key is None or not str(key).strip()):
        raise ValueError(_field_fault(shape, "required_key", **fields))


def field_bound(node_type: str, field: str) -> int:
    """The most items (`maxItems`) or characters (`maxLength`) that Vis takes in `field`.

    The value comes from the view schema, so it changes with Vis. For example
    `vis.ui.limit.bound("diff", "threads")` is 200. Raises ValueError for a node type or
    a field that has no bound.
    """
    for bound in _contracts.bounds(node_type):
        if bound.field == field:
            return bound.limit
    raise ValueError(f"a {node_type} node has no bound on {field!r}")


def fit_items(
    items: Sequence[Any], node_type: str, field: str
) -> tuple[list[Any], int]:
    """`(kept, left)`: the first `vis.ui.limit.bound(node_type, field)` items, and how many stay out.

    Tell the person what stays out, for example in a label: `f"{left} more not shown"`.
    """
    limit = field_bound(node_type, field)
    kept = list(items)
    return kept[:limit], max(0, len(kept) - limit)
