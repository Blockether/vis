"""Local operations for generated declaration builders."""

from __future__ import annotations

import base64
import json
import re
from collections.abc import Callable, Iterable, Mapping, Sequence
from functools import cache
from os import PathLike
from pathlib import Path
from typing import TYPE_CHECKING, Never, TypedDict, TypeVar

import blockether.vis as _vis
from blockether.vis import _binding, _contracts
from blockether.vis._ui_types import CanvasCardFields, CanvasValue

if TYPE_CHECKING:
    from typing import Protocol

    from blockether.vis._contracts import SourceRule
    from blockether.vis._ui_types import NodeInput
    from blockether.vis._wire import (
        AuthorValue,
        JSONInput,
        JSONObject,
        JSONValue,
        OpenObject,
    )

    class _MediaDoor(Protocol):
        """The check of a picture or a media source by the engine."""

        def __call__(
            self,
            rule: str,
            source: object,
            kind: str | None = None,
            media_type: str | None = None,
            *,
            type_only: bool = False,
        ) -> OpenObject: ...


_Item = TypeVar("_Item")


class _Builders(TypedDict):
    """`_builders.json`: a row for each builder, and the steps of each source plan."""

    builders: list[JSONObject]
    source_plans: dict[str, list[tuple[str, JSONValue]]]


@cache
def builder_data() -> _Builders:
    """Read the SDK's builder rows and source plans."""
    return json.loads(
        Path(__file__).with_name("_builders.json").read_text(encoding="utf-8")
    )


def _source_rule(rule: str) -> SourceRule:
    return _contracts.definition("view", rule)["x-vis-source"]


def _source_bytes(rule: str, source: object) -> bytes:
    options = _source_rule(rule)
    limit = _contracts.rule("view", rule, "properties", "data")["maxLength"] // 4 * 3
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


def _media_fault(code: str, **fields: JSONValue) -> ValueError:
    return ValueError(
        _contracts.schema("view")["x-vis-media-errors"][code].format(**fields)
    )


def _media_door() -> _MediaDoor | None:
    binding = _binding.current.get()
    return getattr(binding.backend, "media_fields", None) if binding else None


def probe_media(
    rule: str, data: bytes | bytearray | memoryview | Sequence[int]
) -> str | None:
    """Find a media type from no more than the probe length."""
    if door := _media_door():
        fields = door(rule, data, type_only=True)
        return fields["media_type"] if fields else None
    sample = bytes(data[: _source_rule(rule)["probe_bytes"]])
    return _contracts.picture_type(sample)


def _source_plan(
    name: str, inputs: OpenObject, operations: Mapping[str, Callable[..., object]]
) -> AuthorValue:
    """Run an ordered SDK source plan."""

    def value(term: AuthorValue, fields: OpenObject) -> AuthorValue:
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

    def run(rows: list[tuple[str, JSONValue]], fields: OpenObject) -> AuthorValue:
        result = None
        for key, expression in rows:
            result = value(expression, fields)
            if key:
                fields[key] = result
        return result

    return run(builder_data()["source_plans"][name], inputs)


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
) -> OpenObject:
    """Resolve one source to wire fields, with the checks of its media rule."""
    if door := _media_door():
        return door(rule, source, kind, media_type)
    options = _source_rule(rule)
    types = _contracts.rule("view", rule, "properties", "media_type")["enum"]

    def fault(code: str, fields: JSONObject | None = None) -> Never:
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


def add_comparison(
    fields: OpenObject,
    rule: str,
    field: str,
    source: object,
    kind_field: str | None = None,
) -> None:
    """Add the comparison source, using the same kind as the main source."""
    if source is not None:
        if isinstance(source, Mapping) and _source_rule(rule).get("read_size"):
            fields[field] = dict(source)
        else:
            kind = fields.get(kind_field) if kind_field is not None else None
            comparison = source_fields(rule, source, kind)
            if kind_field is not None:
                comparison.pop(kind_field, None)
            fields[field] = comparison


def canvas_value(kind: str, fields: OpenObject, optional: list[str]) -> CanvasValue:
    """Mark the builder result so callers can distinguish it from a raw mapping."""
    wire = {
        key: value
        for key, value in fields.items()
        if value is not None or key not in optional
    }
    return CanvasValue(kind, wire)


def _field_fault(shape: str, code: str, **fields: JSONValue) -> str:
    return _contracts.schema("view")["x-vis-declaration-errors"][shape][code].format(
        **fields
    )


def _arrow_items(
    sources: Iterable[object], key: str, invalid: Callable[[int], Never]
) -> list[OpenObject]:
    items: list[OpenObject] = []
    for index, source in enumerate(sources):
        if isinstance(source, str):
            items.append({key: source})
        elif isinstance(source, Mapping):
            items.append(source if isinstance(source, dict) else dict(source))
        else:
            invalid(index)
    return items


def _last_by_text_key(items: list[OpenObject], key: str) -> list[OpenObject]:
    if all(isinstance(item.get(key), str) for item in items):
        return list(
            {_contracts.trim_live_id(item[key]): item for item in items}.values()
        )
    return items


def expand_edges(
    spec: CanvasCardFields | Mapping[str, JSONInput],
    sources: object,
    argument: str,
    edges: str,
    source_key: str,
    shape: str,
) -> OpenObject:
    """Allow one source or many; keep the last arrow for each source ID."""
    fields = dict(spec)
    if sources is None:
        return fields

    def fault(code: str, values: JSONObject) -> Never:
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


def canvas_item(item_id: object, fields: OpenObject, title: object) -> CanvasValue:
    """Build a card declaration without checking the view it may belong to."""
    return CanvasValue(
        "card", _vis.ui._live_item(item_id, dict(fields, title=str(title)))
    )


def prepend_header(request: OpenObject, values: Iterable[NodeInput] | None) -> None:
    """Put header controls in the node list and record their IDs in order."""
    if values is None:
        return
    nodes = list(values)
    if not all(isinstance(node, Mapping) for node in nodes):
        raise TypeError("header nodes must be mappings")
    request["nodes"] = nodes + request["nodes"]
    request["header"] = [node.get("id", node.get("name")) for node in nodes]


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
    items: Sequence[_Item], node_type: str, field: str
) -> tuple[list[_Item], int]:
    """`(kept, left)`: the first `vis.ui.limit.bound(node_type, field)` items, and how many stay out.

    Tell the person what stays out, for example in a label: `f"{left} more not shown"`.
    """
    limit = field_bound(node_type, field)
    kept = list(items)
    return kept[:limit], max(0, len(kept) - limit)
