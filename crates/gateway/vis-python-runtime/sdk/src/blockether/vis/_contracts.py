"""Private reader and validator for the shared, language-neutral JSON Schemas."""

from __future__ import annotations

import json
import math
import os
import re
import uuid
from collections.abc import Callable, Iterable, Iterator, Mapping
from contextvars import ContextVar
from functools import cache, lru_cache
from pathlib import Path
from typing import (
    TYPE_CHECKING,
    Literal,
    NamedTuple,
    TypedDict,
    TypeGuard,
    TypeVar,
    cast,
    overload,
)

if TYPE_CHECKING:
    from typing import NotRequired

    from blockether.vis import _types_generated as _types
    from blockether.vis._backend._transport import RouteEntry
    from blockether.vis._backend.host import HostBackend
    from blockether.vis._types_generated import SdkTable
    from blockether.vis._wire import AuthorValue, BuiltNode, JSONObject, JSONValue
    from jsonschema import Draft202012Validator
    from jsonschema.exceptions import ValidationError

    class LeasePolicy(TypedDict):
        """How often a client renews its lease."""

        ttl_ms: int
        touch_ms: int
        keepalive_ms: int
        keepalive_timeout_ms: int
        keepalive_route: str
        unknown_header: str

    class _SchemaKeys(TypedDict):
        single: list[str]
        array: list[str]
        map: list[str]

    class SchemaChildren(TypedDict):
        """The keywords of a result schema that hold schemas: of the same value or of a
        part of it."""

        same: _SchemaKeys
        other: _SchemaKeys

    class _MagicPart(TypedDict):
        offset: int
        hex: str

    class SourceRule(TypedDict):
        """How a builder reads a picture or a media source, and the text of each refusal."""

        normalize_path: NotRequired[bool]
        read_size: NotRequired[bool]
        probe_bytes: int
        url_pattern: str
        error_name: str
        file_limit: str
        bytes_limit: str
        input_type: str
        error_subjects: dict[str, str]

    class _Messages(TypedDict):
        """The texts of the faults of a live view: `x-vis-error-messages`."""

        line: str
        blank: str
        blank_pattern: str
        default: str
        more: str
        node: str
        view: str
        most_shown: int
        most_name_chars: int
        rules: dict[str, tuple[str, str]]
        keywords: dict[str, str]

    # A rule of a shipped schema: the keywords that the SDK reads. A rule has only some of
    # them. The schemas ship with the package, so a reader knows which: a missing keyword
    # is an error of the package, and it raises `KeyError`.
    SchemaNode = TypedDict(
        "SchemaNode",
        {
            "$id": str,
            "$schema": str,
            "$ref": str,
            "$defs": dict[str, "SchemaNode"],
            "properties": dict[str, "SchemaNode"],
            "patternProperties": dict[str, "SchemaNode"],
            "items": "SchemaNode",
            "not": "SchemaNode",
            "oneOf": list["SchemaNode"],
            "allOf": list["SchemaNode"],
            "const": str,
            "enum": list[str],
            "default": JSONValue,
            "required": list[str],
            "readOnly": bool,
            "pattern": str,
            "contentMediaType": str,
            "minimum": int,
            "maximum": int,
            "minItems": int,
            "maxItems": int,
            "minLength": int,
            "maxLength": int,
            "x-vis-max-bytes": int,
            "x-vis-max-line-length": int,
            "x-vis-max-lines": int,
            "x-vis-max-nodes": int,
            "x-vis-max-pixels": int,
            "x-vis-max-picture-bytes": int,
            "x-vis-max-media-bytes": int,
            "x-vis-limits": dict[str, int],
            "x-vis-sse-frame-max-bytes": int,
            "x-vis-client-lease": LeasePolicy,
            "x-vis-routes": list[RouteEntry],
            "x-vis-sdk": SdkTable,
            "x-vis-payload": str,
            "x-vis-direction": str,
            "x-vis-turn-terminal": bool,
            "x-vis-turn-wait-end": str,
            "x-vis-group-labels": dict[str, str],
            "x-vis-header-kinds": list[str],
            "x-vis-patch-targets": dict[str, dict[str, list[str]]],
            "x-vis-magic": dict[str, list[list[_MagicPart]]],
            "x-vis-source": SourceRule,
            "x-vis-fill": bool | str,
            "x-vis-pattern": str,
            "x-vis-form": str,
            "x-vis-vertices": list[list[float]],
            "x-vis-faces": list[list[int]],
            "x-vis-picture-errors": dict[str, str],
            "x-vis-media-errors": dict[str, str],
            "x-vis-declaration-errors": dict[str, dict[str, str]],
            "x-vis-error-messages": _Messages,
            "x-vis-result-schema-children": SchemaChildren,
        },
    )


def _data_folder() -> Path:
    """The contract in the package, or the one of the checkout in an editable install."""
    package = Path(__file__)
    bundled = package.with_name("_data")
    # <repository>/crates/gateway/vis-python-runtime/sdk/src/blockether/vis/_contracts.py
    above = package.parents
    if (
        not bundled.is_dir()
        and len(above) > 7
        and (above[3] / "hatch_build.py").is_file()
    ):
        return above[7] / "contract"
    return bundled


_DATA = _data_folder()

# The bundled files are the catalog.
# `os.listdir`, not `Path.glob`: the sandbox audit refuses a glob pattern, and this
# module loads inside the sandbox (`attach`, `errors`).
_SCHEMA_NAMES = tuple(
    sorted(
        name[: -len(".json")]
        for name in os.listdir(_DATA / "schema")
        if name.endswith(".json")
    )
)


@cache
def schema(name: str) -> SchemaNode:
    """Read a shipped JSON Schema. Never fetch schemas from the network."""
    if name not in _SCHEMA_NAMES:
        raise ValueError("unknown contract schema")
    return json.loads((_DATA / "schema" / f"{name}.json").read_text(encoding="utf-8"))


def definition(name: str, key: str) -> SchemaNode:
    """Read one named definition directly from its JSON Schema."""
    return schema(name)["$defs"][key]


def _child(node: object, key: str | int) -> object:
    """The part `key` of an object or a list of a schema."""
    if isinstance(node, list):
        return node[int(key)]
    return cast("dict[str | int, object]", node)[key]


def setting_scopes() -> list[str]:
    """The scopes of a setting that names none."""
    scopes = rule("toggle", "contribution", "properties", "scopes")["default"]
    return cast("list[str]", scopes)


def rule(name: str, *path: str | int) -> SchemaNode:
    """Read the rule at `path` below the `$defs` of a schema.

    A `$ref` to the same schema gives the rule that it names.
    """
    root = schema(name)
    node: object = root["$defs"]
    for key in path:
        node = _child(node, key)
        while isinstance(node, dict) and str(node.get("$ref")).startswith("#/"):
            target: object = root
            for part in node["$ref"][2:].split("/"):
                target = _child(target, part)
            node = target
    return cast("SchemaNode", node)


def activity_block(kind: str) -> dict[str, SchemaNode]:
    """The rule of each field of one Activity content block, by block type."""
    return next(
        branch["properties"]
        for branch in rule("activity", "block")["oneOf"]
        if branch["properties"]["type"]["const"] == kind
    )


def activity_text_bytes() -> int:
    """The UTF-8 byte bound of an Activity headline, summary, outcome and aside."""
    return rule("activity", "section", "properties", "summary")["x-vis-max-bytes"]


def valid_handle_id(value: object) -> bool:
    """Whether `value` is the handle id of an Activity presentation."""
    limits = definition("activity", "handle_id")
    return (
        isinstance(value, str)
        and bool(value.strip())
        and len(value) <= limits["maxLength"]
        and len(value.encode("utf-8")) <= limits["x-vis-max-bytes"]
        and not any(ord(c) < 32 or ord(c) in (127, 8232, 8233) for c in value)
    )


def api_styles() -> list[str]:
    """Each name of a provider wire dialect that the config schema takes."""
    return [
        alias
        for branch in definition("config", "apiStyle")["oneOf"]
        for alias in branch["enum"]
    ]


def _button_branch() -> SchemaNode:
    return next(
        branch
        for branch in definition("view", "component")["oneOf"]
        if branch["properties"]["type"].get("const") == "button"
    )


def button_variant_error(variant: object) -> str | None:
    """Answer why a declared button variant is invalid, or None when it is valid."""
    allowed = _button_branch()["properties"]["variant"]["enum"]
    if variant is None or variant in allowed:
        return None
    return f"button variant must be one of {', '.join(allowed)}, not {variant!r}"


def lanes_error(lanes: object) -> str | None:
    """Answer what makes the lanes of a timeline invalid, or None when they are valid.

    The lines are the shared node check of a timeline that holds `lanes`, as every
    host gives them (`live-view-checks.json`).
    """
    items = list(lanes) if isinstance(lanes, (list, tuple)) else lanes
    node = {"id": "timeline", "type": "timeline", **_filled_op({"lanes": items})}
    lines = live_node_lines(fill_live_node(node))
    return joined_lines(lines) if lines else None


def checked_lanes(lanes: object) -> list[BuiltNode]:
    """Return timeline lanes with their defaults filled; refuse invalid lanes.

    Used by the test recorder when it materializes a timeline.
    """
    if not isinstance(lanes, (list, tuple)) or not all(
        isinstance(lane, dict) for lane in lanes
    ):
        raise ValueError("timeline lanes must be a list of maps")
    filled = live_items("lanes", [dict(lane) for lane in lanes])
    if complaint := lanes_error(filled):
        raise ValueError(complaint)
    return filled


class _SceneMesh(TypedDict):
    vertices: list[list[float]]
    faces: list[list[int]]


def _defaults(key: str) -> JSONObject:
    properties = definition("view", key)["properties"]
    return {
        name: one["default"] for name, one in properties.items() if "default" in one
    }


def scene_meshes() -> dict[str, _SceneMesh]:
    """Return the builtin scene meshes by name, as the schema ships them."""
    return {
        branch["const"]: {
            "vertices": branch["x-vis-vertices"],
            "faces": branch["x-vis-faces"],
        }
        for branch in definition("view", "scene_builtin_mesh")["oneOf"]
    }


def _scene_branch() -> SchemaNode:
    return next(
        branch
        for branch in definition("view", "component")["oneOf"]
        if branch["properties"]["type"].get("const") == "scene"
    )


def scene_objects(held: list[BuiltNode], changes: list[BuiltNode]) -> list[BuiltNode]:
    """Merge scene object changes by id, as the host does.

    A known object keeps every key that the change leaves out. A new object
    starts from the schema defaults and needs its mesh.
    """
    defaults = _defaults("scene_object")
    merged = [dict(one) for one in held or []]
    at = {one.get("id"): index for index, one in enumerate(merged)}
    for change in changes or []:
        object_id = change.get("id")
        if object_id in at:
            merged[at[object_id]] = {**merged[at[object_id]], **change}
        elif "mesh" not in change:
            raise ValueError(f"scene object {object_id}: mesh is missing (required)")
        else:
            at[object_id] = len(merged)
            merged.append({**defaults, **change})
    return merged


def scene_node(node: BuiltNode) -> str | None:
    """Fill a scene node's defaults in place; answer what makes it invalid."""
    properties = _scene_branch()["properties"]
    for name in ("background", "fov", "is_wrapping", "tick_ms"):
        node.setdefault(name, properties[name]["default"])
    for name in ("width", "height"):
        size = node.get(name)
        if isinstance(size, bool) or not isinstance(size, (int, float)) or size <= 0:
            return f"a scene needs a positive {name}"
    node["meshes"] = list(node.get("meshes") or [])
    try:
        node["objects"] = scene_objects([], list(node.get("objects") or []))
    except ValueError as error:
        return str(error)
    return scene_error(node)


def scene_error(node: BuiltNode) -> str | None:
    """Answer what makes a scene's meshes or objects invalid, or None."""
    builtin = scene_meshes()
    meshes = node.get("meshes") or []
    objects = node.get("objects") or []
    for key, items in (("meshes", meshes), ("objects", objects)):
        ids = [item.get("id") for item in items]
        if repeated := sorted({i for i in ids if ids.count(i) > 1}, key=str):
            return f"scene {key} repeat the id {repeated[0]!r}"
        if len(items) > _scene_branch()["properties"][key]["maxItems"]:
            return f"a scene holds at most {_scene_branch()['properties'][key]['maxItems']} {key}"
    for mesh in meshes:
        if mesh.get("id") in builtin:
            return f"scene mesh {mesh.get('id')!r} shadows a builtin mesh"
        count = len(mesh.get("vertices") or [])
        if any(
            not 0 <= index < count for face in mesh.get("faces") or [] for index in face
        ):
            return f"scene mesh {mesh.get('id')!r} has a face with a missing vertex"
    known = set(builtin) | {mesh.get("id") for mesh in meshes}
    for one in objects:
        if one.get("mesh") not in known:
            return f"scene object {one.get('id')!r} has an unknown mesh {one.get('mesh')!r}"
    return None


@lru_cache(maxsize=128)
def _validator(name: str, definition: str | None) -> Draft202012Validator:
    from jsonschema import Draft202012Validator, FormatChecker
    from referencing import Registry, Resource

    source = schema(name)
    # A definition may name a part of one, for example `component/oneOf/3`.
    if definition is not None and definition.split("/")[0] not in source.get(
        "$defs", {}
    ):
        raise ValueError("unknown contract definition")
    registry = Registry().with_resources(
        (document["$id"], Resource.from_contents(document))
        for document in (schema(name) for name in _SCHEMA_NAMES)
    )
    target = source
    if definition is not None:
        target = {key: source[key] for key in ("$schema", "$id", "$defs")}
        target["$ref"] = "#/$defs/" + definition
    return Draft202012Validator(
        target, registry=registry, format_checker=FormatChecker()
    )


def _json_value(item: object) -> TypeGuard[JSONValue]:
    import math

    if item is None or type(item) in (str, bool, int):
        return True
    if type(item) is float:
        return math.isfinite(item)
    if type(item) is list:
        return all(_json_value(child) for child in item)
    return type(item) is dict and all(
        type(k) is str and _json_value(v) for k, v in item.items()
    )


def _problem(error: ValidationError) -> str:
    """One readable line for a schema error: field, rule and limit, never the value."""
    field = ".".join(str(part) for part in error.absolute_path) or "declaration"
    rule, limit = error.validator, error.validator_value
    # The keyword determines the schema and instance shapes.
    limit = cast("AuthorValue", limit)
    instance = cast("AuthorValue", error.instance)
    if rule in ("maxLength", "minLength"):
        bound = "maximum" if rule == "maxLength" else "minimum"
        fix = f" Shorten the {field}." if rule == "maxLength" else ""
        return (
            f"{field} is {len(instance)} characters; {bound} is {limit} ({rule})." + fix
        )
    if rule == "required":
        missing = ", ".join(key for key in limit if key not in instance)
        return f"{missing} is missing (required)."
    if rule == "enum":
        return f"{field} must be one of: {', '.join(map(str, limit))} (enum)."
    if rule == "pattern":
        if (
            limit
            == definition("toggle", "contribution")["properties"]["description"][
                "pattern"
            ]
        ):
            return f"{field} must be one line without line breaks (pattern)."
        return f"{field} does not match the pattern {limit} (pattern)."
    return f"{field} breaks the {rule} rule."


def problems(name: str, definition: str | None, value: object) -> list[str]:
    """Readable rule failures of `value`, one line for each. Empty when it is valid.

    Each line names the field, the rule and its limit. It never echoes the value.
    """
    if not _json_value(value):
        return ["the value is not JSON data."]
    from blockether.vis._binding import current

    binding = current.get()
    if binding is not None and binding.flavor == "host":
        if name not in _SCHEMA_NAMES:
            raise ValueError("unknown contract schema")
        return list(
            cast("HostBackend", binding.backend).contract_problems(
                name, definition, value
            )
        )
    return _local_problems(name, definition, value)


host_checks: ContextVar[bool] = ContextVar("blockether.vis.host_checks", default=False)
"""True while the host discovers a source file. It then checks the whole declaration."""


def declaration_problems(name: str, definition: str | None, value: object) -> list[str]:
    """Check one part of a declaration, unless the host checks the whole.

    The host has its own validator. An extension worker may not have `jsonschema`.
    """
    if host_checks.get():
        return [] if _json_value(value) else ["the value is not JSON data."]
    return problems(name, definition, value)


def _local_problems(name: str, definition: str | None, value: object) -> list[str]:
    errors = _validator(name, definition).iter_errors(cast("JSONValue", value))
    messages = [
        _problem(error)
        for error in sorted(errors, key=lambda e: list(map(str, e.absolute_path)))
    ]
    if not messages and name == "extension" and definition is None:
        from ._extension_refs import problem

        if issue := problem(
            cast("_types.Extension", value),
            schema(name)["x-vis-result-schema-children"],
        ):
            messages.append(issue)
    return messages


_T = TypeVar("_T")


# The definitions that the SDK reads from an answer. A test holds each type to its definition.
@overload
def validate(
    name: Literal["activity"], definition: Literal["projection"], value: object
) -> _types.ActivityProjection: ...


@overload
def validate(
    name: Literal["agents"], definition: Literal["record"], value: object
) -> _types.AgentsRecord: ...


@overload
def validate(
    name: Literal["agents"], definition: Literal["subagent_tasks"], value: object
) -> _types.AgentsSubagentTasks: ...


@overload
def validate(
    name: Literal["agents"], definition: Literal["timeline"], value: object
) -> _types.AgentsTimeline: ...


@overload
def validate(
    name: Literal["gateway"], definition: Literal["council_readiness"], value: object
) -> _types.CouncilReadiness: ...


@overload
def validate(
    name: Literal["gateway"], definition: Literal["council_watch_task"], value: object
) -> _types.CouncilWatchTask: ...


@overload
def validate(
    name: Literal["gateway"], definition: Literal["task_cancel"], value: object
) -> _types.TaskCancel: ...


@overload
def validate(
    name: Literal["gateway"], definition: Literal["task_status"], value: object
) -> _types.TaskStatus: ...


@overload
def validate(
    name: Literal["provider"], definition: Literal["model"], value: object
) -> _types.ProviderModel: ...


@overload
def validate(
    name: Literal["provider"], definition: Literal["models"], value: object
) -> list[_types.ProviderModel]: ...


@overload
def validate(
    name: Literal["provider"], definition: Literal["report"], value: object
) -> _types.ProviderReport: ...


@overload
def validate(
    name: Literal["view"], definition: Literal["input_view"], value: object
) -> _types.ViewInputView: ...


@overload
def validate(
    name: Literal["view"], definition: Literal["live_view"], value: object
) -> _types.ViewLiveView: ...


@overload
def validate(
    name: Literal["view"], definition: Literal["operator_action"], value: object
) -> _types.ViewOperatorAction: ...


@overload
def validate(name: str, definition: str | None, value: _T) -> _T: ...


def validate(name: str, definition: str | None, value: object) -> object:
    """Validate portable JSON data, returning it or raising a payload-free ValueError.

    The error names each failed field, rule and limit, never the value. Schemas
    resolve only from the installed package. Runtime lifecycle, IO and
    authorization belong to the engine, not JSON Schema.
    """
    try:
        found = problems(name, definition, value)
    except (RecursionError, TypeError, ValueError):
        found = [""]
    if found:
        detail = " ".join(problem for problem in found if problem)
        raise ValueError(
            f"invalid {name + '.' + definition if definition is not None else name} contract"
            + (f": {detail}" if detail else "")
        )
    return value


# -- App debug log ---------------------------------------------------------------
# The Python form of `com.blockether.vis.contract.app/append-log`. The test
# recorder and the outside-Vis transcript keep a log as the engine keeps it.


def clip(text: str, limit: int, *, is_detail: bool = False) -> str:
    """`text` cut to `limit` code points, as the engine cuts a log entry.

    A message keeps its start and ends with an ellipsis. A detail keeps its start
    and its end, joined by a line with an ellipsis, so a stack trace keeps both
    its first frame and its cause.
    """
    if len(text) <= limit:
        return text
    if not is_detail:
        return text[: limit - 1] + "\u2026"
    start = (limit - 3) // 2
    return text[:start] + "\n\u2026\n" + text[len(text) - (limit - 3 - start) :]


def log_entry_error(view: BuiltNode, entry: BuiltNode) -> str | None:
    """Answer why `entry` cannot go into the log of `view`, or None.

    Only an app takes a log entry, and an entry needs a known level and a message.
    """
    levels = definition("view", "log_level")["enum"]
    if view.get("placement") != "attachment":
        return "only an app (placement attachment) takes a log entry"
    if entry.get("level") not in levels:
        return "a log entry needs a level: " + ", ".join(sorted(levels))
    message = entry.get("message")
    if not isinstance(message, str) or not message.strip():
        return "a log entry needs a message"
    detail = entry.get("detail")
    if detail is not None and not isinstance(detail, str):
        return "the detail of a log entry must be text"
    return None


def cut_log_texts(op: object) -> AuthorValue:
    """Log op `op` with its texts inside the entry bounds, as the engine cuts them
    before it checks a patch: the message is trimmed and cut, a blank detail is
    dropped and a long detail loses its middle. Another value stays as it is."""
    if not isinstance(op, dict) or op.get("op") != "log":
        return op
    op = dict(op)
    if isinstance(op.get("message"), str):
        op["message"] = clip(op["message"].strip(), _log_rule("message")["maxLength"])
    detail = op.get("detail")
    if isinstance(detail, str) and not detail.strip():
        op.pop("detail")
    elif isinstance(detail, str):
        op["detail"] = clip(detail, _log_rule("detail")["maxLength"], is_detail=True)
    return op


def append_log(view: BuiltNode, entry: BuiltNode, *, at: int, source: str) -> BuiltNode:
    """Put `entry` at the end of the log of app `view` and answer the new entry.

    The entry takes the next `seq`. A long message or detail is cut, so an entry
    is never lost. The log keeps only its newest entries. Raises ValueError for
    an entry that the engine refuses.
    """
    complaint = log_entry_error(view, entry)
    sources = _log_rule("source")["enum"]
    if complaint is None and source not in sources:
        complaint = "a log entry needs a source: " + ", ".join(sorted(sources))
    if complaint is not None:
        raise ValueError(complaint)
    log = list(view.get("log") or [])
    added = {
        "seq": int(log[-1]["seq"] if log else 0) + 1,
        "at": int(at),
        "level": entry["level"],
        "source": source,
        "message": clip(entry["message"].strip(), _log_rule("message")["maxLength"]),
    }
    detail = entry.get("detail")
    if isinstance(detail, str) and detail.strip():
        added["detail"] = clip(detail, _log_rule("detail")["maxLength"], is_detail=True)
    log.append(added)
    view["log"] = log[
        -definition("view", "live_view")["properties"]["log"]["maxItems"] :
    ]
    return added


def _log_rule(key: str) -> SchemaNode:
    return definition("view", "log_entry")["properties"][key]


# -- Pictures --------------------------------------------------------------------
# The Python form of `com.blockether.vis.contract.view/read-picture`. The magic
# bytes and the bounds come from `$defs.picture`, so the SDK and the engine judge
# a picture the same way.


def picture_type(data: bytes) -> str | None:
    """The media type whose `x-vis-magic` the first bytes of `data` match, or None."""
    for media_type in definition("view", "picture")["x-vis-magic"]:
        if matches_magic(data, media_type):
            return media_type
    return None


def matches_magic(data: bytes, media_type: str, rule: str = "picture") -> bool:
    """True when `data` starts like one magic of `media_type` in `$defs.<rule>`."""
    choices = definition("view", rule)["x-vis-magic"].get(media_type) or []
    return any(
        all(
            data[part["offset"] : part["offset"] + len(part["hex"]) // 2]
            == bytes.fromhex(part["hex"])
            for part in choice
        )
        for choice in choices
    )


def picture_size(data: bytes, media_type: str) -> tuple[int, int] | None:
    """`(width, height)` from the header of picture `data`, or None when it does not say."""
    import struct

    try:
        if media_type == "image/png":
            return struct.unpack(">II", data[16:24]) if data[12:16] == b"IHDR" else None
        if media_type == "image/gif":
            return struct.unpack("<HH", data[6:10])
        if media_type == "image/webp":
            return _webp_size(data)
        if media_type == "image/jpeg":
            return _jpeg_size(data)
    except (struct.error, IndexError):
        return None
    return None


def _webp_size(data: bytes) -> tuple[int, int] | None:
    import struct

    chunk = data[12:16]
    if chunk == b"VP8 ":
        width, height = struct.unpack("<HH", data[26:30])
        return width & 0x3FFF, height & 0x3FFF
    if chunk == b"VP8L":
        b0, b1, b2, b3 = data[21:25]
        width = 1 + (((b1 & 0x3F) << 8) | b0)
        height = 1 + (((b3 & 0x0F) << 10) | (b2 << 2) | ((b1 & 0xC0) >> 6))
        return width, height
    if chunk == b"VP8X" and len(data) >= 30:
        return (
            1 + int.from_bytes(data[24:27], "little"),
            1 + int.from_bytes(data[27:30], "little"),
        )
    return None


# The JPEG markers of a frame header, which holds the picture size.
_JPEG_FRAMES = frozenset(range(0xC0, 0xD0)) - {0xC4, 0xC8, 0xCC}


def _jpeg_size(data: bytes) -> tuple[int, int] | None:
    import struct

    at = 2
    while at + 4 <= len(data):
        marker = data[at + 1]
        if data[at] != 0xFF:
            return None
        if marker == 0xFF:
            at += 1
        elif marker == 0x01 or 0xD0 <= marker <= 0xD9:
            at += 2
        elif marker in _JPEG_FRAMES:
            height, width = struct.unpack(">HH", data[at + 5 : at + 9])
            return width, height
        else:
            at += 2 + struct.unpack(">H", data[at + 2 : at + 4])[0]
    return None


def _picture_fault(code: str, **fields: object) -> ValueError:
    return ValueError(schema("view")["x-vis-picture-errors"][code].format(**fields))


def read_picture(picture: object) -> BuiltNode:
    """`picture` with `width` and `height` from its header; ValueError when Vis refuses it.

    The bytes must start like the media type, the header must give a size within
    the pixel bound, and a declared size must match the header.
    """
    rule = definition("view", "picture")
    types = sorted(rule["x-vis-magic"])
    subjects = rule["x-vis-source"]["error_subjects"]
    if not isinstance(picture, dict) or picture.get("media_type") not in types:
        raise _picture_fault("type", subject=subjects["type"], types=", ".join(types))
    media_type, data = picture["media_type"], picture.get("data")
    longest = rule["properties"]["data"]["maxLength"]
    if isinstance(data, str) and len(data) > longest:
        raise _picture_fault(
            "data_limit", subject=subjects["data"], count=len(data), limit=longest
        )
    decoded = _base64_bytes(data)
    if decoded is None:
        raise _picture_fault("base64", subject=subjects["data"])
    if not matches_magic(decoded, media_type):
        raise _picture_fault("magic", subject=subjects["data"], media_type=media_type)
    size = picture_size(decoded, media_type)
    if not size or size[0] < 1 or size[1] < 1:
        raise _picture_fault("size_missing")
    width, height = int(size[0]), int(size[1])
    most = rule["x-vis-max-pixels"]
    if width * height > most:
        raise _picture_fault("pixel_limit", width=width, height=height, limit=most)
    declared = (picture.get("width"), picture.get("height"))
    if (declared[0] is not None and declared[0] != width) or (
        declared[1] is not None and declared[1] != height
    ):
        raise _picture_fault(
            "declared_size",
            given_width=declared[0],
            given_height=declared[1],
            width=width,
            height=height,
        )
    return dict(picture, width=width, height=height)


def media_type(data: bytes, kind: str) -> str | None:
    """The media type of `kind` whose `x-vis-magic` the first bytes of `data` match, or None."""
    for found in definition("view", "media")["x-vis-magic"]:
        if found.startswith(kind + "/") and matches_magic(data, found, "media"):
            return found
    return None


def _base64_bytes(data: object) -> bytes | None:
    """The bytes of base64 text `data` as Java's decoder reads them, or None."""
    import base64
    import binascii

    if not isinstance(data, str):
        return None
    # Match Java's decoder: unpadded data is valid, but partial or extra padding is not.
    core = data.rstrip("=")
    needed = -len(core) % 4
    if needed == 3 or data not in (core, core + "=" * needed):
        return None
    try:
        return base64.b64decode(core + "=" * needed, validate=True)
    except (binascii.Error, ValueError):
        return None


def read_media(media: object) -> None:
    """Raise ValueError when Vis refuses the data of media source `media`.

    The bytes must start like the media type. Data over the length bound is
    refused before it is decoded.
    """
    rule = definition("view", "media")
    types = sorted(rule["x-vis-magic"])
    if not isinstance(media, dict) or media.get("media_type") not in types:
        raise ValueError("media needs a media type: " + ", ".join(types))
    found, data = media["media_type"], media.get("data")
    longest = rule["properties"]["data"]["maxLength"]
    if isinstance(data, str) and len(data) > longest:
        raise ValueError(f"media data is {len(data)} characters; the most is {longest}")
    decoded = _base64_bytes(data)
    if decoded is None:
        raise ValueError("media data must be base64 text")
    if not matches_magic(decoded, found, "media"):
        raise ValueError(f"media data is not {found} data")


def _preview_nodes(node: BuiltNode) -> list[BuiltNode]:
    """The image and media nodes of the previews of diff `node`, else none."""
    previews = node.get("previews") if node.get("type") == "diff" else None
    return [
        preview["node"]
        for preview in (previews if isinstance(previews, list) else [])
        if isinstance(preview, dict) and isinstance(preview.get("node"), dict)
    ]


def node_media_bytes(node: BuiltNode) -> int:
    """The media bytes of one live node, including the previews of a diff."""
    if node.get("type") == "diff":
        return sum(node_media_bytes(one) for one in _preview_nodes(node))
    if node.get("type") != "media":
        return 0
    before = node.get("before")
    return picture_byte_count(node.get("data")) + picture_byte_count(
        before.get("data") if isinstance(before, dict) else None
    )


def media_budget_error(nodes: list[BuiltNode]) -> str | None:
    """None when the media of live `nodes` (a tree) fit the view bound, else why."""
    total = sum(node_media_bytes(node) for node in _wire_tree(nodes or []))
    most = definition("view", "live_view")["x-vis-max-media-bytes"]
    if total > most:
        return f"the media of this view hold {total} bytes; the most is {most}"
    return None


def picture_byte_count(data: object) -> int:
    """How many bytes the base64 `data` of a picture holds."""
    if not isinstance(data, str):
        return 0
    return len(data) * 3 // 4 - (len(data[-2:]) - len(data[-2:].rstrip("=")))


def node_picture_bytes(node: BuiltNode) -> int:
    """The picture bytes of one live node, including pictures in its items."""
    kind = node.get("type")
    if kind == "diff":
        return sum(node_picture_bytes(one) for one in _preview_nodes(node))
    if kind == "image":
        before = node.get("before")
        return picture_byte_count(node.get("data")) + picture_byte_count(
            before.get("data") if isinstance(before, dict) else None
        )
    if kind == "canvas":
        cards = node.get("cards")
        return sum(
            picture_byte_count(picture.get("data"))
            for card in (cards if isinstance(cards, list) else [])
            if isinstance(card, dict)
            and isinstance(picture := card.get("picture"), dict)
        )
    return 0


def picture_budget_error(nodes: list[BuiltNode]) -> str | None:
    """None when the pictures of live `nodes` (a tree) fit the view bound, else why."""

    def tree(items: Iterable[BuiltNode] | None) -> Iterator[BuiltNode]:
        for node in items or []:
            yield node
            yield from tree(node.get("children"))

    total = sum(node_picture_bytes(node) for node in tree(nodes))
    most = definition("view", "live_view")["x-vis-max-picture-bytes"]
    if total > most:
        return f"the pictures of this view hold {total} bytes; the most is {most}"
    return None


# -- Live views ------------------------------------------------------------------
# One check for the test recorder, the outside-Vis host and the dev command.
# It is the same algorithm as the
# engine check `com.blockether.vis.contract.view/live-view-faults`, and every case
# of `vis-contract/fixtures/live-view-checks.json` holds both hosts to one answer.
# The schema owns the shape and the defaults of each node. `x-vis-error-messages` of
# the common schema owns the text of each fault. This code holds only the rules
# that JSON Schema cannot say.


@cache
def _messages() -> _Messages:
    return schema("common")["x-vis-error-messages"]


def _clip_name(text: object) -> str:
    return str(text)[: _messages()["most_name_chars"]]


def _number_text(n: object) -> str:
    if isinstance(n, float) and n.is_integer() and abs(n) < 1e15:
        return str(int(n))
    return str(n)


def _value_text(value: object) -> str:
    if value is None:
        return "null"
    if isinstance(value, bool):
        return "true" if value else "false"
    if isinstance(value, str):
        return value
    if isinstance(value, (int, float)):
        return _number_text(value)
    return str(value)


def _json_type(value: object) -> str:
    if value is None:
        return "null"
    if isinstance(value, bool):
        return "boolean"
    if isinstance(value, int):
        return "integer"
    if isinstance(value, float):
        return "number"
    if isinstance(value, str):
        return "string"
    return "array" if isinstance(value, list) else "object"


def _render(template: str, values: Mapping[str, object]) -> str:
    def value(match: re.Match[str]) -> str:
        found = values.get(match.group(1))
        return "" if found is None else str(found)

    return re.sub(r"\{([a-z_]+)\}", value, template)


def rule_line(path: str, message: str, rule: str) -> str:
    """One fault line `{path} - {message} ({rule})` of the message table."""
    return _render(
        _messages()["line"], {"path": path or "/", "message": message, "rule": rule}
    )


def named_line(
    path: str, rule_name: str, values: Mapping[str, object] | None = None
) -> str:
    """The line of hand rule `rule_name` of the message table at `path`."""
    template, rule = _messages()["rules"][rule_name]
    shown = {
        key: _clip_name(value) if isinstance(value, str) else _value_text(value)
        for key, value in (values or {}).items()
    }
    return rule_line(path, _render(template, shown), rule)


def rule_text(rule_name: str, values: Mapping[str, object]) -> str:
    """The message of hand rule `rule_name` of the message table, without a path: the
    reason of a patch refusal that names its node itself."""
    template, _ = _messages()["rules"][rule_name]
    return _render(template, {key: _value_text(one) for key, one in values.items()})


def _pointer(path: Iterable[str | int]) -> str:
    return "".join(
        "/" + str(part).replace("~", "~0").replace("/", "~1") for part in path
    )


def _error_lines(error: ValidationError, prefix: str = "") -> list[str]:
    """The lines of one schema error. A line never holds the value of the instance."""
    table = _messages()["keywords"]
    where, keyword, limit = (
        prefix + _pointer(error.absolute_path),
        error.validator,
        error.validator_value,
    )
    # These errors come from a named keyword in a schema object.
    keyword = cast(str, keyword)
    limit = cast("AuthorValue", limit)
    instance = cast("AuthorValue", error.instance)

    def line(message: str) -> str:
        return rule_line(where, message, keyword)

    if keyword == "required":
        missing = [k for k in limit if isinstance(instance, dict) and k not in instance]
        return [
            line(_render(table[keyword], {"property": _clip_name(k)})) for k in missing
        ]
    if keyword == "additionalProperties":
        properties = cast(dict[str, object], error.schema)
        known = set(cast(dict[str, object], (properties or {}).get("properties", {})))
        patterns = list(
            cast(dict[str, object], (properties or {}).get("patternProperties", {}))
        )
        return [
            line(_render(table[keyword], {"property": _clip_name(key)}))
            for key in instance
            if key not in known and not any(re.search(p, key) for p in patterns)
        ]
    if keyword == "oneOf":
        # The branch whose discriminator `const` holds is the form the value chose.
        by_branch: dict[object, list[ValidationError]] = {}
        for sub in error.context or []:
            by_branch.setdefault(sub.relative_schema_path[0], []).append(sub)
        chosen = [
            faults
            for faults in by_branch.values()
            if not any(
                sub.validator == "const"
                and len(sub.relative_schema_path) == 4
                and sub.relative_schema_path[1] == "properties"
                for sub in faults
            )
        ]
        if len(chosen) == 1:
            return [text for sub in chosen[0] for text in _error_lines(sub, prefix)]
    if keyword == "pattern":
        return [
            line(
                _messages()["blank"]
                if limit == _messages()["blank_pattern"]
                else table[keyword]
            )
        ]
    bounded = {
        "minimum",
        "maximum",
        "exclusiveMinimum",
        "exclusiveMaximum",
        "minItems",
        "maxItems",
        "minLength",
        "maxLength",
    }
    values = {
        "limit": _value_text(limit) if keyword in bounded else None,
        "allowed": ", ".join(map(_value_text, limit))
        if keyword == "enum"
        else _value_text(limit)
        if keyword == "const"
        else None,
        "expected": " or ".join(limit if isinstance(limit, list) else [limit])
        if keyword == "type"
        else None,
        "actual": _json_type(instance),
        "count": len(instance) if isinstance(instance, (str, list)) else None,
        "rule": keyword,
    }
    return [line(_render(table.get(keyword) or _messages()["default"], values))]


_NODE_SHAPE = {
    "type": "button",
    "id": "item",
    "label": "Item",
    "action": "activate",
    "is_disabled": False,
}


def _explain_lines(
    name: str, target: str, value: object, *, prefix: str = "", skip: str | None = None
) -> list[str]:
    """The sorted, distinct fault lines of `value` against `target`. A failed
    `oneOf` gives the faults of the one branch whose discriminator `const` holds.
    Without one such branch, it is one line. `prefix` goes in front of each path,
    and the faults inside top key `skip` are left out."""
    check = (
        {**value, skip: _NODE_SHAPE}
        if skip and isinstance(value, dict) and skip in value
        else value
    )
    lines = {
        line
        for error in _validator(name, target).iter_errors(cast("JSONValue", check))
        for line in _error_lines(error, prefix)
    }
    return sorted(lines)


def form_kind_error(kind: object, path: str) -> str | None:
    """The schema fault when `kind` is not allowed in an Ask form."""
    excluded = definition("view", "form_component")["properties"]["type"]["not"]["enum"]
    if kind not in excluded:
        return None
    return named_line(path, "form_component")


@cache
def _live_op_index() -> dict[str, int]:
    return {
        branch["properties"]["op"]["const"]: index
        for index, branch in enumerate(definition("view", "live_op")["oneOf"])
    }


def _live_op_lines(path: str, op: object) -> list[str]:
    """The fault lines of wire patch op `op` at `path`. An op is checked against the
    one `live_op` variant that its `op` names, as the engine does: its validator
    reports at most ten errors, so a check against the whole union can stop before
    the faults of the chosen form. The node of an `add-node` op is left to the node
    check after the op. Each case is in `live-view-checks.json`."""
    name = op.get("op") if isinstance(op, dict) else None
    index = _live_op_index().get(name) if isinstance(name, str) else None
    if index is not None:
        lines = _explain_lines(
            "view", f"live_op/oneOf/{index}", op, prefix=path, skip="node_spec"
        )
        cards = op.get("cards") if isinstance(op, dict) else None
        return lines or _canvas_picture_lines(cards, f"{path}/cards", True)
    table = _messages()["keywords"]
    if isinstance(op, dict):
        allowed = ", ".join(_live_op_index())
        return [
            rule_line(
                path + "/op", _render(table["enum"], {"allowed": allowed}), "enum"
            )
        ]
    return [
        rule_line(
            path,
            _render(table["type"], {"expected": "object", "actual": _json_type(op)}),
            "type",
        )
    ]


def live_patch_lines(patch: object) -> list[str]:
    """The sorted fault lines of wire live patch `patch`, which every host gives
    before it applies an op. The patch keys and the op list are checked with a
    stand-in op, and each op on its own."""
    ops = patch.get("ops") if isinstance(patch, dict) else None
    shell = patch
    if isinstance(patch, dict) and isinstance(ops, list) and ops:
        shell = {**patch, "ops": [{"op": "clear", "node_id": "p"}]}
    lines = set(_explain_lines("view", "live_patch", shell))
    for index, op in enumerate(ops if isinstance(ops, list) else []):
        lines.update(_live_op_lines(f"/ops/{index}", _filled_op(op)))
    return sorted(lines)


def _filled_op(op: object) -> AuthorValue:
    """Wire op `op` with each item filled as the host keeps it: see `_filled_item`. A
    lane without a `tone` is an `idle` lane, and a link with a scheme is a `url` link."""
    if not isinstance(op, dict):
        return op
    return {key: _filled_items(key, value) for key, value in op.items()}


def joined_lines(lines: list[str]) -> str:
    """At most `most_shown` of `lines`, joined with `; `, then `and N more`."""
    most = _messages()["most_shown"]
    left = len(lines) - most
    text = "; ".join(lines[:most])
    if left > 0:
        text += "; " + _render(_messages()["more"], {"count": left})
    return text


def fault_text(node_id: object, lines: list[str]) -> str:
    """`node <id> <lines>` of node `node_id`, at most five lines."""
    return _render(
        _messages()["node"],
        {
            "id": str(node_id)[: _messages()["most_name_chars"]],
            "lines": joined_lines(lines),
        },
    )


def view_fault_text(lines: list[str]) -> str:
    """`view <lines>` of the view faults `lines`."""
    return _render(_messages()["view"], {"lines": joined_lines(lines)})


def component_variant(node_type: object) -> tuple[int, SchemaNode] | None:
    """The index and schema of the `component` variant of `node_type`, or None."""
    if not isinstance(node_type, str):
        return None
    for index, branch in enumerate(definition("view", "component")["oneOf"]):
        if branch["properties"]["type"].get("const") == node_type:
            return index, branch
    return None


def _component(node_type: object) -> SchemaNode:
    """The schema of the `component` variant of the known type `node_type`."""
    found = component_variant(node_type)
    assert found is not None
    return found[1]


def is_layout(node_type: object) -> bool:
    """True when a node arranges children and sets the scope of a submit button."""
    found = component_variant(node_type)
    return (
        found is not None
        and (found[1]["properties"].get("children", {}).get("items", {})).get("$ref")
        == "#/$defs/component"
    )


class Bound(NamedTuple):
    """One schema bound of a node field: `maxItems` for a list, `maxLength` for text."""

    field: str
    keyword: str
    limit: int


def bounds(node_type: str) -> list[Bound]:
    """Each `maxItems` and `maxLength` bound of the fields of `node_type`, in schema order.

    Raises ValueError for a type that the view schema does not know.
    """
    found = component_variant(node_type)
    if found is None:
        raise ValueError(f"unknown node type {node_type!r}")
    return [
        Bound(field, keyword, rule[keyword])
        for field, rule in found[1]["properties"].items()
        for keyword in ("maxItems", "maxLength")
        if keyword in rule
    ]


def deepcopy_json(value: object) -> AuthorValue:
    """A deep copy of JSON data. A tuple becomes a list, as on the wire."""
    return json.loads(json.dumps(value))


def _ref_definition(rule: SchemaNode) -> SchemaNode | None:
    found = re.fullmatch(r"#/\$defs/(.+)", str((rule.get("items") or {}).get("$ref")))
    return definition("view", found.group(1)) if found else None


def _filled_defaults(item: BuiltNode, shape: SchemaNode) -> BuiltNode:
    """`item` with the schema default of each required key of `shape` that it leaves
    out, then with each key that `x-vis-fill` fills: `true` takes the schema default,
    a property name takes the value of that property."""
    item = dict(item)
    properties = shape.get("properties", {})
    for key in shape.get("required", []):
        rule = properties.get(key, {})
        if key not in item and "default" in rule:
            item[key] = deepcopy_json(rule["default"])
    for key, rule in sorted(properties.items()):
        fill = rule.get("x-vis-fill") if isinstance(rule, dict) else None
        if fill is None or key in item:
            continue
        if fill is True:
            item[key] = deepcopy_json(rule["default"])
        elif fill in item:
            item[key] = deepcopy_json(item[fill])
    return item


_SCHEME = re.compile(r"^[A-Za-z][A-Za-z0-9+.-]*:")


def _filled_item(shape: SchemaNode, key: str, item: object) -> AuthorValue:
    if not isinstance(item, dict):
        return item
    item = _filled_defaults(item, shape)
    if (
        key == "links"
        and "target_kind" not in item
        and isinstance(item.get("target"), str)
        and _SCHEME.search(item["target"])
    ):
        item["target_kind"] = "url"
    return item


def ordered_choice(options: object, value: object) -> AuthorValue:
    """Keep a valid list in option order; leave invalid data for the node check."""
    if not isinstance(options, list) or not isinstance(value, list):
        return value
    if not all(isinstance(one, str) for one in value):
        return value
    picked = set(value)
    ordered = [one for one in options if isinstance(one, str) and one in picked]
    return ordered if len(ordered) == len(picked) == len(value) else value


def _wire_option_values(node: BuiltNode) -> list[JSONValue]:
    options = node.get("options")
    if not isinstance(options, list):
        return []
    return [option.get("value") for option in options if isinstance(option, dict)]


def fill_live_node(node: object) -> AuthorValue:
    """A filled copy of live wire node `node`, as every host fills it: a null key is
    an absent key except for the value and default of a multiple select.
    A node without a type is a `plaintext` input, an input takes its
    name and label from its id, a link with a scheme is a `url` link, and each
    required key with a schema `default` takes it. The children are filled too."""
    if not isinstance(node, dict):
        return node
    many = node.get("type") == "select" and node.get("is_multiple") is True
    filled: BuiltNode = {
        key: value
        for key, value in node.items()
        if value is not None or (many and key in ("default", "value"))
    }
    filled.setdefault("type", "plaintext")
    found = component_variant(filled["type"])
    shape = found[1] if found else None
    properties = shape["properties"] if shape else {}
    if "is_secret" in properties:
        filled.pop("is_secret", None)
        if "id" not in filled and "name" in filled:
            filled["id"] = filled["name"]
        if "id" in filled:
            filled.setdefault("name", filled["id"])
            filled.setdefault("label", filled["id"])
    if shape:
        filled = _filled_defaults(filled, shape)
    for key, rule in properties.items():
        item_shape = _ref_definition(rule)
        if item_shape and isinstance(filled.get(key), list):
            filled[key] = [_filled_item(item_shape, key, one) for one in filled[key]]
    if filled["type"] == "select" and filled.get("is_multiple") is True:
        options = _wire_option_values(filled)
        for key in ("default", "value"):
            if key in filled:
                filled[key] = ordered_choice(options, filled[key])
    if isinstance(filled.get("children"), list):
        filled["children"] = [fill_live_node(child) for child in filled["children"]]
    return filled


_LIVE_ITEMS = {
    "steps": "step",
    "lanes": "lane",
    "rows": "row",
    "links": "link",
}


def live_items(key: str, items: list[BuiltNode]) -> list[BuiltNode]:
    """Return appended live items as the host keeps them; refuse a missing key."""
    shape = definition("view", _LIVE_ITEMS[key])
    result = []
    for one in items:
        one = _filled_item(shape, key, one)
        if missing := [name for name in shape["required"] if name not in one]:
            raise ValueError(
                f"{_LIVE_ITEMS[key]} {one.get('id')} - "
                f"{', '.join(missing)} is missing (required)"
            )
        result.append(one)
    return result


def _non_finite_paths(value: object, path: str = "") -> list[str]:
    if isinstance(value, dict):
        return [
            p for k, v in value.items() for p in _non_finite_paths(v, f"{path}/{k}")
        ]
    if isinstance(value, list):
        return [
            p for i, v in enumerate(value) for p in _non_finite_paths(v, f"{path}/{i}")
        ]
    if isinstance(value, float) and not math.isfinite(value):
        return [path]
    return []


def _repeated(ids: Iterable[object]) -> str | None:
    counts: dict[str, int] = {}
    for one in ids:
        if one is not None:
            counts[str(one)] = counts.get(str(one), 0) + 1
    return min((one for one, n in counts.items() if n > 1), default=None)


def _is_number(value: object) -> TypeGuard[int | float]:
    return isinstance(value, (int, float)) and not isinstance(value, bool)


def _char_count(text: str) -> int:
    # The engine counts UTF-16 units.
    return len(text.encode("utf-16-le")) // 2


def input_branches() -> dict[str, SchemaNode]:
    """The schema of each input component of a view, by type.

    An input component holds one answer, so its schema has `is_required`.
    """
    return {
        branch["properties"]["type"]["const"]: branch
        for branch in definition("view", "component")["oneOf"]
        if "is_required" in branch["properties"]
    }


def input_types() -> set[str]:
    """The type of each input component of a view."""
    return set(input_branches())


def choice_input_types() -> set[str]:
    """The types of inputs that take choices."""
    return {
        kind
        for kind, branch in input_branches().items()
        if "options" in branch["properties"]
    }


def secret_input_types() -> set[str]:
    """The type of each input component that hides its value."""
    return {
        kind
        for kind, branch in input_branches().items()
        if branch["properties"]["is_secret"].get("const") is True
    }


def _input_kinds() -> tuple[set[str], set[str]]:
    text = {
        kind
        for kind, branch in input_branches().items()
        if "min_length" in branch["properties"]
        and "min_length" not in branch.get("required", [])
    }
    return secret_input_types(), text


class _TextForm(TypedDict):
    """The `pattern` of a text and the `form` that a person reads."""

    pattern: str
    form: str


def _range_defaults() -> JSONObject:
    properties = _component("range")["properties"]
    return {key: properties[key]["default"] for key in ("min", "max", "step")}


def datetime_modes() -> dict[str, _TextForm]:
    """Each datetime mode with the `pattern` of its text and the `form` a person reads."""
    return {
        branch["const"]: {
            "pattern": branch["x-vis-pattern"],
            "form": branch["x-vis-form"],
        }
        for branch in definition("view", "datetime_mode")["oneOf"]
    }


def datetime_default_mode() -> str:
    """The mode of a datetime input that declares none."""
    return str(_component("datetime")["properties"]["mode"]["default"])


def is_datetime_text(mode: object, value: object) -> bool:
    """True when `value` is text in the form of datetime `mode`."""
    rule = datetime_modes().get(str(mode or datetime_default_mode()))
    return (
        rule is not None
        and isinstance(value, str)
        and re.fullmatch(rule["pattern"], value, re.ASCII) is not None
    )


def datetime_complaint(node: BuiltNode, value: str) -> str | None:
    """What makes text `value` no answer of datetime input `node`, or None. Text of one
    mode sorts in time order."""
    mode = node.get("mode") or datetime_default_mode()
    if not is_datetime_text(mode, value):
        return f"must have the form {datetime_modes()[mode]['form']}"
    low, high = node.get("min"), node.get("max")
    if low is not None and value < low:
        return f"must not be before {low}"
    if high is not None and value > high:
        return f"must not be after {high}"
    return None


def _in_domain(node: BuiltNode, value: object, *, is_default: bool) -> bool:
    kind = node.get("type")
    if kind == "datetime":
        if value is None:
            return not is_default
        if not isinstance(value, str):
            return False
        if not value.strip():
            return not is_default
        return datetime_complaint(node, value) is None
    _, text_kinds = _input_kinds()
    chosen = {
        option.get("value")
        for option in node.get("options") or []
        if isinstance(option, dict)
    }
    if kind in choice_input_types():
        if node.get("is_multiple") is True:
            return (
                isinstance(value, list)
                and all(isinstance(one, str) and one in chosen for one in value)
                and len(value) == len(set(value))
            )
        if value is None:
            return not is_default or kind == "select"
        return isinstance(value, str) and value in chosen
    if is_default:
        if value is None:
            return False
        if kind in text_kinds:
            return isinstance(value, str)
        if kind == "checkbox":
            return isinstance(value, bool)
        if kind == "range":
            return _is_number(value) and node["min"] <= value <= node["max"]
        if kind == "otp":
            return (
                isinstance(value, str)
                and re.fullmatch(r"\d+", value) is not None
                and node["min_length"] <= _char_count(value) <= node["max_length"]
            )
        return False
    if kind in ("plaintext", "multiline"):
        if value is None:
            return True
        if not isinstance(value, str):
            return False
        if not value.strip():
            return True
        n = _char_count(value)
        return (node.get("min_length") is None or node["min_length"] <= n) and (
            node.get("max_length") is None or n <= node["max_length"]
        )
    if kind == "checkbox":
        return isinstance(value, bool)
    if kind == "range":
        return _is_number(value) and node["min"] <= value <= node["max"]
    return False


def input_accepts(node: BuiltNode, value: object) -> bool:
    """True when an input can hold a value in its declared domain."""
    return _in_domain(node, value, is_default=False)


def _input_lines(node: BuiltNode) -> list[str]:
    secret_kinds, _ = _input_kinds()
    kind = node.get("type")
    lines = []
    secret = kind in secret_kinds
    if secret and node.get("value") is not None:
        lines.append(named_line("/value", "secret_value"))
    if secret and "default" in node:
        lines.append(named_line("/default", "secret_default"))
    if "validate" in node:
        lines.append(named_line("/validate", "live_validate"))
    options = node.get("options")
    if isinstance(options, list):
        values = [
            one.get("value") if isinstance(one, dict) else None for one in options
        ]
        if _repeated(values) is not None:
            lines.append(named_line("/options", "repeated_option"))
    if node.get("id") != node.get("name"):
        lines.append(named_line("/name", "id_name"))
    low, high = node.get("min_length"), node.get("max_length")
    if low is not None and high is not None and low > high:
        lines.append(named_line("/min_length", "length_order"))
    checked = {**_range_defaults(), **node} if kind == "range" else node
    # A default or a value is held to the domain only when the bounds make one.
    has_domain = True
    if kind == "datetime":
        checked = {"mode": datetime_default_mode(), **node}
        low, high = checked.get("min"), checked.get("max")
        for key, bound in (("min", low), ("max", high)):
            if bound is not None and not is_datetime_text(checked["mode"], bound):
                lines.append(named_line(f"/{key}", "datetime_mode"))
                has_domain = False
        if has_domain and low is not None and high is not None and low > high:
            lines.append(named_line("/min", "datetime_order"))
            has_domain = False
    if kind == "range":
        if not checked["min"] < checked["max"]:
            lines.append(named_line("/min", "range_order"))
            has_domain = False
        elif not 0 < checked["step"] <= checked["max"] - checked["min"]:
            lines.append(named_line("/step", "range_step"))
            has_domain = False
    if "default" in node and not secret and has_domain:
        if not _in_domain(checked, node["default"], is_default=True):
            lines.append(named_line("/default", "default_domain"))
    if "value" in node and not secret and has_domain:
        if not _in_domain(checked, node["value"], is_default=False):
            lines.append(named_line("/value", "value_domain"))
    return lines


def _picture_reason(raw: BuiltNode) -> str | None:
    try:
        read_picture(raw)
    except ValueError as error:
        # The engine names the picture in the line, so the reason starts later.
        return re.sub(r"^(a )?picture (?=needs|data)", "", str(error))
    return None


def _media_reason(raw: BuiltNode) -> str | None:
    try:
        read_media(raw)
    except ValueError as error:
        # The engine names the media in the line, so the reason starts later.
        return re.sub(r"^media (?=needs|data)", "", str(error))
    return None


def _ids(items: Iterable[object] | None) -> list[AuthorValue]:
    return [one.get("id") if isinstance(one, dict) else None for one in items or []]


# Java Character.isWhitespace, as used by Clojure.
_LIVE_WHITESPACE = (
    "\t\n\v\f\r\x1c\x1d\x1e\x1f \u1680\u2000\u2001\u2002\u2003\u2004"
    "\u2005\u2006\u2008\u2009\u200a\u2028\u2029\u205f\u3000"
)


def blank_live_text(value: str) -> bool:
    """Check for only whitespace as the engine does."""
    return not value.strip(_LIVE_WHITESPACE)


def trim_live_id(value: object) -> AuthorValue:
    """Trim a live id as the engine does, leaving a blank or invalid value as given."""
    return (value.strip(_LIVE_WHITESPACE) or value) if isinstance(value, str) else value


def _canvas_card_ids(card: BuiltNode) -> BuiltNode:
    card = dict(card, id=trim_live_id(card["id"]))
    if "parent" in card:
        card["parent"] = trim_live_id(card["parent"])
    if "edges" in card:
        card["edges"] = [
            {**edge, "from": trim_live_id(edge["from"])} for edge in card["edges"]
        ]
    return card


def normalize_canvas_ids(node: BuiltNode) -> None:
    """Normalize the item ids and references of a validated canvas in place."""
    if node.get("type") != "canvas":
        return
    node["cards"] = [_canvas_card_ids(card) for card in node["cards"]]
    if "focus" in node:
        node["focus"] = trim_live_id(node["focus"])
    if "selected_ids" in node:
        node["selected_ids"] = [trim_live_id(one) for one in node["selected_ids"]]


def _canvas_picture_lines(cards: object, path: str, is_declaration: bool) -> list[str]:
    """Faults in the pictures of the cards at `path`."""
    lines = []
    for i, card in enumerate(cards if isinstance(cards, list) else []):
        raw = card.get("picture") if isinstance(card, dict) else None
        if not isinstance(raw, dict):
            continue
        at = f"{path}/{i}/picture"
        if is_declaration and (
            alt_lines := _explain_lines(
                "view", "canvas_picture_declaration", raw, prefix=at
            )
        ):
            lines.extend(alt_lines)
        elif is_declaration and "bytes" in raw:
            lines.append(named_line(f"{at}/bytes", "read_only"))
        elif is_declaration or "data" in raw:
            if (reason := _picture_reason(raw)) is not None:
                lines.append(named_line(at, "picture", {"reason": reason}))
    return lines


def _hand_lines(node: BuiltNode, *, is_declaration: bool) -> list[str]:
    """The rules of filled node `node` that JSON Schema cannot say. Each one is a
    case of `live-view-checks.json`."""
    kind = node.get("type")
    properties = _component(kind)["properties"]
    lines = []
    if is_declaration:
        lines += [
            named_line(f"/{key}", "read_only")
            for key, rule in sorted(properties.items())
            if rule.get("readOnly") and key in node
        ]
    if "is_required" in properties:
        lines += _input_lines(node)
    if kind == "flex" and node.get("direction") == "column":
        lines += [
            named_line(f"/{key}", "flex_row_only", {"key": key})
            for key in ("is_wrapping", "justify")
            if key in node
        ]
    elif kind == "tally":
        total = node.get("total")
        counts = [
            one.get("count")
            for one in node.get("segments") or []
            if isinstance(one, dict)
        ]
        whole = [one for one in counts if type(one) is int]
        if type(total) is int and len(whole) == len(counts) and sum(whole) > total:
            lines.append(named_line("/total", "tally_total"))
    elif kind == "code":
        text, start, marks = (
            node.get("text"),
            node.get("start_line", 1),
            node.get("marks"),
        )
        if isinstance(text, str) and type(start) is int and isinstance(marks, list):
            end = start + 1 + text.count("\n")
            lines += [
                named_line(f"/marks/{i}", "code_mark")
                for i, mark in enumerate(marks)
                if type(mark) is int and not start <= mark < end
            ]
    elif kind == "log":
        tones = node.get("line_tones")
        if isinstance(tones, list) and len(tones) != len(node.get("lines") or []):
            lines.append(named_line("/line_tones", "line_tones"))
    elif kind == "diff":
        for i, thread in enumerate(node.get("threads") or []):
            if isinstance(thread, dict) and "anchor" not in thread:
                lines.append(named_line(f"/threads/{i}", "thread_anchor"))
            anchor = thread.get("anchor") if isinstance(thread, dict) else None
            if isinstance(anchor, dict):
                start, end = anchor.get("start_line"), anchor.get("line")
                start_side = anchor.get("start_side", anchor.get("side"))
                if (
                    _is_number(start)
                    and _is_number(end)
                    and start > end
                    and start_side == anchor.get("side")
                ):
                    lines.append(named_line(f"/threads/{i}/anchor", "anchor_order"))
        if (one := _repeated(_ids(node.get("threads")))) is not None:
            lines.append(named_line("/threads", "repeated_item_id", {"id": one}))
        # The schema checked each preview node; the rules of its bytes run here.
        previews = node.get("previews")
        for i, preview in enumerate(previews if isinstance(previews, list) else []):
            if isinstance(preview, dict) and isinstance(preview.get("node"), dict):
                at = f"/previews/{i}/node"
                lines += [
                    at + (line[1:] if line.startswith("/ ") else line)
                    for line in live_node_lines(
                        preview["node"], is_declaration=is_declaration
                    )
                ]
    elif kind in ("steps", "badge", "list", "chart"):
        key = live_collection(kind)
        if key and (one := _repeated(_ids(node.get(key)))) is not None:
            lines.append(named_line(f"/{key}", "repeated_item_id", {"id": one}))
    elif kind == "timeline":
        lanes = node.get("lanes") or []
        if (one := _repeated(_ids(lanes))) is not None:
            lines.append(named_line("/lanes", "repeated_item_id", {"id": one}))
        for i, lane in enumerate(lanes):
            start, end = (
                (lane.get("start"), lane.get("end"))
                if isinstance(lane, dict)
                else (None, None)
            )
            if _is_number(start) and _is_number(end) and end < start:
                lines.append(named_line(f"/lanes/{i}", "lane_order"))
    elif kind == "table":
        order = node.get("order")
        columns, rows = set(_ids(node.get("columns"))), set(_ids(node.get("rows")))
        if isinstance(order, dict) and order.get("by") not in columns:
            lines.append(named_line("/order", "table_order"))
        most, held = node.get("max_rows"), node.get("rows")
        if (
            isinstance(most, (int, float))
            and not isinstance(most, bool)
            and isinstance(held, list)
            and len(held) > most
        ):
            lines.append(
                named_line("/rows", "table_rows", {"count": len(held), "limit": most})
            )
        if "selected_ids" in node:
            if node.get("is_selectable") is not True:
                lines.append(named_line("/selected_ids", "not_selectable"))
            elif not all(one in rows for one in node["selected_ids"]):
                lines.append(named_line("/selected_ids", "table_selection"))
    elif kind == "canvas":
        items = node.get("cards") or []
        threads = node.get("threads") or []
        card_ids = [trim_live_id(one) for one in _ids(items)]
        if (one := _repeated(card_ids)) is not None:
            lines.append(named_line("/cards", "repeated_item_id", {"id": one}))
        cards = set(card_ids)
        if "selected_ids" in node:
            if node.get("is_selectable") is not True:
                lines.append(named_line("/selected_ids", "not_selectable"))
            elif not all(trim_live_id(one) in cards for one in node["selected_ids"]):
                lines.append(named_line("/selected_ids", "canvas_selection"))
        lines += _canvas_picture_lines(items, "/cards", is_declaration)
        if (one := _repeated(trim_live_id(one) for one in _ids(threads))) is not None:
            lines.append(named_line("/threads", "repeated_item_id", {"id": one}))
        for i, thread in enumerate(threads):
            if trim_live_id(thread["id"]) in cards:
                lines.append(named_line(f"/threads/{i}", "canvas_thread_id"))
        for i, card in enumerate(items):
            if _repeated(
                trim_live_id(edge["from"]) for edge in card.get("edges") or []
            ):
                lines.append(named_line(f"/cards/{i}/edges", "canvas_edge_source"))
    elif kind == "scene":
        meshes, objects = node.get("meshes") or [], node.get("objects") or []
        builtin = scene_meshes()
        known = set(builtin) | set(_ids(meshes))
        if (one := _repeated(_ids(meshes))) is not None:
            lines.append(named_line("/meshes", "repeated_item_id", {"id": one}))
        if (one := _repeated(_ids(objects))) is not None:
            lines.append(named_line("/objects", "repeated_item_id", {"id": one}))

        def flat(items: Iterable[AuthorValue] | None) -> Iterator[AuthorValue]:
            for item in items or []:
                yield from flat(item) if isinstance(item, list) else [item]

        for i, mesh in enumerate(meshes):
            if mesh.get("id") in builtin:
                lines.append(named_line(f"/meshes/{i}", "mesh_shadow"))
            elif not all(
                int(v) < len(mesh.get("vertices") or [])
                for v in flat(mesh.get("faces"))
            ):
                lines.append(named_line(f"/meshes/{i}", "face_vertex"))
        for i, one in enumerate(objects):
            if one.get("mesh") not in known:
                lines.append(named_line(f"/objects/{i}", "unknown_mesh"))
    elif kind == "image":
        for path, raw in (("/", node), ("/before", node.get("before"))):
            if isinstance(raw, dict) and "data" in raw:
                if (reason := _picture_reason(raw)) is not None:
                    lines.append(named_line(path, "picture", {"reason": reason}))
    elif kind == "media":
        for path, raw in (("/", node), ("/before", node.get("before"))):
            if isinstance(raw, dict) and "data" in raw:
                if (reason := _media_reason(raw)) is not None:
                    lines.append(named_line(path, "media", {"reason": reason}))
    return lines


def live_node_lines(node: object, *, is_declaration: bool = True) -> list[str]:
    """The sorted fault lines of wire node `node` after `fill_live_node`. A line
    names the path in the node, the broken rule and its keyword, never a value.
    With `is_declaration`, a key that only the host writes is a fault. The faults
    of a layout child belong to the child, which the caller checks on its own."""
    node = fill_live_node(node)
    if not isinstance(node, dict):
        return [named_line("/", "node_not_map")]
    kind = node.get("type")
    found = component_variant(kind)
    if found is None:
        return [named_line("/type", "unknown_type")]
    bad = _non_finite_paths(node)
    if bad:
        return sorted({named_line(path, "not_finite") for path in bad})
    children = node.get("children")
    layout = is_layout(kind)
    child_items = found[1]["properties"].get("children", {}).get("items", {})
    kinds = next(
        (
            rule["properties"]["type"]["enum"]
            for rule in child_items.get("allOf", [])
            if "properties" in rule
        ),
        None,
    )
    check = node
    if isinstance(children, list) and (layout or kinds is not None):
        # Check this node and the length of its list, not the full tree again.
        check = {**node, "children": [_NODE_SHAPE] * len(children)}
    lines = _explain_lines("view", f"component/oneOf/{found[0]}", check)
    if isinstance(children, list) and (layout or kinds is not None):
        for i, child in enumerate(children):
            path = f"/children/{i}"
            if not isinstance(child, dict):
                lines.append(named_line(path, "child_not_map"))
            elif kinds is not None and child.get("type") not in kinds:
                lines.append(
                    named_line(path, "child_kind", {"kinds": ", ".join(kinds)})
                )
            elif not (isinstance(child.get("id"), str) and child["id"].strip()):
                lines.append(named_line(path, "node_needs_id"))
    if not lines:
        lines = _hand_lines(node, is_declaration=is_declaration)
        if kinds is not None and isinstance(children, list):
            for i, child in enumerate(children):
                lines.extend(
                    f"/children/{i}{line}"
                    for line in live_node_lines(child, is_declaration=is_declaration)
                )
    return sorted(set(lines))


def error_card(node_id: str, text: str) -> BuiltNode:
    """The node that a host shows in place of node `node_id` with fault `text`. The
    text is not cut, because the schema gives a status text no length bound."""
    return {"id": node_id, "type": "status", "tone": "error", "text": text}


def live_node_fault(node: object, *, is_declaration: bool = True) -> str | None:
    """The fault text of one wire node, or None when it is valid."""
    lines = live_node_lines(node, is_declaration=is_declaration)
    if not lines:
        return None
    return fault_text(node.get("id") if isinstance(node, dict) else None, lines)


class Dropped(NamedTuple):
    """A shortcut that a host drops, because it names a node with a fault."""

    key: object
    node_id: object
    note: str


class ViewFaults(NamedTuple):
    """The faults of a live view: `view` lines refuse the whole view, `nodes` maps a
    node id to the text of its fault, and a host shows each such node as an error
    card. `dropped` holds the shortcuts that name such a node."""

    view: list[str]
    nodes: dict[str, str]
    dropped: tuple[Dropped, ...] = ()

    @property
    def is_valid(self) -> bool:
        return not self.view and not self.nodes

    def view_text(self) -> str:
        """`view <lines>`: the text of the view faults."""
        return view_fault_text(self.view)

    def lines(self) -> list[str]:
        """Every fault, one text each: the view faults first."""
        return ([self.view_text()] if self.view else []) + list(self.nodes.values())


_VIEW_STAMPS = {
    "id": "view",
    "channel_ids": ["app"],
    "timeout_ms": 0,
    "seq": 0,
    "created_at": 1,
}


def _wire_tree(nodes: object, *, commands: bool = True) -> Iterator[BuiltNode]:
    for node in nodes if isinstance(nodes, list) else []:
        if isinstance(node, dict):
            yield node
            if commands or is_layout(node.get("type")):
                yield from _wire_tree(node.get("children"), commands=commands)


def _shortcut_lines(view: BuiltNode, nodes: object) -> list[str]:
    """The view faults of the shortcuts: only an app takes shortcuts, a key is bound
    once, and a `node_id` names a button or a selectable card of the view. The
    schema holds the shape of each shortcut."""
    shortcuts = view.get("shortcuts")
    if not isinstance(shortcuts, list):
        return []
    if view.get("placement") != "attachment":
        return [named_line("/shortcuts", "shortcut_needs_app")]
    lines = []
    seen = set()
    for i, shortcut in enumerate(shortcuts):
        key = (
            str(shortcut.get("key"))
            if isinstance(shortcut, dict) and "key" in shortcut
            else None
        )
        if key in seen:
            lines.append(named_line(f"/shortcuts/{i}", "repeated_shortcut_key"))
        elif key is not None:
            seen.add(key)
    by_id = {node.get("id"): node for node in _wire_tree(nodes)}
    for i, shortcut in enumerate(shortcuts):
        node_id = shortcut.get("node_id") if isinstance(shortcut, dict) else None
        if not isinstance(node_id, str):
            continue
        node = by_id.get(node_id)
        if node is None:
            lines.append(named_line(f"/shortcuts/{i}", "shortcut_target"))
        elif not (
            node.get("type") == "button"
            or (node.get("type") == "card" and node.get("is_selectable") is True)
        ):
            lines.append(named_line(f"/shortcuts/{i}", "shortcut_not_pressable"))
    return lines


def _header_lines(view: BuiltNode, nodes: object) -> list[str]:
    """The view faults of the header: only an app takes a header, and each id names
    a top node of a header kind. The schema holds the shape of the list."""
    header = view.get("header")
    if not isinstance(header, list):
        return []
    if view.get("placement") != "attachment":
        return [named_line("/header", "header_needs_app")]
    by_id = {
        node.get("id"): node
        for node in (nodes if isinstance(nodes, list) else [])
        if isinstance(node, dict)
    }
    lines = []
    for i, node_id in enumerate(header):
        if not isinstance(node_id, str):
            continue
        node = by_id.get(node_id)
        if node is None:
            lines.append(named_line(f"/header/{i}", "header_target"))
        else:
            kinds = definition("view", "live_view")["properties"]["header"][
                "x-vis-header-kinds"
            ]
            if node.get("type") not in kinds:
                lines.append(
                    named_line(
                        f"/header/{i}", "header_kind", {"kinds": ", ".join(kinds)}
                    )
                )
    return lines


def live_op_target_lines(
    node_type: object, node_id: object, op: BuiltNode
) -> list[str]:
    """The sorted fault lines of wire op `op` on a node of wire type `node_type`, from
    `x-vis-patch-targets`: the op does not apply to that type, or a key of the op that
    the type does not take. An op without a target table has no lines. A thread op on
    a thread node must name the id `node_id` of that node."""
    name = str(op.get("op"))
    table = definition("view", "live_op")["x-vis-patch-targets"].get(name)
    values = {"op": name, "type": node_type}
    if name == "description" or not isinstance(table, dict):
        return []
    if not isinstance(node_type, str) or node_type not in table:
        return [named_line("/op", "op_target", values)]
    taken = set(table[node_type]) | {"op", "node_id"}
    lines = [
        named_line(f"/{key}", "op_key", values)
        for key in sorted(op)
        if key not in taken
    ]
    thread = op.get("thread")
    if (name, node_type) == ("thread", "thread") and (
        not isinstance(thread, dict) or thread.get("id") != node_id
    ):
        lines.append(named_line("/thread/id", "own_thread"))
    return lines


def _fault_key(line: str) -> tuple[str, str | None]:
    """The path and the rule of fault line `line`, without the counts of its message."""
    rule = re.search(r"\(([^()]*)\)$", line)
    return line.split(" - ", 1)[0], rule.group(1) if rule else None


def live_patched_lines(
    lines_of: Callable[[object], list[str]], before: object, after: object
) -> list[str]:
    """The fault lines of `after` whose path and rule `before` did not have: a patch
    is refused only for a fault that it adds, not for one that it makes smaller or
    larger."""
    had = {_fault_key(one) for one in lines_of(before)} if before is not None else set()
    return [line for line in lines_of(after) if _fault_key(line) not in had]


def live_patch_refusal(patch: object, view_id: str, seq: int) -> str | None:
    """The refusal text of wire live patch `patch` for the view `view_id` at `seq`,
    before any op applies, or None. A patch that names its own `view_id` or `seq`
    is refused: the host stamps them."""
    given = patch if isinstance(patch, dict) else {}
    stamps = [key for key in ("view_id", "seq") if key in given]
    ops = given.get("ops")
    checked = {key: value for key, value in given.items() if key not in stamps}
    checked.update(
        view_id=view_id,
        seq=seq + 1,
        ops=[cut_log_texts(op) for op in ops] if isinstance(ops, list) else ops,
    )
    lines = {named_line("/" + key, "read_only") for key in stamps}
    lines.update(live_patch_lines(checked))
    if lines:
        return PATCH_REFUSAL + joined_lines(sorted(lines))
    return None


def missing_node_text(node_id: object, ids: Iterable[object]) -> str:
    """The refusal of a node op that names node `node_id`, which the view with node
    ids `ids` does not hold, as the engine gives it."""
    ids_text = ", ".join(str(one) for one in ids)
    return PATCH_REFUSAL + fault_text(
        node_id, [named_line("/node_id", "missing_node", {"ids": ids_text})]
    )


def live_collection(node_type: object) -> str | None:
    """The key of the items that a node of wire type `node_type` holds, or None: the
    first key that an append takes in `x-vis-patch-targets`."""
    if not isinstance(node_type, str):
        return None
    keys = definition("view", "live_op")["x-vis-patch-targets"]["append"].get(node_type)
    return keys[0] if keys else None


def _upserted(
    held: Iterable[AuthorValue] | None,
    incoming: Iterable[AuthorValue] | None,
    *,
    is_merged: bool = False,
) -> list[AuthorValue]:
    """`incoming` merged into `held` by id: an item keeps the position that it was
    first given. Only a table group declaration merges onto the one before it."""
    merged = list(held or [])
    at = {one.get("id"): i for i, one in enumerate(merged) if isinstance(one, dict)}
    for item in incoming or []:
        item_id = item.get("id") if isinstance(item, dict) else None
        if item_id is None or item_id not in at:
            at[item_id] = len(merged)
            merged.append(item)
        else:
            old = merged[at[item_id]]
            merged[at[item_id]] = {**old, **item} if is_merged else item
    return merged


def _filled_items(key: str, items: object) -> AuthorValue:
    """`items` of collection `key` with the schema defaults of each item."""
    if key not in _LIVE_ITEMS or not isinstance(items, list):
        return items
    shape = definition("view", _LIVE_ITEMS[key])
    return [_filled_item(shape, key, one) for one in items]


def _pruned_selection(node: BuiltNode) -> None:
    """A selection names only rows or cards that still exist."""
    if node.get("type") in ("table", "canvas") and "selected_ids" in node:
        held = node.get(live_collection(node["type"]) or "") or []
        kept = {one.get("id") for one in held}
        node["selected_ids"] = [one for one in node["selected_ids"] if one in kept]


def log_text(text: object) -> str:
    """Make terminal controls visible without interpreting or deleting log text."""
    return "".join(
        f"\\u{ord(char):04x}"
        if (ord(char) < 32 and char not in "\t\n") or 127 <= ord(char) <= 159
        else char
        for char in str(text)
    )


def _trimmed(value: object) -> str | None:
    """Text `value` without the spaces at its ends, or None for blank text or no text."""
    return value.strip() or None if isinstance(value, str) else None


def _live_message(message: object, author: JSONObject, at: int) -> AuthorValue:
    """Message `message` of a thread op as the host keeps it: a trimmed id or a new
    one, the owner `author` and the time `at` when it gives none."""
    if not isinstance(message, dict):
        return message
    kept = {
        **message,
        "id": trim_live_id(message.get("id")) or str(uuid.uuid4()),
        "author": dict(author),
        "created_at": message.get("created_at", at),
    }
    if "submission_id" in message:
        kept["submission_id"] = trim_live_id(message["submission_id"])
    return kept


def _live_thread(thread: object, author: JSONObject, at: int) -> AuthorValue:
    """Thread `thread` of a thread op as the host keeps it. A blank draft of a
    thread with messages is an empty draft: the human adds the messages without a
    note. Another blank draft is no draft. A value that does not fit stays, so the
    node check refuses it."""
    if not isinstance(thread, dict):
        return thread
    kept = {k: v for k, v in thread.items() if k != "draft"}
    kept["id"] = trim_live_id(thread.get("id"))
    if "item_id" in thread:
        kept["item_id"] = trim_live_id(thread["item_id"])
    messages = thread.get("messages")
    kept["messages"] = (
        [_live_message(one, author, at) for one in messages]
        if isinstance(messages, list)
        else messages
        if messages is not None
        else []
    )
    draft = thread.get("draft")
    if _trimmed(draft) or not isinstance(draft, (str, type(None))):
        kept["draft"] = draft
    elif isinstance(draft, str) and isinstance(messages, list) and messages:
        kept["draft"] = ""
    return kept


# The heads of a refusal of a live view and of a live-view patch, as every host gives them.
VIEW_REFUSAL = "Invalid live view: "
PATCH_REFUSAL = "Invalid live-view patch: "


def check_canvas_reply(
    body: object, thread_id: object, item_id: object, submission_id: object
) -> None:
    """Refuse reply text that does not fit the canvas thread rules."""
    canvas = component_variant("canvas")
    assert canvas is not None
    thread = canvas[1]["properties"]["threads"]["items"]["allOf"][1]["properties"]
    message = thread["messages"]["items"]["properties"]
    for field, value, rule in (
        ("body", body if isinstance(body, str) else None, message["body"]),
        ("thread_id", thread_id, thread["id"]),
        ("item_id", item_id, thread["item_id"]),
        ("submission_id", submission_id, message["submission_id"]),
    ):
        if value is not None and len(str(value)) > rule["maxLength"]:
            raise ValueError(
                f"canvas reply {field} must have at most {rule['maxLength']} characters"
            )


def owner_author(extension: object = None) -> JSONObject:
    """The author that the host writes on a message of the owner: extension
    `extension` by name, or, without a name, the agent of the sandbox."""
    name = _trimmed(extension)
    return {"kind": "extension", "name": name} if name else {"kind": "agent"}


def stamp_live_threads(node: object, at: int, author: JSONObject | None = None) -> None:
    """Write each thread of node `node` in place as the host keeps it when a view opens
    or an op adds the node: the owner `author` (by default the agent) on each message,
    an id, and the time `at` when a message gives none."""
    author = author or {"kind": "agent"}
    if not isinstance(node, dict):
        return
    if node.get("type") == "thread":
        kept = _live_thread(node, author, at)
        node.clear()
        node.update(kept)
    elif node.get("type") in ("diff", "canvas") and isinstance(
        node.get("threads"), list
    ):
        node["threads"] = [_live_thread(one, author, at) for one in node["threads"]]


def owner_live_thread(node: BuiltNode, thread: object) -> AuthorValue:
    """Thread `thread` of an owner's thread op on node `node` as it lands: a message
    that the host stored keeps the stored copy, found by id, and the saved draft of
    the human stays. An owner never writes a draft."""
    if not isinstance(thread, dict):
        return thread
    held = (
        node.get("threads") or []
        if node.get("type") in ("diff", "canvas")
        else [node]
        if node.get("type") == "thread"
        else []
    )
    before = next(
        (
            one
            for one in held
            if isinstance(one, dict) and one.get("id") == thread.get("id")
        ),
        {},
    )
    posted = {
        one.get("id"): one
        for one in before.get("messages") or []
        if isinstance(one, dict)
    }
    kept = {k: v for k, v in thread.items() if k != "draft"}
    if isinstance(thread.get("messages"), list):
        kept["messages"] = [
            posted.get(one.get("id"), one) if isinstance(one, dict) else one
            for one in thread["messages"]
        ]
    if before.get("draft") is not None:
        kept["draft"] = before["draft"]
    return kept


def apply_live_node_op(
    node: BuiltNode,
    op: BuiltNode,
    *,
    author: JSONObject | None = None,
    at: int = 0,
) -> BuiltNode:
    """Node `node` after node op `op`, as every host applies it, on a copy. A
    ValueError carries the fault text when the shared target table refuses the op.
    `apply_live_ops` checks the node after the op. A message of a
    thread op gets the owner `author` and, when it gives no time, the time `at`."""
    kind, name = node.get("type"), op.get("op")
    if lines := live_op_target_lines(kind, node.get("id"), op):
        raise ValueError(fault_text(node.get("id"), lines))
    node = deepcopy_json(node)
    given = {k: deepcopy_json(v) for k, v in op.items() if k not in ("op", "node_id")}
    if kind == "canvas":
        for field in ("selected_ids", "item_ids"):
            if field in given:
                given[field] = [trim_live_id(one) for one in given[field]]
        if "focus" in given:
            given["focus"] = trim_live_id(given["focus"])
        if "cards" in given:
            given["cards"] = [_canvas_card_ids(card) for card in given["cards"]]
    # The target table takes a clear or a remove only for a node that holds items.
    key = "threads" if kind == "diff" else live_collection(kind) or ""
    if name == "thread":
        offered = given["thread"]
        if "is_resolved" in offered and "messages" not in offered:
            thread_id = trim_live_id(offered["id"])
            held_threads = [node] if kind == "thread" else node.get("threads") or []
            before = next((one for one in held_threads if one["id"] == thread_id), None)
            if before is None:
                raise ValueError(
                    fault_text(
                        node["id"], [named_line("/thread/id", "thread_not_found")]
                    )
                )
            thread = dict(before, is_resolved=offered["is_resolved"])
        else:
            thread = owner_live_thread(
                node, _live_thread(offered, author or {"kind": "agent"}, at)
            )
        if kind == "thread":
            for one in ("anchor", "draft", "is_resolved"):
                node.pop(one, None)
            node.update(
                {
                    k: thread[k]
                    for k in ("anchor", "messages", "draft", "is_resolved")
                    if k in thread
                }
            )
        else:
            ids = [
                one.get("id") if isinstance(one, dict) else None
                for one in node.get("threads") or []
            ]
            held = list(node.get("threads") or [])
            thread_id = thread.get("id") if isinstance(thread, dict) else None
            if thread_id in ids:
                held[ids.index(thread_id)] = thread
            else:
                held.append(thread)
            node["threads"] = held
    elif name == "set":
        node.update({k: _filled_items(k, v) for k, v in given.items()})
        if kind == "canvas" and given.get("is_selectable") is False:
            node.pop("selected_ids", None)
        # A blank detail CLEARS it, like a declaration that leaves the key out.
        if "detail" in given and not str(given["detail"]).strip():
            node.pop("detail", None)
    elif name == "set-value":
        if given.get("value") is None:
            node.pop("value", None)
        elif kind == "select" and node.get("is_multiple") is True:
            node["value"] = ordered_choice(_wire_option_values(node), given["value"])
        else:
            node["value"] = given["value"]
    elif name == "append" and kind == "log":
        added = [log_text(line) for line in given.get("lines") or []]
        held = list(node.get("lines") or [])
        if "tone" in given or "line_tones" in node:
            tones = node.get("line_tones") or [None] * len(held)
            node["line_tones"] = tones + [given.get("tone")] * len(added)
        node["total_lines"] = node.get("total_lines", len(held)) + len(added)
        node["lines"] = held + added
        window = node.get("window_lines")
        if isinstance(window, int) and not isinstance(window, bool):
            node["lines"] = node["lines"][-window:] if window else []
            if "line_tones" in node:
                node["line_tones"] = node["line_tones"][-window:] if window else []
    elif name == "append":
        # Meshes land before objects, so one append carries a mesh and its objects.
        for one in sorted(given, key=lambda k: (k != "meshes", k)):
            if one == "objects":
                node["objects"] = scene_objects(node.get("objects") or [], given[one])
            else:
                node[one] = _upserted(
                    node.get(one),
                    _filled_items(one, given[one]),
                    is_merged=one == "groups",
                )
    elif name == "clear" and kind == "log":
        node.update(lines=[], total_lines=0)
        node.pop("line_tones", None)
    elif name == "clear":
        node[key] = []
        if kind == "canvas" and "threads" in node:
            node["threads"] = []
    elif name == "remove":
        dropped = set(given.get("item_ids") or [])
        node[key] = [
            one
            for one in node.get(key) or []
            if not (isinstance(one, dict) and one.get("id") in dropped)
        ]
        if kind == "canvas" and "threads" in node:
            node["threads"] = [
                one
                for one in node["threads"]
                if one["id"] not in dropped and one["item_id"] not in dropped
            ]
    elif name == "replace":
        field = "issues" if "issues" in given else "rows"
        node[field] = _upserted([], _filled_items(field, given.get(field)))
    if name in ("clear", "remove", "replace"):
        _pruned_selection(node)
    return node


def _live_tree(nodes: Iterable[BuiltNode] | None) -> Iterator[BuiltNode]:
    """Each node of `nodes` and of their children, at any depth."""
    for node in nodes or []:
        yield node
        yield from _live_tree(node.get("children"))


def _live_place(
    nodes: list[BuiltNode] | None, node_id: object, parent: BuiltNode | None = None
) -> tuple[list[BuiltNode], int, BuiltNode | None] | None:
    """The list that holds the node `node_id` at any depth, its index there and the
    parent that holds the list, or None at the top."""
    for index, node in enumerate(nodes or []):
        if node.get("id") == node_id:
            assert nodes is not None  # The loop found the node in it.
            return nodes, index, parent
        if isinstance(node.get("children"), list):
            if (found := _live_place(node["children"], node_id, node)) is not None:
                return found
    return None


def _checked_live_node(node: object) -> None:
    """Refuse the patch when node `node` breaks its own rules after an op."""
    if node is not None and (fault := live_node_fault(node, is_declaration=False)):
        raise ValueError(PATCH_REFUSAL + fault)


def apply_live_ops(
    view: BuiltNode,
    ops: list[BuiltNode],
    *,
    kept: Callable[[BuiltNode], BuiltNode],
    at: int,
    author: JSONObject | None = None,
) -> list[BuiltNode | None]:
    """Apply the ops of a live patch that `live_patch_refusal` accepted to `view` in
    place, as every host applies them, then check the patched view. `kept` gives an
    added node as the host keeps it; `at` is the time of a log entry or a message.
    `author` is the owner that the host writes on each message of a thread op, by
    default the agent. Answer what each op wrote, for a transcript: the node, the
    log entry, or None.

    A ValueError carries the refusal text. The view can be part changed then, so
    give a copy.

    The check order is the same in every host: after each op, the node that it
    changed, and for `add-node` or `remove-node` also the parent that holds the node;
    the first fault refuses. After the last op, the view faults."""
    written: list[BuiltNode | None] = []
    for op in ops:
        name = op.get("op")
        if name == "add-node":
            if fault := live_node_fault(op.get("node_spec")):
                raise ValueError(PATCH_REFUSAL + fault)
            node = kept(deepcopy_json(op["node_spec"]))
            after = op.get("after")
            found = _live_place(view["nodes"], after)
            if after is not None and found is None:
                raise ValueError(
                    PATCH_REFUSAL
                    + fault_text(
                        node.get("id"),
                        [named_line("/after", "missing_after", {"after": after})],
                    )
                )
            siblings, index, parent = (
                (view["nodes"], len(view["nodes"]), None)
                if found is None
                else (found[0], found[1] + 1, found[2])
            )
            siblings.insert(index, node)
            _checked_live_node(parent)
            written.append(node)
        elif name == "shortcuts":
            if op.get("shortcuts"):
                view["shortcuts"] = deepcopy_json(op["shortcuts"])
            else:
                view.pop("shortcuts", None)
            written.append(None)
        elif name == "log":
            written.append(append_log(view, op, at=at, source="app"))
        elif name == "agent-note":
            if op["text"].strip():
                view["agent_note"] = op["text"].strip()
            else:
                view.pop("agent_note", None)
            written.append(None)
        elif name == "remove-node":
            # To remove a node that is not there changes nothing.
            found = _live_place(view["nodes"], op.get("node_id"))
            written.append(found[0].pop(found[1]) if found is not None else None)
            _checked_live_node(found[2] if found is not None else None)
        else:
            found = _live_place(view["nodes"], op.get("node_id"))
            if found is None:
                ids = [one.get("id") for one in _live_tree(view["nodes"])]
                raise ValueError(missing_node_text(op.get("node_id"), ids))
            siblings, index, _ = found
            try:
                siblings[index] = apply_live_node_op(
                    siblings[index], op, author=author, at=at
                )
            except ValueError as error:
                raise ValueError(PATCH_REFUSAL + str(error)) from None
            _checked_live_node(siblings[index])
            written.append(siblings[index])
    if lines := live_view_faults(view, is_declaration=False).view:
        raise ValueError(PATCH_REFUSAL + view_fault_text(lines))
    return written


def live_view_faults(view: object, *, is_declaration: bool = True) -> ViewFaults:
    """Check live wire view `view` as every host does, on a copy.

    A view line refuses the whole view: not a map, a view key that the schema
    refuses, a top node that is no map or has no id, two nodes with one id, too
    many nodes or too many picture bytes. Else each node that breaks its own rules
    maps its id to its fault text. With `is_declaration`, the keys that only the
    host writes are faults.
    """
    if not isinstance(view, dict):
        return ViewFaults([named_line("/", "view_not_map")], {})
    try:
        # The check reads what crosses the wire: a tuple is sent as a list.
        sent: BuiltNode = deepcopy_json(view)
    except (TypeError, ValueError):
        return ViewFaults([named_line("/", "view_not_json")], {})
    if "channel_id" in view and "channel_ids" not in view:
        sent["channel_ids"] = [sent.pop("channel_id")]
    nodes = sent.get("nodes")
    if isinstance(nodes, list):
        nodes = [fill_live_node(node) for node in nodes]
    stamped = {
        **_VIEW_STAMPS,
        **{k: v for k, v in sent.items() if k != "nodes"},
        # Each node is checked on its own; here the view only counts them.
        "nodes": [{"id": "node", "type": "divider"} for _ in nodes]
        if isinstance(nodes, list)
        else nodes,
    }
    if _non_finite_paths(stamped):
        lines = [named_line("/", "view_not_json")]
    else:
        lines = [
            line
            for line in _explain_lines("view", "live_view", stamped)
            if not re.match(r"^/nodes/\d+ ", line)
        ]
    if isinstance(nodes, list):
        for i, node in enumerate(nodes):
            if not isinstance(node, dict):
                lines.append(named_line(f"/nodes/{i}", "node_not_map"))
            elif not (isinstance(node.get("id"), str) and node["id"].strip()):
                lines.append(named_line(f"/nodes/{i}", "node_needs_id"))
    if is_declaration:
        properties = definition("view", "live_view")["properties"]
        lines += [
            named_line(f"/{key}", "read_only")
            for key, rule in sorted(properties.items())
            if rule.get("readOnly") and key in sent
        ]
    shortcuts = _shortcut_lines(sent, nodes) + _header_lines(sent, nodes)
    # A shortcut rule names the problem of its path; the oneOf line says less.
    covered = {line.split(" - ", 1)[0] for line in shortcuts}
    lines = [
        line
        for line in lines
        if not (line.endswith("(oneOf)") and line.split(" - ", 1)[0] in covered)
    ]
    lines += shortcuts
    tree = list(_wire_tree(nodes, commands=False))
    if (one := _repeated(node.get("id") for node in _wire_tree(nodes))) is not None:
        lines.append(named_line("/nodes", "repeated_node_id", {"id": one}))
    most = definition("view", "live_view")["x-vis-max-nodes"]
    if len(tree) > most:
        lines.append(
            named_line("/nodes", "too_many_nodes", {"count": len(tree), "limit": most})
        )
    total = sum(node_picture_bytes(node) for node in tree)
    budget = definition("view", "live_view")["x-vis-max-picture-bytes"]
    if total > budget:
        lines.append(
            named_line("/nodes", "picture_budget", {"count": total, "limit": budget})
        )
    total = sum(node_media_bytes(node) for node in tree)
    budget = definition("view", "live_view")["x-vis-max-media-bytes"]
    if total > budget:
        lines.append(
            named_line("/nodes", "media_budget", {"count": total, "limit": budget})
        )
    if lines:
        return ViewFaults(sorted(set(lines)), {})
    found: dict[str, str] = {}
    broken: set[object] = set()

    def walk(node: BuiltNode) -> None:
        node_lines = live_node_lines(node, is_declaration=is_declaration)
        if node_lines:
            found[node["id"]] = fault_text(node["id"], node_lines)
            broken.update(one.get("id") for one in _wire_tree([node]))
        elif is_layout(node.get("type")):
            for child in node.get("children") or []:
                if isinstance(child, dict):
                    walk(child)

    for node in nodes or []:
        walk(node)
    dropped = tuple(
        Dropped(
            shortcut.get("key"),
            shortcut.get("node_id"),
            named_line(
                f"/shortcuts/{index}",
                "shortcut_dropped",
                {"id": _value_text(shortcut.get("node_id"))},
            ),
        )
        for index, shortcut in enumerate(sent.get("shortcuts") or [])
        if isinstance(shortcut, dict) and shortcut.get("node_id") in broken
    )
    return ViewFaults([], found, dropped)
