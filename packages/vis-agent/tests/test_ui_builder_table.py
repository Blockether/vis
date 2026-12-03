"""The builders in the view schema match the Python SDK."""

import base64
import inspect
import json
import pickle
import re
import subprocess
import sys
from pathlib import Path
from typing import Any, get_type_hints

import pytest
from blockether.vis import _contracts, _ui_generated, ui

# A one-pixel image with a real header.
PNG = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAACklEQVR42mNgAAAAAgABSK+kcQAAAABJRU5ErkJggg=="

# Give valid items to builders that also check their children.
ITEMS = {
    "vis.ui.board": {"id": "todo", "title": "To do"},
    "vis.ui.canvas": {"id": "card", "title": "Card"},
    "vis.ui.table": {"id": "column", "label": "Column"},
    "vis.ui.timeline": {"id": "lane", "label": "Lane", "start": 0},
    "vis.ui.select": "one",
    "vis.ui.toggle": {"value": "one", "label": "One"},
}


def _rows():
    schema = _contracts.schema("view")["$defs"]
    owners = [*schema.values(), *schema["component"]["oneOf"]]
    return sorted(
        (row for owner in owners for row in owner.get("x-vis-builder", [])),
        key=lambda row: row["name"],
    )


def _python_notes() -> dict[str, str]:
    descriptor = Path(__file__).resolve().parents[3] / "resources/vis-guest/python.edn"
    text = descriptor.read_text(encoding="utf-8")
    notes = text.split(":builder-notes", 1)[1]
    quoted = r'"(?:[^"\\]|\\.)*"'
    pairs = re.findall(rf"({quoted})\s+({quoted})", notes)
    return {json.loads(path): json.loads(note) for path, note in pairs}


PYTHON_NOTES = _python_notes()


def _sample(field, path) -> Any:
    mode, key = field["coerce"], field["field"]
    if mode in {"vector", "toggle-options"}:
        return [ITEMS.get(path, {"id": "child", "type": "paragraph", "text": "Text"})]
    if mode == "cells":
        return ["one"]
    if mode == "float-vectors":
        return [[0.0, 0.0, 0.0]]
    if mode == "int-vectors":
        return [[0, 0, 0]]
    if key in {"width", "height"}:
        return 12
    if key == "node":
        return {"id": "child", "type": "image"}
    if key == "source" and path == "vis.ui.media":
        return "https://example.test/clip.mp3"
    return "one"


def test_builder_paths_are_unique():
    paths = [row["name"] for row in _rows()]
    assert len(set(paths)) == len(paths) == 65


def test_python_note_paths_name_builders():
    paths = {row["name"] for row in _rows()}
    assert PYTHON_NOTES and PYTHON_NOTES.keys() <= paths


def test_generated_builders_can_load_before_ui():
    subprocess.run(
        [
            sys.executable,
            "-c",
            "from typing import get_type_hints\n"
            "import sys\n"
            "from blockether.vis import _ui_generated\n"
            "assert 'blockether.vis.ui' not in sys.modules\n"
            "for name, builder in vars(_ui_generated).items():\n"
            "    if name.startswith(('_ui_', '_toggle_option')):\n"
            "        get_type_hints(builder)\n",
        ],
        check=True,
    )


def test_shared_types_keep_their_public_identity():
    for cls in (
        ui.BoardIssueFields,
        ui.CanvasItemFields,
        ui.CanvasItemOptions,
        ui.CanvasValue,
        ui.CanvasCardFields,
    ):
        assert cls.__module__ == "blockether.vis.ui"
        assert cls.__qualname__ == cls.__name__
        assert repr(cls) == f"<class 'blockether.vis.ui.{cls.__name__}'>"
        assert pickle.loads(pickle.dumps(cls)) is cls
    edge = ui.canvas.edge("step")
    assert type(edge) is ui.CanvasValue
    restored = pickle.loads(pickle.dumps(edge))
    assert ui.CanvasValue.checked(restored, "edge")
    assert repr(restored) == repr(edge)


@pytest.mark.parametrize("row", _rows(), ids=lambda row: row["name"])
def test_python_builder_matches_view_schema(row):
    path = row["name"]
    build: Any = ui
    for part in path.split(".")[2:]:
        build = getattr(build, part)
    assert callable(build)
    function = inspect.getattr_static(type(build), "__call__")
    implementation = function.__func__ if isinstance(function, staticmethod) else build
    assert inspect.getmodule(implementation) is _ui_generated
    doc = inspect.getdoc(implementation)
    assert doc is not None
    expected_doc = [row["doc"], PYTHON_NOTES.get(path, "")]
    assert doc.split() == "\n\n".join(expected_doc).split()
    signature = inspect.signature(build)
    annotations = [p.annotation for p in signature.parameters.values()]
    for annotation in [*annotations, signature.return_annotation]:
        assert "_vis." not in str(annotation)
        assert "blockether." not in str(annotation)
    assert (
        get_type_hints(implementation).keys() == implementation.__annotations__.keys()
    )
    if path == "vis.ui.picture.type":
        assert build(base64.b64decode(PNG)) == "image/png"
        return

    primary = "q" if path == "vis.ui.app.shortcut" else "n1"
    args: list[Any] = [primary]
    kwargs = {}
    primary_field = next(iter(row.get("copy_id", [])), row.get("primary", "id"))
    expected = {primary_field: primary, **row.get("fixed", {})}
    picture = path in {"vis.ui.image", "vis.ui.picture", "vis.ui.canvas.picture"}
    if picture:
        expected.update(media_type="image/png", data=PNG, width=1, height=1)
        if primary_field == "source":
            args[0] = base64.b64decode(PNG)
            del expected[primary_field]
    if "type" in row:
        expected["type"] = row["type"]
    for key, value in row.get("defaults", {}).items():
        expected[key] = primary if value == "$primary" else value
    if path == "vis.ui.media":
        kwargs["kind"] = expected["kind"] = "audio"
    for field in row["fields"]:
        key = field["field"]
        value = _sample(field, path)
        expected_value = value
        if "item_defaults" in field:
            schema = _contracts.definition("view", field["item_defaults"])
            defaults = {
                key: schema["properties"][key]["default"]
                for key in schema["required"]
                if "default" in schema["properties"][key]
            }
            expected_value = [{**defaults, **one} for one in value]
        if key == "source" and picture:
            value = base64.b64decode(PNG)
        else:
            expected["url" if key == "source" else key] = expected_value
        match field.get("python"):
            case "keyword":
                kwargs[key] = value
            case "spread":
                args.extend(value)
            case _:
                args.append(value)
    actual = build(*args, **kwargs)
    assert isinstance(actual, dict)
    assert {key: actual[key] for key in expected} == expected
    if "copy_id" in row:
        assert "id" not in actual
