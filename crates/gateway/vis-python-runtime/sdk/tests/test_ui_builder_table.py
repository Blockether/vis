"""The SDK builders match the view schema."""

import base64
import inspect
import json
import pickle
import subprocess
import sys
from pathlib import Path
from typing import Any, get_type_hints

import pytest
from blockether.vis import _contracts, _ui_generated, _ui_runtime, ui

# A one-pixel image with a real header.
PNG = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAACklEQVR42mNgAAAAAgABSK+kcQAAAABJRU5ErkJggg=="

# Give valid items to builders that also check their children.
ITEMS = {
    "vis.ui.canvas": {"id": "card", "title": "Card"},
    "vis.ui.table": {"id": "column", "label": "Column"},
    "vis.ui.timeline": {"id": "lane", "label": "Lane", "start": 0, "tone": "ok"},
    "vis.ui.select": "one",
    "vis.ui.toggle": {"value": "one", "label": "One"},
}


def _rows():
    return _ui_runtime.builder_data()["builders"]


def _python_notes() -> dict[str, str]:
    notes = Path(__file__).with_name("ui-builder-notes.json")
    return json.loads(notes.read_text(encoding="utf-8"))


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


@pytest.mark.parametrize(
    ("kind", "builder", "options"),
    [
        ("checkbox", ui.checkbox, ui.InputOptions),
        ("datetime", ui.datetime, ui.DatetimeOptions),
        ("multiline", ui.multiline, ui.TextOptions),
        ("otp", ui.otp, ui.TextOptions),
        ("password", ui.password, ui.TextOptions),
        ("plaintext", ui.plaintext, ui.PlaintextOptions),
        ("range", ui.slider, ui.SliderOptions),
        ("select", ui.select, ui.InputOptions),
        ("toggle", ui.toggle, ui.FieldOptions),
    ],
)
def test_the_options_of_a_field_are_the_fields_of_its_node(kind, builder, options):
    nodes = _contracts.definition("view", "component")["oneOf"]
    node = next(
        node for node in nodes if node["properties"]["type"].get("const") == kind
    )
    given = {name for name in inspect.signature(builder).parameters if name != "spec"}
    fields = node["properties"].keys() - {"type", "is_secret"}
    assert options.__annotations__.keys() == fields - given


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
    if path == "vis.ui.each":
        args.extend([[], "/id"])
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
        parameter = signature.parameters.get(key)
        is_spread = parameter is not None and parameter.kind is parameter.VAR_POSITIONAL
        match field.get("python") or ("spread" if is_spread else None):
            case "keyword":
                kwargs[key] = value
            case "spread":
                args.extend(value)
            case _:
                args.append(value)
    if "type" in row:
        logic = {"when": False, "bind": {"label": "bound"}, "hint": "Help"}
        kwargs.update(logic)
        expected.update(logic)
    actual = build(*args, **kwargs)
    assert isinstance(actual, dict)
    if path == "vis.ui.heading":
        assert "level" not in actual
        assert _contracts.fill_live_node(actual)["level"] == expected.pop("level")
    assert {key: actual[key] for key in expected} == expected
    if "type" in row:
        shape = _contracts.component_variant(row["type"])
        assert shape is not None
        properties = shape[1]["properties"]
        assert properties["type"]["const"] == row["type"]
    else:
        shape = _contracts.rule("view", row["shape"])
        properties = shape.get("properties")
    if properties is not None:
        assert actual.keys() <= properties.keys()
    else:
        _contracts.validate("view", row["shape"], dict(actual))
    if "copy_id" in row:
        assert "id" not in actual
