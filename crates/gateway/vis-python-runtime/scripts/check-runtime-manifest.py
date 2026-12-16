"""Validate the staged manifest against the workspace Vis contract."""

import json
import sys
from pathlib import Path

from jsonschema import Draft202012Validator, ValidationError, validators
from referencing import Registry, Resource


def max_bytes(_validator, limit, value, _schema):
    if isinstance(value, str) and len(value.encode("utf-8")) > limit:
        yield ValidationError(f"Use at most {limit} UTF-8 bytes.")


def load(path):
    return json.loads(path.read_text(encoding="utf-8"))


runtime = Path(__file__).resolve().parents[1]
root = Path(sys.argv[1])
schema_dir = runtime.parents[2] / "contract/schema"
schemas = [load(schema_dir / name) for name in ("runtime-package.json", "common.json")]
registry = Registry().with_resources(
    (schema["$id"], Resource.from_contents(schema)) for schema in schemas
)
validator = validators.extend(Draft202012Validator, {"x-vis-max-bytes": max_bytes})
manifest = load(root / "vis-runtime.json")
validator(schemas[0], registry=registry).validate(manifest)
assert manifest["version"] == (runtime / "VIS_PYTHON_VERSION").read_text().strip()
for name in ("tool.txt", "core.txt", "capabilities.txt"):
    assert not (root / name).exists(), name
