"""Check local references without compiling or fetching publisher schemas."""

from __future__ import annotations

import json
from collections.abc import Iterator
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    from ._contracts import SchemaChildren
    from ._extension_contract import ExtensionDeclaration

_PREFIX = "#/$defs/"


def _refs(root: object, shape: SchemaChildren, descend: bool) -> Iterator[str]:
    pending = [root]
    while pending:
        node = pending.pop()
        if not isinstance(node, dict):
            continue
        ref = node.get("$ref", "")
        if ref.startswith(_PREFIX):
            yield ref
        for children in (
            (shape["same"], shape["other"]) if descend else (shape["same"],)
        ):
            pending.extend(node[key] for key in children["single"] if key in node)
            for key in children["array"]:
                pending.extend(node.get(key, ()))
            for key in children["map"]:
                pending.extend(node.get(key, {}).values())


def problem(value: ExtensionDeclaration, shape: SchemaChildren) -> str | None:
    """The first missing package reference or cycle, after schema shape validation."""
    definitions = value.get("$defs", {})
    rows = [(f"Tool {row['id']}", row["result"]) for row in value["tools"]]
    rows.extend(
        (f"Tool {group['namespace']}.{row['id']}", row["result"])
        for group in value.get("groups", ())
        for row in group["methods"]
    )
    rows.extend(
        (f"Definition {name}", definitions[name]) for name in sorted(definitions)
    )
    for owner, schema in rows:
        for ref in _refs(schema, shape, True):
            if ref[len(_PREFIX) :] not in definitions:
                return f"{owner} has no package definition for {json.dumps(ref)}."
    active: set[str] = set()
    done: set[str] = set()

    def cycle(name: str) -> str | None:
        if name in done:
            return None
        active.add(name)
        for ref in _refs(definitions[name], shape, False):
            target = ref[len(_PREFIX) :]
            if target in active:
                return f"Definition {name} has a reference cycle at {json.dumps(ref)}."
            if issue := cycle(target):
                return issue
        active.remove(name)
        done.add(name)
        return None

    for name in sorted(definitions):
        if issue := cycle(name):
            return issue
    return None
