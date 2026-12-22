#!/usr/bin/env python3
"""Check that the SDK, gateway, manual and extension imports agree."""

from __future__ import annotations

import argparse
import ast
import fnmatch
import importlib
import inspect
import json
import re
import subprocess
import sys
from collections.abc import Iterable, Iterator
from functools import cache
from pathlib import Path
from types import ModuleType
from typing import Any

from jsonschema import Draft202012Validator

SDK_ROOT = Path(__file__).resolve().parent
ROOT = SDK_ROOT.parents[3]
SDK = "blockether.vis"
CONTRACTS = ROOT / "contract/schema"
PACKAGE = SDK_ROOT / "src/blockether/vis"
RULES = tuple(range(1, 12))
# Manual pages that rule 9 reads in addition to the *-api.md pages.
API_PAGES = frozenset({"live-views.md", "components.md", "jail.md"})
PATH_FIELD = re.compile(r"(?:^|/)(?:[:*])([^/]+)")
ROUTE_DOC = re.compile(r"(GET|POST|PUT|PATCH|DELETE) (/\S+)")
REMOVED_MODULES = frozenset(
    "extension engine sessions shells groups models attachments views notice bus log ctx".split()
)
REMOVED_ROOT = REMOVED_MODULES | {
    "session",
    "ShellFuture",
    "GatewayClient",
    "HttpLocalEngineClient",
    "StdioEngineClient",
}
REMOVED_DOC_NAMES = re.compile(
    # Skip file names (`sessions.md`, `vis.yml`) and the entry point group `vis.extensions`.
    r"(?<![\w./-])(?:(?:vis\.(?:shells|sessions|groups|models|attachments|views|notice|bus|log|ctx)\.|views\.(?:ask|open)\b|ctx\.workspace\.|blockether\.vis\.engine\b|LiveAttachment\.reply\b)|"
    r"(?:ShellFuture|GatewayClient|HttpLocalEngineClient|StdioEngineClient)\b)"
)
# The first-party repositories, each a directory under the home directory.
SIBLINGS = (
    "vis-optmem",
    "vis-reel",
    "vis-podcaster",
    "vis-decisions",
    "vis-everystate",
    "spel",
    "vis-lang-interface",
)
GATEWAY_SCOPES = {"global", "session", "extension"}
LEGACY_FIXTURE = CONTRACTS.parent / "fixtures/sdk-legacy-v0.7.3.json"
LEGACY_REVISION = "e9fcbc8233c65ca3d0959ed10b52925e935cf902"
LEGACY_CLASSES = ("LiveView", "LiveAttachment")


@cache
def schema(name: str) -> dict[str, Any]:
    """Read a schema from this checkout, not an installed wheel."""
    return json.loads((CONTRACTS / f"{name}.json").read_text(encoding="utf-8"))


def operation_routes(op: dict[str, Any]) -> Iterator[str]:
    if op["route"] is not None:
        yield op["route"]
    yield from op.get("related_routes", ())
    if alternate := op.get("script_session_route"):
        yield alternate


def gateway_routes() -> dict[str, tuple[str, dict[str, Any]]]:
    return {
        f"{method.upper()} {route['path']}": (route["audience"], meta)
        for route in schema("gateway")["x-vis-routes"]
        for method, meta in route["operations"].items()
    }


def schema_ref(name: str, home: str) -> tuple[dict[str, Any], str]:
    file, separator, pointer = name.partition("#")
    if separator:
        namespace = file.removesuffix(".json") if file else home
    else:
        namespace, pointer = home, f"/$defs/{name}"
    node = schema(namespace)
    for part in pointer.removeprefix("/").split("/") if pointer else ():
        node = node[part.replace("~1", "/").replace("~0", "~")]
    return node, namespace


def required_fields(node: dict[str, Any], home: str) -> set[str]:
    """Find unconditional required keys, including those common to union branches."""
    found = set(node.get("required", ()))
    if ref := node.get("$ref"):
        found.update(required_fields(*schema_ref(ref, home)))
    for branch in node.get("allOf", ()):
        found.update(required_fields(branch, home))
    for union in ("anyOf", "oneOf"):
        if branches := node.get(union):
            found.update(
                set.intersection(*(required_fields(b, home) for b in branches))
            )
    return found


def route_errors(op: dict[str, Any], route: str, meta: dict[str, Any]) -> Iterator[str]:
    """Check the sources and required fields of the primary gateway request."""
    path = set(PATH_FIELD.findall(route.split(" ", 1)[1]))
    mapped_path = set(op["path"])
    for field in sorted(path - mapped_path):
        yield f"{route} has no source for path parameter {field}"
    for field in sorted(mapped_path - path):
        yield f"{route} has no path parameter {field}"
    params = set(op["params"])
    derived = op.get("derived", {})
    sources = params | set(op.get("defaults", {})) | set(derived) | {"session", "owner"}
    for field, derivation in sorted(derived.items()):
        if missing := set(derivation) - params:
            yield f"{field} derives from missing parameters: {', '.join(sorted(missing))}"
    body = op["body"] or []
    fields: set[str] = {
        *op["path"].values(),
        *op["query"],
        *body,
        *([op["body_value"]] if "body_value" in op else []),
    }
    for field in sorted(fields):
        if field not in sources and not (
            op["kind"] == "method" and field.startswith("self.")
        ):
            yield f"{route} maps unknown argument {field}"
    rename = op.get("rename", {})
    query = {rename.get(field, field) for field in op["query"]}
    required_query = {
        p["name"]
        for p in meta.get("parameters", ())
        if p["in"] == "query" and p.get("required")
    }
    for field in sorted(required_query - query):
        yield f"{route} requires query field {field}"
    has_body = op["body"] is not None or "body_value" in op
    if meta.get("request") == "none" and has_body:
        yield f"{route} does not take a request body"
    if (
        meta.get("request") in {"json", "binary"}
        and meta.get("body_required", True)
        and not has_body
    ):
        yield f"{route} requires a request body"
    if "body_value" not in op and (request := meta.get("request_schema")):
        required = required_fields(*schema_ref(request, "gateway"))
        supplied = {rename.get(field, field) for field in body}
        for field in sorted(required - supplied):
            yield f"{route} requires request field {field}"


@cache
def served_routes() -> frozenset[str]:
    """The wire routes that a dedicated method of `Routes` already sends."""
    from blockether.vis import Client

    client = Client.gateway("http://127.0.0.1:1")
    served = set()
    for _, method in inspect.getmembers(client.routes, inspect.ismethod):
        match = ROUTE_DOC.match(inspect.getdoc(method) or "")
        if match:
            served.add(" ".join(match.groups()))
    client.close()
    return frozenset(served)


def route_checks(rule: int, table: dict[str, Any]) -> Iterator[tuple[str, str]]:
    gateway = gateway_routes()
    ops = table["operations"]
    if rule == 6:
        used = {route for op in ops for route in operation_routes(op)}
        low_level = set(table["low_level_routes"])
        sdk_routes = {
            route for route, (audience, _) in gateway.items() if audience == "sdk"
        }
        for route in sorted(sdk_routes - used - low_level - served_routes()):
            yield route, "SDK route has no operation and is not low level"
        for route in sorted(low_level - sdk_routes):
            yield route, "low-level route is not an SDK route"
        for route in sorted(low_level & used):
            yield route, "shared route is also listed as low level"
        return
    for op in ops:
        name = op["id"]
        if rule == 8:
            needs_route = op["scope"] in GATEWAY_SCOPES
            if op["route"] is None and needs_route:
                yield name, f"scope {op['scope']} requires a route"
            if op["route"] is not None and not needs_route:
                yield name, f"scope {op['scope']} must not have a route"
            continue
        if rule == 7 and (
            name in table["host_denied"] or op.get("host_mode") == "door"
        ):
            continue
        for route in operation_routes(op):
            if route not in gateway:
                yield name, f"{route} is missing from gateway.json"
                continue
            _, meta = gateway[route]
            if rule == 5 and route == op["route"]:
                yield from ((name, error) for error in route_errors(op, route, meta))
            if rule == 7 and op["scope"] in GATEWAY_SCOPES:
                actual = meta.get("extension")
                expected = op.get("host_mode") if route == op["route"] else None
                if route == op.get("script_session_route"):
                    if actual in {"background", "callback", "created"}:
                        yield name, f"{route} is script-only but has extension access"
                elif actual not in {"background", "callback", "created"}:
                    yield name, f"{route} has no extension access"
                elif expected and actual != expected:
                    yield name, f"{route} host mode {actual} does not match {expected}"


def import_surface() -> tuple[ModuleType, ModuleType]:
    return importlib.import_module(SDK), importlib.import_module(f"{SDK}.aio")


def resolve(module: ModuleType, name: str) -> Any:
    target: Any = module
    for part in name.split("."):
        target = (
            getattr(target, part)
            if isinstance(target, ModuleType)
            else inspect.getattr_static(target, part)
        )
    if isinstance(target, (classmethod, staticmethod)):
        return target.__func__
    if isinstance(target, property):
        return target.fget
    return target


def public_operation(module: ModuleType, name: str) -> Any:
    target: Any = module
    for part in name.split("."):
        if isinstance(target, ModuleType) and part not in getattr(
            target, "__all__", ()
        ):
            raise AttributeError(part)
        target = resolve(target, part)
    if not callable(target):
        raise AttributeError(name)
    return target


def public_name(module: ModuleType, name: str) -> Any:
    target: Any = module
    for part in name.split("."):
        if isinstance(target, ModuleType) and part not in getattr(
            target, "__all__", ()
        ):
            raise AttributeError(part)
        target = resolve(target, part)
    return target


def legacy_fixture() -> dict[str, Any]:
    """Extract the public names from the pinned release sources in Git."""
    result: dict[str, Any] = {"revision": LEGACY_REVISION, "members": {}}

    def source_nodes(path: str) -> list[ast.stmt]:
        source = subprocess.check_output(
            [
                "git",
                "show",
                f"{LEGACY_REVISION}:packages/vis-agent/src/blockether/vis/{path}",
            ],
            cwd=ROOT,
        )
        return ast.parse(source, filename=path).body

    for module, path in (
        ("extension", "extension.py"),
        ("engine", "engine/__init__.py"),
    ):
        nodes = source_nodes(path)
        exports = next(
            ast.literal_eval(node.value)
            for node in nodes
            if isinstance(node, ast.Assign)
            and any(
                isinstance(target, ast.Name) and target.id == "__all__"
                for target in node.targets
            )
        )
        result[module] = sorted(exports, key=lambda name: (name.casefold(), name))
        for node in nodes:
            if isinstance(node, ast.ClassDef) and node.name in LEGACY_CLASSES:
                result["members"][node.name] = sorted(
                    member.name
                    for member in node.body
                    if isinstance(member, (ast.FunctionDef, ast.AsyncFunctionDef))
                    and not member.name.startswith("_")
                )
    # Track the convenience method that has a separate migration note.
    attachment = next(
        node
        for node in source_nodes("engine/_client.py")
        if isinstance(node, ast.ClassDef) and node.name == "Attachment"
    )
    result["members"]["engine.Attachment"] = [
        member.name
        for member in attachment.body
        if isinstance(member, ast.FunctionDef) and member.name == "text"
    ]
    return result


@cache
def legacy_names() -> frozenset[str]:
    """Read the exports from the frozen v0.7.3 release fixture."""
    source = json.loads(LEGACY_FIXTURE.read_text(encoding="utf-8"))
    return frozenset(
        [*source["extension"], *(f"engine.{name}" for name in source["engine"])]
        + [
            f"{cls}.{member}"
            for cls, members in source["members"].items()
            for member in members
        ]
    )


def legacy_checks(table: dict[str, Any]) -> Iterator[tuple[str, str]]:
    rows = table["legacy"]
    names = legacy_names()
    for name in sorted(names - rows.keys()):
        yield name, "v0.7 name has no row in the sdk.json legacy table"
    for name in sorted(rows.keys() - names):
        if not rows[name].get("pre_release"):
            yield name, "legacy row names no v0.7 name"
    root, _ = import_surface()
    for name, row in sorted(rows.items()):
        if "to" in row:
            try:
                public_name(root, row["to"])
            except AttributeError:
                yield name, f"v0.8.0 home {row['to']} is not public"


def parameters(target: Any, kind: str) -> tuple[inspect.Parameter, ...]:
    signature = tuple(inspect.signature(target).parameters.values())
    if (
        kind in {"method", "classmethod"}
        and signature
        and signature[0].name in {"self", "cls"}
    ):
        return signature[1:]
    return signature


def normalized_annotation(value: Any) -> Any:
    if value is inspect.Parameter.empty:
        return value
    annotation = value if isinstance(value, str) else inspect.formatannotation(value)
    for prefix in ("Awaitable[", "typing.Awaitable[", "collections.abc.Awaitable["):
        if annotation.startswith(prefix) and annotation.endswith("]"):
            annotation = annotation[len(prefix) : -1]
            break
    return annotation


def public_names(
    module: ModuleType, prefix: str = "", lineage: frozenset[int] = frozenset()
) -> Iterator[str]:
    if id(module) in lineage:
        return
    for name in getattr(module, "__all__", ()):
        qualified = f"{prefix}{name}"
        yield qualified
        try:
            member = resolve(module, name)
        except AttributeError:
            continue
        if (
            isinstance(member, ModuleType)
            and (ns := member.__name__).startswith(f"{SDK}.")
            and ns != f"{SDK}.aio"
        ):
            yield from public_names(member, f"{qualified}.", lineage | {id(module)})


def surface_checks(rule: int, table: dict[str, Any]) -> Iterator[tuple[str, str]]:
    try:
        sync, aio = import_surface()
    except Exception as error:
        yield SDK, f"cannot import SDK surface: {error}"
        return
    if rule == 4:
        ops = {op["id"] for op in table["operations"]}
        for module in (sync, aio):
            for name in sorted(set(public_names(module))):
                if name not in ops and not any(
                    fnmatch.fnmatchcase(name, pattern) for pattern in table["local"]
                ):
                    yield (
                        f"{module.__name__}.{name}",
                        "public export is not an operation or a local name",
                    )
                try:
                    resolve(module, name)
                except AttributeError:
                    yield f"{module.__name__}.{name}", "export is not defined"
        return
    for op in table["operations"]:
        name = op["id"]
        members = []
        for module in (sync, aio):
            try:
                members.append(public_operation(module, name))
            except AttributeError:
                if rule == 1:
                    yield f"{module.__name__}.{name}", "operation is missing"
        if len(members) != 2:
            if rule != 1:
                yield name, "cannot check a missing public operation"
            continue
        if rule == 1:
            continue
        try:
            left, right = (parameters(member, op["kind"]) for member in members)
        except (TypeError, ValueError) as error:
            yield name, f"cannot read signature: {error}"
            continue
        if rule == 2:
            lhs = tuple(
                p.replace(annotation=normalized_annotation(p.annotation)) for p in left
            )
            rhs = tuple(
                p.replace(annotation=normalized_annotation(p.annotation)) for p in right
            )
            if lhs != rhs:
                yield (
                    name,
                    f"sync {inspect.Signature(lhs)} differs from aio {inspect.Signature(rhs)}",
                )
            twin = members[1]
            if op["scope"] in GATEWAY_SCOPES and not (
                inspect.iscoroutinefunction(twin)
                or inspect.isasyncgenfunction(twin)
                or (op.get("stream") and getattr(twin, "__vis_async_stream__", False))
                or (
                    op["kind"] == "constructor"
                    and inspect.isclass(twin)
                    and hasattr(twin, "__await__")
                )
            ):
                yield name, "aio operation does not return work asynchronously"
        if rule == 3:
            expected = op["params"]
            for flavor, params in (("sync", left), ("aio", right)):
                actual = [p.name for p in params]
                if actual != expected:
                    yield name, f"{flavor} parameters {actual} do not match {expected}"


def old_prose_names(path: Path, text: str, start: int = 1) -> Iterator[tuple[str, str]]:
    for line_number, line in enumerate(text.splitlines(), start):
        for match in REMOVED_DOC_NAMES.finditer(line):
            yield (
                f"{path.relative_to(ROOT) if path.is_relative_to(ROOT) else path}:{line_number}",
                f"old SDK name {match.group()!r}",
            )


def is_api_page(page: Path) -> bool:
    """A reference page of the manual. The ui builders are on live-views.md and components.md."""
    return page.name.endswith("-api.md") or page.name in API_PAGES


def docs_checks(table: dict[str, Any]) -> Iterator[tuple[str, str]]:
    manual = ROOT / "resources/vis-docs"
    pages = sorted(manual.glob("*.md"))
    docs = [page.read_text(encoding="utf-8") for page in pages if is_api_page(page)]
    pages.extend(
        [PACKAGE.parents[2] / "README.md", *sorted((ROOT / "examples").rglob("*.md"))]
    )
    for page in pages:
        yield from old_prose_names(page, page.read_text(encoding="utf-8"))
    for path in sorted(PACKAGE.rglob("*.py")):
        tree = ast.parse(path.read_text(encoding="utf-8"))
        for node in ast.walk(tree):
            if not isinstance(
                node, (ast.Module, ast.ClassDef, ast.FunctionDef, ast.AsyncFunctionDef)
            ):
                continue
            if getattr(node, "name", "").startswith("_"):
                continue
            if text := ast.get_docstring(node, clean=False):
                yield from old_prose_names(path, text, node.body[0].lineno)
    document = "\n".join(docs)
    names = {op["id"] for op in table["operations"]}
    generated: set[str] = set()
    try:
        surface = import_surface()
        for module in surface:
            names.update(public_names(module))
        wire = importlib.import_module(f"{SDK}._types_generated")
        for name in names:
            try:
                member = resolve(surface[0], name)
            except AttributeError:
                continue
            # The published OpenAPI document describes the generated wire types.
            if getattr(wire, name.rpartition(".")[2], None) is member:
                generated.add(name)
    except Exception as error:
        yield SDK, f"cannot import public SDK names: {error}"
    for name in sorted(names - generated):
        if not re.search(rf"(?<![\w]){re.escape(name)}(?![\w])", document):
            yield name, "public SDK name is not documented in an API page of the manual"


SKIP_DIRS = {
    ".git",
    ".venv",
    "node_modules",
    "__pycache__",
    "target",
    "dist",
    "build",
    ".tox",
}
# The internals of vis-agent can use private implementation modules until migration ends.
INTERNAL = {PACKAGE / "extension.py", PACKAGE / "_outside.py"}


def python_files(root: Path, suffixes: tuple[str, ...] = (".py",)) -> Iterator[Path]:
    if (root / ".git").exists():
        paths = subprocess.check_output(
            [
                "git",
                "-C",
                str(root),
                "ls-files",
                "-z",
                "--cached",
                "--others",
                "--exclude-standard",
            ],
            text=True,
        )
        for name in sorted(set(paths.split("\0"))):
            path = root / name
            if path.suffix in suffixes and path.is_file():
                yield path
        return
    for directory, children, files in root.walk():
        children[:] = sorted(
            child
            for child in children
            if child not in SKIP_DIRS
            and not child.startswith((".venv-", ".pytest_cache"))
        )
        for name in sorted(files):
            if name.endswith(suffixes):
                yield directory / name


# Some sibling repos embed Python in source strings: scan their text.
EMBEDDED = (".clj", ".cljc", ".edn")
OLD_TEXT = re.compile(
    rf"{re.escape(SDK)}\.(?:{'|'.join(map(re.escape, sorted(REMOVED_MODULES)))})\b"
)


def text_checks(path: Path) -> Iterator[tuple[int, str]]:
    for number, line in enumerate(
        path.read_text(encoding="utf-8", errors="replace").splitlines(), 1
    ):
        if match := OLD_TEXT.search(line):
            yield number, f"old SDK import {match.group(0)} in embedded source"


def old_module(name: str) -> bool:
    return any(
        name == f"{SDK}.{module}" or name.startswith(f"{SDK}.{module}.")
        for module in REMOVED_MODULES
    )


def import_checks(path: Path) -> Iterator[tuple[int, str]]:
    try:
        parsed = ast.parse(path.read_bytes(), filename=str(path))
    except (OSError, SyntaxError) as error:
        yield getattr(error, "lineno", None) or 1, f"cannot scan Python file: {error}"
        return
    aliases: dict[str, str] = {}
    for node in ast.walk(parsed):
        if isinstance(node, ast.Import):
            for alias in node.names:
                if old_module(alias.name):
                    yield node.lineno, f"old SDK import {alias.name}"
                if alias.name == SDK and alias.asname:
                    aliases[alias.asname] = SDK
        elif isinstance(node, ast.ImportFrom) and node.level == 0 and node.module:
            if old_module(node.module):
                yield node.lineno, f"old SDK import {node.module}"
            for alias in node.names:
                if node.module == SDK and alias.name in REMOVED_ROOT:
                    yield node.lineno, f"old SDK import {node.module}.{alias.name}"
                if node.module == "blockether" and alias.name == "vis":
                    aliases[alias.asname or alias.name] = SDK
    for node in ast.walk(parsed):
        if not isinstance(node, ast.Attribute) or node.attr not in REMOVED_ROOT:
            continue
        if (isinstance(node.value, ast.Name) and node.value.id in aliases) or (
            isinstance(node.value, ast.Attribute)
            and node.value.attr == "vis"
            and isinstance(node.value.value, ast.Name)
            and node.value.value.id == "blockether"
        ):
            yield node.lineno, f"old SDK name {ast.unparse(node)}"


def migration_checks(siblings: bool, notes: list[str]) -> Iterator[tuple[str, str]]:
    scopes = [ROOT, SDK_ROOT]
    if siblings:
        for name in SIBLINGS:
            path = Path.home() / name
            if path.is_dir():
                scopes.append(path)
            else:
                notes.append(f"skip missing sibling {path}")
    for scope in scopes:
        for path in python_files(scope):
            if path in INTERNAL or PACKAGE / "engine" in path.parents:
                continue
            if (
                scope.name == "spel"
                and path.name != "extension.py"
                and "extensions" not in path.parts
            ):
                continue
            name = path.relative_to(ROOT) if path.is_relative_to(ROOT) else path
            for line, reason in import_checks(path):
                yield f"{name}:{line}", reason
        for path in python_files(scope, EMBEDDED):
            name = path.relative_to(ROOT) if path.is_relative_to(ROOT) else path
            for line, reason in text_checks(path):
                yield f"{name}:{line}", reason


def check(
    rules: Iterable[int] = RULES,
    *,
    siblings: bool = False,
    notes: list[str] | None = None,
) -> list[tuple[int, str, str]]:
    """Return (rule, name, reason) for each failure."""
    contract = schema("sdk")
    table = contract["x-vis-sdk"]
    Draft202012Validator.check_schema(contract)
    invalid = list(Draft202012Validator(contract).iter_errors(table))
    if invalid:
        return [
            (5, "/".join(map(str, error.absolute_path)) or "sdk.json", error.message)
            for error in invalid
        ]
    from blockether.vis._ops import _gateway_operations

    table = _gateway_operations(table, schema("gateway"))
    ids = [op["id"] for op in table["operations"]]
    if len(set(ids)) != len(ids):
        return [(5, "sdk.json", "operation ids must be unique")]
    denied = set(table["host_denied"])
    if unknown := denied - set(ids):
        return [(7, name, "unknown host-denied operation") for name in sorted(unknown)]
    errors = []
    for rule in rules:
        if rule in (1, 2, 3, 4):
            failures = surface_checks(rule, table)
        elif rule in (5, 6, 7, 8):
            failures = route_checks(rule, table)
        elif rule == 9:
            failures = docs_checks(table)
        elif rule == 10:
            failures = migration_checks(siblings, notes if notes is not None else [])
        elif rule == 11:
            failures = legacy_checks(table)
        else:
            raise ValueError(f"unknown check rule: {rule}")
        errors.extend((rule, name, reason) for name, reason in failures)
    return errors


def selected_rules(value: str) -> tuple[int, ...]:
    try:
        rules = tuple(dict.fromkeys(map(int, value.split(","))))
    except ValueError:
        raise argparse.ArgumentTypeError(
            "select rules as integers from 1 to 11"
        ) from None
    if any(rule not in RULES for rule in rules):
        raise argparse.ArgumentTypeError("select rules as integers from 1 to 11")
    return rules


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--rules",
        type=selected_rules,
        default=RULES,
        help="comma-separated rule numbers, default: all",
    )
    parser.add_argument(
        "--siblings",
        action="store_true",
        help="include sibling extension repositories in rule 10",
    )
    parser.add_argument(
        "--json", action="store_true", help="print failures and notes as JSON"
    )
    parser.add_argument(
        "--print-legacy-fixture",
        action="store_true",
        help="print the v0.7.3 export fixture from Git instead of checking rules",
    )
    args = parser.parse_args()
    if args.print_legacy_fixture:
        print(json.dumps(legacy_fixture(), indent=2))
        return 0
    notes: list[str] = []
    failures = check(args.rules, siblings=args.siblings, notes=notes)
    if args.json:
        print(
            json.dumps(
                {
                    "failures": [
                        {"rule": rule, "name": name, "reason": reason}
                        for rule, name, reason in failures
                    ],
                    "notes": notes,
                    "count": len(failures),
                }
            )
        )
    else:
        for note in notes:
            print(note, file=sys.stderr)
        for rule, name, reason in failures:
            print(f"rule {rule}: {name}: {reason}")
        print(f"{len(failures)} failure(s)")
    return int(bool(failures))


if __name__ == "__main__":
    raise SystemExit(main())
