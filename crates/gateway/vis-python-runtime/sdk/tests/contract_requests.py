"""Check a request of the SDK or a sample answer with the gateway contract."""

import json
import re
from functools import cache
from typing import Any
from urllib.parse import parse_qsl, urlsplit

from jsonschema import Draft202012Validator
from referencing import Registry, Resource
from sdk_paths import CONTRACT

_SCHEMAS = [
    json.loads(path.read_text(encoding="utf-8"))
    for path in sorted((CONTRACT / "schema").glob("*.json"))
]
_REGISTRY = Registry().with_resources(
    (document["$id"], Resource.from_contents(document)) for document in _SCHEMAS
)
_GATEWAY = next(
    document for document in _SCHEMAS if document["$id"].endswith("/gateway.json")
)
_PARAMETER = re.compile(r":[a-z][a-z_-]*")


def _pattern(path: str) -> re.Pattern[str]:
    literals = [re.escape(part) for part in _PARAMETER.split(path)]
    return re.compile("([^/]+)".join(literals))


# A literal route wins over one with a parameter, as in the gateway.
_ROUTES = sorted(
    ((_pattern(route["path"]), route) for route in _GATEWAY["x-vis-routes"]),
    key=lambda entry: entry[1]["path"].count(":"),
)


@cache
def _validator(text: str) -> Draft202012Validator:
    schema = {**json.loads(text), "$defs": _GATEWAY["$defs"]}
    return Draft202012Validator({"$id": _GATEWAY["$id"], **schema}, registry=_REGISTRY)


def _errors(schema: dict[str, Any], value: Any) -> list[str]:
    found = _validator(json.dumps(schema)).iter_errors(value)
    return [f"{error.json_path}: {error.message}" for error in found]


def _query_errors(schema: dict[str, Any], text: str) -> list[str]:
    """Check the text of a query parameter: the gateway reads its number or flag."""
    errors = _errors(schema, text)
    if not errors:
        return []
    try:
        value = json.loads(text)
    except ValueError:
        return errors
    return _errors(schema, value)


def _operation(method: str, path: str) -> dict[str, Any] | None:
    found = (
        route["operations"][method.lower()]
        for pattern, route in _ROUTES
        if pattern.fullmatch(path) and method.lower() in route["operations"]
    )
    return next(found, None)


def _query(operation: dict[str, Any]) -> dict[str, dict[str, Any]]:
    """The query parameters that the operation declares, by name."""
    return {
        parameter["name"]: parameter
        for parameter in operation.get("parameters", ())
        if parameter["in"] == "query"
    }


def undeclared_query(method: str, target: str) -> set[str]:
    """Name the query parameters that the contract does not declare for the route."""
    parts = urlsplit(target)
    sent = dict(parse_qsl(parts.query, keep_blank_values=True))
    operation = _operation(method, parts.path)
    return set() if operation is None else sent.keys() - _query(operation).keys()


def request_errors(method: str, target: str, body: bytes) -> list[str]:
    """Name each part of the request that the contract refuses."""
    parts = urlsplit(target)
    operation = _operation(method, parts.path)
    if operation is None:
        return [f"{method} {parts.path} is not a route"]
    declared = _query(operation)
    sent = parse_qsl(parts.query, keep_blank_values=True)
    errors = [
        f"query {name} is missing"
        for name, parameter in declared.items()
        if parameter.get("required") and name not in dict(sent)
    ]
    for name, text in sent:
        if name not in declared:
            errors.append(f"query {name} is not declared")
            continue
        found = _query_errors(declared[name]["schema"], text)
        errors.extend(f"query {name}: {error}" for error in found)
    if operation["request"] == "none" and body:
        errors.append("the route takes no body")
    if operation["request"] == "json" and (
        body or operation.get("body_required", True)
    ):
        name = operation["request_schema"]
        schema = {"$ref": name if "#" in name else f"#/$defs/{name}"}
        value = json.loads(body) if body else None
        errors.extend(f"body {error}" for error in _errors(schema, value))
    return errors


def answer_errors(call: str, answer: Any, *, is_refusal: bool = False) -> list[str]:
    """Check a sample answer of `METHOD path`, or the body of a refusal."""
    method, path = call.split(" ")
    operations = [
        route["operations"].get(method.lower())
        for route in _GATEWAY["x-vis-routes"]
        if route["path"] == path
    ]
    if operations in ([], [None]):
        return [f"the contract has no route {call}"]
    name = "error_response" if is_refusal else operations[0]["response_schema"]
    return _errors({"$ref": name if "#" in name else f"#/$defs/{name}"}, answer)
