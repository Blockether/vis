"""Validate structured model answers and prepare correction requests."""

from __future__ import annotations

import json
import math
import re
from collections.abc import Iterable, Iterator, Mapping
from functools import lru_cache
from itertools import islice
from typing import (
    TYPE_CHECKING,
    Generic,
    Never,
    TypedDict,
    TypeVar,
)

from blockether.vis._wire import JSONValue, _LazyModule

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from jsonschema import Draft202012Validator
    from jsonschema.exceptions import ValidationError
    from pydantic import BaseModel
    from pydantic_core import ErrorDetails, SchemaValidator
else:
    _types = _LazyModule("blockether.vis._types_generated")

ResponseModel = TypeVar("ResponseModel", bound="BaseModel")

_PROBLEM_LIMIT = 100
_PROBLEMS_SHOWN = 10
_FIRST_TURN_ONLY = frozenset({"attachments", "idempotency_key"})
_IDENTIFIER = re.compile(r"[A-Za-z_][A-Za-z0-9_]*\Z")


def _shorten(text: str, limit: int = 300) -> str:
    return text if len(text) <= limit else text[: limit - 1] + "…"


def _is_scalar(value: object) -> bool:
    return value is None or isinstance(value, (bool, int, float, str))


def _brief(value: object) -> str:
    return _shorten(json.dumps(value, ensure_ascii=False), 80)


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


def _path(parts: Iterable[object]) -> str:
    text = "$"
    for part in parts:
        if isinstance(part, int) and not isinstance(part, bool):
            text += f"[{part}]"
        elif _IDENTIFIER.match(str(part)):
            text += f".{part}"
        else:
            text += f"[{_brief(str(part))}]"
    return text


class OutputProblem(TypedDict):
    """One problem of a structured answer: where it is and what is wrong."""

    path: str
    message: str
    source: str


class OutputAttempt(TypedDict):
    """One attempt at a structured answer: its turn, its text and its problems."""

    turn: _types.TurnRecord
    answer: str | None
    errors: list[OutputProblem]


def _problem(source: str, parts: Iterable[object], message: str) -> OutputProblem:
    return {"path": _path(parts), "message": _shorten(message), "source": source}


def _problem_lines(problems: list[OutputProblem]) -> str:
    lines = [f"\n- {item['path']}: {item['message']}" for item in problems]
    hidden = len(lines) - _PROBLEMS_SHOWN
    if hidden > 0:
        lines[_PROBLEMS_SHOWN:] = [f"\n- ...and {hidden} more"]
    return "".join(lines)


@lru_cache(maxsize=256)
def _regex(pattern: str) -> SchemaValidator:
    """Compile like Pydantic: linear-time Rust regex, else Python `re`."""
    from pydantic_core import SchemaError, SchemaValidator, core_schema

    try:
        return SchemaValidator(core_schema.str_schema(pattern=pattern))
    except SchemaError:
        return SchemaValidator(
            core_schema.str_schema(pattern=pattern, regex_engine="python-re")
        )


def _search(pattern: str, text: str) -> bool:
    from pydantic_core import ValidationError as PydanticValidationError

    try:
        _regex(pattern).validate_python(text)
    except PydanticValidationError:
        return False
    return True


def _pattern(
    validator: Draft202012Validator,
    pattern: str,
    instance: str,
    schema: Mapping[str, object] | bool,
) -> Iterator[ValidationError]:
    if validator.is_type(instance, "string") and not _search(pattern, instance):
        from jsonschema.exceptions import ValidationError

        yield ValidationError(f"does not match {pattern!r}")


def _pattern_properties(
    validator: Draft202012Validator,
    patterns: Mapping[str, Mapping[str, object] | bool],
    instance: Mapping[str, JSONValue],
    schema: Mapping[str, object] | bool,
) -> Iterator[ValidationError]:
    if validator.is_type(instance, "object"):
        for pattern, subschema in patterns.items():
            for name, value in instance.items():
                if _search(pattern, name):
                    yield from validator.descend(
                        value, subschema, path=name, schema_path=pattern
                    )


@lru_cache(maxsize=1)
def _answer_schema() -> type[Draft202012Validator]:
    from jsonschema import Draft202012Validator, validators

    return validators.extend(
        Draft202012Validator,
        {"pattern": _pattern, "patternProperties": _pattern_properties},
    )


def _external_references(node: object) -> Iterator[str]:
    if isinstance(node, dict):
        for key, value in node.items():
            if key in {"$ref", "$dynamicRef"} and isinstance(value, str):
                if not value.startswith("#"):
                    yield value
            else:
                yield from _external_references(value)
    elif isinstance(node, list):
        for value in node:
            yield from _external_references(value)


def _relevant_errors(error: ValidationError) -> Iterator[ValidationError]:
    """Expand an anyOf or oneOf failure to every error in its closest branch."""
    from jsonschema.exceptions import best_match

    closest = best_match([error]) if error.context else error
    if closest is error:
        yield error
        return
    while closest.parent is not None and closest.parent is not error:
        closest = closest.parent
    branch = closest.relative_schema_path[0] if closest.relative_schema_path else None
    for child in error.context:
        if child.relative_schema_path and child.relative_schema_path[0] == branch:
            yield from _relevant_errors(child)


def _schema_problems(
    error: ValidationError, show_input: bool
) -> Iterator[OutputProblem]:
    """Describe a JSON Schema error without printing whole objects or arrays."""
    path = tuple(error.absolute_path)
    keyword, expected, value = error.validator, error.validator_value, error.instance
    if keyword == "required" and isinstance(value, dict) and isinstance(expected, list):
        for name in expected:
            if name not in value:
                yield _problem("schema", (*path, name), "required property is missing")
        return
    if keyword in {"additionalProperties", "unevaluatedProperties"}:
        message = error.message
    elif keyword is None:
        message = "no value is allowed here"
    elif keyword == "type":
        types = " or ".join(expected) if isinstance(expected, list) else expected
        message = f"expected {types}, got {_json_type(value)}"
    else:
        message = f"does not satisfy {keyword} {_brief(expected)}"
    if show_input and _is_scalar(value) and keyword is not None:
        message += f" (input: {_brief(value)})"
    yield _problem("schema", path, message)


def _unique(problems: Iterable[OutputProblem]) -> list[OutputProblem]:
    seen, result = set(), []
    for item in problems:
        key = (item["path"], item["message"])
        if key not in seen:
            seen.add(key)
            result.append(item)
    return result


def _unique_members(pairs: Iterable[tuple[str, JSONValue]]) -> dict[str, JSONValue]:
    members = {}
    for name, value in pairs:
        if name in members:
            raise ValueError(f"object has duplicate member {_brief(name)}")
        members[name] = value
    return members


def _integer(text: str) -> int:
    try:
        return int(text)
    except ValueError:
        raise ValueError(
            f"an integer with {len(text)} characters is too long"
        ) from None


def _reject_constant(name: str) -> Never:
    raise ValueError(f"{name} is not valid JSON")


def _syntax_message(answer: str, error: json.JSONDecodeError) -> str:
    where = f"line {error.lineno}, column {error.colno}"
    start = len(answer) - len(answer.lstrip())
    if answer.startswith("```", start):
        return (
            "the answer is wrapped in a Markdown code fence; send only the JSON value"
        )
    if error.msg == "Extra data":
        return f"text follows the JSON value at {where}; send exactly one JSON value"
    if error.msg == "Expecting value" and error.pos == start:
        return "the answer starts with text instead of a JSON value"
    return f"not valid JSON: {error.msg} at {where}"


def final_answer(turn: Mapping[str, object]) -> str | None:
    """Return the final answer text of the turn record `turn`, or None.

    Typed conversation answers join their answer-phase text in order. Visual
    blocks and progress are not answers. Otherwise, use the last prose block.
    A turn without an answer, or with only blank answer text, gives None.
    """
    content = turn.get("content")
    if not isinstance(content, list):
        return None
    if any(
        isinstance(block, dict)
        and block.get("type") in ("conversation", "visual", "silence")
        for block in content
    ):
        answers = [
            block["text"]
            for block in content
            if isinstance(block, dict)
            and block.get("type") == "conversation"
            and block.get("phase") == "answer"
            and isinstance(block.get("text"), str)
            and block["text"].strip()
        ]
        return "\n\n".join(answers) or None
    for block in reversed(content):
        if isinstance(block, dict) and block.get("type") == "prose":
            answer = block.get("markdown")
            return answer if isinstance(answer, str) and answer.strip() else None
    return None


def _turn_problem(turn: Mapping[str, object]) -> OutputProblem:
    content = turn.get("content")
    detail = next(
        (
            block["message"]
            for block in reversed(content if isinstance(content, list) else [])
            if isinstance(block, dict)
            and block.get("type") == "error"
            and isinstance(block.get("message"), str)
        ),
        turn.get("error") if isinstance(turn.get("error"), str) else None,
    )
    message = f"the turn ended with status {turn.get('status', 'unknown')}"
    return _problem("turn", (), f"{message}: {detail}" if detail else message)


class _ResponseContract(Generic[ResponseModel]):
    """Prompts and validation for one `response_model`."""

    def __init__(self, model: type[ResponseModel]) -> None:
        from pydantic import BaseModel
        from referencing import Registry

        if not isinstance(model, type) or not issubclass(model, BaseModel):
            raise TypeError("response_model must be a Pydantic BaseModel subclass")
        schema = model.model_json_schema(mode="validation")
        answer_schema = _answer_schema()
        answer_schema.check_schema(schema)
        for reference in _external_references(schema):
            raise ValueError(
                "response_model JSON Schema must be self-contained; "
                f"unsupported reference {reference!r}"
            )
        self.model = model
        self.schema_text = json.dumps(schema, ensure_ascii=False)
        self.validator = answer_schema(schema, registry=Registry())
        self.show_input = not model.model_config.get("hide_input_in_errors", False)

    def request(self, request: str) -> str:
        return (
            f"{request}\n\n"
            "Return the final answer as exactly one JSON value matching the schema. "
            "Do not include Markdown fences, commentary, or text outside the JSON. "
            f"Match this JSON Schema:\n{self.schema_text}"
        )

    def correction(self, problems: list[OutputProblem]) -> str:
        return (
            "Your previous final answer is not a valid structured result "
            f"($ is the whole JSON value):{_problem_lines(problems)}\n\n"
            "Answer the previous request again with exactly one corrected JSON value. "
            "Do not include Markdown fences, commentary, or text outside the JSON. "
            "Keep completed work; repeat tools or file changes only if the correction "
            f"requires them. Match this JSON Schema:\n{self.schema_text}"
        )

    def _finite(self, text: str) -> float:
        value = float(text)
        if not math.isfinite(value):
            shown = f"number {_shorten(text, 40)}" if self.show_input else "a number"
            raise ValueError(f"{shown} is outside the finite JSON number range")
        return value

    def validate(
        self, answer: str | None
    ) -> tuple[ResponseModel, None] | tuple[None, list[OutputProblem]]:
        """Return the model instance, or no instance and the answer's problems."""
        from pydantic_core import ValidationError as PydanticValidationError
        from referencing.exceptions import Unresolvable

        if answer is None:
            return None, [_problem("answer", (), "the turn has no final text answer")]
        try:
            payload = json.loads(
                answer,
                object_pairs_hook=_unique_members,
                parse_constant=_reject_constant,
                parse_float=self._finite,
                parse_int=_integer,
            )
            problems = _unique(
                islice(
                    (
                        problem
                        for error in self.validator.iter_errors(payload)
                        for leaf in _relevant_errors(error)
                        for problem in _schema_problems(leaf, self.show_input)
                    ),
                    _PROBLEM_LIMIT,
                )
            )
        except json.JSONDecodeError as error:
            return None, [_problem("json", (), _syntax_message(answer, error))]
        except ValueError as error:
            return None, [_problem("json", (), str(error))]
        except RecursionError:
            return None, [_problem("json", (), "the JSON value is nested too deeply")]
        except Unresolvable as error:
            raise ValueError(
                f"response_model JSON Schema has an unresolvable reference: {error}"
            ) from None
        if problems:
            return None, problems
        try:
            return self.model.model_validate_json(answer), None
        except PydanticValidationError as error:
            details = islice(error.errors(include_url=False), _PROBLEM_LIMIT)
        return None, _unique(
            _problem("pydantic", item["loc"], self._pydantic_message(item))
            for item in details
        )

    def _pydantic_message(self, item: ErrorDetails) -> str:
        value = item.get("input")
        if self.show_input and item["type"] != "missing" and _is_scalar(value):
            return f"{item['msg']} (input: {_brief(value)})"
        return item["msg"]
