"""Private Space agent wire records. No transport is bound to them."""

from __future__ import annotations

import re
from dataclasses import asdict, dataclass
from typing import Literal, Self

_ID = re.compile(r"[0-9a-f]{64}")
_SPACE = re.compile(r"space:[0-9a-f]{32}")
_MAX_SAFE_ID = (1 << 53) - 1
_MAX_QUESTION_SCALARS = 4096
_SURROGATE = re.compile(r"[\ud800-\udfff]")


def _fields(
    value: object, required: tuple[str, ...], optional: tuple[str, ...] = ()
) -> dict[str, object]:
    if not isinstance(value, dict):
        raise ValueError("Expected a Space agent object")
    keys = value.keys()
    if not keys >= set(required) or keys - set(required) - set(optional):
        raise ValueError("Invalid Space agent object keys")
    return value


def _text(value: object, field: str) -> str:
    if not isinstance(value, str) or _SURROGATE.search(value):
        raise ValueError(f"Invalid Space agent {field}")
    return value


def _id(value: object, field: str, pattern: re.Pattern[str] = _ID) -> str:
    text = _text(value, field)
    if not pattern.fullmatch(text):
        raise ValueError(f"Invalid Space agent {field}")
    return text


def _message_id(value: object) -> int:
    if type(value) is not int or not 1 <= value <= _MAX_SAFE_ID:
        raise ValueError("Invalid Space agent message ID")
    return value


def _audience(value: object) -> tuple[str, ...]:
    if not isinstance(value, list):
        raise ValueError("Invalid Space agent audience")
    audience = tuple(_id(member, "audience member") for member in value)
    if len(audience) < 2 or len(set(audience)) != len(audience):
        raise ValueError("Space agent audience needs at least two distinct members")
    return audience


def _question(value: object) -> str:
    question = _text(value, "question")
    # Python includes U+001C–U+001F in isspace(); Unicode White_Space does not.
    if len(question) > _MAX_QUESTION_SCALARS or not any(
        not char.isspace() or "\x1c" <= char <= "\x1f" for char in question
    ):
        raise ValueError("Invalid Space agent question")
    return question


def _body(value: object) -> str:
    body = _text(value, "body")
    if not body:
        raise ValueError("Empty Space agent body")
    return body


@dataclass(frozen=True, slots=True)
class _Record:
    @classmethod
    def from_wire(cls, value: object) -> Self:
        raise NotImplementedError

    def to_wire(self) -> dict[str, object]:
        row: dict[str, object] = asdict(self)
        if "message" in row and row["message"] is None:
            del row["message"]
        audience = row.get("audience")
        if isinstance(audience, tuple):
            row["audience"] = list(audience)
        self.from_wire(row)
        return row


@dataclass(frozen=True, slots=True)
class _Scoped(_Record):
    scope: str
    space: str


def _scope(row: dict[str, object]) -> tuple[str, str]:
    return _id(row["scope"], "scope"), _id(row["space"], "space", _SPACE)


@dataclass(frozen=True, slots=True)
class _Offer(_Scoped):
    agent: str
    audience: tuple[str, ...]
    message: int | None = None

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("scope", "space", "agent", "audience"), ("message",))
        return cls(
            *_scope(row),
            _id(row["agent"], "agent"),
            _audience(row["audience"]),
            _message_id(row["message"]) if "message" in row else None,
        )


@dataclass(frozen=True, slots=True)
class _Ask(_Scoped):
    agent: str
    question: str
    message: int | None = None

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("scope", "space", "agent", "question"), ("message",))
        return cls(
            *_scope(row),
            _id(row["agent"], "agent"),
            _question(row["question"]),
            _message_id(row["message"]) if "message" in row else None,
        )


@dataclass(frozen=True, slots=True)
class _Review(_Scoped):
    agent: str
    audience: tuple[str, ...]
    ticket: str
    body: str

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("scope", "space", "agent", "audience", "ticket", "body"))
        return cls(
            *_scope(row),
            _id(row["agent"], "agent"),
            _audience(row["audience"]),
            _id(row["ticket"], "ticket"),
            _body(row["body"]),
        )


@dataclass(frozen=True, slots=True)
class _Decide(_Scoped):
    ticket: str
    decision: Literal["approve", "reject"]

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("scope", "space", "ticket", "decision"))
        decision = _text(row["decision"], "decision")
        if decision != "approve" and decision != "reject":
            raise ValueError("Invalid Space agent decision")
        return cls(*_scope(row), _id(row["ticket"], "ticket"), decision)


@dataclass(frozen=True, slots=True)
class _Accepted(_Scoped):
    accepted: Literal[True]

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("scope", "space", "accepted"))
        if row["accepted"] is not True:
            raise ValueError("Invalid Space agent acceptance")
        return cls(*_scope(row), True)


@dataclass(frozen=True, slots=True)
class _Entry(_Record):
    agent: str
    id: int
    body: str

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("agent", "id", "body"))
        return cls(
            _id(row["agent"], "agent"),
            _message_id(row["id"]),
            _body(row["body"]),
        )
