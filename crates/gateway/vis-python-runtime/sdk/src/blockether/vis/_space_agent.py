"""Private Space agent wire records. No transport is bound to them."""

from __future__ import annotations

import re
from dataclasses import dataclass
from typing import TYPE_CHECKING, Literal, Self, TypeVar

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._wire import OpenObject

_Row = TypeVar("_Row")
_ID = re.compile(r"[0-9a-f]{64}")
_SPACE = re.compile(r"space:[0-9a-f]{32}")
_MAX_SAFE_ID = (1 << 53) - 1
_MAX_QUESTION_SCALARS = 4096
_MAX_FILES = 8
_MAX_FILE_BYTES = 1 << 20
_MAX_FILE_METADATA_BYTES = 255
_CONTROL = re.compile(r"[\x00-\x1f\x7f-\x9f]")
_SURROGATE = re.compile(r"[\ud800-\udfff]")


def _fields(
    value: object, required: tuple[str, ...], optional: tuple[str, ...] = ()
) -> OpenObject:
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

    def _checked(self, row: _Row) -> _Row:
        """The row, after the checks that a receiver makes."""
        self.from_wire(row)
        return row


@dataclass(frozen=True, slots=True)
class _Scoped(_Record):
    scope: str
    space: str


def _scope(row: OpenObject) -> tuple[str, str]:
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

    def to_wire(self) -> _types.SpaceAgentOffer:
        row: _types.SpaceAgentOffer = {
            "scope": self.scope,
            "space": self.space,
            "agent": self.agent,
            "audience": list(self.audience),
        }
        if self.message is not None:
            row["message"] = self.message
        return self._checked(row)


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

    def to_wire(self) -> _types.SpaceAgentAsk:
        row: _types.SpaceAgentAsk = {
            "scope": self.scope,
            "space": self.space,
            "agent": self.agent,
            "question": self.question,
        }
        if self.message is not None:
            row["message"] = self.message
        return self._checked(row)


@dataclass(frozen=True, slots=True)
class _Accepted(_Scoped):
    accepted: Literal[True]

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("scope", "space", "accepted"))
        if row["accepted"] is not True:
            raise ValueError("Invalid Space agent acceptance")
        return cls(*_scope(row), True)

    def to_wire(self) -> _types.SpaceAgentAccepted:
        return self._checked(
            {
                "scope": self.scope,
                "space": self.space,
                "accepted": self.accepted,
            }
        )


_ALIAS = re.compile(r"[A-Za-z0-9][A-Za-z0-9_-]{0,47}")


@dataclass(frozen=True, slots=True)
class _Room(_Record):
    space: str

    @classmethod
    def from_wire(cls, value: object) -> Self:
        return cls(_id(_fields(value, ("space",))["space"], "space", _SPACE))

    def to_wire(self) -> _types.SpaceAgentRoom:
        return self._checked(
            {
                "space": self.space,
            }
        )


@dataclass(frozen=True, slots=True)
class _Own(_Record):
    session: str
    handle: str

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("session", "handle"))
        session = _text(row["session"], "session")
        if not session:
            raise ValueError("Missing session")
        return cls(session, _id(row["handle"], "handle"))

    def to_wire(self) -> _types.SpaceAgentOwn:
        return self._checked(
            {
                "session": self.session,
                "handle": self.handle,
            }
        )


@dataclass(frozen=True, slots=True)
class _Catalog(_Record):
    audience: str
    own: tuple[_Own, ...]
    peers: tuple[str, ...]

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("audience", "own", "peers"))
        own, peers = row["own"], row["peers"]
        if not isinstance(own, list) or not isinstance(peers, list):
            raise ValueError("Invalid catalog")
        entries = tuple(_Own.from_wire(item) for item in own)
        remote = tuple(_id(item, "handle") for item in peers)
        handles = [item.handle for item in entries] + list(remote)
        if len(set(handles)) != len(handles) or len(
            {e.session for e in entries}
        ) != len(entries):
            raise ValueError("Ambiguous catalog")
        return cls(_id(row["audience"], "audience"), entries, remote)

    def to_wire(self) -> _types.SpaceAgentCatalog:
        return self._checked(
            {
                "audience": self.audience,
                "own": [o.to_wire() for o in self.own],
                "peers": list(self.peers),
            }
        )


@dataclass(frozen=True, slots=True)
class _Permission(_Record):
    ticket: str
    alias: str
    human: str
    kind: Literal["propose", "pending", "granted", "invited"]

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("ticket", "alias", "human", "kind"))
        kind = row["kind"]
        if kind not in ("propose", "pending", "granted", "invited"):
            raise ValueError("Invalid permission")
        return cls(
            _id(row["ticket"], "ticket"),
            _id(row["alias"], "alias", _ALIAS),
            _id(row["human"], "human"),
            kind,
        )

    def to_wire(self) -> _types.SpaceAgentPermission:
        return self._checked(
            {
                "ticket": self.ticket,
                "alias": self.alias,
                "human": self.human,
                "kind": self.kind,
            }
        )


@dataclass(frozen=True, slots=True)
class _Access(_Record):
    audience: str
    rows: tuple[_Permission, ...]

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("audience", "rows"))
        rows = row["rows"]
        if not isinstance(rows, list):
            raise ValueError("Invalid permissions")
        return cls(
            _id(row["audience"], "audience"),
            tuple(_Permission.from_wire(item) for item in rows),
        )

    def to_wire(self) -> _types.SpaceAgentAccess:
        return self._checked(
            {
                "audience": self.audience,
                "rows": [item.to_wire() for item in self.rows],
            }
        )


@dataclass(frozen=True, slots=True)
class _Listing(_Record):
    ticket: str
    alias: str
    attached: bool
    audience: str

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("ticket", "alias", "attached", "audience"))
        attached = row["attached"]
        if not isinstance(attached, bool):
            raise ValueError("Invalid attachment state")
        return cls(
            _id(row["ticket"], "ticket"),
            _id(row["alias"], "alias", _ALIAS),
            attached,
            _id(row["audience"], "audience"),
        )

    def to_wire(self) -> _types.SpaceAgentListing:
        return self._checked(
            {
                "ticket": self.ticket,
                "alias": self.alias,
                "attached": self.attached,
                "audience": self.audience,
            }
        )


@dataclass(frozen=True, slots=True)
class _Change(_Record):
    ticket: str

    @classmethod
    def from_wire(cls, value: object) -> Self:
        return cls(_id(_fields(value, ("ticket",))["ticket"], "ticket"))

    def to_wire(self) -> _types.SpaceAgentChange:
        return self._checked(
            {
                "ticket": self.ticket,
            }
        )


@dataclass(frozen=True, slots=True)
class _Changed(_Record):
    accepted: Literal[True]

    @classmethod
    def from_wire(cls, value: object) -> Self:
        if _fields(value, ("accepted",))["accepted"] is not True:
            raise ValueError("Unconfirmed Space change")
        return cls(True)

    def to_wire(self) -> _types.SpaceAgentChanged:
        return self._checked(
            {
                "accepted": self.accepted,
            }
        )


@dataclass(frozen=True, slots=True)
class _Discovery(_Record):
    alias: str
    human: str
    offer: _Offer
    audience: str

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("alias", "human", "offer", "audience"))
        offer = _Offer.from_wire(row["offer"])
        if offer.message is not None:
            raise ValueError("Discovery cannot select a file")
        return cls(
            _id(row["alias"], "alias", _ALIAS),
            _id(row["human"], "human"),
            offer,
            _id(row["audience"], "audience"),
        )

    def to_wire(self) -> _types.SpaceAgentDiscovery:
        return self._checked(
            {
                "alias": self.alias,
                "human": self.human,
                "offer": self.offer.to_wire(),
                "audience": self.audience,
            }
        )


def _file_metadata_text(value: object, field: str) -> str:
    text = _text(value, field)
    if len(text) > _MAX_FILE_METADATA_BYTES or (
        _CONTROL.search(text) or len(text.encode("utf-8")) > _MAX_FILE_METADATA_BYTES
    ):
        raise ValueError(f"Invalid Space agent {field}")
    return text


@dataclass(frozen=True, slots=True)
class _File(_Record):
    name: str
    media_type: str
    size: int

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("name", "media_type", "size"))
        size = row["size"]
        if type(size) is not int or not 0 <= size <= _MAX_FILE_BYTES:
            raise ValueError("Invalid Space agent file size")
        name = _file_metadata_text(row["name"], "file name")
        media_type = _file_metadata_text(row["media_type"], "media type")
        # With controls already rejected, strip matches Rust's Unicode White_Space.
        if (
            not name
            or name != name.strip()
            or name.endswith(".")
            or any(char in name for char in "/\\:")
        ):
            raise ValueError("Invalid Space agent file name")
        if not media_type.strip():
            raise ValueError("Invalid Space agent media type")
        return cls(name, media_type, size)

    def to_wire(self) -> _types.SpaceAgentFile:
        return self._checked(
            {
                "name": self.name,
                "media_type": self.media_type,
                "size": self.size,
            }
        )


def _files(value: object) -> tuple[_File, ...]:
    if not isinstance(value, list) or not 1 <= len(value) <= _MAX_FILES:
        raise ValueError("Invalid Space agent file list")
    files = tuple(_File.from_wire(file) for file in value)
    if len({file.name for file in files}) != len(files):
        raise ValueError("Space agent file names must be distinct")
    if sum(file.size for file in files) > _MAX_FILE_BYTES:
        raise ValueError("Space agent files exceed the total byte limit")
    return files


@dataclass(frozen=True, slots=True)
class _Entry(_Record):
    agent: str
    id: int
    body: str
    files: tuple[_File, ...] | None = None

    @classmethod
    def from_wire(cls, value: object) -> Self:
        row = _fields(value, ("agent", "id", "body"), ("files",))
        return cls(
            _id(row["agent"], "agent"),
            _message_id(row["id"]),
            _body(row["body"]),
            _files(row["files"]) if "files" in row else None,
        )

    def to_wire(self) -> _types.SpaceAgentEntry:
        row: _types.SpaceAgentEntry = {
            "agent": self.agent,
            "id": self.id,
            "body": self.body,
        }
        if self.files is not None:
            row["files"] = [file.to_wire() for file in self.files]
        return self._checked(row)
