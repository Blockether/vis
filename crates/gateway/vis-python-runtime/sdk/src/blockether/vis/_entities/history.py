"""Session history: the index `Session.history()` returns.

Long texts are handles. `text.read()` returns the whole text; in the async
client it is awaited. Every object is also a dict, so `json.dumps` works.
"""

from __future__ import annotations

import json
from collections.abc import Callable
from typing import Any

PRIVATE_OP = "Session._history_text"


class Node(dict):
    """A dict whose keys also read as attributes."""

    def __getattr__(self, key: str) -> Any:
        try:
            return self[key]
        except KeyError:
            raise AttributeError(key) from None


class Turn(Node):
    """One turn. Its blocks come only with `history(turn=N)` or a short range."""

    def __getattr__(self, key: str) -> Any:
        if key == "iterations" and key not in self:
            raise AttributeError("This index has no blocks. Use history(turn=N).")
        return super().__getattr__(key)


class Text(Node):
    """A long text: `chars`, `preview`, and `read()` for all of it."""

    _read: Callable[[str], Any] | None = None

    def read(self) -> Any:
        """The whole text; awaitable in the async client."""
        if self._read is None:
            raise RuntimeError("This text has no client to read it with.")
        return self._read(self["ref"])

    def __str__(self) -> str:
        return f"Text({self.get('chars', 0)} chars: {self.get('preview', '')!r})"

    __repr__ = __str__

    def __bool__(self) -> bool:
        return True


class Matches(list):
    """Search matches, with words, matched_words, turns_scanned and count."""

    words: list[str]
    matched_words: int
    turns_scanned: int
    # Search replies expose a numeric count, not the list method.
    count: int  # pyright: ignore[reportIncompatibleMethodOverride]


def _sync_reader(call: Callable[[dict], Any]) -> Callable[[str], str]:
    def read(ref: str) -> str:
        parts, start = [], 0
        while True:
            part = call({"ref": ref, "from": start})
            parts.append(part["text"])
            if part.get("next") is None:
                return "".join(parts)
            start = part["next"]

    return read


def _async_reader(call: Callable[[dict], Any]) -> Callable[[str], Any]:
    async def read(ref: str) -> str:
        parts, start = [], 0
        while True:
            part = await call({"ref": ref, "from": start})
            parts.append(part["text"])
            if part.get("next") is None:
                return "".join(parts)
            start = part["next"]

    return read


def _wrap(value: Any, read: Callable[[str], Any], kind: type = Node) -> Any:
    if isinstance(value, list):
        return [_wrap(item, read, kind) for item in value]
    if not isinstance(value, dict):
        return value
    if set(value) == {"$text"}:
        text = Text(value["$text"])
        text._read = read
        return text
    return kind(
        {
            key: _wrap(item, read, Turn if key == "turns" else Node)
            for key, item in value.items()
        }
    )


def convert(raw: Any, backend: Any, binding: Any, flavor: str) -> Any:
    """The history objects of one reply, reading texts through `backend`."""

    if isinstance(raw, str):
        raw = json.loads(raw)
    # A ref names a text within its session; the reply names the session.
    session = raw.get("session") if isinstance(raw, dict) else None
    sid = (session or {}).get("id") or (
        raw.get("session_id") if isinstance(raw, dict) else None
    )

    def args(more: dict) -> dict:
        return {"sid": sid, **more}

    if flavor == "async":
        read = _async_reader(
            lambda more: backend.acall(PRIVATE_OP, args(more), binding)
        )
    else:
        read = _sync_reader(lambda more: backend.call(PRIVATE_OP, args(more), binding))
    if isinstance(raw, dict) and "matches" in raw:
        found = Matches(_wrap(m, read) for m in raw["matches"])
        for key in ("words", "matched_words", "turns_scanned", "count"):
            setattr(found, key, raw.get(key))
        return found
    if isinstance(raw, dict) and "session" in raw:
        turns = [_wrap(turn, read, Turn) for turn in raw.get("turns") or []]
        return Node({**_wrap(raw["session"], read), "turns": turns})
    return _wrap(raw, read)
