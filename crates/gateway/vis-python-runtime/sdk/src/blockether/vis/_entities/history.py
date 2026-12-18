"""Session history: the index `Session.history()` returns.

Long texts are handles. `text.read()` returns the whole text; in the async
client it is awaited. Every object is also a dict, so `json.dumps` works.
"""

from __future__ import annotations

import json
from typing import Any, Callable

PRIVATE_OP = "Session._history_text"


class Node(dict):
    """A dict whose keys also read as attributes."""

    def __getattr__(self, key: str) -> Any:
        try:
            return self[key]
        except KeyError:
            raise AttributeError(key) from None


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
    count: int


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


def _wrap(value: Any, read: Callable[[str], Any]) -> Any:
    if isinstance(value, list):
        return [_wrap(item, read) for item in value]
    if not isinstance(value, dict):
        return value
    if set(value) == {"$text"}:
        text = Text(value["$text"])
        text._read = read
        return text
    return Node({key: _wrap(item, read) for key, item in value.items()})


def _args(more: dict) -> dict:
    # A text ref is a JSON array whose second item is its session id.
    return {"sid": json.loads(more["ref"])[1], **more}


def convert(raw: Any, backend: Any, binding: Any, flavor: str) -> Any:
    """The history objects of one reply, reading texts through `backend`."""

    if flavor == "async":
        read = _async_reader(lambda more: backend.acall(PRIVATE_OP, _args(more), binding))
    else:
        read = _sync_reader(lambda more: backend.call(PRIVATE_OP, _args(more), binding))
    if isinstance(raw, str):
        raw = json.loads(raw)
    if isinstance(raw, dict) and "matches" in raw:
        found = Matches(_wrap(m, read) for m in raw["matches"])
        for key in ("words", "matched_words", "turns_scanned", "count"):
            setattr(found, key, raw.get(key))
        return found
    if isinstance(raw, dict) and "session" in raw:
        return _wrap({**raw["session"], "turns": raw.get("turns") or []}, read)
    return _wrap(raw, read)
