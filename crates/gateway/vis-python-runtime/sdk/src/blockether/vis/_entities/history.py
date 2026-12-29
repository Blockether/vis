"""Session history: the index `Session.history()` returns.

Long texts are handles. `text.read()` returns the whole text; in the async
client it is awaited. Every object is also a dict, so `json.dumps` works.
"""

from __future__ import annotations

import json
from collections.abc import Awaitable, Callable, Mapping
from typing import TYPE_CHECKING, TypeAlias, cast

from blockether.vis._wire import AuthorValue

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._backend import Args, Backend
    from blockether.vis._binding import Binding

PRIVATE_OP = "Session._history_text"


# A node holds JSON and further nodes, so its values have no one type.
# ast-grep-ignore: sdk-loose-json
class Node(dict[str, object]):
    """A dict whose keys also read as attributes."""

    def __getattr__(self, key: str) -> object:
        try:
            return self[key]
        except KeyError:
            raise AttributeError(key) from None


class Text(Node):
    """A long text: `chars`, `preview`, and `read()` for all of it."""

    ref: str
    chars: int
    preview: str
    _read: _Reader | None = None

    # A sync client gives text here, and an async client an awaitable of it.
    def read(self) -> AuthorValue:
        """The whole text; awaitable in the async client."""
        if self._read is None:
            raise RuntimeError("This text has no client to read it with.")
        return self._read(self.ref)

    def __str__(self) -> str:
        return f"Text({self.get('chars', 0)} chars: {self.get('preview', '')!r})"

    __repr__ = __str__

    def __bool__(self) -> bool:
        return True


class HistorySession(Node):
    """The session of a history."""

    id: str
    title: str | None
    channel: str
    model: str | None
    created_at: int
    turn_count: int


class Usage(Node):
    """The tokens and the cost of one turn."""

    input_tokens: int
    output_tokens: int
    cache_read_tokens: int
    cost: float


class Shell(Node):
    """A process that a block started."""

    name: str
    state: str | None
    exit: int | None
    output: Text


class Block(Node):
    """One block of code."""

    position: int
    duration_ms: int | None
    code: Text
    stdout: Text | None
    error: Text | None
    shells: list[Shell]


class Routing(Node):
    """A model that failed, and the one that took its place."""

    kind: str
    from_model: str
    to_model: str
    reason: str
    error: str | None


class Iteration(Node):
    """One step of a turn."""

    position: int
    status: str
    model: str | None
    duration_ms: int | None
    blocks: list[Block]
    routing: list[Routing]


class Turn(Node):
    """One turn. Its blocks come only with `history(turn=N)` or a short range."""

    position: int
    status: str
    duration_ms: int | None
    usage: Usage
    iteration_count: int
    block_count: int
    failed_block_count: int
    request: Text
    answer: Text | None
    error: Text | None
    iterations: list[Iteration]
    author: str | None

    def __getattr__(self, key: str) -> object:
        if key == "iterations" and key not in self:
            raise AttributeError("This index has no blocks. Use history(turn=N).")
        return super().__getattr__(key)


class History(HistorySession):
    """A session and the turns that the call selects."""

    turns: list[Turn]


class Match(Node):
    """One line of a history."""

    turn: int
    iteration: int
    block: int
    part: str
    line: int
    text: str
    source: Text


class Matches(list[Match]):
    """Search matches, with words, matched_words, turns_scanned and count."""

    words: list[str]
    matched_words: int
    turns_scanned: int
    # Search replies expose a numeric count, not the list method.
    count: int  # pyright: ignore[reportIncompatibleMethodOverride]


_KINDS: Mapping[str, type[Node]] = {
    "blocks": Block,
    "iterations": Iteration,
    "routing": Routing,
    "shells": Shell,
    "turns": Turn,
    "usage": Usage,
}
_Reader: TypeAlias = "Callable[[str], str | Awaitable[str]]"
_Part: TypeAlias = "Callable[[str, int], _types.HistoryText]"
_AsyncPart: TypeAlias = "Callable[[str, int], Awaitable[_types.HistoryText]]"


def _sync_reader(call: _Part) -> Callable[[str], str]:
    def read(ref: str) -> str:
        parts, start = [], 0
        while True:
            part = call(ref, start)
            parts.append(part["text"])
            if (following := part.get("next")) is None:
                return "".join(parts)
            start = following

    return read


def _async_reader(call: _AsyncPart) -> Callable[[str], Awaitable[str]]:
    async def read(ref: str) -> str:
        parts, start = [], 0
        while True:
            part = await call(ref, start)
            parts.append(part["text"])
            if (following := part.get("next")) is None:
                return "".join(parts)
            start = following

    return read


def _wrap(value: object, read: _Reader, kind: type[Node] = Node) -> object:
    if isinstance(value, list):
        return [_wrap(item, read, kind) for item in value]
    if not isinstance(value, dict):
        return value
    if set(value) == {"$text"}:
        text = Text(value["$text"])
        text._read = read
        return text
    return kind(
        {key: _wrap(item, read, _KINDS.get(key, Node)) for key, item in value.items()}
    )


def convert(
    raw: _types.SessionHistory | str,
    backend: Backend,
    binding: Binding,
    flavor: str,
) -> History | Matches:
    """The history objects of one reply, reading texts through `backend`."""

    # A ref names a text within its session; the reply names the session.
    answer: _types.SessionHistory = json.loads(raw) if isinstance(raw, str) else raw
    sid = answer["session"]["id"] if "session" in answer else answer.get("session_id")

    def args(ref: str, start: int) -> Args:
        return cast("Args", {"sid": sid, "ref": ref, "from": start})

    if flavor == "async":

        async def apart(ref: str, start: int) -> _types.HistoryText:
            part = await backend.acall(PRIVATE_OP, args(ref, start), binding)
            return cast("_types.HistoryText", part)

        read = _async_reader(apart)
    else:

        def part(ref: str, start: int) -> _types.HistoryText:
            return cast(
                "_types.HistoryText",
                backend.call(PRIVATE_OP, args(ref, start), binding),
            )

        read = _sync_reader(part)
    if "matches" in answer:
        found = Matches(cast(Match, _wrap(m, read, Match)) for m in answer["matches"])
        for key in ("words", "matched_words", "turns_scanned", "count"):
            setattr(found, key, answer.get(key))
        return found
    turns = [_wrap(turn, read, Turn) for turn in answer["turns"]]
    session = cast(Node, _wrap(answer["session"], read, HistorySession))
    return History({**session, "turns": turns})
