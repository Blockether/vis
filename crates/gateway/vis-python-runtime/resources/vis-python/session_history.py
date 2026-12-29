"""read_session results: an index whose long texts are handles.

`await text.read()` fetches a text through the hidden binding read_text.
Every object is a dict too, so `json.dumps` and key access still work.
"""

from __future__ import annotations

import json

from session_contract import GuestDict, GuestList

TYPE_CHECKING = False
if TYPE_CHECKING:
    from collections.abc import Awaitable, Callable
    from typing import TypeAlias

    from session_contract import GuestValue

    ReadText: TypeAlias = Callable[[dict[str, GuestValue]], Awaitable[GuestValue]]

_read_text: ReadText | None = None

LINES = 20
WIDTH = 200


def install(read_text: ReadText | None) -> None:
    """Route Text.read() to the session; None turns it off."""
    global _read_text
    _read_text = read_text


async def _whole(ref: GuestValue, session_id: str | None = None) -> str:
    if _read_text is None:
        raise RuntimeError(
            "read_session texts can be read only inside a session block."
        )
    parts: list[str] = []
    start = 0
    while True:
        args = {"ref": ref, "from": start}
        if session_id:
            args["session_id"] = session_id
        part = await _read_text(args)
        parts.append(part["text"])
        if part.get("next") is None:
            return "".join(parts)
        start = part["next"]


def _cut(text: object, width: int) -> str:
    text = " ".join(str(text).split())
    return text if len(text) <= width else text[: width - 1] + "…"


def _clip(line: str) -> str:
    return line if len(line) <= WIDTH else line[: WIDTH - 1] + "…"


def _size(chars: int) -> str:
    if chars >= 1_000_000:
        return f"{chars / 1_000_000:.1f}M"
    if chars >= 1000:
        return f"{chars / 1000:.1f}k"
    return str(chars)


class Node(GuestDict):
    """A dict whose keys also read as attributes."""

    def __getattr__(self, key: str) -> GuestValue:
        try:
            return self[key]
        except KeyError:
            raise AttributeError(key) from None


class Text(Node):
    """A long text: `chars`, `preview`, and `await text.read()` for all of it."""

    # The session the handle belongs to; the reply names it once, not each ref.
    session_id: str | None = None

    async def read(self) -> str:
        return await _whole(self["ref"], self.session_id)

    def __str__(self) -> str:
        more = "…" if self.get("chars", 0) > len(self.get("preview", "")) else ""
        return f'Text({self.get("chars", 0)} chars: "{_cut(self.get("preview", ""), 120)}{more}")'

    __repr__ = __str__

    def __bool__(self) -> bool:
        return True


def _preview(text: object, width: int = 40) -> str:
    return f'"{_cut(text.get("preview", ""), width)}"' if isinstance(text, dict) else ""


class Block(Node):
    pass


class Iteration(Node):
    pass


class Turn(Node):
    def __getattr__(self, key: str) -> GuestValue:
        if key == "iterations" and key not in self:
            raise AttributeError(
                f"This index has no blocks. Use read_session(turn={self.get('position')})."
            )
        return super().__getattr__(key)

    def line(self) -> str:
        its = self.get("iteration_count", len(self.get("iterations") or []))
        blocks = self.get("block_count") or 0
        failed = self.get("failed_block_count") or 0
        counts = f"{its:>3} it {blocks:>3} b" + (f" {failed} ✗" if failed else "")
        head = f"t{self.get('position')} {str(self.get('status', '')):<8} {counts}  {_preview(self.get('request'))}"
        if self.get("answer"):
            head += f"  → {_preview(self['answer'])}"
        elif self.get("error"):
            head += f"  ✗ {_preview(self['error'])}"
        return _clip(head)

    def detail(self) -> str:
        if "iterations" not in self:
            return f"{self.line()}\nBlocks: read_session(turn={self.get('position')})"
        its = self.get("iterations") or []
        secs = (
            f" · {self['duration_ms'] / 1000:.0f} s" if self.get("duration_ms") else ""
        )
        lines = [
            f"t{self.get('position')} {self.get('status')} · {len(its)} it{secs} · {_preview(self.get('request'), 60)}"
        ]
        for it in its:
            tag = f" i{it.get('position')} {_cut(it.get('model') or '', 14):<14}"
            for route in it.get("routing") or []:
                why = " ".join(
                    str(route.get(k)) for k in ("reason", "error") if route.get(k)
                )
                hop = f"{route.get('from_model') or '?'} → {route.get('to_model') or 'retry'}"
                lines.append(
                    _clip(
                        f"{tag} ⚠ {route.get('kind') or 'routing'} {hop} {_cut(why, 80)}"
                    )
                )
                tag = " " * len(tag)
            for block in it.get("blocks") or []:
                code = _preview(block.get("code"), 30)
                if block.get("error"):
                    rest = f"error  {code}  ✗ {_preview(block['error'], 60)}"
                else:
                    out = block.get("stdout")
                    rest = f"ok     {code}" + (
                        f"  stdout {_size(out['chars'])}" if out else ""
                    )
                for shell in block.get("shells") or []:
                    end = (
                        shell.get("exit")
                        if shell.get("exit") is not None
                        else shell.get("state") or "running"
                    )
                    rest += f"  $ {shell.get('name')} → {end}"
                lines.append(_clip(f"{tag} b{block.get('position')} {rest}"))
                tag = " " * len(tag)
        if self.get("error"):
            lines.append(_clip(f"✗ {_preview(self['error'], 120)}"))
        if self.get("answer"):
            lines.append(f"answer {self['answer']['chars']} chars")
        if len(lines) > LINES:
            hidden = len(lines) - LINES + 1
            lines = (
                lines[: LINES - 2]
                + [f"… {hidden} more lines: walk turn.iterations"]
                + lines[-1:]
            )
        return "\n".join(lines)

    __repr__ = __str__ = detail


class Session(Node):
    """The index of one session: its facts and `turns`."""

    def __str__(self) -> str:
        facts = [
            f'session {str(self.get("id", ""))[:8]} "{_cut(self.get("title") or "", 40)}"'
        ]
        facts += [str(v) for v in (self.get("channel"), self.get("model")) if v]
        facts.append(f"{self.get('turn_count', len(self.turns))} turns")
        turns = self.get("turns") or []
        if len(turns) == 1:
            return f"{_cut(' · '.join(facts), WIDTH)}\n{turns[0].detail()}"
        rows = [t.line() for t in turns]
        room = LINES - 2
        if len(rows) > room:
            half = (room - 1) // 2
            rows = (
                rows[:half]
                + [f"… {len(rows) - 2 * half} turns: s.turns"]
                + rows[-half:]
            )
        if any("iterations" in t for t in turns):
            hint = "Read a text: await s.turns[i].iterations[j].blocks[k].stdout.read()"
        else:
            hint = "Blocks: read_session(turn=N). Read a text: await s.turns[i].answer.read()"
        return "\n".join([_cut(" · ".join(facts), WIDTH), *rows, hint])

    __repr__ = __str__


class Match(Node):
    pass


class Matches(GuestList):
    """Search matches: a list of Match, with words, matched_words, turns_scanned and count."""

    turns_scanned: int | None

    def __init__(self, value: dict[str, GuestValue]) -> None:
        sid = value.get("session_id")
        super().__init__(_wrap(m, Match, sid) for m in value.get("matches") or [])
        for key in ("words", "matched_words", "turns_scanned", "count"):
            setattr(self, key, value.get(key))

    def __str__(self) -> str:
        head = f"{self.count} matches · {self.turns_scanned} turns scanned"
        rows = []
        for m in self[: LINES - 2]:
            place = f"t{m.get('turn')}" + "".join(
                f"{p[0]}{m[p]}" for p in ("iteration", "block") if m.get(p) is not None
            )
            rows.append(
                _clip(
                    f"{place} {m.get('part')}:{m.get('line')}  {_cut(m.get('text'), WIDTH)}"
                )
            )
        if len(self) > len(rows):
            rows.append(
                f"… {len(self) - len(rows)} more: m[i].text, await m[i].source.read()"
            )
        return "\n".join([head, *rows])

    __repr__ = __str__


_KINDS = {"turns": Turn, "iterations": Iteration, "blocks": Block}


def _wrap(
    value: GuestValue, kind: type[Node] = Node, session_id: str | None = None
) -> GuestValue:
    if isinstance(value, list):
        return [_wrap(item, kind, session_id) for item in value]
    if not isinstance(value, dict):
        return value
    if set(value) == {"$text"}:
        text = Text(value["$text"])
        text.session_id = session_id
        return text
    return kind(
        {
            key: _wrap(item, _KINDS.get(key, Node), session_id)
            for key, item in value.items()
        }
    )


def convert(value: GuestValue) -> GuestValue:
    """The Python object of one read_session reply."""
    if isinstance(value, dict) and "matches" in value:
        return Matches(value)
    if isinstance(value, dict) and "session" in value:
        sid = (value["session"] or {}).get("id")
        return Session(
            _wrap(
                {**value["session"], "turns": value.get("turns") or []}, session_id=sid
            )
        )
    return _wrap(value)


async def read(reply: Awaitable[GuestValue]) -> GuestValue:
    """Await one read_session reply; a reply too large for one result comes by parts."""
    value = await reply
    if isinstance(value, dict) and set(value) == {"$reply"}:
        value = json.loads(await _whole(value["$reply"]["ref"]))
    return convert(value)
