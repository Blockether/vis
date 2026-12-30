"""Ask the person a question and find input requests."""

from __future__ import annotations

import re
from collections.abc import Mapping
from typing import TYPE_CHECKING, TypeVar, Unpack, cast

from blockether.vis import errors, secrets
from blockether.vis._ops import Maker, operation
from blockether.vis._ui_types import NodeInput
from blockether.vis._wire import JSONValue, _LazyModule

if TYPE_CHECKING:
    from blockether.vis import InputRequest, Session
    from blockether.vis import _types_generated as _types
    from blockether.vis._backend import Args
else:
    _types = _LazyModule("blockether.vis._types_generated")

__all__ = ["ask", "pending"]
_AnswerDefault = TypeVar("_AnswerDefault")


class Answer:
    """The result of `hitl.ask(...)`. Test it for truth to see if the form was submitted.

    After a submission, `values` has one key for each field. A password or one-time
    code with a value holds a `vis-secret:` handle, not plaintext. When the form was
    not submitted, `values` can be empty.
    """

    def __init__(self, raw: _types.ViewAnswer | None) -> None:
        self.is_submitted: bool = raw is not None and bool(raw.get("is_submitted"))
        self.reason: str = str((raw and raw.get("reason")) or "cancelled")
        self.request_id: str | None = raw.get("request_id") if raw else None
        values = cast("Mapping[str, JSONValue]", (raw and raw.get("values")) or {})
        self.values: dict[str, JSONValue] = dict(values)

    def __bool__(self) -> bool:
        """Return True when the form was submitted."""
        return self.is_submitted

    def __contains__(self, name: object) -> bool:
        """Return True when the answer has a field with this name."""
        return str(name) in self.values

    def __getitem__(self, name: str) -> JSONValue:
        """Return the value of one field. Raise KeyError for an unknown name."""
        return self.values[str(name)]

    def get(
        self, name: str, default: _AnswerDefault | None = None
    ) -> JSONValue | _AnswerDefault:
        """Return the value of one field, or `default` when the value is None or absent."""
        v = self.values.get(str(name))
        return default if v is None else v

    def reveal(self, name: str) -> str | None:
        """Return the plaintext behind the handle of a password or otp field, or None.

        Use it only on the trusted side, and never log the result.
        """
        handle = self.values.get(str(name))
        return secrets.reveal(handle) if isinstance(handle, str) and handle else None

    def __repr__(self) -> str:
        return (
            f"Answer(is_submitted={self.is_submitted!r}, reason={self.reason!r}, "
            f"fields={sorted(self.values)!r})"
        )


def _answer(raw: _types.ViewAnswer | Answer | None, _: Maker) -> Answer:
    return raw if isinstance(raw, Answer) else Answer(raw)


def _requests(raw: object, maker: Maker) -> list[InputRequest]:
    from blockether.vis._entities.inputrequest import InputRequest

    if not isinstance(raw, list) or any(
        not isinstance(row, dict)
        or not isinstance(row.get("id"), str)
        or not row["id"]
        or not isinstance(row.get("session_id"), str)
        or not isinstance(row.get("title"), str)
        or not isinstance(row.get("nodes"), list)
        for row in raw
    ):
        raise errors.ProtocolError("invalid input view response")
    return maker.many(InputRequest, raw)


def _check_node_keys(nodes: object) -> None:
    if not isinstance(nodes, (tuple, list)):
        return
    for node in nodes:
        if not isinstance(node, Mapping):
            continue
        for key in node:
            if isinstance(key, str) and re.search(r"[A-Z-]", key):
                spelling = re.sub(r"([a-z0-9])([A-Z])", r"\1_\2", key)
                spelling = spelling.lower().replace("-", "_")
                raise ValueError(f"Use {spelling!r}, not {key!r}, in an input node")
        _check_node_keys(node.get("children"))


def _validate_ask(args: Args) -> None:
    _check_node_keys(args["nodes"])


@operation("hitl.ask", result=_answer, validate=_validate_ask)
def ask(
    title: str, *nodes: NodeInput, **options: Unpack[_types.HitlAskOptions]
) -> Answer:
    """Show an input form and wait for its answer.

    A field can use a synchronous validator that accepts its value and,
    optionally, all values in the form.
    """
    ...


@operation("hitl.pending", result=_requests)
def pending(session: Session | None = None) -> list[InputRequest]:
    """List outstanding input requests in a session."""
    ...
