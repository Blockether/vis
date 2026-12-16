"""Return results from slash command callbacks."""

from __future__ import annotations

from typing import Literal, TypedDict

from blockether.vis._ops import operation
from blockether.vis._wire import JSONValue

__all__ = ["ok", "error"]


class SlashResult(TypedDict):
    marker: Literal["slash_result"]
    status: Literal["ok", "error"]
    title: str
    body: str | None
    data: JSONValue


@operation("slash.ok")
def ok(text: object, body: str | None = None, data: JSONValue = None) -> SlashResult:
    """Return a successful command result."""
    ...


@operation("slash.error")
def error(text: object, body: str | None = None, data: JSONValue = None) -> SlashResult:
    """Return a command error."""
    ...


def _result(
    status: Literal["ok", "error"],
    text: object,
    body: str | None = None,
    data: JSONValue = None,
) -> SlashResult:
    return {
        "marker": "slash_result",
        "status": status,
        "title": str(text),
        "body": body,
        "data": data,
    }
