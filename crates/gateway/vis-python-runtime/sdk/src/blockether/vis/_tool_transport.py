"""Send tools through the routes of their own client, independent of ambient bindings."""

from __future__ import annotations

from dataclasses import dataclass
from typing import TYPE_CHECKING, cast

from blockether.vis import errors
from blockether.vis._contracts import validate
from blockether.vis._wire import JSONValue, Keywords

if TYPE_CHECKING:
    from blockether.vis._backend._route_methods import AsyncRoutes, Routes
    from blockether.vis._types_generated import (
        BrowserPost,
        BrowserTab,
        ClientCallResult,
        SessionToolRequest,
    )


def tab(value: JSONValue) -> BrowserTab:
    return cast("BrowserTab", validate("gateway", "browser_tab", value))


def _items(value: JSONValue) -> list[JSONValue]:
    if not isinstance(value, list):
        raise ValueError("Expected a list of tool results")
    return value


def tabs(value: JSONValue) -> list[BrowserTab]:
    return [tab(item) for item in _items(value)]


def posts(value: JSONValue) -> list[BrowserPost]:
    return [
        cast("BrowserPost", validate("gateway", "browser_post", item))
        for item in _items(value)
    ]


def profiles(value: JSONValue) -> list[str]:
    items = _items(value)
    if not all(isinstance(item, str) for item in items):
        raise ValueError("Invalid browser profile")
    return cast(list[str], items)


def empty(value: JSONValue) -> None:
    if value is not None:
        raise ValueError("Expected an empty result")


def _body(name: str, args: list[JSONValue], kwargs: Keywords) -> JSONValue:
    request: SessionToolRequest = {
        "name": name,
        "args": args,
        "kwargs": cast(dict[str, JSONValue], dict(kwargs)),
    }
    return cast(JSONValue, request)


def _result(reply: ClientCallResult) -> JSONValue:
    if reply["status"] == "failure":
        raise RuntimeError(reply["error"]["message"])
    return reply["result"]


@dataclass(frozen=True)
class Transport:
    routes: Routes
    session: str | None

    def call(self, name: str, args: list[JSONValue], kwargs: Keywords) -> JSONValue:
        from blockether.vis._session_tools import tool_timeout

        if not self.session:
            raise errors.NoSession("Missing session")
        return _result(
            self.routes.post_session_tools(
                self.session, body=_body(name, args, kwargs), timeout=tool_timeout(name)
            )
        )


@dataclass(frozen=True)
class AsyncTransport:
    routes: AsyncRoutes
    session: str | None

    async def call(
        self, name: str, args: list[JSONValue], kwargs: Keywords
    ) -> JSONValue:
        from blockether.vis._session_tools import tool_timeout

        if not self.session:
            raise errors.NoSession("Missing session")
        return _result(
            await self.routes.post_session_tools(
                self.session, body=_body(name, args, kwargs), timeout=tool_timeout(name)
            )
        )
