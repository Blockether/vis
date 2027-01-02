"""Send tools through the routes of their own client, independent of ambient bindings."""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass
from typing import TYPE_CHECKING, cast

from blockether.vis import errors
from blockether.vis._wire import JSONValue

if TYPE_CHECKING:
    from blockether.vis._backend._route_methods import AsyncRoutes, Routes
    from blockether.vis._types_generated import ClientCallResult, SessionToolRequest


def _body(name: str, args: list[JSONValue], kwargs: Mapping[str, object]) -> JSONValue:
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

    def call(
        self, name: str, args: list[JSONValue], kwargs: Mapping[str, object]
    ) -> JSONValue:
        if not self.session:
            raise errors.NoSession("Missing session")
        return _result(
            self.routes.post_session_tools(self.session, body=_body(name, args, kwargs))
        )


@dataclass(frozen=True)
class AsyncTransport:
    routes: AsyncRoutes
    session: str | None

    async def call(
        self, name: str, args: list[JSONValue], kwargs: Mapping[str, object]
    ) -> JSONValue:
        if not self.session:
            raise errors.NoSession("Missing session")
        return _result(
            await self.routes.post_session_tools(
                self.session, body=_body(name, args, kwargs)
            )
        )
