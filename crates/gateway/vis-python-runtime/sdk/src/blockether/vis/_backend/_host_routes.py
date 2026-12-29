"""Encode and decode the scoped gateway exchange for extension backends."""

from __future__ import annotations

import base64
import json
from collections.abc import Mapping
from typing import TYPE_CHECKING, cast
from urllib.parse import quote

from blockether.vis import errors
from blockether.vis._backend._routes import RouteBackend
from blockether.vis._backend._transport import (
    _OPERATIONS,
    Response,
    _decode_route,
    _gateway_error,
    _query_text,
)
from blockether.vis._ops import table
from blockether.vis._wire import to_wire

if TYPE_CHECKING:
    from blockether.vis import _types_generated as _types
    from blockether.vis._wire import JSONValue


class HostRoutes(RouteBackend):
    """Share the gateway exchange format, not a transport or a call lifetime."""

    @staticmethod
    def _admit(op: str) -> None:
        if op in table()["host_denied"]:
            raise errors.PermissionDenied(f"An extension cannot call {op}")

    @staticmethod
    def _frame(
        method: str,
        path: str,
        path_params: Mapping[str, object],
        query: Mapping[str, object] | None,
        body: object,
    ) -> _types.ExtensionHostGatewayRequestServicePayload:
        def segment(part: str) -> str:
            if not part.startswith(":"):
                return part
            value = str(path_params[part[1:]])
            if not value or value in {".", ".."}:
                raise ValueError("path identifiers must be nonempty, non-dot segments")
            return quote(value, safe="")

        frame: _types.ExtensionHostGatewayRequestServicePayload = {
            "method": method,
            "route": "/".join(map(segment, path.split("/"))),
        }
        if query:
            frame["query"] = _query_text(query)
        if _OPERATIONS[(method, path)]["request"] == "binary":
            frame["content"] = base64.b64encode(
                bytes(cast("bytes | bytearray", body))
            ).decode("ascii")
        elif body is not None:
            wire_body = to_wire(body)
            if method == "POST" and path == "/v1/events":
                frame["body_json"] = json.dumps(wire_body, allow_nan=False)
            else:
                frame["body"] = cast("JSONValue", wire_body)
        return frame

    @staticmethod
    def _response(reply: object) -> Response:
        try:
            envelope = cast("_types.ExtensionHostGatewayRequestServiceResult", reply)
            status = envelope["status"]
            headers = envelope.get("headers") or {}
            content = base64.b64decode(envelope["content"], validate=True)
            if type(status) is not int or not isinstance(headers, dict):
                raise ValueError("bad host reply fields")
        except (ValueError, TypeError, KeyError):
            raise errors.ProtocolError("malformed host reply") from None
        if not 200 <= status < 300:
            error = _gateway_error(status, content)
            if status == 403:
                raise errors.PermissionDenied(str(error)) from None
            raise error from None
        rows = {name: str(value) for name, value in headers.items()}
        return Response(status, content, rows)

    @staticmethod
    def _decode(method: str, path: str, response: Response) -> object:
        return _decode_route(path, response, _OPERATIONS[(method, path)])

    def _request(
        self,
        method: str,
        path: str,
        path_params: Mapping[str, str],
        query: Mapping[str, object],
        body: object,
        timeout: float | None,
    ) -> object:
        reply = self.request(
            method, path, path=path_params, query=query, body=body, timeout=timeout
        )
        return self._decode(method, path, reply)

    async def _arequest(
        self,
        method: str,
        path: str,
        path_params: Mapping[str, str],
        query: Mapping[str, object],
        body: object,
        timeout: float | None,
    ) -> object:
        reply = await self.arequest(
            method, path, path=path_params, query=query, body=body, timeout=timeout
        )
        return self._decode(method, path, reply)
