"""Encode and decode the scoped gateway exchange for extension backends."""

from __future__ import annotations

import base64
import json
import re
from collections.abc import Mapping
from typing import Any
from urllib.parse import quote, urlencode

from blockether.vis import errors
from blockether.vis._backend._routes import RouteBackend
from blockether.vis._backend._transport import Response, _decode_route
from blockether.vis._contracts import schema
from blockether.vis._ops import table
from blockether.vis._wire import to_wire

_OPERATIONS = {
    (method.upper(), entry["path"]): spec
    for entry in schema("gateway")["x-vis-routes"]
    if entry["audience"] == "sdk"
    for method, spec in entry["operations"].items()
}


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
        path_params: Mapping[str, Any],
        query: Mapping[str, Any],
        body: Any,
    ) -> dict[str, Any]:
        def segment(part: str) -> str:
            if not part.startswith(":"):
                return part
            value = str(path_params[part[1:]])
            if not value or value in {".", ".."}:
                raise ValueError("path identifiers must be nonempty, non-dot segments")
            return quote(value, safe="")

        frame = {
            "method": method,
            "route": "/".join(map(segment, path.split("/"))),
        }
        if query:
            frame["query"] = urlencode(query)
        if _OPERATIONS[(method, path)]["request"] == "binary":
            frame["content"] = base64.b64encode(bytes(body)).decode("ascii")
        elif body is not None:
            wire_body = to_wire(body)
            if method == "POST" and path == "/v1/events":
                frame["body_json"] = json.dumps(wire_body, allow_nan=False)
            else:
                frame["body"] = wire_body
        return frame

    @staticmethod
    def _response(envelope: Any) -> Response:
        try:
            status = envelope["status"]
            headers = envelope.get("headers") or {}
            content = base64.b64decode(envelope["content"], validate=True)
            if type(status) is not int or not isinstance(headers, dict):
                raise ValueError("bad host reply fields")
        except (ValueError, TypeError, KeyError):
            raise errors.ProtocolError("malformed host reply") from None
        if not 200 <= status < 300:
            code = "http_error"
            try:
                reply = json.loads(content[:65536])
                candidate = (reply.get("error") or {}).get("type") or reply.get(
                    "reason"
                )
                if isinstance(candidate, str) and re.fullmatch(
                    r"[a-z][a-z0-9_-]{0,63}", candidate
                ):
                    code = candidate
            except (AttributeError, ValueError):
                pass
            error = errors.GatewayError(status, code)
            if status == 403:
                raise errors.PermissionDenied(str(error)) from None
            raise error from None
        return Response(status, content, headers)

    @staticmethod
    def _decode(method: str, path: str, response: Response) -> Any:
        return _decode_route(path, response, _OPERATIONS[(method, path)])

    def _request(
        self,
        method: str,
        path: str,
        path_params: Mapping[str, Any],
        query: Mapping[str, Any],
        body: Any,
        timeout: float | None,
    ) -> Any:
        reply = self.request(
            method, path, path=path_params, query=query, body=body, timeout=timeout
        )
        return self._decode(method, path, reply)

    async def _arequest(
        self,
        method: str,
        path: str,
        path_params: Mapping[str, Any],
        query: Mapping[str, Any],
        body: Any,
        timeout: float | None,
    ) -> Any:
        reply = await self.arequest(
            method, path, path=path_params, query=query, body=body, timeout=timeout
        )
        return self._decode(method, path, reply)
