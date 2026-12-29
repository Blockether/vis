"""Send typed access requests for supported loose-extension operations."""

from __future__ import annotations

import ipaddress
import os
import re
import socket
import sys
from contextlib import contextmanager, nullcontext
from threading import get_ident
from weakref import WeakSet

from vis_extension_dependencies import Fault

TYPE_CHECKING = False
if TYPE_CHECKING:
    from collections.abc import Iterator
    from contextlib import AbstractContextManager
    from typing import ClassVar

    from vis_extension_peer import CallId, HostCall

_EXEC_EVENTS = frozenset({"subprocess.Popen", "os.exec", "os.posix_spawn"})
_EXEC = re.compile(r"[A-Za-z0-9_][A-Za-z0-9_.+-]{0,127}")
_DNS = re.compile(r"[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?")


def executable_name(value: object) -> str | None:
    if type(value) is bytes:
        value = os.fsdecode(value)
    if type(value) is str:
        name = os.path.basename(value)
        if _EXEC.fullmatch(name):
            return name
    return None


def connection_name(address: object) -> str | None:
    if type(address) is not tuple or len(address) not in (2, 4):
        return None
    host, port = address[:2]
    if type(host) is not str or type(port) is not int or not 1 <= port <= 65535:
        return None
    if not 1 <= len(host) <= 254 or not host.isascii() or "%" in host:
        return None
    if len(address) == 4 and address[3] != 0:
        return None
    try:
        ip = ipaddress.ip_address(host)
    except ValueError:
        host = host.removesuffix(".").lower()
        if (
            not host
            or len(host) > 253
            or not all(_DNS.fullmatch(label) for label in host.split("."))
        ):
            return None
    else:
        host = f"[{ip}]" if ip.version == 6 else str(ip)
    return f"{host}:{port}"


def requested_name(kind: object, name: object) -> str | None:
    if type(kind) is not str or type(name) is not str:
        return None
    if kind == "exec":
        return name if _EXEC.fullmatch(name) else None
    if kind != "network" or not 1 <= len(name) <= 262:
        return None
    host, _, port = name.rpartition(":")
    if not 1 <= len(port) <= 5 or not port.isascii() or not port.isdecimal():
        return None
    bracketed = host.startswith("[") and host.endswith("]")
    if bracketed:
        host = host[1:-1]
    result = connection_name((host, int(port)))
    return (
        result if result is not None and result.startswith("[") == bracketed else None
    )


class AccessRequests:
    """The operating-system jail remains the authority for all operations.

    Every extension of a worker has its own requests, and one process-wide audit
    hook routes each operation to the extension whose call runs on this thread.
    """

    _all: ClassVar[WeakSet[AccessRequests]] = WeakSet()
    _hooked: ClassVar[bool] = False

    def __init__(self) -> None:
        # The thread of the running call, its extension, its ID and its host call.
        self._active: tuple[int, str, CallId, HostCall] | None = None
        AccessRequests._all.add(self)
        if not AccessRequests._hooked:
            sys.addaudithook(AccessRequests._audit)
            AccessRequests._hooked = True

    @contextmanager
    def activate(
        self, extension: str, call: CallId, exchange: HostCall
    ) -> Iterator[None]:
        from blockether.vis.access import _handler

        parent = self._active
        active = (get_ident(), extension, call, exchange)
        self._active = active

        def request(kind: str, name: str) -> None:
            if self._active is not active:
                raise Fault(
                    "access-denied",
                    "Use the active extension call for this access request.",
                )
            self._request(kind, requested_name(kind, name))

        token = _handler.set(request)
        try:
            yield
        finally:
            _handler.reset(token)
            self._active = parent

    @staticmethod
    def _audit(event: str, args: tuple[object, ...]) -> None:
        if event in _EXEC_EVENTS:
            kind = "exec"
            name = executable_name(args[0]) if args else None
        elif event == "socket.connect" and len(args) == 2:
            sock, address = args
            if getattr(sock, "family", None) not in (socket.AF_INET, socket.AF_INET6):
                return
            kind = "network"
            name = connection_name(address)
        else:
            return
        thread = get_ident()
        for requests in list(AccessRequests._all):
            active = requests._active
            if active is not None and active[0] == thread:
                requests._request(kind, name)
                return
        raise Fault(
            "access-denied",
            "This operation needs an active call and a valid access identity.",
        )

    def _request(self, kind: str, name: str | None) -> None:
        active = self._active
        if name is None or active is None or active[0] != get_ident():
            raise Fault(
                "access-denied",
                "This operation needs an active call and a valid access identity.",
            )
        _, extension, call, exchange = active
        reply = exchange(
            call, "access-request", {"extension": extension, "kind": kind, "name": name}
        )
        if not isinstance(reply, dict) or reply.get("is_approved") is not True:
            raise Fault(
                "access-denied",
                "Approve the access request before retrying this operation.",
            )


def active_access(
    requests: AccessRequests | None, extension: str, call: CallId, exchange: HostCall
) -> AbstractContextManager[None]:
    if requests is None:
        return nullcontext()
    return requests.activate(extension, call, exchange)
