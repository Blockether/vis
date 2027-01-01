"""Private native SDK sessions. Not an HTTP backend or a service lease."""

from __future__ import annotations

import asyncio
import json
import re
import threading
import time
from dataclasses import dataclass
from ipaddress import IPv6Address, ip_address
from typing import Literal, Protocol


class Denied(Exception):
    pass


def _canonical_origin(origin: str) -> bool:
    from urllib.parse import urlsplit

    try:
        url = urlsplit(origin)
        host, port = url.hostname, url.port
    except ValueError:
        return False
    if not host or port == 0 or "%" in host:
        return False
    try:
        ip = ip_address(host)
    except ValueError:
        if len(host) > 253 or not re.match(r"[a-z]", host.rsplit(".", 1)[-1]):
            return False
        if not all(
            re.fullmatch(r"[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?", label)
            for label in host.split(".")
        ):
            return False
        ip = None
    if isinstance(ip, IPv6Address):
        if ip.ipv4_mapped is not None:
            return False
        host = f"[{ip}]"
    if url.scheme == "http" and (ip is None or not ip.is_loopback):
        return False
    if url.scheme not in ("http", "https"):
        return False
    default = 80 if url.scheme == "http" else 443
    suffix = f":{port}" if port not in (None, default) else ""
    return origin == f"{url.scheme}://{host}{suffix}"


def _uint(value: object) -> bool:
    return type(value) is int and 0 <= value < 2**64


@dataclass(frozen=True, slots=True)
class Binding:
    # The host supplies a canonical origin, not a URL from a request.
    origin: str
    gateway: bytes
    human: bytes
    client: bytes
    epochs: tuple[int, int, int]
    purpose: Literal["interactive", "automation"]

    def __post_init__(self) -> None:
        ids = (self.gateway, self.human, self.client)
        if (
            type(self.origin) is not str
            or not _canonical_origin(self.origin)
            or any(type(i) is not bytes or len(i) != 32 for i in ids)
            or len(set(ids)) != 3
            or type(self.epochs) is not tuple
            or len(self.epochs) != 3
            or not all(map(_uint, self.epochs))
            or self.purpose not in ("interactive", "automation")
        ):
            raise Denied

    def check(self, document: bytes, refresh: bool, now: int) -> int:
        # Rebuild the exact signed bytes. Reject duplicates, alternate encodings,
        # extra terms and JSON booleans in integer fields.
        if type(document) is not bytes or len(document) > 2048:
            raise Denied
        try:
            body = json.loads(document)
            issued = body["issued_at"]
            generation = body["credential"]["generation"]
            nonce = body["nonce"]
        except (ValueError, KeyError, TypeError, RecursionError):
            raise Denied from None
        if (
            not _uint(issued)
            or not _uint(issued + 60000)
            or not issued <= now < issued + 60000
            or not _uint(generation)
            or generation == 0
            or not _uint(generation + 1)
            or not isinstance(nonce, list)
            or len(nonce) != 32
            or not all(_uint(n) and n < 256 for n in nonce)
        ):
            raise Denied
        expected = {
            "action": "authenticate",
            "client": list(self.client),
            "credential": {
                "client_purpose": self.purpose,
                "epochs": self.epochs,
                "generation": generation,
                "human": list(self.human),
                "refresh": refresh,
                "surface": "native",
            },
            "epoch": self.epochs[2],
            "expires_at": issued + 60000,
            "gateway": list(self.gateway),
            "issued_at": issued,
            "nonce": nonce,
        }
        if document != json.dumps(expected, separators=(",", ":")).encode():
            raise Denied
        return int(generation)


class Host(Protocol):
    """Exclusive trusted port, pinned independently to one approved binding.

    Keep keys, pending exchanges and tickets native. Finish only the exact live
    exchange with hybrid ClientProof. Gate every commit (including each stream
    write) through Authority and scope streams and caches to this generation.
    Retire them on rotation, expiry and logout. Never redirect or retry.
    Route dispatch uses the SDK port envelope documented in DEVELOPMENT.md.
    """

    @property
    def binding(self) -> Binding: ...
    def issue(self, binding: Binding, refresh: bool) -> bytes: ...
    def finish(self, document: bytes) -> None: ...
    def dispatch(self, operation: str, payload: bytes) -> bytes: ...
    def logout(self) -> None: ...


class Session:
    """One host per session. A failed exchange requires explicit disposal."""

    def __init__(self, host: Host, binding: Binding) -> None:
        if type(binding) is not Binding or host.binding != binding:
            raise Denied
        self._host = host
        self._binding = binding
        self._lock = threading.Lock()
        self._state = "new"
        self._generation = object()
        self._signed_generation: int | None = None

    def _exchange(self, refresh: bool, generation: object | None) -> object:
        with self._lock:
            if self._state != ("active" if refresh else "new"):
                raise Denied
            if refresh and generation is not self._generation:
                raise Denied
            self._state = "failed"
            document = self._host.issue(self._binding, refresh)
            signed = self._binding.check(document, refresh, time.time_ns() // 1_000_000)
            if refresh and signed != self._signed_generation:
                raise Denied
            self._host.finish(document)
            # A successful Authority replace advances the signed generation once.
            self._signed_generation = signed + 1
            self._generation = object()
            self._state = "active"
            return self._generation

    def login(self) -> object:
        return self._exchange(False, None)

    def renew(self, generation: object) -> object:
        return self._exchange(True, generation)

    def _check(self, generation: object) -> None:
        if self._state != "active" or generation is not self._generation:
            raise Denied

    def check(self, generation: object) -> None:
        with self._lock:
            self._check(generation)

    def dispatch(self, generation: object, operation: str, payload: bytes) -> bytes:
        with self._lock:
            self._check(generation)
            return self._host.dispatch(operation, payload)

    def logout(self, generation: object | None = None) -> None:
        with self._lock:
            if generation is not None and generation is not self._generation:
                return
            if self._state != "closed":
                self._state = "failed"
                self._host.logout()
                self._state = "closed"

    async def alogin(self) -> object:
        return await asyncio.to_thread(self.login)

    async def arenew(self, generation: object) -> object:
        return await asyncio.to_thread(self.renew, generation)

    async def adispatch(
        self, generation: object, operation: str, payload: bytes
    ) -> bytes:
        return await asyncio.to_thread(self.dispatch, generation, operation, payload)

    async def alogout(self) -> None:
        await asyncio.to_thread(self.logout)
