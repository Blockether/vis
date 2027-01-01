"""The native Authority tests replay the same private SDK fixture."""

import asyncio
import json
import time
from dataclasses import replace
from pathlib import Path

import pytest
from blockether.vis._backend._native_auth import Binding, Denied, Session

FIXTURE = Path(__file__).with_name("native_auth.json")
PIN = Binding(
    "https://gateway.invalid",
    bytes(32),
    bytes([1]) * 32,
    bytes([2]) * 32,
    (0, 0, 0),
    "interactive",
)


@pytest.mark.parametrize(
    "origin",
    [
        "https://office.example:8443",
        "https://[::1]",
        "https://100.64.1.2",
        "http://127.0.0.1",
        "http://[::1]",
        "http://127.0.0.1:7891",
        "http://[::1]:7891",
    ],
)
def test_native_origin(origin):
    assert replace(PIN, origin=origin).origin == origin


@pytest.mark.parametrize(
    "origin",
    [
        "http://127.0.0.1:80",
        "http://[::1]:80",
        "http://office.example",
        "http://192.168.1.2:7800",
        "http://localhost:7891",
        "https://user@office.example",
        "https://office.example/",
        "https://office.example?",
        "https://office.example#",
        "https://office.example:0",
        "https://office.example:65536",
        "https://office.example:443",
        "https://Office.Example",
        "https://office.example.",
        "https://127.1",
        "https://[::ffff:7f00:1]",
        "https://[fe80::1%25lo]",
        "https://bad_name",
        "https://office.example\n",
        "https://office.example/path",
        "file:///tmp",
    ],
)
def test_refuse_noncanonical_native_origin(origin):
    with pytest.raises(Denied):
        replace(PIN, origin=origin)


def encode(body):
    return json.dumps(body, separators=(",", ":")).encode()


class Port:
    binding = PIN
    bad = False
    expired = False
    closed = False
    generation = 0
    calls = 0
    refresh_offset = 0

    def issue(self, binding, refresh):
        assert binding == self.binding and not self.closed
        now = time.time_ns() // 1_000_000
        body = json.loads(FIXTURE.read_bytes())["challenge"]
        body.update(
            client=list(binding.client),
            gateway=list(binding.gateway),
            issued_at=now,
            expires_at=now + 60000,
            nonce=[self.generation] * 32,
        )
        body["credential"].update(
            human=list(binding.human),
            refresh=refresh,
            generation=self.generation + 1 + (self.refresh_offset if refresh else 0),
            client_purpose=binding.purpose,
        )
        self.pending = encode(body)
        return self.pending

    def finish(self, document):
        assert document == self.pending
        self.pending = None
        if self.bad:
            raise Denied
        self.generation += 1
        self.expired = False

    def dispatch(self, operation, payload):
        self.calls += 1
        if self.expired or self.closed:
            raise Denied
        return payload

    def logout(self):
        self.closed = True


def test_shared_lifecycle():
    port = Port()
    session = Session(port, PIN)
    for step in json.loads(FIXTURE.read_bytes())["steps"]:
        match step:
            case "bad-proof":
                bad = Port()
                bad.bad = True
                denied = Session(bad, PIN)
                with pytest.raises(Denied):
                    denied.login()
                denied.logout()
            case "login":
                active = session.login()
            case "dispatch":
                assert session.dispatch(active, "read", b"ok") == b"ok"
            case "expired":
                port.expired = True
                with pytest.raises(Denied):
                    session.dispatch(active, "write", b"")
            case "renew":
                stale, active = active, session.renew(active)
            case "stale":
                with pytest.raises(Denied):
                    session.dispatch(stale, "stream.next", b"")
                with pytest.raises(Denied):
                    session.renew(stale)
            case "logout":
                stale = active
                session.logout()
            case _:
                pytest.fail(step)
    assert port.closed and port.calls == 3


def test_async_rotation():
    async def run():
        port = Port()
        port.binding = replace(PIN, purpose="automation")
        session = Session(port, port.binding)
        old = await session.alogin()
        results = await asyncio.gather(
            session.arenew(old), session.arenew(old), return_exceptions=True
        )
        assert sum(isinstance(r, Denied) for r in results) == 1
        (current,) = [r for r in results if not isinstance(r, Exception)]
        with pytest.raises(Denied):
            await session.adispatch(old, "stream.next", b"")
        assert await session.adispatch(current, "read", b"x") == b"x"
        await session.alogout()
        with pytest.raises(Denied):
            await session.arenew(current)
        assert port.closed and port.generation == 2

    asyncio.run(run())


def test_mismatched_host_or_failed_refresh():
    port = Port()
    with pytest.raises(Denied):
        Session(port, replace(PIN, origin="https://other.invalid"))
    with pytest.raises(Denied):
        replace(PIN, purpose="service")
    session = Session(port, PIN)
    active = session.login()
    port.bad = True
    with pytest.raises(Denied):
        session.renew(active)
    with pytest.raises(Denied):
        session.dispatch(active, "write", b"")
    with pytest.raises(Denied):
        session.login()
    session.logout()
    assert port.closed and port.calls == 0


@pytest.mark.parametrize("offset", [-1, 1])
def test_renewal_refuses_wrong_signed_generation_before_finish(offset):
    port = Port()
    session = Session(port, PIN)
    active = session.login()
    port.refresh_offset = offset
    with pytest.raises(Denied):
        session.renew(active)
    assert port.generation == 1  # finish was not called for the wrong generation
    with pytest.raises(Denied):
        session.dispatch(active, "write", b"")
    session.logout()


def test_challenge_before_proof():
    doc = Port().issue(PIN, False)
    body = json.loads(doc)
    now = body["issued_at"]
    PIN.check(doc, False, now + 59999)
    for invalid in [now - 1, now + 60000]:
        with pytest.raises(Denied):
            PIN.check(doc, False, invalid)
    for key, value in [
        ("action", "enroll"),
        ("gateway", [1] * 32),
        ("client", [1] * 32),
        ("nonce", [True] * 32),
        ("epoch", False),
        ("extra", 0),
        ("expires_at", now + 60001),
    ]:
        with pytest.raises(Denied):
            PIN.check(encode(body | {key: value}), False, now)
    for key, value in [
        ("refresh", True),
        ("generation", -1),
        ("generation", 0),
        ("generation", (1 << 64) - 1),
        ("human", [2] * 32),
        ("surface", "browser"),
        ("client_purpose", "automation"),
        ("epochs", [1, 0, 0]),
    ]:
        with pytest.raises(Denied):
            PIN.check(
                encode(body | {"credential": body["credential"] | {key: value}}),
                False,
                now,
            )
    for malformed in [b"", b" " + doc, b'{"epoch":0,' + doc[1:], b"[" * 2049]:
        with pytest.raises(Denied):
            PIN.check(malformed, False, now)
