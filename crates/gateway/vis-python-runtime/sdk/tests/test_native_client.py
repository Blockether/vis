"""Exercise the explicit Native client without a gateway or legacy transport."""

import asyncio
import base64
import json
from threading import Event

import pytest
from blockether.vis import AsyncClient, Client, errors, events
from blockether.vis import Session as SdkSession
from blockether.vis.aio import events as aio_events
from test_native_auth import PIN, Port, encode


class RoutesPort(Port):
    def __init__(self):
        self.operations = []
        self.streams = set()
        self.outage = False
        self.entered = None
        self.release = None
        self.frames = None
        self.block_finish = False

    def finish(self, document):
        if self.block_finish:
            self.entered.set()
            assert self.release.wait(5)
        super().finish(document)
        self.streams.clear()

    def dispatch(self, operation, payload):
        from blockether.vis._backend._native_auth import Denied

        request = json.loads(payload)
        self.operations.append((operation, request, self.generation))
        if self.expired or self.closed:
            self.streams.clear()
            raise Denied("must not leak host errors")
        if operation == "request":
            if self.outage:
                raise OSError("must not leak host errors")
            return encode(
                {
                    "status": 200,
                    "headers": {"content-type": "application/json"},
                    "content": base64.b64encode(
                        encode(
                            {"generation": self.generation, "id": "scoped"}
                            if request["target"] == "/v1/sessions/scoped"
                            else {"generation": self.generation}
                        )
                    ).decode(),
                }
            )
        handle = request["stream"]
        if operation == "stream.open":
            if self.entered is not None:
                self.entered.set()
                assert self.release.wait(5)
            self.streams.add(handle)
            return b""
        assert handle in self.streams
        if operation == "stream.close":
            self.streams.remove(handle)
            return b""
        assert operation == "stream.next"
        if self.frames is not None:
            return self.frames.pop(0)
        body = {"topic": "example.signal", "scope": "session", "published_at": 10}
        return b"data: " + encode(body) + b"\n\n"

    def logout(self):
        super().logout()
        self.streams.clear()


@pytest.fixture
def native(monkeypatch):
    from blockether.vis._backend._native_auth import Session
    from blockether.vis._backend.gateway import GatewayBackend

    def legacy(*args, **kwargs):
        pytest.fail("enrolled SDK entered the legacy transport")

    monkeypatch.setattr(GatewayBackend, "__init__", legacy)
    port = RoutesPort()
    return port, Session(port, PIN)


def test_sync_renewal_isolates_binding_and_stream(native):
    port, session = native
    with Client.native(session, name="example") as old, old.bind(session="scoped"):
        assert old.routes.get_sessions() == {"generation": 1}
        with events.subscribe("example.*") as stream:
            assert next(stream).topic == "example.signal"
            assert port.streams
            port.expired = True
            with pytest.raises(errors.PermissionDenied, match="native session"):
                old.routes.get_sessions()
            replacement = old.renew()
            with pytest.raises(errors.PermissionDenied, match="native session"):
                next(stream)
            with pytest.raises(errors.PermissionDenied, match="native session"):
                old.routes.get_sessions()
        assert replacement.routes.get_sessions() == {"generation": 2}
    assert not port.closed
    replacement.logout()
    assert port.closed and not port.streams
    with pytest.raises(errors.PermissionDenied):
        replacement.routes.get_sessions()
    assert [op for op, _, _ in port.operations] == [
        "request",
        "stream.open",
        "stream.next",
        "request",
        "request",
    ]


def test_mutation_transport_failure_is_not_replayed(native):
    port, session = native
    with Client.native(session) as client:
        port.outage = True
        with pytest.raises(errors.TransportError, match="native gateway"):
            client.routes.post_sessions(body={"root": "/tmp"})
    [(op, request, _)] = port.operations
    assert op == "request" and request["method"] == "POST"
    assert request["target"] == "/v1/sessions"


def test_async_cancel_open_releases_stream(native):
    async def run():
        port, session = native
        async with await AsyncClient.native(session, name="example") as client:
            assert await client.routes.get_sessions() == {"generation": 1}
            async with client.bind(session="scoped"):
                async with aio_events.subscribe("example.*") as stream:
                    port.entered, port.release = Event(), Event()
                    task = asyncio.create_task(anext(stream))
                    assert await asyncio.to_thread(port.entered.wait, 5)
                    task.cancel()
                    port.release.set()
                    with pytest.raises(asyncio.CancelledError):
                        await task
            assert not port.streams
            port.expired = True
            with pytest.raises(errors.PermissionDenied):
                await client.routes.get_sessions()
            replacement = await client.renew()
            assert await replacement.routes.get_sessions() == {"generation": 2}
            await replacement.logout()
        assert port.closed

    asyncio.run(run())


def test_async_cancel_after_heartbeat_stops_before_next_read(native, monkeypatch):
    port, session = native
    entered, release = Event(), Event()
    dispatch = port.dispatch
    port.frames = [b": heartbeat\n\n", b""]

    def read(operation, payload):
        if operation == "stream.next":
            entered.set()
            assert release.wait(5)
        return dispatch(operation, payload)

    monkeypatch.setattr(port, "dispatch", read)

    async def run():
        async with await AsyncClient.native(session, name="example") as client:
            async with client.bind(session="scoped"):
                async with aio_events.subscribe("example.*") as stream:
                    task = asyncio.create_task(anext(stream))
                    assert await asyncio.to_thread(entered.wait, 5)
                    task.cancel()
                    asyncio.get_running_loop().call_soon(release.set)
                    with pytest.raises(asyncio.CancelledError):
                        await task
            assert not port.streams
            assert port.frames == [b""]

    asyncio.run(run())


def test_session_stream_eof_never_reconnects(native):
    port, session = native
    port.frames = [b""]
    with Client.native(session) as client:
        row = SdkSession.get("scoped")
        assert list(row.events()) == []
        with client.renew() as replacement:
            with pytest.raises(errors.WrongClient):
                with replacement.bind(session=row):
                    pytest.fail("a previous generation entity was rebound")
    assert [operation for operation, _, _ in port.operations] == [
        "request",
        "stream.open",
        "stream.next",
        "stream.close",
    ]


def test_rejects_native_frames_buffered_without_an_authority_check(native):
    port, session = native
    data = (
        b"data: "
        + encode({"topic": "example.signal", "scope": "session", "published_at": 10})
        + b"\n\n"
    )
    port.frames = [data + data]
    with (
        Client.native(session, name="example") as client,
        client.bind(session="scoped"),
    ):
        with events.subscribe("example.*") as stream:
            with pytest.raises(errors.ProtocolError, match="native stream frame"):
                next(stream)
        assert not port.streams


def test_failed_refresh_leaves_no_usable_client(native):
    port, session = native
    with Client.native(session) as client:
        port.bad = True
        with pytest.raises(errors.PermissionDenied):
            client.renew()
        with pytest.raises(errors.PermissionDenied):
            client.routes.get_sessions()
        with pytest.raises(errors.PermissionDenied):
            client.renew()
        assert not port.operations
    assert port.closed


def test_async_cancel_refresh_revokes_replacement(native):
    async def run():
        port, session = native
        client = await AsyncClient.native(session)
        port.block_finish = True
        port.entered, port.release = Event(), Event()
        task = asyncio.create_task(client.renew())
        assert await asyncio.to_thread(port.entered.wait, 5)
        task.cancel()
        port.release.set()
        with pytest.raises(asyncio.CancelledError):
            await task
        assert port.closed and port.generation == 2
        with pytest.raises(errors.PermissionDenied):
            await client.routes.get_sessions()

    asyncio.run(run())
