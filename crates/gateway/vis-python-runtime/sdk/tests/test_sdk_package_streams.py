"""Check bus receipt ownership and the wire shape of package SDK streams."""

import asyncio
from collections import deque

import pytest
from blockether import vis
from blockether.vis import _contracts, aio, errors
from blockether.vis._backend import WAIT_MS
from blockether.vis._backend._extension_services import ServiceBackend
from sdk_fixture import both


class Bus:
    def __init__(self):
        self.signals = deque()
        self.seen = []
        self.polled = asyncio.Event()
        self.arrived = asyncio.Event()

    def exchange(self, call, service, payload):
        assert service == "bus-subscribe"
        shape = _contracts.schema("extension-host")["x-vis-services"][service]
        self.seen.append((call, payload))
        match payload["op"]:
            case "open":
                reply = {"id": "stream"}
            case "poll":
                assert payload["id"] == "stream"
                data = self.signals.popleft() if self.signals else None
                reply = {
                    "signal": None
                    if data is None
                    else {
                        "topic": "board.update",
                        "data": {"card-id": data},
                        "scope": "session",
                        "published_at": 1,
                    }
                }
            case "close":
                assert payload["id"] == "stream"
                reply = {"is_closed": True}
            case other:
                raise AssertionError(other)
        for phase, value in (("payload", payload), ("result", reply)):
            definition = shape[phase]["$ref"].split("/", 2)[2]
            assert not _contracts._local_problems("extension-host", definition, value)
        return reply

    async def wait(self, call, service, payload):
        self.polled.set()
        await self.arrived.wait()
        return self.exchange(call, service, payload)


def test_sync_bus_read_order_and_close():
    backend, bus = ServiceBackend(), Bus()
    bus.signals.extend([1, 2, 3])
    with backend.activate("demo", {"call": "first"}, *both(bus.exchange)):
        with vis.events.subscribe("board.*") as stream:
            assert not bus.seen
            assert [next(stream).data for _ in range(2)] == [
                {"card-id": 1},
                {"card-id": 2},
            ]
        assert not stream.close()
    assert bus.seen == [
        ("first", {"op": "open", "pattern": "board.*", "scope": "session"}),
        ("first", {"op": "poll", "id": "stream", "wait_ms": WAIT_MS}),
        ("first", {"op": "poll", "id": "stream", "wait_ms": WAIT_MS}),
        ("first", {"op": "close", "id": "stream"}),
    ]


def test_async_bus_waits_in_one_request_and_closes_early():
    async def run():
        backend, bus = ServiceBackend(), Bus()
        with backend.activate("demo", {"call": "first"}, bus.exchange, bus.wait):
            async with aio.events.subscribe("board.*") as stream:
                reader = asyncio.create_task(anext(stream))
                await bus.polled.wait()
                bus.signals.append(4)
                bus.arrived.set()
                signal = await asyncio.wait_for(reader, 30)
                assert signal.data == {"card-id": 4}
        assert [payload for _, payload in bus.seen] == [
            {"op": "open", "pattern": "board.*", "scope": "session"},
            {"op": "poll", "id": "stream", "wait_ms": WAIT_MS},
            {"op": "close", "id": "stream"},
        ]

    asyncio.run(run())


def test_async_bus_cancel_closes_pending_receipt():
    async def run():
        backend, bus = ServiceBackend(), Bus()
        with backend.activate("demo", {"call": "first"}, bus.exchange, bus.wait):
            stream = aio.events.subscribe("board.*")
            reader = asyncio.create_task(anext(stream))
            await bus.polled.wait()
            reader.cancel()
            with pytest.raises(asyncio.CancelledError):
                await reader
            assert not await stream.aclose()
        assert [p["op"] for _, p in bus.seen] == ["open", "close"]

    asyncio.run(run())


@pytest.mark.parametrize("started", [True, False])
def test_sync_bus_cannot_cross_calls(started):
    backend, bus = ServiceBackend(), Bus()
    bus.signals.append(1)
    with backend.activate("demo", {"call": "first"}, *both(bus.exchange)):
        stream = vis.events.subscribe("board.*")
        if started:
            assert next(stream).data == {"card-id": 1}
        with backend.activate("demo", {"call": "nested"}, *both(bus.exchange)):
            with pytest.raises(
                errors.NoCall, match="Read the subscription in the call"
            ):
                next(stream)
    assert [call for call, _ in bus.seen] == (["first", "first"] if started else [])


def test_package_config_has_no_host_runtime_lookups():
    def unexpected(*_):
        pytest.fail("Do not read runtime locations from the host.")

    with ServiceBackend().activate("demo", {"call": "first"}, *both(unexpected)):
        assert vis.python.environment() == "project"
        assert vis.python.dependency_sync() == "never"
        runtime = asyncio.run(aio.python.runtime())
        assert runtime.python_executable.is_file()
        assert runtime.uv_executable is None
        assert not runtime.launcher
