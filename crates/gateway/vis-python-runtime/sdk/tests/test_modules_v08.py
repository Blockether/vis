"""Exercise the shared modules with a backend that does not use a gateway."""

import asyncio
import threading
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import pytest
from blockether.vis import (
    Shell,
    aio,
    context,
    contracts,
    errors,
    events,
    fs,
    hitl,
    notify,
    state,
    testing,
)


def test_state_is_owned_by_the_bound_name() -> None:
    with testing.LocalBackend() as backend, backend.bind(owner="alpha"):
        state.update({"nothing": None, "item": [1]})
        value = state.get("item")
        value.append(2)
        assert state.items() == [("nothing", None), ("item", [1])]
        with backend.bind(owner="beta"):
            assert state.get("nothing", "absent") == "absent"
            state.set("item", 2)
        assert state.get("nothing", "absent") is None
        assert state.pop("item") == [1]
        assert state.keys() == ["nothing"]
        state.clear()
        assert not state.keys()


def test_session_root_round_trip_and_isolation() -> None:
    with testing.LocalBackend() as backend, backend.bind(session_id="one"):
        assert fs.mkdir("docs")
        path = Path("docs") / "letter"
        assert fs.write(path, "é") == 2
        assert fs.write(path, b"!", append=True) == 1
        assert fs.read(path) == "é!".encode()
        assert fs.read_text(path) == "é!"
        assert fs.list("docs") == ["letter"]
        assert context.vc_files() == [path]
        assert context.session_root().is_relative_to(backend.root)
        assert fs.copy(path, "second") == 3
        fs.move("second", "third")
        meta = fs.stat("third")
        assert meta is not None and meta["size"] == 3
        with backend.bind(session_id="two"):
            assert not fs.exists(path)
        with pytest.raises(errors.PermissionDenied):
            fs.read("../outside")
        assert fs.remove("third") and not fs.remove("third")


def test_notice_replaces_same_id_and_ask_returns_answer() -> None:
    with (
        testing.LocalBackend() as backend,
        backend.bind(owner="board", session_id="one"),
    ):
        notify.info("Working", notice_id="job")
        notify.success("Done", notice_id="job")
        [notice] = backend.notifications
        assert (notice["text"], notice["level"], notice["session"]) == (
            "Done",
            "success",
            "one",
        )
        backend.answer_with({"choice": "first"})
        answer = hitl.ask("Choose")
        assert answer and answer.values == {"choice": "first"}
        backend.answer_with(None)
        for reply in backend._answers:
            contracts.validate("view", reply, definition="answer")
        refused = hitl.ask("Choose again")
        assert not refused and refused.request_id != answer.request_id


def test_a_local_shell_has_the_record_of_the_gateway() -> None:
    with (
        testing.LocalBackend() as backend,
        backend.bind(owner="board", session_id="one"),
    ):
        assert Shell('printf   "hi"').wait().stdout == "hi"
        [shell] = Shell.list()
        contracts.validate("gateway", shell._data, definition="sdk_shell")
        assert shell._data["name"] == 'bash("printf \\"hi\\"")'


def test_event_subscription_is_scoped_and_delivers_a_signal() -> None:
    ready = threading.Event()

    class ReadyBackend(testing.LocalBackend):
        def _listen(self, args, binding, send):
            listener = super()._listen(args, binding, send)
            ready.set()
            return listener

    def receive() -> events.Signal:
        with backend.bind(owner="board", session_id="one"):
            stream = events.subscribe("board.*")
            try:
                assert stream.pattern == "board.*" and stream.id
                return next(stream)
            finally:
                assert stream.close() is True
                assert stream.close() is False
                with pytest.raises(StopIteration):
                    next(stream)

    with ThreadPoolExecutor(max_workers=1) as pool, ReadyBackend() as backend:
        future = pool.submit(receive)
        assert ready.wait(30)
        with backend.bind(owner="another", session_id="one"):
            assert events.publish("board.saved") == 0
        with backend.bind(owner="board", session_id="one"):
            assert events.publish("board.first.extra") == 0
            assert events.publish("board.saved", {"id": 7}) == 1
        signal = future.result(timeout=30)
        assert (signal.topic, signal.data, signal.scope) == (
            "board.saved",
            {"id": 7},
            "session",
        )
        with backend.bind(owner="board", session_id="one"):
            assert events.publish("board.saved") == 0


def test_async_subscription_cancels_and_tools_await() -> None:
    async def run() -> None:
        async with testing.LocalBackend() as backend:
            backend.add_tool("board.read", lambda item: {"item": item})
            with backend.bind(owner="board", session_id="one", flavor="async"):
                tool = await aio.tools.get("board")
                assert await tool.read(4) == {"item": 4}
                assert await aio.tools.board.read(5) == {"item": 5}
                stream = aio.events.subscribe("board.#")
                read = asyncio.create_task(anext(stream))
                await asyncio.sleep(0)
                assert await aio.events.publish("board", 1) == 1
                assert (await asyncio.wait_for(read, 30)).data == 1
                read = asyncio.create_task(anext(stream))
                await asyncio.sleep(0)
                read.cancel()
                with pytest.raises(asyncio.CancelledError):
                    await read
                assert await aio.events.publish("board.done") == 0

                async with aio.events.subscribe("board.#") as explicit:
                    read = asyncio.create_task(anext(explicit))
                    await asyncio.sleep(0)
                    assert await aio.events.publish("board", 2) == 1
                    assert (await asyncio.wait_for(read, 30)).data == 2
                assert await explicit.aclose() is False
                with pytest.raises(StopAsyncIteration):
                    await anext(explicit)
                assert await aio.events.publish("board.done") == 0

    asyncio.run(run())


def test_run_in_thread_carries_the_active_binding() -> None:
    with testing.LocalBackend() as backend, backend.bind(owner="alpha"):
        state.set("key", 7)
        worker, value = context.run_in_thread(
            lambda: (threading.get_ident(), state.get("key"))
        )
        assert worker != threading.get_ident() and value == 7


def test_extension_run_in_thread_does_not_need_the_session_worker() -> None:
    from contextvars import ContextVar

    from blockether.vis import _binding
    from blockether.vis._backend.host import HostBackend

    value = ContextVar("value", default=0)
    token = value.set(7)
    try:
        with _binding.bind(_binding.Binding(HostBackend(object()), "host")):
            worker, result = context.run_in_thread(
                lambda: (threading.get_ident(), value.get())
            )
        assert worker != threading.get_ident() and result == 7
    finally:
        value.reset(token)


def test_activity_publishes_only_during_a_call() -> None:
    from blockether.vis import activity

    presentation = activity.ActivityPresentation(
        "Check files", "One match", (activity.ActivityText("Found a file"),)
    )
    with testing.LocalBackend() as backend, backend.bind():
        with pytest.raises(errors.NoCall):
            activity.publish(presentation)
        with backend.bind(call={}):
            assert activity.publish(presentation)
        [record] = backend.activities
        assert record["content"] == [{"type": "text", "text": "Found a file"}]
