"""Live readiness is one-shot, reusable after a wait timeout, and cancellable."""

import asyncio
import json
import queue
import threading
from concurrent.futures import wait

import blockether.vis as vis
import pytest
from blockether.vis._backend import WAIT_MS


@pytest.fixture
def live_host():
    with vis.testing.LocalBackend() as host, host.bind(session_id="test"):
        yield host


def test_live_validator_rejects_async_function_before_open(live_host):
    async def check(value):
        return None

    class Validator:
        async def __call__(self, value):
            return None

    for validator in (check, Validator()):
        with pytest.raises(TypeError, match="synchronous"):
            vis.View.open(
                "Validate",
                *[vis.ui.plaintext("answer", label="Answer", validate=validator)],
            )


def test_recorder_activation_settles_an_armed_watch_as_an_event(live_host):
    with vis.View.open("Watch", *[vis.ui.button("go", "Go")]) as view:
        recorder = live_host.live_view(view.id)
        watch = view.changed()
        assert not watch.done()
        recorder.activate("go")
        assert wait([watch], timeout=30).done == {watch}
        assert watch.result() == "event"
        assert [(event.type, event.node_id) for event in view.events()] == [
            ("activate", "go")
        ]


@pytest.mark.parametrize("timeout", [0, 0.02])
def test_attached_shell_wait_for_does_not_request_cancellation(timeout):
    async def check():
        with (
            vis.testing.LocalBackend() as backend,
            backend.bind(session_id="test", flavor="async"),
        ):
            shell = vis.aio.Shell("cat", is_tty=True)
            assert await shell.poll() is None
            attached = await vis.aio.Shell.attach(shell.id)
            try:
                with pytest.raises(TimeoutError):
                    await asyncio.wait_for(attached.wait(), timeout=timeout)
                assert await shell.poll() is None
            finally:
                await shell.stop()
            assert (await attached.wait(timeout=30)).id == shell.id

    asyncio.run(asyncio.wait_for(check(), 3))


# The count must stay bounded independently of the number of idle watchers.
_TICK_SPREAD = 4


def test_idle_shell_door_calls_do_not_grow_with_task_count():
    async def measure(size):
        loop = asyncio.get_running_loop()
        batches: asyncio.Queue[int] = asyncio.Queue()

        async def sample():
            return [await batches.get() for _ in range(20)]

        class CountingBackend(vis.testing.LocalBackend):
            ended = False
            active = 0
            overlap = 0

            def call(self, op, args, binding):
                if op == "Shell":
                    return {"id": args["command"], "status": "running"}
                if op == "Shell.poll":
                    if self.ended:
                        return {"id": args["self"]["id"], "status": "exited"}
                    return None
                return super().call(op, args, binding)

            def _poll_shells(self, requests):
                self.active += 1
                self.overlap = max(self.overlap, self.active)
                try:
                    return super()._poll_shells(requests)
                finally:
                    self.active -= 1
                    loop.call_soon_threadsafe(batches.put_nowait, len(requests))

        with (
            CountingBackend() as backend,
            backend.bind(session_id="test", flavor="async"),
        ):
            handles = [vis.aio.Shell(str(i)) for i in range(size)]
            # Finish starting every shell before any wait can start the poller.
            statuses = await asyncio.wait_for(
                asyncio.gather(*(handle.poll() for handle in handles)), 3
            )
            assert statuses == [None] * size
            tasks = [asyncio.create_task(handle.wait()) for handle in handles]
            try:
                observed = await asyncio.wait_for(sample(), 3)
                assert not any(task.done() for task in tasks)
            finally:
                backend.ended = True
                results = await asyncio.wait_for(asyncio.gather(*tasks), 30)
            assert [result.id for result in results] == [str(i) for i in range(size)]
            # One poller reads every idle shell in each call.
            assert backend.overlap == 1
            assert set(observed) == {size}, observed

    async def check():
        for size in (1, 8, 32):
            await measure(size)

    asyncio.run(check())


@pytest.fixture
def waits(live_host, monkeypatch):
    """A view and the queue of the waits that it sends."""
    view = vis.View.open("Idle", vis.ui.status("now", "Ready"), flush=60)
    recorder = live_host.live_view(view.id)
    send = recorder.live
    asked: queue.Queue[int] = queue.Queue()

    def counted(text, listener=None):
        envelope = json.loads(text)
        if envelope["op"] == "watch_result":
            asked.put(envelope["timeout_ms"])
        return send(text, listener)

    monkeypatch.setattr(recorder, "live", counted)
    yield view, asked
    view.close()


@pytest.mark.parametrize("size", [1, 32])
def test_an_idle_view_sends_one_wait_for_all_its_watches(waits, size):
    view, asked = waits
    watches = [view.changed() for _ in range(size)]
    assert asked.get(timeout=30) == WAIT_MS
    view.close()
    assert wait(watches, timeout=30).done == set(watches)
    assert {watch.result() for watch in watches} == {"closed"}
    assert asked.empty()


def test_each_group_of_watches_sends_one_wait(waits):
    view, asked = waits
    first = view.changed()
    assert asked.get(timeout=30) == WAIT_MS
    view["now"].set("Changed")
    # This flushes the change. It settles the first group and starts the second one.
    second = view.changed()
    assert first.result(timeout=30) == "changed"
    assert asked.get(timeout=30) == WAIT_MS
    assert not second.done()
    view.close()
    assert second.result(timeout=30) == "closed"
    assert asked.empty()


def test_a_cancel_ends_the_wait_in_the_gateway(waits):
    view, asked = waits
    first, second = view.changed(), view.changed()
    assert asked.get(timeout=30) == WAIT_MS
    watches = live_threads()
    assert first.cancel()
    assert not second.done()
    assert second.cancel()
    for thread in watches:
        thread.join(30)
        assert not thread.is_alive()
    assert asked.empty()
    # The wait ended, but the view did not close.
    assert not view.changed().done()


def live_threads():
    return [row for row in threading.enumerate() if row.name == "vis-view-change"]


def test_an_async_watch_sends_one_wait():
    async def check():
        asked = []

        class Counting(vis.testing.LocalBackend):
            def call(self, op, args, binding):
                if op == "View._watch_result":
                    asked.append(args["wait_ms"])
                    loop.call_soon_threadsafe(armed.set)
                return super().call(op, args, binding)

        loop, armed = asyncio.get_running_loop(), asyncio.Event()
        with (
            Counting() as backend,
            backend.bind(session_id="test", flavor="async"),
        ):
            view = await vis.aio.View.open("Idle", vis.ui.status("now", "Ready"))
            watches = [asyncio.create_task(view.changed()) for _ in range(8)]
            await asyncio.wait_for(armed.wait(), 30)
            await view.close()
            assert set(await asyncio.gather(*watches)) == {"closed"}
        assert asked == [WAIT_MS]

    asyncio.run(check())


def test_changed_waits_without_cancelling_and_keeps_the_first_transition(live_host):
    async def exercise(view):
        watch = view.changed()
        done, pending = await asyncio.wait([watch], timeout=0.02)
        assert (done, pending) == (set(), {watch})
        assert not watch.cancelled()
        view["now"].set("Changed")
        view.flush()
        view.close()
        assert await asyncio.wait_for(watch, timeout=30) == "changed"
        assert await view.changed() == "closed"

    with vis.View.open("Idle", *[vis.ui.status("now", "Ready")], flush=0) as view:
        asyncio.run(exercise(view))


def test_cancelling_unsubscribes_and_does_not_close(live_host):
    with vis.View.open("Waiting", *[vis.ui.status("now", "Ready")]) as view:
        watch = view.changed()
        assert wait([watch], timeout=0.01).not_done == {watch}
        assert watch.cancel()
        assert wait([watch], timeout=30).done == {watch}
        assert watch.cancelled()
        assert view.state()["nodes"][0]["text"] == "Ready"
        next_watch = view.changed()
        view.close()
        assert wait([next_watch], timeout=30).done == {next_watch}
        assert next_watch.result() == "closed"


def test_unread_patch_is_not_hidden_by_an_owner_patch(live_host):
    with vis.View.open("Changes", *[vis.ui.status("now", "Ready")], flush=0) as view:
        recorder = live_host.live_view(view.id)
        view["now"].set(text="Running")
        watch = view.changed()
        assert not watch.done()
        watch.cancel()
        recorder.host_live(
            json.dumps(
                {
                    "op": "patch",
                    "view_id": view.view_id,
                    "patch": {"ops": [{"op": "set", "node_id": "now", "tone": "ok"}]},
                }
            )
        )
        view["now"].set(text="Done")
        watch = view.changed()
        assert wait([watch], timeout=30).done == {watch}
        assert watch.result() == "changed"
        view.state()
        watch = view.changed()
        assert not watch.done()
        watch.cancel()


def test_removed_live_wait_methods_name_the_async_replacement(live_host):
    with vis.View.open("Wait", *[vis.ui.status("now", "Ready")]) as view:
        with pytest.raises(AttributeError, match=r"asyncio\.wait\(\[view\.changed"):
            getattr(view, "sleep")  # noqa: B009
        with pytest.raises(TypeError, match=r"asyncio\.wait\(\[view\.changed"):
            view.events(timeout=1)


def test_sdk_cancel_does_not_wait_for_unwatch(monkeypatch, live_host):
    with vis.View.open("Wait", vis.ui.status("now", "Ready")) as view:
        recorder = live_host.live_view(view.id)
        send = recorder.live
        unwatch_sent = threading.Event()
        release = threading.Event()
        timed_out = threading.Event()

        def delayed_door(raw, listener=None):
            if json.loads(raw).get("op") == "unwatch":
                unwatch_sent.set()
                if not release.wait(30):
                    timed_out.set()
            return send(raw, listener)

        monkeypatch.setattr(recorder, "live", delayed_door)
        watch = view.changed()
        try:
            assert watch.cancel()
            assert watch.cancelled()
            assert unwatch_sent.wait(30)
            assert not timed_out.is_set()
        finally:
            release.set()


def test_closed_watch_updates_interrupted_before_the_next_read(live_host):
    with vis.View.open("Wait", *[vis.ui.status("now", "Ready")], flush=60) as view:
        recorder = live_host.live_view(view.id)
        assert view.is_interrupted is False
        watch = view.changed()
        recorder.close(reason="interrupted")
        assert wait([watch], timeout=30).done == {watch}
        assert watch.result() == "closed"
        assert view.is_interrupted is True
        assert view.reason == "interrupted"
        assert view.reason == "interrupted"
