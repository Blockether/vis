"""Live readiness is one-shot, reusable after a wait timeout, and cancellable."""

import asyncio
import json
import threading
from concurrent.futures import wait

import blockether.vis as vis
import pytest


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
        assert wait([watch], timeout=1).done == {watch}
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
            shell = vis.aio.Shell("cat", stdin="tty")
            assert await shell.poll() is None
            attached = await vis.aio.Shell.attach(shell.id)
            try:
                with pytest.raises(TimeoutError):
                    await asyncio.wait_for(attached.wait(), timeout=timeout)
                assert await shell.poll() is None
            finally:
                await shell.stop()
            assert (await attached.wait(timeout=1)).id == shell.id

    asyncio.run(asyncio.wait_for(check(), 3))


# The count must stay bounded independently of the number of idle watchers.
_TICK_SPREAD = 4


def test_idle_shell_door_calls_do_not_grow_with_task_count():
    async def measure(size):
        class CountingBackend(vis.testing.LocalBackend):
            reads = 0
            ended = False
            measuring = False
            batches: list[int] = []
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
                self.reads += 1
                self.active += 1
                self.overlap = max(self.overlap, self.active)
                if self.measuring:
                    self.batches.append(len(requests))
                try:
                    return super()._poll_shells(requests)
                finally:
                    self.active -= 1

        with (
            CountingBackend() as backend,
            backend.bind(session_id="test", flavor="async"),
        ):
            handles = [vis.aio.Shell(str(i)) for i in range(size)]
            tasks = [asyncio.create_task(handle.wait()) for handle in handles]
            try:
                await asyncio.sleep(0.05)
                before = backend.reads
                backend.measuring = True
                await asyncio.sleep(0.205)
                backend.measuring = False
                reads = backend.reads - before
                assert not any(task.done() for task in tasks)
            finally:
                backend.ended = True
                results = await asyncio.wait_for(asyncio.gather(*tasks), 1)
            assert [result.id for result in results] == [str(i) for i in range(size)]
            # One poller reads every idle shell in each call, so the calls do not
            # grow with the task count. Wall-clock tick counts vary on a busy host.
            assert reads > 0
            assert backend.overlap == 1
            assert set(backend.batches) == {size}, backend.batches

    async def check():
        for size in (1, 8, 32):
            await measure(size)

    asyncio.run(check())


def test_idle_view_door_calls_do_not_grow_with_watch_count(monkeypatch):
    import time

    def measure(size):
        observed = threading.Event()
        reads = []
        with (
            vis.testing.LocalBackend() as backend,
            backend.bind(session_id="test"),
            monkeypatch.context() as patch,
        ):
            view = vis.View.open("Idle", vis.ui.status("now", "Ready"))
            recorder = backend.live_view(view.id)
            original = recorder.live

            def counted(text, listener=None):
                request = json.loads(text)
                if (
                    request["op"] in ("watch-result", "_task_await_batch")
                    or request.get("timeout_ms", 0) > 0
                ):
                    reads.append(1)
                    observed.set()
                    if "timeout_ms" in request:
                        request["timeout_ms"] = 0
                        text = json.dumps(request)
                return original(text, listener)

            patch.setattr(recorder, "live", counted)
            watches = [view.changed() for _ in range(size)]
            try:
                assert observed.wait(1)
                reads.clear()
                time.sleep(0.205)
                count = len(reads)
                assert not any(watch.done() for watch in watches)
            finally:
                view.close()
            assert wait(watches, timeout=1).done == set(watches)
            assert {watch.result() for watch in watches} == {"closed"}
        return count

    counts = [measure(size) for size in (1, 8, 32)]
    assert min(counts) > 0 and max(counts) - min(counts) <= _TICK_SPREAD, counts


def test_changed_waits_without_cancelling_and_keeps_the_first_transition(live_host):
    async def exercise(view):
        watch = view.changed()
        done, pending = await asyncio.wait([watch], timeout=0.02)
        assert (done, pending) == (set(), {watch})
        assert not watch.cancelled()
        view["now"].set("Changed")
        view.flush()
        view.close()
        assert await asyncio.wait_for(watch, timeout=1) == "changed"
        assert await view.changed() == "closed"

    with vis.View.open("Idle", *[vis.ui.status("now", "Ready")], flush_ms=0) as view:
        asyncio.run(exercise(view))


def test_cancelling_unsubscribes_and_does_not_close(live_host):
    with vis.View.open("Waiting", *[vis.ui.status("now", "Ready")]) as view:
        watch = view.changed()
        assert wait([watch], timeout=0.01).not_done == {watch}
        assert watch.cancel()
        assert wait([watch], timeout=1).done == {watch}
        assert watch.cancelled()
        assert view.state()["nodes"][0]["text"] == "Ready"
        next_watch = view.changed()
        view.close()
        assert wait([next_watch], timeout=1).done == {next_watch}
        assert next_watch.result() == "closed"


def test_unread_patch_is_not_hidden_by_an_owner_patch(live_host):
    with vis.View.open("Changes", *[vis.ui.status("now", "Ready")], flush_ms=0) as view:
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
        assert wait([watch], timeout=1).done == {watch}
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
                if not release.wait(2):
                    timed_out.set()
            return send(raw, listener)

        monkeypatch.setattr(recorder, "live", delayed_door)
        watch = view.changed()
        try:
            assert watch.cancel()
            assert watch.cancelled()
            assert unwatch_sent.wait(1)
            assert not timed_out.is_set()
        finally:
            release.set()


def test_closed_watch_updates_interrupted_before_the_next_read(live_host):
    with vis.View.open(
        "Wait", *[vis.ui.status("now", "Ready")], flush_ms=60_000
    ) as view:
        recorder = live_host.live_view(view.id)
        assert view.is_interrupted is False
        watch = view.changed()
        recorder.close(reason="interrupted")
        assert wait([watch], timeout=1).done == {watch}
        assert watch.result() == "closed"
        assert view.is_interrupted is True
        assert view.reason == "interrupted"
        assert view.reason == "interrupted"
