"""The shell handle of an extension answers the calls of the sandbox handle.

The runtime tool keeps its task API; public Shell has an explicit wait.
"""

import asyncio
import gc
import json
import os
import threading
import time
import weakref
from concurrent.futures import (
    CancelledError,
    Future,
    InvalidStateError,
    as_completed,
    wait,
)

import _shell_runtime
import pytest
from blockether.vis import Shell, _outside, errors, testing


@pytest.fixture
def shell_backend():
    with testing.LocalBackend() as backend, backend.bind(session_id="test"):
        yield backend


def _observed(task, timeout):
    assert wait([task], timeout=timeout).done == {task}
    return task.result()


@pytest.fixture
def four_lines():
    return _observed(_shell_runtime.start("printf 'one\\ntwo\\nthree\\nfour\\n'"), 10)


@pytest.mark.parametrize(
    "options, option",
    [
        ({"op": "background"}, "op"),
        ({"op": "logs"}, "op"),
        ({"op": 1}, "op"),
        ({"timeout_secs": 1}, "timeout_secs"),
        ({"cwd": 5}, "cwd"),
        ({"id": []}, "id"),
        ({"env": []}, "env"),
        ({"stdin": False}, "stdin"),
        ({"allow_read_write": 1}, "allow_read_write"),
    ],
)
def test_invalid_options_do_not_start_a_process(
    options, option, tmp_path, shell_backend
):
    marker = tmp_path / "spawned"
    with pytest.raises((TypeError, ValueError), match=option):
        Shell(f"touch '{marker}'", **options)
    assert not marker.exists()


def test_a_field_answers_by_attribute_and_a_miss_is_a_plain_error(four_lines):
    assert four_lines.exit == 0
    assert four_lines.out == four_lines["out"]
    assert list(four_lines.keys()) == list(dict(four_lines))
    assert json.loads(json.dumps(four_lines)) == dict(four_lines)
    with pytest.raises(AttributeError) as attribute:
        str(four_lines.outp)
    assert str(attribute.value).startswith(
        "'shell' result has no attribute 'outp'. Shape: {"
    )
    assert "exit: int" in str(attribute.value)
    assert four_lines.err == four_lines["out"]
    assert "err" not in four_lines
    with pytest.raises(KeyError) as key:
        four_lines["nope"]
    assert "'nope' is not a key of 'shell' result." in str(key.value)
    with pytest.raises(KeyError) as key:
        four_lines.logs()["nope"]
    assert "'nope' is not a key of '_shell_logs' result." in str(key.value)


@pytest.mark.parametrize("complete", [True, False])
def test_done_callback_reads_the_outcome_without_a_caller_waiting(complete):
    sh = _shell_runtime.start("read word; printf '%s' \"$word\"", is_tty=True)
    seen = []
    observed = threading.Event()

    def receive(future):
        seen.append((future, future.result()["out"], future.exception()))
        observed.set()

    try:
        if complete:
            sh.type("value")
            assert wait([sh], timeout=5).done == {sh}
        sh.add_done_callback(receive)
        if not complete:
            sh.type("value")
        assert observed.wait(5)
        assert seen == [(sh, "value\nvalue", None)]
        assert sh.result() is sh.result()
    finally:
        sh.cancel()


def test_field_reads_are_local_and_snapshot_reads_the_live_process():
    sh = _shell_runtime.start(
        "printf start; read word; printf '%s' \"$word\"", is_tty=True
    )
    try:
        with pytest.raises(
            AttributeError, match=r"asyncio\.wait.*concurrent\.futures\.wait"
        ):
            _ = sh.wait
        assert wait([sh], timeout=0.02).not_done == {sh}
        deadline = time.monotonic() + 5
        while "start" not in sh.logs().out and time.monotonic() < deadline:
            time.sleep(0.01)
        assert sh.status == "running"
        assert sh["out"] == ""
        assert sh.snapshot().out == "start"
        assert sh.get("exit") is None
        assert "timed_out" not in sh.keys()
        assert "timeout_ms" not in sh.keys()
        sh.type("finish")
        assert wait([sh], timeout=5).done == {sh}
        assert sh.status == "exited"
        assert sh["out"] == "startfinish\nfinish"
        assert sh.get("exit") == 0
    finally:
        sh.cancel()


def test_asyncio_wait_reads_the_live_shell_without_cancelling():
    async def run():
        sh = _shell_runtime.start(
            "printf start; read word; printf '%s' \"$word\"", is_tty=True
        )
        try:
            done, pending = await asyncio.wait([sh], timeout=0.02)
            assert not done and pending == {sh}
            deadline = time.monotonic() + 5
            while "start" not in sh.snapshot().out and time.monotonic() < deadline:
                await asyncio.sleep(0.01)
            assert sh.status == "running"
            assert sh["out"] == ""
            assert sh.snapshot().out == "start"
            assert sh.get("exit") is None
            sh.type("finish")
            done, pending = await asyncio.wait([sh], timeout=5)
            assert done == {sh} and not pending
            assert sh.status == "exited"
            assert sh.out == "startfinish\nfinish"
            assert sh.exit == 0
        finally:
            sh.cancel()

    asyncio.run(run())


def test_await_shell_result_and_callbacks_in_the_callers_loop():
    async def run():
        sh = _shell_runtime.start("read word; printf '%s' \"$word\"", is_tty=True)
        loop = asyncio.get_running_loop()
        loop.set_debug(True)
        try:
            sh.type("value")
            assert (await sh).out == "value\nvalue"
            callback = loop.create_future()
            sh.add_done_callback(callback.set_result)
            assert not callback.done()
            assert await asyncio.wait_for(callback, 5) is sh
            assert await sh is sh.result()
        finally:
            sh.cancel()

    asyncio.run(run())


@pytest.mark.parametrize("timeout", [0, 0.02])
def test_asyncio_wait_for_cancels_the_process(timeout):
    async def run():
        sh = _shell_runtime.start("read word", is_tty=True)
        try:
            with pytest.raises(TimeoutError):
                await asyncio.wait_for(sh, timeout)
            done, pending = await asyncio.wait([sh], timeout=2)
            assert (done, pending) == ({sh}, set())
            assert sh.cancelled()
            assert sh.status == "stopped"
            with pytest.raises(asyncio.CancelledError):
                await sh
        finally:
            sh.cancel()

    asyncio.run(run())


def test_shell_completion_reaches_two_loops_after_another_loop_closes(caplog):
    sh = _shell_runtime.start("read word", is_tty=True)
    registered = threading.Barrier(2)
    answered = Future()
    callback_called = threading.Event()

    async def register_closed_loop():
        sh.add_done_callback(lambda _: callback_called.set())

    async def observe(send=False):
        asyncio.get_running_loop().set_debug(True)
        pending = asyncio.create_task(asyncio.wait([sh], timeout=5))
        await asyncio.sleep(0)
        await asyncio.to_thread(registered.wait, 5)
        if send:
            sh.type("finish")
        return await pending

    def other_thread():
        try:
            answered.set_result(asyncio.run(observe()))
        except Exception as error:
            answered.set_exception(error)

    worker = threading.Thread(target=other_thread, daemon=True)
    try:
        asyncio.run(register_closed_loop())
        worker.start()
        assert asyncio.run(observe(send=True)) == ({sh}, set())
        assert answered.result(5) == ({sh}, set())
        assert not callback_called.is_set()
        assert "Event loop is closed" not in caplog.text
    finally:
        sh.cancel()


def test_timed_out_wait_does_not_keep_the_event_loop_alive():
    sh = _shell_runtime.start("read word", is_tty=True)

    async def observe():
        assert await asyncio.wait([sh], timeout=0) == (set(), {sh})
        return weakref.ref(asyncio.get_running_loop())

    try:
        loop = asyncio.run(observe())
        gc.collect()
        assert sh.running() and loop() is None
    finally:
        sh.cancel()


def test_live_snapshot_uses_the_bounded_tail():
    sh = _shell_runtime.start(
        "printf BEGIN; printf '%01000000d' 0; printf END; read word", is_tty=True
    )
    try:
        deadline = time.monotonic() + 5
        while "END" not in sh.snapshot().out and time.monotonic() < deadline:
            time.sleep(0.01)
        snapshot = sh.snapshot()
        out = snapshot.out
        assert out.endswith("END") and "BEGIN" not in out
        assert len(out) <= 262144 and snapshot.offset > 0
        sh.type("finish")
        assert wait([sh], timeout=5).done == {sh}
        assert sh.result().out.startswith("BEGIN")
    finally:
        sh.cancel()


def test_live_field_read_does_not_wait_on_the_cancelling_process(monkeypatch):
    cancelling = threading.Event()
    release = threading.Event()
    original = _outside._Run.signal_group

    def signal(run, sig):
        cancelling.set()
        assert release.wait(5)
        original(run, sig)

    monkeypatch.setattr(_outside._Run, "signal_group", signal)
    sh = _shell_runtime.start("sleep 30")
    cancel = threading.Thread(target=sh.cancel)
    cancel.start()
    try:
        assert cancelling.wait(5)
        read = Future()
        reader = threading.Thread(
            target=lambda: read.set_result(sh.status), daemon=True
        )
        reader.start()
        assert read.result(1) == "running"
    finally:
        release.set()
        cancel.join(5)
        assert wait([sh], timeout=5).done == {sh}
    assert sh.status == "stopped"
    assert isinstance(sh.exit, int)


@pytest.mark.parametrize("collect", ["wait", "as_completed"])
def test_stdlib_wait_collects_a_shell_without_a_result_reader(collect):
    sh = _shell_runtime.start("read word; printf '%s' \"$word\"", is_tty=True)
    try:
        sh.type("observed")
        if collect == "wait":
            assert wait([sh], timeout=2).done == {sh}
        else:
            assert list(as_completed([sh], timeout=2)) == [sh]
        assert sh.result().out == "observed\nobserved"
    finally:
        sh.cancel()


def test_cancelled_shell_notifies_stdlib_waiters_before_callbacks():
    sh = _shell_runtime.start("sleep 30")
    reported = threading.Event()
    seen = []

    def finished(future):
        seen.append(wait([future], timeout=0).done)
        reported.set()

    try:
        sh.add_done_callback(finished)
        assert sh.cancel()
        assert list(as_completed([sh], timeout=5)) == [sh]
        assert reported.wait(5)
        assert seen == [{sh}]
        with pytest.raises(CancelledError):
            sh.result()
    finally:
        sh.cancel()


@pytest.mark.parametrize(
    ("options", "message"),
    [
        ({"command": "true"}, "unexpected keyword argument 'command'"),
        ({"text": "hi"}, "unexpected keyword argument 'text'"),
    ],
)
def test_attach_refuses_command_and_text(options, message, shell_backend):
    with pytest.raises(TypeError, match=message):
        Shell.attach("attach-invalid", **options)


@pytest.mark.parametrize(
    ("alias", "cancel"), [(" attach-existing-future ", False), ("413", True)]
)
def test_attach_recovers_the_live_generation_without_starting_a_process(alias, cancel):
    with pytest.raises(RuntimeError, match="No running Shell process"):
        _shell_runtime.attach(alias)
    original = _shell_runtime.start("read word", is_tty=True, id=alias)
    try:
        recovered = _shell_runtime.attach(alias)
        assert isinstance(recovered, Future)
        assert (recovered.pid, recovered.already_running) == (original.pid, True)
        if cancel:
            assert recovered.cancel()
            with pytest.raises(CancelledError):
                _observed(original, 5)
        else:
            recovered.type("done")
            assert _observed(recovered, 5).exit == _observed(original, 5).exit == 0
        with pytest.raises(RuntimeError, match="No running Shell process"):
            _shell_runtime.attach(alias)
    finally:
        original.cancel()


def test_outside_shell_idle_time_uses_the_last_output_and_stops_at_exit(
    tmp_path, monkeypatch
):
    monkeypatch.setenv("VIS_OUTSIDE_HOME", str(tmp_path))
    run = _outside._Run("true", None, {})
    run.process.wait(timeout=5)
    run.poll()
    # Keep the fixture within log retention while the background sweeper runs.
    end = int(time.time())
    run.started_at = end - 15
    run.finished_at = end
    os.utime(run.log_path, (end - 10, end - 10))
    assert _outside._result(run, "run")["idle_ms"] == 10_000
    os.utime(run.log_path, (end - 20, end - 20))
    assert _outside._result(run, "run")["idle_ms"] == 15_000


def test_attach_reaches_a_jailed_shell_through_the_jailed_door():
    # The host refuses an attach from another trust origin than the start.
    with pytest.raises(Exception, match="needs the Vis host's jail"):
        _shell_runtime.attach("attach-jailed", is_jailed=True)


def test_timeout_and_late_cancel_do_not_end_a_replacement():
    first = _shell_runtime.start("printf old; read word", is_tty=True, id="shared")
    try:
        assert isinstance(first, Future)
        assert wait([first], timeout=0.02).not_done == {first}
        with pytest.raises(InvalidStateError):
            first.exception()
        assert first.running()
        deadline = time.monotonic() + 5
        while "old" not in first.logs()["out"] and time.monotonic() < deadline:
            time.sleep(0.01)
        assert first.type("finish") is first
        assert _observed(first, 5)["out"] == "oldfinish\n"
        second = _shell_runtime.start("printf new; read word", is_tty=True, id="shared")
        try:
            assert not first.cancel()
            assert first.logs()["out"] == "oldfinish\n"
            assert not second.done()
            assert second.cancel()
            assert wait([second], timeout=5).done == {second}
            with pytest.raises(CancelledError):
                second.exception()
            assert second.done() and second.cancelled()
        finally:
            second.cancel()
    finally:
        first.cancel()


def test_shell_wait_timeout_does_not_stop_the_process(shell_backend):
    shell = Shell("read word; printf done", is_tty=True)
    try:
        with pytest.raises(errors.VisTimeout):
            shell.wait(timeout=0.02)
        assert shell.poll() is None
        shell.type("go\n", is_enter=False)
        assert shell.wait(timeout=5).out == "go\ndone"
    finally:
        if shell.poll() is None:
            shell.stop()


@pytest.mark.parametrize("door", ["start", "start_jailed"])
def test_start_rejects_a_second_positional_argument(door):
    start = getattr(_shell_runtime, door)
    if door == "start_jailed":
        with pytest.raises(_outside.Refused, match="needs the Vis host's jail"):
            start("true")
    with pytest.raises(TypeError, match="positional argument"):
        start("ls", "src")


def test_public_shell_pages_the_same_process_log(shell_backend):
    shell = Shell("printf 'one\\ntwo\\nthree\\nfour\\n'")
    result = shell.wait(timeout=5)
    assert shell.logs(0, lines=2)["out"] == "one\ntwo\n"
    assert [page.out for page in result.logs(0, lines=2).pages()] == [
        "one\ntwo\n",
        "three\nfour\n",
    ]
    assert shell.logs(8, limit=5)["out"] == "three"
    assert result.logs(0, lines=1).all(2) == "one\ntwo\n"
    assert result.logs(0, lines=1).all() == "one\ntwo\nthree\nfour\n"


def test_async_shell_result_reads_a_log_page(shell_backend):
    from blockether.vis import aio

    async def run():
        shell = aio.Shell("printf 'one\\ntwo\\n'")
        result = await shell.wait(timeout=5)
        page = await result.logs(offset=4, lines=1)
        assert (page["out"], page["offset"], page["is_eof"]) == ("two\n", 4, True)
        assert await shell.logs(offset=4, lines=1) == page

    asyncio.run(run())


def test_all_replays_one_host_window_request():
    from blockether.vis._shell_result import ShellResult

    calls = []

    def read(options):
        calls.append(options)
        return {"stage": "logs", "out": "host window", "next_offset": 7}

    page = ShellResult({}, read).logs(3, lines=1)
    assert page.all() == "host window"
    assert page.all(2) == "host window"
    for count in (0, -1, True, 1.0, "all"):
        with pytest.raises(ValueError, match=r"^The page count must be positive\.$"):
            page.all(count)
    assert calls == [
        {"offset": 3, "lines": 1},
        {"offset": 3, "lines": 1, "max_pages": None},
        {"offset": 3, "lines": 1, "max_pages": 2},
    ]


def test_a_log_page_walks_forward_by_lines(four_lines):
    page = four_lines.logs(0, 2)
    assert (page["out"], page["offset"], page["next_offset"]) == ("one\ntwo\n", 0, 8)
    assert page["is_eof"] is False
    more = next(page)
    assert (more["out"], more["offset"], more["is_eof"]) == ("three\nfour\n", 8, True)
    assert next(more, None) is None
    pages = [each["out"] for each in four_lines.logs(0, 1).pages()]
    assert pages == ["one\n", "two\n", "three\n", "four\n"]
    assert len(list(four_lines.logs(0, 1).pages(2))) == 2


def test_a_log_page_walks_backward_from_the_end(four_lines):
    page = four_lines.logs(lines=-1)
    assert page["out"] == "four\n"
    above = next(page)
    assert (above["out"], above["offset"]) == ("three\n", 8)
    pages = [each["out"] for each in four_lines.logs(lines=-3).pages()]
    assert pages == ["two\nthree\nfour\n", "one\n"]


def test_the_line_window_takes_each_of_its_names(four_lines):
    assert four_lines.logs(lines=1)["out"] == "four\n"
    assert four_lines.logs(tail=2)["out"] == "three\nfour\n"
    assert four_lines.logs(n=2)["out"] == "three\nfour\n"
    assert four_lines.logs(start=8)["out"] == "three\nfour\n"
    assert four_lines.logs(0, bytes=3)["out"] == "one"
    assert four_lines.logs(14, -1)["out"] == "three\n"


def test_a_log_page_reads_as_text(four_lines):
    page = four_lines.logs(0)
    assert page[-5:] == "four\n"
    assert "log: " + page == "log: one\ntwo\nthree\nfour\n"
    assert page + "end" == "one\ntwo\nthree\nfour\nend"
    assert page.splitlines()[0] == "one"
    assert page.find("three") == 8
    assert four_lines.logs[-5:] == "four\n"
    assert four_lines.logs["exit"] == 0
    assert four_lines.logs.splitlines() == ["one", "two", "three", "four"]
    assert four_lines.logs.count("o") == 3


def test_only_a_log_page_continues(four_lines):
    with pytest.raises(RuntimeError, match="shell log paging starts on a log page"):
        next(four_lines)


def test_public_shell_keeps_stdin_and_separates_output(shell_backend):
    shell = Shell(
        'cat; printf "first\nsecond\n" >&2',
        stdin="initial ",
        is_stdin_open=True,
    )
    try:
        shell.type("more", is_enter=False)
        shell.type(" text")
        shell.type("", is_last=True)
        result = shell.wait(timeout=5)
        assert result.stdout == "initial more text\n"
        assert result.stderr == "first\nsecond\n"
        assert result.stdout_omitted_chars == result.stderr_omitted_chars == 0
        assert shell.logs(0, stream="stdout")["out"] == result.stdout
        page = result.logs(0, lines=1, stream="stderr")
        assert [part.out for part in page.pages()] == ["first\n", "second\n"]
        assert page.all() == result.stderr
    finally:
        if shell.poll() is None:
            shell.stop()


def test_outside_shell_type_closes_a_pipe_started_without_initial_bytes():
    shell = _shell_runtime.start("cat; printf error >&2", is_stdin_open=True)
    try:
        shell.type("raw", is_enter=False)
        shell.type("", is_last=True)
        result = _observed(shell, 5)
        assert (result.stdout, result.stderr) == ("raw", "error")
        assert shell.logs(0, stream="stderr").out == "error"
    finally:
        shell.cancel()
