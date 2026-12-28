"""#202: execute the documented synchronous monitoring recipe with real readers."""

import json
import re
import sys
import time
from collections import Counter
from threading import Barrier, Event, Lock, Thread, current_thread
from types import ModuleType, SimpleNamespace

import pytest
from blockether.vis import Extension, _contracts, activity, testing
from blockether.vis.types import Catalog
from sdk_paths import VIS, call_example


@pytest.fixture
def recipe(monkeypatch):
    document = VIS / "resources/vis-docs/live-views.md"
    source = document.read_text(encoding="utf-8")
    module = ModuleType("monitor")
    monkeypatch.setitem(sys.modules, "monitor", module)
    code = re.search(r"```python\n# monitor.py\n(.*?)\n```", source, re.S)[1]
    exec(compile(code, str(document), "exec"), module.__dict__)
    backend = testing.LocalBackend()
    closed = Event()
    opened = []
    original = testing.LiveRecorder.live
    write_threads = []

    def live(recorder, envelope, listener=None):
        op = json.loads(envelope)["op"]
        if op == "open":
            opened.append(recorder)
        if op in {"open", "patch", "close"}:
            write_threads.append(current_thread())
        result = original(recorder, envelope, listener)
        if op == "close":
            closed.set()
        return result

    monkeypatch.setattr(testing.LiveRecorder, "live", live)
    threads = set()
    events = []
    deadlines = []
    counts = Counter()
    lock = Lock()

    def run(read_once, builds=None, **options):
        def read(build, *, deadline, stop):
            with lock:
                threads.add(current_thread())
                counts["active"] += 1
                counts["peak"] = max(counts["peak"], counts["active"])
                counts[build] += 1
                events.append(stop)
                deadlines.append(deadline - time.monotonic())
            try:
                return read_once(build, deadline=deadline, stop=stop)
            finally:
                with lock:
                    counts["active"] -= 1
                    counts["cleaned"] += 1

        try:
            with backend.bind(session_id="build-monitor"):
                return module.watch_builds(
                    builds if builds is not None else [module.Build("staging", "42")],
                    read,
                    **({"timeout": 2.0, "interval": 0.001} | options),
                )
        finally:
            assert all(not thread.is_alive() for thread in threads)
            assert all(event.is_set() for event in events)
            assert counts["active"] == 0
            assert counts["cleaned"] == len(events)
            assert counts["peak"] <= 2
            # A busy system can start a reader after a short deadline, so there is no lower bound.
            assert all(remaining <= 5.0 for remaining in deadlines)

    with backend:
        yield SimpleNamespace(
            module=module,
            backend=backend,
            opened=opened,
            run=run,
            counts=counts,
            closed=closed,
            write_threads=write_threads,
            source=source,
        )


def test_fast_failure_closes_before_slow_reader_cleanup_without_starting_next(recipe):
    slow_started = Event()
    builds = [recipe.module.Build("staging", str(n)) for n in (40, 41, 42)]

    def read(build, *, deadline, stop):
        if build == builds[0]:
            slow_started.set()
            assert stop.wait(1.5)
            # Joining this reader before closing the view would deadlock the test.
            assert recipe.closed.wait(30)
            return "succeeded"
        assert build == builds[1]
        assert slow_started.wait(30)
        return "failed"

    result = recipe.run(read, builds)
    assert result["outcome"] == "failed"
    assert result["view"]["reason"] == "failed"
    assert result["observations"] == [
        {
            "environment": "staging",
            "build_id": str(n),
            "state": state,
            "read_error": None,
        }
        for n, state in [(40, "unobserved"), (41, "failed"), (42, "unobserved")]
    ]
    assert recipe.counts[builds[2]] == 0
    assert recipe.write_threads and all(
        thread is current_thread() for thread in recipe.write_threads
    )


def test_success_polls_the_entire_fixed_set_with_only_two_readers(recipe):
    barrier = Barrier(2)
    builds = [recipe.module.Build(env, "42") for env in ("staging", "qa", "preview")]

    def read(build, *, deadline, stop):
        if build in builds[:2] and recipe.counts[build] == 1:
            barrier.wait(timeout=30)
        return "succeeded" if recipe.counts[build] == 2 else "running"

    result = recipe.run(read, builds)
    assert result["outcome"] == "completed"
    assert [r["state"] for r in result["observations"]] == ["succeeded"] * 3
    assert all(recipe.counts[b] == 2 for b in builds)
    assert recipe.counts["peak"] == 2


# #203: the catalog stays inert; the registered observation still owns cancellation.
@pytest.mark.parametrize("registered", [False, True])
def test_stop_during_host_wait_joins_readers_and_preserves_note(
    recipe, monkeypatch, registered
):
    if registered:
        ext = Extension(
            "catalog-monitor", description="Monitor catalog test.", alias="monitor"
        )
        ext.tool(
            recipe.module.watch_builds,
            name="watch_builds",
            activity=activity.Activity(label="Watch builds"),
        )
        catalog = Catalog(ext)
        testing.assert_catalog(catalog, names=["watch_builds"])
        assert "watch_builds" in catalog.help("watch_builds").text
        assert not recipe.counts
        monkeypatch.setattr(
            recipe.module, "watch_builds", ext._compile()._spec()["symbols"][0]["fn"]
        )
    started = Event()

    def read(build, *, deadline, stop):
        started.set()
        assert stop.wait(1.5)
        return "running"

    def interrupt():
        assert started.wait(30)
        recipe.opened[0].close(reason="interrupted", note="Stop monitoring")

    operator = Thread(target=interrupt)
    operator.start()
    try:
        result = recipe.run(read)
    finally:
        operator.join(timeout=30)
    assert not operator.is_alive()
    assert result["outcome"] == "interrupted"
    assert result["view"]["note"] == "Stop monitoring"
    assert result["observations"][0]["state"] == "unobserved"


def test_stop_racing_a_patch_is_caught_as_vis_interrupted(recipe, monkeypatch):
    original = testing.LiveRecorder.live
    interrupted = False

    def live(recorder, envelope, listener=None):
        nonlocal interrupted
        if json.loads(envelope)["op"] == "patch" and not interrupted:
            interrupted = True
            recorder.close(reason="interrupted", note="Stop during update")
        return original(recorder, envelope, listener)

    monkeypatch.setattr(testing.LiveRecorder, "live", live)
    result = recipe.run(lambda *args, **kwargs: "running")
    assert interrupted
    assert result["outcome"] == "interrupted"
    assert result["view"]["note"] == "Stop during update"


def test_overall_timeout_signals_inflight_readers_and_keeps_unknown_state(recipe):
    def read(build, *, deadline, stop):
        assert deadline - time.monotonic() <= 0.05
        assert stop.wait(30)
        return "running"

    result = recipe.run(read, timeout=0.05)
    assert result["outcome"] == "timeout"
    assert result["view"]["reason"] == "timeout"
    assert result["observations"][0]["state"] == "unobserved"


@pytest.mark.parametrize("invalid", [False, True])
def test_read_error_is_distinct_from_build_failure_and_keeps_last_observation(
    recipe, invalid
):
    def read(build, *, deadline, stop):
        if recipe.counts[build] == 1:
            return "running"
        if invalid:
            return "unknown"
        raise TimeoutError("Do not publish the raw client diagnostic")

    result = recipe.run(read)
    assert result["outcome"] == "observation_error"
    assert result["view"]["reason"] == "failed"
    assert result["observations"][0]["state"] == "running"
    assert result["observations"][0]["read_error"] == (
        "ValueError" if invalid else "TimeoutError"
    )
    assert "raw client diagnostic" not in str(result)


def test_unexpected_producer_failure_still_closes_failed_and_joins_readers(
    recipe, monkeypatch
):
    original = testing.LiveRecorder.live

    def fail_wait(recorder, envelope, listener=None):
        request = json.loads(envelope)
        if request.get("op") == "watch_result":
            raise RuntimeError("Producer stopped")
        return original(recorder, envelope, listener)

    monkeypatch.setattr(testing.LiveRecorder, "live", fail_wait)
    with pytest.raises(RuntimeError, match="Producer stopped"):
        recipe.run(lambda *args, **kwargs: "running")
    assert recipe.opened[0].close()["reason"] == "failed"


@pytest.mark.parametrize("case", ["empty", "duplicate", "nan", "negative_poll"])
def test_invalid_selection_is_refused_before_opening_or_polling(recipe, case):
    build = recipe.module.Build("staging", "42")
    builds = {
        "empty": [],
        "duplicate": [build, build],
        "blank": [recipe.module.Build("", "42")],
    }.get(case, [build])
    options = {
        "nan": {"timeout": float("nan")},
        "zero": {"timeout": 0},
        "negative_poll": {"interval": -1},
    }.get(case, {})
    with pytest.raises(ValueError):
        recipe.run(
            lambda *args, **kwargs: pytest.fail("Must not read"), builds, **options
        )
    assert not recipe.opened


def test_registration_exposes_only_typed_wrapper_with_activity_states(
    recipe, monkeypatch
):
    client = ModuleType("my_ci")
    client.read_build = lambda *args, **kwargs: "succeeded"
    monkeypatch.setitem(sys.modules, "my_ci", client)
    entry = ModuleType("ci_monitor")
    monkeypatch.setitem(sys.modules, "ci_monitor", entry)
    source = re.search(
        r"```python\n# \.vis/extensions/ci_monitor.py\n(.*?)\n```", recipe.source, re.S
    )[1]
    exec(compile(source, "ci_monitor.py", "exec"), entry.__dict__)
    tool = entry.ext._compile()._spec()["symbols"][0]
    assert tool["contract"]["name"] == "watch_builds"
    assert _contracts.validate("symbol", "callable", tool["contract"])
    assert tool["activity"]["show_start"] is True
    assert _contracts.validate("activity", "declaration", tool["activity"])
    with recipe.backend.bind(session_id="build-monitor"):
        result = call_example(entry.watch, [recipe.module.Build("staging", "42")])
        assert result["outcome"] == "completed"
    for phase, result, error, expected in [
        ("start", None, None, "Watching the selected build set"),
        (
            "success",
            {"outcome": "failed", "observations": [{}]},
            None,
            "failed: 1 builds",
        ),
        (
            "success",
            {"outcome": "completed", "observations": []},
            None,
            "completed: 0 builds",
        ),
        (
            "failure",
            None,
            ValueError("empty selection"),
            "Monitoring could not finish: ValueError",
        ),
    ]:
        presentation = entry.present(
            phase=phase, args=(), kwargs={}, result=result, error=error
        )
        assert presentation.summary == expected
