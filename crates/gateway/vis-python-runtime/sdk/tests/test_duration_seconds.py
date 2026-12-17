"""Durations that a person types are seconds; the wire keeps milliseconds."""

from __future__ import annotations

import blockether.vis as vis
import pytest
from blockether.vis import notify, testing


class _Recording(testing.LocalBackend):
    """A local backend that keeps the arguments of each operation."""

    def __init__(self) -> None:
        super().__init__()
        self.calls: list[tuple[str, dict]] = []

    def call(self, op, args, binding):
        self.calls.append((op, dict(args)))
        return super().call(op, args, binding)


def test_a_notice_takes_its_duration_in_seconds() -> None:
    with testing.LocalBackend() as local, local.bind(session_id="one"):
        notify.info("Saved", duration=2.5)
        [notice] = local.notifications
        assert notice["duration_ms"] == 2500 and "duration" not in notice


@pytest.mark.parametrize("bad", [-1, float("nan"), float("inf"), "2", True])
def test_a_notice_refuses_a_duration_that_is_not_seconds(bad) -> None:
    with testing.LocalBackend() as local, local.bind(session_id="one"):
        with pytest.raises((TypeError, ValueError), match="duration"):
            notify.warn("Saved", duration=bad)


def test_a_notice_refuses_the_millisecond_name() -> None:
    with testing.LocalBackend() as local, local.bind(session_id="one"):
        with pytest.raises(TypeError, match="duration_ms"):
            notify.info("Saved", duration_ms=2500)


def test_a_view_takes_its_flush_and_timeout_in_seconds() -> None:
    with _Recording() as local, local.bind(session_id="one"):
        with vis.View.open(
            "Board", vis.ui.paragraph("p", "x"), flush=0.25, timeout=1.5
        ) as view:
            assert view._flush_ms == 250
        options = next(args for op, args in local.calls if op == "View.open")["options"]
        assert options["timeout_ms"] == 1500 and "timeout" not in options


@pytest.mark.parametrize("old", ["flush_ms", "timeout_ms"])
def test_a_view_refuses_the_millisecond_names(old) -> None:
    new = old.removesuffix("_ms")
    with testing.LocalBackend() as local, local.bind(session_id="one"):
        with pytest.raises(TypeError, match=f"{new}=<seconds>"):
            vis.View.open("Board", vis.ui.paragraph("p", "x"), **{old: 0})


def test_an_app_takes_its_flush_in_seconds() -> None:
    assert vis.ui.app("Board", flush=0.1)["flush_ms"] == 100
    with pytest.raises(TypeError, match="flush=<seconds>"):
        vis.ui.app("Board", flush_ms=100)
