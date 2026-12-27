"""The client rule of docs/TRANSCRIPT.md against the shared fixture."""

import itertools
import json
from pathlib import Path

import pytest
from blockether.vis import _contracts
from blockether.vis.transcript import TurnTranscript

FIXTURE = json.loads(
    (Path(_contracts._DATA) / "fixtures/transcript-steps.json").read_text("utf-8")
)
CASES = pytest.mark.parametrize(
    "case", FIXTURE["cases"], ids=[case["name"] for case in FIXTURE["cases"]]
)


def turn_id(case):
    return case["log"][0]["turn_id"]


def revisions(steps):
    return [
        {key: step[key] for key in ("id", "position", "revision", "status")}
        for step in steps
    ]


def reply(case, steps, positions=None):
    return {
        "turn_id": turn_id(case),
        "revisions": revisions(steps),
        "steps": [s for s in steps if positions is None or s["position"] in positions],
    }


def ended(case, index):
    return index == len(case["log"]) - 1


def attach(held, case, index, open_step):
    """Attach to the gateway as it is after `log[index]`, then read."""
    steps = case["states"][index]
    turn = None
    if not ended(case, index):
        turn = {
            "turn_id": turn_id(case),
            "start": case["log"][0],
            "steps": revisions(steps),
        }
        running = [step for step in steps if step["status"] == "running"]
        if open_step and running:
            turn["open_step"] = running[-1]
    stale = held.attach(turn)
    if stale != ():
        assert held.read(reply(case, steps, stale)) == ()


def follow(held, case, start, stop, lost=()):
    """Apply `log[start:stop]` and read each stale step at once."""
    restart = case.get("restart")
    for index in range(start, stop):
        if index == restart:
            # Every client attaches after a restart.
            attach(held, case, index, open_step=True)
        elif index not in lost:
            if stale := held.apply(case["log"][index]):
                assert held.read(reply(case, case["states"][index], stale)) == ()


def test_message_authors_survive_stream_and_transcript_reads():
    fixture = json.loads(
        (Path(_contracts._DATA) / "fixtures/message-authors.json").read_text("utf-8")
    )
    start, step, entry = (fixture[key] for key in ("start", "step", "council_entry"))
    for key, row in (
        ("turn_started_payload", start),
        ("step", step),
        ("turn_council_entry", entry),
    ):
        assert _contracts.problems("gateway", key, row) == []
    held = TurnTranscript(start["turn_id"])
    held.apply({"type": "turn.started", **start})
    held.apply({"type": "step.updated", "turn_id": start["turn_id"], "step": step})
    restored = TurnTranscript(start["turn_id"])
    assert restored.attach(
        {"turn_id": start["turn_id"], "start": start, "steps": revisions([step])}
    ) == (1,)
    assert (
        restored.read(
            {
                "turn_id": start["turn_id"],
                "revisions": revisions([step]),
                "steps": [step],
            }
        )
        == ()
    )
    for transcript in (held, restored):
        assert transcript.start["author"] == start["author"]
        assert [row["author"] for row in transcript.steps[0]["user_input"]] == [
            start["author"],
            {"kind": "unknown"},
        ]
    assert _contracts.problems(
        "gateway", "message_author", {"kind": "member", "label": "unscoped-id"}
    )


@CASES
def test_each_event_gives_the_state_of_a_read(case):
    held = TurnTranscript(turn_id(case))
    for index, event in enumerate(case["log"]):
        if index == case.get("restart"):
            attach(held, case, index, open_step=True)
        else:
            assert held.apply(event) == ()
        assert list(held.steps) == case["states"][index]
    assert list(held.steps) == case["stored"]


@CASES
def test_lost_events_end_in_the_stored_turn(case):
    size = len(case["log"])
    middle = range(1, size - 1)
    for count in range(1, size - 1):
        for lost in itertools.combinations(middle, count):
            held = TurnTranscript(turn_id(case))
            follow(held, case, 0, size, set(lost))
            assert list(held.steps) == case["stored"], lost


@CASES
@pytest.mark.parametrize("open_step", [True, False], ids=["open", "listed"])
def test_attach_at_each_point_ends_in_the_stored_turn(case, open_step):
    size = len(case["log"])
    restart = case.get("restart")
    for seen in range(1, size):
        for at in range(seen - 1, size):
            if restart is not None and at < restart < seen:
                continue
            held = TurnTranscript(turn_id(case))
            follow(held, case, 0, seen)
            attach(held, case, at, open_step)
            follow(held, case, at + 1, size)
            assert list(held.steps) == case["stored"], (seen, at)


@pytest.mark.parametrize(
    "kind",
    [
        event["const"]
        for event in _contracts.definition("gateway", "session_event_type")["oneOf"]
        if event.get("x-vis-turn-terminal")
    ],
)
def test_each_terminal_event_names_the_steps_to_read(kind):
    held = TurnTranscript("a")
    held.apply({"type": "step.updated", "turn_id": "a", "step": _running()})
    closed = {"id": "a:1", "position": 1, "revision": 2, "status": "interrupted"}
    assert held.apply({"type": kind, "turn_id": "a", "steps": [closed]}) == (1,)
    assert held.steps[0]["status"] == "interrupted"


def test_a_cut_start_is_visible_and_never_replaces_a_whole_one():
    whole = {"turn_id": "a", "request": "the whole request"}
    cut = {"turn_id": "a", "request": "the wh"}
    turn = {"turn_id": "a", "start": cut, "is_start_truncated": True, "steps": []}

    held = TurnTranscript("a")
    assert (held.start, held.is_start_truncated) == (None, False)
    held.attach(turn)
    assert (held.start, held.is_start_truncated) == (cut, True)
    # Another turn does not change the start.
    held.attach({"turn_id": "b", "start": {"turn_id": "b"}, "steps": []})
    assert (held.start, held.is_start_truncated) == (cut, True)
    held.attach({"turn_id": "a", "start": whole, "steps": []})
    assert (held.start, held.is_start_truncated) == (whole, False)
    held.attach(turn)
    assert (held.start, held.is_start_truncated) == (whole, False)

    held = TurnTranscript("a")
    held.apply({"type": "turn.started", **whole})
    held.attach(turn)
    assert held.start["request"] == "the whole request"
    assert not held.is_start_truncated


def test_a_newer_event_wins_over_an_older_read():
    case = FIXTURE["cases"][0]
    held = TurnTranscript(turn_id(case))
    follow(held, case, 0, len(case["log"]))
    held.read(reply(case, case["states"][2]))
    assert list(held.steps) == case["stored"]


def test_compact_activity_rows_merge_into_the_held_block():
    def row(ident, state):
        return {"id": ident, "state": state}

    block = {"id": "t:1:0", "index": 0, "status": "running"}
    step = {
        "id": "t:1",
        "position": 1,
        "revision": 2,
        "status": "running",
        "blocks": [{**block, "activity": {"rows": [row("a", "running")]}}],
    }
    held = TurnTranscript("t")
    held.apply({"type": "step.updated", "turn_id": "t", "step": step})
    update = {
        "type": "block.updated",
        "turn_id": "t",
        "step_id": "t:1",
        "base_revision": 2,
        "revision": 3,
        "block": {**block, "activity": {"rows": [row("b", "running")]}},
        "row_ids": ["a", "b"],
    }
    assert held.apply(update) == ()
    assert held.steps[0]["blocks"][0]["activity"]["rows"] == [
        row("a", "running"),
        row("b", "running"),
    ]
    lost = {**update, "base_revision": 3, "revision": 4, "row_ids": ["a", "c", "b"]}
    assert held.apply(lost) == (1,)
    assert held.steps[0]["revision"] == 3


def _running(position=1):
    step = f"a:{position}"
    return {
        "id": step,
        "position": position,
        "revision": 1,
        "status": "running",
        "blocks": [{"id": f"{step}:0", "index": 0, "status": "running"}],
    }


def test_an_elided_step_event_names_the_step_to_read():
    held = TurnTranscript("a")
    held.apply({"type": "step.updated", "turn_id": "a", "step": _running()})
    elided = {"type": "event.elided", "turn_id": "a"}
    assert held.apply({**elided, "step_id": "a:1"}) == (1,)
    assert held.apply({**elided, "step_id": "a:2"}) == (1, 2)
    assert held.apply({**elided, "turn_id": "b", "step_id": "b:3"}) == (1, 2)


def test_a_step_whose_end_was_lost_does_not_stay_running():
    held = TurnTranscript("a")
    held.apply({"type": "step.updated", "turn_id": "a", "step": _running()})
    closed = {"id": "a:1", "position": 1, "revision": 3, "status": "done"}
    stale = held.apply(
        {
            "type": "step.updated",
            "turn_id": "a",
            "step": _running(2),
            "previous": closed,
        }
    )
    assert stale == (1,)
    assert [step["status"] for step in held.steps] == ["done", "running"]
    assert held.steps[0]["blocks"][0]["status"] == "done"
    # The read still replaces the whole step.
    read = {**_running(), "revision": 3, "status": "done", "stdout": "x"}
    assert held.read({"turn_id": "a", "revisions": [closed], "steps": [read]}) == ()
    assert held.steps[0] == read
