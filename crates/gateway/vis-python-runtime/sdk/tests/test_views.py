"""View lifecycle admission uses the same contract as the engine and UI."""

import copy
import json
from dataclasses import FrozenInstanceError, fields

import blockether.vis as vis
import pytest
from blockether.vis import _contracts
from blockether.vis.errors import ProtocolError
from blockether.vis.types import Event, ViewJournalEvent


def fixtures():
    return json.loads(
        (_contracts._DATA / "fixtures/view.json").read_text(encoding="utf-8")
    )


def record(name, sample):
    event_type, kind, field, id_key = {
        "input": ("view.open", "input", "view", "id"),
        "live": ("view.open", "live", "view", "id"),
        "patch": ("view.patch", "live", "patch", "view_id"),
        "input_result": ("view.close", "input", "result", None),
        "result": ("view.close", "live", "result", "view_id"),
    }[name]
    envelope = {
        "session_id": "s",
        "turn_id": "t",
        "seq": 5,
        "type": event_type,
        "kind": kind,
        "view_id": sample.get(id_key, "input-one"),
        field: sample,
    }
    if field == "patch":
        envelope["first_seq"] = 1
    return getattr(Event.from_wire(envelope).view, field)


def test_view_records_are_canonical_immutable_and_roundtrip():
    samples = fixtures()
    for name in ("input", "live", "patch", "input_result", "result"):
        sample = samples[name]
        value = record(name, sample)
        assert value.to_wire() == sample
        with pytest.raises(FrozenInstanceError):
            setattr(value, fields(value)[0].name, "invalid")
        with pytest.raises(ProtocolError):
            record(name, {**sample, "legacy": True})
    live = record("live", samples["live"])
    with pytest.raises(TypeError):
        live.nodes[0]["text"] = "different"
    assert record("result", samples["result"]).view.title == "Build"


def test_a_view_record_takes_each_field_that_its_schema_allows():
    # An app with an icon made the event stream refuse view updates.
    samples = fixtures()
    for name, definition in (
        ("input", "input_view"),
        ("live", "live_view"),
        ("patch", "live_patch"),
        ("input_result", "input_result"),
        ("result", "live_close"),
    ):
        value = record(name, samples[name])
        allowed = _contracts.definition("view", definition).get("properties", {})
        assert set(allowed) <= {field.name for field in fields(value)}, name


def test_live_view_record_keeps_the_initial_state():
    sample = {**fixtures()["live"], "state": {"ready": False}}
    view = record("live", sample)
    assert view.to_wire() == sample
    with pytest.raises(TypeError):
        view.state["ready"] = True


def test_live_view_owner_roundtrips_as_immutable_metadata():
    # SDK dogfooding: host-stamped ownership must survive view.open admission.
    owner = {"invocation_id": "00000000-0000-0000-0000-000000000001"}
    sample = {**fixtures()["live"], "owner": owner}
    view = record("live", sample)
    assert view.to_wire() == sample
    assert view.owner == owner
    with pytest.raises(TypeError):
        view.owner["invocation_id"] = "different"
    event = Event.from_wire(
        {
            "type": "view.open",
            "kind": "live",
            "view_id": sample["id"],
            "view": sample,
            "session_id": "s",
            "turn_id": "t",
            "seq": 1,
        }
    )
    assert event.view.view.owner == owner


def test_view_events_validate_kind_identity_and_patch_sequence():
    samples = fixtures()
    base = {"session_id": "s", "turn_id": "t", "seq": 5}
    payloads = [
        {
            "type": "view.open",
            "kind": "input",
            "view_id": "input-one",
            "view": samples["input"],
        },
        {
            "type": "view.open",
            "kind": "live",
            "view_id": "live-one",
            "view": samples["live"],
        },
        {
            "type": "view.patch",
            "kind": "live",
            "view_id": "live-one",
            "first_seq": 1,
            "patch": samples["patch"],
        },
        {
            "type": "view.close",
            "kind": "input",
            "view_id": "input-one",
            "result": samples["input_result"],
        },
        {
            "type": "view.close",
            "kind": "live",
            "view_id": "live-one",
            "result": samples["result"],
        },
    ]
    for payload in payloads:
        event = Event.from_wire({**base, **payload})
        assert event.view.to_wire() == {k: v for k, v in payload.items() if k != "type"}
        assert not set(event.data) & {
            "kind",
            "view_id",
            "view",
            "patch",
            "result",
            "first_seq",
        }
        invalid = [{"kind": "legacy"}, {"view_id": ""}]
        if not (payload["type"] == "view.close" and payload["kind"] == "input"):
            invalid.append({"view_id": "wrong"})
        for changes in invalid:
            with pytest.raises(ProtocolError):
                Event.from_wire({**base, **payload, **changes})
    with pytest.raises(ProtocolError):
        Event.from_wire({**base, **payloads[2], "first_seq": 2})
    for metadata in ({"is_elided": True}, {"last_seq": 1}):
        with pytest.raises(ProtocolError):
            Event.from_wire({**base, **payloads[2], **metadata})
    malformed = copy.deepcopy(payloads[-1])
    malformed["result"]["elided"] = {}
    with pytest.raises(ProtocolError):
        Event.from_wire({**base, **malformed})


def test_elided_view_patch_roundtrips_with_its_sequence_range():
    payload = fixtures()["elided_patch"]
    event = Event.from_wire(
        {"type": "view.patch", "session_id": "s", "seq": 5, **payload}
    )
    assert event.view == ViewJournalEvent.from_wire("view.patch", payload)
    assert event.view.to_wire() == payload
    assert event.view.patch is None
    assert event.view.is_elided is True
    assert (event.view.first_seq, event.view.last_seq) == (1, 3)
    assert event.seq == 5
    assert event.data == {"is_elided": True, "last_seq": 3}


def test_elided_view_patch_rejects_malformed_payloads():
    samples = fixtures()
    payload = samples["elided_patch"]
    malformed = [
        {k: v for k, v in payload.items() if k != field} for field in payload
    ] + [
        {**payload, **changes}
        for changes in (
            {"kind": "input"},
            {"view_id": ""},
            {"first_seq": -1},
            {"first_seq": 4},
            {"is_elided": False},
            {"is_elided": 1},
            {"last_seq": -1},
            {"last_seq": True},
            {"last_seq": "3"},
            {"last_seq": None},
            {"patch": samples["patch"]},
        )
    ]
    for value in malformed:
        with pytest.raises(ValueError):
            ViewJournalEvent.from_wire("view.patch", value)
        with pytest.raises(ProtocolError):
            Event.from_wire(
                {"type": "view.patch", "session_id": "s", "seq": 5, **value}
            )


def test_view_actions_are_closed_and_recorder_emits_a_real_result():
    valid = [
        {"action": "submit", "values": {"name": "Ada"}},
        {"action": "cancel"},
        {"action": "select", "node_id": "table", "item_ids": ["one"]},
        {"action": "interrupt", "note": "Stop"},
    ]
    for action in valid:
        assert _contracts.validate("view", "operator_action", action) is action
        with pytest.raises(ValueError):
            _contracts.validate("view", "operator_action", {**action, "legacy": True})
    for action in (
        {"action": "submit"},
        {"action": "select", "node_id": "table", "item_ids": None},
        {"action": "interrupt", "note": 42},
        {"action": "dismiss"},
    ):
        with pytest.raises(ValueError):
            _contracts.validate("view", "operator_action", action)
    recorder = vis.testing.LiveRecorder()
    recorder.host_live(
        json.dumps(
            {
                "op": "open",
                "view": {
                    "title": "Build",
                    "nodes": [
                        {
                            "type": "status",
                            "id": "s",
                            "text": "Working",
                            "tone": "running",
                        }
                    ],
                },
            }
        )
    )
    response = json.loads(recorder.host_live(json.dumps({"op": "close", "ending": {}})))
    assert record("result", response["result"]).elided == ()


def test_public_close_receipts_do_not_require_or_expose_host_answers():
    samples = fixtures()
    assert record("input_result", samples["input_result"]).reason == "submitted"
    with pytest.raises(ProtocolError):
        record("input_result", samples["answer"])
    without_picture = {k: v for k, v in samples["result"].items() if k != "view"}
    receipt = record("result", without_picture)
    assert receipt.view is None
    assert receipt.to_wire() == without_picture
    with pytest.raises(ProtocolError):
        record("result", {**without_picture, "view": None})
