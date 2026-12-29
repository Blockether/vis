"""Conformance of the disconnected Space agent codec."""

import json
from dataclasses import replace

import pytest
from blockether.vis._space_agent import (
    _Accepted,
    _Ask,
    _Decide,
    _Entry,
    _Offer,
    _Review,
)
from sdk_paths import CONTRACT

_ROWS = json.loads((CONTRACT / "fixtures/space-agent.json").read_text(encoding="utf-8"))
_LIMITS = json.loads(
    (CONTRACT / "fixtures/space-agent-limits.json").read_text(encoding="utf-8")
)
_RECORDS = {
    "offer": _Offer,
    "ask": _Ask,
    "review": _Review,
    "decide": _Decide,
    "accepted": _Accepted,
    "entry": _Entry,
}


def test_fixture_has_one_example_for_each_record():
    assert _ROWS.keys() == _RECORDS.keys()


@pytest.mark.parametrize("name", _RECORDS)
def test_record_round_trips_the_fixture(name):
    row = _ROWS[name]
    record = _RECORDS[name].from_wire(row)
    assert record.to_wire() == row
    assert _RECORDS[name].from_wire(record.to_wire()) == record


@pytest.mark.parametrize("name", _RECORDS)
def test_record_rejects_non_objects_extra_and_missing_keys(name):
    row = _ROWS[name]
    decode = _RECORDS[name].from_wire
    with pytest.raises(ValueError):
        decode([row])
    with pytest.raises(ValueError):
        decode(dict(row, action="ask"))
    for key in row.keys() - {"message"}:
        with pytest.raises(ValueError):
            decode({field: value for field, value in row.items() if field != key})


@pytest.mark.parametrize("name", ("offer", "ask"))
def test_optional_message_is_omitted_but_not_null(name):
    row = {key: value for key, value in _ROWS[name].items() if key != "message"}
    decode = _RECORDS[name].from_wire
    assert decode(row).to_wire() == row
    with pytest.raises(ValueError):
        decode(dict(row, message=None))


@pytest.mark.parametrize(
    "name, field", (("offer", "message"), ("ask", "message"), ("entry", "id"))
)
def test_message_ids_are_positive_safe_integers(name, field):
    row = _ROWS[name]
    decode = _RECORDS[name].from_wire
    high = (1 << 53) - 1
    assert decode(dict(row, **{field: high})).to_wire()[field] == high
    for value in (True, 1.0, "1", 0, -1, high + 1):
        with pytest.raises(ValueError):
            decode(dict(row, **{field: value}))


@pytest.mark.parametrize(
    "name, field, value",
    (
        ("ask", "scope", "a" * 63),
        ("offer", "space", "space:" + "A" * 32),
        ("offer", "space", "a" * 32),
        ("entry", "agent", "g" * 64),
        ("decide", "ticket", "a" * 64 + "\n"),
        ("decide", "decision", "allow"),
        ("accepted", "accepted", 1),
        ("accepted", "accepted", False),
        ("review", "body", ["text"]),
        ("entry", "body", None),
        ("ask", "question", 1),
        ("ask", "question", " \t\n"),
        ("ask", "question", "x" * 4097),
        ("ask", "question", "\ud800x"),
        ("ask", "question", "x\udfff"),
        ("review", "body", "\ud800"),
        ("entry", "body", "\udfff"),
    ),
)
def test_record_rejects_invalid_values(name, field, value):
    with pytest.raises(ValueError):
        _RECORDS[name].from_wire(dict(_ROWS[name], **{field: value}))


@pytest.mark.parametrize("name", ("offer", "review"))
def test_audience_must_be_an_array_of_distinct_ids(name):
    row = _ROWS[name]
    decode = _RECORDS[name].from_wire
    first, second = row["audience"]
    for audience in (
        [],
        [first],
        [first, second, first],
        [first, "X" * 64],
        (first, second),
    ):
        with pytest.raises(ValueError):
            decode(dict(row, audience=audience))
    assert decode(dict(row, audience=[second, first])).to_wire()["audience"] == [
        second,
        first,
    ]


@pytest.mark.parametrize("case", _LIMITS["questions"])
def test_question_limits_match_shared_fixture(case):
    row = dict(_ROWS["ask"], question=case["text"] * case["repeat"])
    if case["valid"]:
        assert _Ask.from_wire(row).to_wire() == row
    else:
        with pytest.raises(ValueError):
            _Ask.from_wire(row)


def test_record_preserves_exact_question_at_scalar_limit():
    question = " " + "\U0001f7e2" * 4094 + "\n"
    row = dict(_ROWS["ask"], question=question)
    assert _Ask.from_wire(row).to_wire() == row


@pytest.mark.parametrize("name", ("review", "entry"))
def test_body_must_not_be_empty(name):
    with pytest.raises(ValueError):
        _RECORDS[name].from_wire(dict(_ROWS[name], body=_LIMITS["invalidBody"]))
    row = dict(_ROWS[name], body=" ")
    assert _RECORDS[name].from_wire(row).to_wire() == row


def test_reject_is_a_valid_decision():
    row = dict(_ROWS["decide"], decision="reject")
    assert _Decide.from_wire(row).to_wire() == row


def test_encoding_rechecks_record_values():
    bad = replace(_Ask.from_wire(_ROWS["ask"]), question=" ")
    with pytest.raises(ValueError):
        bad.to_wire()
