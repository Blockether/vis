"""Conformance of the disconnected Space agent codec."""

import json
from dataclasses import replace

import pytest
from blockether.vis._space_agent import (
    _Accepted,
    _Access,
    _Ask,
    _Catalog,
    _Change,
    _Changed,
    _Discovery,
    _Entry,
    _Listing,
    _Offer,
    _Own,
    _Room,
)
from jsonschema import Draft202012Validator
from sdk_paths import CONTRACT

_SCHEMA = json.loads((CONTRACT / "schema/gateway.json").read_text(encoding="utf-8"))
_ROWS = json.loads((CONTRACT / "fixtures/space-agent.json").read_text(encoding="utf-8"))
_LIMITS = json.loads(
    (CONTRACT / "fixtures/space-agent-limits.json").read_text(encoding="utf-8")
)
_RECORDS = {
    "offer": _Offer,
    "ask": _Ask,
    "accepted": _Accepted,
    "entry": _Entry,
}


def test_permission_never_names_a_private_session():
    entry = {
        "ticket": "1" * 64,
        "alias": "Planner",
        "human": "2" * 64,
        "kind": "invited",
    }
    access = {"audience": "3" * 64, "rows": [entry]}
    assert _Access.from_wire(access).to_wire() == access
    with pytest.raises(ValueError):
        _Access.from_wire({**access, "rows": [{**entry, "session": "private"}]})


def test_private_catalog_rejects_repeated_or_exposed_handles():
    own = {"session": "private", "handle": "1" * 64}
    room = {"space": "space:" + "a" * 32}
    catalog = {"own": [own], "peers": ["2" * 64], "audience": "3" * 64}
    for record, value in [(_Own, own), (_Room, room), (_Catalog, catalog)]:
        assert record.from_wire(value).to_wire() == value
    for peers in [[own], [own["handle"]], ["2" * 64] * 2, ["../list"]]:
        with pytest.raises(ValueError):
            _Catalog.from_wire({**catalog, "peers": peers})


def test_schema_has_only_the_agent_owned_flow_records():
    assert {key for key in _SCHEMA["$defs"] if key.startswith("space_agent_")} == {
        "space_agent_access",
        "space_agent_permission",
        "space_agent_room",
        "space_agent_catalog",
        "space_agent_own",
        "space_agent_listing",
        "space_agent_change",
        "space_agent_changed",
        "space_agent_discovery",
        "space_agent_offer",
        "space_agent_ask",
        "space_agent_accepted",
        "space_agent_entry",
        "space_agent_file",
    }


def test_agent_controller_round_trips_only_reviewed_data():
    token = "a" * 64
    offer = {k: v for k, v in _ROWS["offer"].items() if k != "message"}
    listing = {
        "ticket": token,
        "alias": "Research",
        "attached": False,
        "audience": token,
    }
    discovery = {"alias": "Research", "human": token, "offer": offer, "audience": token}
    for record, row in (
        (_Listing, listing),
        (_Change, {"ticket": token}),
        (_Changed, {"accepted": True}),
        (_Discovery, discovery),
    ):
        assert record.from_wire(row).to_wire() == row
        with pytest.raises(ValueError):
            record.from_wire(dict(row, session="private"))
    for alias in ("", "@Bob", "A/B", "a" * 49, "x\n"):
        with pytest.raises(ValueError):
            _Listing.from_wire(dict(listing, alias=alias))
    with pytest.raises(ValueError):
        _Discovery.from_wire(dict(discovery, offer=dict(offer, message=1)))
    with pytest.raises(ValueError):
        _Changed.from_wire({"accepted": 1})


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
        ("offer", "agent", "a" * 64 + "\n"),
        ("accepted", "accepted", 1),
        ("accepted", "accepted", False),
        ("entry", "body", ["text"]),
        ("entry", "body", None),
        ("ask", "question", 1),
        ("ask", "question", " \t\n"),
        ("ask", "question", "x" * 4097),
        ("ask", "question", "\ud800x"),
        ("ask", "question", "x\udfff"),
        ("entry", "body", "\udfff"),
    ),
)
def test_record_rejects_invalid_values(name, field, value):
    with pytest.raises(ValueError):
        _RECORDS[name].from_wire(dict(_ROWS[name], **{field: value}))


def test_audience_must_be_an_array_of_distinct_ids():
    row = _ROWS["offer"]
    decode = _Offer.from_wire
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


def test_body_must_not_be_empty():
    with pytest.raises(ValueError):
        _Entry.from_wire(dict(_ROWS["entry"], body=_LIMITS["invalidBody"]))
    row = dict(_ROWS["entry"], body=" ")
    assert _Entry.from_wire(row).to_wire() == row


_MIB = 1 << 20


def _file(name="attachment.bin", size=0):
    return {"name": name, "media_type": "application/octet-stream", "size": size}


def test_entry_file_shape_matches_gateway_schema():
    validator = Draft202012Validator({**_SCHEMA, "$ref": "#/$defs/space_agent_entry"})
    assert validator.is_valid(_ROWS["entry"])
    files = [_file(str(i), _MIB if i == 0 else 0) for i in range(8)]
    assert validator.is_valid(dict(_ROWS["entry"], files=files))
    for invalid in (
        None,
        [],
        [*files, _file()],
        [_file(size=-1)],
        [_file(size=_MIB + 1)],
    ):
        assert not validator.is_valid(dict(_ROWS["entry"], files=invalid))
    assert not validator.is_valid(
        dict(_ROWS["entry"], files=[dict(_file(), extra=True)])
    )


def test_entry_round_trips_files_at_the_count_and_size_limits():
    files = [_file(f"attachment-{i}.bin", _MIB if i == 0 else 0) for i in range(8)]
    files[1]["media_type"] = "application/vnd.example.data"
    row = dict(_ROWS["entry"], files=files)
    record = _Entry.from_wire(row)
    assert record.to_wire() == row
    assert _Entry.from_wire(record.to_wire()) == record


@pytest.mark.parametrize(
    "files",
    (
        None,
        [],
        (_file(),),
        [_file(str(i)) for i in range(9)],
        [_file(size=_MIB + 1)],
        [_file(size=-1)],
        [_file(size=True)],
        [_file(size=1.0)],
        [_file(size="1")],
        [_file("first", _MIB), _file("second", 1)],
        [_file(size=1), _file(size=2)],
        [dict(_file(), name=1)],
        [dict(_file(), media_type=None)],
        [dict(_file(), extra=True)],
        [{"name": "attachment.bin", "media_type": "application/octet-stream"}],
        [None],
    ),
)
def test_entry_rejects_invalid_files(files):
    with pytest.raises(ValueError):
        _Entry.from_wire(dict(_ROWS["entry"], files=files))


@pytest.mark.parametrize(
    "name",
    (
        "",
        " leading.bin",
        "trailing.bin\u00a0",
        ".",
        "..",
        "trailing.",
        "sub/file.bin",
        "sub\\file.bin",
        "C:file.bin",
        "a\0b",
        "a\n b",
        "a\x7fb",
        "a\x85b",
        "a\ud800b",
        "x" * 256,
        "é" * 128,
    ),
)
def test_entry_rejects_unsafe_file_names(name):
    with pytest.raises(ValueError):
        _Entry.from_wire(dict(_ROWS["entry"], files=[_file(name)]))


@pytest.mark.parametrize(
    "media_type",
    ("", " \u00a0", "text/plain\r\n", "x\x85y", "\udfff", "x" * 256, "é" * 128),
)
def test_entry_rejects_invalid_media_types(media_type):
    files = [dict(_file(), media_type=media_type)]
    with pytest.raises(ValueError):
        _Entry.from_wire(dict(_ROWS["entry"], files=files))


def test_entry_preserves_metadata_at_the_utf8_byte_limit():
    files = [dict(_file("\ufeff" + "é" * 126), media_type=" " + "é" * 126 + "x ")]
    row = dict(_ROWS["entry"], files=files)
    assert _Entry.from_wire(row).to_wire() == row


def test_entry_encoding_rechecks_file_metadata():
    record = _Entry.from_wire(dict(_ROWS["entry"], files=[_file()]))
    assert record.files is not None
    bad = replace(record, files=(replace(record.files[0], name="../escape"),))
    with pytest.raises(ValueError):
        bad.to_wire()


def test_entry_encoding_rechecks_file_limits():
    record = _Entry.from_wire(dict(_ROWS["entry"], files=[_file()]))
    assert record.files is not None
    bad = replace(record, files=record.files * 2)
    with pytest.raises(ValueError):
        bad.to_wire()


def test_encoding_rechecks_record_values():
    bad = replace(_Ask.from_wire(_ROWS["ask"]), question=" ")
    with pytest.raises(ValueError):
        bad.to_wire()
