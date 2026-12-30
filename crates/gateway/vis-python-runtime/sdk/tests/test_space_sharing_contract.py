"""Conformance of the Space chat session-sharing wire records."""

import json

import pytest
from jsonschema import Draft202012Validator
from sdk_paths import CONTRACT

_SCHEMA = json.loads((CONTRACT / "schema/gateway.json").read_text(encoding="utf-8"))
_ROWS = json.loads(
    (CONTRACT / "fixtures/space-sharing.json").read_text(encoding="utf-8")
)


def _valid(name, value):
    return Draft202012Validator({**_SCHEMA, "$ref": f"#/$defs/{name}"}).is_valid(value)


@pytest.mark.parametrize("name", _ROWS)
def test_record_matches_the_contract_without_private_fields(name):
    row = _ROWS[name]
    assert _valid(name, row)
    assert not _valid(name, dict(row, session_id="raw-session"))


def test_status_is_only_for_the_sender_of_a_session_mention():
    row = {"id": 1, "sender": "Member", "sent_at": 0, "mine": True, "text": "Question"}
    mention = dict(row, target="session", status="queued")
    assert _valid("space_message", mention)
    assert not _valid("space_message", dict(mention, mine=False))
    assert not _valid("space_message", dict(row, status="queued"))
    assert not _valid("space_message", dict(row, target="a", session="b"))


def test_catalog_only_describes_session_sharing_and_permissions():
    entry = _ROWS["space_sessions"]["sessions"][0]
    permission = entry["permissions"][0]
    for invalid in (
        dict(entry, handle="old-agent-handle"),
        dict(entry, session=""),
        dict(entry, owner="raw-owner"),
        dict(entry, permissions=[dict(permission, state="pending")]),
        dict(entry, permissions=[dict(permission, human="raw-person")]),
    ):
        assert not _valid("space_sessions", {"sessions": [invalid]})
    assert _valid("space_sessions", {"sessions": []})


def test_target_person_is_only_present_on_owner_permission_actions():
    share = _ROWS["space_share"]
    self_action = {key: value for key, value in share.items() if key != "human"}
    for action in ("attach", "detach", "accept", "decline", "leave"):
        assert _valid("space_share", dict(self_action, action=action))
        assert not _valid("space_share", dict(share, action=action))
    for action in ("invite", "cancel", "revoke"):
        assert _valid("space_share", dict(share, action=action))
        assert not _valid("space_share", dict(self_action, action=action))
    assert not _valid("space_share", dict(share, action="propose"))


def test_write_requires_both_structured_mention_fields_or_neither():
    write = _ROWS["space_write"]
    share = _ROWS["space_share"]
    assert _valid("space_write", write)
    assert _valid(
        "space_write", dict(write, session=share["session"], revision=share["revision"])
    )
    assert not _valid("space_write", dict(write, session=share["session"]))
    assert not _valid("space_write", dict(write, revision=share["revision"]))


def test_write_accepts_up_to_four_uploads_with_or_without_a_mention():
    write = _ROWS["space_write"]
    share = _ROWS["space_share"]
    upload = {"filename": "note.txt", "media_type": "text/plain", "base64": "eA=="}
    assert _valid("space_upload", upload)
    assert _valid("space_write", dict(write, attachments=[upload] * 4))
    assert _valid(
        "space_write",
        dict(
            write,
            text="",
            attachments=[upload],
            session=share["session"],
            revision=share["revision"],
        ),
    )
    assert not _valid("space_write", dict(write, attachments=[upload] * 5))
    for key in upload:
        missing = {name: value for name, value in upload.items() if name != key}
        assert not _valid("space_write", dict(write, attachments=[missing]))
    assert not _valid(
        "space_write", dict(write, attachments=[dict(upload, path="private")])
    )


def test_write_requires_text_without_uploads():
    write = _ROWS["space_write"]
    assert not _valid("space_write", dict(write, text=""))
    assert not _valid("space_write", dict(write, text="", attachments=[]))
    assert _valid("space_write", dict(write, attachments=[]))


def test_history_keeps_old_messages_and_indexed_attachments():
    message = _ROWS["space_message"]
    ordinary = {
        key: value for key, value in message.items() if key not in ("session", "files")
    }
    assert _valid("space_message", ordinary)
    assert _valid("space_message", dict(ordinary, file=message["files"][0]))
    assert not _valid("space_message", dict(message, files=[{"name": "x", "size": 1}]))
    assert not _valid("space_open", dict(_ROWS["space_open"], index=-1))
    assert _valid("space_open", {"space": _ROWS["space_open"]["space"], "id": 2})


def test_consent_names_one_right_and_attachment_names_none():
    share = _ROWS["space_share"]
    permission = _ROWS["space_sessions"]["sessions"][0]["permissions"][0]
    for right in ("send", "direct", "read", "interrupt", "approve"):
        assert _valid("space_share", dict(share, right=right))
        assert _valid("space_permission", dict(permission, right=right))
    assert _valid("space_share", share)
    assert _valid("space_permission", permission)
    assert not _valid("space_share", dict(share, right="all"))
    attach = dict(_ROWS["space_session_ref"], action="attach")
    assert _valid("space_share", attach)
    assert not _valid("space_share", dict(attach, right="send"))


def test_direct_request_requires_a_uuid_and_history_excludes_private_fields():
    request = _ROWS["space_session_turn"]
    assert not _valid("space_session_turn", dict(request, request="-" * 36))
    assert not _valid("space_session_turn", dict(request, text=""))
    turn = _ROWS["space_session_history"]["turns"][0]
    assert _valid("space_turn_view", dict(turn, answer="Done."))
    assert not _valid("space_turn_view", dict(turn, tools=[]))
    assert not _valid("space_turn_view", dict(turn, status="unknown"))


def test_interrupt_names_the_exact_turn():
    body = _ROWS["space_session_interrupt"]
    assert not _valid("space_session_interrupt", dict(body, turn=""))
    assert not _valid("space_session_interrupt", dict(body, reason="stop"))
    assert not _valid(
        "space_session_interrupt",
        {key: value for key, value in body.items() if key != "turn"},
    )


def test_the_disconnected_space_agent_protocol_is_gone():
    assert not any(key.startswith("space_agent_") for key in _SCHEMA["$defs"])
