"""`vis.sessions.inspect` and `vis.sessions.list` use the canonical host session reads."""

from __future__ import annotations

import blockether.vis.extension as vis
import pytest
from blockether.vis import _outside


def test_answers_the_host_read_as_one_string_keyed_dict(monkeypatch):
    targets = []
    data = {
        "session": {"id": "6fccb4a2-bf20-448c-ac4f-9d170983c0f3"},
        "transcript": {"turns": [{"position": 1, "user_request": "Fix the typo."}]},
    }

    def read_session(target):
        targets.append(target)
        return data

    monkeypatch.setattr(vis._host, "read_session", read_session)
    assert vis.sessions.inspect() == data
    assert vis.sessions.inspect("vis_session_id#6fccb4a2") == data
    vis.sessions.inspect(
        view="blocks", turn=2, iteration=4, block=1, offset=2, limit=3, search="typo"
    )
    assert [options["target"] for options in targets[:2]] == [
        None,
        "vis_session_id#6fccb4a2",
    ]
    assert targets[2] == {
        "target": None,
        "view": "blocks",
        "turn": 2,
        "iteration": 4,
        "block": 1,
        "offset": 2,
        "limit": 3,
        "search": "typo",
    }


@pytest.mark.parametrize(
    "call, message",
    [
        (vis.sessions.inspect, "vis.sessions.inspect needs a bound Vis session"),
    ],
)
def test_refuses_outside_a_vis_session(call, message):
    with pytest.raises(_outside.Refused, match=message):
        call()
