"""Session.history returns the read_session index; text handles read whole."""

import inspect
import json
from urllib.parse import parse_qs, urlsplit

import pytest
from blockether.vis import Client, Session, errors, testing
from test_client import compatible, endpoint

SID = "6fccb4a2-bf20-448c-ac4f-9d170983c0f3"
REF = "t:1:answer"
ANSWER = "a" * 1500 + "END"


def index():
    return {
        "session": {"id": SID, "title": "Fix", "turn_count": 1},
        "turns": [
            {
                "position": 1,
                "id": "t1",
                "answer": {
                    "$text": {"ref": REF, "chars": len(ANSWER), "preview": ANSWER[:160]}
                },
                "iterations": [],
            }
        ],
    }


def gateway(requests):
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        url = urlsplit(path)
        query = parse_qs(url.query)
        if url.path.endswith("/history/text"):
            requests.append((url.path, query))
            start = int(query["from"][0])
            end = start + 1000
            return 200, {
                "text": ANSWER[start:end],
                "next": end if end < len(ANSWER) else None,
            }
        if url.path.endswith("/history"):
            requests.append((url.path, query))
            return 200, index()
        return 200, {"id": SID}

    return respond


def test_history_reads_the_index_and_whole_texts():
    requests = []
    with endpoint(gateway(requests)) as (url, _), Client.gateway(url):
        session = Session.get(SID)
        found = session.history(turn=1)
        assert found.turns[0].answer.chars == len(ANSWER)
        assert found["turns"][0]["position"] == 1
        assert found.turns[0].answer.read() == ANSWER
        session.history(from_turn=1, to_turn=2, search="typo")
    route = f"/v1/sessions/{SID}/history"
    assert requests[0] == (route, {"turn": ["1"]})
    assert [r[1]["from"] for r in requests[1:-1]] == [["0"], ["1000"]]
    assert all(r[0] == f"{route}/text" and r[1]["ref"] == [REF] for r in requests[1:-1])
    assert requests[-1] == (
        route,
        {"from_turn": ["1"], "to_turn": ["2"], "search": ["typo"]},
    )


def test_search_matches_are_a_list_with_a_numeric_count():
    from blockether.vis._entities import history

    raw = {"matches": [{"position": 1}], "count": 1}
    found = history.convert(raw, None, None, "sync")
    assert isinstance(found, list)
    assert found == raw["matches"]
    assert found.count == raw["count"]
    assert json.dumps(found) == json.dumps(raw["matches"])


def test_a_summary_turn_points_to_its_blocks():
    from blockether.vis._entities import history

    found = history.convert(
        {"session": {"id": SID}, "turns": [{"position": 1}]}, None, None, "sync"
    )
    with pytest.raises(AttributeError, match=r"history\(turn=N\)"):
        _ = found.turns[0].iterations


def test_history_takes_no_old_views():
    params = set(inspect.signature(Session.history).parameters) - {"self"}
    assert params == {"turn", "from_turn", "to_turn", "search"}


def test_refuses_outside_a_vis_session():
    with testing.LocalBackend().bind(), pytest.raises(errors.NoSession):
        Session.current().history()


@pytest.mark.parametrize("status", [404, 400])
def test_refuses_what_the_gateway_route_refuses(status):
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if urlsplit(path).path.endswith("/history"):
            return status, {
                "error": {"code": "bad-selector", "message": "Unknown selector"}
            }
        return 200, {"id": "S"}

    with endpoint(respond) as (url, _), Client.gateway(url):
        session = Session.get("S")
        with pytest.raises(errors.GatewayError) as refused:
            session.history()
    assert refused.value.status == status
