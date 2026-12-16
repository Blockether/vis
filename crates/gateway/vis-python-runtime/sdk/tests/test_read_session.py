"""Session inspection preserves the gateway record and request options."""

from urllib.parse import parse_qs, urlsplit

import pytest
from blockether.vis import Client, Session, errors, testing
from test_client import compatible, endpoint


def test_answers_the_host_read_as_one_string_keyed_dict():
    requests = []
    data = {
        "session": {"id": "6fccb4a2-bf20-448c-ac4f-9d170983c0f3"},
        "transcript": {"turns": [{"position": 1, "user_request": "Fix the typo."}]},
    }

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        url = urlsplit(path)
        if url.path.endswith("/inspect"):
            requests.append((url.path, parse_qs(url.query)))
            return 200, data
        return 200, {"id": data["session"]["id"]}

    with endpoint(respond) as (url, _), Client.gateway(url):
        session = Session.get(data["session"]["id"])
        assert session.inspect() == data
        session.inspect(
            view="blocks",
            turn=2,
            iteration=4,
            block=1,
            offset=2,
            limit=3,
            search="typo",
        )
        session.inspect(view="logs", log="shell-1.log", offset=10, limit=20)
    route = f"/v1/sessions/{data['session']['id']}/inspect"
    assert requests == [
        (route, {"view": ["index"]}),
        (
            route,
            {
                "view": ["blocks"],
                "turn": ["2"],
                "iteration": ["4"],
                "block": ["1"],
                "offset": ["2"],
                "limit": ["3"],
                "search": ["typo"],
            },
        ),
        (
            route,
            {
                "view": ["logs"],
                "log": ["shell-1.log"],
                "offset": ["10"],
                "limit": ["20"],
            },
        ),
    ]


def test_refuses_outside_a_vis_session():
    with testing.LocalBackend().bind(), pytest.raises(errors.NoSession):
        Session.current().inspect()


@pytest.mark.parametrize("status", [404, 400])
def test_refuses_what_the_gateway_route_refuses(status):
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if urlsplit(path).path.endswith("/inspect"):
            return status, {
                "error": {"code": "bad-selector", "message": "Unknown selector"}
            }
        return 200, {"id": "S"}

    with endpoint(respond) as (url, _), Client.gateway(url):
        session = Session.get("S")
        with pytest.raises(errors.GatewayError) as refused:
            session.inspect()
    assert refused.value.status == status
