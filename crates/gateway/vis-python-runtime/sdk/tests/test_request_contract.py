"""The requests of the SDK have the shape that the gateway contract declares."""

import asyncio
import json

import pytest
from blockether.vis import AsyncClient, Client, Session, Space, aio
from contract_requests import request_errors
from test_client import endpoint

_SPACE = {"id": "G1", "name": "Release", "archived_at": None}
_DELETED = {
    "space_id": "G1",
    "scattered_session_ids": [],
    "deleted_session_ids": [],
    "session_count": 0,
}


@pytest.mark.parametrize(
    ("options", "word"),
    [
        ({}, "detach"),
        ({"delete_sessions": False}, "detach"),
        ({"delete_sessions": True}, "delete"),
    ],
)
@pytest.mark.parametrize("asynchronous", [False, True])
def test_a_deleted_space_says_what_happens_to_its_sessions(asynchronous, options, word):
    def respond(method, path, body):
        return 200, {"spaces": [_SPACE]} if method == "GET" else _DELETED

    async def delete(url):
        async with AsyncClient.gateway(url):
            space = await aio.Space.ensure("Release")
            await space.delete(**options)

    with endpoint(respond, handshake=True) as (url, calls):
        if asynchronous:
            asyncio.run(delete(url))
        else:
            with Client.gateway(url) as client, client.bind():
                Space.ensure("Release").delete(**options)
    method, path, _, body = calls[-1]
    assert (method, path) == ("DELETE", f"/v1/spaces/G1?sessions={word}")
    assert request_errors(method, path, body) == []


@pytest.mark.parametrize(
    ("options", "sent"),
    [({}, {}), ({"idempotency_key": "message-1"}, {"idempotency_key": "message-1"})],
)
@pytest.mark.parametrize("asynchronous", [False, True])
def test_cancel_needs_no_key(asynchronous, options, sent):
    answer = {"turn_id": "t1", "is_accepted": True, "status": "cancelling"}

    def respond(method, path, body):
        return 202, answer

    async def cancel(url):
        async with AsyncClient.gateway(url) as client:
            async with client.bind(session="s1"):
                session = await aio.Session.current()
                await session.cancel(**options)

    with endpoint(respond, handshake=True) as (url, calls):
        if asynchronous:
            asyncio.run(cancel(url))
        else:
            with Client.gateway(url) as client, client.bind(session="s1"):
                Session.current().cancel(**options)
    method, path, _, body = calls[-1]
    assert (method, path) == ("POST", "/v1/sessions/s1/cancel-current")
    assert json.loads(body) == sent
    assert request_errors(method, path, body) == []
