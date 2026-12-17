"""Exercise the runtime catalog cache through both HTTP clients."""

import asyncio
import json
from types import SimpleNamespace

import pytest
from blockether.vis import AsyncClient, Client, Session, aio
from blockether.vis._backend import gateway
from sdk_paths import CONTRACT
from test_client import endpoint


@pytest.fixture
def catalog():
    answers = json.loads((CONTRACT / "fixtures/gateway-answers.json").read_text())
    return answers["answers"]["GET /v1/runtimes"]


@pytest.mark.parametrize("asynchronous", [False, True])
def test_catalog_revalidates_and_clears(monkeypatch, catalog, asynchronous):
    now = 0
    monkeypatch.setattr(gateway, "time", SimpleNamespace(monotonic=lambda: now))
    headers = {"ETag": '"one"', "Cache-Control": "private, max-age=60, must-revalidate"}

    def respond(method, path, body):
        assert (method, path) == ("GET", "/v1/runtimes")
        if calls[-1][2].get("If-None-Match"):
            return 304, b"", "application/json", headers
        return 200, catalog, "application/json", headers

    async def exercise(client, read):
        nonlocal now
        (await read())[0]["id"] = "edited"
        assert await read() == catalog["runtimes"]
        assert len(calls) == 1
        now += 1
        assert await read() == catalog["runtimes"]
        assert calls[-1][2]["If-None-Match"] == '"one"'
        assert await read() == catalog["runtimes"]
        assert len(calls) == 2
        client.clear_runtime_cache()
        assert await read() == catalog["runtimes"]
        assert len(calls) == 3
        assert "If-None-Match" not in calls[-1][2]

    async def check_async(url):
        async with AsyncClient.gateway(url) as client:
            await exercise(client, aio.Session.list_runtimes)

    async def sync_read():
        return Session.list_runtimes()

    with endpoint(respond, handshake=True) as (url, calls):
        if asynchronous:
            asyncio.run(check_async(url))
        else:
            with Client.gateway(url) as client:
                asyncio.run(exercise(client, sync_read))


@pytest.mark.parametrize(
    ("policy", "validator"),
    [
        ("private, max-age=1, no-store", None),
        ("private, max-age=1, no-cache", '"one"'),
        ("private, max-age=0", '"one"'),
        ("", '"one"'),
    ],
)
def test_catalog_respects_http_policy(catalog, policy, validator):
    def respond(method, path, body):
        headers = {"ETag": '"one"', "Cache-Control": policy}
        return 200, catalog, "application/json", headers

    with endpoint(respond, handshake=True) as (url, calls), Client.gateway(url):
        assert Session.list_runtimes() == catalog["runtimes"]
        catalog["runtimes"][0]["display_name"] = "Changed"
        assert Session.list_runtimes() == catalog["runtimes"]
        assert len(calls) == 2
        assert calls[-1][2].get("If-None-Match") == validator


def test_catalog_is_private_to_one_client(catalog):
    def respond(method, path, body):
        headers = {"ETag": '"one"', "Cache-Control": "private, max-age=1"}
        return 200, catalog, "application/json", headers

    with endpoint(respond, handshake=True) as (url, calls):
        for token in ("alice", "bob", "alice"):
            catalog["runtimes"][0]["display_name"] = token
            with Client.gateway(url, token=token):
                assert Session.list_runtimes() == catalog["runtimes"]
                assert "If-None-Match" not in calls[-1][2]
        assert len(calls) == 3
