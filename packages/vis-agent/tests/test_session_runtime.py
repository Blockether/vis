"""Check session creation with and without a runtime ID."""

import asyncio
import json
from pathlib import Path

import pytest
from blockether.vis import AsyncClient, Client, Session, aio, errors
from blockether.vis._contracts import validate
from test_client import compatible, endpoint


@pytest.mark.parametrize("supports_selection", [False, True])
@pytest.mark.parametrize("asynchronous", [False, True])
def test_runtime_catalog_and_session_selection(supports_selection, asynchronous):
    contract = Path(__file__).parents[2] / "vis-contract/resources/vis-contract"
    samples = json.loads((contract / "fixtures/gateway-answers.json").read_text())
    catalog = samples["answers"]["GET /v1/runtimes"]
    if supports_selection:
        catalog["runtimes"].append(
            dict(
                catalog["runtimes"][0],
                id="local-runtime",
                display_name="Local runtime",
                language="example",
                tool_name="local_block",
            )
        )
    selected = "local-runtime" if supports_selection else "python"
    block = {"result": "4\n", "is_error": False}
    turn = {"status": "completed", "content": [], "turn_id": "t1"}
    row = {"id": "s1", "runtime_id": selected}

    def respond(method, path, body):
        if result := compatible(method, path, body):
            status, data = result
            if path == "/v1/capabilities" and supports_selection:
                data["session_runtime_selection"] = True
            return status, data
        if path == "/v1/runtimes":
            return 200, catalog
        if path == "/v1/sessions/s1":
            return 200, row
        if path == "/v1/sessions/s1/run":
            assert method == "POST"
            assert json.loads(body) == {"code": "emit 2 + 2"}
            return 200, block
        if path == "/v1/sessions/s1/seq":
            return 200, {"seq": 0}
        if path == "/v1/sessions/s1/turns":
            assert method == "POST"
            assert json.loads(body)["request"] == "Add two and two."
            return 202, {"turn_id": "t1", "status": "queued"}
        if path == "/v1/sessions/s1/turns/t1":
            return 200, turn
        assert path == "/v1/sessions"
        if method == "GET":
            return 200, {"sessions": [row]}
        assert method == "POST"
        assert json.loads(body) == {"runtime_id": selected}
        return 201, row

    async def check_async(url):
        async with AsyncClient.gateway(url) as client:
            assert await client.routes.get_runtimes() == catalog
            assert await aio.Session.list_runtimes() == catalog["runtimes"]
            if not supports_selection:
                with pytest.raises(errors.NotSupported, match="runtime selection"):
                    await aio.Session.create(runtime_id="other")
            created = await aio.Session.create(runtime_id=selected)
            assert created.runtime_id == selected
            assert (await created.read()).runtime_id == selected
            assert (await aio.Session.list())["sessions"][0].runtime_id == selected
            if supports_selection:
                assert (
                    await client.routes.post_session_run(
                        created.id, body={"code": "emit 2 + 2"}
                    )
                    == block
                )
                assert (await created.run("Add two and two."))["status"] == "completed"

    with endpoint(respond) as (url, calls):
        assert validate("gateway", "runtime_list", catalog) == catalog
        if asynchronous:
            asyncio.run(check_async(url))
        else:
            with Client.gateway(url) as client:
                assert client.routes.get_runtimes() == catalog
                assert Session.list_runtimes() == catalog["runtimes"]
                if not supports_selection:
                    with pytest.raises(errors.NotSupported, match="runtime selection"):
                        Session.create(runtime_id="other")
                created = Session.create(runtime_id=selected)
                assert created.runtime_id == selected
                assert created.read().runtime_id == selected
                assert Session.list()["sessions"][0].runtime_id == selected
                if supports_selection:
                    assert (
                        client.routes.post_session_run(
                            created.id, body={"code": "emit 2 + 2"}
                        )
                        == block
                    )
                    assert created.run("Add two and two.")["status"] == "completed"
        requests = [(method, path) for method, path, _, _ in calls]
        create = ("POST", "/v1/sessions")
        assert requests.count(create) == 1
        if supports_selection:
            assert requests[requests.index(create) - 1] == ("GET", "/v1/capabilities")
            assert validate("gateway", "session_block", block) == block


@pytest.mark.parametrize("asynchronous", [False, True])
def test_create_uses_configured_runtime_when_omitted(asynchronous):
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        assert (method, path) == ("POST", "/v1/sessions")
        assert validate("gateway", "session_create_request", json.loads(body)) == {}
        return 201, {"id": "s1", "runtime_id": "local-runtime"}

    async def check_async(url):
        async with AsyncClient.gateway(url):
            assert (await aio.Session.create()).runtime_id == "local-runtime"

    with endpoint(respond) as (url, _):
        if asynchronous:
            asyncio.run(check_async(url))
        else:
            with Client.gateway(url):
                assert Session.create().runtime_id == "local-runtime"
