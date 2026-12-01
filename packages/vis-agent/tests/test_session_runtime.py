"""Runtime selection is explicit and requires gateway support."""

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
    selected = "other" if supports_selection else "python"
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
        requests = [(method, path) for method, path, _, _ in calls]
        create = ("POST", "/v1/sessions")
        assert requests.count(create) == 1
        if supports_selection:
            assert requests[requests.index(create) - 1] == ("GET", "/v1/capabilities")
