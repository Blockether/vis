"""Both clients share the generated command and the gateway's plugin registry."""

import asyncio
import json

from blockether.vis import AsyncClient, Client
from blockether.vis._types_generated import PluginCommand, PluginSnapshot
from test_client import endpoint


def test_owner_can_disable_and_route_a_tool_to_one_session():
    def respond(method: str, path: str, body: bytes):
        assert (method, path) == ("POST", "/v1/plugins/actions/run")
        command: PluginCommand = json.loads(body)
        response: PluginSnapshot = {"installed": True, "state": None}
        if command["operation"] == "worker":
            response["result"] = command["sid"]
        if command["operation"] == "permissions":
            assert command["grants"] == ["submit"]
        return 200, response

    async def call(url: str):
        async with AsyncClient.gateway(url) as client:
            return await client.routes.post_plugins_run(
                body={
                    "id": "counter",
                    "digest": "live",
                    "operation": "worker",
                    "sid": "first",
                    "action": {"kind": "read"},
                }
            )

    with endpoint(respond, handshake=True) as (url, calls):
        assert asyncio.run(call(url))["result"] == "first"
        with Client.gateway(url) as client:
            client.routes.post_plugins_run(
                body={
                    "id": "counter",
                    "digest": "live",
                    "operation": "permissions",
                    "grants": ["submit"],
                }
            )
            reply = client.routes.post_plugins_run(
                body={"id": "counter", "digest": "live", "operation": "disable"}
            )
        assert reply == {"installed": True, "state": None}
        assert [json.loads(body)["operation"] for _, _, _, body in calls] == [
            "worker",
            "permissions",
            "disable",
        ]
