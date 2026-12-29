"""Check call provenance across nested runtime exchanges."""

import asyncio
from contextvars import copy_context

import pytest
from blockether import vis
from blockether.vis import errors
from blockether.vis._backend._extension_services import ServiceBackend
from blockether.vis._backend._runtime_extension_calls import nested_call
from sdk_fixture import both


def test_nested_exchange_restores_the_parent_scope():
    backend = ServiceBackend()
    sent = []

    def exchange(call, service, _payload):
        sent.append((call, service))
        return call

    async def outer():
        with backend.activate("demo", {"call": "outer"}, *both(exchange)):
            parent = copy_context()

            def child(frame):
                assert frame["id"] == 2
                with backend.activate("demo", {"call": "inner"}, *both(exchange)):
                    with pytest.raises(errors.NoCall):
                        parent.run(vis.state.get, "name")
                    assert vis.state.get("name") == "inner"

            nested_call(child, {"op": "call", "id": 2})
            assert vis.state.get("name") == "outer"

    asyncio.run(outer())
    assert sent == [("inner", "state-get"), ("outer", "state-get")]
