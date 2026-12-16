"""Check call provenance across nested runtime exchanges."""

import asyncio
from contextvars import copy_context

import pytest
from blockether import vis
from blockether.vis import errors
from blockether.vis._backend._extension_services import ServiceBackend
from blockether.vis._backend._runtime_extension_calls import Cancelled, service_reply


def test_nested_exchange_restores_the_parent_scope():
    backend = ServiceBackend()
    sent = []

    def exchange(call, service, _payload):
        sent.append((call, service))
        return call

    async def outer():
        with backend.activate("demo", {"call": "outer"}, exchange):
            parent = copy_context()
            frames = iter([{"op": "call", "id": 2}, {"id": 1, "value": "done"}])

            def child(frame):
                assert frame["id"] == 2
                with backend.activate("demo", {"call": "inner"}, exchange):
                    with pytest.raises(errors.NoCall):
                        parent.run(vis.state.get, "name")
                    assert vis.state.get("name") == "inner"

            assert (
                service_reply(
                    1, lambda: next(frames), None, child, ["outer"], ValueError
                )
                == "done"
            )
            assert vis.state.get("name") == "outer"

    asyncio.run(outer())
    assert sent == [("inner", "state-get"), ("outer", "state-get")]


def test_cancel_matches_an_active_call_and_not_a_service_id():
    sent = []
    frames = iter(
        [
            {"id": 1, "op": "cancel", "call": "old"},
            {"id": 2, "op": "cancel", "call": "outer"},
        ]
    )
    with pytest.raises(Cancelled) as error:
        service_reply(
            1, lambda: next(frames), sent.append, None, ["outer", "inner"], ValueError
        )
    assert error.value.call == "outer"
    assert sent == [{"id": 1, "value": None}, {"id": 2, "value": None}]
