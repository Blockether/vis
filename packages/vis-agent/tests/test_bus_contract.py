"""Run the shared event delivery cases outside Vis."""

import asyncio
import json
from pathlib import Path

from blockether.vis import aio, events
from blockether.vis.testing import LocalBackend

_TABLE = json.loads(
    (
        Path(__file__).parents[3]
        / "packages/vis-contract/resources/vis-contract/fixtures/bus-delivery.json"
    ).read_text(encoding="utf-8")
)


def test_event_delivery_matches_the_engine_fixture():
    source = {}
    exec("\n".join(_TABLE["runner"]), source)
    expected = {case["name"]: case["expect"] for case in _TABLE["cases"]}

    with (
        LocalBackend() as backend,
        backend.bind(session_id="bus-contract"),
    ):
        got = asyncio.run(source["run"](aio.events, events.publish))

    assert got == expected
