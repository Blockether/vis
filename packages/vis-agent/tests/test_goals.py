"""Explicit goals reuse the existing turn boundary, never a second goal API."""

import json
from contextlib import contextmanager

import pytest
from blockether.vis import Client, Session
from test_client import compatible, endpoint


@pytest.mark.parametrize("budget", [None, 40])
def test_goal_uses_slash_turn(budget):
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions/s1":
            return 200, {"id": "s1"}
        if path.endswith("/seq"):
            return 200, {"seq": 3}
        if path.endswith("/turns"):
            payload = json.loads(body)
            prefix = "/goal -- " if budget is None else f"/goal --budget {budget} -- "
            assert payload["request"] == prefix + '--pause "quoted"\nsecond line'
            assert payload["idempotency_key"] == "goal-request"
            return 202, {"turn_id": "goal-turn", "status": "queued"}
        return 404, {}

    with endpoint(respond) as (url, calls), Client.gateway(url):
        session = Session.get("s1")
        turn = session.goal(
            '  --pause "quoted"\nsecond line  ',
            iteration_budget=budget,
            idempotency_key="goal-request",
        )
        assert turn.id == "goal-turn"
        assert not hasattr(session, "get_goal")
        assert not hasattr(session, "update_goal")
        assert not any("/goals" in call[1] for call in calls)


@contextmanager
def validation_session():
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if method == "GET" and path == "/v1/sessions/s1":
            return 200, {"id": "s1"}
        return 404, {}

    with endpoint(respond) as (url, calls), Client.gateway(url):
        session = Session.get("s1")
        count = len(calls)
        yield session
        assert len(calls) == count


@pytest.mark.parametrize(
    "objective,budget",
    [
        ("", None),
        (" ", None),
        ("x" * 44001, None),
        (None, None),
        ("work", 0),
        ("work", -1),
        ("work", True),
        ("work", 1.5),
        ("work", 2**63),
    ],
)
def test_goal_validation_happens_before_network(objective, budget):
    with validation_session() as session:
        with pytest.raises(ValueError):
            session.goal(objective, iteration_budget=budget)


def test_removed_token_budget_is_not_silently_forwarded_as_a_turn_option():
    with validation_session() as session:
        with pytest.raises(TypeError, match="token_budget"):
            session.goal("work", token_budget=100000)


@pytest.mark.parametrize(
    "goal",
    [
        None,
        {
            "version": 1,
            "id": "goal-fixture",
            "objective": "Verify canonical session data",
            "status": "paused",
            "iteration_budget": 30,
            "iterations_used": 12,
            "tokens_used": 12400,
            "time_used_ms": 32000,
            "revision": 3,
            "created_at": 1,
            "updated_at": 2,
        },
    ],
)
def test_goal_is_part_of_session_data(goal):
    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if method == "GET" and path == "/v1/sessions/s1":
            return 200, {"id": "s1", "goal": goal}
        if method == "GET" and path == "/v1/sessions":
            return 200, {"sessions": [{"id": "s1", "goal": goal}]}
        return 404, {}

    with endpoint(respond) as (url, calls), Client.gateway(url):
        assert Session.get("s1").read().goal_state == goal
        assert Session.list()["sessions"][0].read().goal_state == goal
        assert not any("/goals" in call[1] for call in calls)
