"""A goal starts with a turn. A pause and a clear need no turn."""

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
        if path.endswith("/turns"):
            payload = json.loads(body)
            prefix = "/goal -- " if budget is None else f"/goal --budget {budget} -- "
            assert payload["request"] == prefix + '--pause "quoted"\nsecond line'
            assert payload["idempotency_key"] == "goal-request"
            return 202, {"turn_id": "goal-turn", "status": "queued", "seq": 3}
        return 404, {}

    with endpoint(respond) as (url, calls), Client.gateway(url):
        session = Session.get("s1")
        turn = session.goal(
            '  --pause "quoted"\nsecond line  ',
            iteration_budget=budget,
            idempotency_key="goal-request",
        )
        assert (turn.id, turn.cursor) == ("goal-turn", 3)


def test_control_and_list_goals_without_a_turn():
    old, goal = {"id": "one", "status": "complete"}, {"id": "two", "status": "cleared"}

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions/s1":
            return 200, {"id": "s1"}
        if (method, path) == ("POST", "/v1/sessions/s1/goal"):
            assert json.loads(body) == {"action": "clear"}
            return 200, goal
        if (method, path) == ("GET", "/v1/sessions/s1/goals"):
            return 200, {"goals": [old, goal]}
        return 404, {}

    with endpoint(respond) as (url, _), Client.gateway(url):
        session = Session.get("s1")
        assert session.control_goal("clear") == goal
        assert session.goals() == [old, goal]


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
