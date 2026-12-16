"""The model catalog: price, billing and provider limits over the canonical schema."""

import json

import pytest
from blockether.vis import Client, Model, Session, errors
from pydantic import BaseModel
from test_client import compatible, endpoint


def report(provider, status="ok"):
    return {
        "provider_id": provider,
        "status": status,
        "fetched_at_ms": 1,
        "static": {},
        "dynamic": {"limits": []},
    }


def model(provider, name, *, is_available, pricing=None):
    return {
        "provider": provider,
        "name": name,
        "label": name.title(),
        "pricing": pricing,
        "pricing_source": "catalog" if pricing else None,
        "billing": "metered",
        "context": 200000,
        "is_reasoning_supported": True,
        "reasoning_options": ["low", "high"],
        "is_tools_supported": True,
        "is_vision_supported": False,
        "modalities": {"input": ["text"], "output": ["text"]},
        "is_available": is_available,
        "is_default": False,
        "limits": report(provider),
    }


PRICING = {
    "input": 3.0,
    "output": 15.0,
    "tiers": [{"input": 6.0, "output": 22.5, "above_tokens": 200000}],
}
CATALOG = {
    "providers": [],
    "models": [
        model("alpha", "large", is_available=True, pricing=PRICING),
        model("beta", "small", is_available=False),
    ],
}


def respond(method, path, body):
    if result := compatible(method, path, body):
        return result
    if path.startswith("/v1/models"):
        from urllib.parse import parse_qs, urlsplit

        query = parse_qs(urlsplit(path).query)
        return 200, {
            **CATALOG,
            "models": [
                row
                for row in CATALOG["models"]
                if ("provider" not in query or row["provider"] == query["provider"][0])
                and (
                    "is_available" not in query
                    or str(row["is_available"]).lower()
                    == query["is_available"][0].lower()
                )
            ],
        }
    if path.startswith("/v1/providers/alpha/limits"):
        return 200, {"report": report("alpha", "unauthenticated")}
    return 404, {"error": "missing"}


def test_models_returns_typed_catalog_with_filters():
    with endpoint(respond) as (url, _):
        with Client.gateway(url):
            models = Model.list()
            assert [(m.provider, m.name) for m in models] == [
                ("alpha", "large"),
                ("beta", "small"),
            ]
            assert all(isinstance(m, Model) for m in models)
            assert models[0].pricing["tiers"][0]["above_tokens"] == 200000
            assert models[0].reasoning_options == ("low", "high")
            assert models[0].provider_limits["provider_id"] == "alpha"
            assert Model.limits("alpha")["provider_id"] == "alpha"
            assert models[1].pricing is None
            assert [m.name for m in Model.list(provider="beta")] == ["small"]
            assert [m.name for m in Model.list(is_available=True)] == ["large"]
            assert Model.list(provider="alpha", is_available=False) == []
            assert Model.limits("alpha")["status"] == "unauthenticated"


@pytest.mark.parametrize(
    "change", [{"billing": "invented"}, {"pricing": {"input": 1.0}}]
)
def test_model_rejects_a_catalog_row_outside_the_schema(change):
    row = model("alpha", "large", is_available=True)

    def invalid(method, path, body):
        if result := compatible(method, path, body):
            return result
        return 200, {"providers": [], "models": [{**row, **change}]}

    with endpoint(invalid) as (url, _), Client.gateway(url), pytest.raises(ValueError):
        Model.list()


def session_respond(method, path, raw):
    if result := compatible(method, path, raw):
        return result
    body = json.loads(raw) if raw else {}
    route = path.split("?")[0]
    if route == "/v1/sessions" and method == "POST":
        if bool(body.get("provider")) != bool(body.get("model")):
            return 400, {"error": {"type": "invalid-request"}}
        return 201, {"id": "s1"}
    if (method, path) == ("GET", "/v1/sessions/s1?include=model"):
        return 200, {
            "model_settings": {
                "model": None,
                "default": {"provider": "alpha", "model": "large"},
            }
        }
    if method == "PATCH" and route == "/v1/sessions/s1/model":
        if any(
            value is not None and not isinstance(value, str)
            for value in (body.get("provider"), body.get("model"))
        ):
            return 400, {"error": {"type": "invalid-request"}}
        pin = (
            {"provider": body["provider"], "model": body["model"]}
            if method == "PATCH" and body.get("model")
            else None
        )
        return 200, {"model": pin, "default": {"provider": "alpha", "model": "large"}}
    if route == "/v1/sessions/s1/forks":
        return 200, {"session": {"id": "s2"}}
    return 404, {"error": "missing"}


def test_session_model_pin_and_fork():
    with endpoint(session_respond) as (url, calls):
        with Client.gateway(url):
            session = Session.create(provider="beta", model="small")
            assert session.id == "s1"
            created = next(call for call in calls if call[1] == "/v1/sessions")
            assert {"provider": "beta", "model": "small"}.items() <= json.loads(
                created[3]
            ).items()
            current = session.model()
            assert (current.provider, current.model, current.is_pinned) == (
                "alpha",
                "large",
                False,
            )
            pinned = session.select_model("beta", "small")
            assert (pinned.provider, pinned.model, pinned.is_pinned) == (
                "beta",
                "small",
                True,
            )
            assert session.reset_model().is_pinned is False
            assert session.fork().id == "s2"
            session.fork("t1")
            assert json.loads(calls[-1][3]) == {"through_turn_id": "t1"}
            assert not session.select_model("beta", None).is_pinned
            with pytest.raises(errors.GatewayError, match="invalid-request"):
                session.select_model("beta", 3)
            with pytest.raises(errors.GatewayError, match="invalid-request"):
                Session.create(model="small")


def test_session_model_keeps_not_found():
    with endpoint(session_respond) as (url, _), Client.gateway(url):
        session = Session.create()
        session._data["id"] = "missing"
        with pytest.raises(errors.GatewayError) as error:
            session.model()
        assert error.value.status == 404


class Answer(BaseModel):
    text: str


def test_session_run_waits_on_the_same_conversation():
    sent = []

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if path == "/v1/sessions/s1":
            return 200, {"id": "s1"}
        if path.endswith("/seq"):
            return 200, {"seq": 0}
        if method == "POST" and path.endswith("/turns"):
            sent.append(json.loads(body))
            return 202, {"turn_id": "t1", "status": "queued", "seq": 0}
        if path.partition("?")[0].endswith("/turns/t1"):
            return 200, {"status": "completed", "content": [], "turn_id": "t1"}
        return 404, {}

    with endpoint(respond) as (url, _), Client.gateway(url):
        session = Session.get("s1")
        assert session.run("Hello", model="small")["status"] == "completed"
        assert len(sent) == 1
        assert sent[0]["request"] == "Hello"
        assert sent[0]["model"] == "small"
        with pytest.raises(ValueError):
            session.run("Hello", response_model=Answer, max_corrections=-1)
        assert len(sent) == 1
