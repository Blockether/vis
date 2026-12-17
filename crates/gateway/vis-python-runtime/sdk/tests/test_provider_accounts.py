"""Provider accounts: the SDK names an account only where the person chose one."""

from __future__ import annotations

import json

import pytest
from blockether.vis import Client, _contracts
from sdk_paths import CONTRACT
from test_client import compatible, endpoint

FIXTURE = json.loads(
    (CONTRACT / "fixtures" / "provider-accounts.json").read_text(encoding="utf-8")
)
ACCOUNT = FIXTURE["row"]["accounts"][1]["account"]
BASE = "/v1/providers/openai-codex/accounts/" + ACCOUNT


def test_fixture_rows_follow_the_contract():
    for account in FIXTURE["row"]["accounts"]:
        assert _contracts.problems("gateway", "provider_account", account) == []
    fleet = {"providers": [FIXTURE["row"]]}
    assert _contracts.problems("gateway", "router_fleet", fleet) == []
    assert _contracts.problems("gateway", "provider_account_add", FIXTURE["add"]) == []


@pytest.mark.parametrize("label", ["", " ", "a/b", "a@b"])
def test_a_label_never_holds_a_pin_separator(label):
    assert _contracts.problems("gateway", "provider_account_add", {"label": label})


def test_a_route_and_a_pin_may_name_an_account():
    route = {"provider": "openai-codex", "model": "gpt-5", "account": ACCOUNT}
    value = {"mode": "custom", "preset": "balanced", "custom": [route]}
    assert _contracts.problems("gateway", "models_value", value) == []
    assert _contracts.problems("gateway", "session_model_pair", route) == []
    write = {"provider": "openai-codex", "model": "gpt-5", "account": ACCOUNT}
    assert _contracts.problems("gateway", "session_model_write", write) == []


@pytest.mark.parametrize(
    "name,args,method,path",
    [
        ("post_provider_accounts", (), "POST", "/v1/providers/openai-codex/accounts"),
        ("post_provider_account_auth_start", (ACCOUNT,), "POST", BASE + "/auth/start"),
        ("post_provider_account_auth_poll", (ACCOUNT,), "POST", BASE + "/auth/poll"),
        (
            "post_provider_account_auth_complete",
            (ACCOUNT,),
            "POST",
            BASE + "/auth/complete",
        ),
        (
            "post_provider_account_auth_cancel",
            (ACCOUNT,),
            "POST",
            BASE + "/auth/cancel",
        ),
        ("post_provider_account_logout", (ACCOUNT,), "POST", BASE + "/logout"),
        ("get_provider_account_limits", (ACCOUNT,), "GET", BASE + "/limits"),
        ("get_provider_account_status", (ACCOUNT,), "GET", BASE + "/status"),
    ],
)
def test_account_routes_send_the_named_account(name, args, method, path):
    seen = []

    def respond(verb, target, body):
        if result := compatible(verb, target, body):
            return result
        seen.append((verb, target))
        return 200, {"status": "ok"}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        getattr(client.routes, name)("openai-codex", *args)
    assert seen == [(method, path)]
