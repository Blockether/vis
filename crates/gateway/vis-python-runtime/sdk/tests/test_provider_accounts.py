"""Provider accounts: the SDK names an account only where the person chose one."""

from __future__ import annotations

import json

import pytest
from blockether.vis import _contracts
from sdk_paths import CONTRACT

FIXTURE = json.loads(
    (CONTRACT / "fixtures" / "provider-accounts.json").read_text(encoding="utf-8")
)
ACCOUNT = FIXTURE["row"]["accounts"][1]["account"]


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
