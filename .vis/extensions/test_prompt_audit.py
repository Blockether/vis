"""Tests for prompt_audit — a fake prompt route and the real loopback server."""

import importlib.util
import json
import os
import urllib.request

import pytest

_MODULE_PATH = os.path.join(os.path.dirname(os.path.abspath(__file__)), "prompt_audit.py")
_spec = importlib.util.spec_from_file_location("prompt_audit", _MODULE_PATH)
audit = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(audit)


def raw(runtime="python", audience="leader", interactive=True, core="Core rules.", extra=True, common=False):
    """One answer of GET /v1/sessions/:sid/prompt."""
    parts = [{"owner": f"runtime:{runtime}", "label": "Vis core system prompt", "content": core}]
    if common:
        parts[0]["label"] = "Runtime rules"
        parts.insert(0, {"owner": "vis", "label": "Common rules", "content": "Shared rules."})
    if extra and audience == "leader":
        parts.append({"owner": "extension:demo", "label": "Extension: demo (leader)", "content": "Lead.", "audience": "leader"})
    for p in parts:
        p.update(chars=len(p["content"]), lines=1, tokens=len(p["content"]) // 2, digest=str(abs(hash(p["content"])) % 10**16).zfill(16), id="x")
    return {
        "runtime": {"id": runtime, "display_name": runtime.title(), "tool_name": "py3"},
        "runtimes": ["python", "babashka"],
        "audience": audience,
        "interactive": interactive,
        "messages": [{"tag": "system-prompt", "role": "system", "parts": parts, "chars": 1, "lines": 1, "tokens": 1, "digest": "0" * 16}],
        "chars": 10, "lines": 1, "tokens": 5, "digest": "1" * 16,
    }


@pytest.fixture
def home(tmp_path, monkeypatch):
    """A blank audit folder and a prompt route that answers `raw`."""
    monkeypatch.setattr(audit, "_home", lambda: tmp_path)
    core = {"text": "Core rules."}
    monkeypatch.setattr(audit, "_raw_prompt", lambda r, a, i: raw(r or "python", a or "leader", True if i is None else i, core["text"]))
    monkeypatch.setattr(audit, "_SERVER", None)
    return core


def test_snapshots_cover_each_runtime_and_role(home):
    snaps = audit.PromptAudit().snapshots()
    assert [s.variant for s in snaps] == [
        "python/leader/interactive", "python/subagent/interactive",
        "babashka/leader/interactive", "babashka/subagent/interactive",
    ]
    assert snaps[0].by_owner() == {"runtime:python": 5, "extension:demo": 2}
    assert {p.status for s in snaps for p in s.parts} == {"new"}


def test_accept_then_drift_names_the_changed_part(home):
    pa = audit.PromptAudit()
    pa.accept("first audit")
    assert all(d.is_clean for d in pa.drift())
    home["text"] = "Core rules, longer."
    drift = pa.drift()[0]
    assert drift.changed == ("runtime:python | Vis core system prompt",)
    assert pa.snapshot().parts[0].status == "changed"


def test_old_baseline_with_new_vis_rules(home, monkeypatch):
    audit.PromptAudit().accept("Before the split")
    monkeypatch.setattr(audit, "_raw_prompt", lambda r, a, i: raw(r or "python", a or "leader", common=True))
    variant = audit._state_payload()["variants"][0]
    assert variant["baseline_at"] is not None
    assert variant["by_owner"] == {"vis": 6, "runtime:python": 5, "extension:demo": 2}
    common = variant["parts"][0]
    assert (common["key"], common["status"]) == ("vis | Common rules", "new")
    assert variant["parts"][-1]["status"] == "same"


def test_decision_goes_stale_when_its_text_changes_and_resolve_closes_it(home):
    pa = audit.PromptAudit()
    d = pa.decide("runtime:python | Vis core system prompt", "rewrite", " shorter ")
    assert (d.verdict, d.note, d.by) == ("rewrite", "shorter", "agent")
    assert not pa.decisions()[0].stale
    home["text"] = "Other."
    assert pa.decisions()[0].stale
    pa.resolve(d.id, "done in abc1234")
    assert pa.decisions() == ()
    assert pa.decisions(open_only=False)[0].resolved == "done in abc1234"
    for unknown in ("maybe", "cut"):
        with pytest.raises(ValueError):
            pa.decide("runtime:python | Vis core system prompt", unknown)


def test_page_reads_state_and_writes_a_human_decision(home):
    page = audit.PromptAudit().open()
    base, token = page.url.split("/?t=")

    def call(path, body=None, tok=token):
        req = urllib.request.Request(base + path, data=None if body is None else json.dumps(body).encode(),
                                     headers={"X-Audit-Token": tok, "Content-Type": "application/json"})
        with urllib.request.urlopen(req, timeout=5) as r:
            return r.status, r.read()

    status, html = call("/")
    assert status == 200 and b"Prompt audit" in html
    state = json.loads(call("/api/state")[1])
    assert len(state["variants"]) == 4 and state["decisions"] == []
    call("/api/decision", {"variant": "babashka/leader/interactive", "key": "extension:demo | Extension: demo (leader)",
                           "verdict": "rewrite", "note": "not for bb"})
    (row,) = audit.PromptAudit().decisions()
    assert (row.by, row.verdict, row.variant) == ("human", "rewrite", "babashka/leader/interactive")
    with pytest.raises(urllib.error.HTTPError) as refused:
        call("/api/state", tok="wrong")
    assert refused.value.code == 403
    assert audit._ctx() == {"prompt_audit": {"open_decisions": 1, "read": "prompt_audit.requests()"}}
    audit._SERVER.httpd.shutdown()


def test_request_carries_its_part_until_the_change_is_applied(home):
    pa = audit.PromptAudit()
    asked = pa.decide("extension:demo | Extension: demo (leader)", "rewrite", "say it in one word", "babashka/leader/interactive")
    (request,) = pa.requests()
    assert (request.id, request.owner, request.label) == (asked.id, "extension:demo", "Extension: demo (leader)")
    assert (request.variant, request.note, request.content, request.stale) == (
        "babashka/leader/interactive", "say it in one word", "Lead.", False)
    core = pa.decide("runtime:python | Vis core system prompt", "rewrite", "shorter")
    home["text"] = "Core."
    assert [r.stale for r in pa.requests()] == [False, True]
    pa.resolve(asked.id, "done in abc1234")
    assert [r.id for r in pa.requests()] == [core.id]
