"""Check migration diagnostics against the v0.7 release."""

from pathlib import Path
from runpy import run_path

CHECKER = run_path(str(Path(__file__).resolve().parents[3] / "bin/check-sdk"))


def test_legacy_check_reports_unmapped_engine_export_and_stale_rows():
    failures = set(
        CHECKER["legacy_checks"](
            {
                "legacy": {
                    "engine.Agent": {"to": "Agent"},
                    "engine.Session": {"to": "Session.nonexistent_method"},
                    "engine.NonexistentExport": {"to": "Agent"},
                }
            }
        )
    )
    assert not any(name == "engine.Agent" for name, _ in failures)
    for name in ("engine.GatewayClient", "LiveView.batch"):
        assert any(
            export == name and "has no row" in reason for export, reason in failures
        )
    assert any(
        name == "engine.Session" and "not public" in reason for name, reason in failures
    )
    assert ("engine.NonexistentExport", "legacy row names no v0.7 name") in failures


def test_first_party_catalog_matches_the_publish_workflow():
    """The sibling gate and the publisher name the same repositories."""
    workflow = (
        Path(__file__).resolve().parents[3] / ".github/workflows/extension-publish.yml"
    ).read_text(encoding="utf-8")
    heredoc = workflow.split("<<'FIRST_PARTY'", 1)[1].split("FIRST_PARTY", 1)[0]
    published = {
        line.split()[0].rsplit("/", 1)[-1]
        for line in heredoc.splitlines()
        if line.strip()
    }
    gated = {Path(name).name for name in CHECKER["SIBLINGS"]}
    assert gated == published
