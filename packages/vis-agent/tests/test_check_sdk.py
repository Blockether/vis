"""Check migration diagnostics against the v0.7 release."""

from pathlib import Path
from runpy import run_path

CHECKER = run_path(str(Path(__file__).resolve().parents[3] / "bin/check-sdk"))


def test_legacy_map_covers_the_release_and_uses_public_destinations():
    failures = CHECKER["check"]((11,))
    assert not failures, failures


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
