"""Bundled tools own their Activity presentation without making external calls."""

import importlib.util
import re
from pathlib import Path

import pytest
from blockether.vis import activity, contracts


def _load_extension(monkeypatch, filename):
    spec = importlib.util.spec_from_file_location(
        f"activity_fixture_{filename}", Path(__file__).with_name(f"{filename}.py")
    )
    module = importlib.util.module_from_spec(spec)
    import sys

    monkeypatch.setitem(sys.modules, spec.name, module)
    spec.loader.exec_module(module)
    return module


@pytest.mark.parametrize("filename", ["gh", "uplink"])
def test_every_bundled_tool_declares_a_bounded_natural_language_activity(
    monkeypatch, filename
):
    module = _load_extension(monkeypatch, filename)
    (group,) = module.ext.to_declaration()["groups"]
    exported = group["methods"]
    assert exported
    if filename == "gh":
        samples = {
            "login": module.Account("github.com", True, True),
            "runs": (),
            "watch": module.WatchOutcome(
                None, "Checks", "main", "completed", "failure", "", "completed", (), ()
            ),
        }
    else:
        samples = {
            "run": module.CommandResult(
                "printf hello", None, "x" * 8000, "", 1, True, True
            ),
            "service": module.ServiceStatus(
                "visgw", "loaded", "inactive", "dead", False, None
            ),
            "health": module.HealthCheck(
                "http://127.0.0.1/healthz", None, False, "", "Connection refused"
            ),
            "info": module.HostInfo("10.0.0.5", "visgw", None, None, None, None),
            "put": module.TransferResult("local.txt", "remote.txt", 42, 1),
            "get": module.TransferResult("local.txt", "remote.txt", 42, 1),
        }
    renderers = (
        {"login": module._login_activity, "runs": module._runs_activity, "watch": module._watch_activity}
        if filename == "gh"
        else {
            "run": module._command_activity, "service": module._service_activity,
            "health": module._health_activity, "info": module._info_activity,
            "put": module._upload_activity, "get": module._download_activity,
        }
    )
    assert {entry["id"] for entry in exported} == set(samples)
    for entry in exported:
        declaration = entry["activity"]
        render = renderers[entry["id"]]
        assert re.fullmatch(r"[A-Z][A-Za-z ]+", declaration["label"])
        # These bundled tools perform network IO or verification, so show live progress.
        assert entry["activity"]["show_start"] is True
        for phase in ("start", "failure"):
            assert (
                render(
                    phase=phase, result=None, args=(), kwargs={}, error=None
                )
                is None
            )
        presentation = render(
            phase="success",
            result=samples[entry["id"]],
            args=(),
            kwargs={},
            error=None,
        )
        assert isinstance(presentation, activity.ActivityPresentation)
        assert presentation.headline == declaration["label"]
        assert contracts.validate("activity", presentation.to_wire(), definition="presentation")
        if entry["id"] == "run":
            assert "Timed out" in presentation.summary
            assert any(
                "excerpt" in getattr(block, "text", "")
                for block in presentation.content
            )


def test_runs_activity_shows_short_commit_sha(monkeypatch):
    module = _load_extension(monkeypatch, "gh")
    sha = "0123456789abcdef0123456789abcdef01234567"
    runs = (
        module.RunSummary(
            1, "CI", "main", sha, "Checks", "push", "completed", "success", "", ""
        ),
        module.RunSummary(2, "CI", "main", "", "Checks", "push", "queued", "", "", ""),
    )
    render = module._runs_activity
    view = render(phase="success", result=runs)
    table = next(
        block for block in view.content if isinstance(block, activity.ActivityTable)
    )
    assert view.summary == "2 runs · showing 2"
    assert table.columns == ("Workflow", "Branch", "Commit SHA", "Status")
    assert table.rows == (
        ("CI", "main", sha[:12], "success"),
        ("CI", "main", "", "queued"),
    )
    assert render(phase="success", result=()).summary == "0 runs · showing 0"


@pytest.mark.parametrize(
    "ending, conclusion, verdict",
    [
        ("completed", "success", "Succeeded"),
        ("completed", "failure", "Failed"),
        ("completed", "cancelled", "Cancelled"),
        ("completed", "timed_out", "Timed out"),
        ("completed", "action_required", "Action required"),
        ("completed", "", "Conclusion unavailable"),
        ("poll_failure", "success", "Could not refresh workflow"),
        ("interrupted", "", "Stopped watching"),
        ("superseded", "", "Newer run took over"),
    ],
)
def test_watch_activity_reports_the_actual_outcome_without_prior_progress(
    monkeypatch, ending, conclusion, verdict
):
    module = _load_extension(monkeypatch, "gh")
    outcome = module.WatchOutcome(
        None,
        "Checks",
        "main",
        "completed",
        conclusion,
        "",
        ending,
        (),
        (),
        error="Connection unavailable" if ending == "poll_failure" else None,
    )
    # A successful tool return must not hide a failed or incomplete workflow.
    view = module._watch_activity(
        phase="success", result=outcome
    )
    assert verdict in view.summary
    assert "Checks" in view.summary
    assert "0 jobs" in view.summary
    assert any(
        "No jobs reported" in getattr(block, "text", "") for block in view.content
    )
    if outcome.error:
        assert any(
            outcome.error in getattr(block, "text", "") for block in view.content
        )
    if ending != "completed":
        assert "Succeeded" not in view.summary
    assert view.to_wire()["headline"] == "Watch workflow"


def test_watch_activity_labels_partial_job_lists(monkeypatch):
    module = _load_extension(monkeypatch, "gh")
    jobs = tuple(
        module.JobOutcome(i, f"Check {i}", "success", "", "", ()) for i in range(21)
    )
    outcome = module.WatchOutcome(
        1, "Checks", "main", "completed", "success", "", "completed", jobs, ()
    )
    view = module._watch_activity(
        phase="success", result=outcome
    )
    table = next(
        block for block in view.content if isinstance(block, activity.ActivityTable)
    )
    assert len(table.rows) == 20
    assert "21 jobs" in view.summary
    assert any("20 of 21 jobs" in getattr(block, "text", "") for block in view.content)


@pytest.mark.parametrize(
    "left, text",
    [
        ((1,), "Followed run 3 after newer work replaced run 1."),
        ((1, 2), "Followed run 3 after newer work replaced runs 1, 2."),
    ],
)
def test_watch_activity_names_the_runs_newer_work_replaced(monkeypatch, left, text):
    module = _load_extension(monkeypatch, "gh")
    outcome = module.WatchOutcome(
        3,
        "CI",
        "main",
        "completed",
        "success",
        "",
        "completed",
        (),
        (),
        superseded_run_ids=left,
    )
    view = module._watch_activity(
        phase="success", result=outcome
    )
    # The verdict is the newest run's; the runs it replaced stay visible beside it.
    assert view.summary == "CI · Succeeded · 0 jobs"
    assert text in [getattr(block, "text", "") for block in view.content]


@pytest.mark.parametrize("filename", ["gh", "uplink"])
def test_bundled_activities_keep_unicode_within_portable_limits(monkeypatch, filename):
    module = _load_extension(monkeypatch, filename)
    long_text = "🦉" * 1000
    if filename == "gh":
        samples = [
            (
                module._runs_activity,
                (
                    module.RunSummary(
                        1,
                        long_text,
                        long_text,
                        long_text,
                        "Checks",
                        "push",
                        "completed",
                        "success",
                        "",
                        "",
                    ),
                ),
            ),
            (
                module._watch_activity,
                module.WatchOutcome(
                    1,
                    long_text,
                    "main",
                    "completed",
                    "failure",
                    "",
                    "completed",
                    (module.JobOutcome(1, long_text, "failure", "", "", ()),),
                    (),
                    error=long_text,
                ),
            ),
        ]
    else:
        samples = [
            (
                module._info_activity,
                module.HostInfo("10.0.0.5", long_text, long_text, 0, 0, 0),
            ),
            (
                module._upload_activity,
                module.TransferResult(long_text, long_text, 0, 0),
            ),
            (
                module._download_activity,
                module.TransferResult(long_text, long_text, 0, 0),
            ),
        ]
    for render, result in samples:
        view = render(phase="success", result=result)
        assert contracts.validate("activity", view.to_wire(), definition="presentation")
        if filename == "gh" and render == module._watch_activity:
            assert any(
                "Watch error excerpt" == getattr(block, "text", "")
                for block in view.content
            )
