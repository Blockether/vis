"""The gh view, proven against two real polls of one real GitHub Actions run.

`fixtures/run-mid.json` and `fixtures/run-final.json` are the same repository CI run captured twice
by `gh run view --json`, trimmed to six jobs and otherwise untouched — real ids, real timestamps,
one job that fails and two that are still running when the first poll lands.

`fixtures/ops.json` records the updates sent to the engine; `view.json` is the final picture.
`test/com/blockether/vis/internal/view/gh_view_test.clj`
replays that same `ops.json` through the engine's own live dispatch, so an op this extension emits
that the engine would refuse turns a Clojure test red rather than failing in front of a human.
"""

import json
import pathlib
import re
from concurrent.futures import Future
from contextlib import ExitStack
from dataclasses import FrozenInstanceError

import gh
import pytest
from blockether import vis

FIXTURES = pathlib.Path(__file__).parent / "fixtures"
# The view the goldens were captured under: the run's own workflow, title and event.
TITLE = "CI · run 32146686161"
DESCRIPTION = "docs(release): record the TestFlight build testers now have · push"
# The tail the goldens carry: the real log of the job that failed, cut where it failed.
TAIL_LINES = 6


def failing_log(lines=TAIL_LINES):
    return gh.log_window((FIXTURES / "job-log.txt").read_text(), lines)


def fixture(name):
    return json.loads((FIXTURES / name).read_text())


def golden(name, actual):
    """The captured expectation — WRITTEN when the file is missing, compared when it is.

    A golden nobody can regenerate is a golden nobody dares to change. Delete the file,
    run this suite, and read the diff before committing what it captured;
    `gh_live_test.clj` then replays the re-captured `ops.json` through the engine, so
    nothing this file re-blesses is blessed by this file alone.
    """
    path = FIXTURES / name
    if not path.exists():
        path.write_text(json.dumps(actual, ensure_ascii=False, indent=2) + "\n")
    return json.loads(path.read_text())


Recorder = vis.testing.LiveRecorder
assert_tree = vis.testing.assert_tree


class RecordedView:
    """Collect the envelopes from each view of one watch."""

    def __init__(self):
        self.views = []
        self.on_patch = None

    def __getattr__(self, name):
        return getattr(self.views[-1], name)

    @property
    def said(self):
        if len(self.views) == 1:
            return self.views[0].said
        return [message for view in self.views for message in view.said]

    def ops(self):
        ops = [op for view in self.views for op in view.ops()]
        for op in ops:
            if op["op"] == "open":
                op["view"].pop("placement", None)
                op["view"].pop("key", None)
                op.pop("adopt", None)
                if op.get("validators") == []:
                    op.pop("validators")
        return ops

    def picture(self):
        picture = self.views[-1].picture()
        picture.pop("placement", None)
        picture.pop("key", None)
        return picture


@pytest.fixture
def recorder(monkeypatch):
    kept = RecordedView()
    open_view = vis.View.open
    with ExitStack() as stack:
        backend = stack.enter_context(vis.testing.LocalBackend())
        stack.enter_context(backend.bind(session_id="gh-test"))

        def opened(*args, **options):
            view = open_view(*args, **options)
            recorded = backend.live_view(view.id)
            kept.views.append(recorded)
            if kept.on_patch:
                send = recorded.live

                def live(payload, listener=None):
                    if json.loads(payload).get("op") == "patch" and not recorded._test_stopped:
                        recorded._test_stopped = True
                        recorded.close(reason="interrupted", note=kept.on_patch[0])
                    return send(payload, listener)

                recorded._test_stopped = False
                monkeypatch.setattr(recorded, "live", live)
            return view

        monkeypatch.setattr(vis.View, "open", opened)
        monkeypatch.setattr(gh, "FAST_TICK_S", 0.0)
        monkeypatch.setattr(gh, "SLOW_TICK_S", 0.0)
        monkeypatch.setattr(gh, "_wall_time", lambda: gh._timestamp("2026-08-18T14:20:47Z"))
        yield kept


@pytest.fixture
def watched(recorder):
    """One whole watch: the mid poll, then the final one, through the real live view."""
    polls = [fixture("run-mid.json"), fixture("run-final.json")]
    asked = []

    def log_of(job_id, lines):
        asked.append((job_id, lines))
        return failing_log()

    verdict = gh.watch(
        TITLE,
        DESCRIPTION,
        lambda: polls.pop(0) if len(polls) > 1 else polls[0],
        log_of,
        stop_on_failure=False,
    )
    recorder.asked = asked
    return recorder, verdict


def node(view, node_id):
    return next(one for one in view["nodes"] if one["id"] == node_id)


def settled(run_id, ending="completed", **facts):
    """A watch verdict for stubs that stand in for the live view."""
    return gh.WatchOutcome(
        run_id, "CI", "main", "completed", "success", "", ending, (), (), **facts
    )


def test_a_job_state_is_one_tone_everywhere():
    assert gh.tone_of("queued", "") == "running"
    assert gh.tone_of("in_progress", "") == "running"
    assert gh.tone_of("completed", "success") == "ok"
    assert gh.tone_of("completed", "skipped") == "idle"
    assert gh.tone_of("completed", "neutral") == "idle"
    assert gh.tone_of("completed", "failure") == "error"
    assert gh.tone_of("completed", "cancelled") == "error"
    assert gh.tone_of("completed", "timed_out") == "error"
    assert gh.tone_of("completed", "action_required") == "error"
    assert gh.tone_of("completed", "startup_failure") == "error"
    assert gh.tone_of("completed", "stale") == "error"
    assert gh.tone_of("mystery_pending_state", "") == "running"


def test_a_poll_reads_as_the_seven_answers():
    shape = gh.run_shape(fixture("run-mid.json"))

    assert shape["is_over"] is False
    # Regression, session f64a6044-9f64-41ab-8d01-dff764cc9149: the status counted jobs
    # ("4 of 6 jobs finished") and so said the same sentence for 23 minutes of a 97-minute
    # run. It names the WORK now — what broke, or what is moving — and the arithmetic
    # stays in the progress bar; current steps remain visible in the status and timeline.
    assert (
        shape["headline"] == "tests · vis-agent + vis-contract (PyPI packages) failed"
    )
    assert shape["detail"] == "Run both package suites · failed after 12s"
    # Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: a live run showed progress
    # and elapsed durations but not the calendar date and time it began. It is an identity
    # fact of the run, so it rides in the view's head with the branch and the title —
    # test_the_head_says_when_the_run_began holds that line.
    assert (shape["done"], shape["total"]) == (4, 6)
    assert shape["tone"] == "running"
    # Four counters, four fixed ids: only the LABEL changes when the run ends, because a
    # stat is patched by id and "how much is moving" becomes "how much never ran".
    assert [(one["id"], one["label"], one["value_text"]) for one in shape["score"]] == [
        ("active", "running", "2"),
        ("passed", "passed", "3"),
        ("waiting", "queued", "0"),
        ("elapsed", "elapsed", "·"),
    ]
    # A row is addressed by the job's databaseId, which is why it keeps its slot as it changes.
    assert [one["id"] for one in shape["rows"]] == [
        "95742028721",
        "95742028770",
        "95742028781",
        "95742028809",
        "95742028943",
        "95742029230",
    ]
    assert shape["rows"][1]["cells"] == [
        "vis-agent + vis-contract (PyPI packages)",
        "failure",
        "12s",
    ]
    assert shape["rows"][1]["tone"] == "error"
    # Matrix variants share one semantic parent instead of repeating that parent as flat peers.
    # The field NAMES that parent and nothing else — every surface counts the legs it folds,
    # so a leg arriving mid-run cannot rename the group out from under an open fold.
    assert shape["rows"][0]["parent"] == "tests"
    assert shape["rows"][1]["parent"] == "tests"
    # Regression, session 641fbdc0-44a9-46dd-86c9-3e8b9bdf878b: a parent with one leg
    # stayed flat, so `lint / clj-kondo` sat unfolded among the folded matrices and was
    # the only row still saying its parent. Every parent folds, one leg or five.
    lint = next(row for row in shape["rows"] if row["id"] == "95742028809")
    assert (lint["parent"], lint["cells"][0]) == ("lint", "clj-kondo")
    # The row under a group says only the variant: the group above it already said the rest.
    assert shape["rows"][0]["cells"][0] == "macos-latest"
    # Every concurrently running job is selected; the elapsed column waits for its end.
    assert shape["selected_ids"] == ["95742028721", "95742028781"]
    assert shape["selection"] == "tests · macos-latest + ubuntu-latest"
    assert shape["rows"][0]["cells"][2] == "·"
    assert [one["id"] for one in shape["links"]] == ["run", "95742028770"]


def test_the_timeline_folds_to_the_step_under_way():
    shape = gh.run_shape(fixture("run-mid.json"), selected_ids=["95742028721"])

    # Sixty steps is not a timeline, it is a wall. What went before is one named row, and
    # the time it took is on it — so the fold is an answer, not a hidden pile.
    assert shape["steps"][0] == {
        "id": "95742028721:earlier",
        "label": "8 earlier steps · 21s",
        "tone": "idle",
    }
    # Regression, session f64a6044-9f64-41ab-8d01-dff764cc9149: every step a running job
    # had not reached yet was painted as running, because a JOB that is queued is alive
    # and the step tone borrowed that rule. A step nobody has reached is idle.
    assert [one["tone"] for one in shape["steps"][1:]] == [
        "ok",
        "running",
        "idle",
        "idle",
        "idle",
    ]
    # Over, nothing is folded: the settled picture is where the whole story is read.
    assert not any(
        one["id"].endswith(":earlier")
        for one in gh.run_shape(fixture("run-final.json"))["steps"]
    )


def test_the_timeline_stays_inside_the_view_bound():
    # Regression, session 8523dd89-9455-4eb8-a525-fc710342b4b3: a settled run with many
    # jobs sent 202 steps, and the View contract allows 200, so the watch failed.
    final = fixture("run-final.json")
    job = final["jobs"][0]
    steps = [dict(job["steps"][0], number=n, name=f"step {n}") for n in range(1, 41)]
    steps[-1] = dict(steps[-1], conclusion="failure")
    final["jobs"] = [
        dict(job, databaseId=1000 + n, name=f"job {n}", steps=steps) for n in range(6)
    ]

    timeline = gh.run_shape(final, selected_ids=[1000 + n for n in range(6)])["steps"]

    assert len(timeline) == gh.STEPS_MAX
    # A failed step is what a person reads first, so the cut never takes one.
    assert sum(one["tone"] == "error" for one in timeline) == 6
    assert timeline[-1]["label"] == "41 more steps"


def test_the_head_says_when_the_run_began(monkeypatch):
    received = {}
    monkeypatch.setattr(gh, "require_gh", lambda: None)
    monkeypatch.setattr(
        gh, "fetch_run", lambda run_id, repo=None: fixture("run-mid.json")
    )

    def capture(title, description, poll, log_of=None, superseded_by=None):
        received["watch"] = (title, description)
        return settled(32146686161)

    monkeypatch.setattr(gh, "watch", capture)

    assert gh.gh.watch(run=32146686161) == settled(32146686161)

    # Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: a live run showed progress
    # and elapsed durations but never the calendar date and time it began, so a run opened
    # from a notification could have been today's or last week's.
    assert received["watch"] == (
        "CI · run 32146686161",
        "main · docs(release): record the TestFlight build testers now have · push"
        " · started 18 Aug 2026, 14:10 UTC",
    )


def test_parallel_jobs_are_all_selected_and_an_explicit_selection_wins():
    mid = fixture("run-mid.json")
    shape = gh.run_shape(mid)

    # Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: the table looked
    # selectable but always showed the first running job's details and log.
    assert shape["selected_ids"] == ["95742028721", "95742028781"]
    selected = gh.run_shape(mid, selected_ids=["95742028770"])
    assert selected["selected_ids"] == ["95742028770"]
    assert selected["selection"] == "tests · vis-agent + vis-contract (PyPI packages)"


def test_a_green_run_defaults_to_its_last_job():
    payload = fixture("run-final.json")
    payload["conclusion"] = "success"
    for job in payload["jobs"]:
        job["status"] = "completed"
        job["conclusion"] = "success"

    shape = gh.run_shape(payload)

    assert shape["selected_ids"] == [str(payload["jobs"][-1]["databaseId"])]
    # The row drops the parent its group already names; the STATUS says both, because
    # there it is the whole name of the thing being done.
    assert shape["selection"] == "classpath · extensions/channels/vis-channel-tui"


def test_a_finished_run_selects_the_job_that_failed():
    shape = gh.run_shape(fixture("run-final.json"))

    assert shape["is_over"] is True
    assert shape["tone"] == "error"
    assert shape["selection"] == "tests · vis-agent + vis-contract (PyPI packages)"
    assert shape["selected_ids"] == ["95742028770"]
    assert [(one["label"], one["value_text"]) for one in shape["score"]] == [
        ("failed", "1"),
        ("passed", "5"),
        ("unrun", "0"),
        ("elapsed", "28m 33s"),
    ]


def test_the_view_opens_declared_from_the_first_poll(watched):
    recorder, _ = watched
    opened = recorder.said[0]

    # Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: GitHub exposed both selected
    # job details and a second run-wide activity feed that repeated the table and steps.
    assert opened["op"] == "open"
    assert opened["view"]["title"] == TITLE
    assert [one["id"] for one in opened["view"]["nodes"]] == [
        "run",
        "progress",
        "score",
        "jobs",
        "steps",
        "links",
    ]
    assert [one["type"] for one in opened["view"]["nodes"]] == [
        "status",
        "progress",
        "stat",
        "table",
        "steps",
        "link",
    ]
    jobs = node(opened["view"], "jobs")
    assert jobs["is_selectable"] is True
    assert jobs["selected_ids"] == ["95742028721", "95742028781"]


@pytest.mark.parametrize("jobs", [None, []])
@pytest.mark.parametrize("status", ["pending", "completed"])
def test_watch_can_open_before_github_reports_jobs(recorder, jobs, status):
    # Regression, session 7c4afc6e-3278-4a52-bf98-935ebb037d6c: total=0
    # failed the engine contract before either concurrent watch could open.
    first = dict(fixture("run-mid.json"), jobs=jobs, status=status)
    if status == "completed":
        first["conclusion"] = "neutral"
    polls = [first, fixture("run-final.json")]
    result = gh.watch(TITLE, DESCRIPTION, lambda: polls.pop(0))

    progress = node(recorder.said[0]["view"], "progress")
    assert progress["done"] == 0
    assert "total" not in progress
    assert "value" not in progress
    assert result.ending == "completed"
    if status == "pending":
        assert (
            node(recorder.said[0]["view"], "run")["text"] == "Waiting for job details"
        )
        assert node(recorder.picture(), "progress")["total"] == 6
    else:
        assert result.conclusion == "neutral"
        assert result.jobs == ()
        assert not recorder.patched()


def test_failed_job_stops_live_watch_before_other_matrix_jobs_finish(recorder):
    # A completed failed job is actionable even while another job still runs.
    polls = []

    def poll():
        polls.append(True)
        if len(polls) > 1:
            pytest.fail("Watch continued polling after a job failed")
        return fixture("run-mid.json")

    result = gh.watch(TITLE, DESCRIPTION, poll, lambda _job_id, _lines: failing_log())

    assert result.ending == "job_failure"
    assert (
        "Job failed; run still active"
        in gh._watch_activity(phase="success", result=result).summary
    )
    assert result.status == "in_progress"
    assert result.conclusion == ""
    assert not result.is_stopped_by_human
    assert [one.job_id for one in result.failed_logs] == ["95742028770"]
    assert result.failed_logs[0].lines == tuple(failing_log())
    assert node(recorder.picture(), "run")["tone"] == "error"
    assert recorder.ops()[-1]["op"] == "close"
    assert polls == [True]


def test_failed_job_ends_watch_on_the_poll_that_reports_it(recorder):
    first = fixture("run-mid.json")
    failed = next(job for job in first["jobs"] if job["conclusion"] == "failure")
    failed["status"] = "in_progress"
    failed["conclusion"] = None
    polls = [first, fixture("run-mid.json")]

    result = gh.watch(
        TITLE, DESCRIPTION, lambda: polls.pop(0), lambda _job_id, _lines: failing_log()
    )

    assert polls == []
    assert result.ending == "job_failure"
    assert result.status == "in_progress"
    assert [one.job_id for one in result.failed_logs] == [str(failed["databaseId"])]
    assert node(recorder.picture(), "run")["text"] == "Stopped watching: job failed"
    assert recorder.ops()[-1]["op"] == "close"


def test_progress_keeps_known_counts_across_empty_polls(recorder):
    shape = gh.run_shape({"status": "pending", "jobs": []})
    progress = node({"nodes": gh.declared_nodes(shape)}, "progress")
    with vis.View.open("Job progress", progress, flush_ms=0) as view:
        for done, total in [(0, 0), (0, 2), (1, 3), (0, 0), (3, 3)]:
            after = dict(shape, done=done, total=total)
            gh.push_changes(view, shape, after)
            shape = after
        view.close()

    counts = [
        (op["done"], op["total"])
        for op in recorder.patched()
        if op["node_id"] == "progress"
    ]
    assert counts == [(0, 2), (1, 3), (3, 3)]
    assert_tree(recorder.ops(), golden("empty-jobs-ops.json", recorder.ops()))


def test_only_what_moved_since_the_last_poll_crosses_the_wire(watched):
    recorder, _ = watched
    rows = [op for op in recorder.patched() if op.get("node_id") == "jobs"]
    touched = {
        item["id"] for op in rows for item in (op.get("items") or op.get("rows") or [])
    }

    # Three jobs were already green in the first poll and never moved: nothing is said about them.
    assert touched == {"95742028721", "95742028781"}
    assert "95742028809" not in touched
    assert "95742028943" not in touched
    assert "95742029230" not in touched


def test_the_steps_start_over_when_the_job_in_selection_changes(watched):
    recorder, _ = watched
    steps = [op for op in recorder.patched() if op.get("node_id") == "steps"]

    # Selection moves from the running job to the one that failed, so the checklist is emptied
    # before the new job's steps land — a step of the old job must not linger under the new one.
    assert steps[0]["op"] == "clear"
    assert any(op["op"] != "clear" for op in steps[1:])


def test_the_log_window_ends_where_the_job_failed():
    window = gh.log_window((FIXTURES / "job-log.txt").read_text())

    # The last lines of a failing job are the runner cleaning up; the reason it failed is above
    # them, so the window ends at the error and the pane shows what led there.
    assert window[-1].endswith("##[error]Process completed with exit code 1.")
    assert "1 failed, 58 passed" in window[-2]
    assert not any("Terminate orphan process" in line for line in window)
    # gh repeats the job and the step name on every line: noise in a pane three columns wide.
    assert not any("\t" in line for line in window)
    assert all(line.startswith("2026-08-18T") for line in window)


def test_a_running_job_has_no_log_pane_at_all():
    payload = fixture("run-mid.json")
    shape = gh.run_shape(
        payload,
        selected_ids=["95742028721"],
        now=gh._timestamp("2026-08-18T14:20:47Z"),
    )
    later = gh.run_shape(
        payload,
        selected_ids=["95742028721"],
        now=gh._timestamp("2026-08-18T14:20:50Z"),
    )

    # Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: the pane repeated the steps
    # panel as a ticking three-line pulse, so its signature changed every tick and a long job
    # left hundreds of copies of the same placeholder in the log's record.
    # GitHub publishes a job's raw log when the job ENDS. Until then there is nothing to
    # read, and a pane that says so is a line of nothing above everything else.
    assert gh._selection_log_lines(shape, None, {}, gh.FAILED_TAIL_LINES) == []
    assert shape["rows"][0]["cells"][2] == "10m 34s"
    assert later["rows"][0]["cells"][2] == "10m 37s"
    assert gh._selection_signature(shape) == gh._selection_signature(later)


def test_a_ticking_run_writes_its_log_pane_once_per_change(recorder, monkeypatch):
    clock = [gh._timestamp("2026-08-18T14:20:47Z")]
    monkeypatch.setattr(gh, "_wall_time", lambda: clock[0])
    polls = []

    def poll():
        clock[0] += 3
        polls.append(len(polls))
        return fixture("run-mid.json") if len(polls) < 6 else fixture("run-final.json")

    gh.watch(
        TITLE,
        DESCRIPTION,
        poll,
        lambda job_id, lines: failing_log(),
        stop_on_failure=False,
    )
    written = [op for op in recorder.patched() if op.get("node_id") == "output"]

    # Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: elapsed time in the selected
    # rows made every tick look like a new selection, so the log's record grew by one copy of the
    # placeholder per tick and the Companion offered hundreds of "earlier lines" of it.
    # Nothing is written until GitHub has published something: five ticks of two running
    # jobs leave the pane unborn, and the failure that ends the run writes it once.
    assert [op["lines"] for op in written if op["op"] == "append"] == [failing_log()]


def test_running_selection_waits_while_finished_selection_gets_its_log(watched):
    recorder, _ = watched
    output = [op for op in recorder.patched() if op.get("node_id") == "output"]

    # The pane is the FAILED job's log — the running two had nothing to publish yet, so
    # nothing was drawn for them and the first thing written is the reason to look.
    assert [op["lines"] for op in output if op["op"] == "append"] == [failing_log()]
    assert recorder.asked[0] == ("95742028770", gh.LOG_TAIL_LINES)
    assert {job_id for job_id, _lines in recorder.asked} == {
        str(job["databaseId"]) for job in fixture("run-final.json")["jobs"]
    }


def test_the_settled_pane_is_one_photograph(watched):
    recorder, result = watched
    lines = node(recorder.picture(), "output")["lines"]
    # The feed is the story WHILE it runs; what is LEFT is the log of the job that has to be
    # acted on. The model receives only the compact semantic ending below.
    assert lines == failing_log()
    # The pane is added under the status when there is something in it, never declared
    # empty with the rest — a phone screen has no room for a node that says "not yet".
    added = [op for op in recorder.patched() if op.get("op") == "add-node"]
    assert [op["node_spec"]["id"] for op in added] == ["output"]
    assert added[0]["after"] == "run"
    assert result.conclusion == "failure"
    assert ("95742028770", gh.LOG_TAIL_LINES) in recorder.asked
    snapshots = recorder.said[-1]["ending"]["selection_snapshots"]
    assert [one["selected_ids"] for one in snapshots] == [
        [str(job["databaseId"])] for job in fixture("run-final.json")["jobs"]
    ]
    assert node(snapshots[0]["view"], "jobs")["selected_ids"] == ["95742028721"]
    assert node(snapshots[-1]["view"], "output")["lines"] == failing_log()


def test_a_late_log_still_archives_complete_log_pictures(recorder):
    # Regression, session 559544cd-1fd3-456e-82d2-edcf53d97c52: the selected job's log
    # was not published yet when the run settled, so no live log pane was ever added,
    # and the ending's per-job snapshots built their log node from scratch — without
    # `window_lines` — which the engine rejected as an invalid selection snapshot after
    # the watch had already succeeded.
    final = fixture("run-final.json")
    final["conclusion"] = "success"
    for job in final["jobs"]:
        job["status"] = "completed"
        job["conclusion"] = "success"
    polls = [fixture("run-mid.json"), final]
    unpublished = str(final["jobs"][-1]["databaseId"])

    result = gh.watch(
        TITLE,
        DESCRIPTION,
        lambda: polls.pop(0) if len(polls) > 1 else polls[0],
        lambda job_id, lines: [] if job_id == unpublished else failing_log(),
        stop_on_failure=False,
    )

    assert result.conclusion == "success"
    added = [op for op in recorder.patched() if op.get("op") == "add-node"]
    assert [op["node_spec"]["id"] for op in added] == []
    snapshots = recorder.said[-1]["ending"]["selection_snapshots"]
    assert len(snapshots) == len(final["jobs"])
    pictured = [
        log
        for one in snapshots
        for log in one["view"]["nodes"]
        if log["id"] == "output"
    ]
    assert len(pictured) == len(final["jobs"])
    assert [log["lines"] for log in pictured if log["lines"] == []] == [[]]
    for log in pictured:
        assert log["type"] == "log"
        assert log["lines"] in ([], failing_log())
        assert log["total_lines"] == len(log["lines"])
        assert 1 <= log["window_lines"] <= 100000


def test_a_log_is_asked_of_the_job_not_of_the_run(monkeypatch):
    asked = []

    def capture(command, seconds=120):
        asked.append(command)
        return 0, (FIXTURES / "job-log.txt").read_text()

    monkeypatch.setattr(gh, "_capture", capture)
    tail = gh.job_log(gh.repo_of(fixture("run-mid.json")), "95742028770", TAIL_LINES)

    assert asked == ["gh api repos/Blockether/vis/actions/jobs/95742028770/logs"]
    assert tail == failing_log()
    # A run names its own repository, and nothing is asked without one.
    assert gh.repo_of(fixture("run-mid.json")) == "Blockether/vis"
    assert (
        gh.repo_of({"url": "https://github.com/o/r/actions/runs/1"}, "other/name")
        == "other/name"
    )
    assert gh.job_log("", "95742028770") is None
    assert gh.job_log("Blockether/vis", "") is None


def test_an_unpublished_log_is_not_cached_as_if_it_were_final():
    answers = iter([None, ["the log arrived"]])
    cache = {}

    assert gh._job_log_tail("42", 10, lambda _job, _lines: next(answers), cache) is None
    assert gh._job_log_tail("42", 10, lambda _job, _lines: next(answers), cache) == [
        "the log arrived"
    ]


def test_a_human_selection_is_read_back_and_kept_across_the_next_poll(recorder):
    polls = [fixture("run-mid.json"), fixture("run-final.json")]
    selected = "95742028809"
    asked = []
    clicked = False

    def press_row():
        nonlocal clicked
        if clicked:
            return
        clicked = True
        # The generic harness applies this as a surface action, so it changes shared
        # state without pretending the extension emitted the selection patch.
        recorder.select("jobs", [selected])

    def poll():
        # Click WHILE the second provider poll is in flight. Reading selection before
        # that poll used to overwrite this choice with the extension's default.
        if len(polls) == 1:
            press_row()
        return polls.pop(0) if len(polls) > 1 else polls[0]

    def log_of(job_id, lines):
        asked.append((job_id, lines))
        return [f"log for {job_id}"]

    result = gh.watch(
        TITLE,
        DESCRIPTION,
        poll,
        log_of,
        stop_on_failure=False,
    )

    selection_ops = [
        op
        for op in recorder.patched()
        if op.get("node_id") == "jobs" and "selected_ids" in op
    ]
    assert selection_ops[-1]["selected_ids"] == [selected]
    assert result.conclusion == "failure"
    assert node(recorder.picture(), "output")["lines"] == [f"log for {selected}"]
    assert asked[0] == (selected, gh.LOG_TAIL_LINES)
    assert {job_id for job_id, _lines in asked} == {
        str(job["databaseId"]) for job in fixture("run-final.json")["jobs"]
    }


# Regression, session 8d48e75e-5cd5-41d2-9b13-77fb639de366: selecting another
# matrix job published the new selection, old timeline, and new log as separate pictures.
def test_selection_switches_are_complete_and_reuse_published_logs(recorder):
    payload = fixture("run-mid.json")
    initial = "95742028721"
    failed = "95742028770"
    shape = gh.run_shape(payload, selected_ids=[initial])
    shown = gh._selection_signature(shape)
    manual = None
    cache = {}
    asked = []
    view = vis.View.open(TITLE, *gh.declared_nodes(shape), description=DESCRIPTION)

    def switch(before, selected, current_manual, current_shown):
        recorder.select("jobs", [selected])
        recorder.said.clear()
        after, next_manual, next_shown = gh._sync_surface_selection(
            view,
            payload,
            before,
            current_manual,
            lambda job_id, _lines: asked.append(job_id) or [f"log for {job_id}"],
            cache,
            current_shown,
        )
        patches = [one for one in recorder.said if one.get("op") == "patch"]
        assert len(patches) == 1
        assert recorder.node("jobs")["selected_ids"] == [selected]
        assert recorder.node("steps")["steps"] == after["steps"]
        return after, next_manual, next_shown

    try:
        shape, manual, shown = switch(shape, failed, manual, shown)
        assert recorder.node("output")["lines"] == [f"log for {failed}"]

        shape, manual, shown = switch(shape, initial, manual, shown)
        assert "output" not in view

        shape, manual, shown = switch(shape, failed, manual, shown)
        assert recorder.node("output")["lines"] == [f"log for {failed}"]
        assert asked == [failed]
    finally:
        view.close()


def test_a_selection_change_refreshes_details_even_while_github_is_unavailable(
    recorder,
):
    """A local selection is live state; a failed provider poll must not freeze its details."""
    first = fixture("run-mid.json")
    selected = "95742028770"
    calls = 0

    def poll():
        nonlocal calls
        calls += 1
        if calls == 1:
            return first
        if calls == 2:
            recorder.select("jobs", [selected])
        raise RuntimeError("GitHub unavailable in regression fixture")

    result = gh.watch(
        TITLE,
        DESCRIPTION,
        poll,
        lambda job_id, _lines: [f"log for {job_id}"],
        stop_on_failure=False,
    )

    assert recorder.node("jobs")["selected_ids"] == [selected]
    assert result.ending == "poll_failure"
    assert "GitHub unavailable in regression fixture" in result.error
    assert node(recorder.picture(), "steps")["steps"][0]["label"] == "Set up job"
    assert node(recorder.picture(), "output")["lines"] == [f"log for {selected}"]


def test_the_model_gets_one_deduplicated_diagnostic_object(watched):
    recorder, result = watched
    payload = fixture("run-final.json")

    # Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: the compact result omitted
    # the job inventory, stable ids, timing, steps, and the failed job's actionable error.
    assert isinstance(result, gh.WatchOutcome)
    assert (result.run_id, result.workflow, result.branch) == (
        32146686161,
        "CI",
        "main",
    )
    assert (result.status, result.conclusion, result.ending) == (
        "completed",
        "failure",
        "completed",
    )
    assert result.url == "https://github.com/Blockether/vis/actions/runs/32146686161"
    assert result.error is None
    assert result.jobs == tuple(
        gh.JobOutcome(
            job_id=job["databaseId"],
            name=job["name"],
            conclusion=job["conclusion"],
            started_at=job["startedAt"],
            completed_at=job["completedAt"],
            steps=tuple(
                gh.StepOutcome(
                    number=step["number"],
                    conclusion=step["conclusion"],
                    name=step["name"],
                )
                for step in job["steps"]
            ),
        )
        for job in payload["jobs"]
    )
    assert [one.job_id for one in result.failed_logs] == ["95742028770"]
    failed_log = result.failed_logs[0].lines
    assert sum("1 failed, 58 passed in 0.72s" in line for line in failed_log) == 1
    assert (
        sum(
            "##[error]Process completed with exit code 1." in line
            for line in failed_log
        )
        == 1
    )
    assert not any("Terminate orphan process" in line for line in failed_log)
    with pytest.raises(FrozenInstanceError):
        result.conclusion = "success"
    assert_tree(recorder.picture(), golden("view.json", recorder.picture()))


def test_the_ops_are_the_ones_the_engine_replays(watched):
    recorder, _ = watched

    actual = recorder.ops()
    # Archive-only selection pictures do not change the live operation golden.
    actual[-1]["ending"].pop("selection_snapshots")
    assert actual == golden("ops.json", actual)


def test_a_stop_answers_the_picture_the_human_left(recorder):
    recorder.on_patch = (None,)
    polls = [fixture("run-mid.json"), fixture("run-final.json")]
    verdict = gh.watch(
        TITLE,
        DESCRIPTION,
        lambda: polls.pop(0) if len(polls) > 1 else polls[0],
        stop_on_failure=False,
    )

    # Whatever ended it, the model is answered the same shape — here, the run half-done.
    assert verdict.ending == "interrupted"
    assert verdict.status == "in_progress"
    picture = recorder.picture()
    assert (
        node(picture, "run")["text"]
        == "tests · vis-agent + vis-contract (PyPI packages) failed"
    )
    assert node(picture, "progress")["done"] == 4


def test_a_stop_answers_the_failure_the_run_already_had(recorder):
    recorder.on_patch = ("Continue",)
    polls = [fixture("run-mid.json"), fixture("run-final.json")]
    asked = []

    def log_of(job_id, lines):
        asked.append((job_id, lines))
        return failing_log()

    # Regression, session 25a3245c-0c51-4464-a507-2a2a98baa55d: a watch stopped by hand
    # answered `failed_logs` empty. The live selection follows RUNNING jobs, so nothing
    # had ever asked GitHub about the job that failed, and the model was told only that
    # the watch had been stopped.
    verdict = gh.watch(
        TITLE,
        DESCRIPTION,
        lambda: polls.pop(0) if len(polls) > 1 else polls[0],
        log_of,
        stop_on_failure=False,
    )

    assert verdict.ending == "interrupted"
    assert verdict.human_note == "Continue"
    # Nothing was asked while the view was live; closing asks for the failure exactly once.
    assert asked == [("95742028770", gh.FAILED_TAIL_LINES)]
    assert [one.job_id for one in verdict.failed_logs] == ["95742028770"]
    assert verdict.failed_logs[0].lines == tuple(failing_log())


@pytest.mark.parametrize("already_cancelled", [False, True])
@pytest.mark.parametrize("has_jobs", [False, True])
def test_cancelled_run_ends_watch_without_a_replacement(
    recorder, already_cancelled, has_jobs
):
    # Cancellation is terminal even without a newer run or published job details.
    cancelled = fixture("run-final.json")
    cancelled.update(status="completed", conclusion="cancelled")
    if not has_jobs:
        cancelled["jobs"] = []
    for job in cancelled["jobs"]:
        job.update(status="completed", conclusion="cancelled")
        for step in job["steps"]:
            step.update(status="completed", conclusion="cancelled")
    polls = [] if already_cancelled else [fixture("run-mid.json")]
    polls.append(cancelled)

    result = gh.watch(
        TITLE,
        DESCRIPTION,
        lambda: polls.pop(0),
        superseded_by=lambda payload: None,
        stop_on_failure=False,
    )

    assert not polls
    assert (result.status, result.conclusion, result.ending) == (
        "completed",
        "cancelled",
        "completed",
    )
    assert result.replacement_run_id is None
    assert not result.is_stopped_by_human
    assert all(job.conclusion == "cancelled" for job in result.jobs)
    assert node(recorder.picture(), "run")["tone"] != "running"
    assert all(
        row["tone"] != "running" for row in node(recorder.picture(), "jobs")["rows"]
    )
    assert recorder.ops()[-1]["op"] == "close"


def test_a_newer_commit_supersedes_the_implicit_run_watch(recorder):
    polls = []
    newer = {
        "databaseId": 32146699999,
        "url": "https://github.com/Blockether/vis/actions/runs/32146699999",
        "displayTitle": "fix(tui): replace the watched commit",
    }

    def poll():
        polls.append(True)
        return fixture("run-mid.json")

    # Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: when a later push
    # overtook a running CI run, the settled record said "finished" while its rows
    # remained queued/in progress forever. Close it as superseded and make every
    # unfinished row explicitly superseded instead of preserving a stale action state.
    result = gh.watch(
        TITLE,
        DESCRIPTION,
        poll,
        superseded_by=lambda payload: newer,
        stop_on_failure=False,
    )

    assert len(polls) == 1
    assert result.ending == "superseded"
    assert result.replacement_run_id == 32146699999
    picture = recorder.picture()
    assert node(picture, "run")["text"] == "Superseded by newer run 32146699999"
    assert node(picture, "run")["tone"] == "idle"
    rows = node(picture, "jobs")["rows"]
    assert [
        row["cells"][1] for row in rows if row["id"] in {"95742028721", "95742028781"}
    ] == [
        "superseded",
        "superseded",
    ]
    assert all(row["tone"] != "running" for row in rows)
    stats = node(picture, "score")["stats"]
    assert [one["id"] for one in stats] == ["active", "passed", "waiting", "elapsed"]
    # Nothing is running or queued once the run has been handed over.
    assert [(one["value_text"], one["tone"]) for one in stats[:1] + stats[2:3]] == [
        ("0", "idle"),
        ("0", "idle"),
    ]
    assert node(picture, "links")["links"][-1]["id"] == "newer-run"


def test_a_transient_github_failure_keeps_the_watch_alive(recorder):
    polls = [
        fixture("run-mid.json"),
        RuntimeError("gh run view failed: HTTP 502"),
        RuntimeError("gh run view failed: rate limit temporarily exceeded"),
        fixture("run-final.json"),
    ]

    def poll():
        answer = polls.pop(0)
        if isinstance(answer, Exception):
            raise answer
        return answer

    # Regression: one temporary CLI, network, or API failure ended the view while the run
    # was still alive. GitHub outages are state too: retain the last picture and retry.
    result = gh.watch(TITLE, DESCRIPTION, poll, stop_on_failure=False)

    assert result.conclusion == "failure"
    assert not polls
    picture = recorder.picture()
    assert all(one["id"] != "activity" for one in picture["nodes"])
    assert (
        node(picture, "run")["text"]
        == "tests · vis-agent + vis-contract (PyPI packages) failed"
    )


def test_a_permanently_unavailable_run_stops_after_bounded_retries(recorder):
    attempts = []

    def poll():
        attempts.append(True)
        if len(attempts) == 1:
            return fixture("run-mid.json")
        raise RuntimeError("gh run view failed: run was deleted")

    result = gh.watch(TITLE, DESCRIPTION, poll, stop_on_failure=False)

    assert len(attempts) == gh.MAX_CONSECUTIVE_POLL_FAILURES + 1
    assert result.ending == "poll_failure"
    assert "run was deleted" in result.error
    assert node(recorder.picture(), "run")["tone"] == "error"


def test_a_watch_has_no_clock_of_its_own(recorder, monkeypatch):
    # Regression: a watch stopped itself after 90 minutes it invented, so a longer CI run was
    # abandoned mid-flight and the model was told "still running" about a run it never saw end.
    hours = iter(range(1, 200))
    seen = []

    def a_slow_clock():
        seen.append(next(hours) * 3600.0)
        return seen[-1]

    monkeypatch.setattr(gh.time, "monotonic", a_slow_clock)
    polls = []

    def poll():
        polls.append(True)
        if len(polls) == 6:
            # The only thing that may end this: the person watching.
            recorder.close(reason="interrupted")
        return fixture("run-mid.json")

    verdict = gh.watch(TITLE, DESCRIPTION, poll, stop_on_failure=False)

    # Hours passed with the run still going and nothing here counted them.
    assert seen[-1] - seen[0] > 3 * 3600
    assert len(polls) >= 6
    assert verdict.ending == "interrupted"
    assert verdict.status == "in_progress"


def test_a_newer_run_is_matched_to_the_same_workflow_branch_and_event(monkeypatch):
    payload = fixture("run-mid.json")
    payload["databaseId"] = 32146686161
    asked = []

    def capture(command, seconds=120):
        asked.append(command)
        return 0, json.dumps(
            [
                {
                    "databaseId": 32146699999,
                    "url": "https://github.com/Blockether/vis/actions/runs/32146699999",
                    "displayTitle": "newer push",
                    "status": "in_progress",
                }
            ]
        )

    monkeypatch.setattr(gh, "_capture", capture)

    assert gh.newer_run(payload)["databaseId"] == 32146699999
    assert asked == [
        "gh run list --workflow CI --branch main --event push -L 10 "
        "--json databaseId,url,displayTitle,status,conclusion"
    ]


def test_an_explicit_running_run_still_yields_to_its_replacement(monkeypatch):
    # Regression, session 89177777-0681-498d-8b26-b6d59ea67d75: the release watcher
    # kept a cancelled run open for hours because passing its id disabled replacement checks.
    first = fixture("run-mid.json")
    first["databaseId"] = 32146686161
    replacement = {"databaseId": 32146699999}
    received = {}

    monkeypatch.setattr(gh, "require_gh", lambda: None)
    monkeypatch.setattr(gh, "fetch_run", lambda run_id, repo=None: first)
    monkeypatch.setattr(gh, "repo_of", lambda payload, repo=None: "Blockether/vis")
    monkeypatch.setattr(gh, "job_log", lambda owner, job_id, lines: [])
    monkeypatch.setattr(gh, "newer_run", lambda payload, repo=None: replacement)

    def capture_watch(title, description, poll, log_of=None, superseded_by=None):
        received["superseded_by"] = superseded_by
        return settled(32146686161)

    monkeypatch.setattr(gh, "watch", capture_watch)

    assert gh.gh.watch(32146686161) == settled(32146686161)
    assert received["superseded_by"](first) == replacement


def newer_runs(monkeypatch, rows):
    """Answer every `gh run list` with these rows, newest first."""
    monkeypatch.setattr(
        gh, "_capture", lambda command, seconds=120: (0, json.dumps(rows))
    )


def a_run(run_id, status, conclusion=""):
    return {
        "databaseId": run_id,
        "url": f"https://github.com/Blockether/vis/actions/runs/{run_id}",
        "displayTitle": f"push {run_id}",
        "status": status,
        "conclusion": conclusion,
    }


@pytest.mark.parametrize(
    "job_conclusion, rows, taken",
    [
        # A newer run still queued behind the watched build does not take over.
        ("", [a_run(4, "queued"), a_run(3, "completed", "skipped")], None),
        # A newer run doing work does; the queued one behind it waits its turn.
        ("", [a_run(4, "queued"), a_run(3, "in_progress")], 3),
        ("", [a_run(3, "completed", "success")], 3),
        # Skipped and cancelled runs replace nothing.
        ("", [a_run(3, "completed", "cancelled")], None),
        # A run being cancelled hands over to the newer work, even while that is queued.
        ("cancelled", [a_run(4, "completed", "skipped"), a_run(3, "queued")], 3),
        ("cancelled", [a_run(3, "completed", "skipped")], None),
        # Runs older than the watched one never take over.
        ("cancelled", [a_run(2, "in_progress"), a_run(1, "queued")], None),
    ],
)
def test_only_newer_work_under_way_replaces_the_watched_run(
    monkeypatch, job_conclusion, rows, taken
):
    # Regression, session 32bcc713-cb98-44fb-bda6-ac77f18b7575: a newer Beta Native run
    # still queued behind the watched one ended the watch, so the verdict of the build
    # that was running never arrived.
    watched = {
        "databaseId": 2,
        "workflowName": "Beta Native",
        "headBranch": "main",
        "event": "push",
        "status": "in_progress",
        "conclusion": "",
        "jobs": [
            {
                "name": "build",
                "status": "completed" if job_conclusion else "in_progress",
                "conclusion": job_conclusion,
            }
        ],
    }
    newer_runs(monkeypatch, rows)

    assert (gh.newer_run(watched) or {}).get("databaseId") == taken


@pytest.mark.parametrize("status", ["in_progress", "completed"])
def test_a_run_cancelled_for_newer_work_hands_over_to_it(recorder, monkeypatch, status):
    # Regression, session 32bcc713-cb98-44fb-bda6-ac77f18b7575: a CI run cancelled by a
    # newer push ended the watch as a failed job or a cancelled run, and the model went
    # looking for the newer run by hand.
    cancelled = fixture("run-final.json")
    cancelled.update(
        status=status, conclusion="cancelled" if status == "completed" else ""
    )
    for job in cancelled["jobs"]:
        job.update(status="completed", conclusion="cancelled")
    offered = []
    harvested = []
    monkeypatch.setattr(
        gh, "_harvest_failed_logs", lambda *args: harvested.append(args)
    )

    def superseded_by(payload):
        offered.append(payload)
        return a_run(32146699999, "queued")

    result = gh.watch(
        TITLE, DESCRIPTION, lambda: cancelled, superseded_by=superseded_by
    )

    assert offered == [cancelled]
    assert (result.ending, result.replacement_run_id) == ("superseded", 32146699999)
    # The newer run answers for this one: nothing reads the logs of the jobs it cancelled.
    assert harvested == []
    picture = recorder.picture()
    assert node(picture, "run")["text"] == "Superseded by newer run 32146699999"
    assert node(picture, "links")["links"][-1]["id"] == "newer-run"


def test_a_failed_job_is_reported_while_newer_work_waits(recorder):
    offered = []

    def superseded_by(payload):
        offered.append(payload)
        return a_run(32146699999, "queued")

    result = gh.watch(
        TITLE, DESCRIPTION, lambda: fixture("run-mid.json"), superseded_by=superseded_by
    )

    # A job that failed is the verdict the model needs, whatever is queued after it.
    assert result.ending == "job_failure"
    assert offered == []


def test_a_watch_follows_the_run_that_replaced_the_watched_one(recorder, monkeypatch):
    # Regression, session 32bcc713-cb98-44fb-bda6-ac77f18b7575: a watch that yielded to a
    # newer run answered "superseded", and the model wrapped gh.watch in a loop of its own
    # to follow the replacement to its verdict.
    first = fixture("run-mid.json")
    first["databaseId"] = 32146686161
    first["jobs"] = [
        job
        for job in first["jobs"]
        if gh.tone_of(job["status"], job["conclusion"]) != "error"
    ]
    replacement = fixture("run-final.json")
    replacement["databaseId"] = 32146699999

    def fetch(run_id, repo=None):
        return first if int(run_id) == 32146686161 else replacement

    def newer(payload, repo=None):
        if payload["databaseId"] == 32146686161:
            return a_run(32146699999, "in_progress")
        return None

    monkeypatch.setattr(gh, "require_gh", lambda: None)
    monkeypatch.setattr(gh, "fetch_run", fetch)
    monkeypatch.setattr(gh, "repo_of", lambda payload, repo=None: "Blockether/vis")
    monkeypatch.setattr(gh, "job_log", lambda owner, job_id, lines: failing_log())
    monkeypatch.setattr(gh, "newer_run", newer)

    result = gh.gh.watch(32146686161)

    assert (result.run_id, result.ending, result.conclusion) == (
        32146699999,
        "completed",
        "failure",
    )
    assert result.superseded_run_ids == (32146686161,)
    # Each run keeps its own view: the obsolete one closes, the replacement opens.
    assert [one["op"] for one in recorder.ops() if one["op"] in ("open", "close")] == [
        "open",
        "close",
        "open",
        "close",
    ]


def test_a_replacement_that_cannot_be_opened_is_named_with_the_reason(monkeypatch):
    def fetch(run_id, repo=None):
        if int(run_id) == 32146699999:
            raise RuntimeError(
                "gh run view 32146699999 failed: HTTP 404: Not Found\n(details)"
            )
        return fixture("run-mid.json")

    def one_watch(title, description, poll, log_of=None, superseded_by=None):
        return settled(32146686161, "superseded", replacement_run_id=32146699999)

    monkeypatch.setattr(gh, "require_gh", lambda: None)
    monkeypatch.setattr(gh, "fetch_run", fetch)
    monkeypatch.setattr(gh, "repo_of", lambda payload, repo=None: "Blockether/vis")
    monkeypatch.setattr(gh, "watch", one_watch)

    result = gh.gh.watch(32146686161)

    assert (result.ending, result.replacement_run_id, result.superseded_run_ids) == (
        "superseded",
        32146699999,
        (),
    )
    assert result.error == "gh run view 32146699999 failed: HTTP 404: Not Found"


class BashDouble(Future):
    def poll(self):
        return self.result() if self.done() else None

    def stop(self):
        return self.cancel()

    def wait(self, timeout=None):
        return self.result(timeout=timeout)


def test_capture_does_not_accept_partial_output_from_a_timed_out_process(monkeypatch):
    # Regression, session 9599187b-698c-4724-a8d5-286215fdc63f: a wait timeout
    # is not a successful CLI exit, and the owned process must not survive it.
    operations = []
    output_paths = []

    def start(command, **options):
        path = pathlib.Path(gh.shlex.split(command)[-2])
        path.write_text('{"status": "completed"}')
        output_paths.append(path)

        process = BashDouble()
        cancel = process.cancel

        def stop():
            operations.append("cancel")
            return cancel()

        def timed_wait(timeout):
            operations.append("wait")
            assert timeout == 1
            raise TimeoutError

        process.stop = stop
        process.wait = timed_wait
        return process

    monkeypatch.setattr(gh, "_Bash", start)
    exit_code, text = gh._capture("gh run view 42 --json status", seconds=1)

    assert exit_code != 0
    assert "timed out" in text
    assert operations == ["wait", "cancel"]
    assert all(not path.exists() for path in output_paths)


def test_stop_during_a_cli_request_releases_the_process_and_reports_it(
    recorder, monkeypatch
):
    operations = []
    requested_logs = []
    process = BashDouble()
    original_cancel = process.cancel

    def cancel():
        operations.append("cancel")
        return original_cancel()

    process.cancel = cancel
    native_wait = gh._wait_for_view

    def stop_during_wait(view, seconds):
        recorder.close(reason="interrupted", note="Stop watching")
        return native_wait(view, seconds)

    monkeypatch.setattr(gh, "_wait_for_view", stop_during_wait)
    monkeypatch.setattr(gh, "_Bash", lambda *_args, **_options: process)
    polls = []

    def poll():
        polls.append(True)
        if len(polls) > 1:
            gh._shell("gh run view 42 --json status")
        return fixture("run-mid.json")

    outcome = gh.watch(
        TITLE,
        DESCRIPTION,
        poll,
        lambda job_id, _lines: requested_logs.append(job_id) or ["log"],
        stop_on_failure=False,
    )

    assert outcome.ending == "interrupted"
    assert outcome.human_note == "Stop watching"
    assert operations == ["cancel"]
    assert process.cancelled()
    # The stop releases the running CLI process; the job that had already failed is
    # still asked for, once, after the view is closed.
    assert requested_logs == ["95742028770"]
    assert len(polls) == 2


def test_stop_while_archiving_a_completed_run_returns_the_last_picture(recorder):
    requested = []

    def log_of(job_id, _lines):
        requested.append(job_id)
        if len(requested) == 3:
            recorder.close(reason="interrupted", note="No more logs")
            raise vis.errors.ViewClosed(
                recorder.view_id, reason="interrupted", note="No more logs"
            )
        return [f"log for {job_id}"]

    outcome = gh.watch(TITLE, DESCRIPTION, lambda: fixture("run-final.json"), log_of)

    assert outcome.ending == "interrupted"
    assert outcome.status == "completed"
    assert outcome.human_note == "No more logs"
    assert len(requested) == 3
    assert outcome.failed_logs


def test_stop_during_an_empty_run_nap_does_not_start_another_request(
    recorder, monkeypatch
):
    monkeypatch.setattr(gh, "FAST_TICK_S", 3.0)
    native_wait = gh._wait_for_view
    calls = []

    def stop_during_wait(view, seconds):
        recorder.close(reason="interrupted")
        return native_wait(view, seconds)

    monkeypatch.setattr(gh, "_wait_for_view", stop_during_wait)

    def poll():
        calls.append("poll")
        return {"status": "queued", "jobs": []}

    outcome = gh.watch(
        TITLE,
        DESCRIPTION,
        poll,
        superseded_by=lambda: calls.append("replacement"),
    )

    assert outcome.ending == "interrupted"
    assert calls == ["poll"]
    assert gh._watch_view.get() is None


@pytest.mark.parametrize("exit_code", [0, 7])
@pytest.mark.parametrize("watching", [False, True])
def test_cli_terminal_results_keep_the_exit_status(
    recorder, monkeypatch, exit_code, watching
):
    operations = []

    process = BashDouble()
    process.set_result({"status": "exited", "exit": exit_code})
    original_wait = process.wait

    def observed_wait(timeout):
        operations.append(timeout)
        return original_wait(timeout)

    process.wait = observed_wait
    monkeypatch.setattr(gh, "_Bash", lambda *_args, **_options: process)
    if watching:
        with vis.View.open("CLI test", vis.ui.status("state", "Running")) as view:
            with gh._watch_commands(view):
                result = gh._shell("gh run view 42")
    else:
        result = gh._shell("gh run view 42")
    assert result["exit"] == exit_code
    assert operations == ([] if watching else [120])
    assert gh._watch_view.get() is None


def test_cli_deadline_is_not_extended_by_view_events(recorder, monkeypatch):
    now = [0.0]
    native_wait = gh._wait_for_view
    process = BashDouble()

    def wait_with_changes(view, timeout):
        now[0] += min(0.1, timeout)
        # A surface change wakes each wait but must not renew the CLI deadline.
        recorder.activate("go")
        return native_wait(view, 1)

    monkeypatch.setattr(gh.time, "monotonic", lambda: now[0])
    monkeypatch.setattr(gh, "_wait_for_view", wait_with_changes)
    monkeypatch.setattr(gh, "_Bash", lambda *_args, **_options: process)
    with vis.View.open("CLI test", vis.ui.button("go", "Go")) as view:
        with gh._watch_commands(view):
            exit_code, text = gh._capture("gh run view 42", seconds=0.3)
    assert exit_code == 124
    assert "timed out" in text
    assert now[0] == pytest.approx(0.3)
    assert process.cancelled()
    assert gh._watch_view.get() is None


class _LoginProcess:
    __hash__ = object.__hash__

    def __init__(self, output):
        self.output = output
        self.sent = []
        self.stopped = False

    def logs(self, offset=None, limit=None):
        return {"status": "running", "exit": None, "out": self.output}

    def type(self, text, is_enter=True):
        self.sent.append((text, is_enter))
        return self

    def wait(self, timeout=None):
        return {"status": "exited", "exit": 0, "out": "Authentication complete."}

    def stop(self):
        self.stopped = True
        return True


def test_device_login_keeps_the_oauth_code_inside_human_input(monkeypatch):
    commands = []
    started = []
    asks = []
    status_checks = 0

    process = _LoginProcess(
        "! First copy your one-time code: ABCD-EFGH\n"
        "Press Enter to open https://github.com/login/device in your browser...\n"
    )

    def capture(command, seconds=120):
        nonlocal status_checks
        commands.append(command)
        if command == "gh --version":
            return 0, "gh version 2"
        if command == "gh auth status --hostname github.com":
            status_checks += 1
            if status_checks == 1:
                return 1, "You are not logged into any GitHub hosts."
            return 0, "Logged in to github.com account operator"
        raise AssertionError(command)

    def ask(title, *fields, **options):
        asks.append((title, fields, options))
        return {"authorized": True}

    def start(command, **options):
        started.append(dict(options, command=command))
        return process

    monkeypatch.setattr(gh, "_capture", capture)
    monkeypatch.setattr(gh, "_Bash", start)
    monkeypatch.setattr(gh.vis.hitl, "ask", ask)

    result = gh.gh.login()

    assert result == gh.Account(
        hostname="github.com", is_authenticated=True, was_already_authenticated=False
    )
    assert commands == [
        "gh auth status --hostname github.com",
        "gh --version",
        "gh auth status --hostname github.com",
    ]
    assert started[0]["stdin"] == "tty"
    assert started[0]["command"] == (
        "GH_BROWSER=true gh auth login --hostname github.com "
        "--git-protocol https --web --skip-ssh-key"
    )
    assert process.sent == [("", True)]
    assert len(asks) == 1
    title, fields, options = asks[0]
    rendered = json.dumps(fields)
    assert title == "Sign in to GitHub"
    assert "https://github.com/login/device" in rendered
    assert "ABCD-EFGH" in rendered
    assert "**" not in rendered
    assert "[github.com](" not in rendered
    assert options == {
        "description": "Authorize GitHub CLI without sharing credentials with the model.",
        "submit_label": "I authorized GitHub",
        "cancel_label": "Cancel sign-in",
        "timeout_ms": 0,
    }
    assert "ABCD-EFGH" not in result.hostname
    assert process.stopped is False


def test_login_returns_without_hitl_when_the_cli_is_already_authenticated(monkeypatch):
    monkeypatch.setattr(gh, "_capture", lambda command, seconds=120: (0, "signed in"))
    monkeypatch.setattr(
        gh.vis.hitl,
        "ask",
        lambda *args, **kwargs: (_ for _ in ()).throw(
            AssertionError("unexpected HITL")
        ),
    )

    assert gh.gh.login() == gh.Account(
        hostname="github.com", is_authenticated=True, was_already_authenticated=True
    )
    with pytest.raises(ValueError, match="host name"):
        gh.gh.login("github.com; echo unsafe")


def test_cancelling_device_login_stops_the_waiting_process(monkeypatch):
    class Cancelled:
        reason = "cancelled"

        def __bool__(self):
            return False

    process = _LoginProcess("Code WXYZ-1234 https://github.com/login/device")
    monkeypatch.setattr(
        gh,
        "_capture",
        lambda command, seconds=120: (
            (0, "gh version 2") if command == "gh --version" else (1, "signed out")
        ),
    )
    monkeypatch.setattr(gh, "_Bash", lambda *_args, **_options: process)
    monkeypatch.setattr(gh.vis.hitl, "ask", lambda *args, **kwargs: Cancelled())

    with pytest.raises(gh.GhMissing, match="cancelled by the human"):
        gh.gh.login()

    assert process.stopped is True


def test_missing_auth_uses_login_hitl_before_a_view_opens(recorder, monkeypatch):
    called = []

    def login():
        called.append(True)
        raise gh.GhMissing("GitHub authentication was cancelled by the human")

    monkeypatch.setattr(gh, "_login", login)

    with pytest.raises(gh.GhMissing) as refusal:
        gh.gh.watch(32146686161)

    assert "\n" not in str(refusal.value)
    assert "cancelled by the human" in str(refusal.value)
    assert called == [True]
    assert recorder.said == []


def test_one_public_watcher_routes_pull_request_checks(monkeypatch):
    rows = [
        {"name": "tests", "bucket": "pending", "link": "https://github.com/o/r/runs/2"}
    ]
    received = {}

    monkeypatch.setattr(gh, "require_gh", lambda: None)

    def fetch(pr, repo=None):
        received["fetch"] = (pr, repo)
        return gh.checks_payload(rows, pr)

    def capture(title, description, poll, log_of=None, superseded_by=None):
        received["watch"] = (title, description, poll())
        return "watched"

    monkeypatch.setattr(gh, "fetch_checks", fetch)
    monkeypatch.setattr(gh, "watch", capture)

    assert gh.gh.watch(pr=1421, repo="o/r") == "watched"
    assert received["fetch"] == (1421, "o/r")
    assert received["watch"][:2] == ("Checks · 1421", "Checks on 1421")
    assert not hasattr(gh.gh, "watch_checks")
    with pytest.raises(ValueError, match="either run or pr"):
        gh.gh.watch(run=7, pr=1421)


def test_a_pull_requests_checks_read_as_the_same_run():
    rows = [
        {"name": "lint", "bucket": "pass", "link": "https://github.com/o/r/runs/1"},
        {"name": "tests", "bucket": "pending", "link": "https://github.com/o/r/runs/2"},
        {"name": "build", "bucket": "fail", "link": "https://github.com/o/r/runs/3"},
    ]

    shape = gh.run_shape(gh.checks_payload(rows, "1421"))

    # One mapping, two commands: a check is a job, and its bucket is a job's state.
    assert [one["tone"] for one in shape["rows"]] == ["ok", "running", "error"]
    assert [one["cells"][0] for one in shape["rows"]] == ["lint", "tests", "build"]
    assert shape["is_over"] is False
    assert shape["headline"] == "build failed"
    # A check has no steps, so the check IS the unit the bar counts: 0 of 0 is a dead bar.
    assert (shape["done"], shape["total"]) == (2, 3)

    settled = gh.checks_payload([dict(one, bucket="pass") for one in rows], "1421")
    assert gh.run_shape(settled)["is_over"] is True
    assert gh.run_shape(settled)["tone"] == "ok"

    empty = gh.checks_payload([], "1421")
    assert gh.run_shape(empty)["is_over"] is True
    assert gh.run_shape(empty)["tone"] == "idle"


def test_malformed_github_json_is_a_retryable_poll_failure(monkeypatch):
    monkeypatch.setattr(gh, "_capture", lambda command, seconds=120: (0, "[not-json"))

    with pytest.raises(RuntimeError, match="invalid JSON"):
        gh.fetch_run(42)
    with pytest.raises(RuntimeError, match="invalid JSON"):
        gh.fetch_checks(42)


def test_a_tap_during_the_nap_is_answered_before_the_next_poll(recorder, monkeypatch):
    """Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: a tap waited out the tick.

    The watcher slept the whole three-second tick in one piece and only then read the
    shared selection, so a click on a job row took a tick (eight seconds on a long run)
    plus a GitHub poll before its steps and log appeared.
    """
    monkeypatch.setattr(gh, "FAST_TICK_S", 3.0)
    polls = [fixture("run-mid.json"), fixture("run-final.json")]
    selected = "95742028809"
    events = []
    now = [0.0]
    slept = []

    native_wait = gh._wait_for_view

    def wait_with_selection(view, timeout):
        if not slept:
            now[0] += 0.1
            slept.append(0.1)
            recorder.select("jobs", [selected])
            return native_wait(view, 1)
        now[0] += timeout
        slept.append(timeout)
        return native_wait(view, 0)

    monkeypatch.setattr(gh.time, "monotonic", lambda: now[0])
    monkeypatch.setattr(gh, "_wait_for_view", wait_with_selection)

    def poll():
        events.append("poll")
        return polls.pop(0) if len(polls) > 1 else polls[0]

    def log_of(job_id, lines):
        events.append(f"log {job_id}")
        return [f"log for {job_id}"]

    gh.watch(TITLE, DESCRIPTION, poll, log_of, stop_on_failure=False)

    second_poll = [index for index, one in enumerate(events) if one == "poll"][1]
    assert events.index(f"log {selected}") < second_poll
    # Two event waits: one tap, then the unchanged remainder. No 50 ms slices.
    assert len(slept) == 2
    # GitHub keeps its own cadence: the tap neither polls it nor cuts the tick short.
    assert sum(slept) == pytest.approx(3.0)


def test_runs_lists_recent_runs_as_typed_rows(monkeypatch):
    commands = []

    def capture(command, seconds=120):
        commands.append(command)
        return (
            0,
            json.dumps(
                [
                    {
                        "databaseId": 32146686161,
                        "workflowName": "CI",
                        "headSha": "0123456789abcdef0123456789abcdef01234567",
                        "headBranch": "main",
                        "displayTitle": "docs: release",
                        "event": "push",
                        "status": "completed",
                        "conclusion": "success",
                        "url": "https://github.com/o/r/actions/runs/32146686161",
                        "createdAt": "2026-08-18T14:10:00Z",
                    }
                ]
            ),
        )

    monkeypatch.setattr(gh, "_capture", capture)

    assert gh.gh.runs() == (
        gh.RunSummary(
            run_id=32146686161,
            workflow="CI",
            head_sha="0123456789abcdef0123456789abcdef01234567",
            branch="main",
            title="docs: release",
            event="push",
            status="completed",
            conclusion="success",
            url="https://github.com/o/r/actions/runs/32146686161",
            started_at="2026-08-18T14:10:00Z",
        ),
    )
    assert commands == [f"gh run list -L 10 --json {gh.RUN_LIST_FIELDS}"]
    assert "headSha" in gh.RUN_LIST_FIELDS.split(",")


def test_runs_preserves_missing_head_sha_as_empty(monkeypatch):
    monkeypatch.setattr(
        gh, "_capture", lambda command, seconds=120: (0, '[{"databaseId": 1}]')
    )
    assert gh.gh.runs()[0].head_sha == ""


def test_runs_clamps_limit_and_reports_ghs_own_failure(monkeypatch):
    commands = []

    def capture(command, seconds=120):
        commands.append(command)
        return 1, "gh: rate limit"

    monkeypatch.setattr(gh, "_capture", capture)

    with pytest.raises(RuntimeError, match="gh run list failed: gh: rate limit"):
        gh.gh.runs(repo="o/r", limit=5000)
    assert commands == [f"gh run list --repo o/r -L 50 --json {gh.RUN_LIST_FIELDS}"]


def test_selectors_refuse_everything_that_is_not_one_value():
    with pytest.raises(ValueError, match="run must be a run id or a run URL"):
        gh._run_selector("42; rm -rf /")
    with pytest.raises(ValueError, match="owner/name"):
        gh._repo_flag("o/r; echo no")
    with pytest.raises(ValueError, match="pr must be"):
        gh._pull_selector("1421; echo no")


@pytest.mark.parametrize("pending", ["queued", "pending", "waiting"])
def test_completed_prepare_does_not_finish_a_queued_release(pending):
    # Regression: the Mikrus session showed 100% (8/8) with 15 jobs waiting.
    payload = {
        "status": "pending",
        "jobs": [
            {
                "databaseId": 1,
                "name": "prepare",
                "status": "completed",
                "conclusion": "success",
                "steps": [{"status": "completed", "name": str(i)} for i in range(8)],
            }
        ]
        + [
            {"databaseId": i + 2, "name": f"build {i}", "status": pending, "steps": []}
            for i in range(15)
        ],
    }
    shape = gh.run_shape(payload)
    assert (shape["done"], shape["total"]) == (1, 16)
    assert shape["is_over"] is False
    assert shape["detail"] == "15 jobs queued"
    assert shape["tone"] == "running"


@pytest.mark.parametrize("conclusion", ["skipped", "neutral"])
def test_success_does_not_claim_every_job_passed(conclusion):
    payload = fixture("run-final.json")
    payload["conclusion"] = "success"
    for job in payload["jobs"]:
        job["conclusion"] = "success"
    payload["jobs"][-1]["conclusion"] = conclusion
    shape = gh.run_shape(payload)
    assert shape["headline"] == "Succeeded"
    waiting = next(one for one in shape["score"] if one["id"] == "waiting")
    assert waiting["value_text"] == ("1" if conclusion == "skipped" else "0")


def test_between_steps_does_not_describe_a_finished_step_as_running():
    payload = {
        "status": "in_progress",
        "jobs": [
            {
                "name": "build",
                "status": "in_progress",
                "steps": [
                    {
                        "name": "checkout",
                        "status": "completed",
                        "conclusion": "success",
                        "startedAt": "2026-09-09T08:00:00Z",
                        "completedAt": "2026-09-09T08:00:10Z",
                    }
                ],
            }
        ],
    }
    shape = gh.run_shape(payload, now=gh._timestamp("2026-09-09T08:01:00Z"))
    assert shape["headline"] == "build"
    assert shape["detail"] == "Waiting for next step"


def test_empty_job_list_does_not_claim_to_be_waiting_for_a_runner():
    shape = gh.run_shape({"status": "queued", "jobs": []})
    assert shape["headline"] == "Waiting for job details"
    assert shape["detail"] == "No jobs reported yet"


def test_prompt_calls_use_the_registered_alias():
    # The sandbox binds only `gh.<method>`; bare names in the prompt raised NameError.
    calls = set(re.findall(r"([\w.]+)\(", gh.PROMPT))
    assert calls == {"gh.login", "gh.runs", "gh.watch"}, calls
    assert all(callable(getattr(gh.gh, call.removeprefix("gh."))) for call in calls)
