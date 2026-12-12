"""gh — watch GitHub Actions live, then give the model one deduplicated diagnostic.

A CI run takes time, and a person wants to WATCH it. The model needs the final jobs, steps, timing
and failed logs, without a repeat of the artifact tree. This extension serves both.

**All GitHub access is the `gh` CLI through the sandbox shell verb.** The extension builds no HTTPS
requests, and it does not read, copy or show a credential to the model. When `gh` is signed out,
private human input handles GitHub's browser device flow before any view opens.

Six nodes answer different questions about a run:

- `run`: what the machine does RIGHT NOW.
- `progress`: how far the steps have got.
- `score`: the outcome counts and the wall clock.
- `jobs`: the jobs.
- `steps`: the timeline of the selected job.
- `links`: where to open the run.

The log is a seventh node, but it is not declared. The extension ADDS it after `run` when a selected
job has something to read, and removes it again when it has nothing. So a phone shows a failure near
the top, not a permanent line about a log that GitHub has not published.

Job rows are controls. By default, all jobs that run at the same time are selected. When no job
runs, the last failed job is selected, or else the last job. A tap replaces that selection in shared
live state. So the extension, the terminal and every Companion agree on the timeline and log below
the jobs.

One status mapping serves all nodes. Each unfinished status is `running`, `success` is `ok`,
`skipped` and `neutral` are `idle`, and each unsuccessful conclusion is `error`. Rows are upserted
by the job's `databaseId`. So a job that changes state keeps its slot, and the eye keeps its place.
Only what CHANGED since the last poll crosses the wire.

GitHub serves a log per JOB, not per run. The REST endpoint `actions/jobs/N/logs` returns 404 while
that job writes, then answers with the whole log when the job ends. So the log pane of a running
selection says only that the log is not published yet. The steps panel shows the current step and
its live elapsed time. If the log pane repeated them, each tick would write a new copy of the same
placeholder into the view's record. The raw log replaces that line when GitHub publishes it.

Temporary CLI, network, malformed JSON, rate-limit and provider failures keep the last good picture.
The run status shows each retry. After three failures in a row, the view settles as failed. So an
outage or a deleted run cannot turn into an infinite watch. A missing job log is never cached as
final.

Newer work for the same workflow, branch and event can replace a run. This occurs when the newer run
starts, or when the watched run is cancelled. Then the obsolete view closes with a link to its
replacement, and the watch continues in a new view of that run. So one watch answers for the work
that still matters. A newer run queued behind the watched one does not take over. A skipped run
never takes over.

Pull-request checks use this same view through the one public watcher. A check set with no checks
settles neutral and does not wait forever.

The model's surface is one `gh` object with `login()`, `runs()` and `watch()`. Every answer is a
typed frozen outcome (`Account`, `RunSummary`, `WatchOutcome`). Jobs, steps and failed-log tails
arrive as structure, and serialization happens at the host boundary only.
"""

import calendar
import json
import os
import re
import shlex
import tempfile
import time
from contextlib import contextmanager
from contextvars import ContextVar
from dataclasses import dataclass, replace

from blockether import vis

# `gh run view --json <these>` is the whole payload the view is built from: one call per poll.
# The released SDK has `vis.Shell`; `vis.Bash` replaces it from the next release.
# Both have the same calls. Remove the fallback after that release.
_Bash = getattr(vis, "Bash", None) or vis.Shell

RUN_FIELDS = "jobs,status,conclusion,workflowName,headBranch,url,displayTitle,number,event,databaseId"

# `gh run list --json <these>` is what `runs()` reads: the identity and state of the
# latest runs, without a watch and without job detail.
RUN_LIST_FIELDS = "databaseId,workflowName,headBranch,headSha,displayTitle,event,status,conclusion,url,createdAt"

# The tick a person watches things move on, and the one a long run settles into. Three seconds is
# the slowest tick a counter still reads as LIVE on; a poll is one `gh run view --json` call, so
# even an hour of watching stays far inside a person's own rate limit.
FAST_TICK_S = 3.0
SLOW_TICK_S = 8.0
BACKOFF_AFTER_S = 300.0
MAX_CONSECUTIVE_POLL_FAILURES = 3

# The latest runs of the watched workflow, branch and event read when looking for the run that
# replaced it: skipped runs share that list and must not hide the one doing the work.
NEWER_RUNS_READ = 10

# The model's copy of a log is a TAIL: the whole log stays in the view's record. The settled tail
# is the engine's own model budget for a log node, so the picture elides nothing; a job that fails
# mid-run says less, because the run is not over and the story is still moving.
LOG_TAIL_LINES = 120
FAILED_TAIL_LINES = 40

# A watch that ends before its run does still owes the model the failure it already saw.
# GitHub publishes a job's log the moment THAT job ends, so a job which has already failed
# can be read while the rest of the matrix is still running. The person who pressed Stop is
# owed a stop, so this closing read is bounded on both sides: this many failed jobs, inside
# this many seconds, and never a single one the retained logs already carry.
CLOSING_LOGS_MAX = 3
CLOSING_LOGS_S = 30.0

_RUNNING_STATES = ("queued", "in_progress", "waiting", "requested", "pending")

# CLI calls belong to the invoking watch, never to another concurrent caller.
_watch_view = ContextVar("gh_watch_view", default=None)


class GhMissing(RuntimeError):
    """`gh` is absent or signed out — the one refusal that happens before a view opens."""


@dataclass(frozen=True)
class Account:
    """GitHub CLI authentication for one host.

    `was_already_authenticated` is True when login() found a valid account and did nothing. It is
    False when this call completed a device flow. The one-time code, the token and gh's own status
    text never cross into the result.
    """

    hostname: str
    is_authenticated: bool
    was_already_authenticated: bool


@dataclass(frozen=True)
class RunSummary:
    """One row of a repository's recent Actions runs, newest first.

    `status` and `conclusion` use GitHub's own spellings: `in_progress` or `completed` for `status`,
    and `success`, `failure`, `cancelled` and so on for `conclusion`. `conclusion` is empty while
    the run is still going. `started_at` is the run's UTC creation timestamp, empty when GitHub did
    not report one. `head_sha` is the full commit SHA, empty when GitHub did not report one.
    """

    run_id: int
    workflow: str
    branch: str
    head_sha: str
    title: str
    event: str
    status: str
    conclusion: str
    url: str
    started_at: str


@dataclass(frozen=True)
class StepOutcome:
    """One step of one job: GitHub's own number, conclusion and name.

    `conclusion` carries the step's STATUS while the step is still queued or
    running, because that is all GitHub has said about it yet.
    """

    number: int | str
    conclusion: str
    name: str


@dataclass(frozen=True)
class JobOutcome:
    """One job of a watched run, with its steps, in the run's own order.

    `job_id` is GitHub's numeric job id, or the job's name when the row came from
    pull-request checks, which have none. `conclusion` carries the job's STATUS
    while it runs. `started_at`/`completed_at` are GitHub UTC timestamps, empty
    when GitHub did not report them.
    """

    job_id: int | str
    name: str
    conclusion: str
    started_at: str
    completed_at: str
    steps: tuple[StepOutcome, ...]


@dataclass(frozen=True)
class FailedLog:
    """The bounded tail of one failed job's published log.

    `lines` end at the job's last `##[error]` marker when it has one — the reason
    a job failed sits above the runner's cleanup noise.
    """

    job_id: str
    lines: tuple[str, ...]


@dataclass(frozen=True)
class WatchOutcome:
    """What one finished watch answers: the run, every job and the failures.

    `ending` tells why the watch ended:

    - `completed`: the run finished.
    - `job_failure`: a job failed while others still run, so `status` stays in progress.
    - `superseded`: a newer run of the same workflow, branch and event took over, but the watch
      could not open it. `error` says why. `replacement_run_id`, `replacement_url` and
      `replacement_title` name the newer run.
    - `poll_failure`: gh stopped answering. `error` carries the first line.
    - `interrupted`: the person watching stopped it. `is_stopped_by_human` says who stopped it, and
      `human_note` carries their words when they left any.

    A watch follows each newer run that replaces the one it watches. So the outcome describes the
    last run it reached, and `superseded_run_ids` lists the runs it left, oldest first. `status` and
    `conclusion` come from the LAST poll. So an interrupted watch describes the run as it stood when
    the view closed. Pull-request checks answer the same shape, with `workflow` = "checks" and no
    numeric `run_id`.
    """

    run_id: int | None
    workflow: str
    branch: str
    status: str
    conclusion: str
    url: str
    ending: str
    jobs: tuple[JobOutcome, ...]
    failed_logs: tuple[FailedLog, ...]
    error: str | None = None
    is_stopped_by_human: bool = False
    human_note: str | None = None
    replacement_run_id: int | None = None
    replacement_title: str = ""
    replacement_url: str = ""
    superseded_run_ids: tuple[int, ...] = ()


# -- the mapping: a `gh run view` payload, read as the eight answers --------------------


def tone_of(status, conclusion):
    """The one tone mapping every node uses: a job's state read as `running`/`ok`/`idle`/`error`."""
    state = str(status or "")
    finished = str(conclusion or "")
    if state in _RUNNING_STATES or (state != "completed" and not finished):
        return "running"
    if finished == "success":
        return "ok"
    if finished in ("skipped", "neutral"):
        return "idle"
    return "error"


def _timestamp(value):
    """A GitHub UTC timestamp as epoch seconds, or None for its zero/invalid sentinel."""
    text = str(value or "")
    if not text or text.startswith("0001-01-01"):
        return None
    try:
        return calendar.timegm(time.strptime(text[:19], "%Y-%m-%dT%H:%M:%S"))
    except ValueError:
        return None


_MONTHS = (
    "Jan",
    "Feb",
    "Mar",
    "Apr",
    "May",
    "Jun",
    "Jul",
    "Aug",
    "Sep",
    "Oct",
    "Nov",
    "Dec",
)


def _display_started(value):
    """A compact, timezone-explicit start instant for the run status detail."""
    instant = _timestamp(value)
    if instant is None:
        return None
    utc = time.gmtime(instant)
    return f"{utc.tm_mday} {_MONTHS[utc.tm_mon - 1]} {utc.tm_year}, {utc.tm_hour:02d}:{utc.tm_min:02d} UTC"


def _wall_time():
    """Current epoch seconds behind a deterministic test seam."""
    return time.time()


def _span(seconds):
    """A duration read at a glance: hours appear only when there are hours."""
    minutes, rest = divmod(max(0, int(seconds)), 60)
    hours, minutes = divmod(minutes, 60)
    if hours:
        return f"{hours}h {minutes:02d}m"
    return f"{minutes}m {rest:02d}s" if minutes else f"{rest}s"


def _elapsed(item, now=None):
    """Elapsed wall time, live when `now` is supplied and the item has not ended yet."""
    began = _timestamp(item.get("startedAt"))
    ended = _timestamp(item.get("completedAt"))
    if began is None or (ended is None and now is None):
        return "·"
    return _span((ended if ended is not None else now) - began)


def _state_text(job):
    return (
        str(job.get("conclusion") or job.get("status") or "").replace("_", " ") or "·"
    )


def _job_id(job, index=0):
    """The stable table address of one job, with the same fallback its row uses."""
    return str(job.get("databaseId") or job.get("name") or index)


def _job_groups(jobs):
    """A GitHub `parent / variant` name becomes one collapsible table parent.

    A parent with a single leg folds too. When it did not, one table carried
    two shapes: folded matrices beside flat rows like `lint / clippy`, which
    were then the only rows still repeating a parent nobody could fold away.
    """
    groups = []
    for job in jobs:
        name = str(job.get("name") or "")
        groups.append(name.rsplit(" / ", 1)[0] if " / " in name else None)
    return groups


def _group_heads(groups, tones):
    """One DECLARED head per matrix parent: where it sorts, and whether a leg failed.

    The head's id is the parent name GitHub already gives every leg, so a row's
    `parent` keeps naming the same group poll after poll. `order` is the order the
    run listed the groups in, declared rather than rediscovered from whichever leg
    happened to arrive first, and a head that holds a failed job says so in its own
    tone — the reader sees the failure without opening the fold.
    """
    heads = {}
    for group, tone in zip(groups, tones, strict=True):
        if not group:
            continue
        head = heads.setdefault(group, {"id": group, "order": len(heads)})
        if tone == "error":
            head["tone"] = "error"
    return list(heads.values())


def default_selected_ids(jobs):
    """All running jobs, else the last failed job, else the last job."""
    running = [
        _job_id(job, index)
        for index, job in enumerate(jobs)
        if str(job.get("status") or "") in _RUNNING_STATES
    ]
    if running:
        return running
    failed = [
        _job_id(job, index)
        for index, job in enumerate(jobs)
        if tone_of(job.get("status"), job.get("conclusion")) == "error"
    ]
    if failed:
        return [failed[-1]]
    return [_job_id(jobs[-1], len(jobs) - 1)] if jobs else []


def _job_steps(job):
    return [step for step in (job.get("steps") or []) if isinstance(step, dict)]


def _job_display(job, group=None):
    """The name a row shows: a matrix variant drops the parent its group already names."""
    name = str(job.get("name") or "?")
    if group and name.startswith(f"{group} / "):
        return name[len(group) + 3 :] or name
    return name


def _selection_name(job, group=None):
    """The name the STATUS uses — parent and variant, joined the way a person says it."""
    variant = _job_display(job, group)
    return f"{group} · {variant}" if group else variant


def _current_step(job):
    """The step a job is ON: the one running, else the one that failed, else the last finished."""
    steps = _job_steps(job)
    for step in steps:
        if str(step.get("status") or "") == "in_progress":
            return step
    for step in reversed(steps):
        if tone_of(step.get("status"), step.get("conclusion")) == "error":
            return step
    for step in reversed(steps):
        if str(step.get("status") or "") == "completed":
            return step
    return None


def _step_tone(step):
    """A STEP's tone, which is not a job's: a step nobody has reached is not running.

    `tone_of` answers for a JOB, where "queued" means the runner is coming and the row
    should read as alive. A job's own step list is different — it names every step the
    workflow declares, so the twenty steps after the one under way are all "queued" and
    painting them as running turns the timeline into a wall of activity around the one
    line that is actually moving.
    """
    status = str(step.get("status") or "")
    if status == "in_progress":
        return "running"
    if status == "completed":
        return tone_of(status, step.get("conclusion"))
    return "idle"


def _job_counts(jobs):
    """Completed jobs over known jobs, including jobs whose steps are not published yet."""
    finished = sum(1 for job in jobs if str(job.get("status") or "") == "completed")
    return finished, len(jobs)


def _run_elapsed(jobs, now=None):
    """How long the RUN has been going: first job to start, last to finish."""
    began = [
        instant
        for instant in (_timestamp(job.get("startedAt")) for job in jobs)
        if instant is not None
    ]
    if not began:
        return "·"
    ends = [_timestamp(job.get("completedAt")) for job in jobs]
    if ends and all(end is not None for end in ends):
        return _span(max(ends) - min(began))
    return "·" if now is None else _span(now - min(began))


def _run_status(payload, jobs, tones, groups, now=None):
    """The status line is the WORK, not the arithmetic.

    Measured on a 97-minute run: `1 of 12 jobs finished` did not change for 23 minutes,
    so the node a person reads first said nothing about what the machine was doing while
    the machine was busy. The step under way is what moves, so the step is what it says —
    and when something has failed, the failure outranks whatever is still running.
    """
    paired = list(zip(jobs, tones, groups, strict=True))
    failed = [(job, group) for job, tone, group in paired if tone == "error"]
    running = [
        (job, group)
        for job, tone, group in paired
        if tone == "running" and str(job.get("status") or "") == "in_progress"
    ]
    if failed:
        job, group = failed[0]
        step = _current_step(job)
        detail = [str(step.get("name") or "?")] if step is not None else []
        took = _elapsed(job, now)
        detail.append(f"failed after {took}" if took != "·" else "failed")
        if len(failed) > 1:
            detail.append(f"{len(failed) - 1} more failed")
        return f"{_selection_name(job, group)} failed", " · ".join(detail)
    if running:
        job, group = running[0]
        step = _current_step(job)
        detail = []
        if step is not None and str(step.get("status") or "") == "in_progress":
            detail.append(str(step.get("name") or "?"))
            moment = _elapsed(step, now)
            if moment != "·":
                detail.append(f"{moment} in this step")
        if not detail:
            detail.append("Waiting for next step" if _job_steps(job) else "starting")
        if len(running) > 1:
            detail.append(f"{len(running) - 1} other jobs running")
        return _selection_name(job, group), " · ".join(detail) or "starting"
    if str(payload.get("status") or "") == "completed":
        passed = sum(1 for tone in tones if tone == "ok")
        ending = str(payload.get("conclusion") or "").replace("_", " ")
        headline = (
            f"All {passed} jobs passed"
            if ending == "success" and passed == len(jobs) and passed
            else (
                "Succeeded"
                if ending == "success"
                else ending.capitalize() or "Finished"
            )
        )
        took = _run_elapsed(jobs, now)
        return (
            headline,
            f"{len(jobs)} jobs · {took}" if took != "·" else f"{len(jobs)} jobs",
        )
    if not jobs:
        return "Waiting for job details", "No jobs reported yet"
    waiting = sum(
        1
        for job, tone, _ in paired
        if tone == "running" and str(job.get("status") or "") != "in_progress"
    )
    return "Waiting for a runner", f"{waiting} jobs queued"


def _span_seconds(item):
    """How long one item took, in seconds, or zero when GitHub never said."""
    began = _timestamp(item.get("startedAt"))
    ended = _timestamp(item.get("completedAt"))
    if began is None or ended is None:
        return 0
    return max(0, int(ended - began))


# The View contract (`view.json`, the steps component) allows at most this many rows.
STEPS_MAX = 200


def _timeline(selected, groups_by_id, is_over, now=None):
    """The selected job's steps, folded to what is happening while the run is LIVE.

    A job has sixty steps and a person watching wants three: the one that just finished,
    the one under way, and the one coming. The rest are named — `5 earlier steps · 2m07s`
    is one idle row that says the time went somewhere — and when the run is OVER nothing
    is folded at all, because the settled picture is where the whole story is read.
    """
    steps = []
    active_step_ids = []
    for job_id, job in selected:
        name = _job_display(job, groups_by_id.get(job_id))
        rows = []
        for index, step in enumerate(_job_steps(job)):
            step_name = str(step.get("name") or "?")
            step_id = f"{job_id}:{step.get('number') or step_name or index}"
            tone = _step_tone(step)
            if str(step.get("status") or "") == "in_progress":
                active_step_ids.append(step_id)
            moment = _elapsed(step, now)
            if tone == "running" and moment != "·":
                step_name = f"{step_name} · {moment}"
            label = f"{name} · {step_name}" if len(selected) > 1 else step_name
            rows.append(
                {
                    "id": step_id,
                    "label": label,
                    "tone": tone,
                    "_seconds": _span_seconds(step),
                }
            )
        here = next(
            (index for index, row in enumerate(rows) if row["id"] in active_step_ids),
            None,
        )
        if is_over or here is None or here < 2:
            steps.extend(
                {key: value for key, value in row.items() if key != "_seconds"}
                for row in rows
            )
            continue
        folded = rows[: here - 1]
        seconds = sum(row["_seconds"] for row in folded)
        steps.append(
            {
                "id": f"{job_id}:earlier",
                "label": "{} earlier {} · {}".format(
                    len(folded), "step" if len(folded) == 1 else "steps", _span(seconds)
                ),
                "tone": "idle",
            }
        )
        steps.extend(
            {key: value for key, value in row.items() if key != "_seconds"}
            for row in rows[here - 1 :]
        )
    return _bounded(steps), active_step_ids


def _bounded(steps):
    """The timeline cut to `STEPS_MAX` rows, with one last row that counts the rest.

    The cut takes plain rows (`ok`, `idle`) from the end first. A failed or running step
    stays, because it is the row a person looks for.
    """
    if len(steps) <= STEPS_MAX:
        return steps
    excess = len(steps) - (STEPS_MAX - 1)
    plain = [index for index, one in enumerate(steps) if one["tone"] in ("ok", "idle")]
    cut = set(plain[-excess:])
    kept = [one for index, one in enumerate(steps) if index not in cut]
    kept = kept[: STEPS_MAX - 1]
    hidden = len(steps) - len(kept)
    return kept + [
        {
            "id": "more",
            "label": "{} more {}".format(hidden, "step" if hidden == 1 else "steps"),
            "tone": "idle",
        }
    ]


def run_shape(payload, selected_ids=None, now=None):
    """Everything the nodes show, derived from one `gh run view --json` payload.

    Pure: `selected_ids=None` applies the live default. Explicit ids are the human's shared
    selection, pruned to jobs that still exist. The same payload and selection always answer the
    same shape. This makes both the mapping and click behavior testable without a network.
    """
    jobs = [job for job in (payload.get("jobs") or []) if isinstance(job, dict)]
    tones = [tone_of(job.get("status"), job.get("conclusion")) for job in jobs]
    groups = _job_groups(jobs)
    indexed = [(_job_id(job, index), job) for index, job in enumerate(jobs)]
    by_id = dict(indexed)
    groups_by_id = {
        job_id: group for (job_id, _), group in zip(indexed, groups, strict=True)
    }
    requested = (
        default_selected_ids(jobs)
        if selected_ids is None
        else [str(one) for one in selected_ids]
    )
    selected_ids = []
    for job_id in requested:
        if job_id in by_id and job_id not in selected_ids:
            selected_ids.append(job_id)
    if not selected_ids and jobs:
        selected_ids = default_selected_ids(jobs)
    selected = [(job_id, by_id[job_id]) for job_id in selected_ids]
    failed = [
        job for job, job_tone in zip(jobs, tones, strict=True) if job_tone == "error"
    ]
    is_over = str(payload.get("status") or "") == "completed"
    headline, detail = _run_status(payload, jobs, tones, groups, now)
    done, total = _job_counts(jobs)
    steps, active_step_ids = _timeline(selected, groups_by_id, is_over, now)
    selection_names = [
        _job_display(job, groups_by_id.get(job_id)) for job_id, job in selected
    ]
    selection_groups = {groups_by_id.get(job_id) for job_id, _ in selected}
    if len(selected) == 1:
        selection = _selection_name(selected[0][1], groups_by_id.get(selected[0][0]))
    elif len(selection_groups) == 1 and None not in selection_groups:
        # Three legs of one matrix are one thing being done three ways: name the parent
        # once and list the variants, the way a person reads the run out loud.
        selection = f"{selection_groups.pop()} · " + " + ".join(selection_names)
    else:
        selection = " + ".join(
            _selection_name(job, groups_by_id.get(job_id)) for job_id, job in selected
        )
    counted = {
        "passed": sum(1 for job_tone in tones if job_tone == "ok"),
        "failed": len(failed),
        "running": sum(
            1 for job in jobs if str(job.get("status") or "") == "in_progress"
        ),
        "queued": sum(
            1
            for job, job_tone in zip(jobs, tones, strict=True)
            if job_tone == "running" and str(job.get("status") or "") != "in_progress"
        ),
        "skipped": sum(1 for job in jobs if job.get("conclusion") == "skipped"),
    }
    return {
        "is_over": is_over,
        "run_url": str(payload.get("url") or ""),
        "headline": headline,
        "detail": detail,
        "tone": tone_of(payload.get("status"), payload.get("conclusion")),
        "done": done,
        "total": total,
        # Four counters, four fixed ids, because a stat is patched by id: what CHANGES
        # is the label. Before anything breaks the question is "how much is moving";
        # after, it is "how much never ran" — and the clock is a counter too, the one
        # answer to "is this normal" that no other node carries.
        "score": [
            {
                "id": "active",
                "value_text": str(counted["failed"] if is_over else counted["running"]),
                # While it runs, the question is how much is moving; once it is over,
                # movement is not a thing that can happen and only the damage counts.
                "label": "failed" if is_over else "running",
                "tone": (
                    ("error" if counted["failed"] else "idle")
                    if is_over
                    else ("running" if counted["running"] else "idle")
                ),
            },
            {
                "id": "passed",
                "value_text": str(counted["passed"]),
                "label": "passed",
                "tone": "ok",
            },
            {
                "id": "waiting",
                "value_text": str(
                    counted["queued"] + (counted["skipped"] if is_over else 0)
                ),
                "label": "unrun" if is_over else "queued",
                "tone": "idle",
            },
            {
                "id": "elapsed",
                "value_text": _run_elapsed(jobs, now),
                "label": "elapsed",
                "tone": "idle",
            },
        ],
        "groups": _group_heads(groups, tones),
        "rows": [
            {
                "id": _job_id(job, index),
                "cells": [
                    _job_display(job, group),
                    _state_text(job),
                    _elapsed(job, now),
                ],
                "tone": job_tone,
                **({"parent": group} if group else {}),
            }
            for index, (job, job_tone, group) in enumerate(
                zip(jobs, tones, groups, strict=True)
            )
        ],
        "selection": selection,
        "selected_ids": selected_ids,
        "steps": steps,
        "active_step_ids": active_step_ids,
        # A run without a URL yet (checks not registered) has nothing to open.
        "links": [
            one
            for one in [
                {
                    "id": "run",
                    "label": "This run",
                    "target": str(payload.get("url") or ""),
                },
            ]
            + [
                {
                    "id": _job_id(job),
                    "label": f"Failed · {job.get('name')}",
                    "target": str(job.get("url") or payload.get("url") or ""),
                }
                for job in failed
            ]
            if one["target"]
        ],
    }


def declared_nodes(shape):
    """The six nodes, declared once from the first poll and addressed by id after that.

    The log is NOT among them. `_show_selection_logs` adds it after `run` when there is something to
    read. So an empty pane never takes the space above the jobs.
    """
    return [
        vis.ui.status(
            "run", shape["headline"], tone=shape["tone"], detail=shape["detail"]
        ),
        # GitHub can report a run before its jobs. No total means indeterminate.
        vis.ui.progress(
            "progress",
            done=shape["done"],
            total=shape["total"] or None,
            label="Jobs finished",
        ),
        vis.ui.stat("score", stats=[dict(one) for one in shape["score"]]),
        vis.ui.table(
            "jobs",
            columns=[
                vis.ui.table.column("job", "Job"),
                vis.ui.table.column("state", "Now"),
                vis.ui.table.column("took", "Took"),
            ],
            groups=[
                vis.ui.table.group(one["id"], tone=one.get("tone"), order=one["order"])
                for one in shape["groups"]
            ],
            rows=[
                vis.ui.table.row(
                    row["id"], row["cells"], tone=row["tone"], parent=row.get("parent")
                )
                for row in shape["rows"]
            ],
            is_selectable=True,
            selected_ids=shape["selected_ids"],
        ),
        vis.ui.steps(
            "steps",
            steps=[dict(one) for one in shape["steps"]],
            label="Timeline",
        ),
        vis.ui.link("links", links=[dict(one) for one in shape["links"]]),
    ]


def push_changes(view, before, after):
    """Patch ONLY what moved between two polls — including shared table selection."""
    if (
        before.get("headline") != after["headline"]
        or before.get("tone") != after["tone"]
        or before.get("detail") != after["detail"]
    ):
        view["run"].set(after["headline"], tone=after["tone"], detail=after["detail"])
    # Empty polls do not erase the last known counts or publish an invalid total=0.
    if after["total"] and (
        before.get("done") != after["done"] or before.get("total") != after["total"]
    ):
        view["progress"].set(done=after["done"], total=after["total"])
    was = {one["id"]: one for one in before.get("score") or []}
    for one in after["score"]:
        if was.get(one["id"]) != one:
            view["score"].set(
                one["id"], one["value_text"], label=one["label"], tone=one["tone"]
            )
    # A group is DECLARED before its legs land: the head owns its order and the tone
    # that says a leg failed, and a declaration merges, so re-toning keeps the rest.
    heads = {one["id"]: one for one in before.get("groups") or []}
    for one in after["groups"]:
        if heads.get(one["id"]) != one:
            view["jobs"].group(one["id"], tone=one.get("tone"), order=one["order"])
    rows = {one["id"]: one for one in before.get("rows") or []}
    # A terminal poll must not archive active rows absent from GitHub's final jobs.
    if after["is_over"] and set(rows) - {row["id"] for row in after["rows"]}:
        view["jobs"].clear()
        rows = {}
    for row in after["rows"]:
        if rows.get(row["id"]) != row:
            view["jobs"].upsert(
                row["id"], row["cells"], tone=row["tone"], parent=row.get("parent")
            )
    steps = {one["id"]: one for one in before.get("steps") or []}
    if before.get("selected_ids") != after["selected_ids"]:
        view["jobs"].select(*after["selected_ids"])
        steps = {}
        view["steps"].clear()
    # The timeline FOLDS while the run is live, so a step can leave it: the rows that
    # went behind `5 earlier steps` are cleared rather than left behind the fold.
    if steps and {one["id"] for one in after["steps"]} < set(steps):
        steps = {}
        view["steps"].clear()
    for step in after["steps"]:
        if steps.get(step["id"]) != step:
            view["steps"].set(step["id"], tone=step["tone"], label=step["label"])
    known = {one["id"] for one in before.get("links") or []}
    for one in after["links"]:
        if one["id"] not in known:
            view["links"].add(one["id"], one["label"], one["target"])


# -- gh, and nothing but gh ------------------------------------------------------------


@contextmanager
def _watch_commands(view):
    """Keep CLI cancellation local to this watch and restore it on every exit."""
    token = _watch_view.set(view)
    try:
        yield
    finally:
        _watch_view.reset(token)


@contextmanager
def _closing_commands():
    """Free the CLI from a view that has ended, so the closing summary can still be read.

    `_shell` refuses to start anything the moment the human stops watching — that is what
    makes Stop immediate, and it must stay that way for the loop. The summary that answers
    the MODEL is gathered after the view is already closed and owns no pane on anybody's
    screen, so it runs outside that veto rather than being cancelled by it.
    """
    token = _watch_view.set(None)
    try:
        yield
    finally:
        _watch_view.reset(token)


def _wait_for_view(view, seconds):
    watch = view.changed()
    try:
        return watch.result(timeout=seconds)
    except TimeoutError:
        return None
    finally:
        watch.cancel()


def _shell_result(handle, seconds):
    return handle.wait(timeout=seconds)


def _shell(command, seconds=120):
    """Wait for the CLI and stop it if the human closes the view or time runs out."""
    view = _watch_view.get()
    if view is not None and view.is_interrupted:
        raise vis.errors.ViewClosed(view.id, reason=view.reason, note=view.note)
    handle = _Bash(command)
    finished = False
    try:
        try:
            if view is None:
                done = _shell_result(handle, seconds)
            else:
                deadline = time.monotonic() + seconds
                while True:
                    if view.is_interrupted:
                        raise vis.errors.ViewClosed(view.id, reason=view.reason, note=view.note)
                    done = handle.poll()
                    if done is not None:
                        break
                    remaining = deadline - time.monotonic()
                    if remaining <= 0:
                        raise TimeoutError()
                    ready = _wait_for_view(view, min(remaining, 0.1))
                    if ready == "closed":
                        view.state()
                        raise vis.errors.ViewClosed(view.id, reason=view.reason, note=view.note)
                    if ready:
                        view.events()
                        view.state()
        except TimeoutError as error:
            raise TimeoutError(
                f"GitHub CLI command timed out after {seconds:g}s"
            ) from error
        if done.get("exit") is None:
            raise RuntimeError("GitHub CLI command ended without an exit status")
        finished = True
        return done
    finally:
        if not finished:
            handle.stop()


def _capture(command, seconds=120):
    """Run `command` with stdout on a file, answering `(exit, text)`.

    A run's JSON and a job's log are both far past what a shell result carries inline, so the
    bytes land on disk and are read back whole rather than through a truncated tail.
    """
    handle, path = tempfile.mkstemp(prefix="vis-gh-", suffix=".out")
    os.close(handle)
    try:
        try:
            done = _shell(f"{command} > {shlex.quote(path)} 2>&1", seconds)
        except TimeoutError as failure:
            return 124, str(failure)
        with open(path, encoding="utf-8", errors="replace") as f:
            return int(done["exit"]), f.read()
    finally:
        os.unlink(path)


def _github_hostname(value):
    """A shell-safe GitHub host name, without accepting a URL or command syntax."""
    hostname = str(value or "").strip().lower()
    if not re.fullmatch(r"[A-Za-z0-9](?:[A-Za-z0-9.-]*[A-Za-z0-9])?", hostname):
        raise ValueError("hostname must be a host name such as github.com")
    return hostname


def _auth_status(hostname="github.com"):
    """Whether GitHub CLI has a valid account for one host, without exposing its status text."""
    hostname = _github_hostname(hostname)
    exit_code, _ = _capture(
        f"gh auth status --hostname {shlex.quote(hostname)}",
        60,
    )
    return exit_code == 0


def _device_authorization(process, hostname, seconds=60):
    """Read the short-lived OAuth device code and URL from a running `gh auth login`."""
    deadline = time.monotonic() + seconds
    ansi = re.compile(r"\x1b\[[0-?]*[ -/]*[@-~]")
    while True:
        state = process.logs(-80)
        text = ansi.sub("", str(state.get("out") or ""))
        code = re.search(r"\b[A-Z0-9]{4}-[A-Z0-9]{4}\b", text)
        url = re.search(r"https://[^\s]+/login/device", text)
        if code and url:
            target = url.group(0)
            if not target.lower().startswith(f"https://{hostname}/"):
                raise GhMissing("GitHub CLI returned an unexpected authorization host")
            return code.group(0), target
        if state.get("status") != "running":
            raise GhMissing(
                "GitHub CLI exited before browser authorization could begin"
            )
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            raise GhMissing("GitHub CLI did not produce a browser authorization code")
        try:
            _shell_result(process, min(1, remaining))
        except TimeoutError:
            pass


def _login(hostname="github.com") -> Account:
    """Authenticate GitHub CLI through private human input and GitHub's browser device flow.

    If already signed in, returns immediately. Otherwise GitHub creates a short-lived code which is
    shown only in a HITL dialog; the human opens GitHub, authorizes the CLI, and confirms there.
    `hostname` defaults to `github.com` and may name a GitHub Enterprise host.
    """
    hostname = _github_hostname(hostname)
    if _auth_status(hostname):
        return Account(
            hostname=hostname, is_authenticated=True, was_already_authenticated=True
        )

    installed, _ = _capture("gh --version", 30)
    if installed != 0:
        raise GhMissing("GitHub CLI is not installed; install `gh`, then ask again")

    quoted = shlex.quote(hostname)
    process = _Bash(
        "GH_BROWSER=true gh auth login "
        f"--hostname {quoted} --git-protocol https --web --skip-ssh-key",
        is_tty=True,
    )
    completed = False
    try:
        code, url = _device_authorization(process, hostname)
        # `gh` pauses before launching its browser helper. The helper is deliberately `true`: HITL
        # is the browser boundary, while Enter lets `gh` begin polling GitHub for authorization.
        process.type("")
        answer = vis.hitl.ask(
            "Sign in to GitHub",
            vis.ui.heading("Authorize GitHub CLI"),
            vis.ui.paragraph(f"Open this address in a browser: {url}"),
            vis.ui.paragraph(f"Enter this one-time code: {code}"),
            vis.ui.paragraph(
                "GitHub will show the requested CLI permissions. Approve them there, then "
                "return here. The code and resulting credential are never sent to the model."
            ),
            vis.ui.checkbox(
                "authorized",
                label="I completed authorization in GitHub",
                is_required=True,
            ),
            description="Authorize GitHub CLI without sharing credentials with the model.",
            submit_label="I authorized GitHub",
            cancel_label="Cancel sign-in",
            timeout_ms=0,
        )
        if not answer:
            reason = str(getattr(answer, "reason", "cancelled") or "cancelled")
            if reason == "cancelled":
                raise GhMissing("GitHub authentication was cancelled by the human")
            raise GhMissing(f"GitHub authentication could not continue: {reason}")

        try:
            finished = _shell_result(process, 300)
        except TimeoutError as error:
            raise GhMissing(
                "GitHub authentication did not finish after human authorization"
            ) from error
        if finished.get("exit") != 0 or not _auth_status(hostname):
            raise GhMissing(
                "GitHub rejected or could not complete browser authentication"
            )
        completed = True
        return Account(
            hostname=hostname, is_authenticated=True, was_already_authenticated=False
        )
    finally:
        if not completed:
            process.stop()


def require_gh():
    """Make sure the default GitHub CLI account exists, and ask the human to sign in when needed."""
    _login()


def _repo_flag(repo):
    """` --repo owner/name` for another repository, refusing every other spelling."""
    if not repo:
        return ""
    if not re.fullmatch(r"[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+", str(repo)):
        raise ValueError(f"repo must look like owner/name, got {repo!r}")
    return f" --repo {repo}"


def _run_selector(value):
    """A run id or a run URL — the only spellings `gh run view` is handed from a caller."""
    text = str(value)
    if re.fullmatch(r"\d+", text):
        return text
    if re.fullmatch(r"https?://[^\s'\"]+", text):
        return shlex.quote(text)
    raise ValueError("run must be a run id or a run URL")


def _pull_selector(value):
    """A pull-request number, branch or URL, without shell syntax in it."""
    text = str(value)
    if re.fullmatch(r"[A-Za-z0-9._/~%-]+", text):
        return shlex.quote(text)
    raise ValueError("pr must be a number, branch, URL, or 'current'")


def fetch_run(run_id, repo=None):
    """One poll: the run as `gh` reports it, or a raised failure carrying gh's own words."""
    exit_code, text = _capture(
        f"gh run view {run_id}{_repo_flag(repo)} --json {RUN_FIELDS}"
    )
    if exit_code != 0:
        raise RuntimeError(f"gh run view {run_id} failed: {text.strip()[:400]}")
    try:
        return json.loads(text)
    except json.JSONDecodeError as failure:
        raise RuntimeError(f"gh run view {run_id} returned invalid JSON") from failure


def newest_run(repo=None):
    """The run id of the newest run on the current branch — what `gh run watch` would pick."""
    exit_code, branch = _capture("git branch --show-current", 30)
    on = (
        f" --branch {shlex.quote(branch.strip())}"
        if exit_code == 0 and branch.strip()
        else ""
    )
    exit_code, text = _capture(
        f"gh run list{_repo_flag(repo)}{on} -L 1 --json databaseId"
    )
    rows = json.loads(text) if exit_code == 0 and text.strip().startswith("[") else []
    if not rows:
        raise RuntimeError(
            f"no GitHub Actions run to watch{on or ''} — push a commit, or pass a run id"
        )
    return rows[0]["databaseId"]


def run_list(repo=None, limit=10):
    """Recent Actions runs, newest first, as typed rows — no view, no watch."""
    count = max(1, min(int(limit), 50))
    exit_code, text = _capture(
        f"gh run list{_repo_flag(repo)} -L {count} --json {RUN_LIST_FIELDS}"
    )
    if exit_code != 0:
        raise RuntimeError(f"gh run list failed: {text.strip()[:400]}")
    try:
        rows = json.loads(text)
    except json.JSONDecodeError as failure:
        raise RuntimeError("gh run list returned invalid JSON") from failure
    return tuple(
        RunSummary(
            run_id=int(row["databaseId"]),
            workflow=str(row.get("workflowName") or "?"),
            branch=str(row.get("headBranch") or ""),
            head_sha=str(row.get("headSha") or ""),
            title=str(row.get("displayTitle") or ""),
            event=str(row.get("event") or ""),
            status=str(row.get("status") or ""),
            conclusion=str(row.get("conclusion") or ""),
            url=str(row.get("url") or ""),
            started_at=str(row.get("createdAt") or ""),
        )
        for row in rows
        if isinstance(row, dict) and row.get("databaseId")
    )


def _is_cancelled(payload):
    """Whether this run stopped because it was cancelled rather than because its work failed."""
    jobs = [job for job in (payload.get("jobs") or []) if isinstance(job, dict)]
    broken = [
        job
        for job in jobs
        if tone_of(job.get("status"), job.get("conclusion")) == "error"
    ]
    if any(str(job.get("conclusion") or "") != "cancelled" for job in broken):
        return False
    return bool(broken) or str(payload.get("conclusion") or "") == "cancelled"


def newer_run(payload, repo=None):
    """The later run of this workflow/branch/event that replaced this run, or None.

    Regression, session 32bcc713-cb98-44fb-bda6-ac77f18b7575: any later run ended the watch, even
    one still queued behind the watched run. So the verdict of the run that was building never
    arrived. A run already cancelled for newer work was reported as a plain cancellation.

    A later run takes over once it is doing work: started, or finished with a verdict of its own.
    One still waiting takes over only from a run being cancelled. Skipped and cancelled runs never
    take over.
    """
    workflow = str(payload.get("workflowName") or "")
    branch = str(payload.get("headBranch") or "")
    event = str(payload.get("event") or "")
    current = payload.get("databaseId")
    if not workflow or not current:
        return None
    flags = f" --workflow {shlex.quote(workflow)}"
    if branch:
        flags += f" --branch {shlex.quote(branch)}"
    if event:
        flags += f" --event {shlex.quote(event)}"
    exit_code, text = _capture(
        f"gh run list{_repo_flag(repo)}{flags} -L {NEWER_RUNS_READ}"
        " --json databaseId,url,displayTitle,status,conclusion"
    )
    if exit_code != 0:
        return None
    try:
        rows = json.loads(text)
    except json.JSONDecodeError:
        return None
    cancelled = _is_cancelled(payload)
    for row in rows if isinstance(rows, list) else []:
        if not isinstance(row, dict):
            continue
        try:
            is_later = int(row.get("databaseId") or 0) > int(current)
        except (TypeError, ValueError):
            continue
        if not is_later or str(row.get("conclusion") or "") in ("skipped", "cancelled"):
            continue
        if cancelled or str(row.get("status") or "") in ("in_progress", "completed"):
            return row
    return None


def log_window(text, lines=LOG_TAIL_LINES):
    """The lines worth showing out of a job's whole log.

    `gh` repeats the job and step name on every line. That is noise in a pane three columns wide, so
    only the timestamped text is kept. A failing job's LAST lines are the runner that cleans up
    orphan processes, and the reason it failed is above them. So when the log carries an `##[error]`
    marker, the window ENDS at the last one. The tail a person reads is then what led to the
    failure, not what happened after it.
    """
    written = [
        line.split("\t")[-1].rstrip() for line in text.splitlines() if line.strip()
    ]
    marked = [at for at, line in enumerate(written) if "##[error]" in line]
    end = marked[-1] + 1 if marked else len(written)
    return written[max(0, end - int(lines)) : end]


def repo_of(payload, repo=None):
    """`owner/name` for the run: the flag when one was given, else read off the run's own URL.

    The log endpoint is addressed by repository, and the payload already carries the run's
    repository. So a watch stays at one `gh` call per poll.
    """
    if repo:
        return str(repo)
    parts = [one for one in str(payload.get("url") or "").split("/") if one]
    at = parts.index("github.com") if "github.com" in parts else -1
    return "/".join(parts[at + 1 : at + 3]) if 0 <= at < len(parts) - 2 else ""


def job_log(repo, job_id, lines=LOG_TAIL_LINES):
    """The tail of ONE job's log the moment that job is over, or None while it is still writing.

    `gh run view --job N --log` answers "run … is still in progress" until the whole RUN completes.
    So a job that failed early used to stay silent until the rest of the matrix finished. The REST
    endpoint is per JOB: 404 while the job runs, the whole log once it ends.
    """
    if not repo or not job_id:
        return None
    exit_code, text = _capture(f"gh api repos/{repo}/actions/jobs/{job_id}/logs", 180)
    if exit_code != 0:
        return None
    return log_window(text, lines)


# -- what the human watches ------------------------------------------------------------


def _tick(since):
    return FAST_TICK_S if since < BACKOFF_AFTER_S else SLOW_TICK_S


def superseded_shape(shape):
    """Settle unfinished snapshot rows when this watch yields to a newer run."""
    settled = dict(shape)
    settled["rows"] = [
        {
            **row,
            "cells": [row["cells"][0], "superseded", row["cells"][2]],
            "tone": "idle",
        }
        if row.get("tone") == "running"
        else row
        for row in shape.get("rows") or []
    ]
    settled["steps"] = [
        {**step, "tone": "idle"} if step.get("tone") == "running" else step
        for step in shape.get("steps") or []
    ]
    settled["active_step_ids"] = []
    # Nothing is running or queued once the run has been handed over: a counter that
    # still says "running 2" is the same stale state the rows were just cleared of.
    settled["score"] = [
        {**stat, "value_text": "0", "tone": "idle"}
        if stat.get("id") in {"active", "waiting"} and stat.get("label") != "failed"
        else stat
        for stat in shape.get("score") or []
    ]
    return settled


def _yield_to(view, shape, newer, log_of, log_cache):
    """Settle this view as handed over to the `newer` run; answers the settled shape."""
    settled = superseded_shape(shape)
    with view.batch():
        push_changes(view, shape, settled)
        view["run"].set(
            f"Superseded by newer run {newer.get('databaseId') or '?'}",
            tone="idle",
            detail="Newer work for this workflow and branch replaced this run",
        )
        _show_selection_logs(view, settled, log_of, log_cache, FAILED_TAIL_LINES)
        target = str(newer.get("url") or "")
        if target:
            view["links"].add("newer-run", "Newer run", target)
    return settled


def _harvest_failed_logs(payload, log_of, cache):
    """Read the tail of every failed job the retained logs do not already carry.

    Regression, session 25a3245c-0c51-4464-a507-2a2a98baa55d: a run whose tests had already
    failed on two platforms was stopped by hand while one job still ran, and the verdict came
    back with `failed_logs` EMPTY — the live selection follows running jobs, so nothing had
    ever asked GitHub for the failures. The model was handed a stopped watch and no reason
    for it, and could only open a second watch. A run that ends on its own archives every
    job's log on the way out; a watch that ends early owes the same answer for what broke.
    """
    if not log_of:
        return
    jobs = [job for job in (payload.get("jobs") or []) if isinstance(job, dict)]
    deadline = time.monotonic() + CLOSING_LOGS_S
    taken = 0
    with _closing_commands():
        for index, job in enumerate(jobs):
            if taken >= CLOSING_LOGS_MAX or time.monotonic() >= deadline:
                return
            if tone_of(job.get("status"), job.get("conclusion")) != "error":
                continue
            job_id = _job_id(job, index)
            if cache.get((job_id, LOG_TAIL_LINES)) or cache.get(
                (job_id, FAILED_TAIL_LINES)
            ):
                continue
            taken += 1
            try:
                _job_log_tail(job_id, FAILED_TAIL_LINES, log_of, cache)
            except (vis.errors.ViewClosed, OSError, RuntimeError, TimeoutError):
                # The CLI is in no state to answer any more. The verdict still goes out,
                # carrying whatever was gathered before it stopped answering.
                return


def _watch_outcome(
    payload, cache, superseded=None, failure=None, view=None, job_failure=False
):
    """One typed CI verdict using retained logs only; `_harvest_failed_logs` fills them."""
    jobs = [job for job in (payload.get("jobs") or []) if isinstance(job, dict)]
    failed = []
    for index, job in enumerate(jobs):
        if tone_of(job.get("status"), job.get("conclusion")) != "error":
            continue
        job_id = _job_id(job, index)
        tail = cache.get((job_id, LOG_TAIL_LINES)) or cache.get(
            (job_id, FAILED_TAIL_LINES)
        )
        if tail:
            failed.append(FailedLog(job_id=_job_id(job, index), lines=tuple(tail)))
    ending = (
        "interrupted"
        if view is not None and view.reason == "interrupted"
        else "superseded"
        if superseded
        else "poll_failure"
        if failure
        else "job_failure"
        if job_failure
        else "completed"
        if str(payload.get("status") or "") == "completed"
        else "interrupted"
    )
    return WatchOutcome(
        run_id=payload.get("databaseId"),
        workflow=str(payload.get("workflowName") or "?"),
        branch=str(payload.get("headBranch") or "?"),
        status=str(payload.get("status") or ""),
        conclusion=str(payload.get("conclusion") or ""),
        url=str(payload.get("url") or ""),
        ending=ending,
        jobs=tuple(
            JobOutcome(
                job_id=job.get("databaseId") or job.get("name") or index,
                name=str(job.get("name") or "?"),
                conclusion=str(job.get("conclusion") or job.get("status") or ""),
                started_at=str(job.get("startedAt") or ""),
                completed_at=str(job.get("completedAt") or ""),
                steps=tuple(
                    StepOutcome(
                        number=step.get("number") or step_index,
                        conclusion=str(
                            step.get("conclusion") or step.get("status") or ""
                        ),
                        name=str(step.get("name") or "?"),
                    )
                    for step_index, step in enumerate(job.get("steps") or [])
                    if isinstance(step, dict)
                ),
            )
            for index, job in enumerate(jobs)
        ),
        failed_logs=tuple(failed),
        error=failure,
        is_stopped_by_human=bool(view.is_from_human) if view is not None else False,
        human_note=view.note if view is not None else None,
        replacement_run_id=superseded.get("databaseId") if superseded else None,
        replacement_title=str(superseded.get("displayTitle") or "")
        if superseded
        else "",
        replacement_url=str(superseded.get("url") or "") if superseded else "",
    )


def _selection_signature(shape):
    """The selected rows and the state that decides whether their logs are ready.

    Deliberately free of anything that TICKS: elapsed time changes every poll, and a
    signature that moved with it rewrote the log pane once per tick.
    """
    rows = {row["id"]: row for row in shape.get("rows") or []}
    return tuple(
        (job_id, rows.get(job_id, {}).get("tone"))
        for job_id in shape.get("selected_ids") or []
    )


def _selected_ids_from_state(state):
    """The jobs table selection a surface last wrote into shared live state."""
    pending = list((state or {}).get("nodes") or [])
    while pending:
        node = pending.pop(0)
        if node.get("id") == "jobs" and node.get("type") == "table":
            return [str(one) for one in node.get("selected_ids") or []]
        pending[0:0] = list(node.get("fields") or [])
    return []


def _job_log_tail(job_id, lines, log_of, cache):
    """One job tail, fetched once for this exact window size."""
    if not log_of:
        return None
    key = (job_id, lines)
    if key not in cache:
        tail = log_of(job_id, lines)
        if tail is not None:
            cache[key] = tail
        return tail
    return cache[key]


def _selection_log_lines(shape, log_of, cache, lines):
    """The raw tail of every selected job GitHub has actually published.

    A running job HAS no log — GitHub publishes it when the job ends — and a pane that
    says so is one line of nothing sitting above the jobs for the forty minutes somebody
    is watching. So a job with nothing to read contributes nothing, the caller drops the
    node when this comes back empty, and the pane exists only while it holds something.

    One selected job needs no heading: the node's own label already names it. Several do,
    and then each tail is introduced by the job it came from.
    """
    rows = {row["id"]: row for row in shape.get("rows") or []}
    picked = []
    for job_id in shape.get("selected_ids") or []:
        row = rows.get(job_id)
        if not row or row["tone"] == "running":
            continue
        tail = _job_log_tail(job_id, lines, log_of, cache)
        if tail:
            picked.append((row["cells"][0], list(tail)))
    if len(picked) == 1:
        return picked[0][1]
    shown = []
    for name, tail in picked:
        shown.append(f"── {name} · log")
        shown.extend(tail)
    return shown


def _log_label(shape):
    """The log node's name: one word for what it is, then what it is a log OF."""
    rows = {row["id"]: row for row in shape.get("rows") or []}
    selected = [
        rows[job_id] for job_id in shape.get("selected_ids") or [] if job_id in rows
    ]
    if not selected:
        return "Log"
    named = " + ".join(row["cells"][0] for row in selected)
    broke = any(row.get("tone") == "error" for row in selected)
    return f"{'Failure' if broke else 'Log'} · {named}"


def _show_selection_logs(view, shape, log_of, cache, lines):
    """Put the selected job's log directly under the status — when there IS one.

    A log node declared with the rest spends most of a run saying that GitHub has not
    published anything yet: one line of nothing, above everything the view was opened
    for. So the pane is ADDED when there is something to read, dropped when there is
    not, and it sits after `run` — on a phone that is where the eye already is when
    something breaks. Its label names the job it belongs to, so a new job is a new node
    rather than a rename, and the callers only reach here when the selection moved.
    """
    with view.batch():
        written = _selection_log_lines(shape, log_of, cache, lines)
        if "output" in view:
            view.drop("output")
        if not written:
            return
        view.add(vis.ui.output("output", label=_log_label(shape)), after="run")
        view["output"].write(*written)


def _archive_selection_snapshots(view, payload, log_of, cache):
    """Finished pictures for every job, without rewriting the live surface.

    The artifact owns these after the watcher exits. They are ordinary live-view
    pictures, so the Companion can switch a selectable table locally while no
    extension process remains to answer a click.
    """
    base = view.state()
    jobs = [job for job in (payload.get("jobs") or []) if isinstance(job, dict)]
    snapshots = []
    for index, job in enumerate(jobs):
        if view.is_interrupted:
            raise vis.errors.ViewClosed(view.view_id, reason=view.reason, note=view.note)
        job_id = _job_id(job, index)
        shape = run_shape(payload, selected_ids=[job_id], now=_wall_time())
        picture = json.loads(json.dumps(base))
        nodes = {node["id"]: node for node in picture.get("nodes") or []}
        nodes["run"].update(
            text=shape["headline"], tone=shape["tone"], detail=shape["detail"]
        )
        nodes["jobs"]["selected_ids"] = [job_id]
        if "steps" in nodes:
            nodes["steps"]["steps"] = [dict(step) for step in shape["steps"]]
        lines = _selection_log_lines(shape, log_of, cache, LOG_TAIL_LINES)
        # A snapshot is materialized by nobody: it must carry every key a live log node
        # has, or the engine refuses the whole ending the moment no pane was live.
        log = vis.ui.output(
            "output",
            label=_log_label(shape),
            lines=lines,
            window_lines=LOG_TAIL_LINES,
            total_lines=len(lines),
        )
        if "output" in nodes:
            nodes["output"].update(log)
        else:
            # The live view only carries a log while one is worth reading; a settled
            # picture of ONE job always is, so the snapshot declares it in the same
            # place the live one would have taken, under the status.
            picture["nodes"].insert(1, log)
        snapshots.append({"node_id": "jobs", "selected_ids": [job_id], "view": picture})
    return snapshots


def _refresh_surface(view, before, after, shown_selection, log_of, cache):
    """Publish one internally consistent picture for a provider poll or selection."""
    fresh_selection = _selection_signature(after)
    with view.batch():
        push_changes(view, before, after)
        if fresh_selection != shown_selection and not after["is_over"]:
            _show_selection_logs(view, after, log_of, cache, FAILED_TAIL_LINES)
    return fresh_selection


def _sync_surface_selection(
    view, payload, shape, manual_selection, log_of, cache, shown_selection
):
    """Apply a surface selection from shared state without waiting for GitHub to answer."""
    selected = _selected_ids_from_state(view.state())
    if selected == shape["selected_ids"]:
        return shape, manual_selection, shown_selection
    manual_selection = selected
    selected = run_shape(payload, selected_ids=manual_selection, now=_wall_time())
    fresh_selection = _refresh_surface(
        view, shape, selected, shown_selection, log_of, cache
    )
    return selected, manual_selection, fresh_selection


def _nap(
    view, seconds, payload, shape, manual_selection, log_of, cache, shown_selection
):
    """Wait out one tick, answering a surface tap the moment it lands.

    GitHub keeps its own cadence; a selection is local shared state, so the steps and
    log a person just asked for are pushed inside the nap rather than a whole tick and
    a poll later. The tick is never cut short — a tap costs no GitHub call.
    """
    deadline = time.monotonic() + seconds
    while True:
        remaining = deadline - time.monotonic()
        if remaining <= 0 or view.is_interrupted:
            return shape, manual_selection, shown_selection
        ready = _wait_for_view(view, remaining)
        if ready == "closed":
            view.state()
            return shape, manual_selection, shown_selection
        if ready:
            view.events()
            shape, manual_selection, shown_selection = _sync_surface_selection(
                view, payload, shape, manual_selection, log_of, cache, shown_selection
            )


def watch(
    title, description, poll, log_of=None, superseded_by=None, *, stop_on_failure=True
):
    """Watch a CI run until it ends or a failed job needs attention.

    Job selection is shared live state. Each tick reads it before it derives the next shape. So a
    Companion tap changes the steps and logs the extension writes. Without a tap, all parallel
    running jobs follow together. Then the last failed job, or else the last job, becomes the
    default.

    A terminal failed job stops the view, even if other matrix legs are still running. Diagnostic
    full-run watches can set `stop_on_failure=False`. A newer run, unavailable GitHub or a human
    Stop also ends this watch. None of them cancels the workflow.
    """
    payload = poll()
    # The run facts answer the last poll whose picture reached the human: a poll that
    # lands after they stop watching describes a moment they never saw.
    published = payload
    shape = run_shape(payload, now=_wall_time())
    began = time.monotonic()
    manual_selection = None
    log_cache = {}
    superseded = None
    unavailable_attempts = 0
    terminal_failure = None
    selection_snapshots = []
    job_failure = False
    with (
        vis.View.open(title, *declared_nodes(shape), description=description) as view,
        _watch_commands(view),
    ):
        try:
            _show_selection_logs(view, shape, log_of, log_cache, FAILED_TAIL_LINES)
            shown_selection = _selection_signature(shape)
            while not shape["is_over"] and (
                not stop_on_failure
                or not any(row["tone"] == "error" for row in shape["rows"])
            ):
                if view.is_interrupted:
                    break
                try:
                    # A host event wakes a selection change without polling the view.
                    shape, manual_selection, shown_selection = _nap(
                        view,
                        _tick(time.monotonic() - began),
                        payload,
                        shape,
                        manual_selection,
                        log_of,
                        log_cache,
                        shown_selection,
                    )
                    if view.is_interrupted:
                        break
                    # Selection is local shared state, not provider data. Apply it BEFORE a
                    # network call so a slow or unavailable GitHub cannot freeze the details.
                    shape, manual_selection, shown_selection = _sync_surface_selection(
                        view,
                        payload,
                        shape,
                        manual_selection,
                        log_of,
                        log_cache,
                        shown_selection,
                    )
                except vis.errors.ViewClosed:
                    break
                if superseded_by:
                    superseded = superseded_by(payload)
                    if superseded:
                        shape = _yield_to(view, shape, superseded, log_of, log_cache)
                        break
                try:
                    payload = poll()
                except RuntimeError as failure:
                    unavailable_attempts += 1
                    message = str(failure).splitlines()[0][:160]
                    if unavailable_attempts >= MAX_CONSECUTIVE_POLL_FAILURES:
                        terminal_failure = message
                        view["run"].set(
                            "Stopped: GitHub remained unavailable",
                            tone="error",
                            detail=message,
                        )
                        break
                    view["run"].set(
                        "GitHub temporarily unavailable; retrying",
                        tone="running",
                        detail=message,
                    )
                    continue
                if unavailable_attempts:
                    unavailable_attempts = 0
                    view["run"].set(
                        shape["headline"], tone=shape["tone"], detail=shape["detail"]
                    )
                try:
                    # Read AFTER the network poll: a tap made while `gh` was answering
                    # must win over the extension's next default-selection patch.
                    selected = _selected_ids_from_state(view.state())
                except vis.errors.ViewClosed:
                    break
                if selected != shape["selected_ids"]:
                    manual_selection = selected
                fresh = run_shape(
                    payload, selected_ids=manual_selection, now=_wall_time()
                )
                shown_selection = _refresh_surface(
                    view, shape, fresh, shown_selection, log_of, log_cache
                )
                shape = fresh
                published = payload
            # Regression, session 32bcc713-cb98-44fb-bda6-ac77f18b7575: a run cancelled for
            # newer work ended the watch as a failed job or a cancelled run, and the model went
            # looking for the newer run by hand. A cancelled run hands over even to a queued one.
            if (
                superseded_by
                and not superseded
                and not terminal_failure
                and not view.is_interrupted
                and _is_cancelled(published)
            ):
                superseded = superseded_by(published)
                if superseded:
                    shape = _yield_to(view, shape, superseded, log_of, log_cache)
            job_failure = (
                stop_on_failure
                and not shape["is_over"]
                and not view.is_interrupted
                and not superseded
                and not terminal_failure
                and any(row["tone"] == "error" for row in shape["rows"])
            )
            if job_failure:
                view["run"].set(
                    "Stopped watching: job failed",
                    tone="error",
                    detail=f"{shape['headline']} · other jobs may still be running",
                )
            if shape["is_over"] and not superseded:
                _show_selection_logs(view, shape, log_of, log_cache, LOG_TAIL_LINES)
                selection_snapshots = _archive_selection_snapshots(
                    view, published, log_of, log_cache
                )
        except vis.errors.ViewClosed:
            # The human stopped watching. The view already holds its verdict, `close` answers
            # it, and `shape` is the last poll that reached them.
            pass
        if terminal_failure:
            view.close(
                reason="failed",
                error=terminal_failure,
                selection_snapshots=selection_snapshots,
            )
        elif superseded:
            view.close(
                reason="superseded",
                selection_snapshots=selection_snapshots,
            )
        elif job_failure:
            view.close(reason="failed", selection_snapshots=selection_snapshots)
        else:
            view.close(selection_snapshots=selection_snapshots)
        # The view is closed, so the person watching already has their stop. What the MODEL
        # is owed is the reason the run broke, and a watch that ended early never asked. A run
        # that newer work replaced owes no such reason: the newer run answers instead.
        if not superseded:
            _harvest_failed_logs(published, log_of, log_cache)
        return _watch_outcome(
            published, log_cache, superseded, terminal_failure, view, job_failure
        )


def _watch_run(run=None, repo=None, pr=None):
    """Resolve which run — or which pull request's checks — this watch is about, then watch it."""
    if run is not None and pr is not None:
        raise ValueError("Choose either run or pr, not both")
    require_gh()
    if pr is not None:
        pull = None if pr == "current" else pr
        first = fetch_checks(pull, repo)
        return watch(
            f"Checks · {pull}" if pull else "Checks",
            str(first.get("displayTitle") or "checks"),
            lambda: fetch_checks(pull, repo),
        )
    run_id = _run_selector(run) if run is not None else newest_run(repo)
    outcome = _watch_one(run_id, repo, fetch_run(run_id, repo))
    left = ()
    # Regression, session 32bcc713-cb98-44fb-bda6-ac77f18b7575: a watch that yielded to a
    # newer run answered "superseded", and the model wrapped this call in a loop of its own
    # to reach the verdict. The run that replaced the watched one is the answer owed.
    while outcome.ending == "superseded" and outcome.replacement_run_id:
        try:
            first = fetch_run(outcome.replacement_run_id, repo)
        except RuntimeError as failure:
            lines = str(failure).strip().splitlines()
            return replace(
                outcome,
                error=lines[0] if lines else "the newer run could not be opened",
                superseded_run_ids=left,
            )
        left += (outcome.run_id,)
        outcome = _watch_one(outcome.replacement_run_id, repo, first)
    return replace(outcome, superseded_run_ids=left)


def _watch_one(run_id, repo, first):
    """Watch one run from its first poll until it ends or a newer run replaces it."""
    title = str(first.get("workflowName") or "GitHub Actions")
    # Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: a live run showed
    # progress and elapsed durations but never the calendar date and time it began.
    # It is an identity fact of the run, so it belongs in the head with the branch
    # and the title — the status line above the jobs is for what is happening NOW.
    described = " · ".join(
        part
        for part in (
            str(first.get("headBranch") or ""),
            str(first.get("displayTitle") or run_id),
            str(first.get("event") or ""),
            (lambda began: f"started {began}" if began else "")(
                _display_started(first.get("startedAt"))
            ),
        )
        if part
    )
    owner = repo_of(first, repo)
    return watch(
        f"{title} · run {run_id}",
        described.strip(" ·"),
        lambda: fetch_run(run_id, repo),
        lambda job_id, lines: job_log(owner, job_id, lines),
        lambda payload: newer_run(payload, repo),
    )


def checks_payload(rows, pull):
    """Read `gh pr checks --json` rows as the run payload the shared view understands."""
    states = {
        "pass": ("completed", "success"),
        "fail": ("completed", "failure"),
        "skipping": ("completed", "skipped"),
        "cancel": ("completed", "cancelled"),
        "pending": ("in_progress", ""),
    }
    jobs = []
    for row in rows or []:
        status, conclusion = states.get(
            str(row.get("bucket") or ""), ("completed", "neutral")
        )
        jobs.append(
            {
                "databaseId": str(row.get("link") or row.get("name") or ""),
                "name": str(row.get("name") or "?"),
                "status": status,
                "conclusion": conclusion,
                "startedAt": row.get("startedAt") or "",
                "completedAt": row.get("completedAt") or "",
                "url": row.get("link") or "",
                "steps": [],
            }
        )
    is_over = all(str(job["status"]) == "completed" for job in jobs)
    failed = [job for job in jobs if job["conclusion"] == "failure"]
    return {
        "jobs": jobs,
        "status": "completed" if is_over else "in_progress",
        "conclusion": ("failure" if failed else "success" if jobs else "neutral")
        if is_over
        else "",
        "workflowName": "checks",
        "headBranch": str(pull or "pull request"),
        "displayTitle": f"Checks on {pull}" if pull else "Checks",
        "url": str((rows or [{}])[0].get("link") or ""),
        "event": "pull_request",
    }


def fetch_checks(pull, repo=None):
    """One poll of `gh pr checks`, mapped into the payload `run_shape` already understands."""
    named = f" {_pull_selector(pull)}" if pull else ""
    command = (
        f"gh pr checks{named}{_repo_flag(repo)} "
        "--json name,state,bucket,startedAt,completedAt,link,workflow"
    )
    exit_code, text = _capture(command)
    # `gh pr checks` exits 8 while checks are pending and 1 when one failed: both are ANSWERS,
    # and only a payload that is not JSON is a failure worth stopping for.
    if not text.strip().startswith("["):
        raise RuntimeError(f"gh pr checks failed: {text.strip()[:400]}")
    try:
        rows = json.loads(text)
    except json.JSONDecodeError as failure:
        raise RuntimeError("gh pr checks returned invalid JSON") from failure
    return checks_payload(rows, pull)


def _login_activity(*, phase, result, **_):
    if phase != "success":
        return None
    status = "Signed in" if result.is_authenticated else "Not signed in"
    return vis.activity.ActivityPresentation(
        "Sign in to GitHub", f"{result.hostname[:80]} · {status}"
    )


def _runs_activity(*, phase, result, **_):
    if phase != "success":
        return None
    return vis.activity.ActivityPresentation(
        "List workflow runs",
        f"{len(result)} runs · showing {min(len(result), 20)}",
        (
            vis.activity.ActivityTable(
                ("Workflow", "Branch", "Commit SHA", "Status"),
                tuple(
                    (
                        run.workflow[:80],
                        run.branch[:80],
                        run.head_sha[:12],
                        (run.conclusion or run.status).replace("_", " ")[:80],
                    )
                    for run in result[:20]
                ),
            ),
        ),
    )


def _watch_activity(*, phase, result, **_):
    if phase != "success":
        return None
    verdict = {
        "superseded": "Newer run took over",
        "poll_failure": "Could not refresh workflow",
        "interrupted": "Stopped watching",
        "job_failure": "Job failed; run still active",
    }.get(result.ending)
    if verdict is None:
        verdict = {"success": "Succeeded", "failure": "Failed"}.get(
            result.conclusion,
            result.conclusion.replace("_", " ").capitalize()
            or "Conclusion unavailable",
        )
    workflow = " ".join(result.workflow.split())[:60] or "Workflow"
    content = []
    if result.superseded_run_ids:
        earlier = ", ".join(str(run_id) for run_id in result.superseded_run_ids)
        noun = "run" if len(result.superseded_run_ids) == 1 else "runs"
        content.append(
            vis.activity.ActivityText(
                f"Followed run {result.run_id} after newer work replaced {noun} {earlier}."
            )
        )
    if result.jobs:
        content.append(
            vis.activity.ActivityTable(
                ("Job", "Status"),
                tuple(
                    (job.name[:80], job.conclusion.replace("_", " ")[:80])
                    for job in result.jobs[:20]
                ),
            )
        )
        if len(result.jobs) > 20:
            content.append(vis.activity.ActivityText(f"Showing 20 of {len(result.jobs)} jobs."))
        content.append(
            vis.activity.ActivityText(
                "Full job details and failed logs remain in the watch result."
            )
        )
    else:
        content.append(vis.activity.ActivityText("No jobs reported."))
    if result.error:
        content.extend(
            (
                vis.activity.ActivityHeading(
                    "Watch error excerpt"
                    if len(result.error.encode()) > 2000
                    else "Watch error"
                ),
                vis.activity.ActivityText(result.error.encode()[:2000].decode(errors="ignore")),
            )
        )
    return vis.activity.ActivityPresentation(
        "Watch workflow",
        f"{workflow} · {verdict} · {len(result.jobs)} jobs",
        tuple(content),
    )


PROMPT = """gh surface active — GitHub through the gh CLI:
  gh.login(hostname="github.com")          sign in through private human input
  gh.runs(repo=None, limit=10)             recent Actions runs, newest first
  gh.watch(run=None, repo=None, pr=None)   one run or PR checks, live, until failure or completion
Each answer is a typed frozen object (Account, RunSummary, WatchOutcome). A watch opens a live view
that the human can watch and stop. Its WatchOutcome holds every job, step and failed-log tail, once.
For a long build or release, check the status once. If the run is still active and there is
no other work to do, give the run link and end the turn. Do not wait in the shell.
If the person asks you to wait, use gh.watch() once. It signs in when needed and
follows a newer run that replaces the watched run.
If the person stops a watch (is_stopped_by_human), do not watch again. Print human_note and answer it."""


ext = vis.Extension(
    "gh",
    description="GitHub through the gh CLI: sign in, list runs, watch Actions live.",
    version="0.3.0",
    kind="integration",
    alias="gh",
    prompt=PROMPT,
)


class Gh:
    """GitHub through the `gh` CLI: sign in, list runs, watch one to its end.

    One transport and one credential path serve everything. That path is the GitHub CLI through the
    sandbox shell verb, with no hand-built HTTPS and no model-visible token. `login` can open a
    private human-input dialog. `runs` and `watch` only read.
    """

    @ext.method(
        tag="mutation",
        activity=vis.activity.Activity(
            label="Sign in to GitHub", show_start=True, render=_login_activity
        ),
    )
    async def login(self, hostname: str = "github.com") -> Account:
        """Authenticate GitHub CLI on one host through GitHub's browser device flow.

        Returns immediately when already signed in. Otherwise, GitHub shows a short-lived code in a
        private human-input dialog. The human opens GitHub, authorizes the CLI and confirms there.
        The model receives only the typed outcome. It never receives the code, the token, the
        account status output or the process transcript. Login also configures HTTPS Git
        credentials.

        `hostname` defaults to `github.com` and can name a GitHub Enterprise host.
        """
        return _login(hostname)

    @ext.method(
        activity=vis.activity.Activity(
            label="List workflow runs", show_start=True, render=_runs_activity
        )
    )
    async def runs(self, repo: str | None = None, limit: int = 10) -> tuple[RunSummary, ...]:
        """List recent Actions runs, newest first, without watching anything.

        Use it to answer "which run is this" and "what ran lately". Each `run_id` is what
        `watch(run=...)` takes. `repo` is `owner/name` for another repository. `limit` is capped at
        50.
        """
        return run_list(repo, limit)

    @ext.method(
        activity=vis.activity.Activity(
            label="Watch workflow", show_start=True, render=_watch_activity
        )
    )
    async def watch(
        self, run: str | int | None = None, repo: str | None = None, pr=None
    ) -> WatchOutcome:
        """What is this CI activity doing, and how did it end? Watch one run or PR checks.

        Opens a live view a person can watch and stop. It polls every three seconds, and every eight
        seconds after five minutes. Job rows are controls. At first, all jobs running in parallel
        are selected. Tap one job to show its steps and output below. The change applies between CLI
        requests.

        Stop stays responsive during requests and stops only the local watcher, never the GitHub
        run. Each request has a deadline, and timeouts are retried as failures.

        The returned WatchOutcome carries the run metadata and every job. Each job has its id,
        outcome, start and end times, and nested steps. Each failed job also has one bounded log
        tail. The outcome never repeats the artifact tree.

        `run` is a run id or URL. Without `run` or `pr`, the newest run on the current branch is
        selected. `pr` is a pull-request number, branch, URL or `"current"`. It watches that PR's
        aggregate checks through the same view. `run` and `pr` are mutually exclusive. `repo` is
        `owner/name` for another repository.

        A newer run of the same workflow, branch and event can replace the watched one. This occurs
        when the newer run starts, or when the watched run is cancelled. Then the watch follows the
        newer run in a new view and answers for the last run it reached. `superseded_run_ids` lists
        the runs it left. A newer run still queued behind the watched one does not take over.

        A failed job also stops the view promptly, even while other jobs are running. The result
        keeps the run's in-progress status and the failed log. A human Stop returns the last
        published run facts and cached failed logs. It fetches nothing more after Stop.
        """
        return _watch_run(run, repo, pr)


gh = Gh()


ext.expose(gh, name="gh")
