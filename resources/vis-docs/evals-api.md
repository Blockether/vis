# Evaluations API

`blockether.vis.evals` writes tasks, runs them with Harbor, and reads Harbor job folders on your
computer. The Python functions do not need a gateway. For the steps by hand and what the results
mean, read [Evaluations](evals.md).

## When to use

- **A script must create benchmark tasks.** [Write a task](#write-a-task).
- **A script must run the tasks and score each new round.** [Run the tasks](#run-the-tasks),
  [summarize the round](#summarize-a-round), then [score it](#score-a-round).
- **A script must save all numbers of a round in one file.** [Report a round](#report-a-round).
- **Your dashboard must show why tasks fail.** [Find the failure causes](#find-the-failure-causes).
- **A reviewer labels failed attempts, and you must check the automatic causes.** [Check the
  labels](#check-the-labels).
- **Your release check must block a change that makes the agent worse.** [Compare two
  runs](#compare-two-runs).
- **A report must show the public position of a round.** [Read the leaderboard
  position](#read-the-leaderboard-position).

## Before you start

Install the [Python SDK](python-sdk.md) with Python 3.12 or later. For the Harbor version, the
Vis download, and provider setup, see [Install the tools](evals.md#step-1-install-the-tools).

```bash
python -m pip install vis-agent
```

Run the Python examples in order as one script in an empty folder. Later examples reuse names
that earlier examples set.

## Operations

Run these operations in your script. To score, diagnose, or compare results, give the SDK
summary data. You do not need the job folders or a gateway. The SDK returns typed results.

The `POST /v1/evals/*` routes are deprecated. Existing HTTP calls still work. Replace each
route call with the SDK function in the same row.

The five pure SDK functions use the data that you pass to them. They do not need a gateway
or network access. For the leaderboard, `read_leaderboard` sends a request to Harbor Hub
from your script.

| Task | SDK function | Deprecated gateway method |
|---|---|---|
| Write a task | `write_task(dataset, name, instruction, checks)` | None |
| Run the tasks | `run_tasks(path, model)` | None |
| Report a round | `round_report(jobs_dir, dataset_dir)` | None |
| List the tasks of a dataset | `read_tasks(dataset)` | None |
| Summarize a round | `round_summary(jobs_dir, dataset_dir, model=...)` | None |
| Score a round | `bench_report(summary)` | `client.routes.post_evals_report(body=...)` |
| Find the failure causes | `diagnose(summary, labels, limits)` | `client.routes.post_evals_diagnose(body=...)` |
| Check the cause labels | `cause_check(summary, labels, limits)` | `client.routes.post_evals_labels(body=...)` |
| Check other labels | `agreement(items, ...)` | `client.routes.post_evals_agreement(body=...)` |
| Compare two runs | `compare_cases(baseline, candidate)` | `client.routes.post_evals_compare(body=...)` |
| Read the leaderboard position | `read_leaderboard(package, name, summary)` | `client.routes.post_evals_leaderboard(body=...)` |

## Write a task

```python
from blockether.vis.evals import write_task

task = write_task(
    "tasks",
    "add-function",
    "In m.py add a new function c that returns 3, placed after b. Keep a and b unchanged.",
    {"want": {"m.py": ["def c(", "return 3", "def a(", "def b("]}},
    files={"m.py": "def a():\n    return 1\n\n\ndef b():\n    return 2\n"},
    agent_timeout_sec=300,
)
print(task.name, task.path, task.agent_timeout_sec)
```

`write_task` creates `tasks/add-function` with the [Harbor task
files](evals.md#step-2-write-a-task). If the folder exists, it raises `FileExistsError`. For an
unknown key in `checks`, it raises `ValueError` and suggests the closest known key.

| Argument | Content |
|---|---|
| The instruction | A string, or a list with one string per user message for a [task with several turns](evals.md#write-a-task-with-several-turns). |
| `checks` | The content of `tests/checks.json`. |
| `files` | A map of seed file paths to text. |
| `artifacts` | Workspace files that Harbor copies to the trial folder, such as a [mock extension's call log](evals.md#replace-an-extension-with-a-mock). |
| `filesystem_roots` | A map of root IDs to workspace folders, such as `{"library": "library"}`. The trial registers the roots in `.vis/config.yml`, and the agent finds them with `ls`. See `e2e/py-project-paths`. |
| `test_files` | A map of new file names in `tests/` to text, such as `{"verify.py": source}` for a [`verify` check](evals.md#grade-with-the-rules-of-the-task). |

## Run the tasks

Each trial makes paid model calls. Call `run_tasks` outside a running event loop. It waits for
all trials to finish and returns the job folder.

```python
from blockether.vis.evals import run_tasks

job = run_tasks("tasks", "zai-coding-plan/glm-5.3-flash", jobs_dir="jobs", job_name="first")
print(job)  # jobs/first
```

| Argument | Value |
|---|---|
| `path` | One task folder or a folder of tasks. |
| `model` | A `provider/model` route. |
| `jobs_dir` | Where Harbor writes jobs. Defaults to `jobs`. |
| `job_name` | The job folder name. If omitted, Harbor names it with the time. |
| `attempts` | Trials per task. Defaults to 1. |
| `concurrency` | Trials that run at the same time. Defaults to 1. |
| `agent_options` | Options for the Vis agent. `{"source": "/path/to/vis"}` tests a Vis checkout. `{"native_bin": "/path/to/vis"}` tests a raw native image. |
| `report` | Writes the [round report](#report-a-round) to `vis-report.json` in the job folder. Set `report=False` to skip it. |

`run_tasks` sets `HARBOR_TELEMETRY=off` so Harbor does not send usage data. The example writes
`jobs/first/vis-report.json`. For the other files in `jobs/first`, see [Read the
results](evals.md#step-5-read-the-results).

## Report a round

```python
from pathlib import Path

from blockether.vis.evals import REPORT_FILE, render_report, round_report

full = round_report("jobs/first", "tasks")
print(render_report(full))
for row in full.repeats:
    print(row.k, row.pass_at_k_percent, row.pass_all_k_percent)
print(Path("jobs/first", REPORT_FILE).exists())  # True, run_tasks wrote it
```

`round_report` reads the job folder once and returns a `RoundReport`:

| Field | Content |
|---|---|
| `score` | The [`bench_report`](#score-a-round) result. |
| `repeats` | One row per k with `k`, `tasks`, `pass_at_k_percent`, and `pass_all_k_percent`. |
| `diagnosis` | The [`diagnose`](#find-the-failure-causes) result. Its `label_check` reports agreement for the available cause labels. |
| `judge` | The judge's stage agreement, or `None` without samples from `judge_stages.json`. |

`round_report` raises `FileNotFoundError` if the job folder has no trials. The default cause
labels come from `labels.json` in the job folder. Override the [label and judge paths](evals.md#report-the-round)
with `labels`, `judge_dir`, or `stage_labels`.
`write_report(full, path)` saves the report as JSON.

The repeat rows use the unbiased estimators in [Repeated attempts](evals.md#repeated-attempts).
For your own counts, call `pass_at_k(runs, passed, k)` or `pass_all_k(runs, passed, k)`.

## Summarize a round

```python
import json

from blockether.vis.evals import round_summary

summary = round_summary(job, "tasks", model="zai-coding-plan/glm-5.3-flash")
print(summary["scored_tasks"], summary["solved_tasks"], summary["task_outcomes"])
with open("summary.json", "w") as stream:
    json.dump(summary, stream)
```

`jobs_dir` is one Harbor job folder or a folder of jobs. `dataset_dir` is the path to the folder that contains the task folders. Each task folder contains
a `task.toml`. Without `dataset_dir`, the total includes only tasks that ran.

Set `model` to a model name or `provider/model` route to restrict scoring to that model. The
`trials` array still includes attempts by other models. A finished, verified timeout without a
trajectory counts even without a model match.

The JSON summary includes counts, `task_outcomes`, `agent_limits`, `usage_totals`, and
`repeated_final_errors`. The `trials` array contains one row per attempt. You can [share the
summary without the trial folders](evals.md#how-evaluations-work).

## Score a round

```python
from blockether.vis.evals import bench_report

report = bench_report(summary, "first")
print(report.pass_rate_percent, report.pass_rate_ci95)
print(report.strict_pass_rate_percent, report.detectable_change_points)
```

The result includes [pass rates](evals.md#scores-and-intervals) with 95% intervals, `outcomes`,
and usage. The optional round name affects only the name in the result.

## Find the failure causes

```python
from blockether.vis.evals import agent_limits, diagnose

limits = agent_limits("tasks")
diagnosis = diagnose(summary, None, limits)
for finding in diagnosis.findings:
    print(finding.kind, finding.task_count, finding.title)
```

Each finding has a `kind`, `title`, `task_count`, `share`, `detail`, and `tasks`. The `share` is
relative to the scored tasks.

`limits` maps task names to agent time limits in seconds. If you omit `limits`, `diagnose` uses
`agent_limits` from the summary. Without either source, the result cannot identify an [early
stop](evals.md#failure-causes). The result includes a `label_check` even if you pass no labels.

## Check the labels

```python
from blockether.vis.evals import cause_check, load_labels, save_label

save_label("labels.json", summary, "add-function", "early_stops", "Stopped before the tests.")
labels = load_labels("labels.json")
check = cause_check(summary, labels, limits)
print(check.labelled, check.kappa, check.advice)
```

`save_label` records a person's cause for a failed attempt. The labels file maps trial names to
a `cause` and `note`. A new label replaces the old label for that attempt. Trying to label a
solved attempt raises `ValueError`.

`cause_check` returns `labelled`, `agreement_percent`, `kappa`, Krippendorff `alpha`,
`disagreements`, and `advice`. The advice follows the [kappa
thresholds](evals.md#check-the-causes-with-labels).

For other results, such as a judge's stages, give `agreement` items with the trial name,
automatic result, and human result:

```python
from blockether.vis.evals import agreement

check = agreement(
    [("add-function__a1b2", "write", "verify")],
    source="judge",
    noun="judge stages",
    labeller="a person",
    fix="Correct the judge rubric first.",
)
print(check.kappa, check.advice)
```

The optional `source`, `noun`, `labeller`, and `fix` change only the wording of the advice.

| Function | Use |
|---|---|
| `sample_alpha(samples)` | Takes a map of trial names to one judge's repeated results and returns Krippendorff's alpha. |
| `alpha_advice(alpha)` | Returns advice for the [alpha thresholds](evals.md#check-a-judge). |
| `krippendorff_alpha(units)` | Accepts a list of values per unit, with `None` for a missing value. |

## Compare two runs

For a paid run against a checkout, replace `/path/to/vis` with the checkout path. Use the same
tasks so `compare_cases` can pair them:

```python
from blockether.vis.evals import case_results, compare_cases, read_trials

second = run_tasks(
    "tasks",
    "zai-coding-plan/glm-5.3-flash",
    job_name="second",
    agent_options={"source": "/path/to/vis"},
)
comparison = compare_cases(
    case_results(read_trials(job)),
    case_results(read_trials(second)),
    baseline_name="first",
    candidate_name="second",
    margin_points=5,
)
print(comparison.verdict, comparison.difference_points, comparison.difference_ci95)
```

`case_results` maps each `(task, agent, model)` to its counts of passed and scored trials. The
comparison returns the `verdict`, rates, difference and interval, `routes` tests, `worse` and
`better` cases, and `caveats`. The optional baseline and candidate names appear in error
messages.

`margin_points` is the smallest change that matters to you. Omit it or use a value above 0 and
at most 100. The result echoes the value in `margin_points`.

| Margin | Verdict for a result without a clear change |
|---|---|
| Not given | `no measurable difference` |
| Given | `equivalent`, `not worse`, `not better`, or `inconclusive` |

A `better` or `worse` verdict gets a caveat if the change is or could be smaller than the
margin. To pick an action, read [Decide on a change](evals.md#decide-on-a-change).

## Read the leaderboard position

```python
from blockether.vis.evals import read_leaderboard

board = read_leaderboard("terminal-bench/terminal-bench", "4-0-0", summary, "first")
print(board.title, len(board.rows))
print(board.vis.rank_by_pass_rate, board.vis.rank_range, board.vis.caveats)
```

`read_leaderboard` fetches the board that `package` and `name` select from Harbor Hub. Among the
gateway operations, only this one makes outbound network requests. Without a summary, the result
gives the board `rows` and sets `vis` to `None`.

## Handle errors

```python
try:
    write_task("tasks", "Add Function", "Add c.", {"want": {"m.py": ["def c("]}})
except ValueError as error:
    print(error)  # task name must be lowercase words joined by hyphens: 'Add Function'
```

Check for `ValueError` on invalid values and `FileNotFoundError` when a required folder is
missing. Gateway methods raise `GatewayError` with the HTTP `status` and error `code`.

| Status | Code | Cause |
|---|---|---|
| 400 | `invalid-evals-request` | The body is not a JSON object or a field has the wrong type. The message names the field. |
| 500 | `evals-failed` | The evaluation code stopped with an error. Report it with the request body. |

## Python names by task

Import these names from `blockether.vis.evals`. Use the record types to annotate results that
you pass between modules.

### Failure causes and notes

`evals.CAUSES`, `evals.EARLY_STOP_SHARE`, `evals.NEAR_MISS_RATIO`, `evals.NOTE_LIMIT`,
`evals.BenchReport`, `evals.Diagnosis`, `evals.Finding`, `evals.OutcomeCount`, `evals.TaskNote`,
`evals.TrialLabel`, `evals.agent_limits`, `evals.attempt_cause`, `evals.attempt_outcome`,
`evals.bench_report`, `evals.cause_check`, `evals.diagnose`, `evals.find_trial`,
`evals.latest_trials`, `evals.load_labels`, `evals.save_label`, `evals.summary_attempts`,
`evals.task_note`.

### Compare cases

`evals.CaseChange`, `evals.CaseComparison`, `evals.RouteTest`, `evals.compare_cases`.

### Harbor tasks and trials

`evals.HarborTask`, `evals.HarborTrial`, `evals.RunSummary`, `evals.case_results`,
`evals.read_tasks`, `evals.read_trial`, `evals.read_trials`, `evals.run_tasks`,
`evals.seal_digest`, `evals.seal_round`, `evals.seal_rows`, `evals.split_turns`,
`evals.summarize`, `evals.task_problems`, `evals.write_task`.

### Cause labels and agreement

`evals.ALPHA_RELIABLE`, `evals.ALPHA_TENTATIVE`, `evals.KAPPA_REVIEW`, `evals.KAPPA_TRUST`,
`evals.MIN_LABELS`, `evals.STAGES`, `evals.Agreement`, `evals.agreement`, `evals.alpha_advice`,
`evals.kappa_advice`, `evals.majority`, `evals.sample_agreement`, `evals.sample_alpha`.

### Leaderboard

`evals.LEADERBOARD_URL`, `evals.Leaderboard`, `evals.LeaderboardRow`, `evals.VisStanding`,
`evals.leaderboard_row`, `evals.read_leaderboard`, `evals.standing`.

### Repeated attempts

`evals.RepeatStats`, `evals.repeat_stats`, `evals.task_attempts`.

### Reports

`evals.REPORT_FILE`, `evals.RepeatRow`, `evals.RoundReport`, `evals.render_report`,
`evals.round_report`, `evals.write_report`.

### Round summaries

`evals.RoundSummary`, `evals.UsageTotals`, `evals.round_summary`.

### Stage labels

`evals.StageAgreement`, `evals.StageLabel`, `evals.judge_errors`, `evals.judged_samples`,
`evals.load_stage_labels`, `evals.save_stage_label`, `evals.stage_agreement`.

### Statistics

`evals.benjamini_hochberg`, `evals.cluster_interval`, `evals.cohen_kappa`,
`evals.detectable_change`, `evals.effective_size`, `evals.krippendorff_alpha`,
`evals.mcnemar_exact`, `evals.paired_change`, `evals.pass_all_k`, `evals.pass_at_k`,
`evals.wilson_interval`.

### Trajectories

`evals.FunctionCall`, `evals.Step`, `evals.StepMetrics`, `evals.ToolCall`, `evals.Trajectory`,
`evals.TrajectoryMetrics`, `evals.load_trajectory`, `evals.merge_trajectories`,
`evals.parse_trajectory`.

## See also

- To run evaluations by hand and interpret the results, read [Evaluations](evals.md).
- To install the SDK, connect a client, and handle gateway errors, read [Python
  SDK](python-sdk.md).
- To build a client in another language, read [Build in any
  language](index.md#build-in-any-language).
- To look up tasks, jobs, or the `harbor` command, read the [Harbor
  documentation](https://docs.harborframework.com/).
