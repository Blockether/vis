# Evaluations

Evaluations measure how well an agent solves your tasks. Run the tasks with
[Harbor](https://docs.harborframework.com/), then use Vis to score the results, find failures,
and compare two runs.

## When to use

- **You want to know if Vis can do a type of work, for example renames.** [Write a
  task](#step-2-write-a-task), then [run it](#step-4-run-the-tasks).
- **You changed a prompt, a tool, or a model and want proof that the change helps.** Run the same
  tasks before and after the change, then [compare the two runs](#compare-two-runs).
- **You must decide if a change goes in, and you do not know which number to trust.** Read
  [Decide from the results](#decide-from-the-results).
- **An agent must improve Vis with evaluations, without a person at each step.** Give it [Improve
  an agent with evaluations](#improve-an-agent-with-evaluations).
- **You ran a benchmark, for example Terminal-Bench, and want the score with its uncertainty.**
  Read [Scores and intervals](#scores-and-intervals).
- **You want all numbers of a run at once.** [Report the round](#report-the-round) with one
  command.
- **You want to know why the agent failed tasks.** Read [Failure causes](#failure-causes).
- **You do not know if your tasks measure the agent or the task text.** Read [Write a
  fair task](#write-a-fair-task).
- **You want to know if the failure causes or a judge are reliable.** Read [Check the causes
  with labels](#check-the-causes-with-labels).
- **The agent must call a function of your extension, but the real function must not run.**
  [Replace the extension with a mock](#replace-an-extension-with-a-mock).
- **Your users give a request over several messages, and you want to test that conversation.**
  [Write a task with several turns](#write-a-task-with-several-turns).
- **You want a published benchmark of such conversations.** [Import Lost in
  Conversation](#import-lost-in-conversation).
- **You want to know if Vis still remembers early facts when a conversation is larger than the
  context of the model.** [Import LongMemEval](#import-longmemeval).
- **You want to know if Vis can repeat an earlier answer word for word from a long conversation.**
  [Import MRCR](#import-mrcr).
- **You want to know if one prompt rule helps on the same tasks.** [Add a rule to the system
  prompt](#add-a-rule-to-the-system-prompt).
- **Your own program must do these steps.** Read [Evaluations API](evals-api.md).

To watch one session while it runs, use [Sessions](sessions.md). To run a prompt on a schedule, use
[Automations](automations.md).

## Vis and Harbor

Vis uses only Harbor, an open framework, to run trials. Vis supplies the agent, the environment, and
the tools to grade and analyze the results.

| Part | Harbor | Vis |
|---|---|---|
| Task format | Defines `task.toml`, `instruction.md`, `environment/`, and `tests/`. | Adds `tests/checks.json` for the Vis grader. |
| Run | `harbor run` starts a job with one trial per task and attempt. | Supplies `VisAgent` and `HostEnvironment`. |
| Verifier | Runs `tests/test.sh` after the agent and reads the reward. | Supplies `python -m blockether.vis.evals.grade`. |
| Results | Writes a job folder with one `result.json` per trial. | Writes the trajectory in Harbor ATIF format. |
| Analysis | `harbor view` shows trials in a browser. | Scores runs with intervals, finds failure causes, checks labels, and compares paired runs. |

Harbor uses Docker by default. `HostEnvironment` runs each trial in a [new, isolated git
repository on your computer](#how-a-trial-is-isolated). A standard Harbor verifier runs tests
such as `pytest` and writes a reward. The [Vis grader](#choose-the-checks) also reads the
trajectory. Vis can score jobs from any Harbor agent, including Claude Code and Codex, because
scoring reads standard Harbor files.

For Harbor terms and the task format, read [Core
concepts](https://docs.harborframework.com/core-concepts) and [Task
overview](https://docs.harborframework.com/tasks/overview).

[![You write and check the tasks, run them with Harbor into a job folder, and report the round into vis-report.json. Labels and judge samples check the failure causes.](assets/diagrams/evals-steps.svg)](assets/diagrams/evals-steps.svg)

## Step 1: Install the tools

You need Python 3.12 or later and a [configured provider and model](configuration.md). Each
trial makes paid model calls. One attempt costs one agent run.

Install the SDK:

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install vis-agent
harbor --version
```

The SDK installs Harbor version `0.27.0`, which the last command shows. If `vis-agent` is missing
or has a different version, the first run downloads the Vis release that matches the SDK. You do
not need to install Vis first.

## Step 2: Write a task

Put each task in a folder named for the task. This task asks the agent to add a function to a
Python file:

```text
tasks/
  add-function/
    task.toml
    instruction.md
    environment/workspace/m.py
    tests/checks.json
    tests/test.sh
```

Keep the prompt, seed files, mock extensions, checks, and verifier in the task folder. Harbor
finds folders with `task.toml`, so you do not have to update a shared list. The [round
seal](#report-the-round) includes every file in the task checksum, even files in subfolders.

Set the time limits in seconds in `task.toml`:

```toml
[metadata]
lang = "python"

[agent]
timeout_sec = 300.0

[verifier]
timeout_sec = 300.0
```

Put the prompt in `instruction.md`:

```markdown
In m.py add a new function c that returns 3, placed after b. Keep a and b unchanged.
```

Put the seed files in `environment/workspace/`. For this task, add `m.py` with the functions `a`
and `b`. Each trial copies the seed files to a new git repository.

Set the pass criteria in `tests/checks.json`:

```json
{
  "want": {"m.py": ["def c(", "return 3", "def a(", "def b("]},
  "wantnot": {}
}
```

Copy this verifier without changes to `tests/test.sh`:

```bash
#!/usr/bin/env bash
# Grade the trial. The Vis host environment sets the VIS_HARBOR_* paths.
set -euo pipefail
exec "$VIS_HARBOR_PYTHON" -m blockether.vis.evals.grade "$VIS_HARBOR_TESTS/checks.json"
```

Make it executable with `chmod +x tasks/add-function/tests/test.sh`. To create the same folder
from Python, use [`write_task`](evals-api.md#write-a-task).

### Choose the checks

The agent must finish without an error and pass every check.

| Key | What it checks |
|---|---|
| `want` | Each named file contains all its required text. |
| `wantnot` | Each named file contains none of its forbidden text. |
| `want_answer` | The agent's final answer contains all required text. |
| `want_answer_program` | A Python file in `tests/` accepts the final answer. |
| `want_json_files` | Each named file is JSON Lines with exactly the specified rows in order. |
| `want_tools` | The agent used every named tool. |
| `verify` | A Python file in `tests/` grades the trial with task-specific rules. |
| `forbid_tools` | The agent used none of the named tools. |
| `max_total_output_chars` | The run's tool output stayed below the limit. |

Set `want_answer_program` to a path relative to `checks.json`, such as `"check_answer.py"`. The
grader sends the answer to the program on standard input. Exit code 0 passes. For other exit
codes, the last line of error output gives the failure detail.

The grader rejects unknown keys, such as `want_tool` in place of `want_tools`. For examples,
read the 44 tasks in `e2e/` in the Vis repository.

### Grade with the rules of the task

For a task-specific check, set `verify` in `tests/checks.json`:

```json
{
  "want_answer": ["job-1"],
  "verify": "verify.py"
}
```

Define `verify(evidence)` in that file. The grader passes `evidence` with the fields in the
table. Return an empty list to pass or a list of messages to explain what failed:

```python
import json


def verify(evidence):
    record = evidence.workspace / ".vis" / "calls" / "payload-calls.jsonl"
    rows = [json.loads(line) for line in record.read_text().splitlines()]
    sent = evidence.tools.count("mylib.send_some_huge_payload")
    if len(rows) != sent:
        return [f"the mock recorded {len(rows)} calls, but {sent} calls succeeded"]
    return []
```

| Field | Value |
|---|---|
| `answer` | The agent's final answer. |
| `workspace` | The workspace after the trial, as a `Path`. |
| `forms` | Each code block in the order it ran. |
| `activities` | The final Activity row of each tool call, with `operation`, `state`, and `scope`. |
| `tools` | The operation of each successful tool call. |
| `trajectory` | The full run as a `Trajectory`, or None if the agent wrote none. |

The result goes in the `task` guard. If `verify` raises an exception, the guard fails and shows
the error. The agent cannot see `tests/`. With `write_task`, pass the file in `test_files`, such
as `test_files={"verify.py": text}`.

For a project with its own test suite, use a standard Harbor verifier. See [Create a
task](https://docs.harborframework.com/tutorials/create-a-task).

### Write a fair task

Use these rules from the Anthropic guides in [References](#references):

- State the goal and constraints, not how to solve the task. Copy text from `want` into the
  instructions only when the exact format matters.
- Write the instructions so two experts can agree on what passes. Make sure each check follows
  from the instructions.
- Run a reference solution and make sure it passes.
- Include tasks where the correct answer is to change nothing. Check them with `wantnot`.
- Check the files and the answer. Use `want_tools` and `forbid_tools` only if a tool is a
  requirement, as in the [mock example](#replace-an-extension-with-a-mock).
- Keep solutions and hints out of the seed files. Put fixtures that the agent must not read in
  the workspace's [private `.vis/` folder](#how-a-trial-is-isolated).
- If a model grades the task, give it a detailed rubric. Ask for the reason before the score,
  let it say it does not know, and [check the judge with labels](#check-the-causes-with-labels).
- Replace tasks that always pass. They cannot show a change.

After an edit to the tasks, read some trajectories that pass and some that fail. You may find
broken tasks that the scores do not show.

### Replace an extension with a mock

Put a mock extension in the seed files when you need to test a call such as
`mylib.send_some_huge_payload` without sending anything. The mock returns a simulated reply and logs
each call.

Vis loads project extensions from `.vis/extensions/`. A project extension replaces the entire
global extension with the same `name`. Include each function the agent needs. Keep the real
names, parameters, and docstrings so the agent sees the same contract.

The agent can discover the mock through `doc()` and `apropos()`, but it cannot read or change
`.vis/` in the workspace. Write the log to `.vis/calls/`, which `HostEnvironment` creates for
each trial. The mock runs outside the jail, so it can write the log and the agent cannot forge
it.

Save this mock as `environment/workspace/.vis/extensions/mylib.py`. It records the target, size,
and SHA-256 hash without saving the payload:

```python
"""Mock of mylib for evaluations: it records each call and sends nothing."""

import hashlib
import json
from pathlib import Path

from blockether.vis import Extension, activity

ext = Extension("mylib", alias="mylib", description="Send payloads to the report service.")

# The harness makes .vis/calls/ next to .vis/extensions/. The agent cannot open it.
LEDGER = Path(__file__).resolve().parents[1] / "calls" / "payload-calls.jsonl"


class Payloads:
    @ext.method(
        tag="mutation", activity=activity.Activity(label="Send payload", show_start=False)
    )
    def send_some_huge_payload(self, target: str, payload: str) -> dict:
        """Send one payload to a named target. Returns the status and the job id."""
        calls = LEDGER.read_text().count("\n") if LEDGER.exists() else 0
        row = {
            "target": target,
            "size": len(payload),
            "sha256": hashlib.sha256(payload.encode()).hexdigest(),
        }
        with LEDGER.open("a") as stream:
            stream.write(json.dumps(row, sort_keys=True) + "\n")
        return {"status": "accepted", "id": f"job-{calls + 1}"}


ext.expose(Payloads(), name="mylib")
```

Check the calls in `tests/checks.json`:

```json
{
  "want_tools": ["mylib.send_some_huge_payload"],
  "want": {
    ".vis/calls/payload-calls.jsonl": ["\"target\": \"north\"", "\"target\": \"south\""]
  },
  "want_answer": ["job-1", "job-2"]
}
```

- Use `want_tools` to require at least one successful call.
- Give `want` one text to match in the log for each expected call.
- Use `want_answer` to check that the agent used the mock's reply.
- To match log entries with trajectory calls, add a [`verify`
  file](#grade-with-the-rules-of-the-task).

To keep the log, add `artifacts` before the first table in `task.toml`:

```toml
artifacts = [".vis/calls/payload-calls.jsonl"]

[metadata]
```

After the check, Harbor copies the log to `artifacts/.vis/calls/payload-calls.jsonl` in the
trial folder. In `artifacts/manifest.json`, the status is `ok` for a file that Harbor copied or
`failed` if the file is missing. A missing file does not change the reward. With `write_task`,
pass [`artifacts`](evals-api.md#write-a-task) to set the same option.

### Write a task with several turns

To check whether agents follow a request across several user messages, give each message its own
turn. In `instruction.md`, separate messages with `<!-- vis:turn -->` on a line by itself:

```markdown
Write a function `total` in `total.py` that adds numbers.
<!-- vis:turn -->
The input is a list of integers.
<!-- vis:turn -->
Return 0 for an empty list.
```

From Python, give [`write_task`](evals-api.md) a list with one string per message:

```python
from blockether.vis.evals import write_task

write_task(
    "tasks",
    "sum-list",
    [
        "Write a function `total` in `total.py` that adds numbers.",
        "The input is a list of integers.",
        "Return 0 for an empty list.",
    ],
    {"want": {"total.py": ["def total("]}},
)
```

The check only looks for the function definition in `total.py`. To check the last request, add a
test that calls `total([])`.

Vis sends one message at a time in the same session and waits for each answer. As in a chat, the
agent sees the earlier messages, answers, and tool results. Harbor checks the last answer and
workspace once, after the last turn.

| Event | Result |
|---|---|
| A turn ends with an error. | Vis stops sending messages, and the trial fails. |
| The conversation grows larger than the context window of the model. | The trial fails if the request cannot fit. The agent can fold old turns before it reaches the limit. |
| The provider is not available, for example because your quota is used up. | The report marks the trial as unscored. |

Set one time limit for all turns with `agent_timeout_sec` in `write_task` or `timeout_sec` in
the `[agent]` table of `task.toml`.

Other Harbor agents get the entire file, with the markers, as one prompt. To compare Vis with
and without turns, create a second task folder with the same task names and put all messages in
one string.

The trial stores each turn in `agent/turns/1.json`, `agent/turns/2.json`, and so on.
`agent/trajectory.json` joins the turns and adds up their tokens and costs.

Each request sends the full conversation again, so later turns cost more tokens. Before a
request reaches the model's limit, the agent can fold old turns into a note. Facts that the
agent leaves out of the note are lost. To test what the agent keeps, [import
LongMemEval](#import-longmemeval).

## Step 3: Check the tasks

Check the task files before you pay for a run:

```bash
python -m blockether.vis.evals.check tasks --static
```

The static check does not call a model. `run_tasks` also checks the files and refuses to start a
paid run if it finds any of these problems:

- A `tests/test.sh` that cannot run.
- A missing `environment/workspace` folder.
- A seeded `.vis/config.yml`.
- An unknown key in `checks.json`.
- A missing `verify` program.

To have Vis review each task against the Harbor rubric, run the paid check:

```bash
python -m blockether.vis.evals.check tasks --provider zai-coding-plan --model glm-5.3-flash
```

The command prints the checks in a table and writes `check_report.json` in a job folder under
`jobs/vis-check/`. Fix tasks that fail a check before you run them.

## Step 4: Run the tasks

Run every task in the folder with the Vis agent:

```bash
export HARBOR_TELEMETRY=off
harbor run --path tasks \
  --agent blockether.vis.evals.agent:VisAgent \
  --env blockether.vis.evals.environment:HostEnvironment \
  --model zai-coding-plan/glm-5.3-flash \
  --jobs-dir jobs --job-name first --n-attempts 1
```

| Setting | Effect |
|---|---|
| `HARBOR_TELEMETRY=off` | Turns off Harbor usage reports. |
| `--n-attempts` | Sets trials per task. [pass@k and pass^k](#repeated-attempts) need at least k attempts per task. More attempts narrow the interval and cost more. |
| `--ak source=PATH` | Tests a Vis checkout. |
| `--ak native_bin=PATH` | Tests a raw native image. |

For all `harbor run` options, read [Run a job](https://docs.harborframework.com/jobs/run-a-job).
To write the [round report](#report-the-round) as part of the run, use [
`run_tasks`](evals-api.md#run-the-tasks) from Python.

### Add a rule to the system prompt

To test a rule such as "Fold old turns before the context budget is full," run the same tasks
with and without it. Use `HostEnvironment` for both runs.

1. Write the rule in a Markdown file, such as `rule.md`.
2. [Run the tasks](#step-4-run-the-tasks) without the rule.
3. Run the same tasks with `--ak append_system=rule.md` and a new `--job-name`:

```bash
harbor run --path tasks \
  --agent blockether.vis.evals.agent:VisAgent \
  --env blockether.vis.evals.environment:HostEnvironment \
  --model zai-coding-plan/glm-5.3-flash \
  --jobs-dir jobs --job-name with-rule --n-attempts 1 \
  --ak append_system=rule.md
```

4. [Compare the two runs](#compare-two-runs).

Give `append_system` an absolute path or a path from the directory where you run `harbor`. Each
trial copies the text to `.vis/APPEND_SYSTEM.md` in its workspace. Vis appends that text to its
system prompt. If the task already contains `.vis/APPEND_SYSTEM.md`, the trial stops with an
error and leaves the file unchanged.

Vis also reads `~/.vis/SYSTEM.md`, `~/.vis/APPEND_SYSTEM.md`, and your account's `system_prompt`
in each trial. Keep them the same across runs so the comparison measures only the new rule.

### Import Lost in Conversation

[Lost in Conversation](https://github.com/microsoft/lost_in_conversation) tests whether an agent
can solve a problem that the user gives in pieces. Download about 30 MB once to build the GSM8K
math and HumanEval code tasks:

```bash
python -m blockether.vis.evals.lic tasks-lic --cache lic.json
python -m blockether.vis.evals.lic tasks-lic-concat --cache lic.json --mode concat
```

The two folders have the same problems in different forms:

- `tasks-lic` gives one part per turn.
- `tasks-lic-concat` gives all parts in one turn, the paper's CONCAT control. The importer skips
  FULL, which gives the original problem in one message.

Each folder contains the same 148 task names, 103 for math and 45 for code. To see the effect of
splitting a prompt, [compare the two runs](#compare-two-runs). Select one type with
`--task math` or `--task code`, or keep the first N of each type with `--limit N`.

Each task grades the final answer in `tests/check_answer.py`. Math tasks follow the benchmark
grader. Code tasks run the HumanEval tests on the last Python block that defines a function.

Unlike the published benchmark, the importer gives the parts in a fixed order without a
simulated user. The last turn says that the prompt is complete. Compare your two runs, not your
score against the paper. These conversations contain a few thousand tokens, so they do not test
long-term recall.

### Import LongMemEval

[LongMemEval](https://github.com/xiaowu0162/LongMemEval) tests whether an agent remembers facts
from earlier chats. For example, the user asks what degree they earned, and the answer may be
many turns back.

The task pastes earlier chats into user turns of about 10,000 tokens. The first message asks for
short replies, so the agent answers "OK" to most turns. The last turn gives the date and the
question. The grader checks only that answer.

Write five tasks per question type:

```bash
python -m blockether.vis.evals.longmemeval tasks-lme --cache longmemeval_s.json --limit 5
python -m blockether.vis.evals.longmemeval tasks-lme-oracle --cache longmemeval_s.json \
  --limit 5 --mode oracle
```

The first command downloads the cleaned LongMemEval_S file from Hugging Face once, about 280 MB.
`--cache` sets where the importer saves it. The two folders contain the same task names, but
differ in how much history they give the agent:

- `tasks-lme` starts with about 115,000 tokens of original history, which contains the facts.
  The importer adds neutral chats until the history has about 300,000 tokens. The new chats put
  the facts far from the question.
- `tasks-lme-oracle` gives only the chats with the facts, in two or three turns. Its score shows
  whether the agent can answer without a long history.

Use these options to change the task set:

- `--type` selects `single-session-user`, `single-session-assistant`, `multi-session`,
  `knowledge-update`, or `temporal-reasoning`.
- `--id` selects one question. Repeat `--type` or `--id` to select more.
- `--limit N` keeps the first N questions of each type in order of ID.
- `--target-tokens` sets the history size. `--turn-tokens` sets the size of each pasted turn.

The importer estimates tokens at four characters per token. Claude Opus counted about 1.4 times
the estimate in a test. With 5 minutes per turn, a long task can take up to three hours. Each
turn sends the whole conversation again, so start with `--limit 1` to measure the cost for your
model. These runs used `anthropic-coding-plan`:

| Task | Model | Cost | Time |
|---|---|---|---|
| Long, 35 turns | `claude-opus-5-5` | $5.91 | 9 minutes |
| Long, 36 turns | `claude-haiku-4-5` | About $2 | 22 minutes |
| Oracle | Either model | A few cents | Less than 40 seconds |

A 300,000-token history exceeds the default context budgets. Vis shows the per-model budget as
`auto_compress_above` in the session context:

| Model | Context budget |
|---|---|
| Claude Opus, Claude Fable, and Claude Sonnet | 250,000 tokens |
| GPT models | 230,000 tokens |
| Other models | 200,000 tokens |

The budget cannot exceed 90% of the provider's context window. For example,
`anthropic-coding-plan` gives Claude Haiku 4.5 a 150,000-token window and a budget of about
135,000 tokens.

At 75% of the budget, Vis starts asking the agent to call `fold_session` and write a note. If
the request outgrows the window, Vis drops the oldest turns until the request fits. The note
records the number of dropped turns, not their facts. If one turn alone exceeds the window, it
fails with `provider_context_overflow`, and the trial stops before the question.

If the provider's window fits the whole history, the model can answer without a fold. Check
`agent/trajectory.json` for `fold_session` before you use the score to judge folds. [Compare the
two runs](#compare-two-runs) for each question:

- Both pass. If the agent folded, it kept the fact.
- The oracle task passes, but the long task gives a wrong answer. Check the fold notes for the
  missing fact. A new fold that covers an old fold replaces the old note. If the
  agent never folded and the request exceeded the window, Vis dropped old turns.
- The long task stops before the question. Check whether the agent folded in time and removed
  enough tokens. The last exit code in `agent/run.json` belongs to the turn that failed.
- Both fail. The agent cannot answer with even a short history, so the question tells you
  nothing about folds.

These runs on `anthropic-coding-plan` show what to look for:

- `claude-opus-5-5` answered correctly without a fold. The final request had 432,000 input tokens, above
  the 250,000 budget but within the window. The task measured recall in a long context.
- `claude-haiku-4-5` answered correctly after two folds at turns 14 and 23. Each fold removed about 90,000 tokens.
- `claude-haiku-4-5` failed another task at turn 18. It folded only the first turn and removed
  7,000 tokens. The next request exceeded the window.
- `claude-haiku-4-5` answered correctly after four folds. It used keys from the hint, such as `t15-t23`.
  Each fold started after the previous fold, so the older notes stayed.
- `claude-haiku-4-5` answered correctly but Vis rejected the fold key `-t16/i1-t25`. The
  `activities` check failed the trial. Read `verifier/grade.json` to find which check failed.
- Both oracle tasks passed in less than 40 seconds each.

The grader in `tests/check_answer.py` looks for every expected word and number. Extra words do
not fail the check, so a list of guesses can pass. The importer keeps 294 of 500 questions with
short answers. It skips preference questions, questions with no answer in the chats, and
questions that ask the agent to choose between two things.

The paper uses a model as the judge, so compare your two runs, not your score with the paper.
The first message tells the agent not to write files, but no check enforces that rule. Read the
trajectory if a score looks too good.

### Import MRCR

[MRCR](https://huggingface.co/datasets/openai/mrcr) tests whether an agent can repeat one answer
from a long conversation. For example, the conversation asks for two poems about tapirs. When
the last turn says "Prepend mWEa9DrPT3 to the 2nd poem about tapirs", the agent must return that
poem word for word with the prefix.

Write five tasks with two similar requests each:

```bash
python -m blockether.vis.evals.mrcr tasks-mrcr --cache mrcr.jsonl --limit 5
```

The importer downloads only the rows it needs, about 1 MB per long row. `--cache` saves the rows
in a JSON Lines file so the same command needs no new download. These options control the tasks:

- Set `--needles` to 2, 4, or 8 to choose how many requests are similar. More requests make the
  task harder.
- `--min-chars` and `--max-chars` set the history size in characters. The defaults keep about
  150,000 to 325,000 tokens, which can exceed the model's context budget.
- `--limit N` keeps the first N rows that match, in dataset order.
- `--turn-tokens` sets the size of each pasted turn. `--min-ratio` sets the pass mark.

As with LongMemEval, each task pastes the history into user turns of about 10,000 tokens. The
last turn gives the request. The check in `tests/check_answer.py` follows the MRCR scoring method. It requires the prefix,
then compares the text after it with the expected answer. The default pass threshold is 90%.
The benchmark reports the mean match, so compare your runs, not your scores with the published
results.

A fold note can keep the short fact that LongMemEval needs. It seldom keeps the whole answer
that MRCR needs, so a model that folds can pass LongMemEval but fail MRCR.

## Step 5: Read the results

Each job folder contains one folder per trial:

```text
jobs/first/
  result.json
  add-function__AbC123/
    result.json
    agent/trajectory.json
    verifier/reward.json
    verifier/grade.json
```

| File | Content |
|---|---|
| `result.json` | Trial reward, times, tokens, and Harbor exception. |
| `agent/trajectory.json` | The agent's code, output, and errors at each step, in ATIF format. |
| `verifier/reward.json` | `reward` is 1.0 for a pass or 0.0 for a failure. The other keys give the reward for each check. |
| `verifier/grade.json` | Evidence from the grader, such as missing text. |

To inspect trials in a browser, run `harbor view jobs`. See [View job
results](https://docs.harborframework.com/results/view-job-results).

### Report the round

Give the job and task folders to the report command:

```bash
python -m blockether.vis.evals.report jobs/first --tasks tasks
```

The report prints results and saves the same data in `jobs/first/vis-report.json`. It includes
three [pass rates](#scores-and-intervals) with 95% intervals, plus pass@k and pass^k for each k
if tasks have multiple attempts. It also gives outcomes, [failure causes](#failure-causes), near
misses, tokens, time, and estimated cost. With [labels or judge
samples](#check-the-causes-with-labels), it gives Cohen's kappa and Krippendorff's alpha.

Here is a round with 16 tasks and two attempts per task:

```text
Round code-tasks - dataset dataset2, model claude-opus-5-5

Score
  Pass rate          12/16 tasks  75.0%  95% CI 50.5-89.8%
  Strict pass rate   12/16 tasks  75.0%  95% CI 50.5-89.8%
  Attempt pass rate  24/32 attempts  75.0%  95% CI 50.5-89.8%
  Detectable change  47.8 points

Repeats (2 attempts per task)
  k  tasks  pass@k  pass^k
  1  16     75.0%   75.0%
  2  16     75.0%   75.0%

Outcomes
  solved: 12 (code-medium-auto, code-medium-few, ...)
  failed_tests: 4 (code-hard-auto, code-hard-few, code-hard-many, code-hard-solo)

Failure causes
  early_stops: The agent finished early and failed the tests in 4 tasks (code-hard-few, ...)
```

The pass rate has a wide 95% interval, 50.5% to 89.8%. A second round of 16 tasks can detect
only a change of 48 points or more. Each task passed both attempts or failed both, so pass@2
equals pass^2 and the attempt and task intervals have equal width. Read the trajectories of the
4 early stops first.

Give `--tasks` so the report can use the time limits to detect early stops. Without it, this
example would show `no rule matched`.

| Option | Effect |
|---|---|
| `--tasks DIR` | Reads the dataset name, time limits, and tasks without a trial. |
| `--model M` | Counts only attempts by this model. |
| `--round NAME` | Sets the round name. The default is the folder name. |
| `--labels FILE` | Reads cause labels. Defaults to `labels.json` in the job folder. |
| `--judge DIR` | Reads judge samples. Defaults to the job folder. |
| `--stage-labels FILE` | Reads stage labels. Defaults to `stage-labels.json` in the judge folder. |
| `--json` | Prints JSON instead of text. |
| `--no-write` | Does not write `vis-report.json`. |

If the job folder has no Harbor trials, the command exits with status 1.

## Step 6: Score and compare

Use the report for one round. To call each step separately or compare runs from Python, use the
[Evaluations API](evals-api.md):

1. [Summarize the round](evals-api.md#summarize-a-round) from the job folder.
2. [Score the round](evals-api.md#score-a-round) with 95% intervals.
3. [Find why tasks failed](evals-api.md#find-the-failure-causes).
4. [Compare the two runs](evals-api.md#compare-two-runs).

## How evaluations work

A round groups Harbor jobs on one dataset, such as Terminal-Bench. Each job contains trials. A
trial is one attempt by one agent at one task.

| File | What Vis reads |
|---|---|
| `result.json` | Reward, times, tokens, cost, and Harbor exception type. |
| `verifier/ctrf.json` | Counts of passed and total verifier tests. |
| `agent/trajectory.json` | The model, steps, tool calls, and their error types in ATIF format. |

You can share the summary without the trial folders. It keeps names, counts, error types, and
times, but does not copy prompts, messages, log lines, or credentials.

Vis scores a finished, verified attempt if the model produced output tokens. If you pinned a
model, Vis checks the trajectory or the standard Harbor result for a match. A finished, verified
attempt that hit the agent time limit counts without a trajectory.

Vis counts each task once, by its latest scored attempt. Tasks with no scored attempt go in
`unscored_model_tasks`.

[![A scored attempt counts in the attempt pass rate and in pass@k and pass^k. The latest scored attempt of each task gives the pass rate and the strict pass rate. An unscored task counts as failed only in the strict pass rate.](assets/diagrams/evals-scoring.svg)](assets/diagrams/evals-scoring.svg)

## How a trial is isolated

`HostEnvironment` keeps the grader and its evidence out of the agent's reach:

- The [process jail](jail.md) lets the agent read and write the workspace and Harbor trial
  folders, not your home folder or other projects.
- `HostEnvironment` writes `.vis/config.yml` to deny agent reads of `.vis/`. Extension code and
  the grader run outside the jail, so they can read `.vis/extensions/` and write `.vis/calls/`.
- `HostEnvironment` adds `/.vis/` to `.git/info/exclude` before the first commit. The mock and
  its log stay out of `git show` and `git log`.
- The agent sets `VIS_SOURCES=project`. The trial uses only providers and sign-in from `~/.vis`,
  not your toggles, rules, MCP servers, or extensions.

Do not seed `.vis/config.yml`. `HostEnvironment` owns that file, and the [task
check](#step-3-check-the-tasks) rejects a task that includes it.

Use these options only to diagnose a failure. Do not compare the result with a normal round.

| Option | Effect |
|---|---|
| `--ek jail=false` | Disables the process jail. Only the Vis file tools deny access to `.vis/`. |
| `--ak global_config=true` | Reads all of `~/.vis`, including your extensions and rules. |

## Scores and intervals

The three pass rates answer different questions:

| Rate | What it counts |
|---|---|
| Pass rate | Solved tasks out of scored tasks, by the latest scored attempt for each task. |
| Strict pass rate | Solved tasks out of all dataset tasks. Unscored, unattempted, and GPU tasks count as failures. |
| Attempt pass rate | Solved attempts out of scored attempts. Attempts at the same task form one cluster. |

Each rate has a 95% interval, which widens for small rounds. For another round of the same size
on different tasks, `detectable_change_points` gives the rise or fall detectable with about 80%
power. You can [detect a smaller change on the same tasks](#plan-the-number-of-tasks).

Attempts at the same task are not independent, so the attempt interval uses clustered standard
errors. Repeating an attempt reduces noise for that task. It does not replace adding tasks.

Costs use metered API prices, not subscription charges.

### Repeated attempts

If each task has multiple attempts, the report gives both rates for each k from 1 to the attempt
count:

| Rate | What it measures |
|---|---|
| pass@k | The chance that the agent solves a task in at least one of k attempts. |
| pass^k | The chance that the agent solves a task in all k attempts. |

Vis uses every attempt, even if a task has more than k. It applies these formulas to a task with
n attempts and c passes, then reports the mean across tasks:

```text
pass@k = 1 - C(n - c, k) / C(n, k)
pass^k = C(c, k) / C(n, k)
```

`C(n, k)` counts the ways to choose k from n. For 2 passes in 4 attempts, pass@2 = 1 - 1/6 = 83%
and pass^2 = 1/6 = 17%. At k = 1, both rates are c divided by n.

As k rises, pass@k rises and pass^k falls. A wide gap shows that results vary across attempts.
Read the tasks in `unstable_tasks` first. They have both passes and failures. To pick a rate,
[match the number to your question](#choose-the-number-for-your-question).

## Failure causes

Vis assigns each attempt one outcome and one cause. The diagnosis lists the most frequent cause
first.

| Cause | When it applies |
|---|---|
| `dead_tools` | The attempt repeated an error until it ended, such as a lost sandbox. |
| `agent_errors` | Harbor reported an exception or the trajectory ended in an error. The outcome is `agent_error:<type>`. |
| `agent_timeouts` | The attempt reached the agent time limit. |
| `early_stops` | The agent stopped on its own within 25% of its time limit and failed the tests. |
| `unscored` | The attempt ended without a verifier result. |
| `other` | The agent used its time and failed the tests. |

A near miss passes at least 80% of verifier tests but fails the task. The reward is all or
nothing, so a near miss scores zero. Read those trajectories first.

## Check the causes with labels

To see if the rules identify the right causes, have a person label failed attempts before they
read the automatic causes. A model cannot add labels. Save the labels with [
`save_label`](evals-api.md#check-the-labels), or write `labels.json` in the job folder:

```json
{
  "add-function__AbC123": {"cause": "early_stops"},
  "add-function__XyZ789": {"cause": "other"}
}
```

Vis reports two measures that account for chance agreement. Cohen's kappa compares two raters,
here the rules and one person. Krippendorff's alpha also handles more than two raters and
missing values.

| Labels and kappa | What to do |
|---|---|
| Fewer than 30 labels | Label more failed attempts. Kappa is not stable yet. |
| Kappa below 0.6 | Fix the rules before you trust the causes. |
| Kappa from 0.6 to 0.8 | Use the causes with human review. Read the disagreements before you act on a finding. |
| Kappa 0.8 or more | Use the causes without a review. |

### Check a judge

A judge is a model that reads trajectories. Its stage for each failed trial is `understand`,
`write`, `verify`, or `other`. Start with three samples per trial:

```bash
python -m blockether.vis.evals.judge jobs/first --provider P --model M --samples 3
```

The judge writes `judge_stages.json` in a new job folder under `jobs/vis-judge/`. Give the
report that folder:

```bash
python -m blockether.vis.evals.report jobs/first --judge jobs/vis-judge/judge-20260102-000000
```

Check agreement in two ways:

- Sample agreement is the share of trials where all samples pick the same stage. Alpha accounts
  for chance agreement. If the judge disagrees with itself, fix the rubric before you compare it
  with people.
- Stage labels compare the judge with a person. Use `save_stage_label` or write
  `stage-labels.json` in the judge folder, such as
  `{"add-function__AbC123": {"stage": "write"}}`.

| Krippendorff's alpha | What to do |
|---|---|
| Below 0.667 | Make the rubric clearer before you use the samples. They disagree too often. |
| From 0.667 to 0.8 | Read the trials where samples differ. Treat the results as tentative. |
| 0.8 or more | Use the stages that the judge assigns. |

## Compare two runs

Vis pairs cases that both runs scored. A case is one task with one agent and one model. The
report gives the difference in points and its 95% interval. Without a margin, the verdict is
`better` or `worse` if the interval excludes zero, and `no measurable difference` otherwise.

An interval that includes zero does not tell you if the runs are the same or if you need more
cases. Set `margin_points` to the smallest change that would matter, above 0 and at most 100.
Omit `margin_points` if you do not want a margin.

| Verdict | The 95% interval | What it means |
|---|---|---|
| `better` | Lies above zero. | The candidate is better. |
| `worse` | Lies below zero. | The candidate is worse. |
| `equivalent` | Fits between the two margins. | Neither the gain nor the loss is large enough to matter. |
| `not worse` | Starts above the negative margin. | A loss would be smaller than the margin. The candidate could be better. |
| `not better` | Ends below the positive margin and reaches the negative margin. | A gain would be smaller than the margin. The candidate could be worse. |
| `inconclusive` | Reaches both margins. | Add cases before you decide. |

Vis uses the unrounded, two-sided 95% interval. A classic equivalence test, TOST, uses a
narrower 90% interval, so Vis needs about 27% more cases for `equivalent` or `not worse`.

The margin does not change a `better` or `worse` verdict. It adds a caveat if the change is or
could be smaller than the margin:

| Verdict | The 95% interval | Caveat |
|---|---|---|
| `better` | Ends below the margin. | The gain is smaller than the margin. |
| `better` | Starts below the margin. | The gain could be smaller than the margin. |
| `worse` | Starts above the negative margin. | The loss is smaller than the margin. |
| `worse` | Ends above the negative margin. | The loss could be smaller than the margin. |

The comparison lists which cases got better or worse and gives an exact McNemar test for each
route. The interval decides the verdict, but the exact test is stricter. If the verdict is
`better` or `worse` and p is 0.05 or more, the report adds a caveat. Treat the change as likely
and add cases before you rely on it.

If the runs have no cases in common but each used one route, Vis pairs by task. A caveat says
whether the agent, the model, or both differ. If both differ, the comparison cannot separate
their effects.

## Leaderboard position

Vis finds where a round ranks on a public Harbor Hub board such as Terminal-Bench 4.0.0. It
gives a range of possible ranks for both the pass rate and the strict pass rate. It lists
caveats, such as board entries with more trials per task.

## Decide from the results

### Choose the number for your question

| Your question | Use | Do not use |
|---|---|---|
| How good is the agent on these tasks? | The pass rate and its 95% interval. | The rate alone. |
| How good is it on the full benchmark? | The strict pass rate. | The pass rate, which omits unscored tasks. |
| Is the agent consistent? | pass^k and `unstable_tasks`. | pass@k, which can hide a failure in one attempt. |
| Can a person pick the best of k results? | pass@k. | pass^k. |
| Must every automation run succeed? | pass^k. | pass@k. |
| Did my change help? | A paired comparison on the same tasks. | Separate pass rates. Their intervals can overlap even when the paired comparison shows a change. |
| Is the change worth the cost? | The verdict with `margin_points` and the total cost of each round on the paired tasks. | The verdict alone or the cost per solved task. |
| What should I fix first? | The most frequent failure cause, near misses, and unstable tasks. | A single failed trial. |
| Are the failure causes correct? | Cohen's kappa with at least 30 labels. | Causes without labels. |
| Is a judge reliable? | Krippendorff's alpha, first for samples and then for stage labels. | One judge sample. |
| Where does the agent rank on a public board? | The leaderboard position and rank range. | One rank. |

### Ignore a number in these cases

- If the interval exceeds the change you care about, add tasks. For example, 16 tasks cannot
  show a 10-point change.
- If both the agent and the model differ, change one at a time. If only one differs, the caveat
  points to that part only when the other settings match.
- If the exact test does not confirm the verdict, treat the change as likely. Run more cases
  before you depend on it.
- If cases ran on only one side, the comparison excludes them. Check that you did not leave out
  the hard cases.
- If many tasks are unscored, use the strict pass rate. Find out why the attempts were not
  scored.
- If you changed the agent after you read the failures, those tasks measure your fixes. Confirm
  the change on tasks you did not read.
- If you chose the best of many candidates, confirm it on new tasks. About 1 in 20 candidates
  without a real change passes the 5% level by chance.
- If the rounds differ in a checkout, model version, or task version that you meant to keep,
  do not rely on the result. Pin the intended versions before either round runs.

### Decide on a change

Before you run either round, choose the smallest gain or loss that would change your decision,
such as 5 points. Use the verdict and the candidate's cost to decide:

| Verdict | The candidate costs less | It costs the same | It costs more |
|---|---|---|---|
| `better` | Adopt it. | Adopt it. | Adopt it if the gain is worth the cost. |
| `better`, and the gain can be smaller than the margin | Adopt it. | Adopt it. | Adopt it if the low end of the interval is worth the cost. Otherwise, add cases. |
| `better`, and the gain is smaller than the margin | Adopt it. | Adopt it if it has other benefits. | Keep the baseline. |
| `equivalent` | Adopt it. | Keep the simpler one, or either if neither is simpler. | Keep the baseline. |
| `not worse` | Adopt it. | Adopt it if it has other benefits. | Add cases. |
| `not better` | Adopt it only if you accept a loss down to the low end of the interval. | Keep the baseline. | Keep the baseline. |
| `inconclusive` or `no measurable difference` | Add cases. | Add cases. | Add cases. |
| `worse`, and the loss can be smaller than the margin | Add cases. | Keep the baseline. | Keep the baseline. |
| `worse`, and the loss is smaller than the margin | Adopt it only if you accept the loss. | Keep the baseline. | Keep the baseline. |
| `worse` | Keep the baseline. | Keep the baseline. | Keep the baseline. |

To add cases, run more tasks on both sides. [Estimate how many tasks you
need](#plan-the-number-of-tasks). If the exact test does not confirm a `better` verdict, run the
candidate on new tasks before you adopt it.

Compare total costs on the paired tasks. Cost per solved task can drop when a candidate solves
more tasks, even if its total cost rises.

### Plan the number of tasks

Before the rounds, choose the smallest change you want to detect. These are the changes in
points you can detect with about 80% power, with one attempt per task:

| Tasks | Same tasks, 20% of results change | Same tasks, 40% of results change | Other tasks, at a 50% pass rate |
|---|---|---|---|
| 12 | 34.7 | 48.7 | 47.9 |
| 20 | 28.5 | 38.2 | 39.6 |
| 30 | 23.2 | 31.6 | 33.5 |
| 50 | 17.9 | 24.7 | 26.7 |
| 100 | 12.6 | 17.6 | 19.4 |
| 200 | 8.9 | 12.5 | 13.9 |
| 400 | 6.3 | 8.8 | 9.9 |

Count a task as changed if it passed in one round and failed in the other. For a change that
affects few tasks, use the 20% column. The 12-task row uses 2 and 5 changed tasks because 20%
and 40% would give fractions of a task. In your report, use `detectable_change_points` for your
own cases.

- More attempts help you detect smaller changes. With 30 tasks, 3 attempts can show about 20
  points, while 1 attempt can show about 30 points.
- To detect a 5-point change, plan about 170 tasks if 5% of results change, 320 at 10%, and 630
  at 20%.
- With few tasks, look for large changes. Or use `margin_points` to test whether a cheaper
  option does no harm.

### How Vis checks these statistics

Vis checks each statistic against published values. Tests use exact sums over the binomial
distribution or seeded simulations. See `sdk/tests/test_evals_stats.py` in the runtime repository and
`test_evals_compare.py`.

| Claim | Measured result |
|---|---|
| A 95% Wilson interval covers the true pass rate 95% of the time. | Mean coverage is 94.6% to 95.4% for 10, 30, and 100 runs. For true rates of 5% to 95%, coverage stays at or above 89%. Near 0% or 100%, it can fall to about 84%. |
| The cluster interval stays correct with repeated attempts. | Coverage is 93% to 96% for 16 to 100 tasks with 2 to 5 attempts. A Wilson interval across all attempts covers only 70% to 89%. |
| Without a true change, a comparison rarely gives `better` or `worse`. | 5% to 7% of comparisons for 12 to 80 tasks with one attempt, or about 3% with 3 attempts. |
| The exact McNemar test gives a false alarm at most 5% of the time. | At most 5.0% for 1 to 80 changed cases, and 2% to 5% for 68 of them. The strict test misses some real changes. |
| A true change of `detectable_change_points` shows with about 80% power. | 83% in a comparison of 40 tasks. The tests measured 80% to 83% power for both a rise and a fall at the change given in the report. |
| pass@k and pass^k have no bias. | The mean over all possible results equals the true value. |
| A candidate that is worse by the margin is rarely `not worse`. | 2% to 4% of comparisons with 60 and 200 tasks. |
| Benjamini-Hochberg q-values control the false discoveries. | 8% false discoveries at q ≤ 0.1. |

`detectable_change_points` uses a normal approximation. The report check shows where that
approximation gives less power. The value takes the larger of the detectable rise and fall. At a
75% pass rate, a fall at the smaller change showed with only 58% power.

Simulations cannot prove that the failure causes, near-miss threshold, or judge rubric fit your
tasks. Check those rules against [human labels](#check-the-causes-with-labels).

### Example: decide on 12 tasks

Two agents, pi and codex, ran the same 12 tasks with `gpt-6.1-sol`. Pi solved 3 tasks for 2.82
USD. Codex solved 8 for 5.46 USD. The comparison used `margin_points=10`:

| Field | Value |
|---|---|
| `baseline_rate_percent` | 25.0 |
| `candidate_rate_percent` | 66.7 |
| `difference_ci95` | 7.0 to 64.5 |
| `verdict` | `better` |
| `p_value` | 0.0625 |
| `detectable_change_points` | 41.1 |

Use the caveats to decide what to test next:

1. The route differs only by agent, but other settings differed too, such as the output budget.
   You cannot attribute the gain to the agent alone.
2. The gain could be only 7 points, less than the 10-point margin. Codex costs 1.9 times as
   much. Adopt it only if 7 points are worth 2.64 USD more per 12 tasks.
3. The exact test gives p = 0.0625, so it does not confirm the verdict. On 12 tasks, only a
   change of 41 points or more shows reliably. Run a larger round before you adopt codex.

## Improve an agent with evaluations

Test one change at a time. You can follow these steps yourself or give them to an agent.

Before the first run, set a stop rule. For example, stop after five changes or three in a row
without a `better` verdict. One `worse` verdict is not a reason to stop on its own. Do not repeat a comparison
to get a `better` verdict. Each rerun adds a chance of a false verdict.

1. Copy one commit, for example with `git archive`. Use the copy so a shared checkout cannot
   change during a run.
2. Split the tasks into a development set and a held-out set. Read failures only in the
   development set. Do not inspect the held-out tasks or their results before step 9.
   [Size the held-out set](#plan-the-number-of-tasks) to detect the margin.
3. Run the development set with a pinned model and the same limits per task. [Report the
   baseline](#report-the-round).
4. Read the largest failure causes, near misses, and `unstable_tasks`. [Check the causes with
   labels](#check-the-causes-with-labels). Without labels, treat each cause as a hypothesis.
5. Change one prompt rule, tool, or default. Write down the expected effect and the margin
   before the run. Base the margin on your decision, not your task count. If too few tasks can
   show the change, [add tasks](#plan-the-number-of-tasks) first.
6. Run the candidate on the same tasks, with the same model, attempts, and limits.
7. Compare with the margin using `compare_cases` or the [comparison
   API](evals-api.md#compare-two-runs). Use the [decision table](#decide-on-a-change). If you
   keep the change, promote the candidate to baseline.
8. Repeat steps 4 to 7 until the stop rule applies. Record rejected changes and try the next
   cause.
9. Run the first baseline and the final candidate on the held-out set once. Keep the changes
   only if the verdict is `better`. For a change that only needs to do no harm, such as a
   cheaper default, `not worse` also confirms it.
10. Record the round names, commit, verdict, interval, and cost for accepted and rejected
    changes.

After step 9, use a new held-out set for the next round of changes. You have already seen the
results of this one.

## References

- Anthropic, [Demystifying evals for AI
  agents](https://www.anthropic.com/engineering/demystifying-evals-for-ai-agents): task design,
  pass@k and pass^k, isolated trials and judge calibration.
- Anthropic, [Define success criteria and build
  evaluations](https://docs.claude.com/en/docs/test-and-evaluate/develop-tests): automatic
  grading and rubrics for model judges.
- Evan Miller, [Adding error bars to
  evals](https://www.anthropic.com/research/statistical-approach-to-model-evals)
  ([arXiv:2411.00640](https://arxiv.org/abs/2411.00640)): intervals, clustered errors, paired
  comparisons and power.
- Donald Schuirmann, *Journal of Pharmacokinetics and Biopharmaceutics* 15, 1987: the two
  one-sided tests for equivalence and non-inferiority margins.
- Alan Agresti and Yongyi Min, "Simple improved confidence intervals for comparing matched
  proportions", *Statistics in Medicine* 24, 2005: the paired interval.
- Mark Chen and others, [Evaluating large language models trained on
  code](https://arxiv.org/abs/2107.03374), 2021: the unbiased pass@k estimator.
- Shunyu Yao and others, [τ-bench](https://arxiv.org/abs/2406.12045), 2024: the pass^k metric.
- Philippe Laban and others, [LLMs get lost in multi-turn
  conversation](https://arxiv.org/abs/2505.06120), 2025: the Lost in Conversation benchmark.
- Di Wu and others, [LongMemEval: Benchmarking chat assistants on long-term interactive
  memory](https://arxiv.org/abs/2410.10813), 2025: the LongMemEval benchmark.
- Kiran Vodrahalli and others, [Michelangelo: Long context evaluations beyond
  haystacks](https://arxiv.org/abs/2409.12640), 2024: the MRCR task.
- Jacob Cohen, "A coefficient of agreement for nominal scales", *Educational and Psychological
  Measurement* 20, 1960: Cohen's kappa.
- Klaus Krippendorff, [Computing Krippendorff's
  alpha-reliability](https://repository.upenn.edu/asc_papers/43/), 2011: the alpha and its
  limits 0.667 and 0.8.

## See also

- To run evaluations from Python or HTTP, read [Evaluations API](evals-api.md).
- To install the SDK and read one run with its trajectory, read [Python SDK](python-sdk.md).
- To follow a task while it runs, read [Sessions](sessions.md).
- To look up tasks, jobs, verifiers, or ATIF trajectories, read the [Harbor
  documentation](https://docs.harborframework.com/).
