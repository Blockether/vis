"""Tests for the grader of one Vis Harbor trial."""

import dataclasses
import json
from pathlib import Path

import evals_atif as atif
import pytest
from blockether.vis.evals import grade

PROVIDER, MODEL = "zai-coding-plan", "glm-5.3-flash"
SCENARIO = {
    "want": {"notes.txt": ["fixed"]},
    "wantnot": {"notes.txt": ["broken"]},
    "want_answer": ["Done"],
    "want_forms": ["patch("],
    "want_tools": ["patch"],
}
PATCH_CODE = 'patch("notes.txt", edits)'
SESSION_USAGE = {"fold_count": 1, "samples": [{"tokens": 3}]}
GOAL = {"status": "complete", "iterations_used": 2}
PASSING_GUARDS = {
    "activities": True,
    "files": True,
    "answer": True,
    "forms": True,
    "structured": True,
    "token_metrics": True,
    "tools": True,
}


def _form(ref, code, *, operation="patch", state="succeeded", iteration=1):
    """Return one agent step that runs ``code`` as a block with one Activity row."""
    activity = atif.receipt(atif.row(f"row-{ref}", operation, state))
    return atif.step(
        iteration,
        atif.block(ref, code, stdout="ok\n", activity=activity),
        provider=PROVIDER,
        model=MODEL,
    )


def _run(*steps, **more):
    """Return the ATIF document of a run on the test route."""
    return atif.trajectory(*steps, provider=PROVIDER, model=MODEL, **more)


def _trial(document, **more):
    return atif.trial(document, wall_s=1.25, provider=PROVIDER, model=MODEL, **more)


def _grade(work, *, text="fixed\n", answer="Done.", code=PATCH_CODE, operation="patch"):
    (work / "notes.txt").write_text(text)
    document = _run(_form("t1/i1/f1", code, operation=operation), answer=answer)
    return grade.grade_trial(SCENARIO, work, _trial(document))


def test_json_mismatch_names_keys_without_disclosing_values(tmp_path):
    failures = grade.structured_failures(
        {"want_answer_json": {"absent": "expected-1", "wrong": "expected-2"}},
        tmp_path,
        '{"wrong": "reported-1", "unexpected": "reported-2"}',
        [],
    )
    assert failures == [
        'answer JSON mismatch: missing keys ["absent"]; extra keys ["unexpected"]; different keys ["wrong"]'
    ]


def test_a_complete_trial_passes_every_guard(tmp_path):
    result = _grade(tmp_path)

    assert result.is_passed
    assert result.result["guards"] == PASSING_GUARDS
    assert set(result.rewards.values()) == {1.0}
    assert result.rewards.keys() == {
        "reward",
        "converged",
        "correct",
        "no_errors",
        *PASSING_GUARDS,
    }
    assert result.result["tokens"]["uncached"] == 60
    assert result.result["provider"] == PROVIDER
    assert result.result["model"] == MODEL
    assert result.result["forms"] == 1
    assert result.result["provider_calls"] == 2
    assert result.result["wall"] == 1.2


@pytest.mark.parametrize(
    ("guard", "change", "message"),
    [
        ("files", {"text": ""}, "missing notes.txt:'fixed'"),
        ("files", {"text": "fixed broken"}, "still present notes.txt:'broken'"),
        ("answer", {"answer": "No change."}, "answer missing 'Done'"),
        ("forms", {"code": "edit(notes)"}, "form containing 'patch(' not used"),
        ("tools", {"operation": "cat"}, "tool 'patch' not used"),
    ],
)
def test_each_failed_guard_fails_only_its_own_reward(tmp_path, guard, change, message):
    result = _grade(tmp_path, **change)

    assert not result.is_passed
    assert result.result["guards"] == {**PASSING_GUARDS, guard: False}
    assert message in result.result["detail"]
    assert result.rewards[guard] == 0.0
    assert result.rewards["reward"] == 0.0
    assert result.rewards["correct"] == 0.0
    assert result.rewards["converged"] == 1.0
    assert result.rewards["no_errors"] == 1.0


@pytest.mark.parametrize(
    ("state", "count"),
    [("failed", "activity_failures"), ("running", "incomplete_activities")],
)
def test_a_failed_or_unfinished_activity_is_an_error(tmp_path, state, count):
    document = _run(_form("t1/i1/f1", "cat(path)", operation="cat", state=state))
    result = grade.grade_trial({"want_answer": ["Done"]}, tmp_path, _trial(document))

    assert not result.is_passed
    assert result.result["guards"]["activities"] is False
    assert result.result["err_msgs"] == [f"activity cat {state}"]
    assert result.result[count] == 1
    assert result.rewards["no_errors"] == 0.0


@pytest.mark.parametrize(
    ("expected", "rows", "error", "want_tools", "passes", "cancellations_match"),
    [
        ({"hold": 1}, [("hold", "cancelled", "t1")], None, [], True, True),
        (None, [("hold", "cancelled", "t1")], None, [], False, None),
        ({"hold": 1}, [("hold", "cancelled", None)], None, [], False, False),
        ({"hold": 1}, [], None, [], False, False),
        ({"hold": 2}, [("hold", "cancelled", "t1")] * 2, None, [], False, False),
        (
            {"hold": 1},
            [("hold", "cancelled", "t1"), ("hold", "cancelled", "t2")],
            None,
            [],
            False,
            False,
        ),
        ({"hold": 1}, [("other", "cancelled", "t1")], None, [], False, False),
        (
            {"hold": 1},
            [("hold", "cancelled", "t1"), ("other", "cancelled", "t2")],
            None,
            [],
            False,
            True,
        ),
        (
            {"hold": 1},
            [("hold", "cancelled", "t1"), ("hold", "failed", "t2")],
            None,
            [],
            False,
            True,
        ),
        (
            {"hold": 1},
            [("hold", "cancelled", "t1"), ("hold", "running", "t2")],
            None,
            [],
            False,
            True,
        ),
        (
            {"hold": 1},
            [("hold", "cancelled", "t1")],
            "escaped cancellation",
            [],
            False,
            True,
        ),
        ({"hold": 1}, [("hold", "cancelled", "t1")], None, ["hold"], False, True),
        (
            {"hold": 1},
            [("hold", "cancelled", "t1"), ("hold", "succeeded", "t2")],
            None,
            ["hold"],
            True,
            True,
        ),
    ],
)
def test_expected_task_cancellation_is_not_a_blanket_error_exemption(
    tmp_path, expected, rows, error, want_tools, passes, cancellations_match
):
    receipt = atif.receipt(
        *(
            atif.row(
                f"r{index}",
                operation,
                state,
                sequence=index,
                resources=[{"type": "task", "id": task_id}] if task_id else [],
            )
            for index, (operation, state, task_id) in enumerate(rows, 1)
        )
    )
    document = _run(atif.step(1, atif.block("t1/i1/f1", activity=receipt, error=error)))
    scenario = {"want_tools": want_tools}
    if expected is not None:
        scenario["want_cancelled_tasks"] = expected
    result = grade.grade_trial(scenario, tmp_path, _trial(document))

    assert result.is_passed is passes
    assert result.result["guards"].get("cancelled_tasks") is cancellations_match
    if error:
        assert error in result.result["err_msgs"]


@pytest.mark.parametrize(
    "value", [None, {}, [], {"": 1}, {"hold": True}, {"hold": 0}, {"hold": 1.0}]
)
def test_cancelled_task_counts_must_name_operations_and_positive_integers(value):
    assert grade.check_problems({"want_cancelled_tasks": value})


@pytest.mark.parametrize(
    (
        "session_id",
        "status",
        "question",
        "ping_state",
        "observation",
        "cancel_reason",
        "passes",
    ),
    [
        (
            "child-1",
            "cancelled",
            "task-cancel-ready",
            "delivered",
            "caught",
            "agent",
            True,
        ),
        (
            "child-1",
            "cancelled",
            "task-cancel-ready",
            "replied",
            "record",
            "agent",
            True,
        ),
        (
            "child-1",
            "cancelled",
            "task-cancel-ready",
            "pending",
            "literal",
            "agent",
            False,
        ),
        (
            "child-1",
            "cancelled",
            "task-cancel-ready",
            "delivered",
            "unrelated-handler",
            "agent",
            False,
        ),
        (
            "child-1",
            "cancelled",
            "task-cancel-ready",
            "delivered",
            "wrong-handler",
            "agent",
            False,
        ),
        (
            "child-1",
            "cancelled",
            "task-cancel-ready",
            "delivered",
            "wrong-await",
            "agent",
            False,
        ),
        (
            "child-1",
            "cancelled",
            "task-cancel-ready",
            "replied",
            "ready-watch",
            "agent",
            True,
        ),
        (
            "child-1",
            "cancelled",
            "task-cancel-ready",
            "pending",
            "caught",
            "agent",
            False,
        ),
        (
            "child-1",
            "cancelled",
            "task-cancel-ready",
            "pending",
            "wrong-entry",
            "agent",
            False,
        ),
        (
            "child-1",
            "cancelled",
            "task-cancel-ready",
            "delivered",
            "caught",
            "turn",
            False,
        ),
        (
            "child-other",
            "cancelled",
            "task-cancel-ready",
            "delivered",
            "caught",
            "agent",
            False,
        ),
        (
            "child-1",
            "running",
            "task-cancel-ready",
            "delivered",
            "caught",
            "agent",
            True,
        ),
        (
            "child-1",
            "cancelled",
            "different question",
            "delivered",
            "caught",
            "agent",
            False,
        ),
    ],
)
def test_task_cancel_verifier_needs_the_launched_asking_child(
    tmp_path,
    session_id,
    status,
    question,
    ping_state,
    observation,
    cancel_reason,
    passes,
):
    verifier = (
        Path(__file__).resolve().parents[3] / "e2e/task-subagent-cancel/tests/verify.py"
    )
    child = _run(session_id=session_id, status=status, answer=None)
    row = {
        "task_id": "t1",
        "session_id": "child-1",
        "question": "task-cancel-ready",
        "ready": True,
        "cancelled": True,
        "error": "CancelledError",
    }
    row["question_entry_id"] = 58 if observation == "wrong-entry" else 57
    if observation in {"record", "wrong-entry"}:
        code = """read_snapshot = task.record
record = read_snapshot()
try:
    await task
except asyncio.CancelledError as stopped:
    print(json.dumps(dict(task_id=task.task_id, session_id=record.session_id,
                          question=record.question, question_entry_id=record.question_entry_id,
                          ready=bool(readiness), cancelled=task.cancelled(),
                          error=type(stopped).__name__)))
"""
    else:
        code = """try:
    await task
except asyncio.CancelledError as stopped:
    print(json.dumps({**observations, "error": type(stopped).__name__}))
"""
        if observation == "literal":
            code = f"print({json.dumps(row)!r})"
    launch = "start = council.run\n[task] = await start(tasks)\nreadiness = await council.changed()"
    if observation == "unrelated-handler":
        code = f'task.cancel()\ntry:\n    int("42")\nexcept ValueError:\n    pass\nprint({json.dumps(row)!r})'
    elif observation != "literal":
        if observation not in {"record", "wrong-entry"}:
            code = "record = task.record()\n" + code
        code = code.replace(
            "try:\n", "stop = task.cancel\nstop()\nsubject = task\ntry:\n", 1
        ).replace("await task", "await subject")
        if observation == "wrong-handler":
            code = code.replace("asyncio.CancelledError", "ValueError")
        elif observation == "wrong-await":
            code = code.replace("await subject", "await unrelated")
        else:
            code = "from asyncio import CancelledError as Stopped\n" + code.replace(
                "asyncio.CancelledError", "Stopped"
            )
    blocks = [atif.block("t1/i1/f1", launch)]
    blocks.append(atif.block("t1/i1/f3", code, stdout=json.dumps(row)))
    document = _run(atif.step(1, *blocks))
    document["subagent_trajectories"] = [child]
    events = [
        {
            "type": f"task.{edge}",
            "task": {"id": "t1", "kind": "subagent", "name": "t1 subagent", **fields},
        }
        for edge, fields in (
            ("started", {"state": "running"}),
            ("ended", {"state": "cancelled", "cancel_reason": cancel_reason}),
        )
    ]
    if ping_state != "pending":
        for edge, state in (("started", "running"), ("ended", "done")):
            events.append(
                {
                    "type": f"task.{edge}",
                    "task": {
                        "id": "t2",
                        "kind": "tool",
                        "name": "t2 council.changed",
                        "state": state,
                    },
                }
            )
    host = {
        "events": events,
        "children": {"a1": "child-1"},
        "questions": [
            {
                "session_id": "child-1",
                "content": question,
                "state": ping_state,
                "entry_id": 57,
            }
        ],
    }
    result = grade.grade_trial(
        {"verify": str(verifier)}, tmp_path, _trial(document, host_evidence=host)
    )

    assert result.is_passed is passes


@pytest.mark.parametrize(
    ("scenario", "exit_code", "message"),
    [
        ({}, None, "vis-agent timed out after 1s"),
        ({}, 2, "vis-agent exited 2: engine stopped"),
    ],
)
def test_a_timeout_or_a_failed_exit_is_an_error(tmp_path, scenario, exit_code, message):
    trial = _trial(
        _run(_form("t1/i1/f1", PATCH_CODE)),
        exit_code=exit_code,
        stderr="\nengine stopped\nmore detail\n",
    )
    result = grade.grade_trial(scenario, tmp_path, trial)

    assert not result.is_passed
    assert result.result["converged"] is True
    assert result.result["err_msgs"] == [message]
    assert result.rewards["no_errors"] == 0.0


def test_an_answer_program_reads_the_final_answer(tmp_path):
    program = tmp_path / "check_answer.py"
    program.write_text(
        "import sys\n"
        "if sys.stdin.read().strip() != 'Done.':\n"
        "    sys.exit('the answer is not Done.')\n"
    )
    scenario = {"want_answer_program": str(program)}
    document = _run(_form("t1/i1/f1", PATCH_CODE), answer="Done.")
    assert grade.grade_trial(scenario, tmp_path, _trial(document)).is_passed

    document = _run(_form("t1/i1/f1", PATCH_CODE), answer="Not yet.")
    result = grade.grade_trial(scenario, tmp_path, _trial(document))
    assert result.result["guards"]["answer"] is False
    assert (
        "answer program rejected the answer: the answer is not Done."
        in (result.result["detail"])
    )


def test_a_run_error_does_not_converge(tmp_path):
    document = _run(_form("t1/i1/f1", PATCH_CODE), answer=None, error="provider failed")
    result = grade.grade_trial({}, tmp_path, _trial(document))

    assert not result.is_passed
    assert result.result["converged"] is False
    assert result.result["err_msgs"] == ["provider failed"]


def test_a_requested_route_needs_every_call_and_the_bill_on_that_route(tmp_path):
    scenario = {"want_requested_route": True}
    document = _run(_form("t1/i1/f1", PATCH_CODE))
    assert grade.grade_trial(scenario, tmp_path, _trial(document)).is_passed

    document["agent"]["model_name"] = "other-model"
    result = grade.grade_trial(scenario, tmp_path, _trial(document))

    assert result.result["guards"]["requested_route"] is False


def _fold_run(**more):
    return _run(
        _form("t1/i1/f1", "x = 1", operation="cat"),
        _form(
            "t1/i2/f1",
            'print(fold_session("-t1/i1", "gist"))',
            operation="cat",
            iteration=2,
        ),
        **more,
    )


@pytest.mark.parametrize(("fold_count", "is_passed"), [(1, True), (2, False)])
def test_a_prefix_fold_needs_one_recorded_fold_in_the_session_usage(
    tmp_path, fold_count, is_passed
):
    trial = _trial(_fold_run(session_usage={"fold_count": fold_count}))
    result = grade.grade_trial({"want_folded_prefix": True}, tmp_path, trial)

    assert result.result["guards"]["folded_prefix"] is True
    assert result.result["guards"]["fold_count"] is is_passed
    assert result.is_passed is is_passed


def test_a_prefix_fold_in_a_repaired_block_keeps_its_literal_key(tmp_path):
    document = _run(
        _form("t1/i1/f1", "x = 1", operation="cat"),
        _form(
            "t1/i2/f1",
            'print(fold_session("-t1/i1", "gist (open"',
            operation="cat",
            iteration=2,
        ),
    )
    result = grade.grade_trial({"want_folded_prefix": True}, tmp_path, _trial(document))

    assert result.result["guards"]["folded_prefix"] is True


@pytest.mark.parametrize(
    ("code", "is_passed"),
    [
        (
            'print(fold_session("-t1/i1", "gist"))\nsh = await bash("pytest", wait=30)',
            True,
        ),
        ('print(fold_session("-t1/i1", "gist"))', False),
        (
            'sh = await bash("pytest", wait=30)\nprint(fold_session("-t1/i1", "gist"))',
            False,
        ),
        ('print(fold_session("-t1/i1", "gist"))\nprint(read("a.py"))', False),
        (
            'gist = "g"\nprint(fold_session("-t1/i1", gist))\nsh = await bash("pytest", wait=30)',
            True,
        ),
        (
            'g = str(1)\nprint(fold_session("-t1/i1", g))\nsh = await bash("pytest", wait=30)',
            False,
        ),
    ],
)
def test_a_fold_first_block_opens_with_the_fold_and_runs_the_work_after_it(
    tmp_path, code, is_passed
):
    document = _run(
        _form("t1/i1/f1", "x = 1", operation="cat"),
        _form("t1/i2/f1", code, operation="cat", iteration=2),
    )
    result = grade.grade_trial(
        {"want_fold_first": ["bash("]}, tmp_path, _trial(document)
    )

    assert result.result["guards"]["fold_first"] is is_passed


@pytest.mark.parametrize(
    ("session_id", "detail"),
    [
        (None, "persistent run returned no session id"),
        ("session-1", "the trajectory has no session usage"),
    ],
)
def test_usage_guards_fail_without_a_session_or_its_usage(tmp_path, session_id, detail):
    document = _run(_form("t1/i1/f1", PATCH_CODE), session_id=session_id)
    result = grade.grade_trial(
        {"want_context_budget": True}, tmp_path, _trial(document)
    )

    assert result.result["guards"]["context_budget"] is False
    assert detail in result.result["detail"]


@pytest.mark.parametrize(
    ("goal", "is_passed"),
    [
        ({"status": "complete", "iterations_used": 2}, True),
        ({"status": "active"}, False),
    ],
)
def test_a_goal_scenario_reads_the_goal_of_the_trajectory(tmp_path, goal, is_passed):
    document = _run(_form("t1/i1/f1", PATCH_CODE), goal=goal)
    result = grade.grade_trial({"want_goal_complete": True}, tmp_path, _trial(document))

    assert result.result["guards"]["goal_complete"] is is_passed
    assert result.is_passed is is_passed


def _write_agent_logs(logs, document, *, reasoning_effort=None, stderr=""):
    logs.mkdir(parents=True, exist_ok=True)
    record = {
        "provider": PROVIDER,
        "model": MODEL,
        "reasoning_effort": reasoning_effort,
        "exit_code": 0,
        "wall_s": 2.5,
        "is_cancelled": False,
    }
    (logs / grade.RUN_FILE).write_text(json.dumps(record))
    (logs / grade.STDERR_FILE).write_text(stderr)
    (logs / grade.TRAJECTORY_FILE).write_text(json.dumps(document))


def test_load_trial_reads_the_run_record_the_stderr_and_the_trajectory(tmp_path):
    document = _run(
        _form("t1/i1/f1", PATCH_CODE), session_usage=SESSION_USAGE, goal=GOAL
    )
    _write_agent_logs(tmp_path, document, reasoning_effort="high", stderr="warning\n")

    loaded = grade.load_trial(tmp_path)

    assert dataclasses.replace(loaded, trajectory=None) == grade.TrialFiles(
        trajectory=None,
        trajectory_problem=None,
        stderr="warning\n",
        exit_code=0,
        wall_s=2.5,
        is_cancelled=False,
        provider=PROVIDER,
        model=MODEL,
        reasoning_effort="high",
    )
    assert loaded.trajectory.session_id == "session-1"
    assert loaded.trajectory.final_answer == "Done."
    assert [call.ref for call in loaded.trajectory.tool_calls] == ["t1/i1/f1"]
    assert loaded.trajectory.session_usage["fold_count"] == 1
    assert loaded.trajectory.goal["status"] == "complete"


@pytest.mark.parametrize(
    ("trajectory", "problem"),
    [
        (None, "no trajectory.json"),
        (
            "not json",
            "an invalid trajectory.json: invalid trajectory: the file is not JSON",
        ),
        ("{}", "an invalid trajectory.json: invalid trajectory: schema_version"),
    ],
)
def test_load_trial_gives_empty_values_and_the_problem_for_missing_or_invalid_files(
    tmp_path, trajectory, problem
):
    if trajectory is not None:
        (tmp_path / grade.TRAJECTORY_FILE).write_text(trajectory)

    loaded = grade.load_trial(tmp_path)

    assert loaded.trajectory_problem.startswith(problem)
    assert dataclasses.replace(loaded, trajectory_problem=None) == grade.TrialFiles(
        trajectory=None,
        trajectory_problem=None,
        stderr="",
        exit_code=None,
        wall_s=0.0,
        is_cancelled=False,
        provider=None,
        model=None,
        reasoning_effort=None,
    )


def test_a_finished_run_without_a_trajectory_is_an_error(tmp_path):
    trial = _trial(_run(), trajectory=None, trajectory_problem="no trajectory.json")
    result = grade.grade_trial({}, tmp_path, trial)

    assert not result.is_passed
    assert result.result["converged"] is False
    assert result.result["err_msgs"] == ["vis-agent wrote no trajectory.json"]


def test_an_invalid_activity_receipt_is_an_error(tmp_path):
    activity = atif.receipt(atif.row("row-1", "cat"))
    del activity["rows"][0]["summary"]
    block = atif.block("t1/i1/f1", "cat(path)", activity=activity)
    document = _run(atif.step(1, block, provider=PROVIDER, model=MODEL))
    result = grade.grade_trial({}, tmp_path, _trial(document, strict=False))

    assert not result.is_passed
    assert result.result["err_msgs"][0].startswith("invalid Activity in t1/i1/f1: ")


def _main_inputs(tmp_path):
    checks = tmp_path / "checks.json"
    checks.write_text(json.dumps({**SCENARIO, "want_goal_complete": True}))
    workspace = tmp_path / "workspace"
    workspace.mkdir()
    (workspace / "notes.txt").write_text("fixed\n")
    agent_logs = tmp_path / "agent"
    _write_agent_logs(agent_logs, _run(_form("t1/i1/f1", PATCH_CODE), goal=GOAL))
    return checks, workspace, agent_logs, tmp_path / "verifier"


def _assert_main_wrote_a_pass(verifier_logs, capsys):
    record = json.loads((verifier_logs / grade.GRADE_FILE).read_text())
    rewards = json.loads((verifier_logs / grade.REWARD_FILE).read_text())
    assert record["id"] == "fix-notes"
    assert record["passed"] is True
    assert record["guards"]["goal_complete"] is True
    assert rewards["reward"] == 1.0
    assert capsys.readouterr().out.startswith("PASS reward=1 ")


def test_main_writes_the_grade_and_the_rewards(tmp_path, capsys):
    checks, workspace, agent_logs, verifier_logs = _main_inputs(tmp_path)

    exit_code = grade.main(
        [
            str(checks),
            "--task",
            "fix-notes",
            "--workspace",
            str(workspace),
            "--agent-logs",
            str(agent_logs),
            "--verifier-logs",
            str(verifier_logs),
        ]
    )

    assert exit_code == 0
    _assert_main_wrote_a_pass(verifier_logs, capsys)


def test_main_reads_the_paths_of_the_host_environment(tmp_path, capsys, monkeypatch):
    checks, workspace, agent_logs, verifier_logs = _main_inputs(tmp_path)
    monkeypatch.setenv("VIS_HARBOR_TASK", "fix-notes")
    monkeypatch.setenv("VIS_HARBOR_WORKSPACE", str(workspace))
    monkeypatch.setenv("VIS_HARBOR_AGENT_LOGS", str(agent_logs))
    monkeypatch.setenv("VIS_HARBOR_VERIFIER_LOGS", str(verifier_logs))

    assert grade.main([str(checks)]) == 0
    _assert_main_wrote_a_pass(verifier_logs, capsys)


def test_main_needs_the_paths_outside_the_host_environment(tmp_path, monkeypatch):
    for name in ("WORKSPACE", "AGENT_LOGS", "VERIFIER_LOGS"):
        monkeypatch.delenv(f"VIS_HARBOR_{name}", raising=False)

    with pytest.raises(SystemExit):
        grade.main([str(tmp_path / "checks.json")])


def test_check_problems_name_each_unknown_key():
    assert grade.check_problems(SCENARIO) == []
    assert grade.check_problems({"want_tool": ["patch"], "wantnot": {}}) == [
        "unknown check key 'want_tool'; did you mean 'want_tools'?"
    ]
    assert grade.check_problems([]) == ["checks.json must hold a JSON object"]
    assert grade.check_problems({}) == ["checks.json must hold at least one check"]
    assert grade.check_problems({"verify": 3}) == [
        "verify must name a Python file next to checks.json"
    ]


def test_main_refuses_an_unknown_check_key(tmp_path, capsys):
    # A misspelled key checks nothing, so the trial would pass without that check.
    checks, workspace, agent_logs, verifier_logs = _main_inputs(tmp_path)
    checks.write_text(json.dumps({**SCENARIO, "want_answers": ["Done"]}))

    with pytest.raises(SystemExit):
        grade.main(
            [
                str(checks),
                "--workspace",
                str(workspace),
                "--agent-logs",
                str(agent_logs),
                "--verifier-logs",
                str(verifier_logs),
            ]
        )
    assert "unknown check key 'want_answers'" in capsys.readouterr().err
    assert not verifier_logs.exists()


VERIFIER = """\
def verify(evidence):
    record = evidence.workspace / "calls.jsonl"
    failures = []
    if evidence.tools.count("patch") != len(record.read_text().splitlines()):
        failures.append("the record and the tool calls differ")
    if "Done" not in evidence.answer or not evidence.forms:
        failures.append("no answer evidence")
    if evidence.trajectory is None or evidence.activities[0]["state"] != "succeeded":
        failures.append("no trajectory evidence")
    return failures
"""


@pytest.mark.parametrize(
    ("record", "program", "failure"),
    [
        ("one\n", VERIFIER, None),
        ("one\ntwo\n", VERIFIER, "the record and the tool calls differ"),
        ("", "def check(evidence):\n    return []\n", "defines no verify(evidence)"),
        ("", "def verify(evidence):\n    raise KeyError('x')\n", "raised KeyError"),
        ("", "def verify(evidence):\n    return 'bad'\n", "list of failure texts"),
    ],
)
def test_the_verifier_of_a_task_reads_the_trial_evidence(
    tmp_path, record, program, failure
):
    work = tmp_path / "workspace"
    work.mkdir()
    (work / "notes.txt").write_text("fixed\n")
    (work / "calls.jsonl").write_text(record)
    verifier = tmp_path / "verify.py"
    verifier.write_text(program)
    document = _run(_form("t1/i1/f1", PATCH_CODE), answer="Done.")
    result = grade.grade_trial(
        {**SCENARIO, "verify": str(verifier)}, work, _trial(document)
    )

    assert result.result["guards"]["task"] is (failure is None)
    assert result.is_passed is (failure is None)
    if failure:
        assert any(failure in line for line in result.result["detail"])
