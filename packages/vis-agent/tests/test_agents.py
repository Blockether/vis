"""Managed teams use the real session-bound SDK transport and canonical schema."""

import json
import threading
from concurrent.futures import CancelledError, InvalidStateError, as_completed, wait
from types import SimpleNamespace

import pytest
from blockether.vis.engine import (
    Council,
    GatewayClient,
    Subagent,
    SubagentRecord,
    SubagentTask,
)
from test_client import compatible, endpoint

CHILD = {
    "session_id": "child",
    "parent_id": "leader",
    "leader_id": "leader",
    "team_id": "task",
    "task": "Check the contract",
    "role": "verify",
    "status": "running",
    "iteration_budget": 4,
    "iterations_used": 1,
    "provider": "p",
    "model": "small",
    "routing_locked": False,
    "pending_input": True,
    "usage": {"cost_usd": 0.02},
}


def council_compatible(method, path, body):
    if result := compatible(method, path, body):
        return result
    if path.split("?")[0].endswith("/council"):
        return 200, {"default_group_id": "G", "activation_id": "active"}
    return None


def test_council_is_the_only_public_team_api():
    import blockether.vis.engine as engine

    assert "Agents" not in engine.__all__
    assert not hasattr(engine, "Agents")
    assert not hasattr(engine.Session, "agents")
    assert not hasattr(Council, "publish_spawn")
    assert not hasattr(Council, "list")
    # The subscription.ready frame carries the team; the gateway has no team read.
    assert not hasattr(Council, "subagents")
    assert not hasattr(Council, "resume")
    assert not hasattr(Council, "wait")
    assert not hasattr(Council, "cancel")
    assert all(
        callable(getattr(Council, operation))
        for operation in (
            "spawn",
            "run",
            "extend",
            "deny",
            "grant",
            "route",
        )
    )


def test_council_changed_reads_an_already_open_child_request():
    from urllib.parse import urlsplit

    request = {"cursor": "next", "requests": [{"session_id": "child", "entry_id": 7}]}

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        route = urlsplit(path).path
        if route.endswith("/council/changed"):
            assert json.loads(body) == {"after": "previous"}
            return 200, {
                "id": "t1",
                "name": "council.changed()",
                "kind": "tool",
                "value": request,
            }
        if method == "POST" and route.endswith("/tasks/t1/acknowledge"):
            return 200, {"acknowledged": True}
        raise AssertionError(route)

    with endpoint(respond) as (url, calls), GatewayClient(url) as client:
        watch = client.sessions.handle("leader").council().changed(after="previous")
        assert watch.done() and watch.result() == request
        assert [path for method, path, _, _ in calls if method == "POST"][-1].endswith(
            "/tasks/t1/acknowledge"
        )


def test_council_changed_observes_a_later_request():
    from urllib.parse import urlsplit

    request = {"cursor": "next", "requests": [{"session_id": "child", "entry_id": 7}]}
    row = {**task_status("t1", "done", {})["task"], "kind": "tool"}

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        route = urlsplit(path).path
        if route.endswith("/council/changed"):
            assert json.loads(body) == {}
            return 200, {"id": "t1", "name": "council.changed()", "kind": "tool"}
        if route.endswith("/events-since"):
            return _task_page([row])
        if route.endswith("/tasks/t1"):
            return 200, {"task": row, "value": request}
        if method == "POST" and route.endswith("/tasks/t1/acknowledge"):
            return 200, {"acknowledged": True}
        raise AssertionError(route)

    with endpoint(respond) as (url, calls), GatewayClient(url) as client:
        watch = client.sessions.handle("leader").council().changed()
        assert wait([watch], timeout=2).done == {watch}
        assert watch.result() == request
        assert [path for method, path, _, _ in calls if method == "POST"][-1].endswith(
            "/tasks/t1/acknowledge"
        )


def test_managed_team_transport():
    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        if path.endswith("/agents"):
            return 200, CHILD
        return 200, [{"session_id": "child", "status": "cancelled"}]

    with endpoint(respond) as (url, calls), GatewayClient(url) as client:
        team = client.sessions.handle("leader").council()
        assert isinstance(team, Council)
        child = team.spawn(
            "Check the contract",
            role="verify",
            provider="p",
            model="small",
            iteration_budget=4,
            allowed_models=[{"provider": "p", "model": "small"}],
            files={"write": ["src/owner/**"]},
            key="contract",
        )
        assert isinstance(child, Subagent)
        assert child.parent_id == "leader" and child.role == "verify"
        assert child.pending_input and child.usage == {"cost_usd": 0.02}
        team.route("small", provider="p", session_id=child.session_id)
        requests = [
            (method, path, json.loads(body) if body else None)
            for method, path, _, body in calls
            if "/agents" in path
        ]
        assert requests == [
            (
                "POST",
                "/v1/sessions/leader/agents",
                {
                    "task": "Check the contract",
                    "role": "verify",
                    "iteration_budget": 4,
                    "provider": "p",
                    "model": "small",
                    "allowed_models": [{"provider": "p", "model": "small"}],
                    "files": {"write": ["src/owner/**"]},
                    "key": "contract",
                },
            ),
            (
                "POST",
                "/v1/sessions/leader/agents/route",
                {"model": "small", "provider": "p", "session_id": "child"},
            ),
        ]


def task_status(task_id, state, record, *, owner="leader"):
    return {
        "task": {
            "id": task_id,
            "session_id": owner,
            "kind": "subagent",
            "name": "Check the contract",
            "state": state,
            "origin": {},
            "started_at": 1,
            "view_ids": [],
            "detached": False,
        },
        "record": record,
    }


@pytest.mark.parametrize("count", [1, 8, 32])
def test_one_owner_task_loop_ignores_oversized_unrelated_frames(count):
    from urllib.parse import parse_qs, urlsplit

    opened, settle = threading.Event(), threading.Event()
    ids = [f"t{i}" for i in range(1, count + 1)]

    def row(task_id, state):
        return task_status(
            task_id, state, {"session_id": f"child-{task_id}", "status": "completed"}
        )

    def write(out):
        # The ordinary stream has an unrelated frame larger than its reader budget.
        frame = {
            "type": "view.open",
            "session_id": "leader",
            "seq": 1,
            "view": "x" * (2**20),
        }
        out.write(b"data: " + json.dumps(frame).encode() + b"\n\n")
        out.write(
            b"data: "
            + json.dumps(_task_frame(row(ids[0], "done")["task"], 2)).encode()
            + b"\n\n"
        )
        out.flush()
        opened.set()

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        route = urlsplit(path)
        if route.path == "/v1/events":
            return 200, write, "text/event-stream"
        if route.path.endswith("/events-since"):
            query = parse_qs(route.query)
            assert query["tasks"] == ["true"]
            if not opened.is_set():
                assert query["cursor"] == ["-1"]
            opened.set()
            if not settle.is_set():
                return 200, {"cursor": 1, "events": []}
            return _task_page([row(i, "done")["task"] for i in ids], after=1)
        if route.path.endswith("/agents/run"):
            return 200, [
                {"id": f"a{i}", "session_id": f"child-{task_id}", "task_id": task_id}
                for i, task_id in enumerate(ids, 1)
            ]
        if "/tasks/" in route.path:
            task_id = route.path.rsplit("/", 1)[1]
            return 200, row(task_id, "done" if settle.is_set() else "running")
        raise AssertionError(route.path)

    with endpoint(respond) as (url, calls), GatewayClient(url) as client:
        handles = client.sessions.handle("leader").council().run(["Check"] * count)
        try:
            assert opened.wait(0.5)
            assert wait(handles, timeout=0.05).not_done == set(handles)
            assert not [call for _, call, _, _ in calls if "/tasks/" in call]
        finally:
            settle.set()
        assert wait(handles, timeout=3).done == set(handles)
        assert all(handle.result().status == "completed" for handle in handles)
        assert not any(urlsplit(call).path == "/v1/events" for _, call, _, _ in calls)
        assert sum("/tasks/" in call for _, call, _, _ in calls) == count


@pytest.mark.parametrize("worker_died", [False, True])
def test_session_shell_and_subagent_share_replay_and_settle_attached_shell(
    monkeypatch, worker_died
):
    from urllib.parse import parse_qs, urlsplit

    from blockether.vis import extension as vis

    opened = threading.Event()
    settle = threading.Event()
    shell_reads = []
    shell_reply = {"state": "done", "value": {"id": "process", "status": "exited"}}
    child = task_status("t1", "done", {"session_id": "child", "status": "completed"})
    shell = {**task_status("t2", "done", {})["task"], "kind": "shell"}
    if worker_died:
        shell.update(state="cancelled", cancel_reason="worker_death")

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        route = urlsplit(path)
        if route.path.endswith("/events-since"):
            query = parse_qs(route.query)
            assert query["tasks"] == ["true"]
            opened.set()
            return (
                _task_page([shell, child["task"]], after=1)
                if settle.is_set()
                else (200, {"cursor": 1, "events": []})
            )
        if route.path.endswith("/agents/run"):
            return 200, [{"id": "a1", "session_id": "child", "task_id": "t1"}]
        if route.path.endswith("/tasks/t1"):
            return 200, child
        raise AssertionError(route.path)

    def shell_door(token, op, options):
        assert (
            token == "process-token" and op == "await" and options == {"timeout_ms": 0}
        )
        shell_reads.append(settle.is_set())
        if settle.is_set() and worker_died:
            from blockether.vis.engine import GatewayError

            raise GatewayError(404, "task-not-found")
        return shell_reply if settle.is_set() else {"state": "running"}

    with endpoint(respond) as (url, calls), GatewayClient(url) as client:
        monkeypatch.setattr(
            vis,
            "_host_layer",
            lambda: SimpleNamespace(extension_sessions=client.sessions),
        )
        [agent] = client.sessions.handle("leader").council().run(["Check"])
        assert opened.wait(1)
        descriptor = {
            "id": "t2",
            "session_id": "leader",
            "token": "process-token",
            "snapshot": {"id": "process", "status": "running"},
        }
        first = vis.ShellFuture(descriptor, shell_door)
        attached = vis.ShellFuture(descriptor, shell_door)
        handles = {agent, first, attached}
        try:
            assert wait(handles, timeout=0.1).not_done == handles
            assert shell_reads == [False, False]
        finally:
            settle.set()
        assert wait(handles, timeout=3).done == handles
        assert agent.result().status == "completed"
        if worker_died:
            for handle in (first, attached):
                with pytest.raises(CancelledError):
                    handle.result()
        else:
            assert first.result() == attached.result() == shell_reply["value"]
        assert shell_reads == [False, False, True, True]
        pages = [
            parse_qs(urlsplit(path).query)
            for _, path, _, _ in calls
            if "/events-since" in path
        ]
        assert sum(query.get("cursor") == ["-1"] for query in pages) == 1


def _task_frame(row, seq=1):
    return {"type": "task.ended", "session_id": "leader", "seq": seq, "task": row}


def _task_page(rows, *, after=0):
    events = [_task_frame(row, seq) for seq, row in enumerate(rows, after + 1)]
    return 200, {"events": events, "cursor": after + len(events)}


def _result(handle):
    assert wait([handle], timeout=3).done == {handle}
    return handle.result()


@pytest.mark.parametrize("death", ["before_ready", "after_ready", "unknown"])
def test_task_observer_worker_death_requires_cancellation_evidence(death):
    from urllib.parse import parse_qs, urlsplit

    running = task_status("t1", "running", CHILD)["task"]
    cancelled = {**running, "state": "cancelled", "cancel_reason": "worker_death"}

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        route = urlsplit(path)
        if route.path.endswith("/agents/run"):
            return 200, [{"id": "a1", "session_id": "child", "task_id": "t1"}]
        if route.path.endswith("/events-since"):
            if parse_qs(route.query)["cursor"] == ["-1"]:
                return 200, {
                    "events": [
                        {
                            "type": "subscription.ready",
                            "session_id": "leader",
                            "cursor": 7,
                            "tasks": [running] if death == "after_ready" else [],
                            "tasks_seq": 7,
                        }
                    ],
                    "cursor": 7,
                }
            return _task_page([cancelled], after=7)
        if route.path.endswith("/tasks/t1"):
            if death == "before_ready":
                return 200, {"task": cancelled}
            return 404, {"error": {"type": "task-not-found"}}
        raise AssertionError(route.path)

    with endpoint(respond) as (url, _), GatewayClient(url) as client:
        (child,) = client.sessions.handle("leader").council().run(["work"])
        if death == "unknown":
            from blockether.vis.engine import GatewayError

            with pytest.raises(GatewayError) as failure:
                _result(child)
            assert failure.value.code == "task-not-found"
        else:
            with pytest.raises(CancelledError):
                _result(child)


def test_child_controls_answer_records_without_settling_the_task():
    asking = {
        "session_id": "child",
        "status": "asking",
        "question": "May I write docs?",
        "question_entry_id": 7,
        "files_request": {"files": {"write": ["docs/**"]}, "reason": "Docs"},
        "iteration_budget": 4,
        "iterations_used": 2,
    }
    answered = threading.Event()
    callback = threading.Event()
    completed = {"session_id": "child", "status": "completed", "answer": "Checked"}
    submitted = []

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        if "/events-since?" in path:
            ids = tuple(submitted)
            return _task_page(
                [task_status(i, "done", completed)["task"] for i in ids]
                if answered.is_set()
                else [],
                after=1 if ids != ("t1",) else 0,
            )
        if path.endswith("/run"):
            if json.loads(body)["tasks"][0] == "Check":
                submitted[:] = ["t1"]
                return 200, [{"id": "a1", "session_id": "child", "task_id": "t1"}]
            submitted[:] = ["t2", "t3"]
            return 200, [
                {"id": "a1", "session_id": "child", "task_id": "t2"},
                {"id": "a2", "session_id": "second", "task_id": "t3"},
            ]
        if path.endswith("/tasks/t1?include_record=true"):
            if not answered.is_set():
                return 200, task_status("t1", "running", asking)
            return 200, task_status("t1", "done", completed)
        if path.endswith("/tasks/t2?include_record=true"):
            return 200, task_status("t2", "done", {**completed, "answer": "Follow-up"})
        if path.endswith("/tasks/t3?include_record=true"):
            return 200, task_status(
                "t3", "done", {"session_id": "second", "status": "blocked"}
            )
        if path.endswith("/answer"):
            answered.set()
        return 200, [asking]

    with endpoint(respond) as (url, calls), GatewayClient(url) as client:
        team = client.sessions.handle("leader").council()
        (task,) = team.run(["Check"])
        assert isinstance(task, SubagentTask)
        assert (task.id, task.session_id, task.task_id) == ("a1", "child", "t1")
        assert task.record().files_request["reason"] == "Docs"
        assert task.record().question_entry_id == 7
        assert task.running() and not task.done()
        with pytest.raises(InvalidStateError):
            task.result()
        assert wait([task], timeout=0).not_done == {task}
        task.add_done_callback(lambda _: callback.set())
        assert isinstance(team.extend("child", 5), SubagentRecord)
        assert team.deny("child", "Not now").status == "asking"
        assert team.grant("child", {"write": ["docs/**"]}).iterations_used == 2
        assert team.answer("child", "Use docs/").session_id == "child"
        assert list(as_completed([task], timeout=3)) == [task]
        assert callback.wait(3)
        assert task.exception() is None and task.result().answer == "Checked"
        assert not task.cancel()
        followup, dependent = team.run(
            [
                {"task": "Continue", "child": task, "files": {"write": ["docs/**"]}},
                {"task": "Verify", "after": [task, "a3"]},
            ]
        )
        assert (followup.id, followup.session_id, followup.task_id) == (
            task.id,
            task.session_id,
            "t2",
        )
        assert _result(followup).answer == "Follow-up"
        assert _result(dependent).status == "blocked"
        assert task.result().answer == task.record().answer == "Checked"
        with pytest.raises(ValueError, match="another session"):
            client.sessions.handle("unowned").council().run(
                [{"task": "Continue", "child": task}]
            )
        launches = [
            json.loads(body)
            for method, path, _, body in calls
            if path.endswith("/agents/run")
        ]
        assert launches == [
            {"tasks": ["Check"]},
            {
                "tasks": [
                    {
                        "task": "Continue",
                        "child": "child",
                        "files": {"write": ["docs/**"]},
                    },
                    {"task": "Verify", "after": ["child", "a3"]},
                ]
            },
        ]


@pytest.mark.parametrize("accepted", [True, False])
def test_cancel_observes_host_settlement_and_sends_one_mutation(accepted):
    cancelled = threading.Event()
    settled = threading.Event()

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        if path.endswith("/run"):
            return 200, [{"id": "a1", "session_id": "child", "task_id": "t1"}]
        if "/events-since?" in path:
            terminal = "cancelled" if accepted else "done"
            return _task_page(
                [task_status("t1", terminal, {})["task"]] if settled.is_set() else []
            )
        if path.endswith("/cancel"):
            cancelled.set()
            return 200, (
                {"requested": True}
                if accepted
                else {"requested": False, "reason": "already_requested"}
            )
        state = ("cancelled" if accepted else "done") if settled.is_set() else "running"
        return 200, task_status(
            "t1",
            state,
            {
                "session_id": "child",
                "status": {
                    "cancelled": "cancelled",
                    "done": "failed",
                    "running": "running",
                }[state],
            },
        )

    with endpoint(respond) as (url, calls), GatewayClient(url) as client:
        (task,) = client.sessions.handle("leader").council().run(["Check"])
        assert task.cancel() is accepted
        assert cancelled.is_set() and not task.done()
        settled.set()
        assert wait([task], timeout=3).done == {task}
        if accepted:
            assert task.cancelled()
            with pytest.raises(CancelledError):
                task.result()
            assert task.record().status == "cancelled"
        else:
            assert task.result().status == "failed"
        assert [
            (verb, path) for verb, path, _, _ in calls if path.endswith("/cancel")
        ] == [
            ("POST", "/v1/sessions/leader/tasks/t1/cancel"),
        ]


def test_extension_task_polls_on_the_background_host_door():
    from base64 import b64encode

    from blockether.vis.engine._host import HostLayer

    caller = threading.get_ident()
    polled = threading.Event()
    cancelled = threading.Event()

    def exchange(message):
        frame = json.loads(message)
        route = frame["route"]
        if route.endswith("/council"):
            value = {"default_group_id": "G", "activation_id": "active"}
        elif route.endswith("/agents/run"):
            assert caller == threading.get_ident()
            value = [{"task_id": "t1", "id": "a1", "session_id": "child"}]
        elif route.endswith("/tasks/t1/cancel"):
            assert frame["method"] == "POST"
            cancelled.set()
            value = {"requested": True}
        elif route.endswith("/events-since"):
            assert caller != threading.get_ident()
            polled.set()
            value = {
                "cursor": int(cancelled.is_set()),
                "events": [_task_frame(task_status("t1", "cancelled", {})["task"])]
                if cancelled.is_set()
                else [],
            }
        else:
            assert route.endswith("/tasks/t1") and frame["method"] == "GET"
            assert caller != threading.get_ident() and cancelled.is_set()
            value = task_status(
                "t1", "cancelled", {"session_id": "child", "status": "cancelled"}
            )
        return json.dumps(
            {
                "status": 200,
                "headers": {},
                "content": b64encode(json.dumps(value).encode()).decode(),
            }
        )

    with HostLayer(exchange, timeout=0.08) as client:
        (task,) = client.sessions.handle("leader").council().run(["Check"])
        assert polled.wait(3)
        assert not wait([task], timeout=0.16).done
        assert task.cancel()
        with pytest.raises(CancelledError):
            _result(task)


def test_task_observer_shares_framed_stdio_with_the_caller(tmp_path):
    import sys
    from textwrap import dedent

    from blockether.vis._contracts import definition
    from blockether.vis.engine import StdioEngineClient

    hello = {
        "protocol": definition("gateway", "handshake")["properties"]["protocol"][
            "const"
        ]
    }
    status = {
        state: task_status("t1", state, {"session_id": "child", "status": state})
        for state in ("running", "cancelled")
    }
    code = dedent(f"""
        import base64, json, sys
        print(json.dumps({hello!r}), flush=True)
        state = "running"
        for line in sys.stdin:
            frame = json.loads(line)
            route = frame["route"]
            if route.endswith("/council"):
                data = {{"default_group_id": "G", "activation_id": "active"}}
            elif route.endswith("/agents/run"):
                data = [{{"task_id": "t1", "id": "a1", "session_id": "child"}}]
            elif route.endswith("/tasks/t1/cancel"):
                assert frame["method"] == "POST"
                state = "cancelled"
                data = {{"requested": True}}
            elif route.endswith("/events-since"):
                data = {{"cursor": int(state == "cancelled"), "events": [{{"type": "task.ended", "session_id": "leader", "seq": 1,
                                     "task": {status!r}[state]["task"]}}] if state == "cancelled" else []}}
            else:
                assert route.endswith("/tasks/t1") and frame["method"] == "GET"
                data = {status!r}[state]
            content = base64.b64encode(json.dumps(data).encode()).decode()
            print(json.dumps({{"status": 200, "headers": {{}}, "content": content}}), flush=True)
        """)
    with StdioEngineClient(
        executable=[sys.executable, "-c", code], root=tmp_path
    ) as client:
        (task,) = client.sessions.handle("leader").council().run(["Check"])
        assert task.record().status == "running"
        assert task.cancel()
        with pytest.raises(CancelledError):
            _result(task)
        assert task.record().status == "cancelled"


def test_foreign_task_status_is_not_accepted_as_a_child_result():
    from blockether.vis.engine import ProtocolError

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        if path.endswith("/run"):
            return 200, [{"id": "a1", "session_id": "child", "task_id": "t1"}]
        if "/events-since?" in path:
            return _task_page([task_status("t1", "done", {})["task"]])
        return 200, task_status(
            "t1",
            "done",
            {
                "session_id": "child",
                "status": "completed",
                "answer": "Foreign",
            },
            owner="other",
        )

    with endpoint(respond) as (url, _), GatewayClient(url) as client:
        (task,) = client.sessions.handle("leader").council().run(["Check"])
        assert wait([task], timeout=3).done == {task}
        assert isinstance(task.exception(), ProtocolError)
        with pytest.raises(ProtocolError):
            task.result()


@pytest.mark.parametrize(
    "record",
    [
        {"status": "completed"},
        {"session_id": "child", "status": "invented"},
        {"session_id": "child", "status": "completed", "future_field": 1},
        {
            "session_id": "child",
            "status": "failed",
            "error": {"code": "other", "message": "x"},
        },
    ],
)
def test_child_record_response_is_validated(record):
    with pytest.raises(ValueError):
        SubagentRecord.from_wire(record)


def test_task_record_display_does_not_repeat_the_answer():
    record = SubagentRecord.from_wire(
        {
            "session_id": "child",
            "id": "a2",
            "status": "completed",
            "result": "Checks pass",
            "answer": "Evidence from the checks.\n" * 50,
        }
    )
    assert repr(record) == str(record) == "a2 completed - Checks pass"
    assert record.answer == "Evidence from the checks.\n" * 50
    assert record.outcome is None


def test_verifier_record_keeps_the_outcome_separate_from_task_status():
    record = SubagentRecord.from_wire(
        {
            "session_id": "child",
            "id": "a3",
            "status": "completed",
            "outcome": "failed",
            "result": "Check failed",
            "answer": "Evidence from the failed check",
        }
    )
    assert record.status == "completed"
    assert record.outcome == "failed"
    assert repr(record) == str(record) == "a3 verify: completed [failed] - Check failed"
    assert record.answer == "Evidence from the failed check"


def test_rate_limited_child_record_names_working_routes():
    record = SubagentRecord.from_wire(
        {
            "session_id": "child",
            "status": "failed",
            "error": {
                "code": "rate_limited",
                "message": "Provider rate-limited",
                "provider": "busy",
                "model": "large",
            },
            "alternatives": [{"provider": "spare", "model": "small"}],
        }
    )
    assert record.error["code"] == "rate_limited"
    assert record.alternatives == [{"provider": "spare", "model": "small"}]


@pytest.mark.parametrize("code", ["disabled", "group-not-found"])
def test_unavailable_council_binding_does_not_block_team_controls(code):
    from blockether.vis.engine import GatewayError

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if "/council" in path:
            return 403, {"error": {"type": code, "message": "Unavailable binding"}}
        if path.endswith("/agents"):
            return 200, CHILD
        return 200, [{"session_id": "child", "status": "cancelled"}]

    with endpoint(respond) as (url, calls), GatewayClient(url) as client:
        team = client.sessions.handle("leader").council()
        team.route("small", provider="p")
        team.spawn("Check the contract")
        for communicate in (
            lambda: team.group_id,
            team.members,
            team.threads,
            team.read,
            lambda: team.get(1),
            lambda: team.publish("Question"),
            lambda: team.wake("Update"),
        ):
            with pytest.raises(GatewayError) as error:
                communicate()
            assert error.value.code == code
            assert error.value.status == 403
        assert sum("/council" in path for _, path, _, _ in calls) == 1


def test_group_members_are_not_the_managed_team():
    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        if "/council/members" in path:
            return 200, [
                {"session_id": "peer", "title": "Independent", "state": "running"}
            ]
        return 200, [CHILD]

    with endpoint(respond) as (url, calls), GatewayClient(url) as client:
        council = client.sessions.handle("leader").council(group_id="G")
        assert [member.session_id for member in council.members()] == ["peer"]
        assert [
            (method, path)
            for method, path, _, _ in calls
            if path.startswith("/v1/sessions/")
        ] == [
            ("GET", "/v1/sessions/leader/council?group_id=G"),
            ("GET", "/v1/sessions/leader/council/members?group_id=G"),
        ]


@pytest.mark.parametrize(
    "opts",
    [
        {"task": " "},
        {"task": "x", "iteration_budget": 0},
        {"task": "x", "model": "small"},
        {"task": "x", "allowed_models": []},
        {"task": "x", "files": {"exec": ["a"]}},
    ],
)
def test_spawn_rejects_invalid_input_before_http(opts):
    with endpoint(council_compatible) as (url, calls), GatewayClient(url) as client:
        with pytest.raises(ValueError):
            client.sessions.handle("leader").council().spawn(**opts)
        assert not any("/agents" in path for _, path, _, _ in calls)


def test_child_response_is_validated():
    with pytest.raises(ValueError):
        Subagent.from_wire({**CHILD, "status": "invented"})


def test_child_progress_note_is_read_and_validated():
    child = Subagent.from_wire({**CHILD, "note": "Reading the parser"})
    assert child.note == "Reading the parser"
    assert Subagent.from_wire(CHILD).note is None
    with pytest.raises(ValueError):
        Subagent.from_wire({**CHILD, "note": ""})


@pytest.mark.parametrize("usage", ["invalid", [], 1, True])
def test_child_usage_response_is_validated(usage):
    with pytest.raises(ValueError):
        Subagent.from_wire({**CHILD, "usage": usage})


def test_team_and_child_fields_are_frozen():
    from dataclasses import FrozenInstanceError

    child = Subagent.from_wire(CHILD)
    with pytest.raises(FrozenInstanceError):
        child.status = "completed"
    with pytest.raises(FrozenInstanceError):
        Council(None, "G", None)._session = object()


@pytest.mark.parametrize(
    "operation,kwargs",
    [
        ("route", {"model": "", "provider": "p"}),
        ("route", {"model": "small", "provider": ""}),
        ("route", {"model": "small", "provider": "p", "session_id": ""}),
        ("run", {"tasks": []}),
        ("run", {"tasks": [{"task": "x", "key": "k"}]}),
        ("run", {"tasks": [{"task": "x", "child": "a1", "after": ["a2"]}]}),
        ("extend", {"session_id": "child", "iterations": 0}),
        ("deny", {"session_id": "child", "reason": ""}),
        ("spawn", {"task": "x", "provider": "p"}),
        ("spawn", {"task": "x", "iteration_budget": True}),
        ("spawn", {"task": "x", "key": ""}),
        ("spawn", {"task": "x", "allowed_models": [{"model": "small"}]}),
        (
            "spawn",
            {"task": "x", "allowed_models": [{"provider": "p", "model": "small"}] * 2},
        ),
    ],
)
def test_team_operations_validate_before_http(operation, kwargs):
    with endpoint(council_compatible) as (url, calls), GatewayClient(url) as client:
        with pytest.raises(ValueError):
            getattr(client.sessions.handle("leader").council(), operation)(**kwargs)
        assert not any("/agents" in path for _, path, _, _ in calls)


@pytest.mark.parametrize(
    "operation,kwargs,code",
    [
        ("spawn", {"task": "Check the contract"}, "inactive-session"),
        ("spawn", {"task": "Check the contract"}, "no-checkpoint"),
        (
            "spawn",
            {"task": "Check the contract", "key": "retry"},
            "idempotency-conflict",
        ),
        ("run", {"tasks": [{"task": "Continue", "child": "unowned"}]}, "not-owned"),
        ("route", {"provider": "p", "model": "small"}, "routing-locked"),
    ],
)
def test_host_refusals_remain_errors_without_retry(operation, kwargs, code):
    from blockether.vis.engine import GatewayError

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        return 409, {"error": {"type": code, "message": "Refused"}}

    with endpoint(respond) as (url, calls), GatewayClient(url) as client:
        with pytest.raises(GatewayError) as error:
            getattr(client.sessions.handle("leader").council(), operation)(**kwargs)
        assert error.value.status == 409
        assert error.value.code == code
        assert sum("/agents" in path for _, path, _, _ in calls) == 1


def test_empty_team_and_default_spawn_and_self_route():
    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        if path.endswith("/route"):
            return 200, {
                "session_id": "leader",
                "provider": "p",
                "model": "small",
                "effective": "next_request",
            }
        return 200, CHILD

    with endpoint(respond) as (url, calls), GatewayClient(url) as client:
        team = client.sessions.handle("leader").council()
        team.spawn("Check the contract")
        assert team.route("small", provider="p")["effective"] == "next_request"
        bodies = [
            json.loads(body)
            for method, path, _, body in calls
            if "/agents" in path and method == "POST"
        ]
        assert bodies == [
            {"task": "Check the contract"},
            {"model": "small", "provider": "p"},
        ]


@pytest.mark.parametrize(
    "status",
    ["queued", "running", "completed", "failed", "cancelled", "budget_limited"],
)
def test_all_lifecycle_states_and_optional_response_defaults(status):
    required = {
        key: CHILD[key]
        for key in (
            "session_id",
            "parent_id",
            "leader_id",
            "team_id",
            "task",
            "iteration_budget",
            "iterations_used",
        )
    }
    child = Subagent.from_wire(
        {**required, "status": status, "future_field": "ignored"}
    )
    assert child.status == status
    assert child.model is None and child.provider is None and child.usage is None
    assert not child.pending_input and not child.routing_locked


def test_managed_team_recipe(capsys):
    # The public guide hides experimental teams; keep their recipe coverage here.

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        return 200, CHILD

    with endpoint(respond) as (url, calls), GatewayClient(url) as client:
        team = client.sessions.handle("leader").council()
        child = team.spawn(
            "Check the SDK contract; report test evidence and remaining risks",
            iteration_budget=16,
            key="sdk-contract",
        )
        assert child.session_id == CHILD["session_id"]
        print(child.task, child.status, child.iterations_used, child.usage)
        assert "Check the contract running 1" in capsys.readouterr().out
        spawn = next(
            json.loads(body)
            for method, path, _, body in calls
            if method == "POST" and path.endswith("/agents")
        )
        assert spawn["iteration_budget"] == 16
        assert spawn["key"] == "sdk-contract"


@pytest.mark.parametrize(
    "status,code", [(401, "unauthorized"), (403, "forbidden"), (500, "unavailable")]
)
def test_unrelated_binding_errors_are_not_deferred(status, code):
    from blockether.vis.engine import GatewayError

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        return status, {"error": {"type": code, "message": "Refused"}}

    with endpoint(respond) as (url, calls), GatewayClient(url) as client:
        with pytest.raises(GatewayError) as error:
            client.sessions.handle("leader").council()
        assert error.value.status == status
        assert error.value.code == code
        assert not any("/agents" in path for _, path, _, _ in calls)
