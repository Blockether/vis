"""Managed teams use the real session-bound SDK transport and canonical schema."""

import json
import threading
from concurrent.futures import (
    CancelledError,
    InvalidStateError,
    ThreadPoolExecutor,
    as_completed,
    wait,
)

import pytest
from blockether.vis import Client, Council, Shell
from blockether.vis._contracts import definition
from blockether.vis._entities._council_tasks import CouncilTask
from blockether.vis.errors import GatewayError, PermissionDenied, ProtocolError
from test_client import compatible, endpoint

CHILD = {
    "session_id": "child",
    "parent_id": "leader",
    "leader_id": "leader",
    "team_id": "task",
    "task": "Check the contract",
    "title": "Contract",
    "role": "verify",
    "status": "running",
    "iterations_used": 1,
    "provider": "p",
    "model": "small",
    "pending_input": True,
}


def council_compatible(method, path, body):
    if result := compatible(method, path, body):
        return result
    if path.split("?")[0].endswith("/council"):
        return 200, {"space_ids": ["G"], "activation_id": "active"}
    return None


def _team(client, space=None, *, sid="leader"):
    with client.bind(session=sid):
        return Council(space)


def test_the_type_of_a_task_has_the_keys_of_the_contract():
    contract = definition("agents", "run")["properties"]["tasks"]["items"]
    assert CouncilTask.__annotations__.keys() == contract["properties"].keys()


def _spawn(row):
    def respond(method, path, body):
        return council_compatible(method, path, body) or (200, row)

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        return _team(client).spawn("Check the contract", title="Contract")


def _record(row):
    task_id = row.get("id", "a1")

    def respond(method, path, body):
        if reply := council_compatible(method, path, body):
            return reply
        if path.endswith("/run"):
            return 200, [{"id": task_id, "session_id": "child"}]
        if path == f"/v1/sessions/leader/tasks/{task_id}?include_record=true":
            return 200, task_status(task_id, "done", row)
        if "/events-since?" in path:
            return _task_page([task_status(task_id, "done", {})["task"]])
        if path.endswith("/acknowledge"):
            return 200, {"acknowledged": True}
        raise AssertionError((method, path))

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        (task,) = _team(client).run(
            [{"title": "Check the contract", "task": "Check the contract"}]
        )
        return task.record()


@pytest.mark.parametrize("asynchronous", [False, True])
def test_council_changed_reads_an_already_open_child_request(asynchronous):
    import asyncio
    from urllib.parse import urlsplit

    from blockether.vis import AsyncClient, aio

    request = {
        "cursor": "next",
        "requests": [{"session_id": "child", "entry_id": 7}],
        "pings": [],
    }

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        route = urlsplit(path).path
        if route.endswith("/council/changed"):
            assert json.loads(body) == {"after": "previous"}
            return 200, {
                "id": "w1",
                "name": "council.changed()",
                "kind": "tool",
                "value": request,
            }
        if method == "POST" and route.endswith("/tasks/w1/acknowledge"):
            return 200, {"acknowledged": True}
        raise AssertionError(route)

    async def check_async(url):
        async with AsyncClient.gateway(url) as client, client.bind(session="leader"):
            watch = await aio.Council().changed(after="previous")
            assert watch.done() and await watch == request

    with endpoint(respond) as (url, calls):
        if asynchronous:
            asyncio.run(check_async(url))
        else:
            with Client.gateway(url) as client:
                watch = _team(client).changed(after="previous")
                assert watch.done() and watch.result() == request
        assert [path for method, path, _, _ in calls if method == "POST"][-1].endswith(
            "/tasks/w1/acknowledge"
        )


def test_council_changed_observes_a_later_request():
    from urllib.parse import urlsplit

    request = {
        "cursor": "next",
        "requests": [{"session_id": "child", "entry_id": 7}],
        "pings": [],
    }
    row = {**task_status("w1", "done", {})["task"], "kind": "tool"}
    reads = 0

    def respond(method, path, body):
        nonlocal reads
        if result := council_compatible(method, path, body):
            return result
        route = urlsplit(path).path
        if route.endswith("/council/changed"):
            assert json.loads(body) == {}
            return 200, {"id": "w1", "name": "council.changed()", "kind": "tool"}
        if route.endswith("/tasks/w1"):
            reads += 1
            if reads == 1:
                return 200, {"task": {**row, "state": "running"}}
            return 200, {"task": row, "value": request}
        if method == "POST" and route.endswith("/tasks/w1/acknowledge"):
            return 200, {"acknowledged": True}
        raise AssertionError(route)

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        watch = _team(client).changed()
        assert wait([watch], timeout=30).done == {watch}
        assert watch.result() == request
        assert [path for method, path, _, _ in calls if method == "POST"][-1].endswith(
            "/tasks/w1/acknowledge"
        )


def test_async_council_run_records_and_cancels_a_task():
    import asyncio
    from urllib.parse import urlsplit

    from blockether.vis import AsyncClient, aio

    cancelled = threading.Event()
    row = {"session_id": "child", "status": "running"}
    stopped = {"session_id": "child", "status": "cancelled"}

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        route = urlsplit(path).path
        if route.endswith("/agents/run"):
            return 200, [{"id": "a1", "session_id": "child"}]
        if route.endswith("/cancel"):
            cancelled.set()
            return 200, {"requested": True}
        if route.endswith("/events-since"):
            tasks = (
                [task_status("a1", "cancelled", stopped)["task"]]
                if cancelled.is_set()
                else []
            )
            return _task_page(tasks)
        if route.endswith("/tasks/a1"):
            return 200, task_status(
                "a1", "cancelled", stopped
            ) if cancelled.is_set() else task_status("a1", "running", row)
        raise AssertionError(route)

    async def run():
        with endpoint(respond) as (url, _):
            async with (
                AsyncClient.gateway(url) as client,
                client.bind(session="leader"),
            ):
                (task,) = await aio.Council().run([{"title": "Check", "task": "Check"}])
                assert (task.id, task.session_id) == ("a1", "child")
                assert (await task.record()).status == "running"
                assert await task.cancel()
                with pytest.raises(asyncio.CancelledError):
                    await asyncio.wait_for(task, 2)
                assert (await task.record()).status == "cancelled"

    asyncio.run(run())


def test_managed_team_transport():
    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        if path.endswith("/agents"):
            return 200, CHILD
        return 200, [{"session_id": "child", "status": "cancelled"}]

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        team = _team(client)
        assert isinstance(team, Council)
        child = team.spawn(
            "Check the contract",
            title="Contract",
            role="verify",
            key="contract",
        )
        assert child.parent_id == "leader" and child.role == "verify"
        assert child.pending_input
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
                    "title": "Contract",
                    "role": "verify",
                    "key": "contract",
                },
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
    ids = [f"a{i}" for i in range(1, count + 1)]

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
                {"id": task_id, "session_id": f"child-{task_id}"} for task_id in ids
            ]
        if "/tasks/" in route.path:
            task_id = route.path.rsplit("/", 1)[1]
            return 200, row(task_id, "done" if settle.is_set() else "running")
        raise AssertionError(route.path)

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        handles = _team(client).run([{"title": "Check", "task": "Check"}] * count)
        try:
            assert opened.wait(30)
            assert wait(handles, timeout=0.05).not_done == set(handles)
            assert not [call for _, call, _, _ in calls if "/tasks/" in call]
        finally:
            settle.set()
        assert wait(handles, timeout=3).done == set(handles)
        assert all(handle.result().status == "completed" for handle in handles)
        assert not any(urlsplit(call).path == "/v1/events" for _, call, _, _ in calls)
        assert sum("/tasks/" in call for _, call, _, _ in calls) == count


@pytest.mark.parametrize("outcome", ["exited", "cancelled", "no evidence"])
def test_session_shell_and_subagent_share_replay_and_settle_attached_shell(outcome):
    from urllib.parse import parse_qs, urlsplit

    opened = threading.Event()
    settle = threading.Event()
    shell_reads = []
    shell_reply = {"id": "p2", "status": "exited"}
    child = task_status("a1", "done", {"session_id": "child", "status": "completed"})
    shell = {**task_status("p2", "done", {})["task"], "kind": "shell"}
    if outcome == "cancelled":
        shell.update(state="cancelled", cancel_reason="worker_death")

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        route = urlsplit(path)
        if route.path.endswith("/events-since"):
            assert parse_qs(route.query)["tasks"] == ["true"]
            opened.set()
            return (
                _task_page([shell, child["task"]])
                if settle.is_set()
                else (200, {"cursor": 0, "events": []})
            )
        if route.path.endswith("/agents/run"):
            return 200, [{"id": "a1", "session_id": "child"}]
        if route.path.endswith("/tasks/a1"):
            return 200, child
        if route.path.endswith("/acknowledge"):
            return 200, {"acknowledged": True}
        if route.path.endswith(("/shell/process", "/shell/p2")):
            if not parse_qs(route.query).get("wait_ms", [0])[0]:
                return 200, {"id": "p2", "status": "running"}
            shell_reads.append(settle.is_set())
            if not settle.wait(2):
                return 200, None
            if outcome != "exited":
                return 404, {
                    "error": {"type": "task-not-found", "message": "Worker ended"}
                }
            return 200, shell_reply
        raise AssertionError(route.path)

    with (
        endpoint(respond) as (url, calls),
        Client.gateway(url) as client,
        client.bind(session="leader"),
    ):
        [agent] = Council().run([{"title": "Check", "task": "Check"}])
        assert opened.wait(30)
        first = Shell.attach("process")
        attached = Shell.attach("process")
        with ThreadPoolExecutor(2) as workers:
            handles = {
                agent,
                workers.submit(first.wait, 2),
                workers.submit(attached.wait, 2),
            }
            try:
                assert wait(handles, timeout=0.1).not_done == handles
            finally:
                settle.set()
            assert wait(handles, timeout=3).done == handles
            assert agent.result().status == "completed"
            for handle in handles - {agent}:
                if outcome == "cancelled":
                    with pytest.raises(CancelledError):
                        handle.result()
                elif outcome == "no evidence":
                    with pytest.raises(GatewayError) as failure:
                        handle.result()
                    assert failure.value.code == "task-not-found"
                else:
                    assert handle.result().status == shell_reply["status"]
        assert shell_reads == [False, False]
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

    running = task_status("a1", "running", CHILD)["task"]
    cancelled = {**running, "state": "cancelled", "cancel_reason": "worker_death"}

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        route = urlsplit(path)
        if route.path.endswith("/agents/run"):
            return 200, [{"id": "a1", "session_id": "child"}]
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
        if route.path.endswith("/tasks/a1"):
            if death == "before_ready":
                return 200, {"task": cancelled}
            return 404, {"error": {"type": "task-not-found"}}
        raise AssertionError(route.path)

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        (child,) = _team(client).run([{"title": "work", "task": "work"}])
        if death == "unknown":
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
                after=1 if ids != ("a1",) else 0,
            )
        if path.endswith("/run"):
            if json.loads(body)["tasks"][0]["task"] == "Check":
                submitted[:] = ["a1"]
                return 200, [{"id": "a1", "session_id": "child"}]
            submitted[:] = ["a2", "a3"]
            return 200, [
                {"id": "a2", "session_id": "next"},
                {"id": "a3", "session_id": "second"},
            ]
        if path.endswith("/tasks/a1?include_record=true"):
            if not answered.is_set():
                return 200, task_status("a1", "running", asking)
            return 200, task_status("a1", "done", completed)
        if path.endswith("/tasks/a2?include_record=true"):
            return 200, task_status(
                "a2", "done", {**completed, "session_id": "next", "answer": "Follow-up"}
            )
        if path.endswith("/tasks/a3?include_record=true"):
            return 200, task_status(
                "a3", "done", {"session_id": "second", "status": "blocked"}
            )
        if path.endswith("/answer"):
            answered.set()
        return 200, [asking]

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        team = _team(client)
        (task,) = team.run([{"title": "Check", "task": "Check"}])
        assert task.session_id
        assert (task.id, task.session_id, task.task_id) == ("a1", "child", "a1")
        assert task.record().question == "May I write docs?"
        assert task.record().question_entry_id == 7
        assert task.running() and not task.done()
        with pytest.raises(InvalidStateError):
            task.result()
        assert wait([task], timeout=0).not_done == {task}
        task.add_done_callback(lambda _: callback.set())
        answer = team.answer("child", "Use docs/")
        assert (answer.session_id, answer.iterations_used) == ("child", 2)
        assert list(as_completed([task], timeout=3)) == [task]
        assert callback.wait(3)
        assert task.exception() is None and task.result().answer == "Checked"
        assert not task.cancel()
        followup, dependent = team.run(
            [
                {"title": "Continue", "task": "Continue", "role": "implement"},
                {"title": "Verify", "task": "Verify", "after": [task, "a3"]},
            ]
        )
        assert (followup.id, followup.session_id, followup.task_id) == (
            "a2",
            "next",
            "a2",
        )
        assert _result(followup).answer == "Follow-up"
        assert _result(dependent).status == "blocked"
        assert task.result().answer == task.record().answer == "Checked"
        with pytest.raises(ValueError, match="another session"):
            _team(client, sid="unowned").run(
                [{"title": "Continue", "task": "Continue", "after": [task]}]
            )
        launches = [
            json.loads(body)
            for method, path, _, body in calls
            if path.endswith("/agents/run")
        ]
        assert launches == [
            {"tasks": [{"title": "Check", "task": "Check"}]},
            {
                "tasks": [
                    {"title": "Continue", "task": "Continue", "role": "implement"},
                    {"title": "Verify", "task": "Verify", "after": ["child", "a3"]},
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
            return 200, [{"id": "a1", "session_id": "child"}]
        if "/events-since?" in path:
            terminal = "cancelled" if accepted else "done"
            return _task_page(
                [task_status("a1", terminal, {})["task"]] if settled.is_set() else []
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
            "a1",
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

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        (task,) = _team(client).run([{"title": "Check", "task": "Check"}])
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
            ("POST", "/v1/sessions/leader/tasks/a1/cancel"),
        ]


def test_extension_task_polls_on_the_background_host_door():
    from base64 import b64encode
    from types import SimpleNamespace

    from blockether.vis import _binding
    from blockether.vis._backend.host import HostBackend

    caller = threading.get_ident()
    polled = threading.Event()
    cancelled = threading.Event()

    def exchange(message):
        frame = json.loads(message)
        route = frame["route"]
        if route.endswith("/council"):
            value = {"space_ids": ["G"], "activation_id": "active"}
        elif route.endswith("/agents/run"):
            assert caller == threading.get_ident()
            value = [{"id": "a1", "session_id": "child"}]
        elif route.endswith("/tasks/a1/cancel"):
            assert frame["method"] == "POST"
            cancelled.set()
            value = {"requested": True}
        elif route.endswith("/events-since"):
            assert caller != threading.get_ident()
            polled.set()
            value = {
                "cursor": int(cancelled.is_set()),
                "events": [_task_frame(task_status("a1", "cancelled", {})["task"])]
                if cancelled.is_set()
                else [],
            }
        else:
            assert route.endswith("/tasks/a1") and frame["method"] == "GET"
            assert caller != threading.get_ident() and cancelled.is_set()
            value = task_status(
                "a1", "cancelled", {"session_id": "child", "status": "cancelled"}
            )
        return json.dumps(
            {
                "status": 200,
                "headers": {},
                "content": b64encode(json.dumps(value).encode()).decode(),
            }
        )

    from blockether.vis._contracts import problems

    def contract_problems(name, definition, value):
        with _binding.bind(None):
            return problems(name, definition, json.loads(value))

    backend = HostBackend(
        SimpleNamespace(request=exchange, contract_problems=contract_problems)
    )
    with _binding.bind(_binding.Binding(backend, "host", session_id="leader")):
        (task,) = Council().run([{"title": "Check", "task": "Check"}])
        assert polled.wait(3)
        assert not wait([task], timeout=0.16).done
        assert task.cancel()
        with pytest.raises(CancelledError):
            _result(task)


def test_foreign_task_status_is_not_accepted_as_a_child_result():

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        if path.endswith("/run"):
            return 200, [{"id": "a1", "session_id": "child"}]
        if "/events-since?" in path:
            return _task_page([task_status("a1", "done", {})["task"]])
        return 200, task_status(
            "a1",
            "done",
            {
                "session_id": "child",
                "status": "completed",
                "answer": "Foreign",
            },
            owner="other",
        )

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        (task,) = _team(client).run([{"title": "Check", "task": "Check"}])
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
        _record(record)


def test_task_record_display_does_not_repeat_the_answer():
    record = _record(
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
    record = _record(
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


def test_rate_limited_child_record_names_no_route():
    record = _record(
        {
            "session_id": "child",
            "status": "failed",
            "error": {"code": "rate_limited", "message": "Provider rate-limited"},
        }
    )
    assert record.error["code"] == "rate_limited"
    assert not hasattr(record, "alternatives") and not hasattr(record, "provider")


@pytest.mark.parametrize("code", ["disabled", "space-not-found"])
def test_unavailable_council_binding_does_not_block_team_controls(code):

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        if "/council" in path:
            return 403, {"error": {"type": code, "message": "Unavailable binding"}}
        if path.endswith("/agents"):
            return 200, CHILD
        return 200, [{"session_id": "child", "status": "cancelled"}]

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        team = _team(client)
        team.spawn("Check the contract", title="Contract")
        for communicate in (
            lambda: team.space_id,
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

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        council = _team(client, "G")
        assert [member.session_id for member in council.members()] == ["peer"]
        assert [
            (method, path)
            for method, path, _, _ in calls
            if path.startswith("/v1/sessions/")
        ] == [
            ("GET", "/v1/sessions/leader/council?space_id=G"),
            ("GET", "/v1/sessions/leader/council/members?space_id=G"),
        ]


@pytest.mark.parametrize(
    "opts",
    [
        {"task": " ", "title": "x"},
        {"task": "x", "title": " "},
        {"task": "x", "title": "x", "role": " "},
    ],
)
def test_spawn_rejects_invalid_input_before_http(opts):
    with endpoint(council_compatible) as (url, calls), Client.gateway(url) as client:
        with pytest.raises(ValueError):
            _team(client).spawn(**opts)
        with pytest.raises(TypeError, match="title"):
            _team(client).spawn("x")
        assert not any("/agents" in path for _, path, _, _ in calls)


def test_child_response_is_validated():
    with pytest.raises(ValueError):
        _spawn({**CHILD, "status": "invented"})


def test_child_progress_note_is_read_and_validated():
    child = _spawn({**CHILD, "note": "Reading the parser"})
    assert child.note == "Reading the parser"
    assert _spawn(CHILD).note is None
    with pytest.raises(ValueError):
        _spawn({**CHILD, "note": ""})


def test_team_and_child_fields_are_frozen():
    from dataclasses import FrozenInstanceError

    child = _spawn(CHILD)
    with pytest.raises(FrozenInstanceError):
        child.status = "completed"
    with pytest.raises(FrozenInstanceError):
        child.session_id = "other"


@pytest.mark.parametrize(
    "operation,kwargs",
    [
        ("run", {"tasks": []}),
        ("run", {"tasks": ["Check"]}),
        ("run", {"tasks": [{"task": "Check"}]}),
        ("run", {"tasks": [{"task": "x", "title": "x", "key": "k"}]}),
        ("run", {"tasks": [{"task": "x", "title": "x", "child": "a1"}]}),
        ("run", {"tasks": [{"task": "x", "title": "x", "iteration_budget": 4}]}),
        ("run", {"tasks": [{"task": "x", "title": "x", "files": {"write": ["a"]}}]}),
        ("answer", {"session_id": "child", "text": ""}),
        (
            "run",
            {"tasks": [{"task": "x", "title": "x", "provider": "p", "model": "small"}]},
        ),
        (
            "run",
            {
                "tasks": [
                    {
                        "task": "x",
                        "title": "x",
                        "allowed_models": [{"provider": "p", "model": "small"}],
                    }
                ]
            },
        ),
        ("spawn", {"task": "x", "title": "x", "key": ""}),
    ],
)
def test_team_operations_validate_before_http(operation, kwargs):
    with endpoint(council_compatible) as (url, calls), Client.gateway(url) as client:
        with pytest.raises(ValueError):
            getattr(_team(client), operation)(**kwargs)
        assert not any("/agents" in path for _, path, _, _ in calls)


@pytest.mark.parametrize(
    "operation,kwargs,code",
    [
        (
            "spawn",
            {"task": "Check the contract", "title": "Contract"},
            "inactive-session",
        ),
        ("spawn", {"task": "Check the contract", "title": "Contract"}, "no-checkpoint"),
        (
            "spawn",
            {"task": "Check the contract", "title": "Contract", "key": "retry"},
            "idempotency-conflict",
        ),
        (
            "run",
            {
                "tasks": [
                    {"title": "Continue", "task": "Continue", "after": ["unowned"]}
                ]
            },
            "not-owned",
        ),
    ],
)
def test_host_refusals_remain_errors_without_retry(operation, kwargs, code):

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        return 409, {"error": {"type": code, "message": "Refused"}}

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        with pytest.raises(GatewayError) as error:
            getattr(_team(client), operation)(**kwargs)
        assert error.value.status == 409
        assert error.value.code == code
        assert sum("/agents" in path for _, path, _, _ in calls) == 1


def test_empty_team_and_default_spawn():
    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        return 200, CHILD

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        team = _team(client)
        team.spawn("Check the contract", title="Contract")
        assert not hasattr(team, "route")
        bodies = [
            json.loads(body)
            for method, path, _, body in calls
            if "/agents" in path and method == "POST"
        ]
        assert bodies == [
            {"task": "Check the contract", "title": "Contract"},
        ]


@pytest.mark.parametrize(
    "status",
    ["queued", "running", "completed", "failed", "cancelled"],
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
            "title",
            "iterations_used",
        )
    }
    child = _spawn({**required, "status": status, "future_field": "ignored"})
    assert child.status == status
    assert child.model is None and child.provider is None
    assert not child.pending_input


def test_managed_team_recipe(capsys):
    # The public guide hides experimental teams; keep their recipe coverage here.

    def respond(method, path, body):
        if result := council_compatible(method, path, body):
            return result
        return 200, CHILD

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        team = _team(client)
        child = team.spawn(
            "Check the SDK contract; report test evidence and remaining risks",
            title="SDK contract",
            key="sdk-contract",
        )
        assert child.session_id == CHILD["session_id"]
        print(child.task, child.status, child.iterations_used)
        assert "Check the contract running 1" in capsys.readouterr().out
        spawn = next(
            json.loads(body)
            for method, path, _, body in calls
            if method == "POST" and path.endswith("/agents")
        )
        assert spawn["key"] == "sdk-contract"


@pytest.mark.parametrize(
    "status,code", [(401, "unauthorized"), (403, "forbidden"), (500, "unavailable")]
)
def test_unrelated_binding_errors_are_not_deferred(status, code):

    def respond(method, path, body):
        if result := compatible(method, path, body):
            return result
        return status, {"error": {"type": code, "message": "Refused"}}

    with endpoint(respond) as (url, calls), Client.gateway(url) as client:
        with pytest.raises(
            PermissionDenied if status == 403 else GatewayError
        ) as error:
            _team(client)
        assert error.value.status == status
        assert error.value.code == code
        assert not any("/agents" in path for _, path, _, _ in calls)
