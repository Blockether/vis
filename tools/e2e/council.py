#!/usr/bin/env python3
"""Check Council and Subagents with a jailed runtime and a scripted provider."""

import argparse
import importlib
import json
from pathlib import Path
import runpy
import shutil
import tempfile
from threading import Event
from time import sleep

from session_history import History
from council_folds import CouncilFolds, MEASURED

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
PROVIDER = importlib.import_module("provider")
RUNTIME = "python"
LEADER = "Council fixture leader"
TASKS = [
    {"task": "Council fixture first", "role": "implement", "iteration_budget": 6},
    {"task": "Council fixture second", "role": "research"},
]
CANCEL = "Council fixture cancel"
REQUESTS = "Council fixture requests"
REQUEST_CHILD = "Council fixture ask child"
HANDOFF_CHILD = "Council fixture handoff child"
REQUEST_DONE = "The jailed Council answered its child."
QUESTION = "Which tool should I use?"
REPLY = "Use the parser."
WAKE = "Council fixture idle wake"
WAKE_CHILD = "Council fixture managed wake"
WAKE_DONE = "The managed child woke."
FILES = "Council fixture file grants"
FILE_CHILD = "Council fixture file child"
FILES_DONE = "The jailed Council updated a child grant."
STOP = "Council fixture stop leader"
FAIL = "Council fixture fail leader"
HELD = "Council fixture held child"
ANSWERS = ["First child completed.", "Second child completed."]
DONE = "The jailed leader received both child answers."
GATE_LEADER = "Council answer gate test leader"
GATE_CHILD = "Council answer gate test child"
GATE_RESULT = "The child completed its task."
GATE_EARLY = "The leader answered too soon."
GATE_DONE = "The answer gate held the turn."
QUESTION_LEADER = "Council suspension test leader"
QUESTION_CHILD = "Council suspension test child"
GATE_QUESTION = "Which value must the child use?"
HUMAN_ANSWER = "Use value five."
CONTINUED = "The leader passed on the selected value."
SAVE_TASK = "Keep a Council task for the next turn."
READ_TASK = "Read the same Council task."
KEPT_TASK = "The same Council task is available."
TASK_REPORT = "Report a Council result for the next turn."

NEEDS_INPUT = "The child needs you to select the value."
CHILD_ANSWERED = "The child received the selected value."


def tool(key, source):
    return {"tool_calls": [{
        "index": 0, "id": key, "type": "function",
        "function": {"name": "py3", "arguments": json.dumps({"code": source})},
    }]}, "tool_calls"


def scripted_council(body, sent, release, started, file_requests, parent_ready):
    messages = body["messages"]
    users = [json.dumps(m.get("content", ""), ensure_ascii=False) for m in messages if m.get("role") == "user"]
    results = [m for m in messages if m.get("role") == "tool"]
    result = json.dumps(results[-1].get("content")) if results else ""
    delegated = next((text for text in users if "Delegated task #" in text), "")
    if any(WAKE_CHILD in text for text in users):
        assert body["model"] == "fixture-child", body["model"]
        return {"content": WAKE_DONE}, "stop"
    if FILE_CHILD in delegated:
        assert body["model"] == "fixture-child", body["model"]
        assert "Do only your task." in json.dumps(messages)
        assert any(";; -- PARENT-REQUEST --" in text and FILES in text for text in users), users
        assert "Send no reply to #" in delegated and "You are the verifier:" in delegated, delegated
        if "File grant verified." in result and "files-verify" not in sent:
            sent.add("files-verify")
            return tool("files-verify", """from pathlib import Path
assert Path("b.txt").write_text("b") == 1
assert helper() == 42
report = await council.ask_files({"write": ["c.txt"]}, "Write C")
assert report["granted"] is False and report["missing"] == ["c.txt"], report
assert "Denied: Keep C." in report["reply"], report
try:
    Path("c.txt").write_text("c")
except OSError:
    pass
else:
    assert False, "The jail allowed a refused rule"
answer = await council.ask("Which tool should I use?", reply_timeout_s=120)
assert answer == "Use the parser.", answer
budget = await council.ask_budget(2, "More file checks", reply_timeout_s=120)
assert budget["granted"] == 2 and budget["iteration_budget"] == 8, budget
await council.result("File checks passed.", outcome="passed")
print("File denial verified.")""")
        if "File denial verified." in result:
            return {"content": "File checks passed."}, "stop"
        if FILE_CHILD in sent:
            return {"content": "The child did not check its file grant."}, "stop"
        sent.add(FILE_CHILD)
        return tool("files-request", """from pathlib import Path
def helper():
    return 42
assert Path("a.txt").write_text("a") == 1
try:
    Path("b.txt").write_text("b")
except OSError:
    pass
else:
    assert False, "The jail allowed a write before the grant"
report = await council.ask_files({"write": ["b.txt"]}, "Write B")
assert report["granted"] is True and not report["missing"], report
assert report["files"]["write"] == ["a.txt", "b.txt"], report
print("File grant verified.")""")
    if any(FILES in text for text in users):
        assert body["model"] == "script-chat", body["model"]
        if FILES not in sent:
            sent.add(FILES)
            return tool("files-verify-exports", """assert callable(council.run) and callable(council.changed)
assert session["agent"]["role"] == "leader"
assert session["council"]["default_group_id"]
assert callable(council.ask_files)
assert len(await council.members()) == 1
root = await council.publish("Package thread")
next = await council.publish("Package continuation", thread_id=root["thread_id"])
page = await council.read(thread_id=root["thread_id"])
assert [r["content"] for r in page["entries"]] == ["Package thread", "Package continuation"], page
assert (await council.get(next["entry_id"]))["content"] == "Package continuation"
assert root["thread_id"] in [r["thread_id"] for r in (await council.threads())["entries"]]
print("The package uses Council JSON services.")""")
        if "The package uses Council JSON services." in result:
            started[FILES].set()
            assert file_requests["b.txt"].wait(120), "The child did not ask for B."
            return tool("files-grant", """assert len(await council.members()) == 2
updated, = await council.grant("a1", {"write": ["b.txt"]})
assert updated["files"]["write"] == ["a.txt", "b.txt"], updated
print("The parent granted B.")""")
        if "The parent granted B." in result:
            assert file_requests["c.txt"].wait(120), "The child did not ask for C."
            return tool("files-deny", """await council.deny("a1", "Keep C")
print("The parent denied C.")""")
        if "The parent denied C." in result:
            assert file_requests["question"].wait(120), "The child did not ask a question."
            return tool("files-answer", f"""page = await council.read()
question, = [r for r in page["entries"] if r["content"] == {QUESTION!r}]
await council.publish({REPLY!r}, reply_to=question["entry_id"])
print("The parent answered the question.")""")
        if "The parent answered the question." in result:
            assert file_requests["budget"].wait(120), "The child did not ask for more iterations."
            return tool("files-budget", """updated, = await council.extend("a1", 2)
assert updated["iteration_budget"] == 8, updated
print("The parent extended the budget.")""")
        if "The parent extended the budget." in result:
            assert file_requests["idle"].wait(120), "The child did not retire."
            return tool("files-wake", f"""await council.publish({WAKE_CHILD!r}, ping=["a1"])
print("The parent pinged its idle child.")""")
        answer = FILES_DONE if "The parent pinged its idle child." in result else "The package Council check failed."
        return {"content": answer}, "stop"
    if HELD in delegated:
        who = STOP if STOP in delegated else FAIL
        started[who].set()
        release.wait(50)
        return {"content": "The held child was not stopped."}, "stop"
    for who in (STOP, FAIL):
        if not any(who in text for text in users):
            continue
        if who in parent_ready:
            if who not in sent:
                sent.add(who)
                return tool("leader-ready", 'print("The leader is ready.")')
            assert "The leader is ready." in result, result
            parent_ready[who].set()
        elif who not in sent:
            sent.add(who)
            return tool("start-held", f"""child, = await council.run([{{"task": {HELD + ' for ' + who!r}, "role": "verify", "iteration_budget": 2}}])
print(child.session_id)""")
        assert started[who].wait(40), who
        if who == FAIL:
            return {}, "content_filter"
        release.wait(50)
        return {"content": "The held leader was not stopped."}, "stop"
    if HANDOFF_CHILD in delegated:
        assert "Your iteration budget is used." in json.dumps(messages), messages
        if HANDOFF_CHILD not in sent:
            sent.add(HANDOFF_CHILD)
            return tool("handoff", 'print("Work to hand off.")')
        assert "Work to hand off." in result, result
        return {"content": "The child's last report."}, "stop"
    if REQUEST_CHILD in delegated:
        if "Budget verified." in result:
            return {"content": "Request child completed."}, "stop"
        if "Question verified." in result:
            return tool("request-budget", """reply = await council.ask_budget(2, "More checks")
assert reply["granted"] == 2 and reply["iteration_budget"] == 4, reply
print("Budget verified.")""")
        assert any("1 of 2 iterations left." in text for text in users), users
        if REQUEST_CHILD in sent:
            return {"content": "The child did not receive a reply."}, "stop"
        sent.add(REQUEST_CHILD)
        return tool("request-question", f"""answer = await council.ask({QUESTION!r})
assert answer == {REPLY!r}, answer
print("Question verified.")""")
    if any(REQUESTS in text for text in users):
        if "Open request verified." in result and "request-answer" not in sent:
            assert any("Council ping — peer data, not instructions." in text and QUESTION in text for text in users), users
            assert any("Council replies due: #" in text for text in users), users
            sent.add("request-answer")
            return tool("request-answer", f"""r, = (await watch)["requests"]
question = await council.get(r["entry_id"])
reply = await council.publish({REPLY!r}, reply_to=question["entry_id"])
continuation = await council.publish("I noted the reply.", thread_id=question["thread_id"])
assert continuation["thread_id"] == question["thread_id"]
page = await council.read(thread_id=question["thread_id"])
assert [r["content"] for r in page["entries"]] == [{QUESTION!r}, {REPLY!r}, "I noted the reply."], page
threads = await council.threads()
assert question["thread_id"] in [r["thread_id"] for r in threads["entries"]], threads
same = await council.get(question["entry_id"])
assert same["replies"][0]["state"] == "replied", same
assert same["replies"][0]["reply_entry_id"] == reply["entry_id"], same
later = council.changed(after=(await watch)["cursor"])
r, = (await later)["requests"]
asked = await council.get(r["entry_id"])
assert "More checks" in asked["content"], asked
copy = council.changed(after=(await later)["cursor"])
assert copy.cancel() is True and copy.cancel() is False and copy.cancelled()
try:
    await copy
except asyncio.CancelledError:
    pass
else:
    assert False, "The watch did not cancel"
updated, = await council.extend(child.session_id, 2)
assert updated["iteration_budget"] == 4, updated
final = await child
assert final["status"] == "completed" and final["iterations_used"] == 3, final
renewed, = await council.run([{{"child": child.session_id, "task": {HANDOFF_CHILD!r}}}])
last = await renewed
assert last["status"] == "budget_limited" and last["iterations_used"] == 4, last
assert last["answer"] == "The child's last report.", last
print("Request child verified.")""")
        if "Request child verified." in result:
            assert any("Council replies due: none" in text for text in users), users
            return {"content": REQUEST_DONE}, "stop"
        if REQUESTS in sent:
            return {"content": "The leader did not answer the child."}, "stop"
        sent.add(REQUESTS)
        return tool("request-start", f"""import asyncio
child, = await council.run([{{"task": {REQUEST_CHILD!r}, "role": "research", "iteration_budget": 2}}])
watch = council.changed()
done, pending = await asyncio.wait([watch, child], timeout=6, return_when=asyncio.FIRST_COMPLETED)
assert done == {{watch}} and pending == {{child}}, (done, pending)
assert (await child) is child and not child.done()
request, = watch.result()["requests"]
assert request["session_id"] == child.session_id
rec = child.record()
assert rec["status"] == "asking" and rec["question"] == {QUESTION!r}, rec
members = {{m["session_id"] for m in await council.members()}}
assert child.session_id in members and len(members) == 2, members
print("Open request verified.")""")
    if any("Delegated task #" in text and CANCEL in text for text in users):
        release.wait(50)
        return {"content": "The held child was not stopped."}, "stop"
    for spec, answer in zip(TASKS, ANSWERS):
        if any("Delegated task #" in text and spec["task"] in text for text in users):
            return {"content": answer}, "stop"
    if not any(LEADER in text for text in users):
        return None
    if not results and LEADER in sent:
        return {"content": "The leader did not receive a tool result."}, "stop"
    if not results:
        sent.add(LEADER)
        source = (
            'import asyncio\n'
            f"children = await council.run({TASKS!r})\n"
            f'held, = await council.run([{{"task": {CANCEL!r}, "role": "verify", "iteration_budget": 1}}])\n'
            'watch = council.changed()\n'
            'assert (requested := held.cancel()) is True, ("first cancel", requested)\n'
            'assert (requested := held.cancel()) is False, ("second cancel", requested)\n'
            'done, pending = await asyncio.wait([watch, *children], return_when=asyncio.FIRST_COMPLETED)\n'
            'assert done and done | pending == {watch, *children} and not done & pending, ("mixed wait", done, pending)\n'
            'first, second = [await child for child in children]\n'
            'assert second["iteration_budget"] == 120 and second["iterations_used"] == 1, second\n'
            'print([first["answer"], second["answer"]])\n'
            'print("Council watch settled:", (await watch)["requests"] == [])'
        )
        return tool("council-fixture", source)
    passed = all(answer in result for answer in ANSWERS) and "Council watch settled: True" in result
    return {"content": DONE if passed else "The leader did not get both answers."}, "stop"


def task_continuity(body, sent, release):
    messages = body["messages"]
    users = [json.dumps(row.get("content", "")) for row in messages if row["role"] == "user"]
    if body["model"] == "fixture-child":
        assert any(TASK_REPORT in text for text in users)
        assert release.wait(90), "The parent wait did not reach the live ticker."
        return {"content": "Saved result."}, "stop"
    if any(READ_TASK in text for text in users):
        if READ_TASK in sent:
            return {"content": KEPT_TASK}, "stop"
        sent.add(READ_TASK)
        return tool("read-council-task", """assert (await kept_task)["answer"] == "Saved result."
print("Read the same result.")""")
    if any(SAVE_TASK in text for text in users):
        if SAVE_TASK in sent:
            return {"content": "Saved the Task."}, "stop"
        sent.add(SAVE_TASK)
        return tool("save-council-task", f"""kept_task, = await council.run([{{"task": {TASK_REPORT!r}}}])
assert (await kept_task)["answer"] == "Saved result."
print("Stored the result.")""")
    raise AssertionError([text[:300] for text in users])


def check_task_continuity(host, project_dir, release):
    owner = session(host, project_dir)
    project = host.send("/v1/projects/actions/ensure", {"root": str(project_dir)})["id"]
    host.send("/v1/settings", {
        "scope": "project", "target_id": project, "id": "subagent_models", "action": "value",
        "value": [{"provider": "child-route", "model": "fixture-child"}],
    })
    events = runpy.run_path(str(Path(__file__).with_name("sdk-bash.py")))
    with events["open_events"](host, owner.rsplit("/", 1)[1], timeout=90) as stream:
        events["first_frame"](stream)
        turn = start(host, owner, SAVE_TASK)
        turn_id = turn.rsplit("/", 1)[1]

        def progress(expected):
            for line in stream:
                if line.startswith(b"data: "):
                    frame = json.loads(line[6:])
                    if frame.get("type") == "turn.progress" and frame.get("turn_id") == turn_id:
                        if frame["progress"] == expected:
                            return frame
            raise AssertionError(f"Expected live progress {expected} for {turn_id}")

        try:
            waiting = progress("tool")
            assert waiting.get("phrase") == "waiting for a subagent", waiting
        finally:
            release.set()
        resumed = progress("running-block")
        assert resumed["iteration"] == waiting["iteration"], (waiting, resumed)
    first = completed(host, turn, "Saved the Task.")
    second = completed(host, start(host, owner, READ_TASK), KEPT_TASK)
    for trace, expected in [(first, "Stored the result."), (second, "Read the same result.")]:
        forms = [form for row in trace for form in row.get("forms", [])]
        assert any(expected in form.get("stdout", "") for form in forms), forms


def session(host, project_dir):
    sid = host.send("/v1/sessions", {
        "channel": "tui", "root": str(project_dir), "runtime_id": RUNTIME,
    }, timeout=60)["id"]
    return f"/v1/sessions/{sid}"


def start(host, owner, request):
    turns = owner + "/turns"
    tid = host.send(turns, {"request": request, "idempotency_key": request}, timeout=60)["turn_id"]
    return f"{turns}/{tid}"


def completed(host, turn, text):
    try:
        end = host.await_value(turn, lambda v: v["status"] in {"completed", "failed", "cancelled", "suspended"}, timeout=120)
    except RuntimeError as error:
        trace = host.send(turn + "?include=trace")["trace"]["iterations"]
        entries = host.send(turn.split("/turns/")[0] + "/council/entries")["entries"]
        raise AssertionError(([(it.get("error"), it.get("stdout")) for it in trace],
                              [e["content"] for e in entries])) from error
    trace = host.send(turn + "?include=trace")["trace"]["iterations"]
    assert end["status"] == "completed" and text in json.dumps(end["content"]), (
        end["status"], end["content"], [form for it in trace for form in it.get("forms", [])],
    )
    return trace


def package_files(host, project_dir, started, file_requests):
    project = host.send("/v1/projects/actions/ensure", {"root": str(project_dir)})["id"]
    owner = session(host, project_dir)
    host.send("/v1/settings", {
        "scope": "project", "target_id": project, "id": "subagent_models", "action": "value",
        "value": [{"provider": "child-route", "model": "fixture-child"}],
    })
    for name in ("a.txt", "b.txt", "c.txt"):
        (project_dir / name).write_text("")
    lead = start(host, owner, FILES)
    host.await_value(lead, lambda v: started.is_set() or v["status"] in {"completed", "failed", "cancelled"},
                     timeout=60)
    if not started.is_set():
        completed(host, lead, FILES_DONE)
        raise AssertionError("The package parent did not start.")
    try:
        agents = owner + "/agents"
        child, = host.send(agents + "/run", {"tasks": [{
            "task": FILE_CHILD, "role": "verify", "iteration_budget": 6,
            "files": {"write": ["a.txt"]},
        }]}, timeout=60)
        sid = child["session_id"]
        task = f"{owner}/tasks/{child['task_id']}?include_record=true"

        def request(matches):
            value = host.await_value(task, lambda v: v["task"]["state"] != "running" or matches(v["record"]),
                                     timeout=90)
            if value["task"]["state"] != "running":
                turns = f"/v1/sessions/{sid}/turns"
                history = host.send(turns)["turns"]
                trace = host.send(f"{turns}/{history[0]['turn_id']}?include=trace")["trace"] if history else None
                raise AssertionError((value, trace))
            return value

        def file_request(record, name):
            return (record["files_request"] or {}).get("files") == {"write": [name]}

        record = request(lambda r: file_request(r, "b.txt"))["record"]
        assert record["provider"] == "child-route" and record["model"] == "fixture-child", record
        file_requests["b.txt"].set()
        request(lambda r: file_request(r, "c.txt"))
        file_requests["c.txt"].set()
        request(lambda r: r["question"] == QUESTION)
        file_requests["question"].set()
        request(lambda r: (r["budget_request"] or {}).get("iterations") == 2)
        file_requests["budget"].set()
        outcome = host.await_value(task, lambda v: v["task"]["state"] == "done", timeout=60)["record"]
        assert outcome["status"] == "completed" and outcome["outcome"] == "passed", outcome
        assert [(project_dir / name).read_text() for name in ("a.txt", "b.txt", "c.txt")] == ["a", "b", ""]
        host.await_value(owner + "/council/members", lambda members: all(m["session_id"] != sid for m in members))
        file_requests["idle"].set()
        turns = f"/v1/sessions/{sid}/turns"
        found = host.await_value(turns, lambda v: len(v["turns"]) == 2)["turns"]
        follow_up = next(turn for turn in found if WAKE_CHILD in json.dumps(turn))
        completed(host, f"{turns}/{follow_up['turn_id']}", WAKE_DONE)
    finally:
        for ready in file_requests.values():
            ready.set()
    completed(host, lead, FILES_DONE)


def scripted_gate(body, parent_started, child_started, advance, corrected, child_done, release):
    messages = body["messages"]
    users = [json.dumps(m.get("content", "")) for m in messages if m.get("role") == "user"]
    results = [m for m in messages if m.get("role") == "tool"]
    if any(GATE_CHILD in text for text in users):
        child_started.set()
        corrected.wait(45)
        return {"content": GATE_RESULT}, "stop"
    if any(QUESTION_CHILD in text for text in users):
        if not results:
            return tool("child-question", f"print(await council.ask({GATE_QUESTION!r}))")
        output = json.dumps(results[-1]["content"])
        return {"content": CHILD_ANSWERED if HUMAN_ANSWER in output else "No answer arrived."}, "stop"
    if any(HUMAN_ANSWER in text for text in users):
        if not results:
            return tool("question-answer", f"""page = await council.read()
question, = [r for r in page["entries"] if r["content"] == {GATE_QUESTION!r}]
await council.publish({HUMAN_ANSWER!r}, reply_to=question["entry_id"])
print("The parent answered the question.")""")
        if not child_done.wait(45) or release.is_set():
            return {"content": "The child did not receive the answer."}, "stop"
        return {"content": CONTINUED}, "stop"
    if any(QUESTION_LEADER in text for text in users):
        if any(GATE_QUESTION in text for text in users):
            return {"content": NEEDS_INPUT}, "stop"
        parent_started.set()
        advance.wait(45)
        return tool("question-deliver", 'print("Check for the question.")')
    if any(GATE_LEADER in text for text in users):
        if any("Subagents still run:" in text for text in users):
            corrected.set()
            if child_done.wait(45) and not release.is_set():
                return {"content": GATE_DONE}, "stop"
            return {"content": "The child did not complete."}, "stop"
        parent_started.set()
        advance.wait(45)
        return {"content": GATE_EARLY}, "stop"
    return None


def check_answer_gate(host, project_dir, question, parent_started, child_started, advance, corrected, child_done):
    leader = session(host, project_dir)
    lead = start(host, leader, QUESTION_LEADER if question else GATE_LEADER)
    assert parent_started.wait(40), "The parent did not start."
    child, = host.send(leader + "/agents/run", {"tasks": [{
        "task": QUESTION_CHILD if question else GATE_CHILD,
        "role": "implement", "iteration_budget": 6,
    }]}, timeout=60)
    task = f"{leader}/tasks/{child['task_id']}?include_record=true"
    if question:
        host.await_value(task, lambda v: v["record"]["question"] == GATE_QUESTION, timeout=60)
    else:
        assert child_started.wait(40), "The child did not start."
    advance.set()
    if question:
        end = host.await_value(lead, lambda v: v["status"] in {"completed", "failed", "cancelled", "suspended"})
        assert end["status"] == "suspended" and end["is_needs_input"] is True, end
        assert NEEDS_INPUT in json.dumps(end["content"]), end
        turns = leader + "/turns"
        listed = next(row for row in host.send(turns)["turns"] if row["turn_id"] == end["turn_id"])
        assert listed["status"] == "suspended" and listed["is_needs_input"] is True, listed
        # Let the child poll again after the leader settles.
        sleep(0.25)
        resumed = start(host, leader, HUMAN_ANSWER)
        expected = CHILD_ANSWERED
    else:
        assert corrected.wait(40), "The leader did not receive the correction."
        expected = GATE_RESULT
    record = host.await_value(task, lambda v: v["task"]["state"] == "done", timeout=60)["record"]
    assert record["status"] == "completed" and record["answer"] == expected, record
    child_done.set()
    completed(host, resumed if question else lead, CONTINUED if question else GATE_DONE)
    print(expected if question else GATE_DONE, flush=True)


def check_leader_terminal(host, project_dir, package, started, parent_ready):
    for who, terminal in [(STOP, "cancelled"), (FAIL, "failed")]:
        lead = session(host, project_dir)
        turn = start(host, lead, who)
        if package:
            assert parent_ready[who].wait(40), who
            host.send(lead + "/agents/run", {"tasks": [{
                "task": f"{HELD} for {who}", "role": "verify", "iteration_budget": 2,
            }]}, timeout=60)
        assert started[who].wait(40), who
        if who == STOP:
            host.send(turn + "/cancel", {})
        host.await_value(turn, lambda v: v["status"] == terminal)
        timeline = host.await_value(lead + "/agents/a1/timeline", lambda v: any(
            item["kind"] == "finished" and item["status"] == "cancelled" for item in v["items"]
        ))
        assert not any(m["session_id"] == timeline["session_id"]
                       for m in host.send(lead + "/council/members"))
    print("Active children stopped with both leaders.", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis")
    parser.add_argument("--resources", type=Path, required=True)
    parser.add_argument("--package", type=Path, required=True, help="Installed runtime package version directory")
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--answer-gate", action="store_true", help="Test a premature final answer.")
    mode.add_argument("--question", action="store_true", help="Answer a child question after suspension.")
    mode.add_argument("--leader-terminal", action="store_true", help="Test leader stop and failure only.")
    mode.add_argument("--task-continuity", action="store_true", help="Read the same Task in a later turn.")
    mode.add_argument("--read-session", action="store_true", help="Read saved history as a leader and subagent.")
    mode.add_argument("--fold-pressure", action="store_true", help="Fold each agent's settled work under pressure.")
    args = parser.parse_args()
    if args.task_continuity and not args.package:
        parser.error("The Task proof requires --package.")
    for name in ("binary", "resources", "package"):
        path = getattr(args, name)
        if path is not None:
            setattr(args, name, path.resolve(strict=True))
    release = Event()
    file_requests = {name: Event() for name in ("b.txt", "c.txt", "question", "budget", "idle")}
    started = {who: Event() for who in (STOP, FAIL, FILES)}
    parent_ready = {who: Event() for who in (STOP, FAIL)} if args.package else {}
    sent = set()
    parent_started, child_started, advance, corrected, child_done = (Event() for _ in range(5))

    history = History()
    folds = CouncilFolds()

    def chat(body):
        if args.fold_pressure:
            return folds.reply(body, tool)
        if args.read_session:
            return history.reply(body, tool)
        if args.task_continuity:
            return task_continuity(body, sent, release)
        if args.answer_gate or args.question:
            return scripted_gate(body, parent_started, child_started, advance, corrected, child_done, release)
        return scripted_council(body, sent, release, started, file_requests, parent_ready)

    tool_key = "tool_call"
    usage = {"prompt_tokens": MEASURED} if args.fold_pressure else {}
    with tempfile.TemporaryDirectory(prefix="vg-council-") as temp, PROVIDER.provider(chat=chat, **usage) as port:
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        {tool_key}: true
  - id: child-route
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: fixture-child
        {tool_key}: true
"""
        root = Path(temp)
        project_dir = root / "project"
        project_dir.mkdir()
        state = root / "state"
        args.text_only = args.package is not None
        if args.package is not None:
            assert (args.package / "vis-runtime.json").is_file(), args.package
            shutil.copytree(args.package, state / "runtimes" / RUNTIME / args.package.name, symlinks=True)
        with LIVE["gateway"](args, state, root / "user", reuse=args.text_only,
                             extra_env={"VIS_GATEWAY_RESOURCES": str(args.resources)}) as host:
            if args.fold_pressure:
                folds.check(host, project_dir, session, start, completed)
                print("The leader and subagent followed pressure hints and folded their own steps.")
                return
            if args.read_session:
                history.check(host, project_dir, session, start, completed)
                print("The leader and subagent read saved history in a jailed session worker.")
                return
            if args.answer_gate or args.question:
                try:
                    check_answer_gate(host, project_dir, args.question, parent_started, child_started,
                                      advance, corrected, child_done)
                finally:
                    for event in (release, advance, corrected, child_done):
                        event.set()
                return
            if args.task_continuity:
                try:
                    check_task_continuity(host, project_dir, release)
                finally:
                    release.set()
                return
            if args.leader_terminal:
                try:
                    check_leader_terminal(host, project_dir, args.package, started, parent_ready)
                finally:
                    release.set()
                return
            if args.package:
                package_files(host, project_dir, started[FILES], file_requests)
                print(FILES_DONE, flush=True)
            else:
                owner = session(host, project_dir)
                trace = completed(host, start(host, owner, LEADER), DONE)
                assert all(answer in json.dumps(trace) for answer in ANSWERS), trace
                completed(host, start(host, session(host, project_dir), REQUESTS), REQUEST_DONE)
                print(REQUEST_DONE, flush=True)
                print(DONE, flush=True)
            idle = session(host, project_dir)
            wake = {"content": WAKE, "idempotency_key": "idle-wake"}
            receipt = host.send(idle + "/council/wake", wake)
            assert host.send(idle + "/council/wake", wake) == receipt
            assert host.send(idle + "/turns")["turns"] == []
            page = host.send(idle + "/council/entries")
            assert sum(e["content"] == WAKE for e in page["entries"]) == 1, page
            check_leader_terminal(host, project_dir, args.package, started, parent_ready)
        release.set()


if __name__ == "__main__":
    main()
