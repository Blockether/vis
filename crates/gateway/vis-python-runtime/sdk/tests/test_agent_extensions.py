"""Application-owned extensions keep their callables and state in the SDK process."""

import json
import os
import threading
from contextlib import contextmanager
from dataclasses import dataclass

import pytest
from blockether.vis import Agent, Extension, errors, hooks
from blockether.vis import activity as ui_activity
from test_agent_extension_lifecycle import gateway as gateway


def extension(fn, *, activity=None, **options):
    ext = Extension(
        "application", description="Application-owned tools.", alias="app", **options
    )
    ext.tool(fn, activity=activity or ui_activity.Activity(label="Read state"))
    return ext


class Calls:
    def __init__(self, agent, server):
        self.agent = agent
        self.server = server
        self.sid = agent.session.id
        self.turn = agent.send("Service application calls.")

    @property
    def manifest(self):
        return self.server["manifests"][self.sid]

    @property
    def activity(self):
        return self.server["activity"].setdefault(self.sid, [])

    def dispatch(self, call):
        self.server["pending"][self.sid] = [call]
        self.turn.read()
        return self.server["results"][self.sid][-1]


@contextmanager
def connected(gateway, *extensions):
    client, server, _ = gateway
    with Agent("/work", client=client, extensions=extensions) as agent:
        yield Calls(agent, server)


def test_closure_keeps_application_pid_thread_and_state_without_registration(
    gateway,
):
    state = []

    def remember(value: str, *, repeat: int = 1) -> dict:
        """Remember a value in this application; repeat defaults to one."""
        state.extend([value] * repeat)
        return {"pid": os.getpid(), "thread": threading.get_ident(), "state": state}

    with connected(gateway, extension(remember)) as bindings:
        call = {
            "id": "one",
            "name": "remember",
            "args": ["Ada"],
            "kwargs": {"repeat": 2},
        }
        result = bindings.dispatch(call)
        assert result == {
            "status": "success",
            "result": {
                "pid": os.getpid(),
                "thread": threading.get_ident(),
                "state": ["Ada", "Ada"],
            },
        }
        assert bindings.dispatch(call) == result
        assert state == ["Ada", "Ada"]
        assert "fn" not in bindings.manifest[0]["symbols"][0]
        assert bindings.manifest[0]["symbols"][0]["contract"]["name"] == "remember"


def test_object_namespace_methods_keep_the_original_instance(gateway):
    ext = Extension("counter", description="Count calls.", alias="count")

    class Counter:
        def __init__(self):
            self._value = 0

        @ext.method(
            activity=ui_activity.Activity(label="Count calls", show_start=False)
        )
        def increment(self, step: int = 1) -> int:
            """Increment application state; step defaults to one."""
            self._value += step
            return self._value

    counter = Counter()
    ext.expose(counter, name="counter")
    with connected(gateway, ext) as bindings:
        assert bindings.manifest[0]["symbols"][0]["name"] == "counter.increment"
        receipt = bindings.dispatch(
            {
                "id": "one",
                "name": "counter.increment",
                "args": [],
                "kwargs": {"step": 3},
            }
        )
        assert receipt["result"] == counter._value == 3


def test_activity_running_success_failure_and_empty_are_preserved(gateway):
    phases = []

    def render(*, phase, result, error, **_):
        phases.append(phase)
        return ui_activity.ActivityPresentation(
            "Read state", str(error) if error else str(result)
        )

    def read(fail: bool = False):
        """Read no data, or raise when fail is true; fail defaults to false."""
        if fail:
            raise ValueError("Unavailable")
        ui_activity.publish(ui_activity.ActivityPresentation("Read state", "Reading"))
        return []

    with connected(
        gateway, extension(read, activity=ui_activity.Activity(render=render))
    ) as bindings:
        assert bindings.dispatch(
            {"id": "one", "name": "read", "args": [], "kwargs": {}}
        ) == {"status": "success", "result": []}
        assert phases == ["start", "success"]
        assert [item["summary"] for item in bindings.activity] == [
            "None",
            "Reading",
            "[]",
        ]
        result = bindings.dispatch(
            {"id": "two", "name": "read", "args": [], "kwargs": {"fail": True}}
        )
        assert result == {
            "status": "failure",
            "error": {"type": "ValueError", "message": "Unavailable"},
        }
        assert phases[-2:] == ["start", "failure"]
        with pytest.raises(errors.NoCall):
            ui_activity.publish(
                ui_activity.ActivityPresentation("Read state", "Outside callback")
            )


def test_end_only_activity_does_not_publish_start(gateway):
    phases = []

    def render(*, phase, **_):
        phases.append(phase)
        return None

    def read() -> None:
        """Return no data without side effects."""
        return None

    presentation = ui_activity.Activity(
        label="Read state", show_start=False, render=render
    )
    with connected(gateway, extension(read, activity=presentation)) as bindings:
        assert (
            bindings.dispatch({"id": "one", "name": "read", "args": [], "kwargs": {}})[
                "result"
            ]
            is None
        )
    assert phases == ["success"]


def test_replayed_call_id_cannot_change_arguments_or_execute_twice(gateway):
    calls = []

    def record(value: int):
        """Record one integer in application memory."""
        calls.append(value)
        raise ValueError("Rejected")

    with connected(gateway, extension(record)) as bindings:
        call = {"id": "one", "name": "record", "args": [1], "kwargs": {}}
        first = bindings.dispatch(call)
        assert bindings.dispatch(call) == first
        with pytest.raises(errors.ProtocolError, match="reused"):
            bindings.dispatch({**call, "args": [2]})
    assert calls == [1]


@pytest.mark.parametrize(
    "options",
    [
        {"ctx": lambda: {}},
        {"activation": lambda: True},
        {"permissions": {"env": ["PRIVATE_TOKEN"]}},
    ],
)
def test_host_only_fields_reach_the_gateway(options, gateway):
    def read():
        """Read no application data."""

    client, state, calls = gateway
    with pytest.raises(errors.GatewayError, match="invalid_client_extension"):
        with Agent("/work", client=client, extensions=[extension(read, **options)]):
            pytest.fail("The gateway accepted the declaration")
    assert any(
        method == "POST"
        and path == "/v1/sessions"
        and "client_extensions" in json.loads(body)
        for method, path, _, body in calls
    )
    assert not any(
        method in {"PUT", "DELETE"} and path.startswith("/v1/sessions/")
        for method, path, *_ in calls
    )
    assert state["sessions"] == []
    assert state["manifests"] == {}


def test_prompt_is_text_only():
    with pytest.raises(TypeError, match="ctx="):
        Extension("dynamic", description="Dynamic prompt.", prompt=lambda: "text")


def test_gateway_accepts_a_plain_tool(gateway):
    extension = Extension("plain", description="Plain application tools.")

    @extension.tool
    def read():
        """Read no application data."""
        return None

    with connected(gateway, extension) as bindings:
        assert "activity" not in bindings.manifest[0]["symbols"][0]
        assert bindings.dispatch(
            {"id": "plain", "name": "read", "args": [], "kwargs": {}}
        ) == {"status": "success", "result": None}


def test_gateway_requires_detachable_tools_and_unique_names(gateway):
    def read():
        """Read no application data."""
        return None

    attached = Extension("attached", description="No detached calls.")
    attached.tool(read, activity=ui_activity.Activity(label="Read"), detachable=False)
    client, state, _ = gateway
    for declarations, code in (
        ([attached], "invalid_client_extension"),
        ([extension(read), extension(read)], "client_extension_conflict"),
    ):
        with pytest.raises(errors.GatewayError, match=code):
            with Agent("/work", client=client, extensions=declarations):
                pytest.fail("The gateway accepted the declaration")
        assert state["manifests"] == {}


def test_result_records_preserve_null_fields_and_unsupported_results_fail(gateway):
    @dataclass(frozen=True)
    class Result:
        count: int
        optional: str | None = None

    def result(unsupported: bool = False):
        """Return a record; unsupported defaults to false."""
        return object() if unsupported else Result(3)

    with connected(gateway, extension(result)) as bindings:
        assert bindings.dispatch(
            {"id": "one", "name": "result", "args": [], "kwargs": {}}
        )["result"] == {"count": 3, "optional": None}
        failure = bindings.dispatch(
            {"id": "two", "name": "result", "args": [], "kwargs": {"unsupported": True}}
        )
    assert failure["status"] == "failure"
    assert failure["error"]["type"] == "TypeError"


def test_async_callback_is_awaited_in_application_thread(gateway):
    async def identify():
        """Return the current application thread."""
        return threading.get_ident()

    with connected(gateway, extension(identify)) as bindings:
        result = bindings.dispatch(
            {"id": "one", "name": "identify", "args": [], "kwargs": {}}
        )
        assert result == {"status": "success", "result": threading.get_ident()}


def test_failed_result_delivery_can_retry_without_reexecuting_callback(gateway):
    calls = []

    def record():
        """Record that this callback ran."""
        calls.append(True)
        return len(calls)

    with connected(gateway, extension(record)) as bindings:
        call = {"id": "one", "name": "record", "args": [], "kwargs": {}}
        bindings.server["reject_results"] = True
        with pytest.raises(errors.GatewayError) as failure:
            bindings.dispatch(call)
        assert failure.value.status == 503
        bindings.server["reject_results"] = False
        assert bindings.dispatch(call) == {"status": "success", "result": 1}
    assert calls == [True]


def test_interrupted_callback_is_not_executed_again(gateway):
    calls = []

    def interrupt():
        """Record an invocation and interrupt its caller."""
        calls.append(True)
        raise KeyboardInterrupt()

    with connected(gateway, extension(interrupt)) as bindings:
        call = {"id": "one", "name": "interrupt", "args": [], "kwargs": {}}
        with pytest.raises(KeyboardInterrupt):
            bindings.dispatch(call)
        assert bindings.dispatch(call)["error"]["type"] == "KeyboardInterrupt"
        with pytest.raises(errors.NoCall):
            ui_activity.publish(
                ui_activity.ActivityPresentation("Read state", "Outside callback")
            )
    assert calls == [True]


def test_callback_receipts_are_bounded_without_evicting_executed_ids(gateway):
    calls = []

    def record():
        """Return a large receipt and record one invocation."""
        calls.append(True)
        return "x" * (1024 * 1024 - 100)

    with connected(gateway, extension(record)) as bindings:
        first = {"id": "one", "name": "record", "args": [], "kwargs": {}}
        result = bindings.dispatch(first)
        for ident in range(17):
            assert bindings.dispatch({**first, "id": str(ident)})["status"] in {
                "success",
                "failure",
            }
        previous_count = len(calls)
        refused = bindings.dispatch({**first, "id": "over-limit"})
        assert refused["status"] == "failure"
        assert "callback limit reached" in refused["error"]["message"]
        assert bindings.dispatch(first) == result
        assert len(calls) == previous_count


@pytest.mark.parametrize("value", [float("nan"), {1: "bad key"}, object()])
def test_nonportable_results_fail_without_serializing_object_code(gateway, value):
    def read():
        """Return the selected application object."""
        return value

    with connected(gateway, extension(read)) as bindings:
        assert (
            bindings.dispatch({"id": "one", "name": "read", "args": [], "kwargs": {}})[
                "status"
            ]
            == "failure"
        )


def test_wrong_thread_is_refused(gateway):
    from concurrent.futures import ThreadPoolExecutor

    def identify():
        """Identify the calling application thread."""
        return threading.get_ident()

    with (
        connected(gateway, extension(identify)) as bindings,
        ThreadPoolExecutor(max_workers=1) as executor,
    ):
        future = executor.submit(
            bindings.dispatch,
            {"id": "one", "name": "identify", "args": [], "kwargs": {}},
        )
        with pytest.raises(RuntimeError, match="calling thread"):
            future.result()


def test_op_hook_becomes_a_deny_only_gate_that_the_model_cannot_call(gateway):
    def lookup(key: str) -> str:
        """Return the value of one application key."""
        return key

    def guard(data):
        return (
            hooks.block("Secrets stay private.") if data["args"] == ["secret"] else None
        )

    guarded = extension(lookup)
    guarded.hook(when="before", op="app/lookup")(guard)
    with connected(gateway, guarded) as bindings:
        assert bindings.manifest[0]["gates"] == [
            {"op": "app/lookup", "symbol": "vis_gate_0_0"}
        ]
        assert [item["name"] for item in bindings.manifest[0]["symbols"]] == ["lookup"]

        def ask(call_id, args):
            return bindings.dispatch(
                {"id": call_id, "name": "vis_gate_0_0", "args": [args], "kwargs": {}}
            )

        assert ask("one", {"op": "app/lookup", "args": ["secret"]}) == {
            "status": "success",
            "result": "Secrets stay private.",
        }
        assert ask("two", {"op": "app/lookup", "args": ["open"]}) == {
            "status": "success",
            "result": None,
        }
    after = extension(lookup)
    after.hook(when="after", op="app/lookup")(guard)
    client, _, calls = gateway
    with pytest.raises(errors.GatewayError, match="invalid_client_extension"):
        with Agent("/work", client=client, extensions=[after]):
            pytest.fail("The gateway accepted an after hook")
    body = json.loads(
        [row[3] for row in calls if row[:2] == ("POST", "/v1/sessions")][-1]
    )
    assert body["client_extensions"]["extensions"][0]["op_hooks"] is True


GATE_CODE = """
try:
    print("LOOKUP_VALUE", await lookup("secret"))
except Exception as error:
    print("LOOKUP_REFUSED", error)
print("OPEN_VALUE", await lookup("open"))
"""


def test_application_gate_denies_one_tool_call_end_to_end(tmp_path, monkeypatch):
    from test_client_extensions_engine import tool_output
    from test_engine import sdk_fixture

    calls, asked = [], []

    def lookup(key: str) -> str:
        """Return the value of one application key."""
        calls.append(key)
        return f"value of {key}"

    def guard(data):
        asked.append(data)
        return "Secrets stay private." if "secret" in data["args"] else None

    gated = extension(lookup)
    gated.hook(when="before", op="app/lookup")(guard)
    with sdk_fixture(tmp_path, monkeypatch, tool_code=GATE_CODE) as (
        client,
        work,
        requests,
    ):
        with Agent(work, client=client, extensions=[gated]) as agent:
            result = agent.run("Read the application keys.", timeout=60)
            assert result["status"] == "completed", result
    text = tool_output(requests)
    assert "LOOKUP_REFUSED app/lookup blocked: Secrets stay private." in text, text
    assert "OPEN_VALUE value of open" in text, text
    assert calls == ["open"]
    assert asked == [
        {"op": "app/lookup", "args": ["secret"]},
        {"op": "app/lookup", "args": ["open"]},
    ]
