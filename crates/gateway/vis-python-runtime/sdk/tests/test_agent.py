"""Agent lifecycle and transport injection; real transports live in test_sdk_guide."""

import json
import time
from contextlib import contextmanager
from dataclasses import dataclass, field
from typing import Annotated
from urllib.parse import urlsplit

import pytest
from blockether.vis import Agent, Client, errors
from pydantic import BaseModel, ConfigDict, Field, RootModel, field_validator
from test_client import compatible, endpoint


@dataclass
class Gateway:
    sessions: list = field(default_factory=list)
    submissions: list = field(default_factory=list)
    answers: list = field(default_factory=list)
    calls: list = field(default_factory=list)
    failure: str | None = None
    client: Client | None = None

    def respond(self, method, path, body):
        route = urlsplit(path).path
        if self.failure == route:
            return 503, {
                "error": {"type": "startup-failed", "message": "Fixture startup failed"}
            }
        if result := compatible(method, route, body):
            return result
        parts = route.split("/")
        if route == "/v1/sessions" and method == "POST":
            self.sessions.append(json.loads(body))
            return 201, {"id": f"session-{len(self.sessions)}"}
        if parts[-1] == "turns" and method == "POST":
            self.submissions.append((parts[3], json.loads(body)))
            return 202, {
                "turn_id": str(len(self.submissions)),
                "status": "queued",
                "seq": 0,
            }
        if len(parts) == 6 and parts[4] == "turns" and method == "GET":
            index = int(parts[5]) - 1
            answer = (
                self.answers[min(index, len(self.answers) - 1)]
                if self.answers
                else None
            )
            if callable(answer):
                answer = answer()
            return 200, answer or {
                "turn_id": parts[5],
                "status": "completed",
                "content": [],
            }
        raise AssertionError((method, path))

    @property
    def requests(self):
        return [body for _, body in self.submissions]

    @contextmanager
    def agent(self, project="/srv/vis-project", **options):
        with Agent(project, client=self.client, **options) as agent:
            yield agent


@pytest.fixture
def gateway():
    server = Gateway()
    with endpoint(server.respond) as (url, calls):
        server.client = Client.gateway(url, token="fixture-token")
        server.calls = calls
        try:
            yield server
        finally:
            server.client.close()


def test_default_project_is_resolved_before_chdir(monkeypatch, tmp_path):
    monkeypatch.chdir(tmp_path)
    agent = Agent()
    monkeypatch.chdir(tmp_path.parent)
    try:
        assert agent.project == str(tmp_path.resolve())
    finally:
        agent.close()


def test_followups_and_options_use_one_conversation(gateway):
    with gateway.agent() as agent:
        conversation = agent.session
        assert (
            agent.run("First", timeout=42, provider="provider", model="model")["status"]
            == "completed"
        )
        turn = agent.send("Follow up", idempotency_key="same-request")
        assert turn.session.id == conversation.id
    assert len(gateway.sessions) == 1
    assert [sid for sid, _ in gateway.submissions] == [conversation.id] * 2
    first, second = gateway.requests
    assert (first["request"], first["provider"], first["model"]) == (
        "First",
        "provider",
        "model",
    )
    assert (second["request"], second["idempotency_key"]) == (
        "Follow up",
        "same-request",
    )


@pytest.mark.parametrize("status", ["completed", "failed", "cancelled", "suspended"])
def test_run_preserves_the_canonical_turn_record(gateway, status):
    result = {"status": status, "content": [], "turn_id": "turn"}
    gateway.answers = [result]
    with gateway.agent() as agent:
        assert agent.run("Request") == result


@pytest.mark.parametrize("route", ["/v1/capabilities", "/v1/sessions"])
def test_startup_failure_closes_owned_engine_and_prevents_reuse(
    gateway, monkeypatch, tmp_path, route
):
    monkeypatch.setattr(Client, "local", lambda **options: gateway.client)
    gateway.failure = route
    agent = Agent(tmp_path)
    with pytest.raises(errors.GatewayError, match="startup-failed"):
        with agent:
            pytest.fail("startup should not succeed")
    gateway.failure = None
    with pytest.raises(errors.TransportError, match="closed"):
        agent.send("retry")
    with pytest.raises(errors.TransportError, match="closed"):
        gateway.client.connect()
    agent.close()


def test_close_without_start_and_body_exception(gateway, monkeypatch, tmp_path):
    monkeypatch.setattr(Client, "local", lambda **options: gateway.client)
    agent = Agent(tmp_path)
    agent.close()
    agent.close()
    assert not gateway.calls
    with pytest.raises(errors.TransportError, match="closed"):
        with agent:
            pass
    second = Client.gateway("http://127.0.0.1:1")
    assert isinstance(second, Client)


def test_wait_timeout_does_not_cancel_the_turn(gateway):
    with gateway.agent() as agent:
        gateway.answers = [{"status": "running"}]
        with pytest.raises(errors.VisTimeout):
            agent.run("Request", timeout=0.08)
        assert not any(path.endswith("/cancel") for _, path, *_ in gateway.calls)
        assert len(gateway.requests) == 1


def test_project_must_be_an_existing_directory(tmp_path):
    with pytest.raises(FileNotFoundError):
        Agent(tmp_path / "missing")
    file = tmp_path / "file"
    file.touch()
    with pytest.raises(NotADirectoryError):
        Agent(file)


def test_missing_launcher_has_no_surviving_process(tmp_path):
    client = Client.local(
        home=tmp_path / "service", executable=str(tmp_path / "missing")
    )
    with client.bind():
        with pytest.raises(errors.TransportError):
            with Agent(tmp_path, client=client):
                pytest.fail("the launcher does not exist")
    client.close()


def test_remote_agent_needs_no_local_project_or_engine(gateway):
    agent = Agent("/srv/vis-project", client=gateway.client)
    assert agent.project == "/srv/vis-project"
    assert not gateway.calls
    with agent:
        conversation = agent.session
        assert agent.run("First")["status"] == "completed"
        assert agent.send("Follow up").session.id == conversation.id
    assert gateway.sessions == [{"root": "/srv/vis-project", "channel": "app"}]
    assert [request["request"] for request in gateway.requests] == [
        "First",
        "Follow up",
    ]
    assert not any(method == "DELETE" for method, *_ in gateway.calls)
    with pytest.raises(errors.TransportError, match="closed"):
        agent.send("Retry")


@pytest.mark.parametrize("route", ["/v1/capabilities", "/v1/sessions"])
def test_remote_startup_failure_does_not_close_borrowed_client(gateway, route):
    gateway.failure = route
    agent = Agent("/srv/vis-project", client=gateway.client)
    with pytest.raises(errors.GatewayError, match="startup-failed"):
        with agent:
            pytest.fail("startup should not succeed")
    gateway.failure = None
    gateway.client.connect()
    with pytest.raises(errors.TransportError, match="closed"):
        agent.run("Retry")


def test_remote_wait_timeout_and_context_error_leave_borrowed_client_open(gateway):
    gateway.answers = [{"status": "running"}]
    with pytest.raises(errors.VisTimeout):
        with gateway.agent() as agent:
            agent.run("Request", timeout=0.08)
    with pytest.raises(RuntimeError, match="body"):
        with gateway.agent():
            raise RuntimeError("body")
    gateway.client.connect()
    assert not any(
        method == "DELETE" or path.endswith("/cancel")
        for method, path, *_ in gateway.calls
    )


def test_remote_close_before_connect_leaves_borrowed_client_open(gateway):
    agent = Agent("/srv/vis-project", client=gateway.client)
    agent.close()
    agent.close()
    assert not gateway.calls
    gateway.client.connect()


@pytest.mark.parametrize("project", [".", "relative/project", "", "~/project"])
def test_remote_project_must_be_explicit_absolute_path(gateway, project):
    with pytest.raises(ValueError, match="absolute.*gateway"):
        Agent(project, client=gateway.client)
    assert not gateway.calls


@pytest.mark.parametrize(
    "options",
    [
        {"token": "test-token"},
        {"gateway_url": "https://gateway.example.com"},
        {"executable": "custom-vis"},
        {"startup_timeout": 10},
        {"timeout": 10},
    ],
)
def test_transport_options_are_not_agent_options(tmp_path, options):
    with pytest.raises(TypeError):
        Agent(tmp_path, **options)


def test_shared_layer_keeps_distinct_agents_alive(gateway):
    with gateway.agent() as first, gateway.agent() as second:
        assert first.session.id != second.session.id
        first.close()
        second.run("Still available")
        assert gateway.submissions[-1][0] == second.session.id
    assert not any(method == "DELETE" for method, *_ in gateway.calls)


def test_local_layer_is_borrowed_too(tmp_path, monkeypatch):
    client = Client.local(home=tmp_path / "service")
    close_calls = []
    close = client.close
    monkeypatch.setattr(client, "close", lambda: close_calls.append(True))
    try:
        Agent(tmp_path, client=client).close()
        assert not close_calls
    finally:
        close()


def test_agent_accepts_transport_independent_layer(gateway):
    # A client can be borrowed without a local executable or filesystem.
    with gateway.agent("/remote/project") as agent:
        agent.run("A transport-neutral request")
    assert gateway.sessions[0]["root"] == "/remote/project"
    assert gateway.requests[0]["request"] == "A transport-neutral request"


def test_invalid_client_is_rejected_before_default_engine():
    with pytest.raises(TypeError, match="must be a Client"):
        Agent(client=object())


def test_tools_reach_the_new_conversation(gateway):
    with gateway.agent(tools=("-py.lint_code", "py.repl_*")):
        assert gateway.sessions[0]["tools"] == ["-py.lint_code", "py.repl_*"]


@pytest.mark.parametrize("tools", ["py.lint_code", [1]])
def test_tools_must_be_names(gateway, tools):
    with pytest.raises(TypeError, match="tool names"):
        Agent("/work", client=gateway.client, tools=tools)
    assert not gateway.calls


class Delivery(BaseModel):
    model_config = ConfigDict(extra="forbid")

    quote_cents: int = Field(ge=0)
    express: bool

    @field_validator("quote_cents")
    @classmethod
    def require_whole_dollars(cls, value):
        if value % 100:
            raise ValueError("quote must be in whole dollars")
        return value


def completed(markdown, turn_id="turn-one"):
    """A completed turn record whose final prose block is `markdown`."""
    return {
        "turn_id": turn_id,
        "status": "completed",
        "content": [{"type": "prose", "markdown": markdown}],
    }


def test_structured_result_uses_final_prose_and_reuses_conversation(gateway):
    result = {
        "turn_id": "turn-one",
        "status": "completed",
        "content": [
            {"type": "tool", "output": {"quote_cents": 999}},
            {"type": "reasoning", "text": "not the answer"},
            {"type": "prose", "markdown": "Earlier progress"},
            {"type": "prose", "markdown": '{"quote_cents": 1200, "express": true}'},
        ],
    }
    with gateway.agent() as agent:
        gateway.answers = [result]
        quote = agent.run(
            "Quote delivery without changing files.",
            response_model=Delivery,
            timeout=12,
            provider="example",
        )
        assert quote == Delivery(quote_cents=1200, express=True)
        request = gateway.requests[-1]["request"]
        assert "Quote delivery without changing files." in request
        assert '"quote_cents"' in request and '"express"' in request
        assert gateway.requests[-1]["provider"] == "example"
        assert agent.run("Follow up")["status"] == "completed"
        assert len(gateway.requests) == 2
        assert agent.run("No schema", response_model=None) == result
        assert gateway.requests[-1]["request"] == "No schema"
    assert len({sid for sid, _ in gateway.submissions}) == 1


def test_structured_root_model_requests_an_array_not_an_object(gateway):
    class Scores(RootModel[list[int]]):
        pass

    with gateway.agent() as agent:
        gateway.answers = [completed("[10, 20]")]
        assert agent.run("Return scores", response_model=Scores) == Scores([10, 20])
        prompt = gateway.requests[-1]["request"]
        assert '"type": "array"' in prompt
        assert "JSON object" not in prompt


@pytest.mark.parametrize("status", ["failed", "cancelled", "suspended", "error"])
def test_structured_result_does_not_parse_unsuccessful_turn(gateway, status):
    with gateway.agent() as agent:
        result = {
            "turn_id": "turn-one",
            "status": status,
            "content": [
                {"type": "error", "code": "turn_failed", "message": "provider down"},
                {"type": "prose", "markdown": '{"quote_cents": 1200, "express": true}'},
            ],
        }
        gateway.answers = [result]
        with pytest.raises(errors.StructuredOutputError) as failure:
            agent.run("Quote", response_model=Delivery)
        assert failure.value.turn == result
        assert failure.value.errors == [
            {
                "path": "$",
                "message": f"the turn ended with status {status}: provider down",
                "source": "turn",
            }
        ]
        assert str(failure.value).startswith("Delivery turn did not complete")
        assert len(gateway.requests) == 1


def test_structured_result_corrects_answer_in_same_conversation(gateway):
    with gateway.agent() as agent:
        gateway.answers = [
            completed('{"quote_cents": 1201}'),
            completed('{"quote_cents": 1201, "express": true}', "turn-two"),
            completed('{"quote_cents": 1200, "express": true}', "turn-three"),
        ]
        quote = agent.run(
            "Quote",
            response_model=Delivery,
            provider="example",
            attachments=["upload-1"],
            idempotency_key="quote-1",
        )
    assert quote == Delivery(quote_cents=1200, express=True)
    first, second, third = gateway.requests
    assert first["provider"] == second["provider"] == third["provider"] == "example"
    assert first["attachments"] == ["upload-1"]
    assert first["idempotency_key"] == "quote-1"
    assert "attachments" not in second and "attachments" not in third
    assert len({row["idempotency_key"] for row in gateway.requests}) == 3
    assert "- $.express: required property is missing" in second["request"]
    assert '"quote_cents"' in second["request"]
    assert (
        "- $.quote_cents: Value error, quote must be in whole dollars (input: 1201)"
        in third["request"]
    )
    assert len({sid for sid, _ in gateway.submissions}) == 1


def test_structured_result_reports_every_attempt(gateway):
    answer = '{"quote_cents": -1, "express": "yes"}'
    turns = [completed(answer, f"turn-{number}") for number in range(3)]
    with gateway.agent() as agent:
        gateway.answers = turns
        with pytest.raises(errors.StructuredOutputError) as failure:
            agent.run("Quote", response_model=Delivery)
        assert len(gateway.requests) == 3
    problems = [
        {
            "path": "$.quote_cents",
            "message": "does not satisfy minimum 0 (input: -1)",
            "source": "schema",
        },
        {
            "path": "$.express",
            "message": 'expected boolean, got string (input: "yes")',
            "source": "schema",
        },
    ]
    error = failure.value
    assert error.attempts == [
        {"turn": turn, "answer": answer, "errors": problems} for turn in turns
    ]
    assert error.turn == turns[-1] and error.errors == problems
    summary, *details = str(error).splitlines()
    assert "3 attempt" in summary and "turn turn-2" in summary
    assert details == [
        f"- {problem['path']}: {problem['message']}" for problem in problems
    ]
    assert error.__cause__ is None and error.__context__ is None


@pytest.mark.parametrize(
    ("content", "problem"),
    [
        ([], ("$", "the turn has no final text answer", "answer")),
        (
            [{"type": "tool", "output": {"quote_cents": 1200}}],
            ("$", "the turn has no final text answer", "answer"),
        ),
        (
            "not JSON",
            ("$", "the answer starts with text instead of a JSON value", "json"),
        ),
        (
            '```json\n{"quote_cents": 1200, "express": true}\n```',
            (
                "$",
                "the answer is wrapped in a Markdown code fence; "
                "send only the JSON value",
                "json",
            ),
        ),
        (
            '{"quote_cents": 1200, "express": true} trailing text',
            (
                "$",
                "text follows the JSON value at line 1, column 40; "
                "send exactly one JSON value",
                "json",
            ),
        ),
        (
            '{"quote_cents": -1, "quote_cents": 1200, "express": true}',
            ("$", 'object has duplicate member "quote_cents"', "json"),
        ),
        (
            '{"quote_cents": 1e400, "express": true}',
            ("$", "number 1e400 is outside the finite JSON number range", "json"),
        ),
        (
            '{"quote_cents": NaN, "express": true}',
            ("$", "NaN is not valid JSON", "json"),
        ),
        (
            '{"quote_cents": 1200}',
            ("$.express", "required property is missing", "schema"),
        ),
        (
            '{"quote_cents": 1200, "express": true, "other": 1}',
            (
                "$",
                "Additional properties are not allowed ('other' was unexpected)",
                "schema",
            ),
        ),
        (
            '{"quote_cents": true, "express": true}',
            (
                "$.quote_cents",
                "expected integer, got boolean (input: true)",
                "schema",
            ),
        ),
        (
            '{"quote_cents": 1201, "express": true}',
            (
                "$.quote_cents",
                "Value error, quote must be in whole dollars (input: 1201)",
                "pydantic",
            ),
        ),
    ],
)
def test_structured_result_explains_invalid_answer(gateway, content, problem):
    if isinstance(content, str):
        content = [{"type": "prose", "markdown": content}]
    result = {"turn_id": "turn-one", "status": "completed", "content": content}
    path, message, source = problem
    with gateway.agent() as agent:
        gateway.answers = [result]
        with pytest.raises(errors.StructuredOutputError) as failure:
            agent.run("Quote", response_model=Delivery, max_corrections=0)
        assert len(gateway.requests) == 1
    assert failure.value.turn == result
    assert failure.value.errors == [
        {"path": path, "message": message, "source": source}
    ]
    summary, *details = str(failure.value).splitlines()
    assert "1 attempt" in summary and "turn turn-one" in summary
    assert details == [f"- {path}: {message}"]


def test_structured_errors_never_print_whole_values(gateway):
    class Profile(BaseModel):
        name: str
        age: int

    class Account(BaseModel):
        model_config = ConfigDict(hide_input_in_errors=True)

        balance: int = Field(ge=0)
        token: str

    with gateway.agent() as agent:
        gateway.answers = [
            completed('{"name": "canary-name"}'),
            completed('[{"name": "canary-name", "age": 3}]', "turn-two"),
            completed('{"balance": -7, "token": "canary-token"}', "turn-three"),
            completed('{"balance": 1e999, "token": "canary-token"}', "turn-four"),
        ]
        with pytest.raises(errors.StructuredOutputError) as profile:
            agent.run("Profile", response_model=Profile, max_corrections=1)
        with pytest.raises(errors.StructuredOutputError) as account:
            agent.run("Account", response_model=Account, max_corrections=1)
        corrections = [row["request"] for row in gateway.requests]
    assert "- $.age: required property is missing" in corrections[1]
    assert profile.value.errors[0]["message"] == "expected object, got array"
    assert "- $.balance: does not satisfy minimum 0\n" in corrections[3]
    assert account.value.errors[0]["message"] == (
        "a number is outside the finite JSON number range"
    )
    for text in [
        corrections[1],
        corrections[3],
        str(profile.value),
        str(account.value),
    ]:
        assert "canary" not in text and "-7" not in text and "1e999" not in text


def test_structured_patterns_match_in_linear_time(gateway):
    exponential = r"^(a+)+$"
    hostile = "a" * 26 + "!"

    class Code(BaseModel):
        code: str = Field(pattern=exponential)
        tags: dict[Annotated[str, Field(pattern=exponential)], int] = {}

    with gateway.agent() as agent:
        gateway.answers = [
            completed(json.dumps({"code": hostile})),
            completed(json.dumps({"code": "aa", "tags": {"aaa": "x", hostile: 1}})),
        ]
        started = time.monotonic()
        with pytest.raises(errors.StructuredOutputError) as code:
            agent.run("Code", response_model=Code, max_corrections=0)
        with pytest.raises(errors.StructuredOutputError) as tags:
            agent.run("Code", response_model=Code, max_corrections=0)
    assert time.monotonic() - started < 1
    assert code.value.errors == [
        {
            "path": "$.code",
            "message": f'does not satisfy pattern "{exponential}" (input: "{hostile}")',
            "source": "schema",
        }
    ]
    assert tags.value.errors == [
        {
            "path": "$.tags.aaa",
            "message": 'expected integer, got string (input: "x")',
            "source": "schema",
        }
    ]


def link_note(schema):
    schema["properties"]["note"] = {"$ref": "https://schemas.example.com/note.json"}


class Linked(BaseModel):
    model_config = ConfigDict(json_schema_extra=link_note)

    note: str


@pytest.mark.parametrize(
    ("options", "failure", "message"),
    [
        ({"response_model": dict}, TypeError, "BaseModel"),
        ({"response_model": Linked}, ValueError, "self-contained"),
        ({"response_model": Delivery, "max_corrections": True}, TypeError, "integer"),
        ({"response_model": Delivery, "max_corrections": -1}, ValueError, "negative"),
        ({"response_model": Delivery, "timeout": 0}, ValueError, "timeout"),
    ],
)
def test_structured_result_rejects_invalid_options_before_connect(
    gateway, options, failure, message
):
    agent = Agent("/work", client=gateway.client)
    try:
        with pytest.raises(failure, match=message):
            agent.run("Quote", **options)
        assert not gateway.requests
    finally:
        agent.close()


def test_structured_result_does_not_retry_timeout(gateway):
    gateway.answers = [{"status": "running"}]
    with gateway.agent() as agent:
        with pytest.raises(errors.VisTimeout):
            agent.run("Quote", response_model=Delivery, timeout=0.08)
    assert len(gateway.requests) == 1
    assert not any(path.endswith("/cancel") for _, path, *_ in gateway.calls)


def test_structured_result_needs_time_left_for_a_correction(gateway):
    def slow_invalid_answer():
        time.sleep(0.09)
        return completed('{"quote_cents": 1200}')

    gateway.answers = [slow_invalid_answer]
    with gateway.agent() as agent:
        with pytest.raises((errors.StructuredOutputError, errors.VisTimeout)):
            agent.run("Quote", response_model=Delivery, timeout=0.05)
    assert len(gateway.requests) == 1


def test_final_answer_uses_typed_answer_conversation_only(gateway):
    blocks = [
        {"type": "conversation", "phase": "progress", "text": "I will check."},
        {"type": "conversation", "phase": "answer", "text": '{"quote_cents": 1200,'},
        {"type": "visual", "markdown": "```mermaid\ngraph TD; A-->B\n```"},
        {"type": "conversation", "phase": "answer", "text": '"express": true}'},
    ]
    result = {"status": "completed", "turn_id": "turn-one", "content": blocks}
    gateway.answers = [
        result,
        {**result, "content": [blocks[0], blocks[2]]},
        {
            **result,
            "content": [{"type": "silence", "reason": "user_requested"}, blocks[2]],
        },
    ]
    with gateway.agent() as agent:
        assert agent.run("Quote", response_model=Delivery) == Delivery(
            quote_cents=1200, express=True
        )
        for _ in range(2):
            with pytest.raises(errors.StructuredOutputError) as missing:
                agent.run("Quote", response_model=Delivery, max_corrections=0)
            assert missing.value.errors == [
                {
                    "path": "$",
                    "message": "the turn has no final text answer",
                    "source": "answer",
                }
            ]
