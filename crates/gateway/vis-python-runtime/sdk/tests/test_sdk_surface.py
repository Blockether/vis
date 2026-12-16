"""Check that the SDK and the gateway agree on the shared operations."""

import asyncio
from pathlib import Path
from runpy import run_path

import pytest
from blockether.vis import Client, Shell, errors, secrets, types
from blockether.vis._backend._routes import RouteBackend, RouteDispatch, RouteRequest
from blockether.vis._binding import Binding
from sdk_paths import SDK
from test_client import compatible, endpoint

CHECK = run_path(str(SDK / "check_sdk.py"))["check"]


def assert_rule(rule):
    failures = CHECK((rule,))
    assert not failures, "\n".join(
        f"rule {n}: {name}: {reason}" for n, name, reason in failures
    )


@pytest.mark.parametrize("rule", (5, 6, 7, 8))
def test_gateway_surface(rule):
    assert_rule(rule)


@pytest.mark.parametrize("rule", (1, 2, 3, 4, 9))
def test_public_surface(rule):
    assert_rule(rule)


def test_dispatch_uses_the_bound_owner_and_preserves_json_null():
    binding = Binding(backend=None, flavor="host", owner="notes")
    assert RouteDispatch().resolve(
        "state.set", {"key": "current", "value": None, "owner": "other"}, binding
    ) == RouteRequest(
        "PUT",
        "/v1/state/:owner/:key",
        {"owner": "notes", "key": "current"},
        {},
        {"value": None},
    )


def test_dispatch_resolves_session_from_an_entity_before_the_binding():
    binding = Binding(backend=None, flavor="host", session_id="current")
    request = RouteDispatch().resolve(
        "Shell.poll", {"self": {"session_id": "other", "id": "build"}}, binding
    )
    assert request == RouteRequest(
        "GET",
        "/v1/sessions/:sid/shell/:shell-id",
        {"sid": "other", "shell-id": "build"},
        {},
        None,
    )


def test_secret_list_reads_the_bound_session():
    def respond(method, path, body):
        if reply := compatible(method, path, body):
            return reply
        assert (method, path) == ("GET", "/v1/sessions/session/secrets")
        return 200, {"secrets": []}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        with client.bind(session="session"):
            assert secrets.list() == []


def test_shell_list_reads_the_named_gateway_collection():
    def respond(method, path, body):
        if reply := compatible(method, path, body):
            return reply
        assert (method, path) == ("GET", "/v1/sessions/session/shell")
        return 200, {"shell": [{"id": "build", "session_id": "session"}]}

    with endpoint(respond) as (url, _), Client.gateway(url) as client:
        with client.bind(session="session"):
            (handle,) = Shell.list()
        assert (type(handle), handle.id) == (Shell, "build")
    assert types.ShellStatus.__name__ == "ShellStatus"


def test_setting_dispatch_reads_the_effective_session_value():
    binding = Binding(backend=None, flavor="sync", session_id="current")
    request = RouteDispatch().resolve(
        "Setting.get", {"self": {"name": "own_setting", "scope": None}}, binding
    )
    assert request == RouteRequest(
        "GET",
        "/v1/settings",
        {},
        {"scope": "session", "target_id": "current", "ids": "own_setting"},
        None,
    )


def test_dispatch_refuses_unknown_operations():
    with pytest.raises(errors.VisError, match="unknown SDK operation"):
        RouteDispatch().resolve("state.other", {}, Binding(backend=None, flavor="host"))


def test_route_backend_writes_and_reads_binary_files():
    class Backend(RouteBackend):
        def _request(self, method, path, path_params, query, body, timeout):
            if path.endswith("/write"):
                assert body == {
                    "path": "file.bin",
                    "data": "AP8=",
                    "encoding": "base64",
                    "append": False,
                }
                return {"value": 2}
            return {"value": "AP8="}

    backend = Backend()
    binding = Binding(backend=backend, flavor="sync", session_id="current")
    assert (
        backend.call(
            "fs.write",
            {"path": Path("file.bin"), "data": b"\x00\xff", "append": False},
            binding,
        )
        == 2
    )
    assert backend.call("fs.read", {"path": Path("file.bin")}, binding) == b"\x00\xff"


def test_async_input_wait_uses_the_id_from_the_create_response():
    calls = []

    class Backend(RouteBackend):
        async def _arequest(self, method, path, path_params, query, body, timeout):
            calls.append((method, path_params, query))
            if method == "POST":
                return {"request_id": "form"}
            return {"answer": None if len(calls) == 2 else {"is_submitted": True}}

    backend = Backend()
    binding = Binding(backend=backend, flavor="async", session_id="current")
    answer = asyncio.run(
        backend.acall(
            "hitl.ask", {"title": "Confirm", "nodes": (), "options": {}}, binding
        )
    )
    assert answer == {"is_submitted": True}
    assert calls == [
        ("POST", {"sid": "current"}, {}),
        ("GET", {"sid": "current", "view-id": "form"}, {"wait_ms": 1000}),
        ("GET", {"sid": "current", "view-id": "form"}, {"wait_ms": 1000}),
    ]
