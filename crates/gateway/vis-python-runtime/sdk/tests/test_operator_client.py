"""Exercise scoped operator access without invoking any real CLI."""

import asyncio
import shutil
import subprocess
from pathlib import Path

import pytest
from blockether.vis import AsyncClient, Client, _binding, errors

VIS = str(Path(__file__).resolve().with_name("fixture-vis"))


@pytest.fixture(autouse=True)
def agent(monkeypatch):
    calls = []
    grant = "a" * 32

    def run(args, **options):
        calls.append(args)
        assert options["stdin"] == subprocess.DEVNULL
        assert options["timeout"] > 0
        if args[-2:] == ["check", "projects-read"]:
            return subprocess.CompletedProcess(args, 0, grant.encode() + b"\n")
        if args[-2:] == ["projects-list", grant]:
            return subprocess.CompletedProcess(args, 0, b'{"projects":[]}')
        return subprocess.CompletedProcess(args, 3, b"private failure")

    monkeypatch.setattr(shutil, "which", lambda _: VIS)
    monkeypatch.setattr(subprocess, "run", run)
    return calls


def test_local_scope_and_close(agent):
    with Client.operator() as client:
        assert client.routes.get_projects() == {"projects": []}
        with pytest.raises(errors.PermissionDenied):
            client.routes.get_sessions()
        with pytest.raises(errors.PermissionDenied):
            client.routes.get_projects(query={"extra": "1"})
    with pytest.raises(errors.PermissionDenied):
        client.routes.get_projects()
    assert agent == [
        [VIS, "sdk", "check", "projects-read"],
        [VIS, "sdk", "check", "projects-read"],
        [VIS, "sdk", "projects-list", "a" * 32],
    ]


def test_revoked_client_does_not_adopt_new_grant(monkeypatch):
    client = Client.operator()

    def replaced(args, **options):
        if "projects-list" in args:
            return subprocess.CompletedProcess(args, 3, b"private failure")
        return subprocess.CompletedProcess(args, 0, b"b" * 32 + b"\n")

    monkeypatch.setattr(subprocess, "run", replaced)
    for action in (client.connect, client.renew, client.routes.get_projects):
        with pytest.raises(errors.PermissionDenied, match="native session"):
            action()
    client.close()


def test_remote_alias(agent):
    async def read():
        async with await AsyncClient.remote("office") as client:
            assert await client.routes.get_projects() == {"projects": []}

    asyncio.run(read())
    assert len(agent) == 3
    assert all(call[:4] == [VIS, "--gateway", "office", "sdk"] for call in agent)


@pytest.mark.parametrize(
    "alias", [None, "", "local", "--help", "a" * 32, "https://example"]
)
def test_no_local_fallback(agent, alias):
    with pytest.raises(ValueError):
        Client.remote(alias)
    assert not agent


def test_missing_cli_never_starts_service(agent, monkeypatch):
    monkeypatch.setattr(shutil, "which", lambda _: None)
    with pytest.raises(errors.TransportError):
        Client.operator()
    assert not agent


@pytest.mark.parametrize(
    "status, error",
    [
        (0, errors.ProtocolError),
        (2, errors.TransportError),
        (3, errors.PermissionDenied),
    ],
)
def test_fail_closed_and_redact(monkeypatch, status, error):
    def failure(args, **options):
        return subprocess.CompletedProcess(args, status, b"private failure")

    monkeypatch.setattr(subprocess, "run", failure)
    with pytest.raises(error) as caught:
        Client.remote("office")
    assert "private" not in str(caught.value)


def test_host_cannot_use_operator_client(agent):
    with (
        _binding.bind(_binding.Binding(object(), "host")),
        pytest.raises(errors.PermissionDenied),
    ):
        Client.operator()
    assert not agent
