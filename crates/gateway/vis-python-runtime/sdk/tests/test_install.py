"""The SDK runs the Vis engine of its own release and installs only that engine.

The tests serve fake release assets, so they need no network.
"""

import hashlib
import importlib.metadata
import importlib.resources
import io
import json
import platform
import subprocess
import sys
import tarfile
import urllib.error
import urllib.request
from pathlib import Path

import pytest
from blockether.vis import Client, errors, machine

TAG = "v9.9.9"
SHA = "a" * 40
ASSET = "vis-agent-linux-x64.tar.gz"
BASE = f"https://github.com/Blockether/vis/releases/download/{TAG}"


def _bundle(stamp=f"9.9.9 {SHA} release 2026-01-01T00:00:00Z"):
    """Return a gzip tar with the layout of `bin/stage-release-bundle`."""
    files = {
        "vis-agent": (b"#!/bin/sh\n", 0o755),
        "vis-agent-native": (b"#!/bin/sh\n", 0o755),
        "vis-agent-native.build": (f"{stamp}\n".encode(), 0o644),
        "install-vis-agent": (b"#!/bin/sh\n", 0o755),
    }
    buffer = io.BytesIO()
    with tarfile.open(fileobj=buffer, mode="w:gz") as tar:
        for name, (data, mode) in files.items():
            info = tarfile.TarInfo(f"./{name}")
            info.size = len(data)
            info.mode = mode
            tar.addfile(info, io.BytesIO(data))
    return buffer.getvalue()


@pytest.fixture
def isolated(tmp_path, monkeypatch):
    monkeypatch.setenv("HOME", str(tmp_path / "home"))
    monkeypatch.setenv("VIS_HOME", str(tmp_path / "vis"))
    monkeypatch.setenv("PATH", str(tmp_path / "path"))
    monkeypatch.delenv("VIS_NO_AUTO_INSTALL", raising=False)
    monkeypatch.setattr(
        importlib.metadata, "distribution", lambda _: _Distribution("9.9.9")
    )
    monkeypatch.setattr(sys, "platform", "linux")
    monkeypatch.setattr(platform, "machine", lambda: "x86_64")
    # Keep the test independent of the installed wheel.
    package = tmp_path / "package"
    package.mkdir()
    (package / "release-tag").write_text(TAG)
    files = importlib.resources.files
    monkeypatch.setattr(
        importlib.resources,
        "files",
        lambda name: package if name == "blockether.vis" else files(name),
    )
    return tmp_path


def _serve(monkeypatch, bundle=None, digest=None, missing=()):
    bundle = _bundle() if bundle is None else bundle
    digest = digest or hashlib.sha256(bundle).hexdigest()
    files = {
        "SHA256SUMS": f"{digest}  {ASSET}\n0000  vis-tui-linux-x64.tar.gz\n".encode(),
        ASSET: bundle,
    }
    requested = []

    def open_url(url, *, timeout):
        requested.append(url)
        name = url.rsplit("/", 1)[-1]
        if name in missing or name not in files:
            raise urllib.error.HTTPError(url, 404, "Not Found", None, None)
        return io.BytesIO(files[name])

    monkeypatch.setattr(urllib.request, "urlopen", open_url)
    return requested


def _installed_vis(root, stamp, track=None):
    """Install a launcher on PATH with a native engine in `$VIS_HOME/install`."""
    command = root / "path" / "vis-agent"
    command.parent.mkdir(parents=True, exist_ok=True)
    command.write_text("#!/bin/sh\n")
    command.chmod(0o755)
    install_dir = root / "vis" / "install"
    install_dir.mkdir(parents=True, exist_ok=True)
    native = install_dir / "vis-agent-native"
    native.write_text("#!/bin/sh\n")
    native.chmod(0o755)
    (install_dir / "vis-agent-native.build").write_text(f"{stamp}\n")
    if track:
        (install_dir / "track").write_text(f"{track}\n")
    return str(command)


class _WorkerStart(Exception):
    """The installer found a command and is about to start the worker."""


def command_for(isolated, monkeypatch):
    def start(command, **_options):
        raise _WorkerStart(command[0])

    with monkeypatch.context() as patch:
        patch.setattr(subprocess, "Popen", start)
        worker = Client.local(home=isolated / "service")
        try:
            with pytest.raises(_WorkerStart) as started:
                worker.connect()
            return str(started.value)
        finally:
            worker.close()


def test_installed_vis_of_the_same_release_is_used_without_download(
    isolated, monkeypatch
):
    command = _installed_vis(isolated, f"9.9.9 {SHA} release now", track="release")
    requested = _serve(monkeypatch)
    assert command_for(isolated, monkeypatch) == command
    assert requested == []


@pytest.mark.parametrize(
    ("stamp", "track"),
    [
        (f"9.9.8 {SHA} release now", "release"),
        (f"9.9.9 {SHA} beta now", "beta"),
        (f"9.9.9 {SHA} release now", "dev"),
    ],
    ids=["other-version", "beta-build", "dev-track"],
)
def test_installed_vis_of_another_build_gets_the_sdk_release(
    isolated, monkeypatch, stamp, track
):
    command = _installed_vis(isolated, stamp, track=track)
    _serve(monkeypatch)
    path = command_for(isolated, monkeypatch)
    assert path != command
    assert path == str(isolated / "vis" / "sdk" / TAG / "vis-agent")


def test_bundle_without_python_downloads_only_once(isolated, monkeypatch):
    requested = _serve(monkeypatch)
    path = command_for(isolated, monkeypatch)
    directory = isolated / "vis" / "sdk" / TAG
    assert path == str(directory / "vis-agent")
    # No terminal client, web app or desktop app: only the engine of this platform.
    assert requested == [f"{BASE}/SHA256SUMS", f"{BASE}/{ASSET}"]
    assert sorted(entry.name for entry in directory.iterdir()) == [
        "install-vis-agent",
        "vis-agent",
        "vis-agent-native",
        "vis-agent-native.build",
        "vis-agent.pinned",
    ]
    # The launcher runs the engine beside it, whatever track the user selected.
    assert (directory / "vis-agent.pinned").read_text() == f"{TAG}\n"
    requested.clear()
    assert command_for(isolated, monkeypatch) == path
    assert requested == []


def test_checksum_mismatch_installs_nothing(isolated, monkeypatch):
    _serve(monkeypatch, digest="0" * 64)
    with pytest.raises(errors.TransportError, match="does not match SHA256SUMS"):
        command_for(isolated, monkeypatch)
    assert not (isolated / "vis" / "sdk" / TAG).exists()


def test_bundle_of_another_release_installs_nothing(isolated, monkeypatch):
    _serve(monkeypatch, bundle=_bundle(f"9.9.8 {SHA} release now"))
    with pytest.raises(errors.TransportError, match="build stamp of another release"):
        command_for(isolated, monkeypatch)
    assert not (isolated / "vis" / "sdk" / TAG).exists()


def test_release_without_an_engine_never_falls_back_to_another_version(
    isolated, monkeypatch
):
    requested = _serve(monkeypatch, missing=("SHA256SUMS",))
    with pytest.raises(errors.TransportError, match=f"Vis {TAG} has no engine"):
        command_for(isolated, monkeypatch)
    assert requested == [f"{BASE}/SHA256SUMS"]


def test_opt_out_reports_the_missing_release(isolated, monkeypatch):
    monkeypatch.setenv("VIS_NO_AUTO_INSTALL", "1")
    requested = _serve(monkeypatch)
    with pytest.raises(
        errors.TransportError, match=f"Vis {TAG} is not installed.*install()"
    ):
        command_for(isolated, monkeypatch)
    assert requested == []


def test_install_downloads_now_and_force_downloads_again(isolated, monkeypatch):
    _installed_vis(isolated, f"9.9.9 {SHA} release now", track="release")
    monkeypatch.setenv("VIS_NO_AUTO_INSTALL", "1")
    requested = _serve(monkeypatch)
    path = machine.install()
    assert path == str(isolated / "vis" / "sdk" / TAG / "vis-agent")
    assert len(requested) == 2
    assert machine.install() == path
    assert len(requested) == 2
    assert machine.install(force=True) == path
    assert len(requested) == 4


def test_local_engine_reports_a_failed_download(isolated, monkeypatch):
    monkeypatch.setenv("VIS_NO_AUTO_INSTALL", "1")
    engine = Client.local(home=isolated / "service")
    with pytest.raises(
        errors.TransportError,
        match="could not start shared local gateway: .*VIS_NO_AUTO_INSTALL",
    ):
        engine.connect()
    engine.close()


def test_development_build_uses_any_installed_command(isolated, monkeypatch):
    monkeypatch.setattr(
        importlib.metadata, "distribution", lambda _: _Distribution("9.9.9.dev0")
    )
    (isolated / "package" / "release-tag").unlink()
    command = _installed_vis(isolated, f"9.9.8 {SHA} release now", track="dev")
    requested = _serve(monkeypatch)
    assert command_for(isolated, monkeypatch) == command
    assert requested == []


class _Distribution:
    def __init__(self, version, direct_url=None):
        self.version = version
        self._direct_url = direct_url

    def read_text(self, name):
        return json.dumps(self._direct_url) if self._direct_url else None


@pytest.mark.parametrize(
    ("version", "direct_url", "embedded", "expected"),
    [
        ("0.10.0", None, "v1.9.0", "v1.9.0"),
        ("0.10.0", None, None, None),
        ("0.2.47.dev12", None, f"beta-{SHA}", f"beta-{SHA}"),
        ("0.2.47.dev12", None, None, None),
        ("0.2.46", {"dir_info": {"editable": True}}, None, None),
    ],
    ids=["release", "untagged", "beta", "unrecorded-dev", "editable"],
)
def test_sdk_tag(isolated, monkeypatch, version, direct_url, embedded, expected):
    monkeypatch.setattr(
        importlib.metadata, "distribution", lambda _: _Distribution(version, direct_url)
    )
    (isolated / "package" / "release-tag").unlink()
    if embedded:
        (isolated / "package" / "release-tag").write_text(embedded)

    requested = _serve(monkeypatch, missing=("SHA256SUMS",))
    command = _installed_vis(isolated, f"{version} {SHA} release now", track="release")
    if expected is None or expected == f"v{version}":
        assert command_for(isolated, monkeypatch) == command
        assert requested == []
    else:
        with pytest.raises(
            errors.TransportError, match=f"Vis {expected} has no engine"
        ):
            command_for(isolated, monkeypatch)
        assert requested == [
            f"https://github.com/Blockether/vis/releases/download/{expected}/SHA256SUMS"
        ]


def test_the_sdk_imports_without_posix_locks():
    # Windows has no fcntl: a top-level import there breaks `import blockether.vis`.
    import ast

    package = Path(importlib.resources.files("blockether.vis"))
    unconditional = []
    for source in sorted(package.rglob("*.py")):
        for node in ast.parse(source.read_text(encoding="utf-8")).body:
            names = []
            if isinstance(node, ast.Import):
                names = [alias.name for alias in node.names]
            elif isinstance(node, ast.ImportFrom):
                names = [node.module or ""]
            if "fcntl" in names:
                unconditional.append(str(source.relative_to(package)))
    assert unconditional == []
