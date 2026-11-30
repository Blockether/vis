"""The SDK test host for the review app."""

import json
import os
import subprocess
import time

import pytest
from blockether import vis
from vis_lang_interface import process


@pytest.fixture(autouse=True)
def local_processes(monkeypatch):
    """Run the suite's Git commands without a Vis host or a jail."""

    def run(command, *, cwd=None, timeout_s=300, stdin=None, env=None, read_write=()):
        argv = tuple(map(str, command))
        started = time.monotonic()
        child_env = dict(os.environ)
        for name, value in (env or {}).items():
            if value is None:
                child_env.pop(name, None)
            else:
                child_env[name] = value
        try:
            result = subprocess.run(
                argv,
                cwd=cwd,
                timeout=timeout_s,
                input=stdin,
                env=child_env,
                text=True,
                capture_output=True,
                check=False,
            )
        except FileNotFoundError as error:
            raise process.ToolMissing(str(error)) from error
        except subprocess.TimeoutExpired as error:
            raise process.ToolTimeout(str(error)) from error
        return process.ToolRun(
            argv,
            result.returncode,
            result.stdout,
            result.stderr,
            int((time.monotonic() - started) * 1000),
        )

    monkeypatch.setattr(process, "run", run)


class Recorder:
    """Follow the newest view recorded by a local backend."""

    def __init__(self, backend):
        self.backend = backend
        self.view = None
        self.callback = None

    def __getattr__(self, name):
        return getattr(self.view, name)

    def send(self, kind, node_id="", **fields):
        """Give the app one event, as a surface does."""
        self.callback(vis.ui.ViewEvent(type=kind, node_id=node_id, seq=0, **fields))

    def ids(self):
        return [node["id"] for node in json.loads(self.view.view_json())["nodes"]]


@pytest.fixture
def recorder(monkeypatch):
    attach = vis.View.attach
    with (
        vis.testing.LocalBackend() as backend,
        backend.bind(owner="vis-review", session_id="s1"),
    ):
        recorded = Recorder(backend)

        def opened(*args, **options):
            view = attach(*args, **options)
            recorded.view = backend.live_view(view.id)
            recorded.callback = options["on_event"]
            return view

        monkeypatch.setattr(vis.View, "attach", opened)
        yield recorded
