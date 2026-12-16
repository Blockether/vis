"""The SDK outside Vis reads local state and accepts schema-backed payloads.

The legacy backend still provides terminal dry-run behavior.
"""

import json
import logging
import os
import signal
import subprocess
import sys
import textwrap
import threading
import time
from concurrent.futures import CancelledError, wait
from datetime import UTC, datetime
from pathlib import Path
from types import ModuleType, SimpleNamespace

import _shell_runtime
import blockether.vis as vis
import pytest
from blockether.vis import Session, View, _binding, _contracts, _outside, errors
from blockether.vis._backend.host import HostBackend
from blockether.vis._declare import discover
from jsonschema import Draft202012Validator


def test_missing_attachment_quotes_its_name_as_json():
    with pytest.raises(RuntimeError) as error:
        _outside.get_attachment('café/\x00\n".txt', None)
    assert r'"caf\u00e9\/\u0000\n\".txt"' in str(error.value)


@pytest.fixture(autouse=True)
def outside_home(tmp_path, monkeypatch):
    monkeypatch.setenv("VIS_OUTSIDE_HOME", str(tmp_path))
    monkeypatch.delenv("VIS_OUTSIDE_ANSWERS", raising=False)
    _outside.answer_with({})
    try:
        yield tmp_path
    finally:
        _outside.answer_with({})


@pytest.fixture(autouse=True)
def stop_log_sweepers():
    yield
    sweepers = getattr(_outside, "_LOG_SWEEPERS", {})
    for stop, thread in list(sweepers.values()):
        stop.set()
        thread.join(5)
        assert not thread.is_alive()
    sweepers.clear()


class _OutsideBackend(HostBackend):
    """Use the host protocol without starting a Vis process."""

    def call(self, op, args, binding):
        if op == "secrets.reveal":
            return _outside.reveal_secret(args["handle"])
        if op == "secrets.forget":
            return _outside.forget_secret(args["handle"])
        return super().call(op, args, binding)


@pytest.fixture(autouse=True)
def host_binding(request):
    if request.node.name in {
        "test_sessions_refuse_without_a_bound_client",
        "test_session_bound_operations_refuse_without_the_host",
        "test_state_is_a_whole_mapping",
    }:
        yield
        return

    def live(*args):
        return _outside.live(*args)

    door = SimpleNamespace(**vars(_outside.host))
    door.live = live
    with _binding.bind(
        _binding.Binding(_OutsideBackend(door), "host", owner="test", session_id="test")
    ):
        yield door


# -- The protocol and the implementation -------------------------------------


def _observed(task, timeout):
    assert wait([task], timeout=timeout).done == {task}
    return task.result()


def test_session_root_tracks_outside_process_directory(tmp_path, monkeypatch):
    # Regression, #280: the public SDK must supply the same working root to extensions.
    monkeypatch.chdir(tmp_path)
    assert vis.context.session_root() == tmp_path
    assert isinstance(vis.context.session_root(), Path)


def test_project_root_tracks_outside_process_directory(tmp_path, monkeypatch):
    # Regression, #399: an extension reads its project root the same way inside and outside Vis.
    monkeypatch.chdir(tmp_path)
    assert vis.context.project_root() == tmp_path
    assert isinstance(vis.context.project_root(), Path)


def test_python_environment_defaults_to_project_outside_vis():
    # Regression, #379: py tools read this value to choose the shared interpreter.
    assert vis.python.environment() == "project"


def test_python_dependency_sync_defaults_to_auto_outside_vis():
    # py tools read this value to decide if they install the project's dependencies.
    assert vis.python.dependency_sync() == "auto"


def test_python_runtime_finds_vis_outside_the_engine(tmp_path, monkeypatch):
    # Regression, #479: an extension must not search PATH or guess the Vis home itself.
    agent = tmp_path / "bin" / "vis-agent"
    agent.parent.mkdir()
    agent.write_text("#!/bin/sh\n")
    agent.chmod(0o755)
    monkeypatch.setenv("PATH", str(agent.parent))
    runtime = vis.python.runtime()
    assert runtime.launcher == (str(agent),)
    assert runtime.python_executable is None
    assert runtime.uv_executable is None
    assert not hasattr(runtime, "python")
    assert not hasattr(runtime, "uv")
    assert not hasattr(runtime, "shared_packages")


def test_python_runtime_can_read_a_host_without_shared_packages():
    from blockether.vis.python import _runtime

    assert _runtime({"launcher": ["vis-agent"]}, None).launcher == ("vis-agent",)


def test_session_bound_operations_refuse_without_the_host():
    with pytest.raises(_outside.Refused, match="needs the Vis host's jail"):
        _outside.jailed_shell({"command": "true"})


def test_sessions_refuse_without_a_bound_client():
    # #405: a session operation without a client must fail, not start an engine.
    with pytest.raises(errors.NotBound, match="no Vis binding"):
        Session.list()
    with pytest.raises(errors.NotBound, match="no Vis binding"):
        Session.create()


# -- State, logs, secrets, environment -----------------------------------------


def test_state_survives_the_call_that_wrote_it(outside_home):
    _outside.state_put("deploy", {"env": "staging", "count": 2})
    assert _outside.state_get("deploy") == {"env": "staging", "count": 2}
    assert "deploy" in _outside.state_keys()
    assert (
        json.loads((outside_home / "state.json").read_text(encoding="utf-8"))["deploy"][
            "count"
        ]
        == 2
    )
    _outside.state_del("deploy")
    assert "deploy" not in _outside.state_keys()
    assert _outside.state_get("deploy") is None


def test_state_is_a_whole_mapping():
    with vis.testing.LocalBackend() as backend, backend.bind():
        vis.state.update({"repo": "acme/widgets", "count": 2})
        assert vis.state.get("count", 99) == 2
        vis.state.set("branch", "main")
        assert sorted(vis.state.keys()) == ["branch", "count", "repo"]
        assert dict(vis.state.items()) == {
            "repo": "acme/widgets",
            "count": 2,
            "branch": "main",
        }
        vis.state.delete("count")
        assert vis.state.get("count", "gone") == "gone"
        vis.state.clear()
        assert dict(vis.state.items()) == {}


def test_a_key_written_as_null_is_no_key_at_all():
    # JSON null reads the same way as a key that was never written.
    _outside.state_put("ghost", None)
    assert _outside.state_keys() == []
    assert _outside.state_get("ghost") is None


def test_a_secret_is_a_handle_until_it_is_revealed():
    handle = _outside._stash("hunter2")
    assert _contracts.validate("view", "secret_handle", handle) == handle
    assert "hunter2" not in handle
    assert vis.secrets.reveal(handle) == "hunter2"
    assert vis.secrets.forget(handle) is True
    assert vis.secrets.reveal(handle) is None


def test_host_env_reads_the_process_environment(monkeypatch):
    monkeypatch.setenv("VIS_TEST_TOKEN", "from-the-environment")
    assert vis.context.env("VIS_TEST_TOKEN") == "from-the-environment"
    assert vis.context.env("VIS_TEST_ABSENT", "fallback") == "fallback"


def test_registration_leaves_unset_declared_env_unset(monkeypatch):
    # Standalone registration wrote the text "None" for unset names; the engine omits them.
    monkeypatch.setenv("VIS_TEST_TOKEN", "from-the-environment")
    # setenv, then delenv, makes monkeypatch remove a leaked value after the test.
    monkeypatch.setenv("VIS_TEST_ABSENT", "removed after the test")
    monkeypatch.delenv("VIS_TEST_ABSENT")
    names = ["VIS_TEST_TOKEN", "VIS_TEST_ABSENT"]
    assert json.loads(_outside.declare_env(json.dumps(names))) == {
        "VIS_TEST_TOKEN": "from-the-environment"
    }
    module = ModuleType("env_example")
    module.ext = vis.Extension(
        name="env-example", description="Env", permissions={"env": names}
    )
    assert discover(module, resolve_env=_outside.declare_env) is module.ext
    assert "VIS_TEST_ABSENT" not in os.environ
    assert vis.context.env("VIS_TEST_ABSENT", "fallback") == "fallback"


def test_log_and_notify_go_to_stderr(capsys, caplog):
    with caplog.at_level(logging.INFO):
        logging.getLogger(__name__).info("a line")
    _outside.notify("something happened", "info")
    captured = capsys.readouterr()
    assert captured.out == ""
    assert "a line" in caplog.text
    assert "something happened" in captured.err


# -- Shell ---------------------------------------------------------------------


@pytest.mark.parametrize("with_outside", [False, True])
def test_log_sweep_preserves_fresh_empty_directories(tmp_path, with_outside):
    log_root = tmp_path / "logs"
    fresh = log_root / "2026-09-14"
    stale = log_root / "2026-09-13"
    fresh.mkdir(parents=True)
    stale.mkdir()
    if with_outside:
        (fresh / "outside").mkdir()
        (stale / "outside").mkdir()
        os.utime(stale / "outside", (0, 0))
    os.utime(stale, (0, 0))

    # A writer may be between mkdir and opening its log during a periodic sweep.
    _outside._sweep_logs(log_root)

    assert fresh.is_dir()
    if with_outside:
        assert (fresh / "outside").is_dir()
    assert not stale.exists()


def test_shell_runs_a_command_and_answers_the_engine_shape():
    run = _observed(_shell_runtime.start("printf hello"), 10)
    assert run["exit"] == 0
    assert run["out"] == "hello"
    assert run["status"] == "exited"
    Draft202012Validator(_contracts.schema("shell-result")).validate(run)
    assert run.logs()["out"] == "hello"


def test_a_completed_process_reports_its_final_state_without_a_result_reader():
    run = _shell_runtime.start("true")
    assert wait([run], timeout=5).done == {run}
    assert (run["status"], run["exit"], run["is_eof"]) == ("exited", 0, True)


def test_a_start_with_a_live_id_starts_no_second_process():
    # Before, the second start replaced the first run, and nothing could stop it.
    first = _shell_runtime.start("sleep 30", id="live-id-test")
    again = _shell_runtime.start("sleep 30", id="live-id-test")
    try:
        assert again["already_running"] is True
        assert again["pid"] == first["pid"]
    finally:
        assert first.cancel()
    with pytest.raises(CancelledError):
        _observed(again, 5)


# A command that read stdin hung for hours: nothing ever wrote to it and nothing closed it.
def test_shell_stdin_is_empty_unless_the_command_asks_for_input():
    started = time.monotonic()
    sh = _shell_runtime.start("cat; echo DONE:$?")
    run = _observed(sh, 10)
    assert run["status"] == "exited"
    assert run["out"] == "DONE:0\n"
    assert time.monotonic() - started < 5
    with pytest.raises(_outside.Refused, match="has exited"):
        sh.type("late")

    # A terminal is real: it echoes the typed line and knows its size.
    asker = _shell_runtime.start("read x; echo GOT:$x", is_tty=True)
    asker.type("typed")
    assert _observed(asker, 10)["out"] == "typed\nGOT:typed\n"
    sized = _shell_runtime.start("test -t 0 && stty size", is_tty=True)
    assert _observed(sized, 10)["out"] == "40 120\n"
    # Data for stdin ends with EOF, and each word stays one literal argument.
    fed = _shell_runtime.start(
        'cat; printf "<%s>"', stdin="fed\n", args=["a b", "$HOME", "*"]
    )
    assert _observed(fed, 10)["out"] == "fed\n<a b><$HOME><*>"
    binary = _shell_runtime.start("od -An -tx1", stdin={"base64": "AP8K"})
    assert _observed(binary, 10)["out"].split() == ["00", "ff", "0a"]
    with pytest.raises(ValueError, match="is_tty=True"):
        _shell_runtime.start("true", stdin="tty")


def _log_path(run):
    """Look up the private log without exposing its path in the wire result."""
    return Path(_outside._RUNS[run["id"]].log_path)


def _aged_log(path, days):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text("diagnostic")
    stamp = time.time() - days * 86400
    os.utime(path, (stamp, stamp))
    return path


@pytest.mark.parametrize("override", [False, True])
def test_shell_sweeps_old_logs_at_start_and_periodically(
    tmp_path, monkeypatch, override
):
    home = tmp_path / "home"
    monkeypatch.setattr(Path, "home", lambda: home)
    if override:
        log_root = tmp_path / "logs"
    else:
        monkeypatch.delenv("VIS_OUTSIDE_HOME")
        log_root = home / ".vis" / "logs"
    stale = _aged_log(log_root / "2020-01-01" / "outside" / "shell-old.log", 15)
    fresh = _aged_log(log_root / "2020-01-02" / "outside" / "shell-live.log", 1)
    other = _aged_log(log_root / "2020-01-01" / "gateway-old.log", 30)
    state = _aged_log(_outside.state_home() / "state.json", 30)
    swept = threading.Event()
    original = _outside._sweep_logs

    def sweep(root):
        original(root)
        swept.set()

    monkeypatch.setattr(_outside, "_sweep_logs", sweep)
    monkeypatch.setattr(_outside, "_LOG_SWEEP_INTERVAL_SECS", 0.01)
    run = _observed(_shell_runtime.start("printf retention"), 10)
    assert swept.wait(5)
    assert not stale.exists()
    assert not stale.parent.exists()
    assert fresh.exists() and other.exists() and state.exists()
    assert _log_path(run).exists()
    # No second shell is needed: the daemon removes logs created after startup.
    later = _aged_log(log_root / "2020-01-03" / "outside" / "shell-later.log", 15)
    swept.clear()
    deadline = time.monotonic() + 5
    # File unlink and parent removal are separate steps in the sweep thread.
    while later.parent.parent.exists() and time.monotonic() < deadline:
        assert swept.wait(1)
        swept.clear()
    assert not later.exists()
    assert not later.parent.parent.exists()
    sweepers = list(_outside._LOG_SWEEPERS.values())
    assert len(sweepers) == 1 and sweepers[0][1].daemon
    _observed(_shell_runtime.start("true"), 10)
    assert list(_outside._LOG_SWEEPERS.values()) == sweepers


@pytest.mark.parametrize("link_kind", ["root", "date", "outside", "file", "nested"])
def test_log_sweep_never_follows_symlinks(tmp_path, link_kind):
    root = tmp_path / "logs"
    target = tmp_path / "precious"
    suffix = {
        "root": "2020-01-01/outside/shell-keep.log",
        "date": "outside/shell-keep.log",
    }.get(link_kind, "shell-keep.log")
    victim = _aged_log(target / suffix, 30)
    if link_kind == "root":
        root.symlink_to(target, target_is_directory=True)
    else:
        dated = root / "2020-01-01"
        outside = dated / "outside"
        link = {
            "date": dated,
            "outside": outside,
            "file": outside / "shell-link.log",
            "nested": outside / "nested",
        }[link_kind]
        link.parent.mkdir(parents=True, exist_ok=True)
        link.symlink_to(
            victim if link_kind == "file" else target,
            target_is_directory=link_kind != "file",
        )
    _outside._sweep_logs(root)
    assert victim.read_text() == "diagnostic"
    assert (root if link_kind == "root" else link).is_symlink()


def test_log_sweep_uses_a_fourteen_day_mtime_cutoff(tmp_path, monkeypatch):
    now = 1_800_000_000
    monkeypatch.setattr(_outside.time, "time", lambda: now)
    root = tmp_path / "logs"
    old = _aged_log(root / "2020-01-01/outside/old.log", 15)
    edge = _aged_log(root / "2020-01-01/outside/edge.log", 14)
    fresh = _aged_log(root / "2020-01-01/outside/fresh.log", 13)
    invalid = _aged_log(root / "not-a-date/outside/keep.log", 30)
    _outside._sweep_logs(root)
    assert not old.exists()
    assert edge.exists() and fresh.exists() and invalid.exists()
    monkeypatch.setattr(_outside.time, "time", lambda: now + 1)
    _outside._sweep_logs(root)
    assert not edge.exists()
    assert fresh.exists()


def test_log_sweeper_retries_io_failure_and_keeps_its_original_root(
    tmp_path, monkeypatch
):
    original_home = tmp_path / "original"
    original_home.mkdir()
    monkeypatch.chdir(original_home)
    root = original_home / "logs"
    stale = _aged_log(root / "2020-01-01/outside/old.log", 30)
    elsewhere = tmp_path / "elsewhere"
    keep = _aged_log(elsewhere / "logs/2020-01-01/outside/keep.log", 30)
    first = threading.Event()
    done = threading.Event()
    calls = []
    original = _outside._sweep_logs

    def sweep(captured):
        calls.append(captured)
        if len(calls) == 1:
            first.set()
            raise OSError("temporary failure")
        original(captured)
        done.set()

    monkeypatch.setattr(_outside, "_sweep_logs", sweep)
    monkeypatch.setattr(_outside, "_LOG_SWEEP_INTERVAL_SECS", 0.01)
    _outside._start_log_sweeper(Path("logs"))
    assert first.wait(5)
    monkeypatch.chdir(elsewhere)
    monkeypatch.setenv("VIS_OUTSIDE_HOME", str(elsewhere))
    assert done.wait(5)
    assert len(calls) >= 2 and set(calls) == {root}
    assert not stale.exists()
    assert keep.exists()


def test_log_sweeper_start_failure_does_not_break_shell(monkeypatch):
    start = threading.Thread.start

    def fail_start(thread):
        if thread.name == "vis-outside-log-sweep":
            raise RuntimeError("cannot start log sweeper thread")
        return start(thread)

    with monkeypatch.context() as patched:
        patched.setattr(threading.Thread, "start", fail_start)
        run = _observed(_shell_runtime.start("printf survived"), 10)
        assert run["exit"] == 0 and run["out"] == "survived"
        assert not _outside._LOG_SWEEPERS
    _observed(_shell_runtime.start("true"), 10)
    assert len(_outside._LOG_SWEEPERS) == 1


@pytest.mark.parametrize("override", [False, True])
def test_shell_logs_use_the_utc_date_and_keep_state_separate(
    tmp_path, monkeypatch, override
):
    home = tmp_path / "home"
    monkeypatch.setattr(Path, "home", lambda: home)
    if override:
        log_root = tmp_path / "logs"
        state_root = tmp_path
    else:
        monkeypatch.delenv("VIS_OUTSIDE_HOME")
        log_root = home / ".vis" / "logs"
        state_root = home / ".vis" / "outside"
    started = datetime.fromisoformat("2026-09-14T00:00:01+00:00").timestamp()
    monkeypatch.setattr(_outside.time, "time", lambda: started)

    run = _observed(_shell_runtime.start("printf dated"), 10)

    assert run["exit"] == 0
    assert _log_path(run).parent == log_root / "2026-09-14" / "outside"
    assert _log_path(run).read_text() == "dated"
    assert _outside.state_home() == state_root
    assert not list(state_root.glob("shell-*.log"))


def test_shell_log_paths_survive_utc_midnight_without_overwriting(monkeypatch):
    clock = [datetime(2026, 9, 13, 23, 59, 59, tzinfo=UTC).timestamp()]
    monkeypatch.setattr(_outside.time, "time", lambda: clock[0])
    first = _observed(_shell_runtime.start("printf first"), 10)
    first_path = _log_path(first)
    clock[0] += 2
    second = _observed(_shell_runtime.start("printf second"), 10)
    third = _observed(_shell_runtime.start("printf third"), 10)

    assert first_path.parent.parent.name == "2026-09-13"
    assert _log_path(second).parent.parent.name == "2026-09-14"
    assert len({first_path, _log_path(second), _log_path(third)}) == 3
    assert "log_path" not in first.logs()
    assert first.logs()["out"] == first_path.read_text() == "first"
    assert second.logs()["out"] == "second"
    assert third.logs()["out"] == "third"


# A name mapped to None is unset for the child, as in the engine's shell.
@pytest.mark.parametrize(
    "environment",
    [None, {}, {"VIS_SHELL_OVERRIDE": "child"}, {"VIS_SHELL_OVERRIDE": None}],
)
def test_shell_environment_overlays_the_parent_without_mutating_it(
    monkeypatch, environment
):
    monkeypatch.setenv("VIS_SHELL_INHERITED", "parent")
    monkeypatch.setenv("VIS_SHELL_OVERRIDE", "parent")
    names = ["PATH", "VIS_SHELL_INHERITED", "VIS_SHELL_OVERRIDE"]
    expected = {name: os.environ.get(name) for name in names}
    expected.update(environment or {})
    import shlex

    command = shlex.join(
        [
            sys.executable,
            "-c",
            "import json, os; "
            f"print(json.dumps({{name: os.environ.get(name) for name in {names!r}}}))",
        ]
    )
    run = _observed(_shell_runtime.start(command, env=environment), 10)
    assert run["exit"] == 0
    assert json.loads(run["out"]) == expected
    assert os.environ["VIS_SHELL_OVERRIDE"] == "parent"


def test_shell_rejects_a_bad_environment_name_before_preparing_cwd(tmp_path):
    with pytest.raises(_outside.Refused, match="not an environment variable name"):
        _shell_runtime.start(
            "true", env={"VIS-BAD": "value"}, cwd=str(tmp_path / "missing")
        )


def test_a_shell_handle_stops_what_it_started():
    run = _shell_runtime.start("sleep 30")
    assert run["status"] == "running"
    assert run.cancel()
    assert not run.cancel()
    with pytest.raises(CancelledError):
        _observed(run, 5)


def _started_pid(run):
    # The command prints the pid of the child it started in the background.
    deadline = time.monotonic() + 5
    while time.monotonic() < deadline:
        out = run.logs()["out"].strip()
        if out:
            return int(out.splitlines()[0])
        time.sleep(0.02)
    raise AssertionError("the command printed no pid")


def _ends(pid):
    deadline = time.monotonic() + 5
    while time.monotonic() < deadline:
        try:
            os.kill(pid, 0)
        except ProcessLookupError:
            return True
        time.sleep(0.05)
    os.kill(pid, signal.SIGKILL)
    return False


# Report 2026-11-10: a stopped shell left the children of its command running under
# init, because only the command itself got the signal. `cancel()` ends the group.
def test_ending_a_shell_ends_the_processes_its_command_started():
    run = _shell_runtime.start("sleep 30 & echo $!; wait")
    pid = _started_pid(run)
    assert wait([run], timeout=2).not_done == {run}
    assert run.cancel()
    with pytest.raises(CancelledError):
        _observed(run, 5)
    assert _ends(pid)


# Report 2026-11-10: Python REPL drivers that a script started outside Vis ran for
# hours after the script exited. Each shell has its own session, so nothing else ends it.
def test_a_host_that_exits_ends_the_shells_it_left_running():
    script = textwrap.dedent(
        """
        import time
        import _shell_runtime

        run = _shell_runtime.start("sleep 30 & echo $!; wait")
        while not run.logs()["out"].strip():
            time.sleep(0.02)
        print(run.logs()["out"].strip(), flush=True)
        """
    )
    src = os.pathsep.join(
        str(path)
        for path in (
            Path(__file__).parent,
            Path(_outside.__file__).resolve().parents[2],
        )
    )
    env = {
        **os.environ,
        "PYTHONPATH": os.pathsep.join([src, os.environ.get("PYTHONPATH", "")]),
    }
    done = subprocess.run(
        [sys.executable, "-c", script],
        capture_output=True,
        text=True,
        timeout=30,
        env=env,
    )
    assert done.returncode == 0, done.stderr
    assert _ends(int(done.stdout.split()[0]))


def test_shell_reads_the_last_lines_from_a_negative_offset():
    run = _observed(_shell_runtime.start("printf 'one\ntwo\nthree\n'"), 10)
    assert run.logs(-2)["out"].splitlines() == ["two", "three"]


def test_a_named_spawn_answers_the_same_handle_the_next_call_reaches():
    run = _shell_runtime.start("sleep 30", id="tail-me")
    assert run["id"] == "tail-me"
    assert run.cancel()
    with pytest.raises(CancelledError):
        _observed(run, 5)


# -- Asking a human ------------------------------------------------------------


FORM = [
    vis.ui.heading("Target"),
    vis.ui.select("env", ["staging", "prod"], label="Where", is_required=True),
    vis.ui.password("token", label="Deploy token"),
]


def test_primed_answers_stand_in_for_a_human():
    _outside.answer_with({"env": "prod", "token": "hunter2"})
    answer = vis.hitl.ask("Deploy", *FORM)
    assert answer
    assert answer.is_submitted is True
    assert answer["env"] == "prod"
    assert answer.reveal("token") == "hunter2"
    assert answer["token"] != "hunter2", "a secret leaves as a handle, out here too"


def test_answers_can_be_primed_from_the_environment(monkeypatch):
    monkeypatch.setenv(
        "VIS_OUTSIDE_ANSWERS", json.dumps({"env": "staging", "token": "t"})
    )
    assert vis.hitl.ask("Deploy", *FORM)["env"] == "staging"


def test_an_ask_nobody_can_answer_is_undeliverable(monkeypatch):
    monkeypatch.setenv("VIS_OUTSIDE_NONINTERACTIVE", "1")
    answer = vis.hitl.ask("Deploy", *FORM)
    assert not answer
    assert answer.reason == "undeliverable"
    assert answer.values == {}


def test_the_extensions_own_validators_run_out_here_too(monkeypatch):
    monkeypatch.setenv("VIS_OUTSIDE_NONINTERACTIVE", "1")
    _outside.answer_with({"port": "eighty"})
    answer = vis.hitl.ask(
        "Ports",
        vis.ui.plaintext(
            "port", validate=lambda v: None if v.isdigit() else "must be digits"
        ),
    )
    assert not answer
    assert answer.reason == "cancelled"

    _outside.answer_with({"port": "80"})
    assert (
        vis.hitl.ask("Ports", vis.ui.plaintext("port", validate=lambda v: None))["port"]
        == "80"
    )


@pytest.mark.parametrize("read", ["events", "changed"])
def test_a_live_view_with_a_validator_has_no_questions_without_a_surface(
    monkeypatch, read
):
    monkeypatch.setenv("VIS_OUTSIDE_NONINTERACTIVE", "1")
    port = vis.ui.plaintext(
        "port", validate=lambda value: None if value.isdigit() else "must be digits"
    )
    with View.open("Ports", [port, vis.ui.status("now", "Ready")], flush_ms=0) as view:
        if read == "events":
            assert view.events() == []
        else:
            from concurrent.futures import wait

            watch = view.changed()
            assert wait([watch], timeout=0.05).not_done == {watch}
            view["now"].set("Listening")
            assert wait([watch], timeout=1).done == {watch}
            assert watch.result() == "changed"

    # The standalone form is where a value can arrive, and its host still judges it.
    _outside.answer_with({"port": "eighty"})
    assert not vis.hitl.ask("Ports", port)


def test_an_outside_form_returns_multiple_toggle_choices(monkeypatch):
    monkeypatch.setenv("VIS_OUTSIDE_NONINTERACTIVE", "1")
    form = [
        vis.ui.section(
            "scope",
            vis.ui.toggle(
                "targets",
                ["dev", "test", "prod"],
                label="Targets",
                is_multiple=True,
            ),
        )
    ]
    _outside.answer_with({"targets": ["dev", "test"]})
    assert vis.hitl.ask("Deploy", *form).values == {"targets": ["dev", "test"]}
    _outside.answer_with({"targets": ["missing"]})
    assert not vis.hitl.ask("Deploy", *form)


def test_an_outside_form_returns_multiple_select_choices_in_option_order(monkeypatch):
    monkeypatch.setenv("VIS_OUTSIDE_NONINTERACTIVE", "1")
    form = [vis.ui.select("targets", ["dev", "test", "prod"], is_multiple=True)]
    _outside.answer_with({"targets": ["test", "dev"]})
    assert vis.hitl.ask("Deploy", *form).values == {"targets": ["dev", "test"]}
    for invalid in ("dev", ["missing"]):
        _outside.answer_with({"targets": invalid})
        assert not vis.hitl.ask("Deploy", *form)


def test_a_datetime_answer_must_have_the_form_of_its_mode(monkeypatch):
    monkeypatch.setenv("VIS_OUTSIDE_NONINTERACTIVE", "1")
    form = [vis.ui.datetime("at", "time", min="09:00", max="17:30")]
    _outside.answer_with({"at": "10:15"})
    assert vis.hitl.ask("When", *form)["at"] == "10:15"
    for refused in ("18:00", "2026-03-14", "9:5"):
        _outside.answer_with({"at": refused})
        assert vis.hitl.ask("When", *form).reason == "cancelled"


def test_a_required_field_left_empty_is_not_submitted(monkeypatch):
    monkeypatch.setenv("VIS_OUTSIDE_NONINTERACTIVE", "1")
    _outside.answer_with({"env": "", "token": "t"})
    assert not vis.hitl.ask("Deploy", *FORM)


# -- Judging a form ------------------------------------------------------------


def _refusal(title, fields, **options):
    """The line `vis.hitl.ask` refuses this form with, or None when it takes it."""
    try:
        vis.hitl.ask(title, *fields, **options)
    except (TypeError, ValueError, _outside.Refused) as exc:
        return str(exc)
    return None


def test_ask_takes_a_well_formed_request_without_a_word(monkeypatch):
    monkeypatch.setenv("VIS_OUTSIDE_NONINTERACTIVE", "1")
    assert _refusal("Deploy", FORM) is None


@pytest.mark.parametrize(
    "form",
    [
        [vis.ui.select("env", [])],
        [{"name": "env", "type": "dropdown"}],
        [vis.ui.plaintext("env"), vis.ui.plaintext("env")],
        [vis.ui.otp("code", max_length=99)],
        [vis.ui.slider("canary", min=100, max=0)],
        [vis.ui.datetime("at", "week")],
        [vis.ui.datetime("at", "date", min="09:00")],
        [vis.ui.datetime("at", "time", min="18:00", max="09:00")],
        [vis.ui.heading("nothing to answer")],
    ],
)
def test_ask_names_what_is_wrong_with_a_form(form):
    complaint = _refusal("Deploy", form)
    assert isinstance(complaint, str) and complaint


def test_ask_knows_only_the_contracts_field_types(monkeypatch):
    monkeypatch.setenv("VIS_OUTSIDE_NONINTERACTIVE", "1")
    for branch in _contracts.definition("view", "component")["oneOf"]:
        if "name" not in branch["required"]:
            continue
        wire_type = branch["properties"]["type"]["const"]
        node = {"name": "a", "type": wire_type}
        if "options" in branch["properties"]:
            node["options"] = ["one", "two"]
        assert _refusal("Deploy", [node]) is None, wire_type


# -- A live view -----------------------------------------------------------------


def _painted(nodes):
    # The nodes that PAINT, groups flattened — the same walk the host does when it
    # hands the model a picture.
    flat = {}
    for node in nodes:
        if _contracts.is_layout(node["type"]):
            flat.update(_painted(node["children"]))
        else:
            flat[node["id"]] = node
    return flat


def test_a_live_view_outside_is_a_transcript_and_a_readable_state(capsys):
    # Nobody is watching a pane out here, so stderr carries the story and the
    # host still holds the nodes: an extension polling its own view reads the
    # same truth it would read inside a session.
    with View.open(
        "Deploy",
        [
            vis.ui.status("now", "Starting", tone="running"),
            # Layout is the FORM's own row, not a second vocabulary — and out
            # here, where nothing paints, it still travels with the view.
            vis.ui.flex(
                "reading",
                vis.ui.table(
                    "jobs",
                    columns=[
                        vis.ui.table.column("job", "Job"),
                        vis.ui.table.column("state", "State"),
                    ],
                    is_selectable=True,
                    selected_ids=[],
                ),
                vis.ui.paragraph("why", "Queued"),
                direction="row",
            ),
            vis.ui.output("tail", label="Output"),
        ],
        description="staging",
    ) as view:
        view.status("Building", tone="running")
        view.row("api", ["deploy / api", "queued"], parent="deploy")
        view.row("api", ["deploy / api", "done"], tone="ok", parent="deploy")
        view["jobs"].select("api")
        view.write("cloning", "compiling")
        state = view.state()
        nodes = _painted(state["nodes"])
        # The row was upserted by its id, not appended twice.
        assert [row["cells"] for row in nodes["jobs"]["rows"]] == [
            ["deploy / api", "done"]
        ]
        assert nodes["jobs"]["rows"][0]["tone"] == "ok"
        assert nodes["jobs"]["rows"][0]["parent"] == "deploy"
        assert nodes["jobs"]["selected_ids"] == ["api"]
        assert nodes["tail"]["lines"] == ["cloning", "compiling"]
        assert nodes["now"]["text"] == "Building"
        # A row is a node of its own in the state the host holds, and the ops
        # above reached the table INSIDE it by id alone.
        arranged = state["nodes"][1]
        assert arranged["type"] == "flex"
        assert arranged["direction"] == "row"
        assert [child["id"] for child in arranged["children"]] == ["jobs", "why"]

    verdict = view.result
    assert verdict["is_completed"] is True
    assert verdict["reason"] == "completed"
    # Outside Vis nobody is watching, so nobody can have stopped it — but the key
    # is there either way, because the extension reads ONE verdict shape.
    assert verdict["is_from_human"] is False
    assert view.is_from_human is False
    assert view.note is None
    assert verdict["view"]["title"] == "Deploy"
    # The verdict a MODEL reads is flat: a row is how a surface arranged the work,
    # never part of what the work said.
    assert [node["id"] for node in verdict["view"]["nodes"]] == [
        "now",
        "jobs",
        "why",
        "tail",
    ]
    transcript = capsys.readouterr().err
    assert "== Deploy ==" in transcript
    assert "Building" in transcript
    assert "cloning" in transcript
    assert "completed" in transcript


def test_a_live_table_declares_the_groups_its_rows_hang_under():
    # A group has an id of its own, so the label a surface paints over it can
    # change mid-run without moving the rows under it, and a head can carry a
    # tone the rows never had.
    with View.open(
        "Checks",
        [
            vis.ui.table(
                "checks",
                columns=[vis.ui.table.column("job", "Job")],
                groups=[vis.ui.table.group("build", label="Build", order=0)],
                rows=[vis.ui.table.row("compile", ["compile"], parent="build")],
            )
        ],
    ) as view:
        view.group("tests", label="Tests", order=1, is_open=True)
        view.row("unit", ["unit"], tone="error", parent="tests")
        # Re-toning a head keeps the label it was declared with.
        view.group("tests", tone="error")
        table = view.state()["nodes"][0]
        assert table["groups"] == [
            {"id": "build", "label": "Build", "order": 0},
            {
                "id": "tests",
                "label": "Tests",
                "order": 1,
                "is_open": True,
                "tone": "error",
            },
        ]
        assert [row.get("parent") for row in table["rows"]] == ["build", "tests"]
        # An undeclared parent is still a group: nothing has to declare one.
        view.row("lint", ["lint"], parent="lint")
        assert len(view.state()["nodes"][0]["groups"]) == 2


@pytest.mark.parametrize(
    "view",
    [
        ("", [vis.ui.status("now", "waiting")]),
        ("Deploy", []),
        ("Deploy", [vis.ui.status("now", "waiting"), vis.ui.status("now", "again")]),
        ("Deploy", [vis.ui.status("", "waiting")]),
    ],
)
def test_a_live_view_names_what_is_wrong_with_it(view):
    with pytest.raises(RuntimeError, match="Invalid live view: .") as raised:
        View.open(*view)
    assert "https://" not in str(raised.value)


def test_a_node_of_an_unknown_type_opens_as_an_error_card():
    with View.open("Deploy", [{"id": "now", "type": "sparkline"}]) as view:
        card = view.state()["nodes"][0]
    assert (card["id"], card["type"], card["tone"]) == ("now", "status", "error")


@pytest.mark.parametrize("op", ["patch", "state", "close"])
def test_a_live_handle_op_names_the_view_it_cannot_find(op):
    with pytest.raises(_outside.Refused) as raised:
        _outside.live(json.dumps({"op": op, "view_id": "nope"}))
    assert "nope" in str(raised.value)


def test_a_push_at_a_node_the_view_never_declared_is_refused():
    view = View.open("Deploy", [vis.ui.status("now", "waiting")])
    envelope = {
        "op": "patch",
        "view_id": view.view_id,
        "patch": {"ops": [{"op": "set", "node_id": "ghost", "text": "?"}]},
    }
    with pytest.raises(_outside.Refused) as raised:
        _outside.live(json.dumps(envelope))
    assert "ghost" in str(raised.value)


def test_a_view_may_answer_the_model_with_an_optimized_string():
    view = View.open("Scan", [vis.ui.status("now", "reading")])
    result = view.close(
        summary="the durable human-facing ending",
        model_result="Scan complete: 12 files checked, no findings.",
    )

    assert result == "Scan complete: 12 files checked, no findings."
    assert view.close() == result


def test_a_view_that_ended_answers_its_verdict_rather_than_vanishing():
    view = View.open("Scan", [vis.ui.status("now", "reading")])
    verdict = view.close(reason="interrupted", summary="the human stopped watching")

    assert verdict["is_completed"] is False
    assert view.reason == "interrupted"
    # An extension may end its own view as interrupted; only a PERSON's stop is
    # stamped as one, and only a person leaves a note.
    assert verdict["is_from_human"] is False
    assert "note" not in verdict
    # A `finally` closing what an interrupt already closed must not mint a
    # second, cheerier ending.
    assert view.close()["reason"] == "interrupted"
    with pytest.raises(errors.ViewClosed):
        view.status("one more line")


def test_a_burst_of_pushes_crosses_the_boundary_once_per_window(
    monkeypatch, host_binding
):
    # The batching window is the contract's, and a compute loop that reports
    # every iteration must not pay a host call for every iteration.
    crossed = []
    serve = _outside.live

    def counted(envelope_json, *args):
        crossed.append(json.loads(envelope_json)["op"])
        return serve(envelope_json, *args)

    monkeypatch.setattr(host_binding, "live", counted)
    view = View.open("Scan", [vis.ui.output("tail")], flush_ms=60_000)
    view.write("starting")
    # Leading edge: the first sign of life does not wait for a window.
    assert crossed == ["open", "patch"]

    for index in range(50):
        view.write(f"line {index}")
    assert crossed == ["open", "patch"]

    verdict = view.close()
    assert crossed.count("patch") == 2
    lines = verdict["view"]["nodes"][0]["lines"]
    assert lines[0] == "starting"
    assert lines[-1] == "line 49"


# Regression, session 8d48e75e-5cd5-41d2-9b13-77fb639de366: one selection
# transition crossed as several partial pictures instead of one materialized batch.
def test_an_explicit_batch_crosses_as_one_complete_patch(monkeypatch, host_binding):
    crossed = []
    serve = _outside.live

    def counted(envelope_json, *args):
        crossed.append(json.loads(envelope_json))
        return serve(envelope_json, *args)

    monkeypatch.setattr(host_binding, "live", counted)
    view = View.open(
        "CI",
        [
            vis.ui.status("run", "Job A"),
            vis.ui.steps("steps", steps=[{"id": "a", "label": "Old"}]),
        ],
        flush_ms=60_000,
    )

    with view.batch():
        view["run"].set("Job B")
        view["steps"].clear()
        view["steps"].set("b", label="New")
        view.add(vis.ui.output("output", label="Job B"), after="run")
        view["output"].write("ready")
        assert [one["op"] for one in crossed] == ["open"]

    patches = [one for one in crossed if one["op"] == "patch"]
    assert len(patches) == 1
    assert [op["op"] for op in patches[0]["patch"]["ops"]] == [
        "set",
        "clear",
        "append",
        "add-node",
        "append",
    ]
    assert view.state()["nodes"][0]["text"] == "Job B"
    view.close()


def test_the_first_op_crosses_on_a_freshly_booted_machine(monkeypatch, host_binding):
    # Regression: `time.monotonic()` counts from an arbitrary origin, so on a machine
    # up for eight seconds every stamp of "never" fell INSIDE a 60s window — the first
    # sign of life waited for the whole window instead of crossing at once, and the
    # poll behind `is_interrupted` never asked. It failed only on freshly booted CI.
    monkeypatch.setattr(time, "monotonic", lambda: 8.0)
    crossed = []
    serve = _outside.live

    def counted(envelope_json, *args):
        crossed.append(json.loads(envelope_json)["op"])
        return serve(envelope_json, *args)

    monkeypatch.setattr(host_binding, "live", counted)
    view = View.open("Scan", [vis.ui.output("tail")], flush_ms=60_000)
    view.write("starting")

    assert crossed == ["open", "patch"]
    assert view.is_interrupted is False
    assert crossed == ["open", "patch", "state"]
    # The clock has not moved since that read, so the window still holds the next one.
    assert view.is_interrupted is False
    assert crossed == ["open", "patch", "state"]
    view.close()


def test_a_nap_answers_a_surface_the_moment_it_touches_the_view(
    monkeypatch, host_binding
):
    # Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: a watcher slept out its
    # whole provider tick before reading shared state, so a tap on a row waited seconds
    # for details the extension already had.
    recorder = vis.testing.LiveRecorder()
    monkeypatch.setattr(host_binding, "live", recorder.live)
    view = View.open(
        "CI",
        [
            vis.ui.table(
                "jobs",
                columns=[vis.ui.table.column("job", "Job")],
                rows=[vis.ui.table.row("a", ["one"]), vis.ui.table.row("b", ["two"])],
                is_selectable=True,
                selected_ids=["a"],
            )
        ],
    )

    # A change before the host starts waiting must not be lost.
    recorder.select("jobs", ["b"])
    assert _observed(view.changed(), 1) in ("event", "changed")
    assert view.state()["nodes"][0]["selected_ids"] == ["b"]
    view.events()
    watch = view.changed()
    assert not watch.done()
    watch.cancel()
    view.close()


# -- The bus ------------------------------------------------------------------

_BUS_PATTERNS = json.loads(
    (_contracts._DATA / "fixtures" / "bus-patterns.json").read_text(encoding="utf-8")
)["cases"]


@pytest.mark.parametrize(
    "case", _BUS_PATTERNS, ids=lambda case: f"{case['pattern']}->{case['topic']}"
)
def test_a_bus_pattern_gives_the_answer_of_the_engine(case):
    # `bus-test/topic-pattern-test` runs the same cases in the engine.
    assert _outside._bus_matches(case["pattern"], case["topic"]) is case["matches"]
