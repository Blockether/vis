"""The public Shell on the local test backend."""

import asyncio
import json
import os
import shlex
import signal
import sys
import time

import pytest
from blockether.vis import Shell, aio, errors, testing


@pytest.fixture(autouse=True)
def shell_backend():
    with testing.LocalBackend() as backend, backend.bind(session_id="test"):
        yield backend


def _until(read, text):
    deadline = time.monotonic() + 30
    while time.monotonic() < deadline:
        if text in (shown := read()):
            return shown
        time.sleep(0.01)
    raise AssertionError(f"the text never showed {text!r}")


@pytest.mark.parametrize(
    "options, option",
    [
        ({"op": "background"}, "op"),
        ({"cwd": 5}, "cwd"),
        ({"id": []}, "id"),
        ({"env": []}, "env"),
        ({"stdin": False}, "stdin"),
        ({"stdin": "tty"}, "is_tty=True"),
        ({"allow_read_write": 1}, "allow_read_write"),
    ],
)
def test_invalid_options_do_not_start_a_process(options, option, tmp_path):
    marker = tmp_path / "spawned"
    with pytest.raises((TypeError, ValueError), match=option):
        Shell(f"touch '{marker}'", **options)
    assert not marker.exists()


def test_a_result_keeps_stdout_and_stderr_apart():
    result = Shell("printf out1; printf err1 >&2; printf out2; exit 3").wait(5)
    assert (result.exit, result.stdout, result.stderr) == (3, "out1out2", "err1")
    assert result["stdout"] == result.stdout
    # There is one way to the text: no merged copy, pages or offsets.
    gone = {"out", "logs", "offset", "next_offset", "is_eof", "stdout_omitted_chars"}
    assert not gone & result.keys()
    with pytest.raises(AttributeError, match="no attribute 'out'.*stdout"):
        _ = result.out
    with pytest.raises(KeyError, match="'out' is not a key.*stdout"):
        _ = result["out"]


def test_a_running_process_gives_its_text_so_far():
    shell = Shell(
        "printf one; printf oops >&2; read word; printf $word", is_stdin_open=True
    )
    try:
        assert _until(lambda: shell.stdout, "one") == "one"
        assert _until(lambda: shell.stderr, "oops") == "oops"
        assert shell.poll() is None
        shell.type("two")
        result = shell.wait(5)
        assert (result.stdout, shell.stdout) == ("onetwo", "onetwo")
        assert (result.stderr, shell.stderr) == ("oops", "oops")
    finally:
        if shell.poll() is None:
            shell.stop()


def test_a_long_text_is_whole():
    shell = Shell("seq 1 300000")
    text = shell.wait(20).stdout
    assert text == shell.stdout == "".join(f"{n}\n" for n in range(1, 300_001))


def test_the_async_shell_gives_the_same_text():
    async def run():
        shell = aio.Shell("printf ready; printf oops >&2")
        result = await shell.wait(timeout=5)
        assert (result.stdout, result.stderr) == ("ready", "oops")
        assert (await shell.stdout, await shell.stderr) == ("ready", "oops")

    asyncio.run(run())


def test_a_terminal_has_one_stream_and_no_escape_codes():
    shell = Shell(
        r"stty size; printf '\033[31mred\033[0m\n'; printf late >&2", is_tty=True
    )
    result = shell.wait(5)
    assert (result.stdout, result.stderr) == ("40 120\nred\nlate", "")


def test_a_wait_timeout_does_not_stop_the_process():
    shell = Shell("read word; printf done", is_tty=True)
    try:
        with pytest.raises(errors.VisTimeout):
            shell.wait(timeout=0.02)
        assert shell.poll() is None
        shell.type("go\n", is_enter=False)
        assert shell.wait(timeout=5).stdout == "go\ndone"
    finally:
        if shell.poll() is None:
            shell.stop()


def test_stdin_ends_unless_it_stays_open():
    assert Shell("cat; echo DONE:$?").wait(5).stdout == "DONE:0\n"
    # Each word stays one literal argument.
    fed = Shell('cat; printf "<%s>"', stdin="fed\n", args=["a b", "$HOME", "*"])
    assert fed.wait(5).stdout == "fed\n<a b><$HOME><*>"
    binary = Shell("od -An -tx1", stdin=b"\x00\xff\x0a")
    assert binary.wait(5).stdout.split() == ["00", "ff", "0a"]
    shell = Shell("cat", stdin="initial ", is_stdin_open=True)
    try:
        shell.type("more", is_enter=False)
        shell.type(" text")
        shell.type("", is_last=True)
        assert shell.wait(timeout=5).stdout == "initial more text\n"
    finally:
        if shell.poll() is None:
            shell.stop()


# A name mapped to None is unset for the child.
@pytest.mark.parametrize(
    "environment",
    [None, {"VIS_SHELL_OVERRIDE": "child"}, {"VIS_SHELL_OVERRIDE": None}],
)
def test_the_environment_overlays_the_parent_without_a_change(monkeypatch, environment):
    monkeypatch.setenv("VIS_SHELL_INHERITED", "parent")
    monkeypatch.setenv("VIS_SHELL_OVERRIDE", "parent")
    names = ["VIS_SHELL_INHERITED", "VIS_SHELL_OVERRIDE"]
    code = f"import json, os; print(json.dumps([os.environ.get(n) for n in {names!r}]))"
    result = Shell(shlex.join([sys.executable, "-c", code]), env=environment).wait(20)
    override = {**dict.fromkeys(names, "parent"), **(environment or {})}
    assert json.loads(result.stdout) == [override[name] for name in names]
    assert os.environ["VIS_SHELL_OVERRIDE"] == "parent"


def _ends(pid):
    deadline = time.monotonic() + 30
    while time.monotonic() < deadline:
        try:
            os.kill(pid, 0)
        except ProcessLookupError:
            return True
        time.sleep(0.05)
    os.kill(pid, signal.SIGKILL)
    return False


# Report 2026-11-10: a stopped shell left the children of its command running, because
# only the command itself got the signal.
@pytest.mark.parametrize("end", ["stop", "close"])
def test_ending_a_shell_ends_the_processes_its_command_started(shell_backend, end):
    shell = Shell("sleep 30 & echo $!; wait")
    pid = int(_until(lambda: shell.stdout, "\n"))
    shell.stop() if end == "stop" else shell_backend.close()
    assert _ends(pid)
