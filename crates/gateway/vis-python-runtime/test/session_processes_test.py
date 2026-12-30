"""Subprocess communication and environments sent to the shell API."""

import asyncio
import base64
import functools
import os
import subprocess
import sys
import types
import unittest
from pathlib import Path
from unittest.mock import AsyncMock, patch

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "resources/vis-python"))

import session_processes as processes  # noqa: E402


def options(env):
    return processes._options(["prog"], None, env, None, False)


def page_bytes(raw, offset=0, eof=True):
    return {
        "base64": base64.b64encode(raw).decode(),
        "next": offset + len(raw),
        "eof": eof,
    }


class ProcessCommunicationTest(unittest.TestCase):
    def test_start_new_session_uses_gateway(self):
        with (
            patch.object(processes, "_call", side_effect=PermissionError) as sync,
            patch.object(
                processes,
                "_call_async",
                new_callable=AsyncMock,
                side_effect=PermissionError,
            ) as asynchronous,
        ):
            with self.subTest(api="Popen"):
                with self.assertRaises(PermissionError):
                    processes.ShellPopen(["prog"], start_new_session=True)
                sync.assert_called_once_with(
                    processes.SHELL,
                    {"options": {"argv": ["prog"], "start_new_session": True}},
                )
            for create, expected in (
                (processes.create_exec, {"argv": ["prog"]}),
                (processes.create_shell, {"command": "prog"}),
            ):
                with self.subTest(api=create.__name__):
                    with self.assertRaises(PermissionError):
                        asyncio.run(create("prog", start_new_session=True))
                    asynchronous.assert_awaited_with(
                        processes.SHELL,
                        {"options": {**expected, "start_new_session": True}},
                    )

    def test_binary_pipes(self):
        data = bytes(range(256)) * 257
        pipe = subprocess.PIPE
        options = {"stdin": pipe, "stdout": pipe, "stderr": pipe}

        async def communicate():
            proc = await processes.create_exec("example", **options)
            return await proc.communicate(data)

        for asynchronous in (False, True):
            sent = []

            def host(tool, args, sent=sent):
                if tool == processes.SHELL:
                    return {
                        "id": "task",
                        "token": "k",
                        "snapshot": {"status": "running"},
                    }
                if tool == processes.WAIT:
                    return {"finished": [{"snapshot": {"status": "exited", "exit": 0}}]}
                opts = args["options"]
                if args["operation"] == "send":
                    sent.append(opts)
                    return {}
                self.assertEqual(args["operation"], "read_bytes")
                raw = data if opts["stream"] == "stdout" else b"\xff\x00"
                offset = opts["offset"]
                return page_bytes(
                    raw[offset : offset + 65536], offset, offset + 65536 >= len(raw)
                )

            async def async_host(tool, args):
                if tool == processes.WAIT:
                    await asyncio.sleep(0)
                return host(tool, args)

            with (
                self.subTest(asynchronous=asynchronous),
                patch.object(processes, "_call", host),
                patch.object(processes, "_call_async", async_host),
            ):
                result = (
                    asyncio.run(communicate())
                    if asynchronous
                    else processes.ShellPopen(["example"], **options).communicate(data)
                )
                self.assertEqual(result, (data, b"\xff\x00"))
                self.assertEqual([opt["is_last"] for opt in sent], [False, True])
                self.assertEqual(
                    [base64.b64decode(opt["data"]["base64"]) for opt in sent],
                    [data[:65536], data[65536:]],
                )

    def test_invalid_page_never_falls_back_to_preview(self):
        start = {
            "id": "task",
            "token": "k",
            "snapshot": {"status": "exited", "stdout": "preview"},
        }
        for page in (page_bytes(b"", eof=False), page_bytes(b"x", offset=1)):
            with (
                self.subTest(page=page),
                patch.object(processes, "_call", side_effect=[start, page]),
                self.assertRaises(ValueError),
            ):
                processes.ShellPopen(["example"], stdout=subprocess.PIPE)

    def test_text_decodes_after_joining_pages(self):
        replies = [
            {"id": "task", "token": "k", "snapshot": {"status": "exited", "exit": 0}},
            page_bytes(b"\xe9\r", eof=False),
            page_bytes(b"\n", 2),
        ]
        with patch.object(processes, "_call", side_effect=replies):
            proc = processes.ShellPopen(
                ["example"],
                stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL,
                encoding="latin-1",
            )
            self.assertEqual(proc.communicate(), ("é\n", None))

    def test_timeout_keeps_partial_bytes_and_allows_retry(self):
        finished = {"status": "finished", "exit": 0, "stdout": "café!", "stderr": ""}
        replies = [
            {"id": "task", "token": "k", "snapshot": {"status": "running"}},
            {"finished": []},
            page_bytes("café".encode(), eof=False),
            page_bytes(b"", 5, eof=False),
            page_bytes(b"", eof=False),
            {"finished": [{"snapshot": finished}]},
            page_bytes("café!".encode()),
            page_bytes(b""),
        ]
        with patch.object(processes, "_call", side_effect=replies) as host:
            proc = processes.ShellPopen(
                ["example"], stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True
            )
            with self.assertRaises(subprocess.TimeoutExpired) as caught:
                proc.communicate(timeout=0)
            self.assertEqual(caught.exception.stdout, "café".encode())
            self.assertIsNone(caught.exception.stderr)
            self.assertIsNone(proc.returncode)
            for call, stream in zip(
                host.call_args_list[2:], ("stdout", "stdout", "stderr"), strict=True
            ):
                self.assertEqual(call.args[1]["operation"], "read_bytes")
                self.assertEqual(call.args[1]["options"]["stream"], stream)
            self.assertEqual(proc.communicate(), ("café!", ""))

    def test_conflicting_text_flags_fail_before_launch(self):
        with patch.object(processes, "_call", side_effect=AssertionError("launched")):
            with self.assertRaises(subprocess.SubprocessError):
                processes.ShellPopen(["example"], text=False, universal_newlines=True)


@patch.object(os, "environ", {"KEEP": "one", "CHANGE": "two"})
class ShellTurnedOffTest(unittest.TestCase):
    def test_a_running_process_says_that_shell_commands_are_off(self):
        # The next revision can turn shell off while a variable holds a process.
        started = {"id": "task", "token": "k", "snapshot": {"status": "running"}}
        for name in ("kill", "wait", "poll"):
            with patch.object(processes, "_call", return_value=started):
                process = processes.ShellPopen(["prog"])
            with (
                self.subTest(call=name),
                patch.object(processes, "_call", None),
                self.assertRaisesRegex(RuntimeError, "shell commands are off"),
            ):
                getattr(process, name)()


class ProcessEnvironmentTest(unittest.TestCase):
    def test_inheritance_by_default(self):
        self.assertEqual(options(None), {"argv": ["prog"]})

    def test_explicit_environment_replaces_inherited_variables(self):
        for env in ({}, {"KEEP": "one"}, os.environ.copy(), {"ADD": "three"}):
            with self.subTest(env=env):
                self.assertEqual(
                    options(env), {"argv": ["prog"], "inherit_env": False, "env": env}
                )

    def test_bytes_and_empty_values(self):
        env = {b"KEEP": b"one", "CHANGE": "three", "ADD": ""}
        self.assertEqual(
            options(env)["env"], {"KEEP": "one", "CHANGE": "three", "ADD": ""}
        )

    def test_shell_disabled_takes_priority(self):
        with (
            patch.object(processes, "_call", None),
            self.assertRaisesRegex(RuntimeError, "shell commands are off"),
        ):
            processes.ShellPopen(["prog"], env={})


@unittest.skipIf(os.name == "nt", "preexec_fn and pass_fds are POSIX launch options")
class LaunchOperationTest(unittest.TestCase):
    def launched(self, **kwargs):
        with (
            patch.object(processes, "_call", side_effect=PermissionError) as sync,
            patch.object(
                processes,
                "_call_async",
                new_callable=AsyncMock,
                side_effect=PermissionError,
            ) as asynchronous,
        ):
            with self.assertRaises(PermissionError):
                processes.ShellPopen(["prog"], **kwargs)
            with self.assertRaises(PermissionError):
                asyncio.run(processes.create_exec("prog", **kwargs))
            sent = sync.call_args.args[1]["options"]
            self.assertEqual(asynchronous.await_args.args[1]["options"], sent)
            return sent

    def test_declarative_preexec_fn_becomes_launch_ops(self):
        import resource
        import signal

        limit = (resource.RLIMIT_NOFILE, (64, 128))
        for preexec_fn, expected in (
            (os.setpgrp, [{"op": "setpgid"}]),
            (functools.partial(os.umask, 0o077), [{"op": "umask", "value": 0o077}]),
            (functools.partial(os.nice, 5), [{"op": "nice", "value": 5}]),
            (
                functools.partial(resource.setrlimit, *limit),
                [{"op": "setrlimit", "resource": "nofile", "soft": 64, "hard": 128}],
            ),
            (
                functools.partial(
                    resource.setrlimit,
                    resource.RLIMIT_CORE,
                    (0, resource.RLIM_INFINITY),
                ),
                [{"op": "setrlimit", "resource": "core", "soft": 0, "hard": None}],
            ),
            (
                functools.partial(signal.signal, signal.SIGPIPE, signal.SIG_DFL),
                [{"op": "reset_signal", "signal": int(signal.SIGPIPE)}],
            ),
        ):
            with self.subTest(preexec_fn=preexec_fn):
                self.assertEqual(
                    self.launched(preexec_fn=preexec_fn),
                    {"argv": ["prog"], "launch_ops": expected},
                )

    def test_setsid_starts_new_session(self):
        self.assertEqual(
            self.launched(preexec_fn=os.setsid),
            {"argv": ["prog"], "start_new_session": True},
        )

    def test_other_preexec_fn_fails_before_launch(self):
        import signal

        for preexec_fn in (
            lambda: None,
            os.getpid,
            functools.partial(os.umask),
            functools.partial(os.umask, 0o1000),
            functools.partial(os.nice, 0),
            functools.partial(os.nice, 20),
            functools.partial(os.umask, "077"),
            functools.partial(os.nice, increment=1),
            functools.partial(signal.signal, signal.SIGPIPE, signal.SIG_IGN),
        ):
            with self.subTest(preexec_fn=preexec_fn):
                with (
                    patch.object(
                        processes, "_call", side_effect=AssertionError("launched")
                    ),
                    self.assertRaisesRegex(ValueError, "preexec_fn"),
                ):
                    processes.ShellPopen(["prog"], preexec_fn=preexec_fn)

    def test_umask_and_process_group_keywords_become_launch_ops(self):
        self.assertEqual(
            self.launched(
                umask=0o022, process_group=0, preexec_fn=functools.partial(os.nice, 1)
            ),
            {
                "argv": ["prog"],
                "launch_ops": [
                    {"op": "nice", "value": 1},
                    {"op": "umask", "value": 0o022},
                    {"op": "setpgid"},
                ],
            },
        )

    def test_pass_fds_names_missing_descriptor_channel(self):
        for value in (None, "", "not-a-descriptor"):
            env = {} if value is None else {"VIS_FD_CHANNEL": value}
            with (
                self.subTest(channel=value),
                patch.dict(os.environ, env),
                patch.object(
                    processes, "_call", side_effect=AssertionError("launched")
                ),
                self.assertRaisesRegex(ValueError, "pass_fds.*descriptor channel"),
            ):
                if value is None:
                    os.environ.pop("VIS_FD_CHANNEL", None)
                processes.ShellPopen(["prog"], pass_fds=(3,))
        self.assertEqual(self.launched(pass_fds=()), {"argv": ["prog"]})

    def test_pass_fds_sends_descriptors_before_launch(self):
        import socket

        gateway, runtime = socket.socketpair(socket.AF_UNIX, socket.SOCK_DGRAM)
        first, second = os.pipe()
        handoffs, launched = [], []

        def receive(_tool, args):
            handoffs.append(socket.recv_fds(gateway, 9, 4, socket.MSG_DONTWAIT))
            launched.append(args["options"])
            raise PermissionError

        try:
            with (
                patch.dict(os.environ, {"VIS_FD_CHANNEL": str(runtime.fileno())}),
                patch.object(processes, "_call", side_effect=receive),
                patch.object(processes, "_call_async", side_effect=receive),
            ):
                for launch in (
                    lambda: processes.ShellPopen(
                        ["prog"], pass_fds=(second, first, second)
                    ),
                    lambda: asyncio.run(
                        processes.create_exec("prog", pass_fds=[second, first])
                    ),
                ):
                    with self.assertRaises(PermissionError):
                        launch()
            self.assertEqual(
                launched, [{"argv": ["prog"], "pass_fds": sorted((first, second))}] * 2
            )
            sequences = []
            for payload, fds, _, _ in handoffs:
                self.assertEqual(len(payload), 8)
                sequences.append(int.from_bytes(payload, "little"))
                self.assertEqual(
                    [os.fstat(fd).st_ino for fd in fds],
                    [os.fstat(fd).st_ino for fd in sorted((first, second))],
                )
                for fd in fds:
                    os.close(fd)
            self.assertEqual(len(sequences), 2)
            self.assertLess(sequences[0], sequences[1])
        finally:
            for item in (gateway, runtime):
                item.close()
            os.close(first)
            os.close(second)

    def test_pass_fds_refuses_standard_descriptors(self):
        with (
            patch.dict(os.environ, {"VIS_FD_CHANNEL": "99"}),
            patch.object(processes, "_call", side_effect=AssertionError("launched")),
            self.assertRaisesRegex(ValueError, "pass_fds"),
        ):
            processes.ShellPopen(["prog"], pass_fds=(2,))


def windows_startupinfo(handles, **fields):
    """A STARTUPINFO stand-in, since subprocess.STARTUPINFO exists only on Windows."""
    info = {
        "dwFlags": 0,
        "hStdInput": None,
        "hStdOutput": None,
        "hStdError": None,
        "wShowWindow": 0,
        **fields,
    }
    return types.SimpleNamespace(lpAttributeList={"handle_list": handles}, **info)


class WindowsLaunchTest(unittest.TestCase):
    launched = LaunchOperationTest.launched

    def setUp(self):
        for patcher in (
            patch.object(os, "name", "nt"),
            patch.dict(os.environ, {"VIS_FD_CHANNEL": ""}),
        ):
            patcher.start()
            self.addCleanup(patcher.stop)

    def refused(self, message, **kwargs):
        with (
            patch.object(processes, "_call", side_effect=AssertionError("launched")),
            self.assertRaisesRegex(ValueError, message),
        ):
            processes.ShellPopen(["prog"], **kwargs)

    def test_creationflags_become_new_session_and_nice(self):
        for flags, expected in (
            (0x200, {"start_new_session": True}),
            (0x20, {}),
            (0x4000, {"launch_ops": [{"op": "nice", "value": 10}]}),
            (
                0x200 | 0x40,
                {
                    "start_new_session": True,
                    "launch_ops": [{"op": "nice", "value": 19}],
                },
            ),
        ):
            with self.subTest(flags=hex(flags)):
                self.assertEqual(
                    self.launched(creationflags=flags), {"argv": ["prog"], **expected}
                )

    def test_handle_list_passes_handle_values(self):
        self.assertEqual(
            self.launched(startupinfo=windows_startupinfo([0x2C, 0x14, 0x2C])),
            {"argv": ["prog"], "pass_fds": [0x14, 0x2C]},
        )
        self.assertEqual(
            self.launched(startupinfo=windows_startupinfo([])), {"argv": ["prog"]}
        )

    def test_other_windows_launch_options_fail_before_launch(self):
        for kwargs in (
            {"creationflags": 0x80},
            {"creationflags": 0x8000},
            {"creationflags": 0x40 | 0x4000},
            {"creationflags": 0x10},
            {"startupinfo": windows_startupinfo([4], dwFlags=1)},
            {"startupinfo": windows_startupinfo([0])},
            {"startupinfo": windows_startupinfo(["4"])},
        ):
            with self.subTest(**{k: repr(v) for k, v in kwargs.items()}):
                self.refused("Unsupported subprocess launch options", **kwargs)

    def test_preexec_fn_and_pass_fds_fail_like_cpython_on_windows(self):
        self.refused(
            "^preexec_fn is not supported on Windows platforms$", preexec_fn=os.getpid
        )
        self.refused("^pass_fds not supported on Windows\\.$", pass_fds=(3,))


@unittest.skipIf(os.name == "nt", "checks the POSIX refusal of Windows options")
class PosixRefusesWindowsOptionsTest(unittest.TestCase):
    def test_creationflags_and_startupinfo_stay_refused(self):
        for kwargs in (
            {"creationflags": 0x200},
            {"startupinfo": windows_startupinfo([4])},
        ):
            with (
                self.subTest(kwargs=repr(kwargs)),
                patch.object(
                    processes, "_call", side_effect=AssertionError("launched")
                ),
                self.assertRaisesRegex(
                    ValueError, "Unsupported subprocess launch options"
                ),
            ):
                processes.ShellPopen(["prog"], **kwargs)


class ShellOutputTest(unittest.TestCase):
    def test_shell_does_not_add_output_for_file_commands(self):
        shell = processes.Shell()

        async def block():
            await asyncio.gather(shell("cat a.txt", wait=0), shell("ls", wait=0))

        started = {
            "id": "p1",
            "token": "k",
            "snapshot": {"status": "finished", "exit": 0},
        }
        with (
            patch.object(
                processes, "_host_async", new_callable=AsyncMock, return_value=started
            ),
            patch("builtins.print") as printed,
        ):
            for _ in range(2):
                asyncio.run(block())
                printed.assert_not_called()


class ShellTextTest(unittest.TestCase):
    """`stdout` and `stderr` are the whole text, while the command runs and after it."""

    def task(self, **snapshot):
        started = {"id": "t1", "token": "k", "snapshot": snapshot}
        return processes.ShellTask(processes._ShellTask(started, None, None))

    def test_a_running_command_shows_its_text_so_far(self):
        job = self.task(status="running", stdout="", stderr="")
        with patch.object(
            processes,
            "_host",
            side_effect=[
                {"text": text, "next": len(text), "size": len(text)}
                for text in ("one\n", "one\ntwo\n", "warn\n")
            ],
        ) as host:
            self.assertEqual(job.stdout, "one\n")
            self.assertEqual(job.stdout, "one\ntwo\n")
            self.assertEqual(job.stderr, "warn\n")
        self.assertEqual(
            [call.args[1]["options"]["stream"] for call in host.call_args_list],
            ["stdout", "stdout", "stderr"],
        )
        tool, request = host.call_args_list[0].args
        self.assertEqual(tool, processes.OPERATION)
        self.assertEqual(request["operation"], "read_text")
        self.assertEqual(request["handle"], {"id": "t1", "token": "k"})
        self.assertEqual(request["options"]["offset"], 0)

    def test_a_finished_command_reads_a_cut_text_once(self):
        whole = "a" * 200_000
        job = self.task(
            status="exited",
            exit=0,
            stdout="a… output cut …a",
            stdout_omitted_chars=199_998,
            stderr="short",
            stderr_omitted_chars=0,
        )
        page = {"text": whole, "next": len(whole), "size": len(whole)}
        with patch.object(processes, "_host", return_value=page) as host:
            self.assertEqual(job.stderr, "short")
            host.assert_not_called()
            self.assertEqual(job.stdout, whole)
            self.assertEqual(job.stdout[150_000:], "a" * 50_000)
            host.assert_called_once()

    def log(self, size):
        """A host with one log of this size. Each byte tells its place."""
        log = (b"%07d\n" * (size // 8)) % tuple(range(size // 8))

        def host(_operation, request):
            self.assertEqual(request["operation"], "read_text")
            options = request["options"]
            start, end = options["offset"], options["offset"] + options["limit"]
            # One answer of the host has less than 1 MiB.
            self.assertLessEqual(options["limit"], 256 * 1024)
            text = log[start:end].decode()
            return {"text": text, "next": start + len(text), "size": len(log)}

        return log.decode(), host

    def test_a_text_over_one_answer_of_the_host_is_whole(self):
        log, host = self.log(2_000_000)
        job = self.task(status="exited", exit=3, stdout_omitted_chars=1)
        with patch.object(processes, "_host", side_effect=host):
            self.assertEqual(job.stdout, log)

    def test_a_very_long_text_keeps_its_start_and_its_end(self):
        log, host = self.log(20_000_000)
        job = self.task(status="exited", exit=3, stdout_omitted_chars=1)
        with patch.object(processes, "_host", side_effect=host):
            head, tail = job.stdout.split("\n… ")
        gap, tail = tail.split(" MB left out of the middle …\n")
        self.assertTrue(log.startswith(head) and log.endswith(tail))
        self.assertEqual(len(tail), processes.TEXT_TAIL)
        self.assertEqual(gap, f"{(len(log) - len(head) - len(tail)) / 1e6:.1f}")

    def test_a_shell_task_has_one_way_to_its_output(self):
        job = self.task(status="exited", exit=0, stdout="ok", stderr="")
        for name in ("logs", "out", "output"):
            with (
                self.subTest(name=name),
                self.assertRaisesRegex(AttributeError, r"stdout.*stderr"),
            ):
                getattr(job, name)

    def test_a_snapshot_is_the_state_without_output(self):
        job = self.task(status="running")
        row = {"status": "running", "pid": 7, "out": "", "stdout": "", "stderr": ""}
        with patch.object(
            processes,
            "_host_async",
            new_callable=AsyncMock,
            return_value={"snapshot": row},
        ):
            self.assertEqual(
                asyncio.run(job.snapshot()), {"status": "running", "pid": 7}
            )
