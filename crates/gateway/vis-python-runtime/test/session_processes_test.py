"""Subprocess environments sent to the additive shell API."""

import os
import sys
import unittest
from pathlib import Path
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "resources/vis-python"))

import session_processes as processes  # noqa: E402


def options(env):
    return processes._options(["prog"], None, env, None, False)


@patch.object(os, "environ", {"KEEP": "one", "CHANGE": "two"})
class ProcessEnvironmentTest(unittest.TestCase):
    def test_inheritance_and_overrides(self):
        self.assertNotIn("env", options(None))
        self.assertNotIn("env", options(os.environ.copy()))
        env = {b"KEEP": b"one", "CHANGE": "three", "ADD": ""}
        self.assertEqual(options(env)["env"], {"CHANGE": "three", "ADD": ""})

    def test_replacement_is_refused_before_launch(self):
        with patch.object(processes, "_call", side_effect=AssertionError("launched")):
            for env in ({}, {"KEEP": "one"}, {"ADD": "three"}):
                with self.subTest(env=env), self.assertRaisesRegex(ValueError, "os.environ"):
                    processes.ShellPopen(["prog"], env=env)

    def test_shell_disabled_takes_priority(self):
        with patch.object(processes, "_call", None), self.assertRaisesRegex(RuntimeError, "shell commands are off"):
            processes.ShellPopen(["prog"], env={})
