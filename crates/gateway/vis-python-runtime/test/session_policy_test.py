"""The home shorthand and the next step a refused path names."""

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "resources/vis-python"))

import session_policy  # noqa: E402


class SessionPathsTest(unittest.TestCase):
    def test_native_paths_and_access_diagnostics(self):
        sources = str(ROOT / "resources/vis-python")
        script = """
import copy
import os
import pickle
import sys
from pathlib import Path
sys.path.insert(0, sys.argv[1])
from session_platform import Platform

platform = Platform(os.getcwd(), os.getcwd())
platform.policy.scan_boundary(True)
with open("~/notes.txt") as stream:
    assert stream.read() == "literal"
assert Path("~/notes.txt").expanduser().read_text() == "home"
assert Path("~/notes.txt").read_text() == "home"
assert list(Path("~").glob("*.txt")) == [Path.home() / "notes.txt"]
assert Path("~", "notes.txt") == Path.home() / "notes.txt"
# A name on disk is not the shorthand. Else a cleanup loop could reach the home.
literal = Path("./~")
assert literal.joinpath("notes.txt").read_text() == "literal"
assert list(literal.rglob("*.txt")) == [literal / "notes.txt"]
for found in (Path().iterdir(), Path().glob("*")):
    entry = next(path for path in found if path.name == "~")
    for same in (entry, copy.deepcopy(entry), pickle.loads(pickle.dumps(entry))):
        assert str(same) == "~" and same.absolute() == Path.cwd() / "~"
assert (literal / "notes.txt").parent == literal
assert str(Path("~other/x")) == os.path.join("~other", "x")
assert os.listdir("~") == ["notes.txt"]
try:
    list(Path.cwd().parent.rglob("*.txt"))
except PermissionError as error:
    print(error)
else:
    raise AssertionError("outside scan allowed")
"""
        with tempfile.TemporaryDirectory() as root:
            for name, body in [("~", "literal"), ("home", "home")]:
                folder = Path(root, name)
                folder.mkdir()
                (folder / "notes.txt").write_text(body)
            home = str(Path(root, "home"))
            done = subprocess.run(
                [sys.executable, "-c", script, sources],
                cwd=root,
                capture_output=True,
                text=True,
                env={**os.environ, "HOME": home, "USERPROFILE": home},
                timeout=30,
            )
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertIn("outside the readable roots", done.stdout)
        self.assertIn(session_policy.ROOTS_ADVICE, done.stdout)

    def test_a_recursive_glob_passes_a_large_dependency_folder(self):
        script = """
import os
import sys
from pathlib import Path
sys.path.insert(0, sys.argv[1])
import session_policy
from session_platform import Platform

for i in range(10_001):
    Path("node_modules", str(i)).touch()
platform = Platform(os.getcwd(), os.getcwd())
platform.policy.scan_boundary(True)
assert len(list(Path().glob("**/*"))) == 10_002
print("complete")
session_policy.SCAN_CAP = 5
platform.policy.scan_boundary(True)
assert len(list(os.scandir("node_modules"))) == 5
"""
        with tempfile.TemporaryDirectory() as root:
            Path(root, "node_modules").mkdir()
            done = subprocess.run(
                [sys.executable, "-c", script, str(ROOT / "resources/vis-python")],
                cwd=root,
                capture_output=True,
                text=True,
                timeout=60,
            )
        self.assertEqual(done.returncode, 0, done.stdout + done.stderr)
        complete, warning = done.stdout.split("complete")
        self.assertEqual(complete, "")
        self.assertIn("Directory walks stopped after 5 entries", warning)

    @unittest.skipIf(os.name == "nt", "Windows has no /dev/fd")
    def test_a_refused_descriptor_names_the_output_stream(self):
        with tempfile.TemporaryDirectory() as root:
            policy = session_policy.Policy(root, root, {})
            with self.assertRaises(PermissionError) as refused:
                policy.check("open", "/dev/fd/1", True)
        self.assertIn(session_policy.OUTPUT_ADVICE, str(refused.exception))


class ContinuationTest(unittest.TestCase):
    """A backslash at the end of a block line names the fix."""

    def test_a_continuation_fault_names_the_fix(self):
        # The guest event loop replaces Windows asyncio defaults on import.
        script = """
import sys
sys.path.insert(0, sys.argv[1])
import session_eval
source = sys.argv[2]
try:
    compile(source, "<block>", "exec")
except SyntaxError as error:
    result = session_eval.fault(error, source, "<block>", "<module>", 500)
    assert result["code"] == "syntax", result
    assert session_eval.CONTINUATION_ADVICE in result["message"], result
    assert "unexpected character" in result["message"], result
else:
    raise AssertionError("Expected a syntax error")
"""
        done = subprocess.run(
            [
                sys.executable,
                "-I",
                "-c",
                script,
                str(ROOT / "resources/vis-python"),
                "value = 1 \\ next",
            ],
            capture_output=True,
            text=True,
            timeout=30,
        )
        self.assertEqual(done.returncode, 0, done.stderr)


class AssertionTest(unittest.TestCase):
    def test_failed_condition_and_explicit_message(self):
        script = """
import sys
sys.path.insert(0, sys.argv[1])
import session_eval
for source, expected in [
    ("ż = 1; assert ż == 2", "ż == 2"),
    ("assert False, 'custom'", "custom"),
]:
    try:
        exec(compile(source, "<block>", "exec"))
    except AssertionError as error:
        result = session_eval.fault(error, source, "<block>", "<module>", 500)
        assert result["message"] == "AssertionError: " + expected, result
    else:
        raise AssertionError("Expected assertion to fail")
"""
        subprocess.run(
            [sys.executable, "-I", "-c", script, str(ROOT / "resources/vis-python")],
            check=True,
            timeout=30,
        )
