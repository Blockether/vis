"""Check native and translated process identity in the managed TUI test."""

import os
from pathlib import Path
import runpy
import tempfile
import unittest


EXE = runpy.run_path(str(Path(__file__).with_name("tui-managed.py")))["linux_executable"]
ROSETTA = Path("/var/mnt/rosetta")


class LinuxExecutable(unittest.TestCase):
    def setUp(self):
        self.proc = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.engine = Path("/tmp/vis test/vis-agent-native")

    def test_native_uses_the_kernel_executable(self):
        (self.proc / "exe").symlink_to(self.engine)
        self.assertEqual(EXE(self.proc, self.engine), self.engine)

    def test_translated_executable_requires_matching_argv0_and_executable_mapping(self):
        (self.proc / "exe").symlink_to(ROSETTA)
        old_engine = self.engine.with_suffix(".old")
        for case, argv0, permissions, mapping, expected in (
            ("exact guest path", self.engine, b"r-xp", self.engine, self.engine),
            ("other argv0", old_engine, b"r-xp", self.engine, ROSETTA),
            ("other mapping", self.engine, b"r-xp", old_engine, ROSETTA),
            ("data mapping", self.engine, b"r--p", self.engine, ROSETTA),
        ):
            with self.subTest(case=case):
                (self.proc / "cmdline").write_bytes(os.fsencode(argv0) + b"\0gateway\0start\0")
                (self.proc / "maps").write_bytes(
                    b"555555-555556 " + permissions + b" 00001000 00:c7 1708 " + os.fsencode(mapping) + b"\n"
                )
                self.assertEqual(EXE(self.proc, self.engine), expected)


if __name__ == "__main__":
    unittest.main()
