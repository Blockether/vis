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

    def translator(self, argv0, permissions, mapping):
        (self.proc / "exe").symlink_to(ROSETTA)
        (self.proc / "cmdline").write_bytes(os.fsencode(argv0) + b"\0gateway\0start\0")
        (self.proc / "maps").write_bytes(b"555555-555556 " + permissions +
                                        b" 00001000 00:c7 1708 " + os.fsencode(mapping) + b"\n")

    def test_native_uses_the_kernel_executable(self):
        (self.proc / "exe").symlink_to(self.engine)
        self.assertEqual(EXE(self.proc, self.engine), self.engine)

    def test_translated_executable_has_the_exact_guest_path(self):
        self.translator(self.engine, b"r-xp", self.engine)
        self.assertEqual(EXE(self.proc, self.engine), self.engine)

    def test_translated_executable_rejects_another_argv0(self):
        self.translator(self.engine.with_suffix(".old"), b"r-xp", self.engine)
        self.assertEqual(EXE(self.proc, self.engine), ROSETTA)

    def test_translated_executable_rejects_another_mapping(self):
        self.translator(self.engine, b"r-xp", self.engine.with_suffix(".old"))
        self.assertEqual(EXE(self.proc, self.engine), ROSETTA)

    def test_translated_executable_rejects_a_data_mapping(self):
        self.translator(self.engine, b"r--p", self.engine)
        self.assertEqual(EXE(self.proc, self.engine), ROSETTA)


if __name__ == "__main__":
    unittest.main()
