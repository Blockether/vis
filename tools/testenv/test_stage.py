"""Check that all locked runtimes are part of the local replay stage."""
import io
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import older_lock
import stage


class PackageStageTest(unittest.TestCase):
    def test_older_lock_keeps_current_runtimes_and_other_pins(self):
        pins = stage.RELEASE["runtime_pins"]
        current = list(pins())
        external = [name for name, url, _ in current if url.startswith("https://")]
        self.assertTrue(external)
        old = "a" * 40
        history = "".join(
            f"https://github.com/Blockether/{name} {old}\n"
            for name, _, _ in current
        )
        for repo in external:
            with self.subTest(repo=repo), tempfile.TemporaryDirectory() as work:
                output = io.StringIO()
                with (
                    patch.object(older_lock, "git", side_effect=["commit", history]),
                    patch("sys.argv", ["older-lock", "--repository", repo]),
                    patch("sys.stdout", output),
                ):
                    older_lock.main()
                lock = Path(work) / "runtimes.lock"
                lock.write_text(output.getvalue())
                expected = [(name, url, old if name == repo else sha) for name, url, sha in current]
                self.assertEqual(list(pins(lock)), expected)

    def test_any_runtime_change_selects_a_new_package_stage(self):
        first = ("runtime-first", "https://example.test/first", "1" * 40)
        other = ("runtime-other", "https://example.test/other", "2" * 40)
        updated = (*other[:2], "3" * 40)
        with patch.object(stage, "host_target", return_value="aarch64-apple-darwin"):
            with patch.dict(stage.RELEASE, runtime_pins=lambda *_: iter([first, other])):
                before = stage.package_stage()
            with patch.dict(stage.RELEASE, runtime_pins=lambda *_: iter([first, updated])):
                after = stage.package_stage()
        self.assertNotEqual(before, after)


if __name__ == "__main__":
    unittest.main()
