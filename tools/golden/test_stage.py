"""Check that all locked runtimes are part of the local replay stage."""
import unittest
from unittest.mock import patch

import stage


class PackageStageTest(unittest.TestCase):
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
