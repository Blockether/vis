"""Check that stale SDK homes are removed without stopping a live run."""
import fcntl
import os
from pathlib import Path
import runpy
import tempfile
import unittest

SUITE = runpy.run_path(str(Path(__file__).with_name("sdk-suite.py")))
PREFIX = SUITE["TEMP_PREFIX"]
LEASE = SUITE["TEMP_LEASE"]
NOW = 10_000
CUTOFF = NOW - SUITE["STALE_SECONDS"]


class StaleSuitesTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.parent = Path(temp.name)
        self.checkout = self.parent / "gateway"

    def home(self, name, changed, owner=None):
        root = self.parent / (PREFIX + name)
        root.mkdir()
        if owner is not None:
            (root / LEASE).write_text(f"{owner}\n")
        os.utime(root, (changed, changed))
        return root

    def test_removes_only_stale_unlocked_homes_from_this_checkout(self):
        stale = self.home("stale", CUTOFF - 1, self.checkout)
        active = self.home("active", CUTOFF - 1, self.checkout)
        current = self.home("current", CUTOFF, self.checkout)
        other = self.home("other", CUTOFF - 1, self.parent / "other-checkout")
        unmarked = self.home("unmarked", CUTOFF - 1)
        with (active / LEASE).open() as lease:
            fcntl.flock(lease, fcntl.LOCK_EX)
            SUITE["clean_stale_suites"](self.parent, self.checkout, NOW)
        self.assertFalse(stale.exists())
        for root in (active, current, other, unmarked):
            self.assertTrue(root.exists(), root.name)

    def test_does_not_follow_links(self):
        outside = self.parent / "outside"
        outside.mkdir()
        (outside / LEASE).write_text(f"{self.checkout}\n")
        top_link = self.parent / (PREFIX + "link")
        top_link.symlink_to(outside, target_is_directory=True)
        marker_link = self.home("marker-link", CUTOFF - 1)
        (marker_link / LEASE).symlink_to(outside / LEASE)
        os.utime(marker_link, (CUTOFF - 1, CUTOFF - 1))
        SUITE["clean_stale_suites"](self.parent, self.checkout, NOW)
        self.assertTrue(top_link.is_symlink())
        self.assertTrue((outside / LEASE).is_file())
        self.assertTrue(marker_link.exists())


if __name__ == "__main__":
    unittest.main()
