"""Exercise SDK and app notices without downloading the model weights."""

import runpy
import tempfile
import unittest
import zipfile
from pathlib import Path


class Notices(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        api = runpy.run_path(
            str(Path(__file__).resolve().parents[1] / "package_notices.py")
        )
        self.verify = api["verify"]
        api["stage"](self.root)

    def test_sdk_requires_all_credits(self):
        self.verify(self.root)
        path = self.root / "THIRD_PARTY_NOTICES.txt"
        data = path.read_bytes()
        for marker in (
            b"GigaAM",
            b"FireRedVAD",
            b"lid.176.ftz",
            b"LICENSE-tstt",
            b"Modified file:",
        ):
            self.assertIn(marker, data)
            path.write_bytes(data.replace(marker, b"x" * len(marker)))
            with self.assertRaises(ValueError):
                self.verify(self.root)
        path.unlink()
        with self.assertRaises(ValueError):
            self.verify(self.root)

    def test_app_needs_manifest_and_notices_in_its_resources(self):
        for prefix, suffix in (("Payload/App.app/", ".ipa"), ("base/assets/", ".aab")):
            archive = self.root / ("App" + suffix)
            with zipfile.ZipFile(archive, "w") as z:
                for name in ("models.json", "LICENSE", "THIRD_PARTY_NOTICES.txt"):
                    z.write(self.root / name, prefix + name)
            self.verify(archive)
            with zipfile.ZipFile(archive, "w") as z:
                z.write(self.root / "models.json", prefix + "models.json")
                z.write(self.root / "LICENSE", prefix + "LICENSE")
                z.write(
                    self.root / "THIRD_PARTY_NOTICES.txt",
                    "other/THIRD_PARTY_NOTICES.txt",
                )
            with self.assertRaises(ValueError):
                self.verify(archive)
