"""Gates and pack facts of the Horizon Small staging step."""

import hashlib
import struct
import tempfile
import unittest
from pathlib import Path
from unittest import mock

import horizon_small


def apache_text():
    return (
        "Apache License\nVersion 2.0, January 2004\n"
        "http://www.apache.org/licenses/LICENSE-2.0\n"
    )


def notice_text():
    return (
        "prompt-injection-guard-small\nCopyright 2026 Horizon Labs\n"
        "This model is licensed under the Apache License, Version 2.0 (see LICENSE).\n"
        "It is a fine-tuned version of mmBERT-small, licensed under the MIT License.\n"
    )


def header_file(directory, version, tensors, hparams):
    path = directory / "model.vbrt"
    path.write_bytes(b"VBRT" + struct.pack("<II16I", version, tensors, *hparams))
    return path


class LicenceGateTest(unittest.TestCase):
    def test_apache_text_passes(self):
        self.assertTrue(horizon_small.apache_ok(apache_text()))

    def test_missing_licence_url_stops_the_run(self):
        with self.assertRaises(SystemExit) as caught:
            horizon_small.apache_ok(apache_text().replace("LICENSE-2.0", "LICENSES"))
        self.assertIn("Apache-2.0", str(caught.exception))

    def test_notice_carrying_the_backbone_terms_passes(self):
        self.assertTrue(horizon_small.notice_ok(notice_text()))

    def test_notice_without_the_backbone_stops_the_run(self):
        stripped = "\n".join(
            line for line in notice_text().splitlines() if "mmBERT" not in line
        )
        with self.assertRaises(SystemExit) as caught:
            horizon_small.notice_ok(stripped)
        self.assertIn("mmBERT", str(caught.exception))


class MetadataGateTest(unittest.TestCase):
    def payload(self, **overrides):
        row = {
            "sha": horizon_small.REVISION,
            "gated": False,
            "cardData": {"license": "apache-2.0"},
        }
        row.update(overrides)
        return row

    def test_ungated_apache_pin_passes(self):
        horizon_small.check_metadata(self.payload())

    def test_gated_repository_stops_the_run(self):
        with self.assertRaises(SystemExit):
            horizon_small.check_metadata(self.payload(gated=True))

    def test_other_licence_stops_the_run(self):
        with self.assertRaises(SystemExit):
            horizon_small.check_metadata(
                self.payload(cardData={"license": "cc-by-nc-4.0"})
            )

    def test_other_revision_stops_the_run(self):
        with self.assertRaises(SystemExit):
            horizon_small.check_metadata(self.payload(sha="0" * 40))


class ContainerTest(unittest.TestCase):
    def test_pinned_header_passes(self):
        version, tensors, hparams = horizon_small.HEADER
        with tempfile.TemporaryDirectory() as temp:
            path = header_file(Path(temp), version, tensors, hparams)
            self.assertEqual(horizon_small.read_header(path), horizon_small.HEADER)

    def test_other_vocabulary_stops_the_run(self):
        version, tensors, hparams = horizon_small.HEADER
        wrong = list(hparams)
        wrong[4] = 32000
        with tempfile.TemporaryDirectory() as temp:
            path = header_file(Path(temp), version, tensors, wrong)
            with self.assertRaises(SystemExit):
                horizon_small.verify_model(path, accept_new=False)

    def test_other_file_stops_the_run(self):
        with tempfile.TemporaryDirectory() as temp:
            path = Path(temp) / horizon_small.MODEL_FILE
            path.write_bytes(b"VBRT" + b"\0" * 32)
            with self.assertRaises(SystemExit):
                horizon_small.verify_model(path, accept_new=False)


class FragmentTest(unittest.TestCase):
    def stage_files(self, directory):
        for name in horizon_small.STAGED:
            (directory / name).write_bytes(b"x" * 7)

    def test_fragment_pins_every_staged_file(self):
        with tempfile.TemporaryDirectory() as temp:
            self.stage_files(Path(temp))
            (entry,) = horizon_small.manifest_for(Path(temp), "ab" * 32)
        files = entry["sources"][0]["files"]
        self.assertEqual([row["path"] for row in files], list(horizon_small.STAGED))
        self.assertEqual(entry["requires"], list(horizon_small.STAGED))
        for row in files:
            self.assertEqual(row["sha256"], hashlib.sha256(b"x" * 7).hexdigest())
            self.assertTrue(row["url"].startswith(horizon_small.RELEASE))
        self.assertNotIn(horizon_small.MANIFEST_FILE, entry["requires"])


class DestinationTest(unittest.TestCase):
    def test_finished_pack_is_not_replaced(self):
        with tempfile.TemporaryDirectory() as temp:
            pack = Path(temp) / "pack"
            pack.mkdir()
            (pack / horizon_small.MODEL_FILE).write_bytes(b"old")
            with self.assertRaises(SystemExit) as caught:
                horizon_small.check_destination(pack)
            self.assertIn("not replacing", str(caught.exception))

    def test_vis_home_is_refused(self):
        with tempfile.TemporaryDirectory() as temp:
            with mock.patch.object(Path, "home", return_value=Path(temp)):
                with self.assertRaises(SystemExit):
                    horizon_small.check_destination(Path(temp) / ".vis" / "pack")

    def test_missing_pack_is_accepted(self):
        with tempfile.TemporaryDirectory() as temp:
            horizon_small.check_destination(Path(temp) / "pack")


if __name__ == "__main__":
    unittest.main()
