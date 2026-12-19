"""Tests for the offline Compact-Bench wrapper; no public data needed."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

from tools.bench import compact_bench as bench


class CompactBenchTest(unittest.TestCase):
    def setUp(self):
        scratch = tempfile.TemporaryDirectory()
        self.addCleanup(scratch.cleanup)
        root = Path(scratch.name).resolve()
        self.args = argparse.Namespace(
            upstream=root / "upstream", data=root / "data", output=root / "out", track="both"
        )
        self.inputs = {
            name: (relative, hashlib.sha256(name.encode()).hexdigest())
            for name, (relative, _) in bench.INPUTS.items()
        }
        patcher = patch.object(bench, "INPUTS", self.inputs)
        patcher.start()
        self.addCleanup(patcher.stop)
        for name, (relative, _) in self.inputs.items():
            path = self.args.data / relative
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(name, encoding="utf-8")

    def test_runs_only_offline_tracks(self):
        with (
            patch.object(bench, "snapshot_source") as snapshot,
            patch.object(bench.subprocess, "run") as launch,
            patch.dict(os.environ, {"HF_TOKEN": "dummy", "CB_DATA_BASE": "ignored"}),
        ):
            bench.run(self.args)

        snapshot.assert_called_once()
        source = snapshot.call_args.args[1]
        for call, name, extra in zip(
            launch.call_args_list, ("production", "retention"), ([], ["--baseline-only"]), strict=True
        ):
            self.assertEqual(call.args[0], [
                sys.executable, "-I", str(source / "run.py"), "--track", name,
                "--dataset", bench.DATASET, "--revision", bench.DATA_REVISION,
                "--output", str(self.args.output / name), *extra,
            ])
            self.assertEqual(call.kwargs, {
                "cwd": source, "env": {"CB_DATA_MIRROR": str(self.args.data), "PYTHONNOUSERSITE": "1"},
                "check": True,
            })
        manifest = json.loads((self.args.output / "manifest.json").read_text(encoding="utf-8"))
        self.assertEqual(manifest, {
            "source_revision": bench.SOURCE_REVISION,
            "dataset": bench.DATASET,
            "data_revision": bench.DATA_REVISION,
            "tracks": ["production", "retention"],
            "sha256": dict(self.inputs.values()),
        })

    def test_rejects_mismatched_data_before_launch(self):
        (self.args.data / self.inputs["retention"][0]).write_bytes(b"not the pinned file")
        with patch.object(bench, "snapshot_source") as snapshot:
            with self.assertRaisesRegex(ValueError, "SHA-256 mismatch.*sessions.jsonl"):
                bench.run(self.args)
        snapshot.assert_not_called()
        self.assertFalse(self.args.output.exists())

    def test_single_track_does_not_need_other_input(self):
        self.args.track = "production"
        (self.args.data / self.inputs["retention"][0]).unlink()
        with patch.object(bench, "snapshot_source"), patch.object(bench.subprocess, "run") as launch:
            bench.run(self.args)
        launch.assert_called_once()

    def test_refuses_to_reuse_output(self):
        self.args.output.mkdir()
        with patch.object(bench, "snapshot_source"):
            with self.assertRaises(FileExistsError):
                bench.run(self.args)

    def test_upstream_failure_has_no_success_manifest(self):
        error = subprocess.CalledProcessError(1, "run.py")
        with (
            patch.object(bench, "snapshot_source"),
            patch.object(bench.subprocess, "run", side_effect=error) as launch,
        ):
            with self.assertRaises(subprocess.CalledProcessError):
                bench.run(self.args)
        launch.assert_called_once()
        self.assertFalse((self.args.output / "manifest.json").exists())

    def test_snapshot_uses_commit_not_worktree(self):
        repo = self.args.upstream
        repo.mkdir()
        run = repo / "run.py"
        run.write_text("pinned", encoding="utf-8")
        (repo / "harness").mkdir()
        (repo / "harness" / "__init__.py").touch()
        git = ["git", "-C", str(repo)]
        subprocess.run([*git, "init", "-q"], check=True)
        subprocess.run([*git, "add", "run.py", "harness"], check=True)
        subprocess.run([
            *git, "-c", "user.name=Test", "-c", "user.email=test@example.invalid",
            "-c", "commit.gpgsign=false", "commit", "-qm", "fixture",
        ], check=True)
        revision = subprocess.check_output([*git, "rev-parse", "HEAD"], text=True).strip()
        run.write_text("dirty", encoding="utf-8")
        self.args.output.mkdir()
        with patch.object(bench, "SOURCE_REVISION", revision):
            bench.snapshot_source(repo, self.args.output)
        self.assertEqual((self.args.output / "run.py").read_text(encoding="utf-8"), "pinned")


if __name__ == "__main__":
    unittest.main()
