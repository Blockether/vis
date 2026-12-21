"""Exercise the post-push license gate without a runner or network."""

import json
import runpy
import subprocess
import tempfile
import unittest
from pathlib import Path

GATE = Path(__file__).resolve().parents[1] / "tools/release/license_ci.py"


class LicenseCI(unittest.TestCase):
    def setUp(self):
        self.api = runpy.run_path(str(GATE))
        self.context = {"sha": "a" * 40, "tree": "b" * 40, "run": "123", "attempt": "1"}
        self.jobs = {}
        for job, checks in self.api["CHECKS"].items():
            record = self.api["receipt"](
                self.context, job, dict.fromkeys(checks, "success")
            )
            self.jobs[job] = {
                "result": "success",
                "outputs": {"license": json.dumps(record)},
            }

    def verify(self):
        return self.api["verify"](self.context, self.jobs)

    def test_exact_run(self):
        report = self.verify()
        self.assertEqual(
            set(report["invariants"]), {f"INV-LIC-{i:03}" for i in range(1, 9)}
        )
        self.assertEqual(report["context"], self.context)

    def test_missing_or_unsuccessful_job(self):
        for job in list(self.jobs):
            saved = self.jobs.pop(job)
            with self.assertRaises(ValueError):
                self.verify()
            self.jobs[job] = saved
            for result in ("unknown", "cancelled", "skipped", "failure", ""):
                saved["result"] = result
                with self.assertRaises(ValueError):
                    self.verify()
            saved["result"] = "success"

    def test_missing_or_misplaced_receipt(self):
        for outputs in ({}, self.jobs["deps"]["outputs"], {"license": "{}"}):
            self.jobs["check"]["outputs"] = outputs
            with self.assertRaises(ValueError):
                self.verify()

    def test_unknown_step_does_not_pass(self):
        for job, checks in self.api["CHECKS"].items():
            for check in checks:
                outcomes = dict.fromkeys(checks, "success")
                for result in ("unknown", "skipped", "cancelled", "failure", ""):
                    outcomes[check] = result
                    with self.assertRaises(ValueError):
                        self.api["receipt"](self.context, job, outcomes)

    def test_previous_run_or_attempt(self):
        for field in ("run", "attempt"):
            with self.assertRaises(ValueError):
                self.api["verify"]({**self.context, field: "2"}, self.jobs)

    def test_changes_invalidate_receipts(self):
        with tempfile.TemporaryDirectory() as folder:

            def git(*args):
                return subprocess.check_output(
                    ["git", *args], cwd=folder, text=True
                ).strip()

            git("init", "-q")
            solver = "tools/solver.lock"
            for name, content in (
                ("Cargo.lock", "new"),
                ("tools/check", "new"),
                ("native/bundle", "new"),
                ("generator.rs", "new"),
                (solver, "fixture-solver 1.0 sha256:" + "a" * 64),
                (solver, "fixture-solver 1.0 sha256:" + "b" * 64),
            ):
                path = Path(folder, name)
                path.parent.mkdir(exist_ok=True)
                path.write_text(content)
                git("add", name)
                git(
                    "-c",
                    "user.name=test",
                    "-c",
                    "user.email=test@example.org",
                    "commit",
                    "-qm",
                    name,
                )
                sha = git("rev-parse", "HEAD")
                current = self.api["context"](folder, sha, "123", "1")
                self.assertEqual(current["tree"], git("rev-parse", "HEAD^{tree}"))
                with self.assertRaises(ValueError):
                    self.api["verify"](current, self.jobs)
                with self.assertRaises(ValueError):
                    self.api["context"](folder, self.context["sha"], "123", "1")
                path.write_text("dirty")
                with self.assertRaises(ValueError):
                    self.api["context"](folder, sha, "123", "1")
                path.write_text(content)
                self.context = current
                for job, checks in self.api["CHECKS"].items():
                    record = self.api["receipt"](
                        current, job, dict.fromkeys(checks, "success")
                    )
                    self.jobs[job]["outputs"]["license"] = json.dumps(record)
                self.verify()
