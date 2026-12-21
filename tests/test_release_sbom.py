"""Offline SBOM tests against the workspace locks and disposable outputs."""

import hashlib
import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "tools/release/sbom.py"


class Inventory(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.native = self.root / "native"
        self.web = self.root / "web"
        self.native.mkdir()
        self.web.mkdir()
        (self.web / "index.html").write_bytes(b"companion")
        self.binary = self.native / "vis-agent-native"
        self.binary.write_bytes(b"agent")
        self.manifest = self.native / "manifest.json"
        self.manifest.write_text(
            json.dumps(
                {
                    "target": "aarch64-apple-darwin",
                    "version": "1.0.0",
                    "commit": "a" * 40,
                    "files": [
                        {
                            "file": self.binary.name,
                            "bytes": 5,
                            "sha256": hashlib.sha256(b"agent").hexdigest(),
                        }
                    ],
                }
            )
        )

    def invoke(self, *args, success=True):
        result = subprocess.run(
            [sys.executable, SCRIPT, "--native", self.native, "--web", self.web, *args],
            cwd=self.root,
            capture_output=True,
        )
        self.assertEqual(result.returncode, 0 if success else 1, result.stderr[:500])
        return result.stdout

    def test_reproducible_after_relocation(self):
        first = self.invoke()
        self.web = Path(shutil.move(self.web, self.root / "elsewhere"))
        self.assertEqual(first, self.invoke())
        self.assertNotIn(str(self.root).encode(), first)
        components = json.loads(first)["components"]
        self.assertTrue(all(c["version"] for c in components))
        refs = {c["bom-ref"] for c in components}
        self.assertEqual(len(refs), len(components))
        for prefix in (
            "cargo:",
            "npm:vis-companion:",
            "npm:vis-docs:",
            "runtime:",
            "jail:",
        ):
            self.assertTrue(any(ref.startswith(prefix) for ref in refs), prefix)
        self.assertIn("native:vis-agent-native", refs)
        self.assertIn("web:index.html", refs)

    def test_compare_rejects_changed_and_extra_web_files(self):
        baseline = self.root / "baseline.json"
        baseline.write_bytes(self.invoke())
        self.invoke("--check", baseline)
        extra = self.web / "extra.js"
        extra.write_bytes(b"added")
        self.invoke("--check", baseline, success=False)
        extra.unlink()
        (self.web / "index.html").write_bytes(b"different")
        self.invoke("--check", baseline, success=False)

    def test_lock_drift_with_unchanged_artifacts(self):
        baseline = self.root / "baseline.json"
        baseline.write_bytes(self.invoke())
        for name in (
            "Cargo.lock",
            "contract/engine/runtimes.lock",
            "contract/engine/resources/vis-jail/release.json",
            "apps/vis-companion/package-lock.json",
            "apps/vis-docs/package-lock.json",
            "tools/release/sbom.py",
        ):
            path = self.root / name
            path.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(ROOT / name, path)
        script = self.root / "tools/release/sbom.py"
        args = [
            sys.executable,
            script,
            "--native",
            self.native,
            "--web",
            self.web,
            "--check",
            baseline,
        ]
        subprocess.run(args, check=True)
        lock = self.root / "Cargo.lock"
        lock.write_bytes(
            lock.read_bytes().replace(b'\nversion = "', b'\nversion = "9.', 1)
        )
        result = subprocess.run(args, capture_output=True)
        self.assertEqual(result.returncode, 1)
        self.assertIn(b"SBOM drift", result.stderr)
        shutil.copyfile(ROOT / "Cargo.lock", lock)
        npm = self.root / "apps/vis-companion/package-lock.json"
        data = json.loads(npm.read_bytes())
        package = next(p for p in data["packages"].values() if "integrity" in p)
        package["version"] += "-changed"
        npm.write_text(json.dumps(data))
        result = subprocess.run(args, capture_output=True)
        self.assertEqual(result.returncode, 1)
        self.assertIn(b"SBOM drift", result.stderr)

    def stage(self, name, data):
        path = self.native / name
        path.parent.mkdir(parents=True, exist_ok=True)
        content = json.dumps(data).encode()
        path.write_bytes(content)
        manifest = json.loads(self.manifest.read_bytes())
        manifest["files"].append(
            {
                "file": name,
                "bytes": len(content),
                "sha256": hashlib.sha256(content).hexdigest(),
            }
        )
        self.manifest.write_text(json.dumps(manifest))

    def test_runtime_versions_and_pins(self):
        lock = ROOT / "contract/engine/runtimes.lock"
        repo, revision = next(
            line.split()
            for line in lock.read_text().splitlines()
            if line.startswith("https://")
        )
        descriptor = {"id": "example", "version": "2.5.0"}
        name = "runtimes/example/2.5.0/vis-runtime.json"
        self.stage(name, descriptor)
        manifest = json.loads(self.manifest.read_bytes())
        manifest["runtimes"] = [dict(descriptor, repository=repo, revision=revision)]
        self.manifest.write_text(json.dumps(manifest))
        components = json.loads(self.invoke())["components"]
        runtime = next(c for c in components if c["bom-ref"] == f"native:{name}")
        self.assertEqual(runtime["version"], "2.5.0")
        manifest["runtimes"][0]["revision"] = "0" * 40
        self.manifest.write_text(json.dumps(manifest))
        self.invoke(success=False)

    def test_workspace_revision_and_descriptor(self):
        descriptor = {"id": "python", "version": "0.1.0"}
        self.stage("runtimes/python/0.1.0/vis-runtime.json", descriptor)
        manifest = json.loads(self.manifest.read_bytes())
        entry = dict(
            descriptor,
            repository="crates/gateway/vis-python-runtime",
            revision="d" * 64,
        )
        manifest["runtimes"] = [entry]
        self.manifest.write_text(json.dumps(manifest))
        self.assertIn(entry["revision"].encode(), self.invoke())
        entry["revision"] = "d" * 40
        self.manifest.write_text(json.dumps(manifest))
        self.invoke(success=False)

    def test_jail_version_and_archive_pin(self):
        lock = ROOT / "contract/engine/resources/vis-jail/release.json"
        pin = json.loads(lock.read_bytes())
        data = {
            "tag": pin["tag"],
            "commit": pin["commit"],
            "archiveSha256": pin["sha256"]["darwin-arm64"],
        }
        name = "vis-jail/prebuilds/darwin-arm64/release.json"
        self.stage(name, data)
        components = json.loads(self.invoke())["components"]
        jail = next(c for c in components if c["bom-ref"] == f"native:{name}")
        self.assertEqual(jail["version"], pin["tag"])
        data["archiveSha256"] = "0" * 64
        manifest = json.loads(self.manifest.read_bytes())
        manifest["files"].pop()
        self.manifest.write_text(json.dumps(manifest))
        self.stage(name, data)
        self.invoke(success=False)

    def test_unlisted_runtime_files_rejected(self):
        self.stage("runtimes/other/1.0.0/data", {})
        self.invoke(success=False)

    def test_native_must_match_manifest(self):
        self.binary.write_bytes(b"other")
        self.invoke(success=False)
        self.binary.unlink()
        self.invoke(success=False)

    def test_symlink_rejected(self):
        (self.web / "link").symlink_to(self.binary)
        self.invoke(success=False)
