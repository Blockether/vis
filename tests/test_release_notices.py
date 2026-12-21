"""Exercise the offline notice check against re-inventoried distributions."""

import hashlib
import runpy
import shutil
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
TOOLS = ROOT / "tools/release"


class Notices(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        folder = Path(temp.name)
        self.native = folder / "native"
        self.web = folder / "web"
        self.native.mkdir()
        self.web.mkdir()
        api = runpy.run_path(str(TOOLS / "notices.py"))
        self.audit = api["audit"]
        self.inventory = runpy.run_path(str(TOOLS / "sbom.py"))["inventory"]
        self.pack = runpy.run_path(str(TOOLS / "release"))["write_manifest"]
        api["stage"](self.native)
        (self.native / "vis-agent-native").write_bytes(b"agent")
        (self.web / "index.html").write_bytes(b"html")
        for name in ("THIRD_PARTY_NOTICES.txt", "justice-LICENSE.txt"):
            shutil.copyfile(ROOT / "apps/vis-companion/public" / name, self.web / name)
        self.lucide = self.web / "THIRD_PARTY_NOTICES.txt"
        self.export = self.web / "transcript-export.html"
        self.export.write_bytes(
            b"<head><!--\n" + self.lucide.read_bytes() + b"\n-->\n</head>"
        )
        self.policy = {
            "inventory": hashlib.sha256(self.bom()).hexdigest(),
            "exemptions": {
                "native:vis-agent-native": "Stub agent with no linked dependencies",
                "web:transcript-export.html": "Fixture includes only the mandatory notice",
            },
            "obligations": [
                {
                    "component": "extra",
                    "artifact": "web:index.html",
                    "notice": "web:justice-LICENSE.txt",
                    "sha256": hashlib.sha256(
                        (self.web / "justice-LICENSE.txt").read_bytes()
                    ).hexdigest(),
                }
            ],
        }

    def bom(self):
        (self.native / "manifest.json").unlink(missing_ok=True)
        self.pack(self.native, "aarch64-apple-darwin", "vis", "1.0.0", "a" * 40, [], [])
        return self.inventory(ROOT, self.native, self.web)

    def check(self, refresh=True):
        bom = self.bom()
        if refresh:
            self.policy["inventory"] = hashlib.sha256(bom).hexdigest()
        self.audit(self.native, self.web, bom, self.policy)

    def test_complete(self):
        self.check(False)

    def test_removed_attribution_even_after_manifest_and_bom_refresh(self):
        path = self.native / "THIRD_PARTY_NOTICES.txt"
        original = path.read_bytes()
        for name in (
            "LICENSE-tstt",
            "zonos/vendor/lmdb/COPYRIGHT",
            "zonos/LICENSE-ggml",
        ):
            text = (ROOT / "crates/gateway/vis-inference-c" / name).read_bytes()
            self.assertIn(text, original)
            path.write_bytes(original.replace(text, b""))
            with self.assertRaisesRegex(ValueError, "THIRD_PARTY_NOTICES"):
                self.check()

    def test_export_needs_its_own_notice(self):
        self.export.write_bytes(b"<head></head>")
        with self.assertRaisesRegex(ValueError, "transcript-export"):
            self.check()

    def test_missing_lucide_despite_export(self):
        self.lucide.unlink()
        with self.assertRaisesRegex(ValueError, "THIRD_PARTY_NOTICES"):
            self.check()

    def test_stale_review_and_stale_inventory(self):
        original = self.bom()
        (self.web / "bundle.js").write_bytes(b"changed")
        with self.assertRaisesRegex(ValueError, "inventory"):
            self.audit(self.native, self.web, original, self.policy)
        with self.assertRaisesRegex(ValueError, "review"):
            self.check(False)

    def test_new_file_requires_a_decision_even_after_refresh(self):
        (self.web / "bundle.js").write_bytes(b"new")
        with self.assertRaisesRegex(ValueError, "web:bundle.js"):
            self.check()
        self.policy["exemptions"]["web:bundle.js"] = "First-party fixture"
        self.check()

    def test_embedded_package_needs_its_own_license(self):
        required = runpy.run_path(str(TOOLS / "notices.py"))["required"]
        files = {
            f"{name}:{path.name}": hashlib.sha256(path.read_bytes()).hexdigest()
            for name, folder in (("native", self.native), ("web", self.web))
            for path in folder.iterdir()
        }
        for prefix in (
            "vis-jail/prebuilds/linux-x64",
            "runtimes/python/1",
            "runtimes/babashka/1",
        ):
            broken = {**files, f"native:{prefix}/bin": "0" * 64}
            with self.assertRaisesRegex(ValueError, f"{prefix}/LICENSE"):
                required(broken, self.web)

    def test_manual_font_requires_its_own_license(self):
        fonts = self.native / "vis-docs/assets/fonts"
        fonts.mkdir(parents=True)
        (fonts / "jetbrains-mono.woff2").write_bytes(b"font")
        with self.assertRaisesRegex(ValueError, "LICENSE-jetbrains-mono"):
            self.check()
        name = "LICENSE-jetbrains-mono.txt"
        shutil.copyfile(ROOT / "resources/vis-docs/assets/fonts" / name, fonts / name)
        self.check()

    def test_extra_obligations_require_exact_content_in_same_package(self):
        row = self.policy["obligations"][0]
        row["artifact"] = "native:vis-agent-native"
        with self.assertRaises(ValueError):
            self.check()
        row["artifact"] = "web:index.html"
        row["sha256"] = "0" * 64
        with self.assertRaises(ValueError):
            self.check()
