"""Exercise the workspace license policy with offline, locked Cargo graphs."""

import json
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest


POLICY = Path(__file__).resolve().parents[1] / "deny.toml"


def package(directory, name, version, license_id, extra=""):
    directory.mkdir(exist_ok=True)
    (directory / "src").mkdir()
    (directory / "src/lib.rs").touch()
    license_field = f'license = "{license_id}"' if license_id else ""
    (directory / "Cargo.toml").write_text(
        f'[package]\nname = "{name}"\nversion = "{version}"\nedition = "2024"\n'
        f"{license_field}\n{extra}\n",
        encoding="utf-8",
    )


class CargoLicenses(unittest.TestCase):
    def check_leaf(self, name, version, license_id, expected, *, private=False, build=False):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            shutil.copyfile(POLICY, root / "deny.toml")
            section = "build-dependencies" if build else "dev-dependencies"
            if build:
                (root / "build.rs").write_text("fn main() {}\n", encoding="utf-8")
            package(
                root, "fixture-root", "1.0.0", "Apache-2.0",
                '[workspace]\nexclude = ["helper", "leaf"]\n'
                f'[{section}]\nfixture-helper = {{ path = "helper" }}',
            )
            package(
                root / "helper", "fixture-helper", "1.0.0", "MIT",
                f'[dependencies]\n{name} = {{ path = "../leaf" }}',
            )
            package(root / "leaf", name, version, license_id, "publish = false" if private else "")
            subprocess.run(["cargo", "generate-lockfile", "--offline"], cwd=root, check=True)
            check = subprocess.run(
                ["cargo", "deny", "--offline", "--locked", "--format", "json", "check", "licenses"],
                cwd=root, capture_output=True, text=True,
            )
            self.assertEqual(check.returncode, 4 if expected else 0, check.stderr[-1200:])
            if expected:
                errors = []
                for line in check.stderr.splitlines():
                    fields = json.loads(line)["fields"]
                    if fields.get("severity") == "error":
                        errors.append((fields["code"], fields["graphs"][0]["Krate"]["name"]))
                self.assertEqual(errors, [(expected, name)])

    def test_transitive_dev_dependency(self):
        for license_id, expected in [
            ("MIT OR Apache-2.0", None),
            ("GPL-3.0-only", "rejected"),
            (None, "unlicensed"),
            ("CC0-1.0", "rejected"),
        ]:
            with self.subTest(license_id=license_id):
                self.check_leaf("fixture-leaf", "1.0.0", license_id, expected)

    def test_transitive_build_dependency(self):
        self.check_leaf("fixture-leaf", "1.0.0", "GPL-3.0-only", "rejected", build=True)

    def test_unpublished_dependency_is_checked(self):
        self.check_leaf("fixture-leaf", "1.0.0", "GPL-3.0-only", "rejected", private=True)

    def test_notify_exception_is_exact(self):
        for version, expected in [
            ("8.2.2", "rejected"),
            ("8.2.3", "rejected"),
            ("9.0.0-rc.8", "rejected"),
            ("9.0.0", "rejected"),
            ("9.0.1", None),
            ("9.0.2", "rejected"),
        ]:
            with self.subTest(version=version):
                self.check_leaf("notify", version, "CC0-1.0", expected)


if __name__ == "__main__":
    unittest.main()
