"""Exercise bin/check without building the workspace."""
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest


class CheckBuilds(unittest.TestCase):
    def run_check(self, *flags):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "bin").mkdir()
            repo = Path(__file__).resolve().parents[2]
            shutil.copy(repo / "bin/check", root / "bin")
            lock = root / "contract/engine/runtimes.lock"
            lock.parent.mkdir(parents=True)
            shutil.copy(repo / lock.relative_to(root), lock)
            for row in lock.read_text().splitlines():
                if row and not row.startswith("#"):
                    stage = root / "target/sdk-suite" / row.split()[1]
                    stage.mkdir(parents=True, exist_ok=True)
                    (stage / "ready").touch()
            stub = root / "stub"
            stub.write_text("""#!/bin/sh
echo "$0 $* ${VIS_SDK_FULL:-}" >> trace
case "$(basename "$0")" in
    cargo) if [ "$1" = tree ]; then echo 'ort feature "load-dynamic"'; fi ;;
    build) mkdir -p target/release && touch target/release/vis ;;
    rustup) printf '%s\\n' x86_64-pc-windows-gnullvm aarch64-pc-windows-gnullvm ;;
esac
""")
            stub.chmod(0o755)
            for name in ("git", "cargo", "cargo-shear", "cargo-deny", "ast-grep", "rustup",
                         "x86_64-w64-mingw32-clang", "aarch64-w64-mingw32-clang",
                         "bin/build", "tools/e2e/sdk-suite.sh"):
                path = root / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.symlink_to(stub)
            subprocess.run(["bin/check", *flags], cwd=root, check=True,
                           env={"PATH": f"{root}:{os.environ['PATH']}"}, capture_output=True)
            return (root / "trace").read_text()

    def test_local_reuses_test_binary(self):
        trace = self.run_check()
        self.assertIn("cargo test ", trace)
        self.assertIn("lint-ratchet", trace)
        self.assertNotIn("bin/build", trace)
        self.assertIn("--quick target/debug/vis", trace)

    def test_release_checks(self):
        for flag in ("--full", "--strict"):
            with self.subTest(flag=flag):
                trace = self.run_check(flag)
                self.assertIn("bin/build --release", trace)
                self.assertIn("--quick target/release/vis", trace)
                self.assertIn("--target aarch64-pc-windows-gnullvm", trace)


class CompilerWrapper(unittest.TestCase):
    def test_toolchain_path_and_proxy(self):
        wrapper = Path(__file__).resolve().parents[2] / "bin/sccache-rustc"
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "bin").mkdir()
            (root / "lib/rustlib").mkdir(parents=True)
            cache = root / "bin/sccache"
            cache.write_text("#!/bin/sh\nexit 0\n")
            cache.chmod(0o755)
            rustc = root / "bin/rustc"
            rustc.write_text('#!/bin/sh\necho "$@" > probe\necho /toolchain\n')
            rustc.chmod(0o755)
            env = {"PATH": f"{root}/bin:/usr/bin:/bin"}
            subprocess.run([wrapper, rustc], cwd=root, env=env, check=True)
            self.assertFalse((root / "probe").exists())
            subprocess.run([wrapper, "rustc"], cwd=root, env=env, check=True)
            self.assertEqual((root / "probe").read_text().strip(), "--print sysroot")
