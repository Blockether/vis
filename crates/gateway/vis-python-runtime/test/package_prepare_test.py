"""Exercise the staged peer with the test interpreter and pip."""

import hashlib
import json
import os
import platform
import queue
import shutil
import subprocess
import sys
import sysconfig
import tempfile
import threading
import unittest
import zipfile
from contextlib import contextmanager
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
ARGS = [sys.executable, "-I", "-B"]
ABI = f"cp{sys.version_info.major}{sys.version_info.minor}"
if sysconfig.get_config_var("Py_GIL_DISABLED"):
    ABI += "t"
HOST = (
    sysconfig.get_platform()
    if os.name == "nt"
    else f"{sys.platform}-{platform.machine()}"
)
SITE = f"deps-{ABI}-{HOST.lower()}"


def setUpModule():
    global ARGV
    package = os.environ.get("VIS_PYTHON_SESSION_PACKAGE")
    if package:
        target = Path(package).resolve()
    else:
        work = tempfile.TemporaryDirectory()
        unittest.addModuleCleanup(work.cleanup)
        target = Path(work.name) / "package"
        subprocess.run(
            [*ARGS, ROOT / "scripts/stage-session-data.py", target], check=True
        )
    ARGV = [*ARGS, target / "extension/vis_extension_peer.py"]


ENTRY = {"implementation": "entry.py", "declaration": {"tools": [{"id": "version"}]}}


def tool(operation, *, env=None, argv=None, **request):
    reply = subprocess.run(
        [*(ARGV if argv is None else argv), operation],
        capture_output=True,
        check=True,
        timeout=30,
        text=True,
        input=json.dumps({**ENTRY, **request}),
        env=env,
    )
    return json.loads(reply.stdout)


def fixture(root, version, extra=None):
    wheel = root / "wheelhouse" / f"vis_wheel_fixture-{version}-py3-none-any.whl"
    wheel.parent.mkdir(parents=True, exist_ok=True)
    meta = f"vis_wheel_fixture-{version}.dist-info"
    files = {
        "vis_wheel_fixture.py": f"VERSION = {version!r}\n",
        f"{meta}/WHEEL": "Wheel-Version: 1.0\nRoot-Is-Purelib: true\nTag: py3-none-any\n",
        f"{meta}/METADATA": f"Metadata-Version: 2.1\nName: vis-wheel-fixture\nVersion: {version}\n",
        f"{meta}/entry_points.txt": "[console_scripts]\nnot-shipped = vis_wheel_fixture:main\n",
    }
    files.update(extra or {})
    with zipfile.ZipFile(wheel, "w") as archive:
        for path, data in files.items():
            archive.writestr(path, data)
        archive.writestr(
            f"{meta}/RECORD",
            "".join(f"{name},,\n" for name in [*files, f"{meta}/RECORD"]),
        )
    (root / "requirements.lock").write_text(
        f"# Local fixture\nvis-wheel-fixture=={version} \\\n"
        f"    --hash=sha256:{hashlib.sha256(wheel.read_bytes()).hexdigest()}\n"
    )
    (root / "entry.py").write_text(
        "import vis_wheel_fixture\nasync def version(): return vis_wheel_fixture.VERSION\n"
    )
    return wheel


def prepare(root, stage, *, env=None, argv=None):
    out = stage / "out"
    cache = stage / "cache"
    out.mkdir(parents=True)
    cache.mkdir()
    return tool(
        "prepare",
        snapshot=str(root),
        out_dir=str(out),
        cache_dir=str(cache),
        env=env,
        argv=argv,
    )


def contents(root):
    return {
        path.relative_to(root): path.read_bytes()
        for path in root.rglob("*")
        if path.is_file()
    }


@contextmanager
def worker(root, prepared, *, package=None, stderr=None):
    with subprocess.Popen(
        [*ARGV, "worker"], stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=stderr
    ) as process:
        lines = queue.Queue()

        def read():
            for line in process.stdout:
                lines.put(line)
            lines.put(b"")

        reader = threading.Thread(target=read, daemon=True)
        reader.start()
        try:

            def send(operation, **request):
                process.stdin.write(
                    json.dumps({"id": 1, "op": operation, **request}).encode() + b"\n"
                )
                process.stdin.flush()
                return json.loads(lines.get(timeout=10))

            assert send("hello", role="extension", protocol_version=1) == {
                "id": 1,
                "value": {
                    "protocol_version": 1,
                    "capabilities": [
                        "call_owned_input",
                        "call_owned_bus",
                        "discover",
                        "input_validators",
                        "view_events",
                        "packages",
                    ],
                },
            }
            ownership = {"package": package} if package is not None else {}
            bound = send(
                "bind", package_dir=str(root), prepared=prepared, **ENTRY, **ownership
            )
            assert bound == {"id": 1, "value": {"bound": ["version"]}}, bound
            yield lambda: send(
                "call",
                kind="tool",
                target="version",
                call="fixture-call",
                arguments={},
                **ownership,
            )
            assert send("stop") == {"id": 1, "value": None}
            assert process.wait(timeout=10) == 0
        finally:
            if process.poll() is None:
                process.kill()
            reader.join(timeout=10)


class PrepareTest(unittest.TestCase):
    def test_extension_worker_uses_inherited_pipes(self):
        hello = {"id": 1, "op": "hello", "role": "extension", "protocol_version": 1}
        stop = {"id": 2, "op": "stop"}
        result = subprocess.run(
            [*ARGV, "worker"],
            input="".join(json.dumps(f) + "\n" for f in (hello, stop)),
            capture_output=True,
            timeout=5,
            text=True,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(
            [json.loads(line)["id"] for line in result.stdout.splitlines()], [1, 2]
        )

    def test_staged_descriptor_names_the_session_and_extension_commands(self):
        manifest = json.loads(
            Path(ARGV[-1]).parents[1].joinpath("vis-runtime.json").read_text()
        )
        self.assertEqual(manifest["descriptor_version"], 3)
        self.assertEqual(
            manifest["interpreter"], {"token": "python", "min_version": "3.12"}
        )
        self.assertEqual(
            manifest["commands"]["package"],
            [
                "${python}",
                "-I",
                "-B",
                "${runtime_dir}/extension/vis_extension_peer.py",
            ],
        )
        self.assertEqual(
            manifest["commands"]["session"],
            [
                "${python}",
                "-I",
                "-S",
                "-B",
                "${runtime_dir}/vis-python/session_peer.py",
                "${scratch_dir}",
            ],
        )
        # Every platform runs the session peer, Windows over pipes.
        self.assertNotIn("platforms", manifest)
        # The package ships no standalone interpreter entry point.
        self.assertNotIn("cli", manifest)
        self.assertFalse((Path(ARGV[-1]).parent / "vis_standalone_cli.py").exists())

    def test_missing_pip_has_an_install_hint(self):
        with tempfile.TemporaryDirectory() as work:
            base = Path(work)
            root = base / "source"
            fixture(root, "1.0.0")
            subprocess.run(
                [*ARGS, "-m", "venv", "--without-pip", str(base / "venv")], check=True
            )
            python = (
                base
                / "venv"
                / ("Scripts/python.exe" if os.name == "nt" else "bin/python")
            )
            reply = prepare(root, base / "stage", argv=[python, *ARGV[1:]])
            self.assertEqual(reply["error"]["code"], "pip-missing")
            self.assertIn("python3-pip", reply["error"]["message"])
            self.assertEqual(list((base / "stage/out").iterdir()), [])

    def test_failing_call_logs_frame_locations_without_exception_data(self):
        for package in (None, "fixture"):
            with self.subTest(package=package), tempfile.TemporaryDirectory() as work:
                root = Path(work)
                (root / "entry.py").write_text(
                    "import os\ndef nested():\n    os.write(1, b'not a frame\\n')\n    raise ValueError('private-test-value')\n"
                    "async def version():\n    return nested()\n"
                )
                with tempfile.TemporaryFile(mode="w+") as log:
                    with worker(root, {}, package=package, stderr=log) as call:
                        self.assertEqual(
                            call()["error"]["message"], "private-test-value"
                        )
                    log.seek(0)
                    trace = log.read()
                self.assertIn("entry.py:6 in version", trace)
                self.assertIn("entry.py:4 in nested", trace)
                self.assertNotIn("private-test-value", trace)
                self.assertNotIn(work, trace)

    def test_record_excludes_removed_scripts_and_site_hooks(self):
        with tempfile.TemporaryDirectory() as work:
            base = Path(work)
            root = base / "source"
            fixture(root, "1.0.0", {"unshipped.pth": "import sys\n"})
            stage = base / "stage"
            self.assertTrue(prepare(root, stage)["ok"])
            (record,) = (stage / "out" / SITE).glob("*.dist-info/RECORD")
            text = record.read_text(encoding="utf-8")
            self.assertNotIn("not-shipped", text)
            self.assertNotIn("unshipped.pth", text)
            self.assertIn("vis_wheel_fixture.py,", text)

    def test_locked_artifact_is_repeatable_and_does_not_change_source(self):
        with tempfile.TemporaryDirectory() as work:
            base = Path(work)
            root = base / "source"
            wheel = fixture(root, "1.0.0")
            before = contents(root)
            self.assertEqual(
                tool("inspect", root=str(root)), {"ok": True, "problems": []}
            )
            self.assertEqual(
                tool("files", root=str(root)),
                {
                    "ok": True,
                    "paths": [
                        "entry.py",
                        "requirements.lock",
                        f"wheelhouse/{wheel.name}",
                    ],
                },
            )
            expected = {"ok": True, "prepared": {"site": SITE}, "artifacts": [SITE]}
            self.assertEqual(prepare(root, base / "a"), expected)
            pip_config = base / "pip.conf"
            pip_config.write_text("[install]\nrequirement = invalid-file.txt\n")
            env = dict(os.environ, PIP_CONFIG_FILE=str(pip_config))
            self.assertEqual(prepare(root, base / "b", env=env), expected)
            self.assertEqual(contents(root), before)
            install = contents(base / f"a/out/{SITE}")
            self.assertEqual(install, contents(base / f"b/out/{SITE}"))
            self.assertIn(Path("vis_wheel_fixture.py"), install)
            for path, data in install.items():
                self.assertNotIn(path.parts[0], {"bin", "Scripts"})
                self.assertNotIn(str(base).encode(), data)

    def test_refuses_unlocked_and_unsafe_inputs(self):
        with tempfile.TemporaryDirectory() as work:
            base = Path(work)
            root = base / "source"
            wheel = fixture(root, "1.0.0")
            lock = root / "requirements.lock"
            valid = lock.read_text()
            for line in (
                "vis-wheel-fixture>=1",
                "-r /tmp/other.lock",
                "--find-links https://example.org/",
                "vis-wheel-fixture @ file:///tmp/fake.whl",
            ):
                with self.subTest(line=line):
                    lock.write_text(valid + line + "\n")
                    self.assertTrue(tool("inspect", root=str(root))["problems"])
                    self.assertEqual(
                        tool("files", root=str(root))["error"]["code"], "invalid-lock"
                    )
            lock.write_text(valid)
            wheel.write_bytes(wheel.read_bytes() + b"tampered")
            self.assertEqual(
                prepare(root, base / "bad-hash")["error"]["code"], "wheel-install"
            )
            wheel.unlink()
            fixture(root, "2.0.0")
            lock.write_text(valid)
            self.assertEqual(
                prepare(root, base / "missing-version")["error"]["code"],
                "wheel-install",
            )
            (root / "wheelhouse/source.tar.gz").touch()
            self.assertEqual(
                tool("files", root=str(root))["error"]["code"], "invalid-lock"
            )

    def test_path_hooks_are_dropped_without_execution(self):
        with tempfile.TemporaryDirectory() as work:
            base = Path(work)
            root = base / "source"
            marker = base / "hook-ran"
            hook = f"import pathlib; pathlib.Path({str(marker)!r}).touch()\n"
            fixture(root, "1.0.0", {"external.pth": hook, "nested/.PTH": hook})
            result = prepare(root, base / "stage")
            self.assertEqual(
                result,
                {
                    "ok": True,
                    "prepared": {"site": SITE},
                    "artifacts": [SITE],
                    "dropped_files": [f"{SITE}/external.pth", f"{SITE}/nested/.PTH"],
                },
            )
            files = contents(base / f"stage/out/{SITE}")
            self.assertIn(Path("vis_wheel_fixture.py"), files)
            self.assertNotIn(Path("external.pth"), files)
            self.assertNotIn(Path("nested/.PTH"), files)
            self.assertFalse(marker.exists())

    def test_remote_index_needs_readonly_lock_and_host_proxy(self):
        with tempfile.TemporaryDirectory() as work:
            base = Path(work)
            root = base / "source"
            fixture(root, "1.0.0")
            index = root / "wheel-index"
            index.write_text("https://example.org/simple/\n", encoding="utf-8")
            self.assertEqual(
                tool("files", root=str(root))["error"]["code"], "invalid-lock"
            )
            shutil.rmtree(root / "wheelhouse")
            for url in (
                "http://example.org/simple/",
                "https://user:pass@example.org/simple/",
                "https://example.org/simple/?token=sample",
                "https:///simple/",
            ):
                with self.subTest(url=url):
                    index.write_text(url, encoding="utf-8")
                    self.assertEqual(
                        tool("files", root=str(root))["error"]["code"], "invalid-index"
                    )
            index.write_text("https://example.org/simple/\n", encoding="utf-8")
            self.assertEqual(
                tool("inspect", root=str(root)), {"ok": True, "problems": []}
            )
            self.assertEqual(
                tool("files", root=str(root))["paths"],
                ["entry.py", "requirements.lock", "wheel-index"],
            )
            before = contents(root)
            env = {
                key: value
                for key, value in os.environ.items()
                if key not in {"HTTPS_PROXY", "SSL_CERT_FILE"}
            }
            reply = prepare(root, base / "denied", env=env)
            self.assertEqual(reply["error"]["code"], "wheel-network")
            self.assertIn("install policy", reply["error"]["message"])
            self.assertEqual(contents(root), before)
            self.assertEqual(list((base / "denied/out").iterdir()), [])

    def test_relocated_snapshots_restart_and_workers_do_not_share_imports(self):
        with tempfile.TemporaryDirectory(prefix="vis-wheel-") as work:
            base = Path(work)
            prepared = []
            for version in ("1.0.0", "2.0.0"):
                root = base / f"source-{version}"
                stage = base / f"stage-{version}"
                fixture(root, version, {"never.pth": "import missing_hook_module\n"})
                result = prepare(root, stage)
                self.assertTrue(result["ok"], result)
                for artifact in result["artifacts"]:
                    shutil.copytree(stage / "out" / artifact, root / artifact)
                shutil.rmtree(stage)
                shutil.rmtree(root / "wheelhouse")
                relocated = root.rename(base / version)
                prepared.append((relocated, result["prepared"]))
            with worker(*prepared[0]) as first:
                with worker(*prepared[1]) as second:
                    self.assertEqual(
                        (first()["value"], second()["value"], first()["value"]),
                        ("1.0.0", "2.0.0", "1.0.0"),
                    )
            with worker(*prepared[0]) as first:
                self.assertEqual(first()["value"], "1.0.0")


if __name__ == "__main__":
    unittest.main()
