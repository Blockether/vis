#!/usr/bin/env python3
"""Exercise verified archive selection and rollback in an empty prefix."""

from functools import partial
import hashlib
from http.server import SimpleHTTPRequestHandler, ThreadingHTTPServer
import io
import json
from pathlib import Path
import runpy
import shutil
import ssl
import subprocess as sp
import sys
import tarfile
import tempfile
from threading import Thread
import unittest

INSTALL = Path(__file__).resolve().parents[2] / "install.sh"
TARGET = runpy.run_path(str(INSTALL))["host_target"]()
ENGINE = [
    "#!/usr/bin/env python3",
    "import json, os, sys",
    "from pathlib import Path",
    "from http.server import BaseHTTPRequestHandler, HTTPServer",
    "if BROKEN: sys.exit(2)",
    "def arg(key): return sys.argv[sys.argv.index(key) + 1]",
    "db = arg('--db')",
    "token = Path(arg('--token-file')).read_text()",
    "class Handler(BaseHTTPRequestHandler):",
    "    def do_GET(self):",
    "        self.send_response(200)",
    "        self.end_headers()",
    "        value = {'status': 'ok', 'pid': os.getpid(), 'db': db, 'protocol': {'version': VERSION, 'build': COMMIT, 'protocol': 23, 'min_client': 22}, 'secret_match': self.headers.get('X-Vis-Gateway-Secret') == token}",
    "        self.wfile.write(json.dumps(value).encode())",
    "HTTPServer(('127.0.0.1', int(arg('--port'))), Handler).serve_forever()",
]


def sha(data):
    return hashlib.sha256(data).hexdigest()


class Installer(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory(prefix="vis-installer-test-")
        self.addCleanup(temp.cleanup)
        self.work = Path(temp.name)
        self.prefix = self.work / "prefix"
        self.launcher = self.work / "vis-agent"
        self.launcher.write_text("#!/bin/sh\n# VIS_NATIVE_BUNDLE_V1\n")
        self.launcher.chmod(0o755)

    def archive(self, version, *, broken=False, traversal=False, bad_hash=False, wrong_build=False):
        home = self.work / version
        home.mkdir()
        archive = home / f"vis-micro-{version}-{TARGET}.tar.gz"
        commit = version[-1] * 40
        script = "\n".join(["#!" + sys.executable, *ENGINE[1:]]).replace("BROKEN", repr(broken)).replace("VERSION", repr(version)).replace("COMMIT", repr(commit))
        build_id = "a" * 12 if wrong_build else commit[:12]
        files = {"vis-agent-native": script.replace(repr(commit), repr(build_id)).encode(),
                 "vis-agent-native.build": f"{version} {commit} release 2026-01-01T00:00:00Z\n".encode()}
        files["runtimes/test/1.0/vis-runtime.json"] = b"{}"
        if traversal:
            files["../outside"] = b"not allowed"
        meta = {"edition": "vis-micro", "target": TARGET, "version": version, "commit": commit,
                "inference_stub": False, "files": [
                    {"file": name, "bytes": len(data), "sha256": sha(data)} for name, data in files.items()]}
        files["manifest.json"] = json.dumps(meta).encode()
        with tarfile.open(archive, "w:gz") as target:
            for name, data in files.items():
                item = tarfile.TarInfo(name)
                item.size = len(data)
                item.mode = 0o755 if name == "vis-agent-native" else 0o644
                target.addfile(item, io.BytesIO(data))
        expected = "0" * 64 if bad_hash else sha(archive.read_bytes())
        (home / "SHA256SUMS").write_text(f"{expected}  {archive.name}\n")
        return archive

    def run_install(self, *args, error=None, ca=None):
        env = {"PATH": str(Path(sys.executable).parent) + ":/usr/bin:/bin", "HOME": str(self.work)}
        if ca is not None:
            env["SSL_CERT_FILE"] = str(ca)
        result = sp.run([sys.executable, INSTALL, "--install-dir", self.prefix, *args], env=env,
                        timeout=25, text=True, capture_output=True)
        if error:
            self.assertNotEqual(result.returncode, 0, result.stdout)
            self.assertIn(error, result.stderr)
        else:
            self.assertEqual(result.returncode, 0, result.stderr)
        return result.stdout

    def selected(self):
        return (self.prefix / "vis-agent-native.build").read_text()

    def test_select_upgrade_rollback_and_fail_closed(self):
        first = self.archive("0.0.1")
        self.run_install(first, "--launcher", self.launcher)
        package = self.work / ".vis/runtimes/test/1.0/vis-runtime.json"
        self.assertEqual(package.read_bytes(), b"{}")
        package.write_bytes(b"not overwritten")
        original = self.selected()
        self.assertTrue(original.startswith("0.0.1 "))
        self.run_install(self.archive("0.0.2", bad_hash=True), error="SHA-256 does not match")
        self.assertEqual(self.selected(), original)
        self.run_install(self.archive("0.0.3", broken=True), error="health check failed")
        self.assertEqual(self.selected(), original)
        self.run_install(self.archive("0.0.4", traversal=True), error="Invalid archive path")
        self.assertEqual(self.selected(), original)
        self.assertFalse(any(self.work.rglob("outside")))
        self.run_install(self.archive("0.0.6", wrong_build=True), error="wrong build")
        self.assertEqual(self.selected(), original)
        self.run_install(self.archive("0.0.5"))
        self.assertTrue(self.selected().startswith("0.0.5 "))
        self.assertEqual(package.read_bytes(), b"not overwritten")
        self.assertEqual(len(list((self.prefix / ".vis-native-bundles").glob("release.*"))), 2)
        self.run_install("--rollback")
        self.assertTrue(self.selected().startswith("0.0.1 "))

    @unittest.skipUnless(shutil.which("openssl"), "The HTTPS fixture needs the OpenSSL command.")
    def test_https_archive_and_checksum(self):
        archive = self.archive("0.0.1")
        config = self.work / "tls.cnf"
        config.write_text("[req]\ndistinguished_name=subject\nx509_extensions=ext\nprompt=no\n"
                          "[subject]\nCN=localhost\n[ext]\nsubjectAltName=IP:127.0.0.1\n")
        key, cert = self.work / "key.pem", self.work / "cert.pem"
        sp.run(["openssl", "req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
                "-config", config, "-keyout", key, "-out", cert],
               check=True, capture_output=True, timeout=15)

        class Quiet(SimpleHTTPRequestHandler):
            def log_message(self, _format, *_args):
                pass

        handler = partial(Quiet, directory=archive.parent)
        context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        context.load_cert_chain(cert, key)
        with ThreadingHTTPServer(("127.0.0.1", 0), handler) as server:
            server.socket = context.wrap_socket(server.socket, server_side=True)
            worker = Thread(target=server.serve_forever)
            worker.start()
            try:
                url = f"https://127.0.0.1:{server.server_port}/{archive.name}"
                self.run_install(url, "--launcher", self.launcher, ca=cert)
            finally:
                server.shutdown()
                worker.join()
        self.assertTrue(self.selected().startswith("0.0.1 "))


if __name__ == "__main__":
    unittest.main()
