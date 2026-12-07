"""Install a reviewed archive over loopback HTTPS without redirect or trust bypass."""

import argparse
import hashlib
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from pathlib import Path
import shutil
import ssl
import subprocess
import tarfile
import tempfile
from threading import Thread


FIXTURE = Path(__file__).resolve().parent / "fixtures" / "extension-services"


def tls(root):
    """Use a test CA and an IP certificate for the loopback server."""
    ext = root / "openssl.cnf"
    ext.write_text("""[req]
distinguished_name=dn
[dn]
[ca]
basicConstraints=critical,CA:TRUE
keyUsage=critical,keyCertSign,cRLSign
[tls]
basicConstraints=critical,CA:FALSE
subjectAltName=IP:127.0.0.1
extendedKeyUsage=serverAuth
""")
    ca_key, ca, key, csr, cert = (root / f for f in (
        "ca.key", "ca.crt", "server.key", "server.csr", "server.crt"))

    def openssl(*command):
        subprocess.run(["openssl", *map(str, command)], check=True, capture_output=True, timeout=15,
                       env={"HOME": str(root), "PATH": "/usr/bin:/bin"})

    openssl("req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", 1, "-config", ext,
            "-extensions", "ca", "-subj", "/CN=Fixture CA", "-keyout", ca_key, "-out", ca)
    openssl("req", "-new", "-newkey", "rsa:2048", "-nodes", "-config", ext, "-subj",
            "/CN=127.0.0.1", "-keyout", key, "-out", csr)
    openssl("x509", "-req", "-in", csr, "-CA", ca, "-CAkey", ca_key, "-CAcreateserial",
            "-days", 1, "-extfile", ext, "-extensions", "tls", "-out", cert)
    context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    context.load_cert_chain(cert, key)
    return ca, context


def proof(binary, resources, runtime, root):
    home, state, project, scratch = (root / s for s in ("home", "state", "project", "tmp"))
    for directory in (home, state, project, scratch):
        directory.mkdir(mode=0o700)
    desc = json.loads((runtime / "vis-runtime.json").read_text())
    shutil.copytree(runtime, state / "runtimes" / desc["id"] / desc["version"])
    fixture = root / "package"
    shutil.copytree(FIXTURE, fixture)
    manifest = fixture / "vis-extension.json"
    declaration = json.loads(manifest.read_text())
    declaration["implementations"] = {desc["id"]: "extension.py"}
    manifest.write_text(json.dumps(declaration))
    package = root / "package.tar"
    with tarfile.open(package, "w", format=tarfile.USTAR_FORMAT) as tar:
        tar.add(fixture, arcname="extension")
    data = package.read_bytes()
    digest = hashlib.sha256(data).hexdigest()
    requests = []

    class Archive(BaseHTTPRequestHandler):
        def do_GET(self):
            requests.append(self.path)
            assert self.headers.get("Authorization") is None
            assert self.headers.get("Accept") == "application/x-tar"
            if self.path == "/redirect":
                self.send_response(302)
                self.send_header("Location", "/package.tar")
                self.end_headers()
                return
            if self.path != "/package.tar":
                self.send_error(404)
                return
            self.send_response(200)
            self.send_header("Content-Length", str(len(data)))
            self.end_headers()
            self.wfile.write(data)

        def log_message(self, *_):
            pass

    ca, context = tls(root)
    env = {"HOME": str(home), "VIS_HOME": str(state), "TMPDIR": str(scratch),
           "VIS_GATEWAY_RESOURCES": str(resources), "PATH": "/usr/bin:/bin"}
    store = state / "extensions" / ".runtimes" / desc["id"]
    with ThreadingHTTPServer(("127.0.0.1", 0), Archive) as host:
        host.socket = context.wrap_socket(host.socket, server_side=True)
        worker = Thread(target=host.serve_forever)
        worker.start()
        base = f"https://127.0.0.1:{host.server_port}"

        def install(url, sha=digest, code=0):
            command = [binary, "--runtime", desc["id"], "extension", "install", url,
                       "--subdirectory", "extension", "--sha256", sha, "--trust"]
            result = subprocess.run(command, cwd=project, env=env, capture_output=True,
                                    text=True, timeout=80)
            assert result.returncode == code, (result.stderr, result.stdout)
            return result.stderr if code else result.stdout

        try:
            assert "over HTTPS" in install(base + "/package.tar", code=2)
            assert not requests
            env["VIS_CA_CERT"] = str(ca)
            assert "64-digit" in install(base + "/package.tar", "invalid", code=2)
            assert not requests
            assert "over HTTPS" in install(base + "/redirect", code=2)
            assert requests == ["/redirect"], requests
            assert "reviewed SHA-256" in install(base + "/package.tar", "0" * 64, code=2)
            assert not store.exists() and not (state / "extension-approvals").exists()
            assert "Installed fixture-services@" in install(base + "/package.tar")
            receipt, = store.glob("*/[0-9]*/receipt.json")
            row = json.loads(receipt.read_text())
            assert row["source"] == base + "/package.tar" and row["archive_sha256"] == digest, row
            assert (receipt.parents[1] / "current").readlink().name == row["version"]
            assert requests == ["/redirect", "/package.tar", "/package.tar"], requests
        finally:
            host.shutdown()
            worker.join()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("binary", "resources", "runtime"):
        parser.add_argument(f"--{key}", type=Path, required=True)
    args = parser.parse_args()
    paths = [getattr(args, key).resolve(strict=True) for key in ("binary", "resources", "runtime")]
    with tempfile.TemporaryDirectory(prefix="vg-archive-") as temp:
        proof(*paths, Path(temp).resolve())
    print("The reviewed HTTPS archive installed; bad trust, redirect and digest failed.")


if __name__ == "__main__":
    main()
