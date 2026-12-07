#!/usr/bin/env python3
"""Check that the packaged client connects to HTTP and private HTTPS gateways."""

import errno
import fcntl
import http.server
import os
import pty
import select
import signal
import ssl
import struct
import subprocess
import sys
import tempfile
import termios
import threading
import time
from pathlib import Path


class Gateway(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        if self.path == "/healthz" and self.headers.get("Authorization") == "Bearer fixture-token":
            self.server.health.set()
        self.send_response(503)
        self.end_headers()

    def log_message(self, *_):
        pass


def certificates(root):
    def openssl(*args):
        subprocess.run(["openssl", *args], cwd=root, check=True, capture_output=True)

    (root / "ca.conf").write_text(
        "[req]\ndistinguished_name = dn\n[dn]\n"
        "[ca]\nbasicConstraints = critical,CA:true\nkeyUsage = critical,keyCertSign\n"
    )
    (root / "leaf.conf").write_text(
        "[leaf]\nbasicConstraints = critical,CA:false\n"
        "subjectAltName = IP:127.0.0.1\nextendedKeyUsage = serverAuth\n"
    )
    openssl("req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1", "-subj", "/CN=Vis test CA",
            "-config", "ca.conf", "-extensions", "ca", "-keyout", "ca.key", "-out", "ca.pem")
    openssl("req", "-newkey", "rsa:2048", "-nodes", "-subj", "/CN=127.0.0.1",
            "-keyout", "leaf.key", "-out", "leaf.csr")
    openssl("x509", "-req", "-in", "leaf.csr", "-CA", "ca.pem", "-CAkey", "ca.key", "-CAcreateserial",
            "-days", "1", "-extfile", "leaf.conf", "-extensions", "leaf", "-out", "leaf.pem")
    context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    context.load_cert_chain(root / "leaf.pem", root / "leaf.key")
    return context


def check_connection(binary, env, gateway, scheme, root_name, expected):
    gateway.health.clear()
    endpoint = f"{scheme}://127.0.0.1:{gateway.server_port}"
    token = "fixture-token"
    args = [f"--gateway={endpoint}", f"--gateway-token={token}"] if root_name == "VIS_CA_CERT" else [
        "--gateway", endpoint, "--gateway-token", token
    ]
    pid, master = pty.fork()
    if pid == 0:
        fcntl.ioctl(0, termios.TIOCSWINSZ, struct.pack("HHHH", 24, 80, 0, 0))
        os.execve(binary, [binary, *args], env)
    deadline = time.monotonic() + (10 if expected else 3)
    output = bytearray()
    status = None
    try:
        while time.monotonic() < deadline and not gateway.health.is_set():
            ready, _, _ = select.select([master], [], [], 0.1)
            if ready:
                try:
                    output.extend(os.read(master, 16384))
                except OSError as error:
                    if error.errno != errno.EIO:
                        raise
                    break
        assert gateway.health.is_set() == expected, f"Unexpected {scheme} connection result for {root_name}"
        assert token.encode() not in output, "The terminal printed a token"
    finally:
        os.close(master)
        try:
            os.kill(pid, signal.SIGTERM)
        except ProcessLookupError:
            pass
        for _ in range(20):
            child, status = os.waitpid(pid, os.WNOHANG)
            if child:
                break
            time.sleep(0.05)
        else:
            os.kill(pid, signal.SIGKILL)
            _, status = os.waitpid(pid, 0)
    assert status is not None


def main(binary):
    with tempfile.TemporaryDirectory(prefix="vis-tui-standalone-") as temporary:
        root = Path(temporary)
        launcher = root / "vis-agent"
        launcher.write_text('#!/bin/sh\ntouch "$HOME/launcher-started"\nexit 19\n')
        launcher.chmod(0o755)
        env = {"HOME": str(root), "VIS_HOME": str(root / ".vis"), "TERM": "xterm-256color",
               "PATH": f"{root}:{os.defpath}"}
        # Without a controlling terminal the direct binary must fail before it
        # connects. The previous binary would call vis-agent before that check.
        bare = subprocess.run([binary], env=env, stdin=subprocess.DEVNULL, capture_output=True,
                              start_new_session=True, timeout=8)
        assert bare.returncode != 0, "Expected the direct client to require a terminal"
        assert not (root / "launcher-started").exists(), "Direct vis-tui started vis-agent"
        context = certificates(root)
        for scheme in ("http", "https"):
            with http.server.ThreadingHTTPServer(("127.0.0.1", 0), Gateway) as gateway:
                gateway.health = threading.Event()
                if scheme == "https":
                    gateway.socket = context.wrap_socket(gateway.socket, server_side=True)
                server = threading.Thread(target=gateway.serve_forever)
                server.start()
                try:
                    if scheme == "http":
                        check_connection(binary, env, gateway, scheme, "no override", True)
                    else:
                        check_connection(binary, env, gateway, scheme, "no override", False)
                        for name in ("VIS_CA_CERT", "VIS_SYSTEM_CA_CERT", "SSL_CERT_FILE"):
                            check_connection(
                                binary, {**env, name: str(root / "ca.pem")}, gateway, scheme, name, True
                            )
                finally:
                    gateway.shutdown()
                    server.join()
        assert not (root / "launcher-started").exists(), "Remote vis-tui started vis-agent"
    print("Standalone HTTP, HTTPS, and three private CA variables passed")


if __name__ == "__main__":
    main(str(Path(sys.argv[1]).resolve(strict=True)))
