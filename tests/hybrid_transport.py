"""Run `OPENSSL=/path/to/openssl uv run --no-project tests/hybrid_transport.py` with OpenSSL 3.5.10.

Test only. No Vis credentials, host trust store or external network needed.
"""
import json
import os
from pathlib import Path
import re
import select
import subprocess
import tempfile
import unittest

OPENSSL = os.environ.get("OPENSSL", "openssl")
HYBRID = "X25519MLKEM768"
CLASSIC = "X25519"
VECTORS = Path(__file__).resolve().parent / "fixtures/pq/vectors.json"


class Transport(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.home = Path(tmp.name)
        self.options = dict(cwd=self.home, env={"PATH": os.environ["PATH"],
                                                "OPENSSL_CONF": os.devnull, "HOME": tmp.name})
        self.assertTrue(self.cli("version").stdout.startswith(b"OpenSSL 3.5.10 "))

    def cli(self, *args, data=b"", check=True):
        result = subprocess.run([OPENSSL, *args], input=data, capture_output=True,
                                timeout=10, **self.options)
        if check:
            self.assertEqual(result.returncode, 0, result.stderr)
        return result

    def test_decapsulation(self):
        cases = json.loads(VECTORS.read_bytes())["ML-KEM-encapDecap"]
        # Fixed DER PrivateKeyInfo for id-alg-ml-kem-768, expandedKey only.
        prefix = bytes.fromhex("30820978 020100 300b0609608648016503040402 04820964 04820960")
        for case in ("5/86", "5/87"):  # Valid and implicit rejection, respectively.
            row = cases[case]
            key = bytes.fromhex(row["prompt"]["dk"])
            self.assertEqual(len(key), 2400)
            (self.home / "kem.der").write_bytes(prefix + key)
            args = "pkeyutl -decap -inkey kem.der -keyform DER".split()
            ciphertext = bytes.fromhex(row["prompt"]["c"])
            result = self.cli(*args, data=ciphertext)
            self.assertEqual(result.stdout, bytes.fromhex(row["expectedResults"]["k"]))
            bad = self.cli(*args, data=ciphertext[:-1], check=False)
            self.assertNotEqual(bad.returncode, 0)
            self.assertFalse(bad.stdout)

    def connect(self, server_group, client_group):
        args = [OPENSSL, "s_server", "-accept", "127.0.0.1:0", "-naccept", "1", "-www",
                "-cert", "cert.pem", "-key", "key.pem", "-tls1_3", "-groups", server_group]
        with subprocess.Popen(args, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, **self.options) as server:
            try:
                banner = b""
                for _ in range(3):
                    self.assertTrue(select.select([server.stdout], [], [], 5)[0])
                    banner += os.read(server.stdout.fileno(), 4096)
                    if b"ACCEPT " in banner and banner.endswith(b"\n"):
                        break
                match = re.search(rb"ACCEPT 127\.0\.0\.1:(\d+)", banner)
                self.assertIsNotNone(match, banner)
                target = "127.0.0.1:" + match[1].decode()
                client = self.cli("s_client", "-connect", target, "-tls1_3", "-groups", client_group,
                                  "-brief", "-ign_eof", "-verify_return_error", "-verify_hostname",
                                  "localhost", "-CAfile", "cert.pem", "-no-CApath", "-no-CAstore",
                                  data=b"GET / HTTP/1.0\r\n\r\n", check=False)
                log, _ = server.communicate(timeout=5)
                return client, log
            finally:
                if server.poll() is None:
                    server.kill()

    def test_tls_policy(self):
        self.cli("req", "-x509", "-newkey", "ed25519", "-noenc", "-days", "1", "-subj",
                 "/CN=localhost", "-addext", "subjectAltName=DNS:localhost",
                 "-out", "cert.pem", "-keyout", "key.pem")
        # A permissive peer must still negotiate hybrid with a strict endpoint.
        both = f"{CLASSIC}:{HYBRID}"
        for server, peer in [(HYBRID, HYBRID), (both, HYBRID), (HYBRID, both), (CLASSIC, CLASSIC)]:
            client, log = self.connect(server, peer)
            self.assertEqual(client.returncode, 0, (client.stderr, log))
            self.assertIn(b"Protocol version: TLSv1.3", client.stderr)
            self.assertIn(b"Verification: OK", client.stderr)
            if server == CLASSIC:
                self.assertIn(b"Peer Temp Key: X25519,", client.stderr)
            else:
                self.assertIn(b"Negotiated TLS1.3 group: X25519MLKEM768", client.stderr.splitlines())
            self.assertIn(b"HTTP/1.0 200", client.stdout)
        for server, peer in [(HYBRID, CLASSIC), (CLASSIC, HYBRID)]:
            client, log = self.connect(server, peer)
            self.assertNotEqual(client.returncode, 0)
            self.assertIn(b"no suitable key share", log)
            self.assertIn(b"alert handshake failure", client.stderr)
            self.assertFalse(client.stdout)


if __name__ == "__main__":
    unittest.main()
