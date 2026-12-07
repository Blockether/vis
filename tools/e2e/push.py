#!/usr/bin/env python3
"""Check push to loopback APNs, FCM and Companion relay (run with Python h2)."""

import argparse
import base64
from contextlib import contextmanager
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from pathlib import Path
import runpy
import socketserver
import ssl
import subprocess
import tempfile
from threading import Thread
import time
from urllib.parse import parse_qs

import h2.config
import h2.connection
import h2.events

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))


def decode64(text):
    return base64.urlsafe_b64decode(text + "=" * (-len(text) % 4))


def jwt(value, header, key_path):
    head, claims, signature = value.split(".")
    assert json.loads(decode64(head)) == header
    sig = decode64(signature)
    if header["alg"] == "ES256":
        assert len(sig) == 64

        def integer(b):
            b = b.lstrip(b"\0") or b"\0"
            if b[0] & 128:
                b = b"\0" + b
            return bytes((2, len(b))) + b

        pair = integer(sig[:32]) + integer(sig[32:])
        sig = bytes((48, len(pair))) + pair
    signature_path = key_path.with_suffix(".sig")
    signature_path.write_bytes(sig)
    public = key_path.with_suffix(".pub")
    subprocess.run(["openssl", "pkey", "-in", str(key_path), "-pubout", "-out", str(public)],
                   check=True, capture_output=True)
    subprocess.run(["openssl", "dgst", "-sha256", "-verify", str(public), "-signature",
                    str(signature_path)], input=f"{head}.{claims}".encode(), check=True,
                   capture_output=True)
    result = json.loads(decode64(claims))
    assert abs(result["iat"] - time.time()) < 60
    return result


@contextmanager
def running(server, scheme="http"):
    with server:
        thread = Thread(target=server.serve_forever)
        thread.start()
        try:
            yield f"{scheme}://127.0.0.1:{server.server_address[1]}"
        finally:
            server.shutdown()
            thread.join()


def apns(calls, context=None):
    class Server(socketserver.ThreadingTCPServer):
        def get_request(self):
            sock, address = super().get_request()
            if context is not None:
                try:
                    sock.settimeout(4)
                    sock = context.wrap_socket(sock, server_side=True)
                    assert sock.selected_alpn_protocol() == "h2"
                except BaseException:
                    sock.close()
                    raise
            return sock, address

    class Handler(socketserver.BaseRequestHandler):
        def handle(self):
            sock = self.request
            sock.settimeout(4)
            connection = h2.connection.H2Connection(config=h2.config.H2Configuration(
                client_side=False, header_encoding="utf-8"))
            connection.initiate_connection()
            sock.sendall(connection.data_to_send())
            req = {}
            while data := sock.recv(65536):
                done = False
                for event in connection.receive_data(data):
                    if isinstance(event, h2.events.RequestReceived):
                        req[event.stream_id] = (dict(event.headers), bytearray())
                    elif isinstance(event, h2.events.DataReceived):
                        req[event.stream_id][1].extend(event.data)
                        connection.acknowledge_received_data(event.flow_controlled_length, event.stream_id)
                    elif isinstance(event, h2.events.StreamEnded):
                        headers, raw = req.pop(event.stream_id)
                        calls.append((headers, json.loads(raw)))
                        path = headers[":path"]
                        if path.startswith("/sandbox/"):
                            status, reason = "200", b""
                        elif path.endswith("/expired"):
                            status, reason = "410", b'{"reason":"Unregistered"}'
                        else:
                            status, reason = "400", b'{"reason":"BadDeviceToken"}'
                        connection.send_headers(event.stream_id, [(":status", status)], end_stream=not reason)
                        if reason:
                            connection.send_data(event.stream_id, reason, end_stream=True)
                        done = True
                sock.sendall(connection.data_to_send())
                if done:
                    return

    return running(Server(("127.0.0.1", 0), Handler), "https" if context else "http")


def http(calls):
    class Handler(BaseHTTPRequestHandler):
        def log_message(self, *_):
            pass

        def do_POST(self):
            raw = self.rfile.read(int(self.headers["content-length"]))
            status = 200
            if self.path == "/oauth/token":
                body = parse_qs(raw.decode())
                res = {"access_token": "fixture-access", "expires_in": 3600}
            else:
                body = json.loads(raw)
                res = {"name": "fixture-send"}
                if body.get("message", {}).get("token") == "unregistered":
                    status, res = 404, {"error": {"status": "NOT_FOUND"}}
            calls.append((self.path, dict(self.headers), body))
            result = json.dumps(res).encode()
            self.send_response(status)
            self.send_header("content-type", "application/json")
            self.send_header("content-length", str(len(result)))
            self.end_headers()
            self.wfile.write(result)

    return running(ThreadingHTTPServer(("127.0.0.1", 0), Handler))


def key(path, algorithm, option):
    subprocess.run(["openssl", "genpkey", "-algorithm", algorithm, "-pkeyopt", option,
                    "-out", str(path)], check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    return path.read_text()


def tls(root):
    config = root / "openssl.cnf"
    config.write_text("""[req]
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
    ca_key, ca, server_key, request, cert = (root / f for f in (
        "ca.key", "ca.crt", "server.key", "server.csr", "server.crt"))

    def openssl(*command):
        subprocess.run(["openssl", *map(str, command)], check=True, capture_output=True)

    openssl("req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", 1, "-config", config,
            "-extensions", "ca", "-subj", "/CN=Fixture CA", "-keyout", ca_key, "-out", ca)
    openssl("req", "-new", "-newkey", "rsa:2048", "-nodes", "-config", config, "-subj",
            "/CN=127.0.0.1", "-keyout", server_key, "-out", request)
    openssl("x509", "-req", "-in", request, "-CA", ca, "-CAkey", ca_key, "-CAcreateserial",
            "-days", 1, "-extfile", config, "-extensions", "tls", "-out", cert)
    context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    context.load_cert_chain(cert, server_key)
    context.set_alpn_protocols(["h2"])
    return ca, context


def wait_for(calls, kind):
    deadline = time.monotonic() + 6
    while time.monotonic() < deadline:
        found = [row for path, _, row in calls if path == "/v1/push" and row.get("data", {}).get("type") == kind]
        if found:
            assert len(found) == 1, found
            return found[0]
        time.sleep(0.05)
    raise AssertionError(f"Missing relay push for {kind}: {calls!r}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis-micro")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    args.text_only = True
    apns_calls, http_calls = [], []
    with tempfile.TemporaryDirectory(prefix="vg-push-") as temp:
        fixture(args, Path(temp), apns_calls, http_calls)
    print("APNs TLS HTTP/2, FCM OAuth, relay and push triggers passed on loopback.")


def fixture(args, root, apns_calls, http_calls):
    ca, context = tls(root)
    with (apns(apns_calls, context) as apple, apns(apns_calls) as sandbox,
          http(http_calls) as google, LIVE["provider"]() as provider_port):
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{provider_port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
        apple_key = root / "AuthKey_FIXTURE.p8"
        key(apple_key, "EC", "ec_paramgen_curve:prime256v1")
        fcm_key = root / "fcm.pem"
        account = {"project_id": "fixture-project", "client_email": "fixture@example.test",
                   "private_key": key(fcm_key, "RSA", "rsa_keygen_bits:2048"),
                   "token_uri": google + "/oauth/token"}
        env = {"VIS_APNS_KEY_PATH": str(apple_key), "VIS_APNS_KEY_ID": "FIXTURE", "VIS_APNS_TEAM_ID": "TEAM",
               "VIS_APNS_TOPIC": "test.vis", "VIS_APNS_ENDPOINT": apple + "/production",
               "VIS_APNS_SANDBOX_ENDPOINT": sandbox + "/sandbox", "VIS_FCM_ENDPOINT": google,
               "VIS_CA_CERT": str(ca),
               "VIS_FCM_SERVICE_ACCOUNT": json.dumps(account), "VIS_PUSH_RELAY_URL": google}
        with LIVE["gateway"](args, root / "state", root / "user", extra_env=env) as gw:
            for row in ({"token": "healthy", "platform": "ios"},
                        {"token": "expired", "platform": "ipados"},
                        {"token": "unregistered", "platform": "android"},
                        {"token": "android-live", "platform": "android"},
                        {"grant": "relay-fixture", "platform": "ios", "relay_url": google}):
                receipt = gw.send("/v1/devices", row)["device"]
                assert not {"token", "grant"} & receipt.keys(), receipt
            check = gw.send("/v1/devices/actions/test", {})
            assert sorted((r["status"], r["is_delivered"]) for r in check["results"]) == [
                (200, True), (200, True), (200, True), (404, False), (410, False)], check
            assert check["push"]["apns"]["is_available"] and check["push"]["fcm"]["is_available"], check
            assert sorted(h[":path"] for h, _ in apns_calls) == [
                "/production/3/device/expired", "/production/3/device/healthy", "/sandbox/3/device/healthy"]
            assert len({h["authorization"] for h, _ in apns_calls}) == 1, apns_calls
            for headers, body in apns_calls:
                claims = jwt(headers["authorization"].removeprefix("bearer "), {"alg": "ES256", "kid": "FIXTURE"}, apple_key)
                assert claims["iss"] == "TEAM" and headers["apns-topic"] == "test.vis"
                assert headers["apns-push-type"] == "alert" and body["aps"]["mutable-content"] == 1
            oauth, = [b for p, _, b in http_calls if p == "/oauth/token"]
            assert oauth["grant_type"] == ["urn:ietf:params:oauth:grant-type:jwt-bearer"]
            claims = jwt(oauth["assertion"][0], {"alg": "RS256", "typ": "JWT"}, fcm_key)
            assert claims["aud"] == account["token_uri"] and claims["iss"] == account["client_email"]
            messages = [(h, b["message"]) for p, h, b in http_calls if p == "/v1/projects/fixture-project/messages:send"]
            assert {m["token"] for _, m in messages} == {"android-live", "unregistered"}
            assert all(h["authorization"] == "Bearer fixture-access" and m["data"] == {"type": "test"}
                       for h, m in messages), messages
            devices = gw.send("/v1/devices")["devices"]
            assert len(devices) == 3 and any(d["environment"] == "sandbox" for d in devices), devices
            for token in ("healthy", "android-live"):
                assert gw.send("/v1/devices/" + token, method="DELETE")["is_removed"]
            lease = gw.send("/v1/clients", {"kind": "python-sdk", "name": "push-test"})["client_id"]
            project_dir = root / "project"
            project_dir.mkdir()
            sid = gw.send("/v1/sessions", {"channel": "tui", "root": str(project_dir), "runtime_id": "python"})["id"]
            session = f"/v1/sessions/{sid}"
            opened = gw.send(session + "/views/input", {"title": "Push form", "nodes": [
                {"type": "plaintext", "id": "name", "name": "name", "label": "Name", "is_required": True},
            ]}, lease=lease)
            alert = wait_for(http_calls, "view.open")
            assert alert["data"]["session_id"] == sid and alert["data"]["view_id"] == opened["request_id"], (opened, alert)
            tid = gw.send(session + "/turns", {"request": LIVE["TEXT"], "idempotency_key": "push-turn"})["turn_id"]
            alert = wait_for(http_calls, "turn.end")
            assert alert["data"]["turn_id"] == tid and alert["data"]["status"] == "completed", alert
            assert alert["thread_id"] == sid and alert["collapse_id"] == sid, alert
            for url, headers, body in http_calls:
                if url == "/v1/push":
                    assert headers["authorization"] == "Bearer relay-fixture" and body["is_mutable"] is True


if __name__ == "__main__":
    main()
