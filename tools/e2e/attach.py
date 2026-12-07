#!/usr/bin/env python3
"""Check attach backpressure and disconnect cleanup on a loopback socket."""

import argparse
from contextlib import contextmanager
import http.client
import json
from pathlib import Path
import runpy
import socket
import struct
import tempfile
import time
from urllib.parse import urlparse

SUPPORT = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))


def headers(host):
    return {
        "Authorization": "Bearer " + (host.home / "gateway.token").read_text().strip(),
        "X-Vis-Protocol": "24",
        "X-Vis-Min-Gateway-Protocol": "24",
        "Content-Type": "application/json",
    }


@contextmanager
def connection(host):
    port = urlparse(host.url).port
    assert port != 7890
    conn = http.client.HTTPConnection("127.0.0.1", port, timeout=30)
    try:
        yield conn
    finally:
        conn.close()


def request(conn, auth, method, path, body):
    conn.request(method, path, json.dumps(body).encode(), auth)
    with conn.getresponse() as response:
        status = response.status
        body = response.read()
        return status, json.loads(body) if body else None


def stream_ready(conn, auth):
    conn.connect()
    conn.sock.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 4096)
    conn.request("GET", "/v1/attach", headers=auth)
    response = conn.getresponse()
    assert response.status == 200 and response.getheader("Content-Type") == "text/event-stream"
    data = read_frame(response)
    assert data["type"] == "stream.ready"
    return response, data


def read_frame(response):
    while True:
        line = response.readline()
        assert line, "The stream closed before its next frame."
        if line.startswith(b"data: "):
            return json.loads(line[6:])


def watch(conn, auth, path, sid):
    status, result = request(conn, auth, "POST", path, {"attach": [{"session_id": sid, "attach_id": 1}]})
    assert status == 200 and result["attached"] == [{"session_id": sid, "attach_id": 1}]


def close_probe(host, sid):
    auth = headers(host)
    with connection(host) as slow, connection(host) as ctl:
        response, hello = stream_ready(slow, auth)
        path = "/v1/attach/" + hello["stream_id"]
        watch(ctl, auth, path, sid)
        slow.sock.setsockopt(socket.SOL_SOCKET, socket.SO_LINGER, struct.pack("ii", 1, 0))
        response.close()
        slow.close()
        deadline = time.monotonic() + 20
        while time.monotonic() < deadline:
            status, _ = request(ctl, auth, "POST", path, {})
            if status == 404:
                return
            assert status == 200
            time.sleep(0.05)
    raise AssertionError("A disconnected stream kept its lease.")


def slow_probe(host, sid):
    auth = headers(host)
    with connection(host) as slow, connection(host) as ctl, connection(host) as writer:
        response, hello = stream_ready(slow, auth)
        with response:
            path = "/v1/attach/" + hello["stream_id"]
            watch(ctl, auth, path, sid)
            status = 200
            session = "/v1/sessions/" + sid
            for i in range(1400):
                written, _ = request(writer, auth, "PATCH", session, {"title": f"{i:04d} " + "x" * 32768})
                assert written == 200
                if i % 16 == 0:
                    status, _ = request(ctl, auth, "POST", path, {})
                    if status == 404:
                        break
                    assert status == 200
            assert status == 404, "A stalled stream did not release its lease when its queue filled."


def after_restart(host, sid, prior):
    auth = headers(host)
    with connection(host) as stream, connection(host) as ctl:
        response, hello = stream_ready(stream, auth)
        with response:
            assert hello["epoch"] != prior["epoch"]
            assert request(ctl, auth, "POST", "/v1/attach/" + prior["stream_id"], {})[0] == 404
            path = "/v1/attach/" + hello["stream_id"]
            status, result = request(ctl, auth, "POST", path, {"attach": [{
                "session_id": sid, "attach_id": 1, "after": 0, "epoch": prior["epoch"],
            }]})
            assert status == 200 and result["attached"] == [{"session_id": sid, "attach_id": 1}]
            attached = read_frame(response)
            assert attached["type"] == "session.attached" and attached["reset"] is True


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=SUPPORT["ROOT"] / "target/release/vis-micro")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    args.text_only = True
    # Session creation needs a default route. This test never submits a turn.
    args.config = """providers:
  - id: openai
    base_url: http://127.0.0.1:1/v1
    api_key: unused
    models:
      - name: attach-fixture
"""
    with tempfile.TemporaryDirectory(prefix="vg-attach-") as temporary:
        directory = Path(temporary)
        with SUPPORT["gateway"](args, directory / "state", directory / "user", private=True) as host:
            assert urlparse(host.url).port != 7890
            sid = host.send("/v1/sessions", {"channel": "tui", "root": str(directory), "runtime_id": host.runtime_id})["id"]
            close_probe(host, sid)
            slow_probe(host, sid)
            with connection(host) as conn:
                response, prior = stream_ready(conn, headers(host))
                response.close()
        with SUPPORT["gateway"](args, directory / "state", directory / "user", private=True, reuse=True) as host:
            after_restart(host, sid, prior)
    print("Attach socket disconnect, backpressure and restart passed.")


if __name__ == "__main__":
    main()
