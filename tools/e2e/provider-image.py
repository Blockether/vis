"""Save a complete provider image and read it from a restarted gateway."""
import argparse
import base64
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from pathlib import Path
import runpy
import shutil
import sys
import tempfile
from threading import Thread
from urllib.error import HTTPError
from urllib.request import ProxyHandler, Request, build_opener

sys.dont_write_bytecode = True
gateway = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))["gateway"]
PNG = "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+aBr8AAAAASUVORK5CYII="
MODEL = "script-chat"


class Provider(BaseHTTPRequestHandler):
    def log_message(self, *_):
        pass

    def reply(self, body, media):
        self.send_response(200)
        self.send_header("Content-Type", media)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_GET(self):
        if self.path != "/v1/models":
            self.send_error(404)
            return
        self.reply(json.dumps({"data": [{"id": MODEL}]}).encode(), "application/json")

    def do_POST(self):
        if self.path != "/v1/responses":
            self.send_error(404)
            return
        req = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        assert req["model"] == MODEL, req["model"]
        self.server.calls += 1
        image = {"type": "image_generation_call", "id": "ig_fixture", "result": PNG}
        reply = {"id": "resp_fixture", "status": "completed", "model": MODEL, "output": [image],
                 "usage": {"input_tokens": 9, "output_tokens": 2}}
        if req.get("stream"):
            self.reply(("data: " + json.dumps({"type": "response.completed", "response": reply}) + "\n\n").encode(), "text/event-stream")
        else:
            self.reply(json.dumps(reply).encode(), "application/json")


def check(args):
    with tempfile.TemporaryDirectory(prefix="vg-provider-image-") as temp, \
            ThreadingHTTPServer(("127.0.0.1", 0), Provider) as provider:
        thread = Thread(target=provider.serve_forever)
        provider.calls = 0
        thread.start()
        try:
            root = Path(temp).resolve()
            state, user = root / "state", root / "user"
            project_dir = root / "project"
            project_dir.mkdir()
            runtime = json.loads((args.runtime / "vis-runtime.json").read_text())
            shutil.copytree(args.runtime, state / "runtimes" / runtime["id"] / runtime["version"], symlinks=True)
            launch = {"reuse": True, "extra_env": {"VIS_GATEWAY_RESOURCES": str(args.resources)}}
            args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{provider.server_port}/v1
    api_key: fixture-image-key
    api_style: openai-compatible-responses
    models:
      - name: {MODEL}
        is_tools_supported: true
"""
            def session(host):
                return host.send("/v1/sessions", {"channel": "tui", "root": str(project_dir), "runtime_id": runtime["id"]}, timeout=90)["id"]

            with gateway(args, state, user, **launch) as host:
                host.send("/v1/router", {"provider": "script", "model": MODEL}, method="PATCH")
                sid = session(host)
                path = f"/v1/sessions/{sid}/turns"
                tid = host.send(path, {"request": "Give me the fixture image."}, timeout=90)["turn_id"]
                end = host.await_value(f"{path}/{tid}", lambda row: row["status"] in {"completed", "failed"}, timeout=90)
                assert end["status"] == "completed" and "Image attached." in json.dumps(end), end
            with gateway(args, state, user, **launch) as host:
                rows = host.send(f"/v1/sessions/{sid}/artifacts")["artifacts"]
                entry, = rows
                assert entry["turn_id"] == tid and entry["media_type"] == "image/png", entry
                assert entry["audience"] == "user" and entry["size"] == len(base64.b64decode(PNG)), entry
                assert "base64" not in entry
                endpoint = f"iterations/{entry['iteration_id']}/attachments/{entry['index']}"
                token = (state / "gateway.token").read_text().strip()
                client = build_opener(ProxyHandler({}))

                def fetch(owner):
                    request = Request(f"{host.url}/v1/sessions/{owner}/{endpoint}", headers={
                        "authorization": f"Bearer {token}", "x-vis-protocol": "25",
                    })
                    return client.open(request, timeout=5)

                with fetch(sid) as response:
                    assert response.headers.get_content_type() == "image/png"
                    assert response.read() == base64.b64decode(PNG)
                try:
                    with fetch(session(host)):
                        raise AssertionError("Another session could read the artifact.")
                except HTTPError as err:
                    assert err.code == 404, err
            assert provider.calls == 1, provider.calls
            print("A single model turn saved one image. After restart only its session could read the exact bytes.")
        finally:
            provider.shutdown()
            thread.join()


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    for flag in ("binary", "runtime", "resources"):
        parser.add_argument("--" + flag, type=Path, required=True)
    args = parser.parse_args()
    for key, path in vars(args).items():
        setattr(args, key, path.resolve(strict=True))
    args.text_only = True
    check(args)
