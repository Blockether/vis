"""Check approved provider callbacks through public routes and a local model."""
import argparse
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from pathlib import Path
import runpy
import shutil
import subprocess
import tempfile
from threading import Thread
from time import sleep


HERE = Path(__file__).resolve().parent
PROVIDER = "fixture-provider"
MODEL = "scoped-model"
ANSWER = "The project provider sent this answer."
DYNAMIC = ["Open https://sign-in.fixture.invalid/device in your browser."]


class Model(BaseHTTPRequestHandler):
    def log_message(self, *_):
        pass

    def do_POST(self):
        request = json.loads(self.rfile.read(int(self.headers["content-length"])))
        if self.path != "/v1/chat/completions" or request["model"] != MODEL or self.headers.get("authorization") != "Bearer neutral-local-token":
            self.send_error(401, "The project credential was not used.")
            return
        self.server.arrived += 1
        events = [
            {"model": MODEL, "choices": [{"index": 0, "delta": {"content": ANSWER}, "finish_reason": "stop"}]},
            {"choices": [], "usage": {"prompt_tokens": 30, "completion_tokens": 7}},
        ]
        body = "".join("data: " + json.dumps(event) + "\n\n" for event in events) + "data: [DONE]\n\n"
        data = body.encode()
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)


def contains(fleet):
    return any(row["id"] == PROVIDER for row in fleet["providers"])


def check(args, server, temp):
    runtime = json.loads((args.runtime / "vis-runtime.json").read_text())
    base = f"http://127.0.0.1:{server.server_port}/v1"
    args.text_only = True
    args.config = f"""providers:
  - id: script
    base_url: {base}
    api_style: openai-compatible-chat
    api_key: fixture-unused-machine-key
    models:
      - name: script-chat
"""
    root = Path(temp).resolve()
    state, user, project_dir, other = (root / s for s in ("state", "user", "project", "other"))
    project_dir.mkdir()
    config = project_dir / "vis.yml"
    config.write_text("toggles:\n  fixture_provider_project_rate: true\n")
    other.mkdir()
    shutil.copytree(args.runtime, state / "runtimes" / runtime["id"] / runtime["version"])
    fixture = root / PROVIDER
    shutil.copytree(HERE / "fixtures" / "project-provider", fixture)
    manifest = fixture / "vis-extension.json"
    declaration = json.loads(manifest.read_text().replace("__LOOPBACK__", base))
    declaration["implementations"] = {runtime["id"]: "extension.py"}
    manifest.write_text(json.dumps(declaration))
    source = fixture / "extension.py"
    source.write_text(source.read_text().replace("__LOOPBACK__", base))
    live = runpy.run_path(str(HERE / "live-providers.py"))
    options = dict(reuse=True, extra_env={"VIS_GATEWAY_RESOURCES": str(args.resources)})
    with live["gateway"](args, state, user, **options) as host:
        install = subprocess.run([args.binary, "--runtime", runtime["id"], "extension", "install",
            str(fixture), "--trust", "--project"], cwd=project_dir, env=host.env,
            capture_output=True, text=True, timeout=90)
        assert install.returncode == 0, install.stderr

        def session(root):
            return host.send("/v1/sessions", {"channel": "tui", "root": str(root), "runtime_id": runtime["id"]}, timeout=90)["id"]

        sid, outside = session(project_dir), session(other)
        context = f"?context_session_id={sid}"
        prefix = f"/v1/providers/{PROVIDER}"
        assert not contains(host.send("/v1/router"))
        assert not contains(host.send(f"/v1/router?context_session_id={outside}", timeout=90))
        assert contains(host.send("/v1/router" + context, timeout=90))
        assert host.send(prefix + "/models" + context)["models"] == [MODEL]
        report = host.send(prefix + "/limits" + context)["report"]
        assert report["static"].get("rpm") == 11, report
        assert not host.send(prefix + "/status" + context)["status"]["is_authenticated"]

        def sign_in(join=False):
            flow = host.send(prefix + "/auth/start" + context, {}, timeout=20)
            expected = [] if join else ["Sign in to the test provider."]
            assert flow["kind"] == "device" and flow["instructions"] == expected, flow
            return {"flow_id": flow["flow_id"]}

        def await_sign_in(flow):
            # A follow-up cannot change the approved worker by changing the context.
            pending_print = False
            for _ in range(100):
                poll = host.send(prefix + "/auth/poll?context_session_id=" + outside, flow)
                if poll["status"] != "pending":
                    break
                pending_print |= poll.get("instructions") == DYNAMIC
                sleep(0.025)
            assert poll["status"] == "ok" and poll["instructions"] == DYNAMIC, poll
            assert pending_print, "The instructions did not arrive during sign-in."

        await_sign_in(sign_in())
        assert host.send(prefix + "/status" + context)["status"]["is_authenticated"]
        assert not contains(host.send(f"/v1/router?context_session_id={outside}"))
        pin = host.send(f"/v1/sessions/{sid}/model", {"provider": PROVIDER, "model": MODEL}, method="PATCH")
        assert pin["model"] == {"provider": PROVIDER, "model": MODEL}
        turns = f"/v1/sessions/{sid}/turns"
        tid = host.send(turns, {"request": "Answer with the project fixture."}, timeout=90)["turn_id"]
        end = host.await_value(f"{turns}/{tid}", lambda row: row["status"] in {"completed", "failed", "cancelled"}, timeout=90)
        assert end["status"] == "completed" and ANSWER in json.dumps(end), end
        assert server.arrived == 1
        assert host.send(prefix + "/logout" + context, {})["status"] == "logged-out"
        assert not host.send(prefix + "/status" + context)["status"]["is_authenticated"]
        tid = host.send(turns, {"request": "Sign in on first use."}, timeout=90)["turn_id"]
        end = host.await_value(f"{turns}/{tid}", lambda row: row["status"] in {"completed", "failed", "cancelled"}, timeout=90)
        assert end["status"] == "completed" and ANSWER in json.dumps(end), end
        assert server.arrived == 2
        assert host.send(prefix + "/status" + context)["status"]["is_authenticated"]
        assert host.send(prefix + "/logout" + context, {})["status"] == "logged-out"
        tid = host.send(turns, {"request": "Join sign-in on this turn."}, timeout=90)["turn_id"]
        sleep(0.20)
        await_sign_in(sign_in(join=True))
        end = host.await_value(f"{turns}/{tid}", lambda row: row["status"] in {"completed", "failed", "cancelled"}, timeout=90)
        assert end["status"] == "completed" and ANSWER in json.dumps(end), end
        assert server.arrived == 3
        assert host.send(prefix + "/limits" + context)["report"]["static"]["rpm"] == 14
        config.write_text("toggles:\n  fixture_provider_project_rate: false\n")
        assert host.send(prefix + "/limits" + context)["report"]["static"]["rpm"] == 13
        assert host.send(prefix + "/logout" + context, {})["status"] == "logged-out"
        old = sign_in()
        host.send("/v1/extensions/reload", {"scope": "session", "target_id": sid}, timeout=90)
        try:
            host.send(prefix + "/auth/poll" + context, old)
        except RuntimeError as err:
            assert "HTTP 404" in str(err), err
        else:
            raise AssertionError("A replaced worker could finish the old authorization flow.")
        assert not host.send(prefix + "/status" + context, timeout=90)["status"]["is_authenticated"]
    print("The approved project worker served fleet, sign-in, limits and a model turn; reload revoked its old flow.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("binary", "resources", "runtime"):
        parser.add_argument(f"--{key}", type=Path, required=True)
    args = parser.parse_args()
    for key, path in vars(args).items():
        setattr(args, key, path.resolve(strict=True))
    with tempfile.TemporaryDirectory(prefix="vg-project-provider-") as temp, ThreadingHTTPServer(("127.0.0.1", 0), Model) as server:
        server.arrived = 0
        thread = Thread(target=server.serve_forever)
        thread.start()
        try:
            check(args, server, temp)
        finally:
            server.shutdown()
            thread.join()


if __name__ == "__main__":
    main()
