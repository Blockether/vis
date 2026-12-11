#!/usr/bin/env python3
"""Check local package installs and SDK tool calls with released runtimes."""

import argparse
import hashlib
import http.server
import importlib
import json
import os
import runpy
import shutil
import struct
import subprocess
import sys
import tempfile
import threading
from contextlib import contextmanager
from pathlib import Path
from urllib.parse import urlsplit

FIXTURE = Path(__file__).with_name("fixtures") / "extension"
SDK_BASH = Path(__file__).with_name("fixtures") / "sdk-bash"


def digest(root, *, runtime=False):
    """Use the pinned owner DataOutputStream layout for this ASCII fixture."""
    sha = hashlib.sha256()
    names = {path.relative_to(root).as_posix(): path for path in root.rglob("*")}
    names[""] = root
    # DataOutputStream sorts the path strings, not their component lists.
    for relative, path in sorted(names.items()):
        encoded = relative.encode("ascii")
        sha.update(struct.pack(">H", len(encoded)))
        sha.update(encoded)
        regular = path.is_file()
        if runtime:
            mode = str(path.stat().st_mode).encode("ascii")
            sha.update(struct.pack(">H", len(mode)) + mode)
        sha.update(bytes([regular]))
        if not runtime:
            sha.update(bytes([os.access(path, os.X_OK)]))
        sha.update(struct.pack(">Q", path.stat().st_size if regular else 0))
        if regular:
            with path.open("rb") as stream:
                for data in iter(lambda: stream.read(65536), b""):
                    sha.update(data)
    return sha.hexdigest()


def approval_version(runtime, state, env):
    """Pin the test interpreter so the expected approval identity is reproducible."""
    version = runtime["version"]
    if "interpreter" not in runtime:
        return version
    token = runtime["interpreter"]["token"]
    if token == "python":
        path = Path(sys.executable).absolute()
        probe = "import sys; print(f'{sys.version_info.major}.{sys.version_info.minor}-gil-{getattr(sys, \"_is_gil_enabled\", lambda: True)()}'.lower())"
        args = ["-I", "-S", "-c", probe]
    else:
        assert token == "bb", token
        binary = shutil.which("bb")
        assert binary, "Put bb on PATH for the system Babashka extension test."
        path = Path(binary).absolute()
        args = ["--version"]
    output = subprocess.check_output([path, *args], env=env, text=True, timeout=5).strip()
    if token == "bb":
        assert output.startswith("babashka v"), output
        output = output.removeprefix("babashka v")
    config = {"runtime_settings": {token: {"interpreter": str(path)}}}
    (state / "config.yml").write_text(json.dumps(config))
    return f"{version}+{token}-{output}"


def check_sdk(args, fixture, runtime, *, bash=False):
    """Use an SDK fixture in a turn with a loopback provider.

    With bash, the installed package starts jailed Bash processes: one writes in its
    declared grant, and one asks for a path outside its grants and must be refused."""
    live = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
    provider = importlib.import_module("provider")
    request = "Run the SDK extension fixture."
    done = "The SDK extension returned the greeting."
    expect = "Hello, Rust!"
    code = args.sdk_code or """
reply = await greetings.greet('Rust', suffix=['!'])
assert reply == {'text': 'Hello, Rust!', 'length': 12}, reply
print(reply['text'])
"""
    if bash:
        request, done, expect = ("Run the SDK Bash fixture.",
                                 "The SDK extension started Bash.", "SDK Bash passed")
    contract = runtime["session"]["tool"]
    if isinstance(contract, str):
        contract = json.loads((args.runtime / contract).read_text())
    tool = contract["name"]
    source_key = contract["source_parameter"]
    offered = False

    def scripted(messages):
        nonlocal offered
        users = [json.dumps(m.get("content", "")) for m in messages if m.get("role") == "user"]
        if not any(request in text for text in users):
            return None
        if not offered:
            offered = True
            return {"tool_calls": [{
                "index": 0, "id": "sdk-fixture", "type": "function",
                "function": {"name": tool, "arguments": json.dumps({source_key: code})},
            }]}, "tool_calls"
        results = [m.get("content") for m in messages if m.get("role") == "tool"]
        found = expect in json.dumps(results)
        return {"content": done if found else "The SDK fixture did not pass."}, "stop"

    provider.council_script = scripted
    with tempfile.TemporaryDirectory(prefix="vg-sdk-extension-") as temp, provider.provider(council=True) as port:
        args.text_only = True
        args.config = f"""runtime: {runtime['id']}
providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
        root = Path(temp).resolve()
        state, user, project_dir = (root / name for name in ("state", "user", "project"))
        project_dir.mkdir()
        grant = user / "sdk-bash-grant"
        if bash:
            grant.mkdir(parents=True)
            # The fixture names no runtime; it binds to the runtime under test.
            source = root / "fixture"
            shutil.copytree(fixture, source)
            data = json.loads((source / "vis-extension.json").read_text())
            data["implementations"] = {runtime["id"]: data["implementations"].pop("fixture-runtime")}
            (source / "vis-extension.json").write_text(json.dumps(data, indent=2) + "\n")
            fixture = source
            code = f"""
reply = await shell.run({str(grant)!r})
assert 'granted' in reply['text'], reply
assert 'PermissionDenied' in reply['refused'] or 'permission' in reply['refused'], reply
print('SDK Bash passed')
"""
        runtime_id = runtime["id"]
        shutil.copytree(args.runtime, state / "runtimes" / runtime_id / runtime["version"])
        with live["gateway"](args, state, user, reuse=True, extra_env={"VIS_GATEWAY_RESOURCES": str(args.resources)}) as host:
            install = subprocess.run([args.binary, "--runtime", runtime_id, "extension", "install",
                                      str(fixture), "--trust", "--project"], cwd=project_dir,
                                     env=host.env, capture_output=True, text=True, timeout=70)
            assert install.returncode == 0, (install.returncode, install.stderr)
            if args.sdk_empty_artifact:
                # The pinned CLI prints no review line for an empty artifact.
                assert install.stderr == "", install.stderr
                assert install.stdout == (
                    "Installed vis-greeter@1.0.0 (source). Start Vis or reload to load the extension.\n"
                ), install.stdout
                snapshot = project_dir / ".vis/extensions/.runtimes" / runtime_id / "vis-greeter/1.0.0"
                receipt = json.loads((snapshot / "receipt.json").read_text())
                assert receipt == {
                    "name": "vis-greeter", "version": "1.0.0", "source": str(fixture),
                    "repository_url": None, "revision": None, "subdirectory": "",
                }, receipt
            sid = host.send("/v1/sessions", {
                "channel": "tui", "root": str(project_dir), "runtime_id": runtime_id,
            }, timeout=60)["id"]
            global_report = host.send("/v1/extensions/reload", {"scope": "global"})
            assert global_report["loaded"] == 0 and global_report["failed"] == 0, global_report
            assert [row["scope"] for row in global_report["scopes"]] == ["global"], global_report
            report = host.send("/v1/extensions/reload", {"scope": "session", "target_id": sid}, timeout=30)
            assert report["reload_id"] != global_report["reload_id"], report
            if args.sdk_bind_fails:
                assert report["loaded"] == 0 and report["failed"] == 1, report
                assert report["scopes"][-1]["scope"] == "project", report
                assert report["scopes"][-1]["extensions"] == [], report
                print("The package installed, but its SDK binding failed as expected.")
                return
            assert report["loaded"] == 1 and report["failed"] == 0, report
            assert report["scopes"][-1] == {
                "scope": "project", "dirs": [str(project_dir / ".vis" / "extensions")],
                "loaded": 1, "failed": 0, "extensions": [json.loads((fixture / "vis-extension.json").read_text())["name"]],
            }, report
            host.send("/v1/settings", {
                "scope": "session", "target_id": sid, "id": "subagents", "action": "value", "value": False,
            })
            turns = f"/v1/sessions/{sid}/turns"
            tid = host.send(turns, {"request": request, "idempotency_key": "sdk-fixture"}, timeout=60)["turn_id"]
            turn = f"{turns}/{tid}"
            end = host.await_value(turn, lambda v: v["status"] in {"completed", "failed", "cancelled"}, timeout=90)
            trace = host.send(turn + "?include=trace")["trace"]
            assert end["status"] == "completed" and done in json.dumps(end["content"]), (end, trace)
            assert expect in json.dumps(trace), trace
            if bash:
                assert (grant / "written.txt").read_text() == "granted"
    print(done)


@contextmanager
def git_server(root):
    """Serve the temporary bare repository through Git smart HTTP."""
    requests = []

    class Backend(http.server.BaseHTTPRequestHandler):
        def handle_git(self):
            target = urlsplit(self.path)
            if target.path not in ("/tool.git/info/refs", "/tool.git/git-upload-pack"):
                self.send_error(404)
                return
            requests.append((self.command, target.path))
            size = int(self.headers.get("Content-Length", 0))
            process = subprocess.run(["git", "http-backend"], input=self.rfile.read(size),
                env={"PATH": "/usr/bin:/bin", "HOME": str(root), "GIT_PROJECT_ROOT": str(root),
                     "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": "/dev/null",
                     "GIT_HTTP_EXPORT_ALL": "1", "PATH_INFO": target.path,
                     "QUERY_STRING": target.query, "REQUEST_METHOD": self.command,
                     "CONTENT_TYPE": self.headers.get("Content-Type", ""),
                     "CONTENT_LENGTH": str(size), "HTTP_GIT_PROTOCOL": self.headers.get("Git-Protocol", "")},
                capture_output=True, check=True, timeout=20)
            header, body = process.stdout.split(b"\r\n\r\n", 1)
            fields = dict(line.decode("ascii").split(": ", 1) for line in header.split(b"\r\n"))
            self.send_response(int(fields.pop("Status", "200").split()[0]))
            for name, value in fields.items():
                self.send_header(name, value)
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)

        do_GET = do_POST = handle_git

        def log_message(self, *_):
            pass

    with http.server.ThreadingHTTPServer(("127.0.0.1", 0), Backend) as server:
        thread = threading.Thread(target=server.serve_forever)
        thread.start()
        try:
            yield f"http://127.0.0.1:{server.server_port}/tool.git", requests
        finally:
            server.shutdown()
            thread.join()


def check_git(root, worker_test, env, fixture=FIXTURE):
    """Install reviewed commits over two local transports, then restore version 1."""
    repo = root / "git"
    repo.mkdir()
    clean_env = {**env, "GIT_CONFIG_NOSYSTEM": "1", "GIT_CONFIG_GLOBAL": "/dev/null"}

    def git(*args):
        return subprocess.run(["git", "-c", "user.name=Vis Fixture", "-c", "user.email=fixture@example.invalid", *args],
                              cwd=repo, env=clean_env, capture_output=True, text=True, check=True, timeout=20).stdout.strip()

    git("init", "--quiet", "--template=")
    source = repo / "published"
    shutil.copytree(fixture, source)
    manifest = source / "vis-extension.json"
    data = json.loads(manifest.read_text())
    if "fixture-runtime" in data["implementations"]:
        data["implementations"][env["VIS_TEST_EXTENSION_RUNTIME"]] = data["implementations"].pop("fixture-runtime")
    revisions = []
    for version in ("1.0.0", "1.1.0"):
        manifest.write_text(json.dumps({**data, "version": version}))
        git("add", "--", "published")
        git("commit", "--quiet", "-m", version)
        revisions.append(git("rev-parse", "HEAD"))
    bare = root / "tool.git"
    git("clone", "--quiet", "--bare", str(repo), str(bare))
    with git_server(root) as (http, requests):
        subprocess.run([worker_test, "reviewed_git_install", "--ignored"], cwd=root, check=True, timeout=100,
                       env={**env, "VIS_TEST_EXTENSION_GIT_STORE": str(root / "store"),
                            "VIS_TEST_EXTENSION_GIT_FILE": bare.as_uri(), "VIS_TEST_EXTENSION_GIT_HTTP": http,
                            "VIS_TEST_EXTENSION_GIT_NAME": data["name"],
                            "VIS_TEST_EXTENSION_GIT_FIRST": revisions[0], "VIS_TEST_EXTENSION_GIT_SECOND": revisions[1]})
        assert ("GET", "/tool.git/info/refs") in requests, requests
        assert ("POST", "/tool.git/git-upload-pack") in requests, requests
    print("The Git package installed over file and smart HTTP, and restored the first reviewed release.")
    if (source / "extension.py").is_file():
        print("The legacy Git link migrated the exact commit over smart HTTP.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=FIXTURE.parents[3] / os.environ.get("CARGO_TARGET_DIR", "target") / "release/vis")
    parser.add_argument("--runtime", type=Path, required=True, help="Unpacked runtime package.")
    parser.add_argument("--resources", type=Path, required=True, help="Gateway jail resources.")
    parser.add_argument("--worker-test", type=Path, help="The vis-gateway library test executable.")
    parser.add_argument("--sdk-fixture", type=Path, help="Unchanged SDK greeter fixture directory.")
    parser.add_argument("--sdk-bash", action="store_true",
                        help="Check that an installed package starts jailed SDK Bash processes.")
    parser.add_argument("--sdk-code", help="Session block that prints the fixture greeting.")
    parser.add_argument("--sdk-bind-fails", action="store_true",
                        help="Check that the pinned fixture does not bind.")
    parser.add_argument("--sdk-empty-artifact", action="store_true",
                        help="Check the pinned greeter install output and receipt.")
    parser.add_argument("--git-fixture", type=Path, help="Run only the Git proof with this fixture directory.")
    args = parser.parse_args()
    for attr in ("binary", "runtime", "resources"):
        setattr(args, attr, getattr(args, attr).resolve(strict=True))
    worker_test = args.worker_test.resolve(strict=True) if args.worker_test else None
    runtime = json.loads((args.runtime / "vis-runtime.json").read_text())
    if args.sdk_bash:
        check_sdk(args, SDK_BASH, runtime, bash=True)
        return
    if args.sdk_fixture is not None:
        check_sdk(args, args.sdk_fixture.resolve(strict=True), runtime)
        return
    runtime_id, runtime_version = runtime["id"], runtime["version"]
    with tempfile.TemporaryDirectory(prefix="vg-extension-") as temp:
        root = Path(temp).resolve()
        home, state, project_dir, scratch = (root / s for s in ("user", "state", "project", "tmp"))
        for path in (home, state, project_dir, scratch):
            path.mkdir(mode=0o700)
        installed = state / "runtimes" / runtime_id / runtime_version
        shutil.copytree(args.runtime, installed)
        env = {"HOME": str(home), "VIS_HOME": str(state), "PATH": "/usr/bin:/bin",
               "TMPDIR": str(scratch), "VIS_GATEWAY_RESOURCES": str(args.resources)}
        worker_env = {**env, "VIS_TEST_EXTENSION_RUNTIME": runtime_id,
                      "VIS_TEST_EXTENSION_RUNTIME_VERSION": runtime_version}
        if args.git_fixture:
            if not worker_test:
                parser.error("--git-fixture needs --worker-test.")
            check_git(root, worker_test, worker_env, args.git_fixture.resolve(strict=True))
            return
        expected_version = approval_version(runtime, state, env)
        source = project_dir / "fixture"
        shutil.copytree(FIXTURE, source)
        manifest_path = source / "vis-extension.json"
        manifest = json.loads(manifest_path.read_text())
        manifest["implementations"] = {runtime_id: manifest["implementations"].pop("fixture-runtime")}
        manifest["permissions"] = {"executables": {"true": {"reason": "Check host executable review."}}}
        manifest_path.write_text(json.dumps(manifest))

        def run(*command, code=0):
            result = subprocess.run([args.binary, "--runtime", runtime_id, "extension", *command],
                                    cwd=project_dir, env=env, capture_output=True, text=True, timeout=70)
            assert result.returncode == code, (command, result.returncode, result.stderr, result.stdout)
            return result.stderr if code else result.stdout

        name, version = manifest["name"], manifest["version"]
        assert run("list") == f"No packages installed for {runtime_id}.\n"
        assert "pass --trust" in run("install", str(source), code=2)
        assert not (state / "extension-approvals").exists()
        output = run("install", str(source), "--trust", "--project")
        assert f"Installed {name}@{version} (source)." in output, output
        assert run("list") == f"project  {name}  {version}\n"
        package = project_dir / ".vis" / "extensions" / ".runtimes" / runtime_id / name
        snapshot = package / version
        assert os.readlink(package / "current") == version
        assert (snapshot / "prepared.json").is_file()
        receipt, = (state / "extension-approvals").glob("*.json")
        identity = {"runtime_id": runtime_id, "runtime_version": expected_version,
                    "path": str(snapshot), "runtime_digest": digest(installed, runtime=True)}
        data = json.loads(receipt.read_text())
        actual = {k: data[k] for k in identity}
        assert actual == identity, (actual, identity)
        encoded = json.dumps(identity, sort_keys=True, separators=(",", ":")).replace("/", r"\/").encode()
        assert receipt.name == hashlib.sha256(encoded).hexdigest() + ".json", (receipt.name, encoded)
        assert data["snapshot_digest"] == digest(snapshot)
        assert data["trust"] and data["bind_grants"] == "reviewed_code"
        executable, = data["executables"]
        assert executable["reason"] == manifest["permissions"]["executables"]["true"]["reason"]
        assert executable["name"] == "true" and executable["jail"] is True
        assert executable["sha256"] == hashlib.sha256(Path(executable["path"]).read_bytes()).hexdigest()
        assert "Approved host program true:" in output
        def check_worker(*, denied=False):
            if worker_test:
                subprocess.run([worker_test, "released_extension_worker", "--ignored"],
                               cwd=project_dir, check=True, timeout=30, env={
                                   **worker_env,
                                   **({"VIS_TEST_EXTENSION_DENIED": "1"} if denied else {}),
                               })

        check_worker()
        assert "Installed" in run("install", str(source), "--trust", "--project")
        entry = snapshot / manifest["implementations"][runtime_id].split("#", 1)[0]
        entry.write_text("Changed after review.")
        check_worker(denied=True)
        assert "already frozen" in run("install", str(source), "--trust", "--project", code=2)
        assert f"Removed {name}@{version}" in run("remove", name, "--project")
        assert run("list") == f"No packages installed for {runtime_id}.\n"
        assert snapshot.is_dir() and source.is_dir()
        assert receipt.with_suffix(".json.prepared").exists() and not receipt.exists()
        if worker_test:
            check_git(root, worker_test, worker_env)
    print("The released runtime installed, prepared, reviewed and removed the local package.")


if __name__ == "__main__":
    main()
