"""Check CLI grants with the release jail and a test package."""

import argparse
import json
from http.server import BaseHTTPRequestHandler, HTTPServer
from pathlib import Path
import subprocess
import tempfile
from threading import Thread


SCRIPT = r'''#!/bin/sh
[ "$1" = cli ] && [ "$2" = 'two words' ] && [ "$3" = --example ] || exit 4
printf 'env=%s\n' "${EXAMPLE_MODE-unset}"
printf 'blocked=%s\n' "${EXAMPLE_TOKEN-unset}"
if IFS= read -r line; then printf 'stdin=%s\n' "$line"; else echo stdin=closed; fi
if [ -r proof.txt ]; then echo cwd=workspace; else echo cwd=scratch; fi
if [ -n "$VIS_CLI_SHARED_CACHE" ]; then
    printf 'shared\n' > "$VIS_CLI_SHARED_CACHE/result.txt" || exit 5
fi
if [ -r proof.txt ]; then
    ( printf 'new\n' > changed.txt ) 2>/dev/null && exit 6
fi
printf 'stderr proof\n' >&2
exit 7
'''


class Loopback(BaseHTTPRequestHandler):
    def do_GET(self):
        self.send_response(200)
        self.end_headers()
        self.wfile.write(b"local network proof\n")

    def log_message(self, *_):
        pass


def check_network(desc, package, run):
    with HTTPServer(("127.0.0.1", 0), Loopback) as server:
        listener = Thread(target=server.serve_forever)
        listener.start()
        try:
            entry = r'''#!/bin/sh
exec /usr/bin/curl -fSs --noproxy '*' --max-time 2 "$2"
'''
            url = f"http://127.0.0.1:{server.server_port}/"
            for version, mode in [("2.0.0", "direct"), ("3.0.0", "proxy")]:
                revision = package.with_name(version)
                revision.mkdir(mode=0o700)
                desc["version"] = version
                desc["cli"]["grants"] = {"network": mode}
                (revision / "vis-runtime.json").write_text(json.dumps(desc))
                (revision / "entry").write_text(entry)
                (revision / "entry").chmod(0o700)
                result = run("example", url, code=7)
                assert not result.stdout
                review = json.loads(run("--review", "example").stdout)
                run("--approve", "example", review["digest"])
                if mode == "direct":
                    assert run("example", url).stdout == "local network proof\n"
                else:
                    assert "requires a proxy" in run("example", url, code=2).stderr
        finally:
            server.shutdown()
            listener.join()


def check_writable_cwd(desc, package, state, work, run):
    revision = package.with_name("1.1.0")
    revision.mkdir(mode=0o700)
    desc["version"] = revision.name
    desc["cli"]["grants"] = {"cwd": "read_write"}
    (revision / "vis-runtime.json").write_text(json.dumps(desc))
    entry = revision / "entry"
    entry.write_text("#!/bin/sh\nprintf 'write proof\\n' > changed.txt\n")
    entry.chmod(0o700)
    run("example")
    assert not (work / "changed.txt").exists()
    review = json.loads(run("--review", "example").stdout)
    run("--approve", "example", review["digest"])
    assert "outside the Vis home directory" in run("example", code=2, cwd=state).stderr
    run("example")
    assert (work / "changed.txt").read_text() == "write proof\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("binary", type=lambda s: Path(s).resolve(strict=True))
    parser.add_argument("resources", type=lambda s: Path(s).resolve(strict=True))
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="vis-cli-grants-", dir="/tmp") as temp:
        root = Path(temp).resolve()
        home, state, work, scratch = (root / part for part in ("home", "state", "work", "tmp"))
        for path in (home, state, work, scratch):
            path.mkdir(mode=0o700)
        package = state / "runtimes/example/1.0.0"
        package.mkdir(parents=True, mode=0o700)
        desc = {
            "descriptor_version": 1, "id": "example", "version": "1.0.0",
            "display_name": "Example", "language": "example", "protocol_version": 1,
            "roles": ["extension"],
            "commands": {"package": ["entry"], "extension": ["entry"]},
            "cli": {"operation": "cli", "help": "Run a fixture.", "grants": {
                "stdin": True, "cwd": "read", "env": ["EXAMPLE_MODE", "EXAMPLE_TOKEN"],
                "network": "none", "shared_dirs": ["cache"],
            }},
        }
        (package / "vis-runtime.json").write_text(json.dumps(desc))
        entry = package / "entry"
        entry.write_text(SCRIPT)
        entry.chmod(0o700)
        (work / "proof.txt").write_text("readable in the workspace")
        env = {"HOME": str(home), "VIS_HOME": str(state), "TMPDIR": str(scratch),
               "PATH": "/usr/bin:/bin", "VIS_GATEWAY_RESOURCES": str(args.resources),
               "EXAMPLE_MODE": "approved", "EXAMPLE_TOKEN": "fixture-not-a-token"}

        def run(*tokens, code=0, cwd=work):
            result = subprocess.run([args.binary, "runtime", *tokens], cwd=cwd,
                                    env=env, input="input proof\n", capture_output=True,
                                    text=True, timeout=30)
            assert result.returncode == code, (result.returncode, result.stdout, result.stderr)
            return result

        request = ("example", "two words", "--example")
        initial = json.loads(run("--review", "example").stdout)
        assert not initial["approved"]
        result = run(*request, code=7)
        assert result.stdout.splitlines() == ["env=unset", "blocked=unset", "stdin=closed", "cwd=scratch"]
        assert result.stderr == "stderr proof\n", result.stderr
        run("--approve", "example", initial["digest"])
        assert json.loads(run("--review", "example").stdout)["approved"]
        result = run(*request, code=7)
        assert result.stdout.splitlines() == ["env=approved", "blocked=unset", "stdin=input proof", "cwd=workspace"]
        assert result.stderr == "stderr proof\n", result.stderr
        shared = state / "runtime-cli-data/example/cache/result.txt"
        assert shared.read_text() == "shared\n"
        assert not (work / "changed.txt").exists()
        entry.write_text(SCRIPT + "\n# Change after approval.\n")
        result = subprocess.run([args.binary, "runtime", *request], cwd=work, env=env,
                                input="input proof\n", capture_output=True, text=True, timeout=30)
        assert result.returncode != 0 and not result.stdout, result
        assert "reviewed runtime package has changed" in result.stderr, result.stderr
        print("CLI grants: raw args, separate streams, status, stdin, read-only cwd, environment, shared directory and digest passed.")
        check_writable_cwd(desc, package, state, work, run)
        print("CLI writable cwd: denied before approval, granted to the workspace, denied to Vis home.")
        check_network(desc, package, run)
        print("CLI network: closed by default, direct after approval, proxy refused when absent.")


if __name__ == "__main__":
    main()
