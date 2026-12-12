"""Exercise a staged session peer in a real jailed gateway and restart it."""

import argparse
import json
from pathlib import Path
import runpy
import tempfile
import time


GATEWAY = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))["gateway"]
SOURCES = {
    "py3": (
        'persisted = 41; print(persisted)',
        'print(persisted + 1)',
        'assert "session" not in globals(); job = await bash("sleep 90", wait=0)',
        'print(any(row.get("command") == "sleep 90" for row in vis_context["session"]["shells"].values()))',
        "True",
    ),
    "bb": (
        '(def persisted 41) (println persisted)',
        '(println (inc persisted))',
        '(def job (bash "sleep 90" {:wait 0}))',
        '(println (boolean (some #(= "sleep 90" (get % "command")) (vals (get-in vis/context ["session" "shells"])))))',
        "true",
    ),
}


def block(host, sid, source, expected):
    result = host.send(f"/v1/sessions/{sid}/run", {"code": source})
    assert not result["is_error"], result
    lines = result["result"].splitlines()
    if expected is not None:
        assert expected in lines, result
    return lines


def check(args):
    descriptor = next((args.packages / args.runtime).glob("*/vis-runtime.json"))
    manifest = json.loads(descriptor.read_text())
    assert manifest["descriptor_version"] == 3, manifest
    put, get, shell, list_shells, yes = SOURCES[manifest["session"]["tool"]["name"]]
    with tempfile.TemporaryDirectory(prefix="vis-session-peer-") as temp:
        work = Path(temp).resolve()
        state, user = work / "state", work / "user"
        project = work / "project"
        project.mkdir()
        env = {"PATH": args.path, "VIS_ENV_IDLE_TTL_MS": "180000"}
        with GATEWAY(args, state, user, extra_env=env) as host:
            sid = host.send("/v1/sessions", {"channel": "tui", "root": str(project),
                                            "runtime_id": args.runtime})["id"]
            block(host, sid, put, "41")
            block(host, sid, get, "42")
            literal = {
                "py3": """import subprocess
print(subprocess.run(["printf", "%s", "$HOME"], capture_output=True, text=True).stdout)""",
                "bb": '(println (:out (clojure.java.shell/sh "printf" "%s" "$HOME")))',
            }
            block(host, sid, literal[manifest["session"]["tool"]["name"]], "$HOME")
            block(host, sid, shell, None)
            # Shell context includes only tasks that have run for 30 seconds.
            time.sleep(31)
            block(host, sid, list_shells, yes)
            pid = host.process.pid
        with GATEWAY(args, state, user, reuse=True, extra_env=env) as host:
            assert host.process.pid != pid
            block(host, sid, get, "42")
        print(f"{args.runtime}: jailed eval, live globals, shell listing, and restore after restart")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("binary", "packages", "resources"):
        parser.add_argument(key, type=lambda s: Path(s).resolve(strict=True))
    parser.add_argument("runtime")
    parser.add_argument("--path", default="/usr/bin:/bin")
    args = parser.parse_args()
    # No model request is made, but session creation needs a provider.
    args.config = """providers:
  - id: script
    base_url: http://127.0.0.1:9/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
    check(args)
