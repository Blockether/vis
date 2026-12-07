"""Prove that a restarted gateway sends the exact saved Messages prefix."""
import argparse
from contextlib import closing
from http.server import ThreadingHTTPServer
from pathlib import Path
import runpy
import sqlite3
import sys
import tempfile
from threading import Thread
import time

sys.dont_write_bytecode = True
helpers = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
gateway = helpers["gateway"]
TOOL = helpers["TOOL"]
from provider import MODEL, Script


class Capture(Script):
    def other(self, path, body):
        if path == "/v1/messages":
            self.server.requests.append(body)
        return super().other(path, body)


def turn(host, sid, request):
    route = f"/v1/sessions/{sid}/turns"
    tid = host.send(route, {"request": request}, timeout=75)["turn_id"]
    result = host.await_value(f"{route}/{tid}", lambda row: row["status"] in {"completed", "failed", "cancelled", "suspended"})
    assert result["status"] == "completed", result


def check(args):
    with tempfile.TemporaryDirectory(prefix="vg-prompt-cache-") as temp, \
            ThreadingHTTPServer(("127.0.0.1", 0), Capture) as server:
        thread = Thread(target=server.serve_forever)
        server.requests = []
        thread.start()
        try:
            workspace = Path(temp) / "workspace"
            workspace.mkdir()
            state = Path(temp) / "state"
            user = Path(temp) / "user"
            launch = {"reuse": True}
            provider = "anthropic" if args.threads else "anthropic-coding-plan"
            api_key = "scripted-provider-key" if args.threads else "sk-ant-oat-fixture"
            args.config = f"""providers:
  - id: {provider}
    base_url: http://127.0.0.1:{server.server_port}/v1
    api_key: {api_key}
    models:
      - name: {MODEL}
        is_tool_calls_supported: true
"""
            with gateway(args, state, user, **launch) as host:
                host.send("/v1/router", {"provider": provider, "model": MODEL}, method="PATCH")
                sid = host.send("/v1/sessions", {"channel": "tui", "root": str(workspace), "runtime_id": host.runtime_id}, timeout=75)["id"]
                first_request = "First thread request." if args.threads else "The first request."
                turn(host, sid, first_request)
                if not args.threads:
                    await_checkpoint(state, sid)
            if args.threads:
                check_threads(args, state, user, launch, provider, sid, server.requests)
                return
            assert len(server.requests) == 1, len(server.requests)
            first = server.requests[0]
            with gateway(args, state, user, **launch) as host:
                host.send("/v1/router", {"provider": provider, "model": MODEL}, method="PATCH")
                turn(host, sid, "The second request. " + TOOL)
            assert len(server.requests) == 3, len(server.requests)
            # Compare before tool startup can change the runtime prompt.
            second = server.requests[1]
            assert "tool_result" in str(server.requests[2]["messages"][-1])
            assert first["system"] == second["system"], "The system prefix changed."
            assert first["messages"] == second["messages"][:len(first["messages"])], "The saved prefix or its cache marks changed."
            assert any(isinstance(block, dict) and block.get("cache_control", {}).get("ttl") == "1h"
                       for message in first["messages"] for block in message["content"])
            assert second["messages"][len(first["messages"])]["role"] == "assistant"
            assert "The second request." in str(second["messages"][-1])
            print("Two completed turns across a restart: exact Messages prefix and cache marks match.")
        finally:
            server.shutdown()
            thread.join()


def await_checkpoint(state, sid):
    # The driver saves the prefix after it makes the completed turn visible.
    deadline = time.monotonic() + 10
    with closing(sqlite3.connect(f"file:{state / 'vis.mdb/store.db'}?mode=ro", uri=True)) as db:
        while time.monotonic() < deadline:
            saved = db.execute(
                "SELECT max(length(prompt_cache_state)) FROM session_state WHERE session_soul_id=?", (sid,),
            ).fetchone()
            if saved[0] and saved[0] > 5:
                return
            time.sleep(0.06)
    raise AssertionError("The first turn did not save a prefix.")


def check_threads(args, state, user, launch, provider, sid, requests):
    assert len(requests) == 1, len(requests)
    assert requests[0]["thread"] == {"type": "create"}
    cursor = (state / "provider-threads" / sid).read_text()
    assert "msg_script" in cursor
    assert "scripted-provider-key" not in cursor
    assert "First thread request." not in cursor
    with gateway(args, state, user, **launch) as host:
        host.send("/v1/router", {"provider": provider, "model": MODEL}, method="PATCH")
        turn(host, sid, "Next thread request.")
    assert len(requests) == 2, len(requests)
    continued = requests[1]
    assert continued["thread"] == {"type": "continue", "previous_message_id": "msg_script"}
    assert len(continued["messages"]) == 1
    assert continued["messages"][0]["role"] == "user"
    assert "Next thread request." in str(continued["messages"])
    assert "First thread request." not in str(continued["messages"])
    assert "system" not in continued and "tools" not in continued
    print("Two completed turns in distinct gateway processes: only the new user suffix was sent.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    for flag in ("binary", "packages", "resources"):
        parser.add_argument("--" + flag, type=Path, required=True)
    parser.add_argument("--threads", action="store_true", help="Check a saved Messages Threads cursor.")
    args = parser.parse_args()
    for key in ("binary", "packages", "resources"):
        setattr(args, key, getattr(args, key).resolve(strict=True))
    check(args)
