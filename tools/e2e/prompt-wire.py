"""Compare a native Anthropic turn with the pinned Vis request capture."""

import argparse
from http.server import ThreadingHTTPServer
import json
from pathlib import Path
import runpy
import tempfile
from threading import Thread

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
from provider import MODEL, Script

SOURCE = "Run the prompt wire turn."
GUIDANCE = "Fixture project instructions.\n"
REPLY = "A scripted reply."


class Capture(Script):
    def other(self, path, body):
        if path != "/v1/messages" or body.get("model") != MODEL:
            return self.reply({"error": {"message": "No scripted model"}}, 404)
        self.server.requests.append(body)
        usage = {"input_tokens": 30, "output_tokens": 6}
        return self.events([
            {"type": "message_start", "message": {"id": "msg_script", "type": "message",
             "role": "assistant", "model": MODEL, "content": [], "usage": usage}},
            {"type": "content_block_start", "index": 0, "content_block": {"type": "text", "text": ""}},
            {"type": "content_block_delta", "index": 0, "delta": {"type": "text_delta", "text": REPLY}},
            {"type": "content_block_stop", "index": 0},
            {"type": "message_delta", "delta": {"stop_reason": "end_turn"}, "usage": usage},
            {"type": "message_stop"},
        ])


def compare(actual, reference, project_dir):
    # Compare the complete body. Limit exceptions to the known text differences.
    project = reference["system"][1]["text"].replace("~/project", str(project_dir))
    assert actual["system"][1]["text"] == project
    host = actual["system"][2]["text"]
    assert host.startswith(";; -- TURN-SYSTEM-CONTEXT --\n;; -- EXTENSIONS --\n")
    standing = actual["system"][3]["text"]
    start = "Read-only session snapshot:\n```json\n"
    assert standing.startswith(start) and standing.endswith("\n```")
    facts = json.loads(standing.removeprefix(start).removesuffix("\n```"))
    assert facts["root"] == str(project_dir)
    assert facts["routing"] == {"provider": "anthropic", "model": MODEL}
    for index in (1, 2, 3):
        actual["system"][index]["text"] = reference["system"][index]["text"]
    wrapped = reference["messages"][0]["content"][0]["text"]
    assert wrapped.split(";; -- USER-REQUEST --\n", 1)[1] == SOURCE + "\n"
    user = actual["messages"][0]["content"][0]
    assert user["text"] == SOURCE
    user["text"] = wrapped
    assert actual == reference, "Request shape, common rules, cache marks, or tools changed."


def main():
    root = LIVE["ROOT"]
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=root / "target/release/vis-micro")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    args.packages, args.resources = LIVE["staged_paths"]()
    if args.packages is None or args.resources is None:
        parser.error("Prepare the native runtime with bin/test-env stage.")
    reference = json.loads((root / "tests/providers/vis-anthropic-prompt.json").read_text())
    with tempfile.TemporaryDirectory(prefix="vg-prompt-wire-") as temp, \
            ThreadingHTTPServer(("127.0.0.1", 0), Capture) as server:
        home = Path(temp).resolve()
        project_dir = home / "project"
        project_dir.mkdir()
        (project_dir / "AGENTS.md").write_text(GUIDANCE, encoding="utf-8")
        server.requests = []
        args.config = f"""providers:
  - id: anthropic
    base_url: http://127.0.0.1:{server.server_port}/v1
    api_style: anthropic
    api_key: loopback-fixture
    models:
      - name: {MODEL}
        is_tools_supported: true
"""
        thread = Thread(target=server.serve_forever)
        thread.start()
        try:
            with LIVE["gateway"](args, home / "state", home / "user", private=True) as host:
                host.send("/v1/router", {"provider": "anthropic", "model": MODEL}, method="PATCH")
                session = host.send("/v1/sessions", {"channel": "tui", "root": str(project_dir),
                                                     "runtime_id": host.runtime_id})
                route = f"/v1/sessions/{session['id']}/turns"
                turn = host.send(route, {"request": SOURCE})["turn_id"]
                end = host.await_value(f"{route}/{turn}",
                                       lambda row: row["status"] in {"completed", "failed", "cancelled"})
                assert end["status"] == "completed" and REPLY in str(end["content"]), end
            # The title request has 2 system blocks. The turn request has 4.
            [actual] = [r for r in server.requests if len(r["system"]) == 4]
            compare(actual, reference, project_dir)
        finally:
            server.shutdown()
            thread.join()
    print("The captured Anthropic request matches the common text, block order, cache marks and tools.")


if __name__ == "__main__":
    main()
