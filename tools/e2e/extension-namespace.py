"""Call the tools of an extension namespace as `py.<name>` through a real session worker.

`apropos` and `doc` must show the declared docs. A package tool runs only in an active
turn, so a loopback provider gives one scripted tool call. No real model is used.
"""

import argparse
import json
from pathlib import Path
import runpy
import shutil
import subprocess
import tempfile

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
FIXTURE = Path(__file__).with_name("fixtures") / "namespace"

CHECK = r'''
import json
seen = {}
async def check(name, call):
    try:
        value = call()
        seen[name] = (await value) if hasattr(value, "__await__") else value
    except BaseException as error:
        seen[name] = f"FAILED {type(error).__name__}: {error}"
'''
# Discovery needs no turn.
DISCOVER = CHECK + r'''
await check("flat", lambda: "py_shout_text" in globals())
async def shown(call):
    return repr(await call)
await check("apropos", lambda: shown(apropos("py")))
await check("doc", lambda: doc("py.shout_text"))
print(json.dumps(seen))
'''
# The scripted model calls the session tool with this block.
CALL = CHECK + r'''
await check("runs", lambda: gh.runs(repo="fixture/repo", limit=12))
await check("watch", lambda: gh.watch(run="42"))
await check("shout", lambda: py.shout_text("hello"))
await check("shout_mark", lambda: py.shout_text("hi", mark="?"))
await check("count", lambda: py.count_words(text="one two three"))
result = await py.test_result()
seen["result"] = [type(result).__name__, str(result), result.passed, await py.passed_count(result)]
print("NAMESPACE " + json.dumps(seen))
'''
LOOSE = '''from blockether import vis

ext = vis.Extension("gh", description="Grouped callback fixture.", version="1.0.0")

class Gh:
    """Workflow tools."""

    @ext.method()
    async def runs(self, repo: str, limit: int = 10) -> str:
        """List runs for a repository."""
        return f"{repo}:{limit}"

    @ext.method()
    async def watch(self, run: str) -> str:
        """Watch one workflow run."""
        return run

ext.expose(Gh(), name="gh")
'''

REQUEST = "Call the namespace tools."


def scripted(tool):
    def reply(body):
        tail = body["messages"][-1]
        if tail.get("role") == "user" and REQUEST in json.dumps(tail.get("content", "")):
            return ({"tool_calls": [{"index": 0, "id": "namespace-call", "type": "function",
                     "function": {"name": tool[0], "arguments": json.dumps({"code": CALL})}}]},
                    "tool_calls")
        return {"content": "Done."}, "stop"
    return reply


def check(host, args, session_root, tool):
    runtime_id = host.runtime_id
    source = session_root.parent / "fixture"
    shutil.copytree(FIXTURE, source)
    manifest = json.loads((source / "vis-extension.json").read_text())
    manifest["implementations"] = {runtime_id: manifest["implementations"].pop("fixture-runtime")}
    (source / "vis-extension.json").write_text(json.dumps(manifest, indent=2) + "\n")
    install = subprocess.run([str(args.binary), "--runtime", runtime_id, "extension", "install",
                              str(source), "--trust", "--project"], cwd=session_root,
                             env=host.env, capture_output=True, text=True, timeout=120)
    assert install.returncode == 0, (install.returncode, install.stdout, install.stderr)
    loose = session_root / ".vis/extensions/gh.py"
    loose.parent.mkdir(parents=True, exist_ok=True)
    loose.write_text(LOOSE)
    sid = host.send("/v1/sessions", {"root": str(session_root), "runtime_id": runtime_id}, timeout=60)["id"]
    report = host.send("/v1/extensions/reload", {"scope": "session", "target_id": sid}, timeout=60)
    assert report["loaded"] == 2 and report["failed"] == 0, (report, host.send(f"/v1/sessions/{sid}/events-since"))
    reply = host.send(f"/v1/sessions/{sid}/run", {"code": DISCOVER}, timeout=120)
    assert not reply.get("is_error"), reply
    seen = json.loads(reply["result"].strip().splitlines()[-1])
    assert seen["flat"] is False, seen
    assert "tool py.shout_text — Return the text in capital letters." in seen["apropos"], seen["apropos"]
    assert "tool py.count_words — Count the words of a text." in seen["apropos"], seen["apropos"]
    assert seen["doc"].startswith("py.shout_text("), seen["doc"]
    assert "The second line is for doc only." in seen["doc"], seen["doc"]
    rows = host.send("/v1/runtimes")["runtimes"]
    tool[0] = next(row["tool_name"] for row in rows if row["id"] == runtime_id)
    turns = f"/v1/sessions/{sid}/turns"
    tid = host.send(turns, {"request": REQUEST}, timeout=60)["turn_id"]
    end = host.await_value(f"{turns}/{tid}", lambda v: v["status"] in {"completed", "failed", "cancelled"},
                           timeout=120)
    trace = host.send(f"{turns}/{tid}?include=trace")["trace"]
    assert end["status"] == "completed", (end, trace)
    stdout = trace["iterations"][0]["forms"][0].get("stdout", "")
    line = next((row for row in stdout.splitlines() if row.startswith("NAMESPACE ")), None)
    assert line, trace
    called = json.loads(line.removeprefix("NAMESPACE "))
    assert called == {"runs": "fixture/repo:12", "watch": "42", "shout": "HELLO!", "shout_mark": "HI?", "count": 3,
                      "result": ["TestResult", "37 tests passed", 37, 37]}, called
    print(seen["apropos"])
    print(seen["doc"])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis")
    parser.add_argument("--packages", type=Path, help="A runtime store with the session package.")
    parser.add_argument("--resources", type=Path, help="The gateway jail resources.")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    tool = [None]
    with tempfile.TemporaryDirectory(prefix="vg-namespace-") as temp, \
            LIVE["provider"](chat=scripted(tool)) as port:
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
        root = Path(temp).resolve()
        session_root = root / "project"
        session_root.mkdir()
        with LIVE["gateway"](args, root / "state", root / "user") as host:
            check(host, args, session_root, tool)
    print("The namespace tools answered as py.<name>, with their docs.")


if __name__ == "__main__":
    main()
