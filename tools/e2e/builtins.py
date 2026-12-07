"""Call each built-in verb once through a real session worker, without a model."""

import argparse
import json
from pathlib import Path
import runpy
import tempfile

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))

# The block runs in the session worker. Each call must work, not only exist.
CODE = r'''
import json
seen = {}
def check(name, call):
    try:
        seen[name] = call()
    except BaseException as error:
        seen[name] = f"FAILED {type(error).__name__}: {error}"
check("ls", lambda: str(ls()))
check("show", lambda: str(show("note.txt")))
check("edit", lambda: str(edit("note.txt", "alpha", "beta")))
check("grep", lambda: str(grep({"query": "beta"})))
check("grep_named", lambda: str(grep(pattern="beta")))
check("apropos", lambda: repr(apropos("file")))
check("doc", lambda: doc("show"))
check("defs", lambda: str(defs()))
# A top-level shell call gives its result, not a task to wait for.
task = bash("printf built-in")
check("bash", lambda: task.out)
awaited = await bash("printf awaited")
check("bash_await", lambda: awaited.out)
def nested():
    return bash("printf nested").out
check("bash_nested", nested)
behind = bash("sleep 2", background=True)
check("bash_background", lambda: behind.status)
print(json.dumps(seen))
'''


def check(host, workspace):
    (workspace / "note.txt").write_text("alpha\n")
    sid = host.send("/v1/sessions", {"root": str(workspace), "runtime_id": host.runtime_id})["id"]
    reply = host.send(f"/v1/sessions/{sid}/run", {"code": CODE}, timeout=120)
    assert not reply.get("is_error"), reply
    seen = json.loads(reply["result"].strip().splitlines()[-1])
    failed = {name: value for name, value in seen.items() if str(value).startswith("FAILED")}
    assert not failed, failed
    assert "show" in seen["apropos"] and "ls" in seen["apropos"], seen["apropos"]
    assert seen["doc"].startswith("show(") and "Read a file" in seen["doc"], seen["doc"]
    assert "beta" in seen["grep"] and "beta" in seen["grep_named"], seen
    assert seen["bash"] == "built-in", seen
    assert (seen["bash_await"], seen["bash_nested"]) == ("awaited", "nested"), seen
    assert seen["bash_background"] == "running", seen
    assert (workspace / "note.txt").read_text() == "beta\n"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis-micro")
    parser.add_argument("--packages", type=Path, help="A runtime store with the session package.")
    parser.add_argument("--resources", type=Path, help="The gateway jail resources.")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    with tempfile.TemporaryDirectory(prefix="vg-builtins-") as temp, LIVE["provider"]() as port:
        # A session needs a provider. The block itself makes no model call.
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
"""
        root = Path(temp).resolve()
        workspace = root / "workspace"
        workspace.mkdir()
        with LIVE["gateway"](args, root / "state", root / "user") as host:
            check(host, workspace)
    print("Each built-in verb answered through the session worker.")


if __name__ == "__main__":
    main()
