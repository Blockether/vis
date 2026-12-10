"""Call each built-in verb once through a real session worker, without a model."""

import argparse
import json
from pathlib import Path
import runpy
import tempfile
import time

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))

# The block runs in the session worker. Each call must work, not only exist.
CODE = r'''
import json
seen = {}
async def check(name, call):
    try:
        seen[name] = await call()
    except BaseException as error:
        seen[name] = f"FAILED {type(error).__name__}: {error}"
async def text(call):
    return str(await call)
await check("ls", lambda: text(ls()))
await check("show", lambda: text(show("note.txt")))
await check("edit", lambda: text(edit("note.txt", "alpha", "beta")))
await check("grep", lambda: text(grep({"query": "beta"})))
await check("grep_named", lambda: text(grep(pattern="beta")))
await check("apropos", lambda: text(apropos("file")))
await check("doc", lambda: doc("show"))
async def local_defs():
    return str(defs())
await check("defs", local_defs)
await check("skill", lambda: text(apropos("e2e-review")))
await check("skill_doc", lambda: doc("e2e-review"))
await check("guide", lambda: text(apropos("network access")))
await check("guide_doc", lambda: doc("jail"))
# A foreground shell call gives its result when awaited.
awaited = await bash("printf awaited")
seen["bash_await"] = awaited.out
async def nested():
    return (await bash("printf nested")).out
await check("bash_nested", nested)
behind = await bash("sleep 2", background=True)
seen["bash_background"] = behind.status
print(json.dumps(seen))
'''


def check(host, project_dir, manual):
    (project_dir / "note.txt").write_text("alpha\n")
    skill = project_dir / ".agents/skills/e2e-review/SKILL.md"
    skill.parent.mkdir(parents=True)
    skill.write_text("---\ndescription: Review a change before a merge.\n---\n# Review\n\nRead the diff.\n")
    sid = host.send("/v1/sessions", {"root": str(project_dir), "runtime_id": host.runtime_id})["id"]
    reply = host.send(f"/v1/sessions/{sid}/run", {"code": CODE}, timeout=120)
    assert not reply.get("is_error"), reply
    seen = json.loads(reply["result"].strip().splitlines()[-1])
    failed = {name: value for name, value in seen.items() if str(value).startswith("FAILED")}
    assert not failed, failed
    assert "show" in seen["apropos"] and "ls" in seen["apropos"], seen["apropos"]
    assert seen["doc"].startswith("show(") and "Read a file" in seen["doc"], seen["doc"]
    assert "beta" in seen["grep"] and "beta" in seen["grep_named"], seen
    assert (seen["bash_await"], seen["bash_nested"]) == ("awaited", "nested"), seen
    assert seen["bash_background"] == "running", seen
    assert (project_dir / "note.txt").read_text() == "beta\n"
    assert "skill e2e-review" in seen["skill"] and "Review a change" in seen["skill"], seen["skill"]
    assert seen["skill_doc"].startswith("skill e2e-review (") and "Read the diff." in seen["skill_doc"], seen
    if manual:
        assert "guide jail" in seen["guide"], seen["guide"]
        assert seen["guide_doc"].startswith("# "), seen["guide_doc"]


# Every bound tool returns an awaitable. Independent calls run at the same time,
# and a call that the block never awaits fails the block with its line.
ASYNC_BLOCKS = [
    r"""import json, time
start = time.monotonic()
done = await gather(bash("sleep 1"), bash("sleep 1"), bash("sleep 1"), show("note.txt"), grep({"query": "beta"}))
print(json.dumps({"seconds": time.monotonic() - start, "count": len(done)}))""",
    'kept = show("note.txt")\nprint("ran")',
    r"""import json
page = await grep({"query": "hit", "limit": 2})
following = await anext(page, None)
print(json.dumps({"defs": str(defs()), "next": str(following)}))""",
]


def check_async(host, project_dir):
    for index in range(6):
        (project_dir / f"page{index}.txt").write_text("hit\n")
    sid = host.send("/v1/sessions", {"root": str(project_dir), "runtime_id": host.runtime_id})["id"]

    def run(code):
        return host.send(f"/v1/sessions/{sid}/run", {"code": code}, timeout=120)

    reply = run(ASYNC_BLOCKS[0])
    assert not reply.get("is_error"), reply
    seen = json.loads(reply["result"].strip().splitlines()[-1])
    # Three one-second shells in one gather take about one second, not three.
    assert seen["count"] == 5 and seen["seconds"] < 2.0, seen
    reply = run(ASYNC_BLOCKS[1])
    assert reply.get("is_error"), reply
    assert "show(...) at line 1 was not awaited; write await show(...)" in reply["result"], reply
    reply = run(ASYNC_BLOCKS[2])
    assert not reply.get("is_error"), reply
    seen = json.loads(reply["result"].strip().splitlines()[-1])
    # The failed block leaves no pending call behind.
    assert "kept" not in seen["defs"] and "_RpcTask" not in seen["defs"], seen["defs"]
    assert "hit" in seen["next"], seen
    print("Bound calls ran concurrently, and a missing await failed its block.")


# The worker binds each allowed root as a Path: by its alias, or by its folder name.
ROOTS = r'''
import json
print(json.dumps({"reference": str(reference_path), "datasets": str(datasets_path),
                  "project": str(project_root_path),
                  "book": str(await show(str(reference_path / "book.txt")))}))
'''


def check_roots(host, project_dir, reference, datasets):
    sid = host.send("/v1/sessions", {"root": str(project_dir), "runtime_id": host.runtime_id})["id"]
    reply = host.send(f"/v1/sessions/{sid}/run", {"code": ROOTS}, timeout=120)
    assert not reply.get("is_error"), reply
    seen = json.loads(reply["result"].strip().splitlines()[-1])
    assert seen["reference"] == str(reference), seen
    assert seen["datasets"] == str(datasets), seen
    assert seen["project"] == str(project_dir), seen
    assert "a reference book" in seen["book"], seen


def roots_config(root):
    """Two roots: one with a root_alias for the default runtime, one named by its folder."""
    distribution = LIVE["ROOT"] / "contract/engine/resources/META-INF/vis/distribution.json"
    runtime = json.loads(distribution.read_text())["runtime"]
    reference, datasets = root / "shelf", root / "datasets"
    for path in (reference, datasets):
        path.mkdir()
    (reference / "book.txt").write_text("a reference book\n")
    config = f"""filesystem:
  roots:
    - id: reference
      path: {reference}
      access: read-only
      runtime_settings:
        {runtime}:
          root_alias: reference_path
    - id: datasets
      path: {datasets}
jail:
  filesystem:
    allow: [reference, datasets]
"""
    return config, reference, datasets


# The model takes this long for its first reply. The worker starts in that time.
MODEL_SECONDS = 2
FIRST_CALL = "first tool call"


def slow_model(tool):
    def reply(body):
        tail = body["messages"][-1]
        if tail.get("role") == "user" and FIRST_CALL in json.dumps(tail.get("content", "")):
            time.sleep(MODEL_SECONDS)
            return ({"tool_calls": [{"index": 0, "id": "first-call", "type": "function",
                     "function": {"name": tool[0], "arguments": json.dumps({"code": "print('warm')"})}}]},
                    "tool_calls")
        return {"content": "Done."}, "stop"
    return reply


def check_first_call(host, project_dir, tool):
    """The first tool call of a session does not wait for the worker start."""
    rows = host.send("/v1/runtimes")["runtimes"]
    tool[0] = next(row["tool_name"] for row in rows if row["id"] == host.runtime_id)
    sid = host.send("/v1/sessions", {"root": str(project_dir), "runtime_id": host.runtime_id})["id"]
    base = f"/v1/sessions/{sid}/turns"
    tid = host.send(base, {"request": FIRST_CALL})["turn_id"]
    row = host.await_value(f"{base}/{tid}", lambda v: v["status"] in {"completed", "failed"}, timeout=90)
    assert row["status"] == "completed", row
    form = host.send(f"{base}/{tid}?include=trace")["trace"]["iterations"][0]["forms"][0]
    assert form.get("stdout", "").strip() == "warm", form
    # A cold worker start takes 300 ms or more. A started worker answers in a few ms.
    assert form["duration_ms"] < 250, form
    print(f"The first tool call took {form['duration_ms']} ms.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis")
    parser.add_argument("--packages", type=Path, help="A runtime store with the session package.")
    parser.add_argument("--resources", type=Path, help="The gateway jail resources.")
    parser.add_argument("--manual", type=Path, help="A manual from `xtask manual`; check the guides.")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    # The gateway starts in a temporary folder, so a relative path would name nothing there.
    args.packages = args.packages and args.packages.resolve(strict=True)
    args.resources = args.resources and args.resources.resolve(strict=True)
    tool = [None]
    with tempfile.TemporaryDirectory(prefix="vg-builtins-") as temp, LIVE["provider"](chat=slow_model(tool)) as port:
        # A session needs a provider. The block itself makes no model call.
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
        project_dir = root / "project"
        project_dir.mkdir()
        roots, reference, datasets = roots_config(root)
        args.config += roots
        extra = {"VIS_DOCS_DIR": str(args.manual.resolve(strict=True))} if args.manual else None
        with LIVE["gateway"](args, root / "state", root / "user", extra_env=extra) as host:
            check(host, project_dir, args.manual)
            check_async(host, project_dir)
            check_roots(host, project_dir, reference, datasets)
            check_first_call(host, project_dir, tool)
    print("Each built-in verb answered through the session worker.")


if __name__ == "__main__":
    main()
