"""Check request and inspection prompts with an opted-in runtime worker."""

import argparse
import json
from pathlib import Path
import runpy
import shutil
import tempfile
from threading import Event

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
SOURCE = "Run the prompt fixture."
CAPABILITIES = "Runtime fixture received its sorted, bound tools."


def stage_package(state, packages):
    manifest, = (path for path in packages.glob("*/*/vis-runtime.json")
                 if (path.parent / "session_worker.clj").is_file())
    descriptor = json.loads(manifest.read_text())
    root = state / "runtimes" / descriptor["id"] / manifest.parent.name
    shutil.copytree(manifest.parent, root, symlinks=True)
    worker = root / "session_worker.clj"
    source = worker.read_text()
    hello = '"eval_park" "chunked_session" "migrate_state"]'
    eval_branch = '      (= op "eval") (start-eval! peer request)'
    assert source.count(hello) == source.count(eval_branch) == 1
    source = source.replace(hello, '"prompt_sections" ' + hello)
    source = source.replace(eval_branch, f'''      (= op "prompt_sections")
      (let [tools (get-in request ["facts" "bound_tools"])]
        (if (and (vector? tools) (= tools (vec (sort (distinct tools))))
                 (some #(= % "session.ls") tools)
                 (not-any? #(= % "read_session") tools))
          (reply! peer id {{:core "Never replace the descriptor core."
                           :capabilities "{CAPABILITIES}"}})
          (bad! "Expected the sorted tools that the host bound.")))
{eval_branch}''')
    worker.write_text(source)
    return descriptor


def check(args, packages, env):
    wire = []
    evaluated, release = Event(), Event()

    def chat(body):
        wire.append(body)
        last = body["messages"][-1]
        if last["role"] == "user" and SOURCE in str(last):
            return {"tool_calls": [{"index": 0, "id": "fixture-bb", "type": "function",
                    "function": {"name": tool["name"], "arguments": json.dumps({tool["source_parameter"]: "(println 42)"})}}]}, "tool_calls"
        if last["role"] == "tool":
            evaluated.set()
            release.wait(20)
            return {"content": "The result is 42." if "42" in str(last) else "Tool error."}, "stop"
        return None

    with tempfile.TemporaryDirectory(prefix="vg-prompt-sections-") as temp, \
            LIVE["provider"](chat=chat) as port:
        root = Path(temp).resolve()
        workspace = root / "workspace"
        workspace.mkdir()
        state = root / "state"
        descriptor = stage_package(state, packages)
        tool = descriptor["session"]["tool"]
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
        with LIVE["gateway"](args, state, root / "user", reuse=True, extra_env=env) as host:
            session = host.send("/v1/sessions", {"channel": "tui", "root": str(workspace),
                                "runtime_id": descriptor["id"]})
            sid = session["id"]
            prompt = f"/v1/sessions/{sid}/prompt"
            turns = f"/v1/sessions/{sid}/turns"

            def start(request):
                return host.send(turns, {"request": request}, timeout=75)["turn_id"]

            def done(tid):
                result = host.await_value(f"{turns}/{tid}", lambda item: item["status"] in {"completed", "failed"})
                assert result["status"] == "completed", result
                return result

            assert CAPABILITIES not in str(host.send(prompt))
            tid = start(SOURCE)
            try:
                assert evaluated.wait(45), "The loopback model did not receive the tool result."
                assert CAPABILITIES in str(host.send(prompt)), "The active worker did not report capabilities."
            finally:
                release.set()
            assert "The result is 42." in str(done(tid)["content"])
            before, after = ([item["content"] for item in req["messages"]
                              if item["role"] == "system"] for req in wire[:2])
            assert before == after and CAPABILITIES not in str(after), after
            # A text-only turn replaces the live turn handle but does not touch the retained worker.
            done(start("Read no tools on this turn."))
            inspection = host.await_value(prompt, lambda value: CAPABILITIES in str(value), timeout=5)
            sandbox = f'Sandbox and {descriptor["display_name"]} runtime'
            rules = [p for msg in inspection["messages"] for p in msg["parts"]
                     if p["label"] in {"Runtime rules", sandbox}]
            assert len(rules) == 2 and "Never replace the descriptor core." not in str(rules), rules
            assert rules[0]["content"].strip() == descriptor["session"]["prompts"]["core"].strip(), rules
            assert CAPABILITIES in rules[1]["content"], rules
            host.send("/v1/extensions/reload", {"scope": "session", "target_id": sid}, timeout=30)
            assert CAPABILITIES not in str(host.send(prompt))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis-micro")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    packages, resources = LIVE["staged_paths"]()
    if packages is None or resources is None:
        parser.error("Prepare the native runtime with bin/test-env stage.")
    check(args, packages, {"VIS_GATEWAY_RESOURCES": str(resources)})
    print("The native gateway inspected the retained worker prompt without rewriting a sent request.")


if __name__ == "__main__":
    main()
