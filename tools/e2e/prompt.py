"""Check prompt inspection with a staged native runtime and vocabulary."""

import argparse
import hashlib
import platform
from pathlib import Path
import runpy
import tempfile

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
STAGE = runpy.run_path(str(Path(__file__).parents[1] / "testenv/stage.py"))


def check(host, workspace, linked, denied, nested):
    session = host.send("/v1/sessions", {"channel": "tui", "root": str(workspace)}, timeout=30)
    sid, runtime = session["id"], session["runtime_id"]
    catalog = host.send("/v1/runtimes")["runtimes"]
    descriptor = next(row for row in catalog if row["id"] == runtime)
    context = host.send(f"/v1/sessions/{sid}/context")
    assert context["session_id"] == sid
    assert "session_access" not in context
    assert context["session_workspace"]["root"] == str(workspace)
    path = f"/v1/sessions/{sid}/prompt"
    first = host.send(path, timeout=30)
    assert first["runtime"] == {k: descriptor[k] for k in ("id", "display_name", "tool_name")}
    assert runtime in first["runtimes"]
    assert first["audience"] == "leader" and first["interactive"] is True
    messages = {m["tag"]: m for m in first["messages"]}
    builtin = {p["label"]: p["content"] for p in messages["turn-system-context"]["parts"]}
    rules = builtin["Built-in tools and rules"]
    assert rules.index("## Council: lead") < rules.index("## Council: messages"), rules
    assert "reply_to" in rules and "thread_id" in rules, rules
    assert "Built-in tools and rules (leader)" not in builtin, builtin
    part = next(p for p in messages["system-prompt"]["parts"] if p["label"] == "Agent name")
    assert part["content"] == "You are Vis." and part["tokens"] == 4
    assert part["digest"] == hashlib.sha256(b"You are Vis.").hexdigest()[:16]
    guidance = messages["project-instructions"]["parts"]
    part = next(p for p in guidance if p["label"] == "Main AGENTS.md")
    assert part["content"] == "hello world" and part["tokens"] == 2, part
    index = next(p for p in guidance if p["label"] == "Linked filesystem guidance index")
    assert f"- AGENTS.md in {linked}" in index["content"], index
    assert str(denied) not in index["content"], index
    assert "do not inline linked guidance" not in str(guidance), guidance
    assert all(p["label"] != "Extension project guidance index" for p in guidance)
    report = host.send("/v1/extensions/reload", {"scope": "session", "target_id": sid}, timeout=30)
    assert report["loaded"] == 1 and report["failed"] == 0, report
    standing = messages["session-context"]["parts"][0]["content"]
    assert "\n```json\n" in standing and str(workspace) in standing
    other = host.send(f"{path}?runtime={runtime}&audience=subagent&interactive=false")
    assert other["audience"] == "subagent" and other["interactive"] is False
    assert other["tokens"] < first["tokens"]
    subagent = next(m for m in other["messages"] if m["tag"] == "turn-system-context")
    rules = next(p["content"] for p in subagent["parts"] if p["label"] == "Built-in tools and rules")
    assert rules.index("## Council: child") < rules.index("## Council: messages"), rules
    assert "read_session" not in rules, rules
    for query, code in [("runtime=missing", "runtime-unavailable"),
                        ("audience=other", "invalid-audience"),
                        ("interactive=TRUE", "invalid-query")]:
        try:
            host.send(f"{path}?{query}")
        except RuntimeError as error:
            assert "HTTP 400" in str(error) and code in str(error), error
        else:
            raise AssertionError(f"Expected HTTP 400 for {query}")
    turns = f"/v1/sessions/{sid}/turns"
    tid = host.send(turns, {"request": LIVE["TOOL"]}, timeout=75)["turn_id"]
    end = host.await_value(f"{turns}/{tid}", lambda row: row["status"] in {"completed", "failed"})
    assert end["status"] == "completed" and "42" in str(end["content"]), end
    context = host.send(f"/v1/sessions/{sid}/context")
    assert context["session_access"] == {"is_jailed": True, "changes_require": "reload"}, context
    assert context["session_env"]["host"]["os"] == {"Darwin": "macos", "Linux": "linux"}[platform.system()]
    assert context["session_env"]["host"]["clock"].endswith("Z")
    assert context["session_env"]["project"] == {"kind": "monorepo", "primary_language": "rust"}
    assert context["session_env"]["extensions"] == {"active_count": 1, "aliases": ["nested_tools"]}
    assert context["session_council"]["default_group_id"], context
    summary = host.send(f"/v1/sessions/{sid}/usage")["usage"]["health"]
    assert summary["last_request_tokens"] == 30, summary
    names = [row["label"] for row in summary["breakdown"]]
    assert names[:3] == ["Agent name", "Common rules", "Runtime rules"], names
    assert "Main AGENTS.md" in names and "Session and environment context" in names, names
    assert "Linked filesystem guidance index" in names, names
    assert names.count("Built-in tools and rules") == 1, names
    assert "Built-in tools and rules (leader)" not in names, names
    assert "Extension project guidance index" in names and "Extension: nested_tools" in names, names
    after = host.send(path)
    admitted = {m["tag"]: m["parts"] for m in after["messages"]}
    index = next(p for p in admitted["project-instructions"]
                 if p["label"] == "Extension project guidance index")
    assert f"- CLAUDE.md in {nested}" in index["content"], index
    assert "do not inline nested guidance" not in str(admitted), admitted
    assert any(p["label"] == "Extension: nested_tools" and "Use the nested tool." in p["content"]
               for p in admitted["turn-system-context"]), admitted
    standing = next(row for row in after["messages"] if row["tag"] == "session-context")
    assert "is_jailed" in standing["parts"][0]["content"], standing
    for scope, target, setting, missing in [
        ("session", sid, "subagents", "## Council: lead"),
        ("global", None, "council", "## Council: messages"),
    ]:
        body = {"scope": scope, "id": setting, "action": "value", "value": False}
        if target is not None:
            body["target_id"] = target
        host.send("/v1/settings", body)
        contents = [p["content"] for m in host.send(path)["messages"] for p in m["parts"]]
        assert all(missing not in text for text in contents), contents


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis-micro")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    config = """providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
filesystem:
  roots:
    - id: linked
      path: {linked}
      access: read-only
    - id: denied
      path: {denied}
      access: read-only
jail:
  filesystem:
    allow: [linked]
"""
    env = STAGE["staged_runtime"]()
    if env is None:
        parser.error("Prepare the native runtime with bin/test-env stage.")
    with tempfile.TemporaryDirectory(prefix="vg-prompt-", dir="/tmp") as temp:
        root = Path(temp).resolve()
        workspace = root / "workspace"
        workspace.mkdir()
        (workspace / "AGENTS.md").write_text("hello world", encoding="utf-8")
        (workspace / "crates").mkdir()
        (workspace / "Cargo.toml").touch()
        nested = workspace / "packages" / "nested"
        (nested / ".vis").mkdir(parents=True)
        (workspace / "vis.yaml").write_text("extensions:\n  nested:\n    source: 'packages/*'\n",
                                            encoding="utf-8")
        (nested / "CLAUDE.md").write_text("do not inline nested guidance", encoding="utf-8")
        (nested / "extension.py").write_text('''from blockether import vis
ext = vis.Extension("nested", alias="nested_tools", description="Nested tool fixture.",
                    prompt="Use the nested tool.")

def greeting() -> str:
    """Return a greeting."""
    return "Hello."

ext.expose(greeting, name="greeting")
''', encoding="utf-8")
        linked = root / "linked"
        denied = root / "denied"
        for path in (linked, denied):
            path.mkdir()
            (path / "AGENTS.md").write_text("do not inline linked guidance", encoding="utf-8")
        with LIVE["provider"]() as port:
            args.config = config.format(port=port, linked=linked, denied=denied)
            with LIVE["gateway"](args, root / "state", root / "user", extra_env=env) as host:
                check(host, workspace, linked, denied, nested)
    print("The native context and prompt inspectors passed.")


if __name__ == "__main__":
    main()
