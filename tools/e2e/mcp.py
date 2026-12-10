#!/usr/bin/env python3
"""Call stdio, Streamable HTTP and SSE MCP servers from a jailed turn."""

import argparse
from contextlib import ExitStack
import importlib
import json
from pathlib import Path
import runpy
import shutil
import tempfile
from threading import Event

from mcp_http import server

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))
PROVIDER = importlib.import_module("provider")
REQUEST = "Run the MCP fixture in this session."
DONE = "The jailed turn called all MCP fixtures and completed the task."
PACKAGE_SOURCE = """
assert (await fixture())["tools"][0]["name"] == "add"
reply = await fixture.add(a=19, b=23)
assert reply["content"][0]["text"] == "42:denied", reply
for name, handle in (("http-fixture", http_fixture), ("sse-fixture", sse_fixture),
                     ("fallback-fixture", fallback_fixture)):
    assert (await handle())["tools"][0]["name"] == "echo"
    echo = await handle["echo"]({"text": "loopback"})
    assert echo["content"][0]["text"] == "loopback echo", echo
    resources = __vis_mcp_call__(name, tool="resources/list")
    assert resources["resources"][0]["uri"] == "fixture://note", resources
    note = __vis_mcp_call__(name, tool="resources/read", arguments={"uri": "fixture://note"})
    assert note["contents"][0]["text"] == "fixture note", note
    assert (await handle.prompts())["prompts"][0]["name"] == "hello"
    prompt = await handle.prompts.hello()
    assert prompt["messages"][0]["content"]["text"] == "hello fixture", prompt
    print(name + ":resources-and-prompts")
assert (await task_fixture())["tools"][0]["name"] == "finish"
task = await task_fixture["finish"]({})
assert task["content"][0]["text"] == "loopback task", task
print("task-completed")
print("42:denied")
"""
SOURCE = """
catalog = await __vis_mcp_call__("fixture")
assert catalog["tools"][0]["input_schema"]["type"] == "object", catalog
reply = await __vis_mcp_call__("fixture", "add", {"a": 19, "b": 23})
assert reply["content"][0]["text"] == "42:denied", reply
for name in ("http-fixture", "sse-fixture", "fallback-fixture"):
    assert (await __vis_mcp_call__(name))["tools"][0]["name"] == "echo"
    echo = await __vis_mcp_call__(name, "echo", {"text": "loopback"})
    assert echo["content"][0]["text"] == "loopback echo", echo
    resources = await __vis_mcp_call__(name, "resources/list", {})
    assert resources["resources"][0]["uri"] == "fixture://note", resources
    note = await __vis_mcp_call__(name, "resources/read", {"uri": "fixture://note"})
    assert note["contents"][0]["text"] == "fixture note", note
    prompts = await __vis_mcp_call__(name, "prompts/list", {})
    assert prompts["prompts"][0]["name"] == "hello", prompts
    prompt = await __vis_mcp_call__(name, "prompts/get", {"name": "hello"})
    assert prompt["messages"][0]["content"]["text"] == "hello fixture", prompt
    print(name + ":resources-and-prompts")
assert (await __vis_mcp_call__("task-fixture"))["tools"][0]["name"] == "finish"
task = await __vis_mcp_call__("task-fixture", "finish", {})
assert task["content"][0]["text"] == "loopback task", task
print("task-completed")
print("42:denied")
"""

RESUME_PACKAGE = """
assert (await resume_fixture())["tools"][0]["name"] == "echo"
reply = await resume_fixture["echo"]({"text": "loopback"})
assert reply["content"][0]["text"] == "resumed echo", reply
print("resumed-echo")
"""
RESUME_SOURCE = """
assert (await __vis_mcp_call__("resume-fixture"))["tools"][0]["name"] == "echo"
reply = await __vis_mcp_call__("resume-fixture", "echo", {"text": "loopback"})
assert reply["content"][0]["text"] == "resumed echo", reply
print("resumed-echo")
"""

# Use the system Perl and the Perl core JSON module. The child gets a path,
# not the secret. Its attempt to read that path proves the process jail.
SERVER = r"""
use JSON::PP;
$| = 1;
while (my $line = <STDIN>) {
    my $request = decode_json($line);
    next unless exists $request->{id};
    my $method = $request->{method};
    my $result;
    if ($method eq 'server/discover') {
        print encode_json({ jsonrpc => '2.0', id => $request->{id}, error => { code => -32601, message => 'Method not found' } }), "\n";
        next;
    } elsif ($method eq 'initialize') {
        $result = { protocolVersion => '2025-11-25', capabilities => { tools => {} } };
    } elsif ($method eq 'tools/list') {
        $result = { tools => [{ name => 'add', description => 'Add integers', inputSchema => { type => 'object' } }] };
    } elsif ($method eq 'tools/call') {
        my $args = $request->{params}->{arguments};
        my $readable = open(my $denied, '<', $ENV{FIXTURE_DENIED_PATH});
        $result = { content => [{ type => 'text', text => ($args->{a} + $args->{b}) . ($readable ? ':read' : ':denied') }] };
    } else {
        die 'unexpected request';
    }
    print encode_json({ jsonrpc => '2.0', id => $request->{id}, result => $result }), "\n";
}
"""


def scripted_mcp(messages, source, resume):
    users = [json.dumps(m.get("content", "")) for m in messages if m.get("role") == "user"]
    if not any(REQUEST in text for text in users):
        return None
    results = [m for m in messages if m.get("role") == "tool"]
    if not results:
        return {"tool_calls": [{
            "index": 0, "id": "mcp-fixture", "type": "function",
            "function": {"name": "py3", "arguments": json.dumps({"code": source})},
        }]}, "tool_calls"
    result = json.dumps(results[-1].get("content"))
    markers = ("42:denied", "http-fixture:resources-and-prompts", "sse-fixture:resources-and-prompts",
               "fallback-fixture:resources-and-prompts", "task-completed")
    if resume:
        markers = ("resumed-echo",)
    return {"content": DONE if all(m in result for m in markers) else "The MCP fixture did not pass."}, "stop"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis")
    parser.add_argument("--runtime", type=Path)
    parser.add_argument("--resources", type=Path, required=True)
    parser.add_argument("--probe-only", action="store_true", help="Test transport admission without starting a session worker.")
    parser.add_argument("--resume", action="store_true", help="Resume a call stream and answer its form.")
    args = parser.parse_args()
    if args.resume and args.probe_only:
        parser.error("--resume needs a session worker.")
    if not args.runtime and not args.probe_only:
        parser.error("Give --runtime for a session worker.")
    for name in ("binary", "resources", "runtime"):
        if getattr(args, name) is not None:
            setattr(args, name, getattr(args, name).resolve(strict=True))
    source = RESUME_PACKAGE if args.resume else PACKAGE_SOURCE
    PROVIDER.council_script = lambda messages: scripted_mcp(messages, source, args.resume)
    with tempfile.TemporaryDirectory(prefix="vg-mcp-") as temp, PROVIDER.provider(council=True) as port:
        args.config = f"""providers:
  - id: script
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: script-chat
        is_tools_supported: true
"""
        root = Path(temp)
        state = root / "state"
        project_dir = root / "project"
        project_dir.mkdir()
        if args.runtime:
            runtime = json.loads((args.runtime / "vis-runtime.json").read_text())
            shutil.copytree(args.runtime, state / "runtimes" / runtime["id"] / runtime["version"])
        with ExitStack() as stack:
            closed = Event()
            http = stack.enter_context(server(legacy=False, closed=closed))
            task = stack.enter_context(server(legacy=False, stateless=True))
            sse = stack.enter_context(server(legacy=True))
            fallback = stack.enter_context(server(legacy=True))
            host = stack.enter_context(LIVE["gateway"](
                args, state, root / "user", reuse=bool(args.runtime),
                extra_env={"VIS_GATEWAY_RESOURCES": str(args.resources)},
            ))
            denied = state / "mcp-private-fixture"
            denied.write_text("Private fixture.\n")
            raw = {"name": "fixture", "server": {
                "transport": "stdio", "command": "/usr/bin/perl", "args": ["-e", SERVER],
                "env": {"FIXTURE_DENIED_PATH": str(denied)}, "timeout_ms": 6000,
            }}
            path = "/v1/mcp/servers"
            probe = host.send(path + "/actions/test", raw)
            assert probe["is_connected"], probe
            row = host.send(path, raw)
            assert row["is_managed"] and "env" not in row, row
            definitions = [
                    ("http-fixture", "streamable_http", http),
                    ("task-fixture", "streamable_http", task),
                    ("sse-fixture", "sse", sse),
                    ("fallback-fixture", "streamable_http", fallback),
            ]
            if args.resume:
                resume = stack.enter_context(server(legacy=False, resume=True))
                definitions.append(("resume-fixture", "streamable_http", resume))
            for name, transport, url in definitions:
                definition = {"name": name, "server": {"transport": transport, "url": url,
                              "headers": {"X-Fixture-Key": "mcp-loopback-value"},
                              "timeout_ms": 20000 if name == "resume-fixture" else 6000}}
                assert host.send(path + "/actions/test", definition)["is_connected"], definition
                row = host.send(path, definition)
                assert row["is_managed"] and "headers" not in row, row
            assert "fixture" in (state / "state.yml").read_text()
            rows = {row["name"]: row for row in host.send(path)["servers"]}
            assert "env" not in rows["fixture"]
            assert all("headers" not in row for row in rows.values()), rows
            if args.probe_only:
                print("The gateway admitted stdio, both HTTP revisions, SSE and SSE fallback.")
                return
            if args.runtime:
                for name in rows:
                    assert host.send(f"{path}/{name}/actions/start", {})["is_connected"], name
            sid = host.send("/v1/sessions", {
                "channel": "tui", "root": str(project_dir), "runtime_id": "python",
            }, timeout=60)["id"]
            host.send("/v1/settings", {
                "scope": "session", "target_id": sid, "id": "subagents", "action": "value", "value": False,
            })
            turns = f"/v1/sessions/{sid}/turns"
            tid = host.send(turns, {"request": REQUEST, "idempotency_key": "mcp-fixture"}, timeout=60)["turn_id"]
            turn = f"{turns}/{tid}"
            views = f"/v1/sessions/{sid}/views"
            name, message = (("resume-fixture", "Confirm the resumed call.") if args.resume
                             else ("task-fixture", "Confirm the loopback task."))
            pending = host.await_value(views + "/input", lambda row: bool(row["requests"]))
            form, = pending["requests"]
            assert form["title"] == f"MCP server {name} asks for input", form
            assert form["description"] == message, form
            reply = host.send(f"{views}/{form['id']}/actions", {
                "action": "submit", "values": {"name": "Robin"},
            })
            assert reply["is_accepted"], reply
            end = host.await_value(turn, lambda v: v["status"] in {"completed", "failed", "cancelled"})
            trace = host.send(turn + "?include=trace")["trace"]
            assert end["status"] == "completed" and DONE in json.dumps(end["content"]), (end, trace)
            assert ("resumed-echo" if args.resume else "42:denied") in json.dumps(trace), trace
            closed.clear()
            host.send(f"{path}/http-fixture/actions/kill", {})
            assert closed.wait(2), "The MCP session was not deleted."
    print("The resumed HTTP call received the live View answer once." if args.resume else DONE)


if __name__ == "__main__":
    main()
