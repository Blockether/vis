"""A loopback server with one script for each provider API style."""
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import socket
import json
import os
from pathlib import Path
from tempfile import TemporaryDirectory
from time import monotonic, sleep
from threading import Event, Thread
from contextlib import contextmanager

MODEL = "golden-chat"
TEXT = "Golden text turn."
TOOL = "Golden tool turn."
HOLD = "Golden held turn."
QUEUED = "Golden queued turn."


class Script(BaseHTTPRequestHandler):
    def log_message(self, *_):
        pass

    def end_headers(self):
        origin = getattr(self.server, "browser_origin", None)
        if origin and self.headers.get("Origin") == origin:
            self.send_header("Access-Control-Allow-Origin", origin)
            self.send_header("Vary", "Origin")
        super().end_headers()

    def do_OPTIONS(self):
        origin = getattr(self.server, "browser_origin", None)
        if (not origin or self.headers.get("Origin") != origin
                or self.headers.get("Access-Control-Request-Method") != "POST"):
            return self.reply({"error": {"message": "No scripted preflight"}}, 404)
        self.send_response(204)
        self.send_header("Access-Control-Allow-Methods", "POST")
        self.send_header("Access-Control-Allow-Headers", "authorization,content-type,anthropic-version,anthropic-beta")
        self.end_headers()

    def browser_reply(self, body):
        fixtures = Path(__file__).resolve().parents[2] / "crates/llm/vis-providers/tests/fixtures"
        styles = {
            "/v1/responses": ("input", "responses-progress.sse"),
            "/v1/messages": ("messages", "messages.sse"),
            "/v1/models/golden-chat:streamGenerateContent?alt=sse": ("contents", "gemini.sse"),
        }
        if self.path == "/v1/v1internal:generateContent":
            if body.get("project") != "browser-fixture" or not body.get("request", {}).get("contents"):
                return self.reply({"error": {"message": "Expected a Cloud Code request"}}, 400)
            return self.reply({"response": {"candidates": [{"content": {"parts": [{"text": "Cloud reply."}]},
                                  "finishReason": "STOP"}]}})
        if self.path not in styles:
            return self.reply({"error": {"message": "No scripted route"}}, 404)
        field, file = styles[self.path]
        if not body.get(field):
            return self.reply({"error": {"message": "Missing provider input"}}, 400)
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()
        try:
            data = (fixtures / file).read_bytes()
            self.wfile.write(data[:27])
            self.wfile.flush()
            sleep(0.03)
            self.wfile.write(data[27:])
        except (BrokenPipeError, ConnectionResetError):
            pass

    def reply(self, body, status=200):
        data = json.dumps(body).encode()
        self.send_response(status)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    def do_GET(self):
        path = self.path.split("?")[0]
        if path in ("/v1/models", "/models"):
            self.reply({"object": "list", "data": [{"id": MODEL, "object": "model", "created": 0,
                        "owned_by": "golden", "pricing": {"prompt": "0.000002", "completion": "0.000008"}}]})
        elif self.path == "/golden/ready":
            self.reply({"held": self.server.held.is_set()})
        else:
            self.reply({"error": {"message": "No scripted route"}}, 404)

    def do_POST(self):
        browser_origin = getattr(self.server, "browser_origin", None)
        path = self.path.split("?", 1)[0]
        if path == "/codex/responses":
            path = "/v1/responses"
        if path == "/v1internal:loadCodeAssist":
            return self.reply({"cloudaicompanionProject": "loopback-fixture"})
        if path == "/v1internal:fetchAvailableModels":
            return self.reply({"models": {MODEL: {"displayName": MODEL}}})
        if (not browser_origin and path not in ("/v1/chat/completions", "/limited/v1/chat/completions",
                "/drop/v1/chat/completions", "/overload/v1/chat/completions", "/v1/responses", "/v1/messages", "/threads/v1/messages",
                "/thread-restart/v1/messages", "/v1internal:generateContent")
                and not path.startswith("/v1/models/")):
            return self.reply({"error": {"message": "No scripted route"}}, 404)
        length = int(self.headers.get("Content-Length", 0))
        if not 0 < length <= 8_000_000:
            return self.reply({"error": {"message": "Invalid request length"}}, 400)
        body = json.loads(self.rfile.read(length))
        if browser_origin and self.path != "/v1/chat/completions":
            return self.browser_reply(body)
        if path.startswith("/limited/"):
            return self.reply({"error": {"code": "rate_limit_exceeded", "message": "Scripted rate limit"}}, 429)
        if path.startswith("/overload/"):
            return self.events([
                {"choices": [{"index": 0, "delta": {"role": "assistant"}}]},
                {"error": {"code": "server_is_overloaded", "message": "Scripted overload"}},
            ])
        if path.startswith("/drop/"):
            self.connection.shutdown(socket.SHUT_RDWR)
            self.close_connection = True
            return
        if path == "/threads/v1/messages":
            return self.thread_fixture(body)
        if path == "/thread-restart/v1/messages":
            return self.thread_restart(body)
        if path != "/v1/chat/completions":
            return self.other(path, body)
        messages = body.get("messages", [])
        users = [json.dumps(m.get("content", "")) for m in messages if m.get("role") == "user"]
        user = users[-1] if users else ""
        if browser_origin and any(TOOL in message for message in users):
            user = TOOL
        offers_tool = any(t.get("function", {}).get("name") == "py3" for t in body.get("tools", []))
        tail = messages[-1] if messages else {}
        fixture_results = [m for m in messages if m.get("role") == "tool"] if browser_origin else []
        tool = TOOL in user and offers_tool and tail.get("role") != "tool" and not fixture_results
        hold = HOLD in user and offers_tool
        custom = self.server.chat(body) if getattr(self.server, "chat", None) else None
        council = council_script(messages) if getattr(self.server, "council", False) else None
        if custom is not None:
            delta, finish = custom
        elif council is not None:
            delta, finish = council
        elif tool:
            delta = {"tool_calls": [{"index": 0, "id": "golden-py3-call", "type": "function", "function": {"name": "py3", "arguments": json.dumps({"code": "print(6 * 7)"})}}]}
            finish = "tool_calls"
        else:
            text = "Golden reply."
            if TOOL in user and fixture_results:
                text = "The result is 42." if "42" in json.dumps(fixture_results[-1].get("content", "")) else "No result."
            elif offers_tool:
                if TOOL in user:
                    text = "The result is 42." if "42" in json.dumps(tail.get("content", "")) else "No result."
                elif TEXT in user:
                    text = "Hello from the scripted provider."
                elif QUEUED in user:
                    text = "The queued request ran."
            delta, finish = {"content": text}, "stop"
        # Do not let the first tool reply replace provider-call in the replay ring
        # before the fixture reads subscription.ready.
        ready = self.server.tool_ready
        gate = self.server.text_ready if TEXT in user else ready if tool else None
        if gate is not None:
            deadline = monotonic() + 10
            while not gate.exists():
                if self.server.done.wait(0.01):
                    return
                if monotonic() >= deadline:
                    return self.reply({"error": {"message": "The fixture stream did not open"}}, 504)
        header = {"id": "golden-completion", "created": 0, "model": MODEL}
        usage = {"prompt_tokens": 30, "completion_tokens": 6, "total_tokens": 36}
        if not body.get("stream") and not hold:
            message = dict(delta)
            if tool:
                message["tool_calls"][0].pop("index")
            return self.reply({**header, "object": "chat.completion", "usage": usage, "choices": [{"index": 0, "message": {"role": "assistant", **message}, "finish_reason": finish}]})
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()
        try:
            def frame(delta=None, finish=None, *, include_usage=False):
                choices = [] if include_usage else [{"index": 0, "delta": delta or {}, "finish_reason": finish}]
                payload = {**header, "object": "chat.completion.chunk", "choices": choices}
                if include_usage:
                    payload["usage"] = usage
                self.wfile.write(f"data: {json.dumps(payload)}\n\n".encode())
                self.wfile.flush()

            frame({"role": "assistant"})
            if hold and custom is None:
                self.server.held.set()
                if self.server.hold is None:
                    self.server.done.wait(90)
                else:
                    self.server.hold(user)
                return
            if ready is not None:
                # Give the fixture a measured millisecond of model time.
                sleep(0.002)
            frame(delta)
            frame(finish=finish)
            frame(include_usage=True)
            self.wfile.write(b"data: [DONE]\n\n")
        except (BrokenPipeError, ConnectionResetError):
            pass


    def events(self, frames):
        self.send_response(200)
        self.send_header("Content-Type", "text/event-stream")
        self.end_headers()
        try:
            for frame in frames:
                self.wfile.write(f"data: {json.dumps(frame)}\n\n".encode())
                self.wfile.flush()
        except (BrokenPipeError, ConnectionResetError):
            pass

    def thread_restart(self, body):
        messages = body.get("messages", [])
        text = json.dumps(messages)
        cursor = body.get("thread", {})
        initial = cursor == {"type": "create"} and len(messages) == 1 and "First thread request." in text
        continued = (cursor == {"type": "continue", "previous_message_id": "msg_golden"}
                     and len(messages) == 1 and "Next thread request." in text
                     and "system" not in body and "tools" not in body)
        if not (initial or continued):
            return self.reply({"error": {"message": "Expected a fresh thread or its exact suffix"}}, 400)
        return self.other("/v1/messages", body)

    def thread_fixture(self, body):
        """Reject one valid cursor so the gateway must replay canonical history."""
        messages = body.get("messages", [])
        kind = body.get("thread", {}).get("type")
        beta = self.headers.get("anthropic-beta", "").split(",")
        if "message-threads-2026-08-12" not in beta or "extended-cache-ttl-2025-04-11" not in beta:
            return self.reply({"error": {"message": "Expected thread and cache betas"}}, 400)
        markers = [block["cache_control"] for message in messages
                   for block in message.get("content", [])
                   if isinstance(block, dict) and "cache_control" in block]
        if not markers or any(row != {"type": "ephemeral", "ttl": "1h"} for row in markers):
            return self.reply({"error": {"message": "Expected one-hour rolling markers"}}, 400)
        if kind == "continue":
            if (body["thread"].get("previous_message_id") != "msg_golden"
                    or "tools" in body or "system" in body
                    or len(messages) != 1 or "tool_result" not in json.dumps(messages)):
                return self.reply({"error": {"message": "Expected only the tool result"}}, 400)
            self.server.thread_missed = True
            return self.reply({"error": {"type": "invalid_request_error",
                                        "details": {"error_code": "thread_not_found"}}}, 400)
        if (kind != "create" or not body.get("tools") or not messages
                or ("tool_result" in json.dumps(messages) and not getattr(self.server, "thread_missed", False))):
            return self.reply({"error": {"message": "Expected full history after a miss"}}, 400)
        return self.other("/v1/messages", body)

    def other(self, path, body):
        call_id = "golden-py3-call"
        args = {"code": "print(6 * 7)"}
        if path == "/v1/responses":
            items = body.get("input", [])
            users = [m for m in items if m.get("role") == "user"]
            tail = [m for m in items if m.get("type") == "function_call_output"]
            tool = any(t.get("name") == "py3" for t in body.get("tools", []))
            asked = bool(users and TOOL in json.dumps(users[-1]) and tool)
            text = self.answer(asked, tail)
            output = ([{"type": "function_call", "id": "fc_1", "call_id": call_id, "name": "py3", "arguments": json.dumps(args)}]
                      if asked and not tail else
                      [{"type": "message", "role": "assistant", "content": [{"type": "output_text", "text": text}]}])
            response = {"id": "resp_golden", "status": "completed", "model": MODEL, "output": output,
                        "usage": {"input_tokens": 30, "output_tokens": 6, "total_tokens": 36}}
            return self.events([{"type": "response.completed", "response": response}])
        if path == "/v1/messages":
            messages = body.get("messages", [])
            users = [m for m in messages if m.get("role") == "user"]
            tool = any(t.get("name") == "py3" for t in body.get("tools", []))
            asked = any(TOOL in json.dumps(m) for m in users) and tool
            tail = [m for m in users if any(p.get("type") == "tool_result" for p in m.get("content", []) if isinstance(p, dict))]
            block = ({"type": "tool_use", "id": call_id, "name": "py3", "input": args} if asked and not tail
                     else {"type": "text", "text": self.answer(asked or bool(tail), tail)})
            reason = "tool_use" if block["type"] == "tool_use" else "end_turn"
            return self.events([
                {"type": "message_start", "message": {"id": "msg_golden", "model": MODEL, "usage": {"input_tokens": 30}}},
                {"type": "content_block_start", "index": 0, "content_block": block},
                {"type": "content_block_stop", "index": 0},
                {"type": "message_delta", "delta": {"stop_reason": reason}, "usage": {"output_tokens": 6}},
                {"type": "message_stop"},
            ])
        cloud = path == "/v1internal:generateContent"
        request = body.get("request", {}) if cloud else body
        users = [m for m in request.get("contents", []) if m.get("role") == "user"]
        tool = any(t.get("name") == "py3" for obj in request.get("tools", []) for t in obj.get("functionDeclarations", []))
        asked = any(TOOL in json.dumps(m) for m in users) and tool
        tail = [m for m in users if any("functionResponse" in p for p in m.get("parts", []))]
        part = ({"functionCall": {"id": call_id, "name": "py3", "args": args}} if asked and not tail
                else {"text": self.answer(asked, tail)})
        response = {"candidates": [{"content": {"role": "model", "parts": [part]}, "finishReason": "STOP"}],
                    "usageMetadata": {"promptTokenCount": 30, "candidatesTokenCount": 6, "totalTokenCount": 36}}
        return self.reply({"response": response}) if cloud else self.events([response])

    @staticmethod
    def answer(asked, tail):
        if asked:
            return "The result is 42." if "42" in json.dumps(tail) else "No result."
        return "Hello from the scripted provider."


def council_script(messages):
    """Use only model-visible input to decide the next fixture response."""
    users = [json.dumps(m.get("content", "")) for m in messages if m.get("role") == "user"]
    if not any("Council fixture leader" in m for m in users):
        return None
    results = {m.get("tool_call_id"): m.get("content", "") for m in messages if m.get("role") == "tool"}

    def reply(text):
        return {"content": text}, "stop"

    def invoke(ident, name, args):
        source = "fixture council " + json.dumps({"call": name, "args": args})
        call = {"index": 0, "id": ident, "type": "function",
                "function": {"name": "py3", "arguments": json.dumps({"code": source})}}
        return {"tool_calls": [call]}, "tool_calls"

    if any("Council fixture child asks" in m for m in users):
        if "ask" not in results:
            return invoke("ask", "council.ask", {"question": "Use copper or brass?", "reply_timeout_s": 12})
        return reply("First child used copper." if "Use copper." in results["ask"] else "First child got no answer.")
    if any("Council fixture child works" in m for m in users):
        return reply("Second child completed.")
    actions = [
        ("run", "council.run", {"tasks": [
            {"task": "Council fixture child asks", "role": "implement", "iteration_budget": 6},
            {"task": "Council fixture child works", "role": "research", "iteration_budget": 6}]}),
        ("changed", "council.changed", {}),
        ("question", "subagent.wait", {"task_id": "t3", "timeout_s": 8}),
        ("answer", "council.answer", {"session_id": "a1", "text": "Use copper."}),
        ("first", "subagent.wait", {"task_id": "t1", "timeout_s": 8}),
        ("second", "subagent.wait", {"task_id": "t2", "timeout_s": 8}),
    ]
    for ident, name, args in actions:
        if ident not in results:
            return invoke(ident, name, args)
    if "First child used copper." in results["first"] and "Second child completed." in results["second"]:
        return reply("Both children finished. The first used copper.")
    return reply("One or both children did not finish as expected.")


@contextmanager
def provider(browser_origin=None, *, council=False, chat=None, tool_ready=None, text_ready=None, hold=None):
    with ThreadingHTTPServer(("127.0.0.1", 0), Script) as server:
        server.browser_origin = browser_origin
        server.council = council
        server.chat = chat
        server.tool_ready = tool_ready
        server.text_ready = text_ready
        server.hold = hold
        server.held = Event()
        server.done = Event()
        thread = Thread(target=server.serve_forever)
        thread.start()
        try:
            yield server.server_port
        finally:
            server.done.set()
            server.shutdown()
            thread.join()


@contextmanager
def replay_window(name):
    """Keep the scripted reply live until the recorded subscription opens."""
    if name.startswith("read-populated-") or name == "turns":
        with TemporaryDirectory(prefix="vis-golden-window-") as temp:
            gates = {"tool_ready": Path(temp) / "tool"}
            if name == "read-populated-openapi":
                gates["text_ready"] = Path(temp) / "text"
            yield gates, {**os.environ, **{f"VIS_GOLDEN_{key.upper()}": str(path)
                                           for key, path in gates.items()}}
    else:
        yield {}, None


def configure(home, port, *, state=None, fixture=None):
    ((state or home) / "config.yml").write_text(f"""providers:
  - id: golden
    base_url: http://127.0.0.1:{port}/v1
    api_style: openai-compatible-chat
    models:
      - name: {MODEL}
""")
    create_workspace(home, fixture=fixture)


def create_workspace(home, *, fixture=None):
    file = home / "workspace" / "golden.txt"
    file.write_text("Golden file.\n")
    if fixture == "loose-access-settings":
        extensions = home / ".vis" / "extensions"
        extensions.mkdir()
        (extensions / "loose_access.py").write_text(
            "from blockether import vis\n"
            "ext = vis.Extension('golden-loose-access', "
            "description='Review this loose extension.', env=['GOLDEN_LOOSE_ENV'])\n"
        )
    # The picker fixture checks a new file. File-stat fixtures use a fixed date.
    if fixture != "read-populated-sessions":
        os.utime(file, (1700000000, 1700000000))


def refresh_picker_file(home, fixture):
    """Set the picker file age after the test gateway is ready."""
    if fixture == "read-populated-sessions":
        os.utime(home / "workspace" / "golden.txt", None)


if __name__ == "__main__":
    import os
    import signal
    import sys

    if len(sys.argv) != 2:
        sys.exit("usage: bin/golden provider SHADOW_HOME")
    home = Path(sys.argv[1]).resolve(strict=True)
    if home == Path.home().resolve() or Path.home().resolve() in home.parents:
        sys.exit("use a new temporary directory outside the real home")
    if (not (home / "workspace").is_dir() or (home / "workspace").is_symlink()
            or any((home / "workspace").iterdir()) or (home / "config.yml").is_symlink()
            or (home / "config.yml").exists()):
        sys.exit("make an empty workspace/ and do not supply a config.yml")
    done = Event()
    for sig in (signal.SIGINT, signal.SIGTERM, signal.SIGHUP):
        signal.signal(sig, lambda *_: done.set())
    text_ready = home / "browser-text-ready" if os.environ.get("VIS_GOLDEN_BROWSER_TEXT_READY") == "1" else None
    tool_ready = home / "browser-tool-ready" if os.environ.get("VIS_GOLDEN_BROWSER_TOOL_READY") == "1" else None
    with provider(os.environ.get("VIS_GOLDEN_CORS_ORIGIN"), tool_ready=tool_ready, text_ready=text_ready) as port:
        configure(home, port)
        print(f"http://127.0.0.1:{port}/v1", flush=True)
        done.wait()
