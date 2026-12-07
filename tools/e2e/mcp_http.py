"""Loopback MCP servers for both HTTP transports and protocol eras."""

from contextlib import contextmanager
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from queue import Empty, Queue
from threading import Event, Lock, Thread


@contextmanager
def server(*, legacy, closed=None, stateless=False, resume=False):
    listeners = {}
    lock = Lock()
    sequence = 0
    stopping = Event()
    errors = []
    task_answers = {}
    resumed = {}
    resume_answer = Event()

    class Handler(BaseHTTPRequestHandler):
        protocol_version = "HTTP/1.1"

        def log_message(self, *_):
            pass

        def reply(self, status, body=b"", kind="application/json", session=False):
            self.send_response(status)
            self.send_header("Content-Type", kind)
            self.send_header("Content-Length", str(len(body)))
            if session:
                self.send_header("Mcp-Session-Id", "fixture-session")
            self.end_headers()
            self.wfile.write(body)

        def event(self, kind, data):
            self.wfile.write(f"event: {kind}\ndata: {data}\n\n".encode())
            self.wfile.flush()

        def do_GET(self):
            if resume and self.path == "/rpc":
                try:
                    self.resume_get()
                except AssertionError as error:
                    errors.append(f"Resume GET: {error}")
                    print(errors[-1], flush=True)
                    self.reply(400)
                return
            if not legacy or self.path != "/sse":
                self.reply(404)
                return
            self.send_response(200)
            self.send_header("Content-Type", "text/event-stream")
            self.send_header("Connection", "close")
            self.end_headers()
            nonlocal sequence
            messages = Queue()
            with lock:
                sequence += 1
                endpoint = f"/messages/{sequence}"
                listeners[endpoint] = messages
            try:
                self.event("endpoint", endpoint)
                while not stopping.is_set():
                    try:
                        message = messages.get(timeout=0.1)
                    except Empty:
                        continue
                    self.event("message", message)
            except (BrokenPipeError, ConnectionResetError):
                pass
            finally:
                with lock:
                    listeners.pop(endpoint, None)

        def resume_get(self):
            cursor = self.headers.get("Last-Event-ID")
            if cursor is None:
                self.reply(405)
                return
            assert self.headers["Mcp-Session-Id"] == "fixture-session", "missing session header"
            assert self.headers["Mcp-Protocol-Version"] == "2025-11-25", "wrong version"
            assert self.headers["X-Fixture-Key"] == "mcp-loopback-value", "missing header"
            if cursor == "question":
                assert resume_answer.wait(15), "The gateway did not answer the elicitation."
            with lock:
                if cursor == "start":
                    assert not resumed.get("asked"), "The gateway repeated the first resume."
                    resumed["asked"] = True
                    row = {"jsonrpc": "2.0", "id": "person-1", "method": "elicitation/create",
                           "params": {"message": "Confirm the resumed call.", "requestedSchema": {
                               "type": "object", "required": ["name"],
                               "properties": {"name": {"type": "string", "title": "Name"}},
                           }}}
                    event_id = "question"
                else:
                    assert cursor == "question" and resumed.get("answered"), (cursor, resumed)
                    assert not resumed.get("done"), "The gateway repeated the last resume."
                    resumed["done"] = True
                    row = {"jsonrpc": "2.0", "id": resumed["id"], "result": {
                        "content": [{"type": "text", "text": "resumed echo"}],
                    }}
                    event_id = "result"
            self.reply(200, f"id: {event_id}\ndata: {json.dumps(row)}\n\n".encode(), "text/event-stream")

        def do_DELETE(self):
            if legacy or stateless or self.path != "/rpc":
                self.reply(405)
                return
            if (self.headers.get("Mcp-Session-Id") != "fixture-session"
                    or self.headers.get("Mcp-Protocol-Version") != "2025-11-25"
                    or self.headers.get("X-Fixture-Key") != "mcp-loopback-value"):
                errors.append("DELETE needs the negotiated session headers")
                self.reply(400)
                return
            if closed is not None:
                closed.set()
            self.reply(204)

        def do_POST(self):
            with lock:
                messages = listeners.get(self.path)
            if (legacy and messages is None) or (not legacy and self.path != "/rpc"):
                self.reply(404)
                return
            try:
                self.rpc(messages)
            except AssertionError as error:
                errors.append(f"RPC POST: {error}")
                print(errors[-1], flush=True)
                self.reply(400)

        def rpc(self, messages):
            row = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
            assert row["jsonrpc"] == "2.0", row
            method = row.get("method")
            if resume and method is None:
                assert self.headers["Mcp-Session-Id"] == "fixture-session", "missing session header"
                assert self.headers["Mcp-Protocol-Version"] == "2025-11-25", "wrong version"
                assert self.headers["X-Fixture-Key"] == "mcp-loopback-value", "missing header"
                assert row == {"jsonrpc": "2.0", "id": "person-1", "result": {
                    "action": "accept", "content": {"name": "Robin"},
                }}, row
                with lock:
                    assert resumed.get("asked") and not resumed.get("answered"), resumed
                    resumed["answered"] = True
                self.reply(202)
                resume_answer.set()
                return
            if method == "initialize":
                assert row["params"]["protocolVersion"] == "2025-11-25", row
            assert self.headers["X-Fixture-Key"] == "mcp-loopback-value", "missing header"
            if stateless:
                self.stateless_rpc(row)
                return
            if method == "server/discover":
                assert not legacy and self.headers["MCP-Protocol-Version"] == "2026-07-28"
                assert not self.headers.get("Mcp-Session-Id"), "early session header"
                body = {"jsonrpc": "2.0", "id": row["id"],
                        "error": {"code": -32601, "message": "Method not found"}}
                self.reply(200, json.dumps(body).encode())
                return
            if method == "initialize":
                assert not self.headers.get("Mcp-Session-Id"), "early session header"
                result = {"protocolVersion": "2025-11-25", "capabilities": {
                    "tools": {}, "resources": {}, "prompts": {},
                }}
            else:
                assert self.headers["MCP-Protocol-Version"] == "2025-11-25", "missing negotiated version"
                if not legacy:
                    assert self.headers["Mcp-Session-Id"] == "fixture-session", "missing session header"
                if method == "notifications/initialized":
                    assert "id" not in row, "notification needs no request ID"
                    self.reply(202)
                    return
                result = {
                    "tools/list": {"tools": [{"name": "echo", "description": "Echo text",
                                             "inputSchema": {"type": "object"}}]},
                    "resources/list": {"resources": [{"uri": "fixture://note", "name": "Note"}]},
                    "resources/read": {"contents": [{"uri": "fixture://note", "text": "fixture note"}]},
                    "prompts/list": {"prompts": [{"name": "hello"}]},
                    "prompts/get": {"messages": [{"role": "user", "content": {"type": "text", "text": "hello fixture"}}]},
                    "tools/call": {"content": [{"type": "text", "text": "loopback echo"}]},
                }.get(method)
                assert result is not None, method
                if method == "tools/call":
                    assert row["params"] == {"name": "echo", "arguments": {"text": "loopback"}}, row
                if method == "resources/read":
                    assert row["params"] == {"uri": "fixture://note"}, row
                if method == "prompts/get":
                    assert row["params"]["name"] == "hello", row
            body = json.dumps({"jsonrpc": "2.0", "id": row["id"], "result": result})
            if legacy:
                self.reply(202)
                messages.put(body)
            elif method == "tools/call" and resume:
                with lock:
                    assert "id" not in resumed, "The gateway repeated the tool POST."
                    resumed["id"] = row["id"]
                self.reply(200, b"id: start\nretry: 25\n\n", "text/event-stream")
            elif method == "tools/call":
                data = body.replace(', "result":', ',\ndata: "result":', 1)
                self.reply(200, f"event: message\ndata: {data}\n\n".encode(), "text/event-stream")
            else:
                self.reply(200, body.encode(), session=method == "initialize")

        def stateless_rpc(self, row):
            method = row["method"]
            params = row["params"]
            assert self.headers["MCP-Protocol-Version"] == "2026-07-28", "modern version"
            assert self.headers["MCP-Method"] == method, "method header"
            assert not self.headers.get("MCP-Session-Id"), "unexpected session header"
            meta = params["_meta"]
            assert meta["io.modelcontextprotocol/protocolVersion"] == "2026-07-28", meta
            capabilities = meta["io.modelcontextprotocol/clientCapabilities"]
            assert "io.modelcontextprotocol/tasks" in capabilities["extensions"], capabilities
            assert capabilities["elicitation"] == {"form": {}}, capabilities
            if method == "server/discover":
                result = {"supportedVersions": ["2026-07-28"], "capabilities": {"tools": {}}}
            elif method == "tools/list":
                result = {"tools": [{"name": "finish", "inputSchema": {"type": "object"}}]}
            elif method == "tools/call":
                assert self.headers["MCP-Name"] == params["name"] == "finish", params
                ask = {"method": "elicitation/create", "params": {
                    "message": "Confirm the loopback task.",
                    "requestedSchema": {"type": "object", "required": ["name"],
                                        "properties": {"name": {"type": "string", "title": "Name"}}},
                }}
                result = {"resultType": "task", "taskId": "fixture", "status": "input_required",
                          "inputRequests": {"question": ask}}
            elif method == "tasks/update":
                assert params["taskId"] == "fixture", params
                assert params["inputResponses"] == {
                    "question": {"action": "accept", "content": {"name": "Robin"}},
                }, params
                assert not task_answers, "The gateway answered the request twice."
                task_answers.update(params["inputResponses"])
                result = {"taskId": "fixture", "status": "working"}
            elif method == "tasks/get":
                assert params["taskId"] == "fixture" and task_answers, params
                result = {"taskId": "fixture", "status": "completed",
                          "result": {"content": [{"type": "text", "text": "loopback task"}]}}
            else:
                raise AssertionError(f"Unexpected method: {method}")
            self.reply(200, json.dumps({"jsonrpc": "2.0", "id": row["id"], "result": result}).encode())

    with ThreadingHTTPServer(("127.0.0.1", 0), Handler) as http:
        thread = Thread(target=http.serve_forever)
        thread.start()
        try:
            path = "sse" if legacy else "rpc"
            yield f"http://127.0.0.1:{http.server_port}/{path}"
            assert not errors, errors
            if resume:
                assert resumed.get("done"), resumed
        finally:
            stopping.set()
            http.shutdown()
            thread.join()
