#!/usr/bin/env -S uv run --no-project
"""Measure four persistent agent clients with one local, scripted provider."""

import argparse
from contextlib import contextmanager
from dataclasses import dataclass
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import http.client
import json
import os
from pathlib import Path
import shutil
import signal
import socket
import statistics
import subprocess as sp
import sys
import tempfile
import threading
import time
import uuid

sys.dont_write_bytecode = True
from bench import Gateway, ProcessUsage, percentile, session, harness

PRODUCTS = ("vis-micro", "vis", "codex", "pi")
MODEL = "harness-local"
TOKEN = "loopback-fixture"
TEXT = "Reply with the scripted answer."
TOOL = "Use the local tool once to print the result of six times seven."
ANSWER = "Benchmark complete."
RESULT = "The result is 42."
USAGE = {"prompt_tokens": 30, "completion_tokens": 6, "total_tokens": 36}
CLOCK = time.perf_counter_ns
MS = 1_000_000


def expected(kind):
    return TEXT if kind == "text" else TOOL


def answer(kind):
    return ANSWER if kind == "text" else RESULT


@dataclass
class Exchange:
    arrival_ns: int
    sent_ns: int
    request_bytes: int
    items: int
    phase: str


class Script(BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def setup(self):
        super().setup()
        self.connection.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)

    def log_message(self, *_):
        pass

    def reply(self, body, content_type="application/json", status=200):
        self.send_response(status)
        self.send_header("Content-Type", content_type)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)
        self.wfile.flush()

    def do_GET(self):
        if self.path.split("?")[0] == "/v1/models":
            self.reply(json.dumps({"object": "list", "data": [{"id": MODEL, "object": "model"}]}).encode())
        else:
            self.reply(b'{"error":{"message":"No scripted route"}}', status=404)

    def do_POST(self):
        arrival = CLOCK()
        try:
            if self.path not in ("/v1/chat/completions", "/v1/responses"):
                raise ValueError(f"Unexpected provider route: {self.path}")
            size = int(self.headers.get("Content-Length", 0))
            if not 0 < size <= 16_000_000:
                raise ValueError(f"Invalid provider body size: {size}")
            body = json.loads(self.rfile.read(size))
            responses = self.path.endswith("/responses")
            items = body["input" if responses else "messages"]
            with self.server.lock:
                kind, index = self.server.turn
                exchanges = self.server.exchanges
                number = len(exchanges)
                marker = f"{expected(kind)} Turn {index:03d}."
                if number == 0 and not any(marker in json.dumps(item) for item in reversed(items)
                                           if item.get("role") == "user"):
                    raise ValueError(f"Missing turn marker {marker!r} in the provider request")
                if number >= (2 if kind == "tool" else 1):
                    raise ValueError("Too many provider requests for this turn")
                if number == 1:
                    tail = items[-1]
                    is_result = tail.get("role") == "tool" or tail.get("type") == "function_call_output"
                    output = tail.get("output" if responses else "content")
                    if not is_result or "42" not in json.dumps(output):
                        raise ValueError(f"Expected a tool result with 42, got {json.dumps(tail)[:700]}")
                suffix = f"{kind}_{index:03d}_{number}"
                call = self.tool(body, f"call_{suffix}") if kind == "tool" and number == 0 else None
                if responses:
                    data = self.response_stream(suffix, call, answer(kind), body["model"])
                else:
                    data = self.chat(suffix, call, answer(kind), body["model"])
                self.reply(data, "text/event-stream")
                exchanges.append(Exchange(arrival, CLOCK(), size, len(items), "tool" if call else "answer"))
        except (KeyError, ValueError, TypeError) as error:
            self.server.error = str(error)
            self.reply(json.dumps({"error": {"message": str(error)}}).encode(), status=400)

    @staticmethod
    def tool(body, call_id):
        tools = {t.get("function", t).get("name") for t in body["tools"]}
        for name, args in (
            ("py3", {"code": "print(6 * 7)"}),
            ("shell_command", {"command": "printf '%s\\n' 42"}),
            ("exec_command", {"cmd": "printf '%s\\n' 42"}),
            ("bash", {"command": "printf '%s\\n' 42"}),
        ):
            if name in tools:
                return call_id, name, json.dumps(args)
        raise ValueError(f"No supported local tool in {sorted(str(t) for t in tools)}")

    @staticmethod
    def chat(suffix, call, text, model):
        header = {"id": f"chatcmpl_{suffix}", "model": model, "created": 0, "object": "chat.completion.chunk"}
        if call:
            call_id, name, args = call
            delta = {"tool_calls": [{"index": 0, "id": call_id, "type": "function",
                                     "function": {"name": name, "arguments": args}}]}
        else:
            delta = {"content": text}
        rows = [{**header, "choices": [{"index": 0, "delta": delta, "finish_reason": finish}]}
                for delta, finish in [({"role": "assistant"}, None), (delta, None), ({}, "tool_calls" if call else "stop")]]
        rows.append({**header, "choices": [], "usage": USAGE})
        return ("".join(f"data: {json.dumps(row)}\n\n" for row in rows) + "data: [DONE]\n\n").encode()

    @staticmethod
    def response_stream(suffix, call, text, model):
        frames = []

        def emit(event, **fields):
            event = f"response.{event}"
            row = {"type": event, "sequence_number": len(frames), **fields}
            frames.append(f"event: {event}\ndata: {json.dumps(row)}\n\n")

        response = {"id": f"resp_{suffix}", "object": "response", "created_at": 0,
                    "model": model, "status": "in_progress", "output": []}
        emit("created", response=response)
        item = {"id": f"item_{suffix}", "status": "in_progress"}
        if call:
            call_id, name, args = call
            item.update(type="function_call", call_id=call_id, name=name, arguments="")
            emit("output_item.added", output_index=0, item=item)
            emit("function_call_arguments.delta", item_id=item["id"], output_index=0, delta=args)
            item["arguments"] = args
        else:
            item.update(type="message", role="assistant", content=[])
            emit("output_item.added", output_index=0, item=item)
            part = {"type": "output_text", "text": "", "annotations": []}
            emit("content_part.added", item_id=item["id"], output_index=0, content_index=0, part=part)
            emit("output_text.delta", item_id=item["id"], output_index=0, content_index=0, delta=text)
            emit("output_text.done", item_id=item["id"], output_index=0, content_index=0, text=text)
            part["text"] = text
            emit("content_part.done", item_id=item["id"], output_index=0, content_index=0, part=part)
            item["content"] = [part]
        item["status"] = "completed"
        emit("output_item.done", output_index=0, item=item)
        response.update(status="completed", output=[item], usage={"input_tokens": 30,
                        "input_tokens_details": {"cached_tokens": 0}, "output_tokens": 6,
                        "output_tokens_details": {"reasoning_tokens": 0}, "total_tokens": 36})
        emit("completed", response=response)
        return "".join(frames).encode()


@contextmanager
def provider():
    with ThreadingHTTPServer(("127.0.0.1", 0), Script) as server:
        server.lock = threading.Lock()
        thread = threading.Thread(target=server.serve_forever, kwargs={"poll_interval": 0.02})
        thread.start()
        try:
            yield server
        finally:
            server.shutdown()
            thread.join()


class Vis:
    def __init__(self, process, port, token, work):
        self.http = Gateway(port, token)
        self.stream = http.client.HTTPConnection("127.0.0.1", port, timeout=120)
        try:
            self.build = self.http.ready(process).get("build")
            self.sid = session(self.http, work)
            seq = self.http.call(f"/v1/sessions/{self.sid}/seq")["seq"]
            self.stream.request("GET", f"/v1/events?sids={self.sid}:{seq}&app_patches=elided&app_opens=summary",
                                headers={**self.http.headers, "Accept": "text/event-stream"})
            self.events = self.stream.getresponse()
            if self.events.status != 200:
                raise RuntimeError(f"Vis did not open the event stream: HTTP {self.events.status}")
            while self.event()[0] != "subscription.ready":
                pass
        except BaseException:
            self.close()
            raise

    def event(self):
        name, data = "", []
        while line := self.events.readline():
            key, _, value = line.partition(b":")
            if not line.strip() and data:
                return name, json.loads(b"\n".join(data))
            if key == b"event":
                name = value.strip().decode()
            if key == b"data":
                data.append(value.strip())
        raise RuntimeError("Unexpected end of Vis event stream")

    def turn(self, prompt, kind):
        base = f"/v1/sessions/{self.sid}/turns"
        turn = self.http.call(base, {"request": prompt})["turn_id"]
        while True:
            name, row = self.event()
            if row.get("turn_id") != turn:
                continue
            if name == "turn.completed":
                finished = CLOCK()
                if row.get("status") != "completed" or answer(kind) not in json.dumps(row.get("content")):
                    raise RuntimeError(f"Unexpected Vis completion: {row}")
                return finished
            if name in ("turn.failed", "turn.cancelled", "turn.suspended"):
                raise RuntimeError(f"Unexpected Vis event: {name}: {row}")

    def close(self):
        if hasattr(self, "events"):
            self.events.close()
        self.stream.close()
        self.http.conn.close()


class Rpc:
    def __init__(self, process, work):
        self.process = process
        self.work = work
        self.request_id = 0

    def send(self, message):
        self.process.stdin.write(json.dumps(message) + "\n")
        self.process.stdin.flush()

    def read(self):
        line = self.process.stdout.readline()
        if not line:
            raise RuntimeError(f"Unexpected end of JSON stream (exit={self.process.poll()})")
        return json.loads(line)

    def call(self, operation, payload):
        self.request_id += 1
        self.send(self.request(operation, payload))
        while True:
            row = self.read()
            if row.get("id") == self.request_id:
                if "error" in row or row.get("success") is False:
                    raise RuntimeError(f"{operation} failed: {row}")
                return row.get("result", row.get("data"))

    def close(self):
        self.process.stdin.close()
        self.process.stdout.close()


class Codex(Rpc):
    def __init__(self, process, work):
        super().__init__(process, work)
        self.call("initialize", {"clientInfo": {"name": "harness-bench", "version": "1"}})
        self.send({"method": "initialized"})
        row = self.call("thread/start", {"cwd": str(work), "model": MODEL, "modelProvider": "harness"})
        self.thread = row["thread"]["id"]

    def request(self, operation, payload):
        return {"id": self.request_id, "method": operation, "params": payload}

    def turn(self, prompt, kind):
        self.request_id += 1
        self.send(self.request("turn/start", {"threadId": self.thread,
                       "input": [{"type": "text", "text": prompt, "text_elements": []}]}))
        final = None
        while True:
            row = self.read()
            method = row.get("method")
            data = row.get("params", {})
            if ("id" in row and "error" in row) or method == "error":
                raise RuntimeError(f"Codex turn failed: {row}")
            if "id" in row and method:
                raise RuntimeError(f"Unexpected Codex callback: {row}")
            if method == "item/completed" and data["item"]["type"] == "agentMessage":
                final = data["item"]["text"]
            if method == "turn/completed":
                finished = CLOCK()
                if data["turn"]["status"] != "completed" or final != answer(kind):
                    raise RuntimeError(f"Unexpected Codex turn: {data} (answer={final!r})")
                return finished


class Pi(Rpc):
    def __init__(self, process, work):
        super().__init__(process, work)
        self.call("get_state", {})

    def request(self, operation, payload):
        return {"id": self.request_id, "type": operation, **payload}

    def turn(self, prompt, kind):
        self.request_id += 1
        self.send(self.request("prompt", {"message": prompt}))
        final = None
        while True:
            row = self.read()
            if row.get("success") is False:
                raise RuntimeError(f"Pi prompt failed: {row}")
            if row.get("type") == "message_end" and row["message"]["role"] == "assistant":
                final = "".join(part["text"] for part in row["message"].get("content", []) if part["type"] == "text")
            if row.get("type") == "agent_end":
                finished = CLOCK()
                if final != answer(kind):
                    raise RuntimeError(f"Missing Pi answer: {final!r}; {str(row)[-1800:]}")
                return finished


@dataclass(frozen=True)
class Product:
    name: str
    binary: Path
    runtimes: Path | None = None
    resources: Path | None = None

    def prepare(self, home, port):
        user, state, work, tmp, runtime = (home / key for key in ("u", "s", "w", "t", "r"))
        for path in (user, state, work, tmp, runtime):
            path.mkdir(mode=0o700)
        endpoint = f"http://127.0.0.1:{port}/v1"
        # Do not inherit auth, host Vis paths or personal config. Use a failing
        # proxy for remote HTTP, and bypass it only for the loopback fixtures.
        env = {"HOME": str(user), "TMPDIR": str(tmp), "PATH": SAFE_PATH,
               "XDG_CONFIG_HOME": str(user / ".config"), "XDG_CACHE_HOME": str(user / ".cache"),
               "NO_PROXY": "127.0.0.1,localhost", "no_proxy": "127.0.0.1,localhost",
               **{key: "http://127.0.0.1:1" for key in
                  ("HTTP_PROXY", "HTTPS_PROXY", "ALL_PROXY", "http_proxy", "https_proxy", "all_proxy")}}
        command = [str(self.binary)]
        if self.name == "codex":
            env.update(CODEX_HOME=str(state), HARNESS_API_KEY=TOKEN)
            (state / "config.toml").write_text(f'''model = "{MODEL}"
model_provider = "harness"
model_context_window = 1000000
approval_policy = "never"
sandbox_mode = "workspace-write"
check_for_update_on_startup = false
[analytics]
enabled = false
[model_providers.harness]
name = "Harness loopback"
base_url = "{endpoint}"
env_key = "HARNESS_API_KEY"
wire_api = "responses"
supports_websockets = false
request_max_retries = 0
stream_max_retries = 0
''')
            return command + ["app-server", "--stdio"], env, work, Codex, ()
        if self.name == "pi":
            env.update(PI_CODING_AGENT_DIR=str(state), PI_OFFLINE="1")
            (state / "models.json").write_text(json.dumps({"providers": {"harness": {
                "baseUrl": endpoint, "api": "openai-completions", "apiKey": TOKEN,
                "models": [{"id": MODEL, "name": MODEL, "reasoning": False, "input": ["text"],
                            "contextWindow": 1000000, "maxTokens": 4096}],
            }}}))
            flags = ["--mode", "rpc", "--provider", "harness", "--model", MODEL, "--thinking", "off",
                     "--no-extensions", "--no-skills", "--no-context-files", "--no-prompt-templates"]
            return command + flags, env, work, Pi, ()
        if self.runtimes:
            shutil.copytree(self.runtimes, state / "runtimes", symlinks=True)
            # Measure an installed package, not the digest cache's copy-time guard.
            time.sleep(1.05)
        env.update(VIS_HOME=str(state), VIS_RUNTIME_DIR=str(runtime), VIS_DB_PATH=str(state / "vis.mdb"),
                   VIS_NO_AUTO_INSTALL="1", OPT_OUT_TRACKING="true", ORT_DISABLE_TELEMETRY="1")
        if self.resources:
            env["VIS_GATEWAY_RESOURCES"] = str(self.resources)
        (state / "config.yml").write_text(f'''providers:
  - id: harness
    base_url: {endpoint}
    api_style: openai-compatible-chat
    api_key: {TOKEN}
    models:
      - name: {MODEL}
        context: 1000000
        is_tools_supported: true
''')
        token = str(uuid.uuid4())
        token_file = state / "gateway.token"
        token_file.touch(mode=0o600)
        token_file.write_text(token + "\n")
        with socket.socket() as sock:
            sock.bind(("127.0.0.1", 0))
            gateway_port = sock.getsockname()[1]
        flags = ["gateway", "start", "--host", "127.0.0.1", "--port", str(gateway_port),
                 "--token-file", str(token_file), "--db", env["VIS_DB_PATH"], "--require-token"]
        return command + flags, env, work, Vis, (gateway_port, token)


def timed_out(_sig, _frame):
    raise TimeoutError("The client did not finish within the time limit")


@contextmanager
def deadline(seconds):
    signal.setitimer(signal.ITIMER_REAL, seconds)
    try:
        yield
    finally:
        signal.setitimer(signal.ITIMER_REAL, 0)


def measure(product, kind, count, usage, server):
    with tempfile.TemporaryDirectory(prefix="hb-", dir="/private/tmp") as temporary:
        home = Path(temporary)
        argv, env, work, adapter, args = product.prepare(home, server.server_port)
        with (home / "client.log").open("w+") as log:
            cold = CLOCK()
            load = os.getloadavg()[0]
            use_pipe = adapter is not Vis
            child = sp.Popen(argv, cwd=work, env=env, stdin=sp.PIPE if use_pipe else sp.DEVNULL,
                             stdout=sp.PIPE if use_pipe else log, stderr=log, text=True, start_new_session=True)
            client = None
            try:
                with deadline(120):
                    client = adapter(child, work) if use_pipe else adapter(child, *args, work)
                rows = []
                for index in range(1, count + 1):
                    with server.lock:
                        server.turn = (kind, index)
                        server.exchanges = []
                        server.error = None
                    before = usage.sample(child.pid)
                    prompt = f"{expected(kind)} Turn {index:03d}."
                    with deadline(120):
                        began = CLOCK()
                        finished = client.turn(prompt, kind)
                    after = usage.sample(child.pid)
                    with server.lock:
                        exchanges = server.exchanges[:]
                        error = server.error
                    if error or len(exchanges) != (2 if kind == "tool" else 1):
                        raise RuntimeError(f"Expected scripted provider calls, got {exchanges}. Error: {error}")
                    provider_ms = sum(e.sent_ns - e.arrival_ns for e in exchanges) / MS
                    latency = (finished - began) / MS
                    upstream = (exchanges[0].arrival_ns - began) / MS
                    downstream = (finished - exchanges[-1].sent_ns) / MS
                    main_cpu = (after["cpu_s"] - before["cpu_s"]) * 1000
                    child_cpu = (after["child_cpu_s"] - before["child_cpu_s"]) * 1000
                    rows.append(dict(index=index, load_1m=os.getloadavg()[0], latency_ms=latency,
                                     provider_ms=provider_ms, overhead_ms=latency - provider_ms,
                                     before_provider_ms=upstream, after_provider_ms=downstream,
                                     between_requests_ms=sum(b.arrival_ns - a.sent_ns
                                                             for a, b in zip(exchanges, exchanges[1:])) / MS,
                                     cpu_ms=main_cpu + child_cpu, main_cpu_ms=main_cpu,
                                     child_cpu_ms=child_cpu, rss_mib=after["tree_rss"] / 2**20,
                                     request_kib=sum(e.request_bytes for e in exchanges) / 1024,
                                     requests=[vars(e) for e in exchanges]))
                    if index == 1:
                        cold_ms = (finished - cold) / MS
                return {"client_build": getattr(client, "build", None), "load_start_1m": load,
                        "load_end_1m": os.getloadavg()[0], "cold_ms": cold_ms, "turns": rows,
                        "summary": summarize(rows) | {"cold_ms": cold_ms}}
            except Exception as error:
                log.seek(0, os.SEEK_END)
                log.seek(max(0, log.tell() - 8000))
                trace = log.read()
                if args:
                    trace = trace.replace(args[1], "[token]")
                raise RuntimeError(f"{product.name}/{kind}: {error}; provider={getattr(server, 'error', None)}\n{trace}") from None
            finally:
                try:
                    if client:
                        client.close()
                finally:
                    harness.stop(child)


def summarize(rows):
    def slope(values):
        if len(values) < 2:
            return 0
        mean = (len(values) - 1) / 2
        return 100 * sum((i - mean) * value for i, value in enumerate(values)) / sum(
            (i - mean) ** 2 for i in range(len(values)))

    report = {}
    for key in ("latency_ms", "overhead_ms", "provider_ms", "before_provider_ms", "after_provider_ms",
                "between_requests_ms", "cpu_ms", "rss_mib", "request_kib"):
        values = [row[key] for row in rows]
        report[key + "_slope_per_100"] = slope(values)
        if len(values) > 21:
            report[key + "_warm_slope_per_100"] = slope(values[20:])
        for name, group in [("all", values), ("first", values[:20]), ("last", values[-20:])]:
            report[f"{key}_{name}_p50"] = statistics.median(group)
            report[f"{key}_{name}_p95"] = percentile(group, .95)
    return report


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--products", nargs="+", default=PRODUCTS, choices=PRODUCTS)
    parser.add_argument("--kinds", nargs="+", default=("text", "tool"), choices=("text", "tool"))
    for name in PRODUCTS:
        parser.add_argument(f"--{name}", type=Path, help=f"Path to the {name} executable.")
    for name in ("rust-runtimes", "rust-resources"):
        parser.add_argument(f"--{name}", type=Path)
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("--text-turns", type=int, default=300)
    parser.add_argument("--tool-turns", type=int, default=100)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    if sys.platform != "darwin" or min(args.runs, args.text_turns, args.tool_turns) < 1:
        parser.error("Use macOS and positive run and turn counts.")
    if len(set(args.products)) != len(args.products) or len(set(args.kinds)) != len(args.kinds):
        parser.error("Select each product and workload only once.")
    products = {}
    for name in args.products:
        binary = getattr(args, name.replace("-", "_"))
        if not binary:
            parser.error(f"Supply --{name}.")
        prefix = "rust" if name in ("vis-micro", "vis") else name
        paths = [getattr(args, f"{prefix}_{key}", None) for key in ("runtimes", "resources")]
        if name in ("vis-micro", "vis") and not paths[0]:
            parser.error(f"Supply --{prefix}-runtimes with the installed runtime store.")
        products[name] = Product(name, binary.resolve(strict=True),
                                 *(path.resolve(strict=True) if path else None for path in paths))
    usage = ProcessUsage()
    counts = {"text": args.text_turns, "tool": args.tool_turns}
    results = {name: {kind: {"runs": []} for kind in args.kinds} for name in products}
    report = {"machine": os.uname().machine, "os": os.uname().release, "turn_counts": counts,
              "runs_per_product": args.runs, "products": results}
    with provider() as server:
        for repetition in range(args.runs):
            offset = repetition % len(products)
            order = args.products[offset:] + args.products[:offset]
            for name in order:
                for kind in args.kinds:
                    row = results[name][kind]
                    print(f"Run {repetition + 1}/{args.runs}: {name}/{kind}, load {os.getloadavg()[0]:.1f}",
                          file=sys.stderr, flush=True)
                    row["runs"].append(measure(products[name], kind, counts[kind], usage, server))
                    summaries = [r["summary"] for r in row["runs"]]
                    row["median"] = {key: statistics.median(s[key] for s in summaries) for key in summaries[0]}
                    args.output.write_text(json.dumps(report, indent=2) + "\n")
                    print(f"  p50 {row['runs'][-1]['summary']['latency_ms_all_p50']:.1f} ms", file=sys.stderr, flush=True)


SAFE_PATH = "/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"

if __name__ == "__main__":
    signal.signal(signal.SIGALRM, timed_out)
    signal.signal(signal.SIGTERM, lambda sig, _: sys.exit(128 + sig))
    main()
