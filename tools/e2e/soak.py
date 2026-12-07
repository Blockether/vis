#!/usr/bin/env python3
"""Check a release gateway for resource growth and turn loss under loopback load."""

import argparse
from concurrent.futures import ThreadPoolExecutor
from contextlib import closing, contextmanager
import http.client
import json
import math
import os
from pathlib import Path
import runpy
import shutil
import signal
import socket
import subprocess as sp
import sys
import tempfile
import threading
import time
import traceback
import uuid

import bench
import soak_observe as watch


ROOT = Path(__file__).resolve().parents[2]
TERMINALS = {"turn.completed", "turn.cancelled", "turn.failed", "turn.suspended"}
SAMPLE_SECONDS = 10
IDLE_SECONDS = 6
SWEEP_MS = 250
REQUEST_SECONDS = 30
PARK = "Ask the soak restart question."
PARKED_ANSWER = "The guest received Robin."
PROOF = json.loads(Path(__file__).with_name("runtime-package-proof.json").read_text())


def copy_tree(source, target):
    if sys.platform == "darwin":
        sp.run(["/bin/cp", "-Rc", source, target], check=True)
    else:
        shutil.copytree(source, target, symlinks=True)


def port_for(provider):
    while True:
        with socket.socket() as sock:
            sock.bind(("127.0.0.1", 0))
            port = sock.getsockname()[1]
        if port not in {7890, provider}:
            return port


class Runtime:
    def __init__(self, path):
        manifest = json.loads(path.read_text())
        self.id = manifest["id"]
        commands = manifest["commands"]
        self.session = Path(commands["session"][0]).name
        self.extension = next(Path(arg).name for arg in commands["extension"] if arg.endswith(".py"))
        tool = manifest["session"]["tool"]
        if isinstance(tool, str):
            tool = json.loads((path.parent / tool).read_text())
        self.tool = tool["name"]
        self.parameter = tool["source_parameter"]


class Model:
    def __init__(self, runtime):
        self.runtime = runtime
        self.holds = {}
        self.lock = threading.Lock()

    @contextmanager
    def cancel(self):
        tag = str(uuid.uuid4())
        arrived, release = threading.Event(), threading.Event()
        with self.lock:
            self.holds[tag] = (arrived, release)
        try:
            yield f"{bench.provider.HOLD} {tag}", arrived
        finally:
            release.set()
            with self.lock:
                self.holds.pop(tag)

    def held(self, user):
        # The provider calls this after its first streamed frame is flushed.
        with self.lock:
            gate = next((v for key, v in self.holds.items() if key in user), None)
        if gate is not None:
            arrived, release = gate
            arrived.set()
            release.wait(REQUEST_SECONDS)

    def chat(self, body):
        messages = body.get("messages", [])
        user = next((json.dumps(row.get("content", "")) for row in reversed(messages)
                     if row["role"] == "user"), "")
        if PARK not in user:
            return None
        results = {row.get("tool_call_id"): str(row.get("content", ""))
                   for row in messages if row["role"] == "tool"}
        if "soak-input" in results:
            output = results["soak-input"]
            return {"content": PARKED_ANSWER if "Answer: Robin" in output else output}, "stop"
        step = "input" if "soak-settled" in results else "settled"
        return {"tool_calls": [{"index": 0, "id": f"soak-{step}", "type": "function", "function": {
            "name": self.runtime.tool, "arguments": json.dumps({self.runtime.parameter: PROOF[step]}),
        }}]}, "tool_calls"


class Session:
    def __init__(self, client, sid):
        self.client = client
        self.sid = sid
        self.path = f"/v1/sessions/{sid}"
        self.cursor = client.call(self.path + "/seq")["seq"]
        self.terminals = {}

    @classmethod
    def create(cls, client, work):
        return cls(client, bench.session(client, work))

    def submit(self, prompt):
        return self.client.call(self.path + "/turns", {"request": prompt})["turn_id"]

    def turn_path(self, tid):
        return f"{self.path}/turns/{tid}"

    def status(self, tid):
        return self.client.call(self.turn_path(tid))

    def expect(self, tid, status, answer=None):
        def done():
            row = self.status(tid)
            return row if row["status"] in bench.TERMINAL else None

        row = watch.until(f"turn {tid} reaches {status}", done, seconds=REQUEST_SECONDS)
        if row["status"] != status or (answer and answer not in json.dumps(row["content"])):
            raise RuntimeError(f"Turn {tid} did not reach {status}: {row}.")
        self.terminals[tid] = "turn." + status
        return row

    def check_replay(self):
        cursor = self.cursor
        # Query through the head after the turn is saved and its terminal was streamed.
        head = self.client.call(self.path + "/seq")["seq"]
        seen = []
        while cursor < head:
            page = self.client.call(f"{self.path}/events-since?cursor={cursor}&replay=full")
            seen.extend(page["events"])
            if page["cursor"] <= cursor:
                raise RuntimeError(f"Replay stopped advancing for session {self.sid}.")
            cursor = page["cursor"]
        check_terminals(seen, self.terminals)

    @contextmanager
    def stream(self):
        conn = http.client.HTTPConnection(self.client.conn.host, self.client.conn.port,
                                          timeout=REQUEST_SECONDS)
        with closing(conn):
            headers = dict(self.client.headers, Accept="text/event-stream", Connection="close")
            conn.request("GET", "/v1/attach", headers=headers)
            with closing(conn.getresponse()) as reply:
                if reply.status != 200 or "text/event-stream" not in reply.headers.get("Content-Type", ""):
                    raise RuntimeError(f"Open attach for {self.sid}: HTTP {reply.status}: {reply.read(4096)!r}")
                events = frames(reply)
                ready = stream_until(events, lambda event: event["type"] == "stream.ready")
                control = self.client.call(f"/v1/attach/{ready['stream_id']}", {
                    "attach": [{"session_id": self.sid, "attach_id": 1}],
                })
                if control["attached"] != [{"session_id": self.sid, "attach_id": 1}]:
                    raise RuntimeError(f"Cannot attach session {self.sid}: {control}.")
                stream_until(events, lambda event: event["type"] == "session.attached")
                yield with_terminals(events)

    def flush_streams(self, *streams):
        title = "Soak end of stream check"
        self.client.call(self.path, {"title": title}, method="PATCH")
        for stream in streams:
            stream_until(stream, lambda row: row["type"] == "session.title_updated" and row.get("title") == title)

    def fork_delete(self, tid):
        reply = self.client.call(self.path + "/forks", {"through_turn_id": tid})
        child = reply["session"]["id"]
        if child == self.sid:
            raise RuntimeError("The fork has the same ID as its parent.")
        self.client.call(f"/v1/sessions/{child}", method="DELETE", decode=False)

    def delete(self, state):
        self.client.call(self.path, method="DELETE", decode=False)
        checkpoint = state / "runtime-state" / self.sid
        if checkpoint.exists() or checkpoint.with_suffix(".history").exists():
            raise RuntimeError(f"Deleted session {self.sid} still has a runtime checkpoint.")


def frames(reply):
    data = []
    for line in reply:
        if line.startswith(b"data:"):
            data.append(line[5:].lstrip().rstrip(b"\r\n"))
        elif line in {b"\n", b"\r\n"} and data:
            yield json.loads(b"\n".join(data))
            data.clear()
    raise RuntimeError("The SSE stream closed before the expected event.")


def stream_until(events, matches):
    until = time.monotonic() + REQUEST_SECONDS
    for event in events:
        if matches(event):
            return event
        if time.monotonic() >= until:
            break
    raise RuntimeError("The SSE stream did not send the expected event.")


def terminal(events, tid, expected):
    matched = stream_until(events, lambda event: event.get("turn_id") == tid and event["type"] in TERMINALS)
    if matched["type"] != expected:
        raise RuntimeError(f"Turn {tid}: expected {expected}, got {matched['type']}.")


def with_terminals(events, seen=None):
    if seen is None:
        seen = {}
    for event in events:
        if event["type"] in TERMINALS:
            tid = event.get("turn_id")
            if tid in seen:
                raise RuntimeError(f"Duplicate terminal event for turn {tid}: {seen[tid]}, {event['type']}.")
            seen[tid] = event["type"]
        yield event


def check_terminals(events, expected):
    actual = {}
    for _ in with_terminals(events, actual):
        pass
    if actual != expected:
        raise RuntimeError(f"Terminal events do not match: expected {expected}, got {actual}.")


def play(session, live, kind, model):
    began = time.monotonic()
    answer = {"text": "Hello from the scripted provider.", "tool": "The result is 42."}.get(kind)
    if kind == "cancel":
        with model.cancel() as (prompt, held):
            tid = session.submit(prompt)
            if not held.wait(REQUEST_SECONDS):
                raise RuntimeError(f"The provider did not stream for cancelled turn {tid}.")
            session.client.call(session.turn_path(tid) + "/cancel", {})
        status = "cancelled"
    else:
        tid = session.submit(bench.provider.TEXT if kind == "text" else bench.provider.TOOL)
        status = "completed"
    terminal(live, tid, "turn." + status)
    session.expect(tid, status, answer)
    elapsed = 1000 * (time.monotonic() - began)
    if kind == "tool":
        trace = session.client.call(session.turn_path(tid) + "/trace")["iterations"]
        forms = trace[0]["forms"] if trace else []
        if (len(trace) != 2 or len(forms) != 1 or forms[0]["tool_name"] != model.runtime.tool
                or (forms[0].get("stdout") or "").strip() != "42"):
            raise RuntimeError(f"The confined worker did not return 42: {trace}.")
    return tid, elapsed


def cycle(port, token, headers, work, state, model):
    client = bench.Gateway(port, token)
    client.headers.update(headers)
    with closing(client.conn):
        session = Session.create(client, work)
        with session.stream() as live, session.stream() as lagging:
            text = play(session, live, "text", model)
            # Native forks do not yet copy runtime checkpoints.
            session.fork_delete(text[0])
            results = {"text": text, **{kind: play(session, live, kind, model) for kind in ("cancel", "tool")}}
            # This client has not read any turn frames while the other client ran three turns.
            for kind, (tid, _) in results.items():
                terminal(lagging, tid, "turn.cancelled" if kind == "cancel" else "turn.completed")
            session.flush_streams(live, lagging)
        session.check_replay()
        session.delete(state)
        return {kind: ms for kind, (_, ms) in results.items()}


def workers(root, role=None):
    # The copied runtime path identifies this test's workers even after reparenting.
    runtime = str(root / "state" / "runtimes") + os.sep
    return {row.identity for row in watch.processes().values() if runtime in row.command
            and (role is None or role in row.command)}


def no_workers(root, role=None, *, seconds=3):
    def stopped():
        return not workers(root, role)

    watch.until(f"{role or 'all package'} workers exit: {root.name}", stopped, seconds=seconds)


def scratch_dirs(root):
    return set((root / "tmp").glob("vis-turn-*"))


def idle_and_delete(host, root, work, model):
    initial = scratch_dirs(root)
    session = Session.create(host, work)
    with session.stream() as live:
        play(session, live, "tool", model)
        before = workers(root, model.runtime.session)
        if not before or scratch_dirs(root) == initial:
            raise RuntimeError("No live session worker and scratch directory after the tool.")
        no_workers(root, model.runtime.session, seconds=IDLE_SECONDS + 2)
        watch.until("idle worker scratch removal", lambda: scratch_dirs(root) == initial, seconds=3)
        play(session, live, "tool", model)
        after = workers(root, model.runtime.session)
        if not after or before & after:
            raise RuntimeError("The idle session did not start a fresh worker.")
    session.check_replay()
    session.delete(root / "state")
    no_workers(root, model.runtime.session)
    watch.until("deleted worker scratch removal", lambda: scratch_dirs(root) == initial, seconds=3)


def extension(host, command, env, root, project, runtime, *, install):
    if install:
        source = root / "fixture"
        source.mkdir()
        (source / "vis-extension.json").write_text(json.dumps({
            "contract_version": 2, "name": "soak-worker", "version": "1.0.0", "category": "tools",
            "description": "Return the test result.", "implementations": {runtime.id: "extension.py"},
            "tools": [{"id": "ping", "doc": "Return the test result.", "parameters": [],
                       "result": {"type": "string"}}],
        }))
        (source / "extension.py").write_text("from blockether import vis\n\next = vis.Extension()\n\n"
                                            "@ext.tool\ndef ping():\n    return 'ready'\n")
        try:
            sp.run([*command, "--runtime", runtime.id, "extension", "install", str(source), "--trust", "--project"],
                   env=env, cwd=project, check=True, capture_output=True, text=True, timeout=REQUEST_SECONDS)
        except sp.CalledProcessError as error:
            detail = (error.stderr or error.stdout or "").strip()[-2000:]
            raise RuntimeError(f"Cannot install the soak extension (exit {error.returncode}): {detail}") from None
    prior = workers(root, runtime.extension)
    session = Session.create(host, project)
    row = host.call("/v1/extensions/reload", {"scope": "session", "target_id": session.sid})
    if row["loaded"] != 1 or row["failed"] != 0:
        raise RuntimeError(f"The confined extension did not load: {row}.")
    current = workers(root, runtime.extension)
    if not current - prior:
        raise RuntimeError("No live extension worker after reload.")
    return session, len(current - prior)


def park(host, work):
    session = Session.create(host, work)
    tid = session.submit(PARK)
    path = session.path + "/views/input"
    form, = watch.until("the parked input View", lambda: host.call(path)["requests"], seconds=REQUEST_SECONDS)
    if len(host.call(session.turn_path(tid) + "/trace")["iterations"]) != 1:
        raise RuntimeError("The first iteration was not saved before parking.")
    row = host.call("/v1/admin/drain", {"timeout_ms": 0, "grace_ms": 2_000})
    if row != {"parked": 1, "forced": 1, "running": 0} or session.status(tid)["status"] != "streaming":
        raise RuntimeError(f"The active turn did not park for restart: {row}.")
    return session.sid, session.cursor, tid, form["id"]


def resume(host, receipt, state):
    sid, cursor, tid, prior = receipt
    session = Session(host, sid)
    session.cursor = cursor
    with session.stream() as live:
        path = session.path + "/views/input"
        forms = watch.until("the restored input View", lambda: host.call(path)["requests"], seconds=REQUEST_SECONDS)
        form, = forms
        if form["id"] == prior:
            raise RuntimeError("Restart reused a dead worker's input View.")
        row = host.call(f"{session.path}/views/{form['id']}/actions", {"action": "submit", "values": {"name": "Robin"}})
        if not row["is_accepted"]:
            raise RuntimeError(f"The restored worker refused the answer: {row}.")
        terminal(live, tid, "turn.completed")
        session.expect(tid, "completed", PARKED_ANSWER)
        session.flush_streams(live)
    trace = host.call(session.turn_path(tid) + "/trace")["iterations"]
    if len(trace) != 3 or trace[0]["forms"][0]["stdout"].strip() != "settled-before-input":
        raise RuntimeError(f"Restart lost the iteration checkpoint: {trace}.")
    session.check_replay()
    session.delete(state)


@contextmanager
def launch(product, root, provider_port, token, segment, report):
    user, state, temp, runtime_dir, work = (root / key for key in ("user", "state", "tmp", "run", "work"))
    for directory in (user, state, temp, runtime_dir, work):
        directory.mkdir(mode=0o700, exist_ok=True)
    token_path = state / "gateway.token"
    token_path.touch(mode=0o600)
    token_path.write_text(token + "\n")
    (state / "config.yml").write_text(f"""providers:
  - id: script
    base_url: http://127.0.0.1:{provider_port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: {bench.provider.MODEL}
        is_tools_supported: true
""")
    db = state / watch.DB_DIR
    env = {"HOME": str(user), "VIS_HOME": str(state), "TMPDIR": str(temp), "PATH": "/usr/bin:/bin:/usr/sbin:/sbin",
           "VIS_RUNTIME_DIR": str(runtime_dir), "VIS_DB_PATH": str(db), "VIS_NO_AUTO_INSTALL": "1",
           "OPT_OUT_TRACKING": "true", "ORT_DISABLE_TELEMETRY": "1",
           "VIS_ENV_IDLE_TTL_MS": str(IDLE_SECONDS * 1000), "VIS_ENV_REAPER_INTERVAL_MS": str(SWEEP_MS)}
    command, extra = product.launch(user)
    env.update(extra)
    inference = product.resources / "inference"
    if inference.is_dir():
        env["VIS_INFERENCE_LIB_DIR"] = str(inference)
    port = port_for(provider_port)
    host = bench.Gateway(port, token)
    with (root / f"gateway-{segment}.log").open("w+") as log, closing(host.conn):
        started = time.monotonic()
        child = sp.Popen([*command, "gateway", "start", "--host", "127.0.0.1", "--port", str(port),
                          "--token-file", str(token_path), "--db", str(db), "--require-token"],
                         cwd=work, env=env, stdin=sp.DEVNULL, stdout=log, stderr=log, start_new_session=True)
        try:
            protocol = host.ready(child)
            if protocol.get("build") != product.commit[:12]:
                raise RuntimeError(f"Expected build {product.commit[:12]}, got {protocol.get('build')}.")
            report["startup_ms"].append(round(1000 * (time.monotonic() - started)))
            yield host, command, env, child, port
            if child.poll() is not None:
                raise RuntimeError(f"Gateway exited before shutdown: {child.returncode}.")
            child.terminate()
            if child.wait(timeout=12) != 0:
                raise RuntimeError(f"Gateway did not stop cleanly: {child.returncode}.")
            no_workers(root)
            if scratch_dirs(root):
                raise RuntimeError("Session scratch directories remain after shutdown.")
            closed = watch.storage(state)
            report["shutdown"].append(closed)
            if not closed["db_bytes"] or closed["wal_bytes"]:
                raise RuntimeError(f"SQLite did not checkpoint at shutdown: {closed}.")
        except Exception as error:
            log.seek(0, os.SEEK_END)
            log.seek(max(0, log.tell() - 8000))
            detail = "".join(traceback.format_exception(error))
            raise RuntimeError(f"{detail}\n{log.read()}".replace(token, "[token]")) from None
        finally:
            # Stop the gateway even if the host cannot start the process scanner.
            if child.poll() is None:
                child.terminate()
                try:
                    child.wait(timeout=12)
                except sp.TimeoutExpired:
                    child.kill()
                    child.wait(timeout=5)
            bench.harness.stop(child)
            # Report a survivor before cleaning it up. Never signal unrelated PIDs.
            lost = workers(root)
            for pid, started in lost:
                process = watch.processes().get(pid)
                if process is not None and process.identity == (pid, started):
                    try:
                        os.kill(pid, signal.SIGKILL)
                    except ProcessLookupError:
                        pass
            if lost:
                raise RuntimeError(f"Package workers survived gateway exit: {sorted(lost)}.")


class Sampler:
    def __init__(self, pid, port, token, headers, state, collect):
        self.pid = pid
        self.client = bench.Gateway(port, token)
        self.client.headers.update(headers)
        self.state = state
        self.collect = collect
        self.stop = threading.Event()
        self.error = None

    def read(self):
        row = watch.sample(self.pid, self.state)
        metrics = self.client.call("/metrics")
        metrics["per_session_count"] = len(metrics.pop("per_session"))
        self.collect({**row, "scratch_dirs": len(scratch_dirs(self.state.parent)),
                      "metrics": metrics, "load_1m": os.getloadavg()[0]})

    def sample_loop(self):
        deadline = time.monotonic() + SAMPLE_SECONDS
        try:
            while not self.stop.wait(max(0, deadline - time.monotonic())):
                self.read()
                deadline += SAMPLE_SECONDS
        except Exception as error:
            self.error = error
            self.stop.set()

    def __enter__(self):
        try:
            self.read()
        except BaseException:
            self.client.conn.close()
            raise
        self.thread = threading.Thread(target=self.sample_loop, name="soak-sampler")
        self.thread.start()
        return self

    def check(self):
        if self.error is not None:
            raise self.error

    def __exit__(self, kind, *_):
        self.stop.set()
        self.thread.join()
        with closing(self.client.conn):
            if kind is None:
                self.check()
                self.read()


def load(pool, sampler, duration, count, clients, interval, port, token, headers, work, model, collect):
    start = time.monotonic()
    due = start
    root = work.parent
    state = root / "state"
    if count is not None:
        interval = duration / math.ceil(count / clients)
    while True:
        sampler.check()
        remaining = start + duration - time.monotonic()
        if count == 0 or count is None and remaining <= 0:
            if remaining > 0:
                time.sleep(remaining)
            return
        if due > time.monotonic():
            time.sleep(max(0, min(due, start + duration) - time.monotonic()))
            if count is None and time.monotonic() >= start + duration:
                return
        width = clients if count is None else min(clients, count)
        jobs = [pool.submit(cycle, port, token, headers, work / str(i), state, model) for i in range(width)]
        for job in jobs:
            collect(job.result())
        no_workers(root, model.runtime.session)
        watch.until("batch scratch removal", lambda: not scratch_dirs(root), seconds=3)
        if count is not None:
            count -= width
        due = max(due + interval, time.monotonic())


def validate(report, quick):
    keys = {"rss_bytes": lambda start: max(4 * watch.MIB, start * 0.05),
            "tree_rss_bytes": lambda start: max(8 * watch.MIB, start * 0.08), "open_fds": 3, "threads": 2}
    for segment in (0, 1):
        rows = [row for row in report["samples"] if row["boot"] == segment]
        slopes = {name: watch.trend(rows, name, limit) for name, limit in keys.items()}
        report["slopes"].append(slopes)
        for name, result in slopes.items():
            if result is None and not quick:
                raise RuntimeError(f"Not enough samples in boot {segment} for the {name} slope.")
            if result is not None and result["failed"]:
                raise RuntimeError(f"Sustained {name} growth in boot {segment}: {result}.")
        reused = watch.checkpointed(rows)
        report["wal_reuse"].append(reused)
        if not reused and any(row["wal_header"] and row["wal_bytes"] >=
                              32 + 1000 * (24 + row["wal_header"]["page_bytes"]) for row in rows):
            raise RuntimeError(f"The WAL reached 1000 pages without observed reuse in boot {segment}.")


def record(product, runtime, duration, count, clients, interval, output, quick):
    began = time.monotonic()
    durations = {kind: [] for kind in bench.KINDS}
    model = Model(runtime)
    token = str(uuid.uuid4())
    lock = threading.Lock()
    report = {"edition": product.name, "commit": product.commit, "binary_bytes": product.binary.stat().st_size,
              "complete": False, "clients": clients, "target_load_seconds": duration, "load_start_1m": os.getloadavg()[0],
              "startup_ms": [], "shutdown": [], "turns": {}, "samples": [], "slopes": [], "wal_reuse": [],
              "forks": 0, "extension_workers_started": 0, "idle_delete_checks": 0, "parked_turns": 0}

    def checkpoint():
        report["elapsed_seconds"] = round(time.monotonic() - began, 3)
        report["load_end_1m"] = os.getloadavg()[0]
        report["turns"].update({k: {"count": len(values), "p50_ms": bench.percentile(values, 0.50),
                                    "p95_ms": bench.percentile(values, 0.95)}
                                for k, values in durations.items() if values})
        if output:
            temporary = output.with_name(output.name + ".tmp")
            temporary.write_text(json.dumps(report, indent=2) + "\n")
            temporary.replace(output)

    def observe(row):
        with lock:
            report["samples"].append({"boot": segment, "elapsed": time.monotonic() - began, **row})
            checkpoint()
        print(f"Boot {segment + 1}; {report['elapsed_seconds']:.0f} s; {report['forks']} cycles; "
              f"RSS {row['rss_bytes'] // watch.MIB} MiB; {row['open_fds']} FDs; {row['children']} children", flush=True)

    def collect(result):
        with lock:
            for kind, ms in result.items():
                durations[kind].append(ms)
            report["forks"] += 1

    try:
        with tempfile.TemporaryDirectory(prefix="vgsoak-") as temp, \
                bench.provider.provider(chat=model.chat, hold=model.held) as provider_port, \
                ThreadPoolExecutor(max_workers=clients) as pool:
            if provider_port == 7890:
                raise RuntimeError("The provider selected the installed gateway port.")
            root = Path(temp).resolve()
            work, state, project = (root / key for key in ("work", "state", "extension-project"))
            for folder in (state, work, project, *(work / str(i) for i in range(clients))):
                folder.mkdir(mode=0o700)
            copy_tree(product.runtimes, state / "runtimes")
            receipt = None
            for segment in (0, 1):
                with launch(product, root, provider_port, token, segment, report) as (host, command, env, child, port):
                    if receipt is not None:
                        resume(host, receipt, state)
                        report["parked_turns"] += 1
                    ext, started = extension(host, command, env, root, project, runtime, install=segment == 0)
                    report["extension_workers_started"] += started
                    idle_and_delete(host, root, work, model)
                    report["idle_delete_checks"] += 1
                    with Sampler(child.pid, port, token, host.headers, state, observe) as sampler:
                        load(pool, sampler, duration / 2, count // 6 if count is not None else None,
                             clients, interval, port, token, host.headers, work, model, collect)
                    # Reload warms a project-owned worker. It may outlive this session.
                    ext.delete(state)
                    if segment == 0:
                        receipt = park(host, work)
                checkpoint()
        validate(report, quick)
        report["complete"] = True
    except BaseException as error:
        report["error"] = str(error)
        raise
    finally:
        checkpoint()
    print(json.dumps({key: value for key, value in report.items() if key != "samples"}, indent=2))


def interrupted(sig, _frame):
    raise SystemExit(128 + sig)


def main():
    signal.signal(signal.SIGTERM, interrupted)
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("archive", type=Path, nargs="?", help="A local release archive.")
    parser.add_argument("--binary", type=Path, help="A stripped release executable.")
    parser.add_argument("--edition", choices=("vis-micro", "vis"))
    parser.add_argument("--commit", help="Full build commit; default: this Git HEAD.")
    parser.add_argument("--resources", type=Path, default=ROOT / "target/soak/resources")
    parser.add_argument("--runtimes", type=Path, default=ROOT / "target/soak/runtimes")
    parser.add_argument("--clients", type=int, default=3)
    parser.add_argument("--seconds", type=float, help="Total load time, excluding setup and restart.")
    parser.add_argument("--turns", type=int, help="Run exactly this many mixed turns; a multiple of six.")
    parser.add_argument("--interval", type=float, default=4, help="Target seconds between client batches.")
    parser.add_argument("--quick", action="store_true", help="Run 20 seconds of load plus setup and restart.")
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    if (args.clients < 1 or (args.seconds is not None and (not math.isfinite(args.seconds) or args.seconds <= 0))
            or not math.isfinite(args.interval) or args.interval <= 0
            or (args.turns is not None and (args.turns < 6 or args.turns % 6))):
        parser.error("Use positive clients, seconds and interval; turns must be a positive multiple of six.")
    if args.archive and (args.binary or args.commit):
        parser.error("An archive supplies the executable and commit.")
    if args.output is not None:
        args.output.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="vgsoak-bundle-") as bundle:
        if args.archive:
            resources = Path(bundle).resolve()
            manifest = runpy.run_path(str(ROOT / "bin/test-release"))["verify"](args.archive.resolve(), resources)
            edition = manifest["edition"]
            if edition not in {"vis-micro", "vis"} or (args.edition and args.edition != edition):
                parser.error("The archive edition does not match the selected edition.")
            commit, binary = manifest["commit"], resources / "vis-agent-native"
            runtimes = resources / "runtimes"
        else:
            edition = args.edition or "vis-micro"
            commit = args.commit or bench.checked("git", "rev-parse", "HEAD", cwd=ROOT)
            binary = (args.binary or (ROOT / "target/release" / edition)).resolve(strict=True)
            resources = args.resources.resolve(strict=True)
            runtimes = args.runtimes.resolve(strict=True)
        default = 20 if args.quick else 1800 if edition == "vis-micro" else 900
        duration = args.seconds if args.seconds is not None else default
        product = bench.Product(edition, binary, commit, resources, runtimes, 0)
        manifests = list(runtimes.glob(f"{bench.RUNTIME}/*/vis-runtime.json"))
        if len(manifests) != 1:
            parser.error("Stage exactly one copy of the stock session and extension runtime.")
        record(product, Runtime(manifests[0]), duration, args.turns, args.clients, args.interval, args.output, args.quick)


if __name__ == "__main__":
    main()
