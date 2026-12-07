#!/usr/bin/env -S uv run --no-project
"""Compare the two Vis editions with the same loopback workload on macOS."""

import argparse
from contextlib import ExitStack
import ctypes
import errno
from dataclasses import dataclass
import http.client
import json
import math
import os
import platform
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

ROOT = Path(__file__).resolve().parents[2]
sys.dont_write_bytecode = True
sys.path.insert(0, str(ROOT / "tools/testenv"))
import provider
import harness

INTERVAL = 0.02
TERMINAL = {"completed", "cancelled", "failed", "suspended"}
KINDS = ("text", "tool", "cancel")
ENGINES = ("vis-micro", "vis")
READ = "/v1/sessions?limit=1"
DISTRIBUTION = ROOT / "contract/engine/resources/META-INF/vis/distribution.json"
RUNTIME = json.loads(DISTRIBUTION.read_text())["runtime"]


def checked(*argv, cwd=None):
    return sp.check_output(argv, cwd=cwd, text=True).strip()


def payload_bytes(*paths):
    """Count logical file bytes. Do not follow directory links twice."""
    seen = set()

    def size(path):
        info = path.stat()
        key = info.st_dev, info.st_ino
        if key in seen:
            return 0
        seen.add(key)
        return sum(size(item) for item in path.iterdir()) if path.is_dir() else info.st_size

    return sum(size(path) for path in paths)


@dataclass(frozen=True)
class Product:
    name: str
    binary: Path
    commit: str
    resources: Path
    runtimes: Path | None
    payload: int

    def launch(self, home):
        return [str(self.binary)], {"VIS_GATEWAY_RESOURCES": str(self.resources)}


def packed(name, folder):
    stamp = (folder / "vis-agent-native.build").read_text().split()
    runtimes = folder / "runtimes"
    return Product(name, folder / "vis-agent-native", stamp[1], folder,
                   runtimes if runtimes.is_dir() else None, payload_bytes(folder))


class Usage(ctypes.Structure):
    # macOS rusage_info_v1. CPU counters are Mach ticks; resident size is bytes.
    _fields_ = [("uuid", ctypes.c_uint8 * 16)] + [
        (key, ctypes.c_uint64) for key in (
            "user", "system", "idle_wakeups", "interrupt_wakeups", "pageins", "wired",
            "rss", "footprint", "start", "exit", "child_user", "child_system",
            "child_idle_wakeups", "child_interrupt_wakeups", "child_pageins", "child_elapsed",
        )
    ]


class Timebase(ctypes.Structure):
    _fields_ = [("numer", ctypes.c_uint32), ("denom", ctypes.c_uint32)]


class ProcessUsage:
    def __init__(self):
        timebase = Timebase()
        if ctypes.CDLL(None).mach_timebase_info(ctypes.byref(timebase)) != 0:
            raise RuntimeError("Cannot read the Mach clock scale.")
        self.seconds_per_tick = timebase.numer / timebase.denom / 1e9
        lib = ctypes.CDLL("/usr/lib/libproc.dylib", use_errno=True)
        self.usage = lib.proc_pid_rusage
        self.usage.argtypes = [ctypes.c_int, ctypes.c_int, ctypes.c_void_p]
        self.children = lib.proc_listpids
        self.children.argtypes = [ctypes.c_uint32, ctypes.c_uint32, ctypes.c_void_p, ctypes.c_int]

    def read(self, pid, *, child=False):
        data = Usage()
        if self.usage(pid, 1, ctypes.byref(data)) == 0:
            return data
        code = ctypes.get_errno()
        if code in (errno.ENOENT, errno.ESRCH):
            return None
        if child and code == errno.EPERM:
            # macOS can refuse rusage after a child exits but before it is reaped.
            state = sp.run(["/bin/ps", "-o", "stat=", "-p", str(pid)],
                           capture_output=True, text=True, check=False)
            if not state.stdout.strip() or state.stdout.strip().startswith("Z"):
                return None
            if self.usage(pid, 1, ctypes.byref(data)) == 0:
                return data
            if ctypes.get_errno() in (errno.ENOENT, errno.ESRCH):
                return None
        raise OSError(code, f"Cannot read process usage for PID {pid}.")

    def tree(self, pid):
        slots = 32
        while True:
            pids = (ctypes.c_int * slots)()
            size = ctypes.sizeof(pids)
            count = self.children(6, pid, pids, size)  # PROC_PPID_ONLY
            if count < size:
                break
            slots *= 2
        for child in pids[:count // ctypes.sizeof(ctypes.c_int)]:
            if child:
                yield child
                yield from self.tree(child)

    def sample(self, pid):
        children = [row for child in self.tree(pid) if (row := self.read(child, child=True))]
        main = self.read(pid)
        if main is None:
            raise RuntimeError("The gateway exited during sampling.")
        # The reaped counters are cumulative, including reaped children of live workers.
        child_cpu = main.child_user + main.child_system + sum(
            row.user + row.system + row.child_user + row.child_system
            for row in children if not row.exit
        )
        child_rss = sum(row.rss for row in children)
        return {"rss": main.rss, "child_rss": child_rss, "tree_rss": main.rss + child_rss,
                "cpu_s": (main.user + main.system) * self.seconds_per_tick,
                "child_cpu_s": child_cpu * self.seconds_per_tick}


class Peak:
    def __init__(self, measure):
        self.measure = measure
        self.stop = threading.Event()
        self.error = None
        self.rss = {"rss": 0, "child_rss": 0, "tree_rss": 0}

    def add(self, row):
        for key in self.rss:
            self.rss[key] = max(self.rss[key], row[key])

    def sample(self):
        try:
            while not self.stop.is_set():
                self.add(self.measure())
                self.stop.wait(INTERVAL)
        except Exception as error:
            self.error = error

    def __enter__(self):
        self.thread = threading.Thread(target=self.sample)
        self.thread.start()
        return self

    def __exit__(self, *_):
        self.stop.set()
        self.thread.join()
        if self.error:
            raise self.error


class Gateway:
    def __init__(self, port, token):
        self.conn = http.client.HTTPConnection("127.0.0.1", port, timeout=30)
        self.ready_headers = {"X-Vis-Gateway-Secret": token, "X-Vis-Suppress-Registry-Recovery": "true"}
        self.headers = {"Authorization": f"Bearer {token}", "Accept": "application/json",
                        "Accept-Encoding": "identity"}

    def call(self, path, body=None, *, decode=True, method=None):
        headers = self.headers if path != "/readyz" else dict(self.headers, **self.ready_headers)
        method = method or ("POST" if body is not None else "GET")
        if body is not None:
            headers = dict(headers, **{"Content-Type": "application/json"})
            body = json.dumps(body).encode()
        self.conn.request(method, path, body, headers)
        reply = self.conn.getresponse()
        data = reply.read()
        if not 200 <= reply.status < 300:
            raise RuntimeError(f"{method} {path}: HTTP {reply.status}: {data.decode(errors='replace')}")
        return json.loads(data) if decode else None

    def ready(self, child):
        until = time.monotonic() + 360
        last = None
        self.conn.timeout = 1
        while child.poll() is None and time.monotonic() < until:
            try:
                row = self.call("/readyz")
                if (row.get("pid"), row.get("status"), row.get("secret_match")) == (child.pid, "ok", True):
                    self.conn.close()
                    self.conn.timeout = 30
                    protocol = row["protocol"]
                    self.headers.update({"X-Vis-Client": "vis-tui", "X-Vis-Client-Version": "0.9.2",
                                         "X-Vis-Protocol": str(protocol["protocol"]),
                                         "X-Vis-Min-Gateway-Protocol": str(protocol["min_gateway"])})
                    return protocol
            except (OSError, ValueError, RuntimeError, http.client.HTTPException) as error:
                last = error
                self.conn.close()
            time.sleep(0.005)
        raise RuntimeError(f"The gateway did not become ready (exit={child.poll()}, last={last}).")


def session(host, project_dir):
    row = host.call("/v1/sessions", {"channel": "tui", "root": str(project_dir),
                                   "runtime_id": RUNTIME})
    return row["id"]


def turn(host, sid, kind, held):
    base = f"/v1/sessions/{sid}/turns"
    prompt, answer = {
        "text": (provider.TEXT, "Hello from the scripted provider."),
        "tool": (provider.TOOL, "The result is 42."),
        "cancel": (provider.HOLD, None),
    }[kind]
    if kind == "cancel":
        held.clear()
    began = time.perf_counter()
    row = host.call(base, {"request": prompt})
    path = f"{base}/{row['turn_id']}"
    if kind == "cancel":
        # Allow a loaded host to reach the provider without changing the turn.
        if not held.wait(90):
            raise RuntimeError("The provider did not receive the held turn.")
        host.call(path + "/cancel", {})
    until = time.monotonic() + 120
    while True:
        row = host.call(path)
        if row["status"] in TERMINAL:
            break
        if time.monotonic() >= until:
            raise RuntimeError(f"The {kind} turn did not finish: {row['status']}.")
        time.sleep(0.005)
    elapsed = (time.perf_counter() - began) * 1000
    expected = "cancelled" if kind == "cancel" else "completed"
    if row["status"] != expected or (answer and answer not in json.dumps(row["content"])):
        raise RuntimeError(f"The {kind} turn did not reach {expected}: {json.dumps(row)}")
    if kind == "tool":
        steps = host.call(path + "/trace")["iterations"]
        forms = steps[0]["forms"] if steps else []
        if (len(steps) != 2 or len(forms) != 1 or forms[0]["tool_name"] != "py3"
                or (forms[0].get("stdout") or "").strip() != "42"):
            raise RuntimeError(f"The tool trace did not return 42: {json.dumps(steps)}")
    return elapsed


def percentile(values, fraction):
    return sorted(values)[math.ceil(len(values) * fraction) - 1]


def benchmark(product, usage, turns, reads, idle_seconds):
    held = threading.Event()
    load_start = os.getloadavg()[0]

    def observe(request):
        users = [row.get("content") for row in request.get("messages", []) if row["role"] == "user"]
        offers_tool = any(t.get("function", {}).get("name") == "py3" for t in request.get("tools", []))
        if users and offers_tool and provider.HOLD in json.dumps(users[-1]):
            held.set()
        return None  # The provider still sends its normal scripted reply.

    with tempfile.TemporaryDirectory(prefix="vb-", dir="/private/tmp") as temporary, provider.provider(chat=observe) as provider_port:
        home = Path(temporary)
        user, state, work, tmp, runtime = (home / key for key in ("u", "s", "w", "t", "r"))
        for directory in (user, state, work, tmp, runtime):
            directory.mkdir(mode=0o700)
        if product.runtimes:
            shutil.copytree(product.runtimes, state / "runtimes", symlinks=True)
        (state / "config.yml").write_text(f"""providers:
  - id: script
    base_url: http://127.0.0.1:{provider_port}/v1
    api_style: openai-compatible-chat
    api_key: loopback-fixture
    models:
      - name: {provider.MODEL}
        is_tools_supported: true
""")
        db = state / "vis.mdb"
        token_path = state / "gateway.token"
        token = str(uuid.uuid4())
        token_path.touch(mode=0o600)
        token_path.write_text(token + "\n")
        env = {"HOME": str(user), "VIS_HOME": str(state), "TMPDIR": str(tmp),
               "VIS_RUNTIME_DIR": str(runtime), "PATH": "/usr/bin:/bin:/usr/sbin:/sbin",
               "VIS_DB_PATH": str(db), "VIS_NO_AUTO_INSTALL": "1", "OPT_OUT_TRACKING": "true",
               "ORT_DISABLE_TELEMETRY": "1"}
        command, extra = product.launch(user)
        port = 7890
        while port in (7890, provider_port):
            with socket.socket() as sock:
                sock.bind(("127.0.0.1", 0))
                port = sock.getsockname()[1]
        host = Gateway(port, token)
        with (home / "gateway.log").open("w+") as log:
            start = time.perf_counter()
            child = sp.Popen([*command, "gateway", "start", "--host", "127.0.0.1", "--port", str(port),
                              "--token-file", str(token_path), "--db", str(db), "--require-token"],
                             cwd=work, env=dict(env, **extra), stdin=sp.DEVNULL, stdout=log,
                             stderr=log, start_new_session=True)
            try:
                row = workload(host, child, product, usage, work, turns, reads, start, held, idle_seconds)
                row.update(load_start_1m=load_start, load_end_1m=os.getloadavg()[0])
                return row
            except Exception as error:
                log.seek(0, os.SEEK_END)
                log.seek(max(0, log.tell() - 6000))
                trace = log.read().replace(token, "[token]")
                message = str(error).replace(token, "[token]")
                raise RuntimeError(f"{product.name}: {message}\n{trace}") from None
            finally:
                host.conn.close()
                harness.stop(child)


def workload(host, child, product, usage, work, turns, reads, start, held, idle_seconds):
    protocol = host.ready(child)
    startup = (time.perf_counter() - start) * 1000
    if protocol.get("build") != product.commit[:12]:
        raise RuntimeError(f"The gateway reported an unrelated build: {protocol}.")

    def measure():
        return usage.sample(child.pid)

    report = {"startup_ms": startup, "load_avg_1m": os.getloadavg()[0]}

    def memory(name, row):
        for key in ("rss", "child_rss", "tree_rss"):
            report[f"{name}_{key}_bytes"] = row[key]

    idle = measure()
    memory("idle", idle)
    if idle_seconds:
        time.sleep(idle_seconds)
        awake = measure()
        report["idle_cpu_s"] = awake["cpu_s"] - idle["cpu_s"]
        report["idle_child_cpu_s"] = awake["child_cpu_s"] - idle["child_cpu_s"]
        report["idle_total_cpu_s"] = report["idle_cpu_s"] + report["idle_child_cpu_s"]
    else:
        awake = idle
    sessions = {"text": session(host, work)}
    initial = measure()
    memory("session", initial)
    durations = {kind: [] for kind in KINDS}
    with Peak(measure) as peak:
        for i in range(turns):
            kind = KINDS[i % len(KINDS)]
            if kind not in sessions:
                sessions[kind] = session(host, work)
            durations[kind].append(turn(host, sessions[kind], kind, held))
        final = measure()
    peak.add(initial)
    peak.add(final)
    memory("peak", peak.rss)
    memory("final", final)
    for key in KINDS:
        for p in (50, 95):
            report[f"{key}_p{p}_ms"] = percentile(durations[key], p / 100)
    host.call(READ)
    requests = []
    for _ in range(reads):
        start = time.perf_counter()
        host.call(READ, decode=False)
        requests.append((time.perf_counter() - start) * 1000)
    for p in (50, 99):
        report[f"http_p{p}_ms"] = percentile(requests, p / 100)
    cpu = measure()
    report.update({key: cpu[key] for key in ("cpu_s", "child_cpu_s")})
    # Keep launch CPU for comparisons with the first benchmark. Exclude only the idle period.
    if idle_seconds:
        report["cpu_s"] -= awake["cpu_s"] - idle["cpu_s"]
        report["child_cpu_s"] -= awake["child_cpu_s"] - idle["child_cpu_s"]
    report["total_cpu_s"] = report["cpu_s"] + report["child_cpu_s"]
    report["exe_bytes"] = product.binary.stat().st_size
    report["payload_bytes"] = product.payload
    return report


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("micro", "full"):
        parser.add_argument(f"--{name}", type=Path, help="An unpacked engine release directory.")
    parser.add_argument("--engines", nargs="+", choices=ENGINES, default=ENGINES)
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("--turns", type=int, default=100)
    parser.add_argument("--reads", type=int, default=1000)
    parser.add_argument("--idle-seconds", type=int, default=0,
                        help="Measure CPU use with no clients before the first session.")
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    if sys.platform != "darwin" or args.turns < 3 or min(args.runs, args.reads) < 1:
        parser.error("Use macOS, at least three turns and positive run and read counts.")
    if args.idle_seconds < 0:
        parser.error("The idle duration cannot be negative.")
    if len(args.engines) != len(set(args.engines)):
        parser.error("Select each engine only once.")
    products = {}
    for name, folder in [("vis-micro", args.micro), ("vis", args.full)]:
        if name in args.engines:
            if folder is None:
                parser.error(f"Supply the unpacked {name} release directory.")
            products[name] = packed(name, folder.resolve(strict=True))
    os.environ["VIS_BUILD_JOBS"] = "2"
    with ExitStack():
        measurements = {name: {"revision": products[name].commit, "runs": []} for name in args.engines}
        report = {"os": platform.platform(), "client_version": sys.version.split()[0],
                  "runs_per_engine": args.runs, "turns_per_run": args.turns,
                  "reads_per_run": args.reads, "idle_seconds": args.idle_seconds, "engines": measurements}
        usage = ProcessUsage()
        for i in range(args.runs):
            # Rotate the first engine to reduce a fixed run order effect.
            offset = i % len(args.engines)
            for name in args.engines[offset:] + args.engines[:offset]:
                print(f"Run {i + 1}/{args.runs}: {name}", file=sys.stderr, flush=True)
                row = benchmark(products[name], usage, args.turns, args.reads, args.idle_seconds)
                rows = measurements[name]["runs"]
                rows.append(row)
                measurements[name]["median"] = {key: statistics.median(r[key] for r in rows) for key in row}
                with args.output.open("w") as out:
                    print(json.dumps(report, indent=2), file=out)


def interrupted(sig, _frame):
    raise SystemExit(128 + sig)


if __name__ == "__main__":
    signal.signal(signal.SIGTERM, interrupted)
    main()
