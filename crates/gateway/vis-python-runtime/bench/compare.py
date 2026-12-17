"""Compare trusted staged session packages over pipes (macOS/Linux, no jail).

Pass one or more package directories, using the desired CPython as the driver.
Memory samples leave GC alone unless --force-gc is set. Linux adds PSS and
peak RSS (VmHWM) when procfs exposes them. Each repeat starts fresh peers.
"""

import argparse
import json
import math
import platform
import subprocess
import sys
import tempfile
import threading
from pathlib import Path
from time import perf_counter_ns

FIXTURES = (
    Path(__file__).resolve().parents[4] / "contract/fixtures/runtime-session/valid.json"
)
HELLO = json.loads(FIXTURES.read_bytes())["hello"]["frame"]

CASES = {
    "noop": ("pass", ""),
    "records": (
        'rows=[{"id":i,"qty":1,"active":True,"delta":-1} for i in range(500)]; print(sum(r["id"] for r in rows))',
        "124750\n",
    ),
    "dict": ("d={i:i+1 for i in range(500)}; print(sum(d.values()))", "125250\n"),
    "json": (
        "import json; print(len(json.loads(json.dumps(list(range(256))))))",
        "256\n",
    ),
    "tasks": ("import asyncio; await asyncio.sleep(0); print(42)", "42\n"),
}


def command(root, descriptor, scratch):
    program, *args = descriptor["commands"]["session"]
    exe = sys.executable if program == "${python}" else root / program
    return [
        exe,
        *(
            arg.replace("${runtime_dir}", str(root)).replace("${scratch_dir}", scratch)
            for arg in args
        ),
    ]


def request(peer, seq, op, **args):
    frame = dict(id=seq, op=op, **args)
    if op == "eval":
        frame["name"] = "bench"
    print(json.dumps(frame), file=peer.stdin, flush=True)
    output = []
    while True:
        line = peer.stdout.readline()
        if not line:
            raise RuntimeError(f"peer exited during {op} ({seq})")
        row = json.loads(line)
        if "text" in row:
            output.append(row["text"])
            continue
        if row.get("id") != seq or "value" not in row:
            raise RuntimeError(row)
        if op == "eval" and row["value"]["status"] != "ok":
            raise RuntimeError(row)
        return "".join(output)


def summary(samples):
    ordered = sorted(samples)
    return {
        f"p{p}_ms": round(ordered[math.ceil(len(samples) * p / 100) - 1] / 1e6, 4)
        for p in (50, 95, 99)
    }


def linux_memory(proc):
    fields = {}
    for filename, key in (("status", "VmHWM"), ("smaps_rollup", "Pss")):
        try:
            with (proc / filename).open(encoding="utf-8", errors="replace") as stream:
                for line in stream:
                    if line.startswith(key + ":"):
                        fields[key.lower() + "_kib"] = int(line.split()[1])
                        break
        except OSError:
            # Older kernels or restricted procfs may omit either file.
            continue
    return fields


def measure(root, cold, rounds, interval, force_gc=False):
    descriptor = json.loads((root / "vis-runtime.json").read_bytes())
    timings = {case: [] for case in ("startup", *CASES)}
    memory = []
    for i in range(cold):
        with tempfile.TemporaryDirectory() as scratch:
            argv = command(root, descriptor, scratch)
            start = perf_counter_ns()
            with subprocess.Popen(
                argv,
                cwd=scratch,
                stdin=subprocess.PIPE,
                stdout=subprocess.PIPE,
                text=True,
            ) as peer:
                timer = threading.Timer(180, peer.kill)
                timer.start()
                try:
                    request(
                        peer,
                        1,
                        "hello",
                        protocol_version=2,
                        role="session",
                        limits=HELLO["limits"],
                        features=HELLO["features"],
                    )
                    request(peer, 2, "configure", revision=1, context={}, tools=[])
                    timings["startup"].append(perf_counter_ns() - start)
                    seq = 2
                    if i == cold - 1:
                        for n in range(-10, rounds):
                            for name, (source, expected) in CASES.items():
                                seq += 1
                                start = perf_counter_ns()
                                out = request(
                                    peer,
                                    seq,
                                    "eval",
                                    revision=1,
                                    source={"text": source},
                                )
                                elapsed = perf_counter_ns() - start
                                if out != expected:
                                    raise ValueError((name, out, expected))
                                if n >= 0:
                                    timings[name].append(elapsed)
                            if (
                                n == -1
                                or n == rounds - 1
                                or (n >= 0 and (n + 1) % interval == 0)
                            ):
                                if force_gc:
                                    seq += 1
                                    request(
                                        peer,
                                        seq,
                                        "eval",
                                        revision=1,
                                        source={"text": "import gc; gc.collect()"},
                                    )
                                rss = subprocess.check_output(
                                    ["ps", "-o", "rss=", "-p", str(peer.pid)]
                                )
                                sample = {
                                    "blocks": (n + 1) * len(CASES),
                                    "rss_kib": int(rss),
                                }
                                if sys.platform == "linux":
                                    proc = Path("/proc") / str(peer.pid)
                                    sample.update(linux_memory(proc))
                                memory.append(sample)
                    request(peer, seq + 1, "shutdown")
                    if peer.wait() != 0:
                        raise RuntimeError("shutdown failed")
                finally:
                    timer.cancel()
                    if peer.poll() is None:
                        peer.kill()
    return {
        "engine": descriptor["id"],
        "version": descriptor["version"],
        "latency": {name: summary(data) for name, data in timings.items()},
        "memory": memory,
    }


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("packages", nargs="+", type=Path)
    parser.add_argument("--cold", type=int, default=10)
    parser.add_argument("--rounds", type=int, default=1000)
    parser.add_argument("--interval", type=int, default=100)
    parser.add_argument("--repeats", type=int, default=1)
    parser.add_argument(
        "--force-gc", action="store_true", help="collect before each memory sample"
    )
    args = parser.parse_args()
    if min(args.cold, args.rounds, args.interval, args.repeats) < 1:
        parser.error("counts must be positive")
    print(
        json.dumps(
            {
                "platform": platform.platform(),
                "driver": sys.version,
                "cold": args.cold,
                "rounds": args.rounds,
                "interval": args.interval,
                "force_gc": args.force_gc,
                "repeats": args.repeats,
                "results": [
                    {
                        "repeat": repeat,
                        **measure(
                            path.resolve(),
                            args.cold,
                            args.rounds,
                            args.interval,
                            args.force_gc,
                        ),
                    }
                    for repeat in range(1, args.repeats + 1)
                    for path in args.packages
                ],
            },
            indent=2,
        )
    )
