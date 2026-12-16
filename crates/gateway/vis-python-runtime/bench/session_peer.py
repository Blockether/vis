"""Measure the staged session peer directly (no gateway, jail, or host tool work)."""

import argparse
import math
import sys
import tempfile
from pathlib import Path
from time import perf_counter

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "test"))
from session_peer_test import Host, fixtures  # noqa: E402


def report(label, values):
    ordered = sorted(values)
    percentiles = [
        ordered[math.ceil(p * len(ordered)) - 1] * 1000 for p in (0.50, 0.95)
    ]
    print(
        f"{label}: n={len(values)}, p50={percentiles[0]:.3f} ms, p95={percentiles[1]:.3f} ms"
    )


def hello(path, python, entry, valid):
    start = perf_counter()
    host = Host(path, python=python, entry=entry)
    host.send(valid["hello"])
    assert host.read()["value"]["protocol_version"] == 2
    return host, perf_counter() - start


def echo(host, valid, count, first, samples):
    times = []
    source = f"assert await gather(*(demo.say(i) for i in range({count}))) == list(range({count}))"
    for ident in range(first, first + samples):
        start = perf_counter()
        host.send(dict(valid["inline eval"], id=ident, source={"text": source}))
        for _ in range(count):
            invoke = host.read()
            host.send({"id": invoke["id"], "value": invoke["args"]["value"]})
        assert host.read()["value"]["status"] == "ok"
        times.append(perf_counter() - start)
    report(f"Echo {count}", times)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("entry", type=Path, help="staged session_peer.py")
    parser.add_argument("--python", default=sys.executable)
    parser.add_argument("--hello-only", action="store_true")
    args = parser.parse_args()
    valid = fixtures("valid")
    starts = []
    entry = args.entry.resolve()
    for _ in range(25):
        with tempfile.TemporaryDirectory(prefix="vis-peer-", dir="/tmp") as temp:
            host, elapsed = hello(Path(temp), args.python, entry, valid)
            starts.append(elapsed)
            host.send({"id": 2, "op": "shutdown"})
            assert host.read()["value"] == {}
            host.close()
    report("Launch to hello", starts)
    if args.hello_only:
        return
    with tempfile.TemporaryDirectory(prefix="vis-peer-", dir="/tmp") as temp:
        host, _ = hello(Path(temp), args.python, entry, valid)
        try:
            host.send(valid["configure"])
            assert host.read() == valid["configure ack"]
            echo(host, valid, 1, 3, 200)
            echo(host, valid, 16, 203, 200)
        finally:
            host.close()


if __name__ == "__main__":
    main()
