"""Measure compact native GigaAM exports on paired Polish and English audio."""

import argparse
import ctypes as c
import statistics
import time
from pathlib import Path

import numpy as np
from compare_stream import corpus, words
from ffn_bench import bind, run
from lab import edits


def cases(root):
    for x, onset, ref, lang in corpus(
        root / "clips.jsonl", root / "nemo-probe/en.parquet"
    ):
        if lang == "mix":
            continue
        if lang == "en":
            rms = x[: len(x) // 160 * 160].reshape(-1, 160).std(1)
            active = np.convolve(rms > 200 / 32768, [1] * 4, "valid") >= 3
            onset = int(np.flatnonzero(active)[0]) * 10
        yield x, onset, ref, lang


def decode(lib, m, x, onset, chunk):
    if chunk:
        return run(lib, m, chunk, x, onset)
    out = c.create_string_buffer(4096)
    start = time.perf_counter_ns()
    n = lib.tstt_transcribe(m, x.ctypes.data, len(x), out, len(out))
    cost = (time.perf_counter_ns() - start) / 1e6
    if n < 0 or n >= len(out):
        raise ValueError("Offline decode failed")
    return [(len(x), out.raw[:n].decode())], None, cost


def score(result, ref):
    events, first, cost = result
    h = words("".join(t for _, t in events))
    return (
        edits(ref, h),
        h[:1] == ref[:1],
        h[-1:] == ref[-1:],
        first if first is not None else float("inf"),
        cost,
        bool(h),
    )


def passes(base, candidate):
    err, start, end, delay, _, nonempty = candidate
    return (
        nonempty
        and err <= base[0]
        and start >= base[1]
        and end >= base[2]
        and 0 <= delay <= base[3]
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("library", "root", "base", "candidate"):
        parser.add_argument(name, type=Path)
    args = parser.parse_args()
    lib = bind(args.library)
    lib.tstt_transcribe.argtypes = [
        c.c_void_p,
        c.c_void_p,
        c.c_int,
        c.c_void_p,
        c.c_size_t,
    ]
    lib.tstt_transcribe.restype = c.c_int
    rows = list(cases(args.root))
    models = []
    accepted = args.candidate.stat().st_size < args.base.stat().st_size
    try:
        for path in (args.base, args.candidate):
            m = lib.tstt_load(bytes(path))
            if not m:
                raise ValueError("Load failed")
            models.append(m)
            if lib.tstt_set_threads(m, 4) != 4 or lib.tstt_set_language(m, b"auto") < 0:
                raise ValueError("Configuration failed")
            print("bytes", path.stat().st_size, flush=True)
        for chunk in (0, 320, 160):
            for lang in ("pl", "en"):
                pairs = []
                changed = 0
                total = 0
                for i, (x, onset, ref, key) in enumerate(rows):
                    if lang != key:
                        continue
                    order = (0, 1) if i % 2 else (1, 0)
                    results = {
                        k: decode(lib, models[k], x, onset, chunk) for k in order
                    }
                    changed += results[0][0] != results[1][0]
                    total += len(ref)
                    pairs.append([score(results[k], ref) for k in (0, 1)])
                for arm, scores in enumerate(zip(*pairs, strict=True)):
                    err, first, last, delay, cost, nonempty = zip(*scores, strict=True)
                    print(
                        chunk,
                        lang,
                        arm,
                        len(scores),
                        total,
                        sum(err),
                        sum(first),
                        sum(last),
                        statistics.median(delay) if chunk else "-",
                        sum(0 <= d <= 200 for d in delay) if chunk else "-",
                        round(statistics.median(cost), 1),
                        nonempty.count(False),
                        flush=True,
                    )
                failed = sum(not passes(a, b) for a, b in pairs)
                accepted &= failed == 0
                print("changed", changed, "failed", failed, flush=True)
            if not accepted:
                break
    finally:
        for m in models:
            lib.tstt_free(m)
    return 0 if accepted else 3


if __name__ == "__main__":
    raise SystemExit(main())
