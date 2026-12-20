"""Measure a paired TSTT experiment. Run next to lab.py."""

import argparse
import ctypes as c
import json
import statistics
import time
import wave
from pathlib import Path

import numpy as np
from lab import edits, words


def bind(library):
    lib = c.CDLL(str(library.resolve()))
    ptr, num, string = c.c_void_p, c.c_int, c.c_char_p

    def declare(name, ret, *args):
        f = getattr(lib, "tstt_" + name)
        f.argtypes = args
        f.restype = ret

    declare("load", ptr, string)
    declare("free", None, ptr)
    declare("set_language", num, ptr, string)
    declare("set_threads", num, ptr, num)
    declare("stream_new", ptr, ptr, num, num)
    declare("stream_feed", num, ptr, ptr, num, num, ptr, c.c_size_t)
    declare("stream_free", None, ptr)
    return lib


def run(lib, model, chunk, pcm, onset):
    stream = lib.tstt_stream_new(model, chunk, 4)
    if not stream:
        raise RuntimeError("Cannot create stream")
    out = c.create_string_buffer(4096)
    events = []
    elapsed = 0
    first = None
    try:
        for i in range(0, len(pcm), 160):
            stop = min(i + 160, len(pcm))
            address = pcm.ctypes.data + i * pcm.itemsize
            start = time.perf_counter_ns()
            n = lib.tstt_stream_feed(
                stream, address, stop - i, stop == len(pcm), out, len(out)
            )
            elapsed += time.perf_counter_ns() - start
            if n < 0 or n >= len(out):
                raise RuntimeError("Stream feed failed")
            if n:
                piece = out.raw[:n].decode()
                events.append((stop, piece))
                if first is None and words(piece):
                    first = stop / 16 - onset
    finally:
        lib.tstt_stream_free(stream)
    return events, first, elapsed / 1e6


def clips(manifest):
    for line in manifest.read_text().splitlines():
        row = json.loads(line)
        if row["split"] not in ("train", "dev"):
            continue
        with wave.open(str(manifest.parent / row["audio"])) as f:
            if f.getparams()[:3] != (1, 2, 16000):
                raise ValueError("Expected 16 kHz mono PCM16")
            pcm = (
                np.frombuffer(f.readframes(f.getnframes()), dtype="<i2").astype(
                    np.float32
                )
                / 32768
            )
        yield pcm, row["onset_ms"], words(row["text"])


def compare(lib, models, rows, chunk):
    cases = []
    ratios = []
    for repeat in range(2):
        for i, (pcm, onset, _ref) in enumerate(rows):
            results = [None, None]
            for k in range(2):
                j = (i + k + repeat) % 2
                results[j] = run(lib, models[j], chunk, pcm, onset)
            if i:
                ratios.append(results[1][2] / results[0][2])
            if repeat:
                if any(a[0] != b[0] for a, b in zip(results, cases[i], strict=True)):
                    raise RuntimeError("Non-deterministic stream")
                continue
            cases.append(results)
    print("chunk_ms", chunk, "paired_ratio", statistics.median(ratios))
    outputs = []
    for arm in (0, 1):
        texts = [words("".join(t for _, t in pair[arm][0])) for pair in cases]
        outputs.append(texts)
        first = [pair[arm][1] for pair in cases]
        print(
            arm,
            "first_ms",
            statistics.median(float("inf") if t is None else t for t in first),
            "missing",
            first.count(None),
            "correct",
            sum(x[:1] == r[2][:1] for x, r in zip(texts, rows, strict=True)),
            "edits",
            sum(edits(r[2], x) for x, r in zip(texts, rows, strict=True)),
        )
    print(
        "changed",
        sum(a != b for a, b in zip(*outputs, strict=True)),
        "lost_starts",
        sum(
            a[:1] == ref[:1] != b[:1]
            for a, b, (_, _, ref) in zip(*outputs, rows, strict=True)
        ),
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("library", "manifest", "baseline", "candidate"):
        parser.add_argument(name, type=Path)
    parser.add_argument("--language", default="pl")
    args = parser.parse_args()
    lib = bind(args.library)
    rows = list(clips(args.manifest))
    if len(rows) < 2:
        parser.error("Provide at least two training or validation clips")
    print("clips", len(rows), "words", sum(len(r[2]) for r in rows))
    models = []
    try:
        for path in (args.baseline, args.candidate):
            model = lib.tstt_load(bytes(path))
            if not model:
                raise ValueError(path)
            models.append(model)
            if (
                lib.tstt_set_threads(model, 4) < 0
                or lib.tstt_set_language(model, args.language.encode()) < 0
            ):
                raise ValueError("Invalid settings")
        for chunk in (320, 160):
            compare(lib, models, rows, chunk)
    finally:
        for model in models:
            lib.tstt_free(model)


if __name__ == "__main__":
    main()
