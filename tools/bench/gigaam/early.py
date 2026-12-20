"""Measure speculative readout of nonblank opening logits without committing tokens."""

import argparse
import ctypes as c
import io
import json
import re
import subprocess
import tempfile
from pathlib import Path

import numpy as np
import pyarrow.parquet as pq
import soundfile as sf
from profile_encoder import SRC

HOOK = """
if (!any && !n) {
    float runner = -1.e30f;
    for (int j = 0; j < V; j++)
        if (j != best && lo[j] > runner) runner = lo[j];
    observe(lo[V] - lo[best], lo[best] - runner, hp->vocab[best]);
}
"""
Callback = c.CFUNCTYPE(None, c.c_float, c.c_float, c.c_char_p)


def build(tmp, lib):
    src = (SRC / "gigaam.inc").read_text()
    marker = "if (lo[V] > lo[best]) {"
    if src.count(marker) != 1:
        raise ValueError("Check decoder hook")
    (tmp / "gigaam.inc").write_text(src.replace(marker, HOOK + marker))
    (tmp / "model.c").write_text(
        "void (*observe)(float,float,const char *);\n" + (SRC / "model.c").read_text()
    )
    out = tmp / "probe.dylib"
    subprocess.run(
        [
            "clang",
            "-dynamiclib",
            "-O3",
            "-DTSTT_COHERE",
            "-DTSTT_GIGAAM",
            "-DTSTT_SUPERTONIC",
            "-DTSTT_NO_SERVE",
            "-DTSTT_DISPATCH_ARM64",
            f"-I{SRC}",
            f"-I{SRC.parent}/d3-headers",
            tmp / "model.c",
            lib / "libtstt.a",
            *sorted(lib.glob("libtstt_kernels*.a")),
            "-framework",
            "Accelerate",
            "-o",
            out,
        ],
        check=True,
    )
    a = c.CDLL(str(out))
    p, i, s = c.c_void_p, c.c_int, c.c_char_p

    def declare(name, res, *args):
        f = getattr(a, "tstt_" + name)
        f.restype = res
        f.argtypes = args

    declare("load", p, s)
    declare("free", None, p)
    declare("set_language", i, p, s)
    declare("stream_new", p, p, i, i)
    declare("stream_feed", i, p, p, i, i, p, c.c_size_t)
    declare("stream_free", None, p)
    return a


def words(s):
    return re.findall(r"\w+", s.casefold().replace("'", ""))


def corpus(root, english):
    pl = []
    for r in map(json.loads, (root / "clips.jsonl").read_text().splitlines()):
        if r["split"] not in ("train", "dev"):
            continue
        x, s = sf.read(root / r["audio"], dtype="float32")
        if s != 16000 or x.ndim != 1:
            raise ValueError("Expected 16 kHz mono")
        pl.append((x, r["onset_ms"], words(r["text"])[0], "pl"))
    en = []
    for r in pq.read_table(english).to_pylist():
        x, s = sf.read(io.BytesIO(r["audio"]["bytes"]), dtype="float32")
        if s != 16000 or x.ndim != 1:
            raise ValueError("Expected 16 kHz mono")
        if len(x) >= 100000:
            continue
        rms = np.sqrt(np.mean(x[: len(x) // 160 * 160].reshape(-1, 160) ** 2, axis=1))
        onset = np.flatnonzero(
            np.convolve((rms > 200 / 32768).astype(int), np.ones(4), "valid") >= 3
        )
        if not len(onset):
            raise ValueError("No detected onset")
        en.append((x, int(onset[0]) * 10, words(r["text"])[0], "en"))
        if len(en) == len(pl):
            break
    return pl + en


def replay(a, m, x, onset, ms, lang):
    events = []
    t = 0

    @Callback
    def read(gap, lead, raw):
        w = words(raw.decode().replace("▁", " "))
        if w:
            events.append((t, gap, lead, w[0]))

    c.c_void_p.in_dll(a, "observe").value = c.cast(read, c.c_void_p).value
    if a.tstt_set_language(m, lang.encode()) < 0:
        raise ValueError(lang)
    stream = a.tstt_stream_new(m, ms, 4)
    if not stream:
        raise RuntimeError("No stream")
    buf = c.create_string_buffer(4096)
    try:
        for i in range(0, len(x), 160):
            stop = min(len(x), i + 160)
            t = stop / 16 - onset
            n = a.tstt_stream_feed(
                stream,
                x.ctypes.data + i * 4,
                stop - i,
                int(stop == len(x)),
                buf,
                len(buf),
            )
            if n < 0 or n >= len(buf):
                raise RuntimeError("Feed failed")
            w = words(buf.value.decode())
            if w:
                return events, (t, w[0])
        return events, None
    finally:
        a.tstt_stream_free(stream)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for n in ("lib", "model", "root", "english", "output"):
        parser.add_argument(n, type=Path)
    parser.add_argument("--shift", type=int, default=0)
    args = parser.parse_args()
    clips = corpus(args.root, args.english)
    with tempfile.TemporaryDirectory() as d, args.output.open("x") as out:
        a = build(Path(d), args.lib)
        m = a.tstt_load(bytes(args.model))
        if not m:
            raise ValueError("Bad model")
        try:
            for ms in (160, 320):
                for prompt in ("auto", "known"):
                    for i, (x, start, ref, lang) in enumerate(clips):
                        events, base = replay(
                            a,
                            m,
                            np.pad(x, (args.shift * 16, 0)),
                            start + args.shift,
                            ms,
                            lang if prompt == "known" else prompt,
                        )
                        print(
                            json.dumps([ms, prompt, lang, i, ref, events, base]),
                            file=out,
                            flush=True,
                        )
        finally:
            a.tstt_free(m)


if __name__ == "__main__":
    main()
