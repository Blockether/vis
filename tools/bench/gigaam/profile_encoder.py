"""Profile a temporary Vis GigaAM build on Apple Silicon. See profile.md."""

import argparse
import json
import statistics
import subprocess
import tempfile
import wave
from pathlib import Path

HERE = Path(__file__).resolve().parent
SRC = HERE.parents[2] / "crates/gateway/vis-inference-c/c/src"

# A timestamp closes the preceding region. Layer indices are zero-based.
MARKS = [
    ("int li = 0;", "frontend"),
    ("giga_lcache_t *c =", "stack"),
    ("giga_ffn(st, &l->f1i", "norm"),
    ("linear(st, &l->qk", "ffn1"),
    ("float *ct = s->ct", "attention"),
    ("giga_ffn(st, &l->f2i", "convolution"),
    ("giga_layer_out(g, l", "ffn2"),
    ("c->n = keep;", "residual"),
    ("giga_fuse(g, st", "stack"),
    ("*pos = giga_decode", "fusion"),
    ("return st->err ? -1 : 0;", "decode"),
]
STAGES = list(dict.fromkeys(stage for _, stage in MARKS))


def instrument(src):
    start = src.index("static int giga_stream_chunk(")
    end = src.index("int tstt_stream_decode(", start)
    chunk = src[start:end]
    positions = []
    for marker, _stage in MARKS:
        if chunk.count(marker) != 1:
            raise ValueError(f"Check instrumentation boundary: {marker}")
        positions.append(chunk.index(marker))
    if positions != sorted(positions):
        raise ValueError("Unexpected layer order")
    for idx, ((_, stage), pos) in reversed(
        list(enumerate(zip(MARKS, positions, strict=True)))
    ):
        layer = "li + 1" if 2 <= idx <= 7 else "0"
        chunk = (
            chunk[:pos]
            + f"charge({layer}, {STAGES.index(stage)}, &tick);\n"
            + chunk[pos:]
        )
    chunk = chunk.replace(
        "return st->err ? -1 : 0;", "collect(li); return st->err ? -1 : 0;"
    )
    chunk = chunk.replace(
        "{", "{\nuint64_t tick=clock_gettime_nsec_np(CLOCK_MONOTONIC);", 1
    )
    return (
        src[:start]
        + """
#include <time.h>
void collect(int);
static void charge(int row, int stage, uint64_t *tick) {
    uint64_t now = clock_gettime_nsec_np(CLOCK_MONOTONIC);
    timers[row][stage] += now - *tick;
    *tick = now;
}
"""
        + chunk
        + src[end:]
    )


def build(tmp, lib, profile):
    name = "timed" if profile else "plain"
    source = (SRC / "gigaam.inc").read_text()
    (tmp / "gigaam.inc").write_text(instrument(source) if profile else source)
    (tmp / "model.c").write_text(
        f"unsigned long long timers[128][{len(STAGES)}];\n"
        + (SRC / "model.c").read_text()
    )
    subprocess.run(
        [
            "clang",
            "-O3",
            "-D_DARWIN_C_SOURCE",
            "-DTSTT_COHERE",
            "-DTSTT_GIGAAM",
            "-DTSTT_SUPERTONIC",
            "-DTSTT_NO_SERVE",
            "-DTSTT_DISPATCH_ARM64",
            f"-DSTAGES={len(STAGES)}",
            f"-I{SRC}",
            f"-I{SRC.parent}/d3-headers",
            HERE / "profile_stream.c",
            tmp / "model.c",
            lib / "libtstt.a",
            *sorted(lib.glob("libtstt_kernels*.a")),
            "-framework",
            "Accelerate",
            "-o",
            tmp / name,
        ],
        check=True,
    )
    return tmp / name


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("lib", type=Path)
    parser.add_argument("model", type=Path)
    parser.add_argument(
        "--root", type=Path, default=Path.home() / ".cache/vis-giga-lab"
    )
    parser.add_argument("--threads", type=int, default=4)
    parser.add_argument("--language", default="pl")
    parser.add_argument("--passes", type=int, default=2)
    args = parser.parse_args()
    clips = []
    for line in (args.root / "clips.jsonl").read_text().splitlines():
        row = json.loads(line)
        if row["split"] not in ("train", "dev"):
            continue
        with wave.open(str(args.root / row["audio"])) as f:
            if f.getparams()[:3] != (1, 2, 16000) or not f.getnframes():
                raise ValueError("Expected 16 kHz mono PCM16")
            clips.append(f.readframes(f.getnframes()))
    if not clips or min(args.threads, args.passes) < 1:
        parser.error("Provide clips, threads and passes")
    with tempfile.TemporaryDirectory() as work:
        tmp = Path(work)
        plain = build(tmp, args.lib, False)
        timed = build(tmp, args.lib, True)
        for ms in (160, 320):

            def run(exe, passes, chunk=ms):
                data = b"".join(
                    len(x).to_bytes(4, "little") + x
                    for x in [clips[0], *(clips * passes)]
                )
                return subprocess.run(
                    [exe, args.model, str(chunk), str(args.threads), args.language],
                    input=data,
                    capture_output=True,
                    check=True,
                )

            reference = run(plain, 1)
            measured = run(timed, args.passes)
            if measured.stdout != reference.stdout * args.passes:
                raise RuntimeError("Instrumentation changed emission")
            rows = [
                list(map(int, line.split())) for line in measured.stderr.splitlines()
            ]
            samples = [sum(r) / 1e6 for r in rows]
            totals = [sum(col) for col in zip(*rows, strict=True)]
            total = sum(totals)
            stages = {
                k: round(sum(totals[i :: len(STAGES)]) * 100 / total, 2)
                for i, k in enumerate(STAGES)
            }
            layers = [
                round(sum(totals[i : i + len(STAGES)]) * 100 / total, 2)
                for i in range(len(STAGES), len(totals), len(STAGES))
            ]
            print(
                json.dumps(
                    {
                        "chunk_ms": ms,
                        "clips": len(clips),
                        "passes": args.passes,
                        "chunks": len(rows),
                        "p50_ms": statistics.median(samples),
                        "p95_ms": sorted(samples)[(95 * len(rows) - 1) // 100],
                        "stage_pct": stages,
                        "layer_pct": layers,
                    }
                ),
                flush=True,
            )


if __name__ == "__main__":
    main()
