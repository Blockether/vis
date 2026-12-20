"""Screen native GigaAM AUTO on public FLEURS development recordings."""

import argparse
import ctypes as c
import io
import statistics
import tarfile
import time
from collections import defaultdict
from dataclasses import dataclass
from pathlib import Path

import numpy as np
import soundfile as sf
from corpus import verify
from ffn_bench import bind, run
from lab import words


def clips(root, lang, limit):
    labels = {}
    for line in (root / f"{lang}.tsv").read_text().splitlines():
        _, name, _, text, _, frames, _ = line.split("\t")
        labels[name] = words(text), int(frames)
    seen = set()
    with tarfile.open(root / f"{lang}.tar.gz", "r|gz") as archive:
        for item in archive:
            if not item.isfile() or not item.name.endswith(".wav"):
                continue
            ref, frames = labels[Path(item.name).name]
            if tuple(ref) in seen or frames > 8 * 16000:
                continue
            pcm, sr = sf.read(
                io.BytesIO(archive.extractfile(item).read()), dtype="float32"
            )
            if (
                sr != 16000
                or pcm.shape != (frames,)
                or not np.isfinite(pcm).all()
                or not ref
            ):
                raise ValueError(item.name)
            seen.add(tuple(ref))
            yield pcm, ref
            if len(seen) == limit:
                return
    raise ValueError(f"Too few distinct clips for {lang}")


def batch(lib, model, pcm):
    output = c.create_string_buffer(8192)
    start = time.perf_counter_ns()
    n = lib.tstt_transcribe(model, pcm.ctypes.data, len(pcm), output, len(output))
    elapsed = time.perf_counter_ns() - start
    if n < 0 or n >= len(output) - 1:
        raise RuntimeError("Batch decode failed")
    return [(len(pcm), output.value.decode())], None, elapsed / 1e6


def onset_ms(pcm):
    windows = pcm[: len(pcm) // 320 * 320].reshape(-1, 320)
    rms = np.sqrt(np.mean(windows**2, axis=1))
    threshold = np.percentile(rms, 95) / 6
    if threshold <= 0:
        raise ValueError("Silent FLEURS clip")
    return int(np.flatnonzero(rms >= threshold)[0]) * 20


def align(ref, hyp):
    """Minimize word edits, then deletions among tied alignments."""
    prev = [(j, 0) for j in range(len(hyp) + 1)]
    for i, word in enumerate(ref, 1):
        row = [(i, i)]
        for j, guess in enumerate(hyp, 1):
            row.append(
                min(
                    (prev[j][0] + 1, prev[j][1] + 1),
                    (row[-1][0] + 1, row[-1][1]),
                    (prev[j - 1][0] + (word != guess), prev[j - 1][1]),
                )
            )
        prev = row
    return prev[-1]


@dataclass(frozen=True)
class Score:
    edits: int
    deletions: int
    start: bool
    end: bool
    empty: bool
    first_ms: float
    stable_ms: float
    prefix: bool


def score(ref, events, onset):
    text = ""
    head = []
    prefix = False
    first = stable = float("inf")
    for sample, piece in events:
        text += piece
        visible = words(text)[:1]
        if visible and visible != head:
            stable = sample / 16 - onset
            if not head:
                first = stable
                prefix = ref[0].startswith(visible[0])
            head = visible
    hyp = words(text)
    if head != ref[:1]:
        stable = float("inf")
    return Score(
        *align(ref, hyp),
        head == ref[:1],
        hyp[-1:] == ref[-1:],
        not hyp,
        first,
        stable,
        prefix,
    )


def report(lang, chunk, rows):
    refs, scores, controls, ratios = zip(*rows, strict=True)
    print(
        lang,
        chunk or "batch",
        len(rows),
        sum(refs),
        sum(s.edits for s in scores),
        sum(s.deletions for s in scores),
        sum(s.start for s in scores),
        sum(s.end for s in scores),
        sum(s.empty for s in scores),
        sum(b.start and not s.start for b, s in zip(controls, scores, strict=True)),
        sum(b.end and not s.end for b, s in zip(controls, scores, strict=True)),
        sum(s.edits > b.edits for b, s in zip(controls, scores, strict=True)),
        statistics.median(s.first_ms for s in scores),
        statistics.median(s.stable_ms for s in scores),
        sum(s.first_ms < 0 for s in scores),
        sum(s.prefix for s in scores),
        sum(0 <= s.first_ms <= 200 for s in scores),
        sum(s.prefix and 0 <= s.first_ms <= 200 for s in scores),
        sum(0 <= s.first_ms <= s.stable_ms <= 200 for s in scores),
        sum(0 <= s.first_ms <= s.stable_ms <= 500 for s in scores),
        round(statistics.median(ratios), 3),
        flush=True,
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("library", "model", "root"):
        parser.add_argument(name, type=Path)
    parser.add_argument("--limit", type=int, default=8)
    args = parser.parse_args()
    if args.limit <= 0:
        parser.error("--limit must be positive")
    for line in Path(__file__).with_suffix(".sha256").read_text().splitlines():
        digest, name = line.split()
        verify(args.root / name, digest)
    lib = bind(args.library)
    lib.tstt_transcribe.argtypes = (
        c.c_void_p,
        c.c_void_p,
        c.c_int,
        c.c_void_p,
        c.c_size_t,
    )
    model = lib.tstt_load(bytes(args.model))
    if not model:
        raise ValueError(args.model)
    try:
        if (
            lib.tstt_set_threads(model, 4) != 4
            or lib.tstt_set_language(model, b"auto") != 0
        ):
            raise ValueError("Cannot set AUTO and four threads")
        print(
            "language chunk_ms clips words edits deletions starts ends empty "
            "lost_starts lost_ends worse first_ms stable_ms early prefixes "
            "first_200 prefix_200 stable_200 stable_500 rtf"
        )
        totals = defaultdict(list)
        for lang in ("de_de", "es_419", "fr_fr", "ru_ru"):
            group = defaultdict(list)
            for pcm, ref in clips(args.root, lang, args.limit):
                onset = onset_ms(pcm)
                for chunk in (0, 160, 320, 640):
                    events, _, elapsed = (
                        run(lib, model, chunk, pcm, onset)
                        if chunk
                        else batch(lib, model, pcm)
                    )
                    result = score(ref, events, onset)
                    if not chunk:
                        control = result
                    group[chunk].append(
                        (len(ref), result, control, elapsed * 16 / len(pcm))
                    )
            for chunk, rows in group.items():
                report(lang, chunk, rows)
                totals[chunk].extend(rows)
        for chunk, rows in totals.items():
            report("all", chunk, rows)
    finally:
        lib.tstt_free(model)


if __name__ == "__main__":
    main()
