"""Paired continuous speech, long quiet tail and individual clip controls."""

import argparse
from pathlib import Path

import numpy as np
from ffn_bench import bind, run
from lab import edits, words
from poly import clips


def check(lib, model, pcm, chunk):
    events, _, _ = run(lib, model, chunk, pcm, 0)
    return words("".join(t for _, t in events)), [
        stop for stop, t in events if words(t)
    ]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("root", "model", "base", "candidate"):
        parser.add_argument(name, type=Path)
    parser.add_argument("--count", type=int, default=4)
    parser.add_argument("--chunk", type=int, default=320)
    args = parser.parse_args()
    models = []
    passed = True
    try:
        for path in (args.base, args.candidate):
            lib = bind(path)
            model = lib.tstt_load(bytes(args.model))
            if not model:
                raise RuntimeError("Cannot load model")
            models.append((lib, model))
            if (
                lib.tstt_set_threads(model, 4) < 0
                or lib.tstt_set_language(model, b"auto") < 0
            ):
                raise RuntimeError("Cannot initialize AUTO")
        for group, langs in [
            ("lid", ["pl_pl", "en_us"]),
            ("poly", ["de_de", "fr_fr", "es_419", "ru_ru"]),
        ]:
            for lang in langs:
                rows = list(clips(args.root / group, lang, args.count))
                scores = []
                for pcm, ref in rows:
                    pair = [check(lib, m, pcm, args.chunk)[0] for lib, m in models]
                    scores.append([edits(ref, h) for h in pair])
                    if any(
                        a == b and a != c
                        for a, b, c in [
                            (ref[:1], pair[0][:1], pair[1][:1]),
                            (ref[-1:], pair[0][-1:], pair[1][-1:]),
                        ]
                    ):
                        passed = False
                quiet = np.zeros(6 * 16000, dtype=np.float32)
                pcm = np.concatenate([x for row in rows for x in (row[0], quiet)])
                ref = [word for _, r in rows for word in r]
                gaps = []
                pos = 0
                for x, _ in rows:
                    pos += len(x)
                    gaps.append((pos + 2 * 16000, pos + len(quiet)))
                    pos += len(quiet)
                pair = [check(lib, m, pcm, args.chunk) for lib, m in models]
                tail = [
                    sum(any(a <= t <= b for a, b in gaps) for t in times)
                    for _, times in pair
                ]
                seq = [edits(ref, h) for h, _ in pair]
                failed = sum(b > a for a, b in scores)
                print(
                    lang,
                    len(ref),
                    np.sum(scores, axis=0),
                    failed,
                    seq,
                    tail,
                    flush=True,
                )
                passed &= not failed and seq[1] <= seq[0] and tail[1] <= tail[0]
    finally:
        for lib, m in models:
            lib.tstt_free(m)
    return 0 if passed else 3


if __name__ == "__main__":
    raise SystemExit(main())
