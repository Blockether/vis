"""Train a larger bilingual CTC head and compare native stream boundaries."""

import argparse
import multiprocessing
from dataclasses import dataclass
from pathlib import Path
from statistics import median

import ctc
import torch
from lab import edits


def prepare(args):
    jobs = list(ctc.examples(args))
    with multiprocessing.get_context("spawn").Pool(args.workers) as pool:
        pool.starmap(
            ctc.encode,
            [(args, jobs[i :: args.workers]) for i in range(args.workers)],
        )


@dataclass(frozen=True)
class Score:
    char_edits: int
    chars: int
    word_edits: int
    words: int
    start: bool
    end: bool
    first_ms: float
    stable_ms: float
    prefix: bool
    empty: bool


def score(events, ref, onset):
    # All emissions from one feed arrive together.
    visible = list(dict(events).items())
    text = visible[-1][1] if visible else ""
    target = ref.split()
    got = text.split()
    char_edits, chars, first, prefix, _, empty, stable, _ = ctc.metric(
        visible, ref, onset
    )
    return Score(
        char_edits,
        chars,
        edits(target, got),
        len(target),
        target[:1] == got[:1],
        target[-1:] == got[-1:],
        first,
        stable,
        prefix,
        empty,
    )


def passes(a, b):
    return (
        b.char_edits <= a.char_edits
        and b.word_edits <= a.word_edits
        and b.start >= a.start
        and b.end >= a.end
        and b.prefix >= a.prefix
        and not b.empty
        and 0 <= b.first_ms <= a.first_ms
        and b.stable_ms <= a.stable_ms
    )


def by_200(ms):
    return 0 <= ms <= 200


def report(lang, arm, rows):
    print(
        lang,
        arm,
        len(rows),
        "chars",
        sum(r.char_edits for r in rows),
        sum(r.chars for r in rows),
        "words",
        sum(r.word_edits for r in rows),
        sum(r.words for r in rows),
        "start",
        sum(r.start for r in rows),
        "end",
        sum(r.end for r in rows),
        "first_ms",
        median(r.first_ms for r in rows),
        "stable_ms",
        median(r.stable_ms for r in rows),
        "prefix",
        sum(r.prefix for r in rows),
        "first_200",
        sum(by_200(r.first_ms) for r in rows),
        "prefix_200",
        sum(r.prefix and by_200(r.first_ms) for r in rows),
        "stable_200",
        sum(by_200(r.stable_ms) for r in rows),
        "stable_500",
        sum(0 <= r.stable_ms <= 500 for r in rows),
        "early",
        sum(r.first_ms < 0 for r in rows),
        "empty",
        sum(r.empty for r in rows),
    )


@torch.inference_mode()
def evaluate(out):
    torch.set_num_threads(2)
    head, vocab = ctc.reload(out / "ctc.tstt")
    print("alphabet", len(vocab), "bytes", (out / "ctc.tstt").stat().st_size)
    pairs = {"pl": [], "en": []}
    available = dict.fromkeys(pairs, 0)
    for x, times, baseline, ref, onset, lang in ctc.records(out, "eval"):
        available[lang] += any(by_200(ms - onset) for ms in times)
        ids = torch.cat([head(chunk).argmax(-1) for chunk in x.split(8)]).tolist()
        preview = ctc.collapse(ids, times, vocab)
        pairs[lang].append((score(baseline, ref, onset), score(preview, ref, onset)))
    accepted = True
    for lang, rows in pairs.items():
        if not rows:
            raise ValueError("Missing evaluation language")
        native, candidate = zip(*rows, strict=True)
        report(lang, "native", native)
        report(lang, "ctc", candidate)
        failed = sum(not passes(a, b) for a, b in rows)
        print(
            lang,
            "feed_by_200",
            available[lang],
            "rejected",
            failed,
            "lost_start",
            sum(a.start and not b.start for a, b in rows),
            "lost_end",
            sum(a.end and not b.end for a, b in rows),
        )
        accepted &= failed == 0
    return accepted


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("lib", "model", "root", "english", "out"):
        parser.add_argument(name, type=Path)
    parser.add_argument("--limit", type=int, default=128)
    parser.add_argument("--epochs", type=int, default=15)
    parser.add_argument("--workers", type=int, default=4)
    args = parser.parse_args()
    if min(args.limit, args.epochs, args.workers) < 1:
        parser.error("Positive counts required")
    args.out.mkdir(mode=0o700)
    prepare(args)
    ctc.fit(args.out, args.epochs)
    return 0 if evaluate(args.out) else 3


if __name__ == "__main__":
    raise SystemExit(main())
