"""Audit identical audio coverage and agreement with an independent offline draft."""

import argparse
import json
import re
from collections import Counter
from difflib import SequenceMatcher
from pathlib import Path

from gap_edits import measure, tokens


def read(path, partial):
    if partial and not path.exists():
        path = path.with_suffix(".partial")
        if not path.exists():
            return [], False
    with path.open() as f:
        rows = [json.loads(line) for line in f if line.endswith("\n")]
    return rows, path.suffix == ".jsonl"


def compare(rows, samples, complete, *, edits=False):
    pieces = []
    cursor = 0
    stats = Counter()
    for before, after, teacher in zip(*rows, strict=complete):
        end = before["end"]
        if (
            end <= cursor
            or end > samples
            or any(
                r["start"] != cursor or r["end"] != end
                for r in (before, after, teacher)
            )
        ):
            raise ValueError("Unpaired sample ranges")
        draft = "".join(
            w[2] for w in teacher["words"] if 2 * cursor <= w[0] + w[1] < 2 * end
        )
        ref = tokens(draft)
        texts = [draft]
        stats["reference_words"] += len(ref)
        stats["windows"] += 1
        scores = []
        for arm, r in (("base", before), ("candidate", after)):
            texts.append("".join(t for _, t in r["events"]))
            hyp = tokens(texts[-1])
            score = sum(
                b.size
                for b in SequenceMatcher(
                    None, hyp, ref, autojunk=False
                ).get_matching_blocks()
            )
            scores.append(score)
            stats[arm + "_words"] += len(hyp)
            stats[arm + "_matched"] += score
            stats[arm + "_unmatched"] += len(hyp) - score
            stats[arm + "_blank"] += bool(ref and not hyp)
            stats[arm + "_unconfirmed"] += bool(hyp and not ref)
        stats["improved"] += scores[1] > scores[0]
        stats["worse"] += scores[1] < scores[0]
        if edits:
            pieces.append(texts)
        cursor = end
    if complete and cursor != samples:
        raise ValueError("Missing tail")
    stats["samples"] += cursor
    stats["complete"] += complete
    if edits:
        stats.update(measure(pieces))
    return stats


def report(index, dirs, partial, *, edits=False):
    total = Counter()
    seen = set()
    for row in map(json.loads, index.read_text().splitlines()):
        key = row["id"]
        if key in seen or not re.fullmatch("[0-9a-f]{64}", key):
            raise ValueError("Duplicate or invalid input")
        seen.add(key)
        paths = [d / (key + ".jsonl") for d in dirs]
        inputs, done = zip(*(read(p, partial) for p in paths), strict=True)
        total.update(compare(inputs, row["samples"], all(done), edits=edits))
    total["recordings"] = len(seen)
    return dict(total)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("index", type=Path)
    parser.add_argument(
        "dirs", type=Path, nargs=3, help="Baseline, candidate and timed offline results"
    )
    parser.add_argument("--partial", action="store_true")
    parser.add_argument(
        "--edits",
        action="store_true",
        help="Count word edits per window and across each paired recording prefix",
    )
    args = parser.parse_args()
    print(
        json.dumps(
            report(args.index, args.dirs, args.partial, edits=args.edits),
            sort_keys=True,
        )
    )


if __name__ == "__main__":
    main()
