"""Pair local hypotheses for review. Disagreement is not reference WER."""

import argparse
import json
import os
from collections import Counter
from difflib import SequenceMatcher
from pathlib import Path

from lab import words


def compare(live, offline):
    if (live["start"], live["end"]) != (offline["start"], offline["end"]):
        raise ValueError("Mismatched cores")
    left, right = live["start"], live["end"]
    text = "".join(piece for _, piece in live["events"])
    selected = [w for w in offline["words"] if 2 * left <= w[0] + w[1] < 2 * right]
    draft = "".join(w[2] for w in selected)
    a, b = words(text), words(draft)
    spans = [
        list(op)
        for op in SequenceMatcher(None, a, b, autojunk=False).get_opcodes()
        if op[0] != "equal"
    ]
    flags = []
    if not a or not b:
        flags.append("empty")
    if a[:1] != b[:1]:
        flags.append("start")
    if a[-1:] != b[-1:]:
        flags.append("end")
    if spans:
        flags.append("disagree")
    if any(
        w[0] < left or w[1] > right
        for w in offline["words"]
        if w[0] < right and w[1] > left
    ):
        flags.append("boundary")
    if words(offline["raw"]) != words("".join(w[2] for w in offline["words"])):
        flags.append("alignment")
    return {
        "start": left,
        "end": right,
        "live": text,
        "offline": draft,
        "flags": flags,
        "spans": spans,
        "reference": None,
    }


def paired(a, b, partial=False):
    for x, y in zip(a, b, strict=not partial):
        if partial and (not x.endswith("\n") or not y.endswith("\n")):
            break
        yield compare(json.loads(x), json.loads(y))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("live", type=Path)
    parser.add_argument("offline", type=Path)
    parser.add_argument("out", type=Path)
    parser.add_argument("--partial", action="store_true")
    args = parser.parse_args()
    os.umask(0o077)
    args.out.mkdir(parents=True, exist_ok=True)
    counts = Counter()
    for path in sorted(args.live.glob("*.jsonl")) + (
        sorted(args.live.glob("*.partial")) if args.partial else []
    ):
        target = args.offline / (path.stem + ".jsonl")
        if args.partial and not target.exists():
            target = target.with_suffix(".partial")
        if not target.exists():
            if args.partial:
                continue
            raise ValueError("Unpaired input")
        out = args.out / (path.stem + ".jsonl")
        if out.exists():
            continue
        temp = out.with_suffix(".tmp")
        with path.open() as a, target.open() as b, temp.open("w") as f:
            full = path.suffix == target.suffix == ".jsonl"
            for row in paired(a, b, not full):
                counts["windows"] += 1
                counts.update(row["flags"])
                print(json.dumps(row, ensure_ascii=False), file=f)
        temp.replace(out if full else out.with_suffix(".partial"))
    print(json.dumps(counts, sort_keys=True))


if __name__ == "__main__":
    main()
