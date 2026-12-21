"""Cross-check two GigaAM streams with two offline drafts. Never infer truth."""

import argparse
import json
import re
from collections import Counter
from pathlib import Path

from gap_edits import distance, tokens
from gap_report import compare, read


def core(row):
    return "".join(
        w[2] for w in row["words"] if 2 * row["start"] <= w[0] + w[1] < 2 * row["end"]
    )


def audit(inputs, samples, complete):
    base, candidate, whisper, parakeet = inputs
    stats = Counter()
    for name, draft in (("whisper", whisper), ("parakeet", parakeet)):
        result = compare([base, candidate, draft], samples, complete, edits=True)
        for k in (
            "base_edits",
            "candidate_edits",
            "continuous_reference_words",
            "edit_worse",
        ):
            stats[name + "_" + k] = result[k]
    a, b = [], []
    end = 0
    for x, y, w, p in zip(*inputs, strict=complete):
        u, v = tokens(core(w)), tokens(core(p))
        a.extend(u)
        b.extend(v)
        end = x["end"]
        stats["windows"] += 1
        if not (u and v):
            stats["draft_blank"] += 1
            continue

        def hyp(r):
            return tokens("".join(t for _, t in r["events"]))

        hx, hy = hyp(x), hyp(y)
        shared = set(u) & set(v)
        stats["both_nonempty"] += 1
        stats["base_blank"] += not hx
        stats["candidate_blank"] += not hy
        stats["recovered_shared_word"] += not hx and bool(shared.intersection(hy))
        stats["new_blank"] += bool(hx) and not hy
        delta = [distance(ref, hy) - distance(ref, hx) for ref in (u, v)]
        stats["both_improved"] += max(delta) < 0
        stats["both_worse"] += min(delta) > 0
    stats["draft_distance"] = distance(a, b)
    stats["samples"] = end
    stats["complete"] = int(complete)
    return stats


def recordings(index):
    seen = set()
    for row in map(json.loads, index.read_text().splitlines()):
        key = row["id"]
        if key in seen or not re.fullmatch("[0-9a-f]{64}", key):
            raise ValueError("Duplicate or invalid input")
        seen.add(key)
        yield row


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("index", type=Path)
    parser.add_argument(
        "dirs", type=Path, nargs=4, help="Baseline, candidate, Whisper, Parakeet"
    )
    parser.add_argument("--partial", action="store_true")
    args = parser.parse_args()
    total = Counter()
    for row in recordings(args.index):
        rows, done = zip(
            *(read(d / (row["id"] + ".jsonl"), args.partial) for d in args.dirs),
            strict=True,
        )
        n = min(map(len, rows))
        if args.partial:
            rows = [r[:n] for r in rows]
        total.update(audit(rows, row["samples"], all(done)))
    print(json.dumps(total, sort_keys=True))


if __name__ == "__main__":
    main()
