"""Score word errors, calibration and review budgets on cached GigaAM emissions."""

import argparse
import json
import math
import re
from collections import Counter
from itertools import groupby
from pathlib import Path

import numpy as np
from confidence_audio import LIMITS

BUDGETS = (1, 5, 10)
TAGS = re.compile(r"\[[^\]]*\]|\bspeaker\s*[0-9]+\s*:", re.I)


def geometric(scores):
    return 0.0 if 0 in scores else math.exp(sum(map(math.log, scores)) / len(scores))


METHODS = {
    "geometric": geometric,
    "arithmetic": lambda scores: sum(scores) / len(scores),
    "minimum": min,
    "product": math.prod,
}


def means(scores):
    return tuple(method(scores) for method in METHODS.values())


def units(text):
    """Return one key per whitespace word, retaining positions for token lookup."""
    text = TAGS.sub(lambda m: " " * len(m[0]), text)
    for match in re.finditer(r"\S+", text):
        indices = [i for i in range(*match.span()) if text[i].isalnum()]
        if indices:
            yield "".join(text[i] for i in indices).casefold(), indices


def words(tokens):
    text = "".join(piece for piece, _ in tokens)
    owner = [i for i, (piece, _) in enumerate(tokens) for _ in piece]
    for key, indices in units(text):
        scores = [tokens[i][1] for i, _ in groupby(owner[j] for j in indices)]
        if not all(0 <= score <= 1 for score in scores):
            raise ValueError("Invalid token score")
        yield key, scores


def align(ref, hyp):
    """Trace the minimum edit path. Prefer fewer deletions, then diagonal moves."""
    costs = [[(i, i)] for i in range(len(ref) + 1)]
    costs[0] = [(j, 0) for j in range(len(hyp) + 1)]
    moves = [["I"] * (len(hyp) + 1)]
    for i, target in enumerate(ref, 1):
        moves.append(["D"])
        for j, guess in enumerate(hyp, 1):
            e, d = costs[i - 1][j - 1]
            ins, di = costs[i][j - 1]
            delete, dd = costs[i - 1][j]
            choices = [(e + (target != guess), d), (ins + 1, di), (delete + 1, dd + 1)]
            cost = min(choices)
            costs[i].append(cost)
            moves[i].append(
                ("C" if target == guess else "S", "I", "D")[choices.index(cost)]
            )
    i, j = len(ref), len(hyp)
    edits = []
    while i or j:
        op = moves[i][j]
        i -= op != "I"
        j -= op != "D"
        edits.append((op, None if op == "I" else ref[i], None if op == "D" else j))
    return edits[::-1]


def label(row):
    ref = [key for key, _ in units(row["ref"])]
    hyp = list(words(row["tokens"]))
    for op, target, j in align(ref, [key for key, _ in hyp]):
        item = {"op": op, "ref": target}
        if j is not None:
            word, scores = hyp[j]
            item.update(
                word=word,
                n=len(scores),
                scores=[float(np.float32(x)) for x in means(scores)],
            )
        yield item


def average_precision(hits, ends):
    if not hits[-1]:
        return None
    return float(np.dot(np.diff(hits, prepend=0), hits / ends) / hits[-1])


def metrics(scores, errors):
    """Average precision and recall at a fixed review budget, with score ties pooled."""
    n = len(scores)
    if not n:
        raise ValueError("No scored words")
    order = np.argsort(scores)
    scores = scores[order]
    errors = errors[order]
    ends = np.r_[np.flatnonzero(np.diff(scores)) + 1, n]
    hits = errors.cumsum()[ends - 1]
    total = int(hits[-1])
    residual = scores - (1 - errors)
    bins = np.minimum((scores * 10).astype(int), 9)
    mass = np.bincount(bins, weights=residual, minlength=10)
    result = {
        "ap": average_precision(hits, ends),
        "brier": float(np.mean(residual**2)),
        "ece": float(np.abs(mass).sum() / n),
    }
    near = (scores >= 0.875) & (scores < 0.925)
    result["near_90"] = {
        "words": int(near.sum()),
        "mean": float(scores[near].mean()) if near.any() else None,
        "accuracy": float(1 - errors[near].mean()) if near.any() else None,
    }
    for budget in BUDGETS:
        k = math.ceil(n * budget / 100)
        # Expected number found under random tie breaking at the cutoff.
        found = np.interp(k, np.r_[0, ends], np.r_[0, hits])
        result[f"recall_{budget}"] = float(found / total) if total else None
    return result


def paired_ap(groups, scores, errors, repeats):
    """Resample whole prompts or speakers, with the same draws for each method."""
    _, ids = np.unique(groups, return_inverse=True)
    size = int(ids.max()) + 1
    rng = np.random.default_rng(42)
    draws = rng.multinomial(size, np.ones(size) / size, size=repeats)
    ap = np.empty((len(METHODS), repeats))
    for i, col in enumerate(scores.T):
        order = np.argsort(col)
        group, err = ids[order], errors[order]
        ends = np.r_[np.flatnonzero(np.diff(col[order])), len(col) - 1]
        for j, draw in enumerate(draws):
            w = draw[group]
            total = w.cumsum()[ends]
            hits = (w * err).cumsum()[ends]
            mask = total > 0
            ap[i, j] = average_precision(hits[mask], total[mask])
    return {
        name: np.nanpercentile(values - ap[0], [2.5, 97.5]).tolist()
        for name, values in zip(list(METHODS)[1:], ap[1:], strict=True)
    }


def summarize(rows, labels=None, repeats=0):
    counts = Counter()
    data = []
    frames = elapsed = 0
    for row in rows:
        items = list(label(row))
        counts.update(w["op"] for w in items)
        frames += row["frames"]
        elapsed += row["elapsed_ns"]
        if labels is not None:
            print(
                json.dumps(
                    {"corpus": row["corpus"], "name": row["name"], "words": items},
                    ensure_ascii=False,
                ),
                file=labels,
            )
        for w in items:
            if w["op"] != "D":
                data.append(
                    (
                        row.get("corpus", "") + "/" + row["group"],
                        w["op"] != "C",
                        w["scores"],
                    )
                )
    groups, errors, scores = zip(*data, strict=True)
    scores = np.asarray(scores)
    errors = np.asarray(errors, dtype=int)
    reference = counts["C"] + counts["S"] + counts["D"]
    result = {
        "clips": len(rows),
        "groups": len(set(groups)),
        "seconds": frames / 16000,
        "decode_seconds": elapsed / 1e9,
        "words": len(data),
        "errors": int(errors.sum()),
        "substitutions": counts["S"],
        "insertions": counts["I"],
        "deletions": counts["D"],
        "wer": (counts["S"] + counts["I"] + counts["D"]) / reference,
        "methods": {
            name: metrics(col, errors)
            for name, col in zip(METHODS, scores.T, strict=True)
        },
    }
    if repeats and errors.any():
        result["ap_minus_geometric_95"] = paired_ap(groups, scores, errors, repeats)
    return result


def read(root, corpus):
    rows = [
        json.loads(line) for line in (root / f"{corpus}.jsonl").read_text().splitlines()
    ]
    if (
        len(rows) != LIMITS[corpus]
        or len({r["name"] for r in rows}) != len(rows)
        or any(r["corpus"] != corpus for r in rows)
    ):
        raise ValueError(f"Incomplete or duplicate rows for {corpus}")
    return rows


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path)
    args = parser.parse_args()
    summary = {}
    all_rows = []
    with (args.root / "words.jsonl").open("w") as out:
        for corpus in LIMITS:
            rows = read(args.root, corpus)
            summary[corpus] = summarize(rows, out, repeats=1000)
            all_rows.extend(rows)
    summary["all"] = summarize(all_rows)
    # A number written as digits can disagree with the same number spoken in words.
    summary["no_digits"] = summarize(
        [
            row
            for row in all_rows
            if not any(
                c.isdigit()
                for c in row["ref"] + "".join(piece for piece, _ in row["tokens"])
            )
        ]
    )
    print(json.dumps(summary, indent=2, allow_nan=False))
