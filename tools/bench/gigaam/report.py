"""Write paired development or test metrics to standard output."""

import csv
import json
import math
import statistics
import sys
from pathlib import Path


def cases(path):
    rows = json.loads(path.read_text())
    return {(r["clip"], r["chunk_ms"], r["shift_ms"]): r for r in rows}


def latency(row, field):
    return math.inf if row[field] is None else row[field]


def report(folder):
    base = cases(folder / "base.json")
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow(
        [
            "arm",
            "chunk_ms",
            "clips",
            "cases",
            "first_p50_ms",
            "first_p90_ms",
            "stable_p50_ms",
            "prefix_by_500",
            "correct_stable_by_500",
            "correct",
            "early",
            "missing",
            "edits",
            "words",
            "faster",
            "slower",
            "lost_correct",
        ]
    )
    for arm in ("base", "control", "fastemit", "delay"):
        path = folder / f"{arm}.json"
        if not path.exists():
            continue
        data = cases(path)
        if data.keys() != base.keys():
            raise ValueError("Unpaired cases")
        for ms in (160, 320):
            keys = [k for k in data if k[1] == ms]
            rows = [data[k] for k in keys]
            first = sorted(latency(r, "first_ms") for r in rows)
            stable = [latency(r, "stable_ms") for r in rows]
            writer.writerow(
                [
                    arm,
                    ms,
                    len({k[0] for k in keys}),
                    len(keys),
                    statistics.median(first),
                    first[math.ceil(0.9 * len(keys)) - 1],
                    statistics.median(stable),
                    sum(
                        r["prefix"] and 0 <= latency(r, "first_ms") <= 500 for r in rows
                    ),
                    sum(
                        r["correct"] and 0 <= latency(r, "stable_ms") <= 500
                        for r in rows
                    ),
                    sum(r["correct"] for r in rows),
                    sum(r["early"] for r in rows),
                    first.count(math.inf),
                    sum(r["errors"] for r in rows),
                    sum(r["reference_words"] for r in rows),
                    sum(
                        latency(data[k], "first_ms") < latency(base[k], "first_ms")
                        for k in keys
                    ),
                    sum(
                        latency(data[k], "first_ms") > latency(base[k], "first_ms")
                        for k in keys
                    ),
                    sum(base[k]["correct"] and not data[k]["correct"] for k in keys),
                ]
            )


if __name__ == "__main__":
    report(Path(sys.argv[1]))
