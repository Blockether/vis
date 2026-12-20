"""Measure decoder emission overhead and the separate cost of cached word reductions."""

import argparse
import json
import statistics
import time
from itertools import islice
from pathlib import Path

from confidence import METHODS, read, words
from confidence_audio import LIMITS, decode, fleurs, load


def reductions(root):
    groups = [
        scores
        for corpus in LIMITS
        for row in read(root, corpus)
        for _, scores in words(row["tokens"])
    ]
    result = {}
    for name, method in METHODS.items():
        times = []
        for _ in range(11):
            start = time.process_time_ns()
            list(map(method, groups))
            times.append(time.process_time_ns() - start)
        result[name] = statistics.median(times) / len(groups)
    return result


def paired_decode(root, library, weights):
    clips = list(islice(fleurs(root, "pl_pl", 500), 21))
    lib, model = load(library, weights, "pl", 1)
    pairs = []
    try:
        for i, (_, _, _, pcm) in enumerate(clips):
            order = (False, True) if i % 2 else (True, False)
            times = {}
            texts = set()
            for flag in order:
                start = time.process_time_ns()
                text, _, _ = decode(lib, model, pcm, scores=flag)
                times[flag] = time.process_time_ns() - start
                texts.add(text)
            if len(texts) != 1:
                raise ValueError("Transcript changed when collecting token scores")
            if i:
                pairs.append([times[False], times[True]])
    finally:
        lib.tstt_free(model)
    ratios = [on / off - 1 for off, on in pairs]
    return {
        "pairs_cpu_ns": pairs,
        "median": statistics.median(ratios),
        "quartiles": statistics.quantiles(ratios, n=4, method="inclusive"),
    }


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path)
    parser.add_argument("library", type=Path)
    parser.add_argument("weights", type=Path)
    args = parser.parse_args()
    print(
        json.dumps(
            {
                "decode": paired_decode(args.root, args.library, args.weights),
                "python_ns_per_word": reductions(args.root),
            },
            indent=2,
        )
    )
