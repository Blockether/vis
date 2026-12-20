"""Keep Polish dialogue and noise checks separate from the public test scores."""

import argparse
import json
import tarfile
from pathlib import Path

import numpy as np
from confidence import align, metrics, read, summarize, units
from confidence_audio import fleurs, infer, load, selected, verified


def dialogue(root):
    """Align the two complete CLI transcripts with manual words on each channel."""
    path = "diabiz-sample/cbiz_tc_6642/cbiz_tc_6642"
    with tarfile.open(verified(root, "diabiz-sample.tar.gz")) as archive:
        turns = json.load(archive.extractfile(f"{path}.fa.json"))["text_segments"]
    methods = ("geometric", "arithmetic")
    runs = []
    for method in methods:
        lines = (root / f"dialog-{method}.jsonl").read_text().splitlines()
        runs.append(json.loads(lines[-1])["words"])
    # The sample starts with untranscribed phone prompts, then silence until 20 s.
    outputs = []
    for pair in zip(*runs, strict=True):
        scores = [word.pop("confidence", None) for word in pair]
        if pair[0] != pair[1]:
            raise ValueError("Dialogue text or times changed")
        if pair[0]["start_ms"] >= 15000:
            outputs.append((pair[0], scores))
    errors, predictions, cyrillic = [], [], []
    short = repeated = matched = exact = missing = 0
    for index, role in enumerate(("AGENT", "CLIENT")):
        ref = [
            (turn["seq"], token["token"].casefold())
            for turn in turns
            if turn["role"] == role
            for token in turn["fa_tokens"]
        ]
        words = [
            (key, values)
            for w, values in outputs
            if w["input_index"] == index
            for key, _ in units(w["text"])
        ]
        edits = align([t for _, t in ref], [t for t, _ in words])
        correct = []
        for op, _, j in edits:
            if op != "I":
                correct.append(op == "C")
            if op == "D":
                missing += 1
            else:
                key, scores = words[j]
                predictions.append(scores)
                errors.append(op != "C")
                if any("\u0400" <= c <= "\u04ff" for c in key):
                    cyrillic.append(scores)
        for seq in {seq for seq, _ in ref}:
            positions = [i for i, t in enumerate(ref) if t[0] == seq]
            if len(positions) <= 3:
                short += 1
                exact += all(correct[i] for i in positions)
            for i in positions[1:]:
                if ref[i] == ref[i - 1]:
                    repeated += 1
                    matched += correct[i] and correct[i - 1]
    if any(value is None for pair in predictions for value in pair):
        raise ValueError("Unscored lexical word in verbatim recording")
    results = {
        method: metrics(col, np.asarray(errors, dtype=int))
        for method, col in zip(methods, np.asarray(predictions).T, strict=True)
    }
    return {
        "words": len(predictions),
        "errors": sum(errors),
        "deletions": missing,
        "short_turns": short,
        "all_short_words_matched": exact,
        "repeated_pairs": repeated,
        "both_matched": matched,
        "cyrillic_words": len(cyrillic),
        "cyrillic_at_least_90": {
            method: sum(pair[i] >= 0.90 for pair in cyrillic)
            for i, method in enumerate(methods)
        },
        "methods": results,
    }


def noisy(root, names):
    rng = np.random.default_rng(42)
    for name, group, text, pcm in fleurs(root, "pl_pl", 500):
        if name in names:
            noise = rng.standard_normal(len(pcm), dtype=np.float32)
            # 10 dB over the whole clip. Scale both sources together to avoid clipping.
            mixed = pcm + noise * np.sqrt(np.mean(pcm**2) / (10 * np.mean(noise**2)))
            yield name, group, text, mixed / max(1.0, float(np.max(np.abs(mixed))))


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path)
    parser.add_argument("library", type=Path)
    parser.add_argument("weights", type=Path)
    args = parser.parse_args()
    base = read(args.root, "pl_pl")
    names = selected([row["name"] for row in base], 50)
    control = [row for row in base if row["name"] in names]
    lib, model = load(args.library, args.weights, "pl", 1)
    try:
        noise = list(infer(lib, model, noisy(args.root, names)))
    finally:
        lib.tstt_free(model)
    if [r["name"] for r in control] != [r["name"] for r in noise]:
        raise ValueError("Unpaired noise samples")
    print(
        json.dumps(
            {
                "dialogue": dialogue(args.root),
                "clean": summarize(control),
                "noise": summarize(noise),
            },
            indent=2,
        )
    )
