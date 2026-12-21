"""Public-only sequence distillation from an offline teacher to a causal CTC head."""

import argparse
import os
from collections import Counter
from pathlib import Path

import ctc
import numpy as np
import scale
import torch
from compare_stream import words
from lab import edits


def label(rec, x):
    s = rec.create_stream()
    s.accept_waveform(16000, x)
    rec.decode_stream(s)
    return " ".join(words(s.result.text))


def aligned(text, n):
    return (
        bool(text)
        and len(text) + sum(a == b for a, b in zip(text, text[1:], strict=False)) <= n
    )


def prepare(root, cache, out, model, train, test):
    import sherpa_onnx

    rec = sherpa_onnx.OfflineRecognizer.from_transducer(
        encoder=str(model / "encoder.int8.onnx"),
        decoder=str(model / "decoder.int8.onnx"),
        joiner=str(model / "joiner.int8.onnx"),
        tokens=str(model / "tokens.txt"),
        model_type="nemo_transducer",
        feature_dim=128,
        num_threads=2,
    )
    for arm in ("human", "teacher"):
        (out / arm).mkdir()
    used = Counter()
    evals = []
    rows = ctc.public(root / "lid", 128, set(), set())
    for i, (x, _, ref, lang) in enumerate(rows):
        if used[lang] >= train + test:
            continue
        with np.load(cache / f"train-{i:04}.npz") as data:
            if data["ref"].item() != ref or data["lang"].item() != lang:
                raise ValueError("Cache and public archive disagree")
            hyp = label(rec, x)
            if used[lang] < train:
                if not aligned(hyp, len(data["features"])):
                    continue
                for arm, text in [("human", ref), ("teacher", hyp)]:
                    np.savez(
                        out / arm / f"train-{i:04}.npz", **{**dict(data), "ref": text}
                    )
            else:
                rms = x[: len(x) // 160 * 160].reshape(-1, 160).std(1)
                active = np.flatnonzero(
                    np.convolve(rms > 200 / 32768, [1] * 4, "valid") >= 3
                )
                if not len(active):
                    print("onset unavailable, using clip start", lang, i, flush=True)
                onset = 10 * int(active[0]) if len(active) else 0
                np.savez(out / f"eval-{i:04}.npz", **{**dict(data), "onset": onset})
                evals.append((lang, ref.split(), hyp.split()))
        used[lang] += 1
        print("prepared", lang, used[lang], flush=True)
    if used != Counter({"pl": train + test, "en": train + test}):
        raise ValueError("Insufficient examples")
    for lang in used:
        pairs = [(r, h) for k, r, h in evals if k == lang]
        print(
            lang,
            "offline teacher edits",
            sum(edits(r, h) for r, h in pairs),
            sum(len(r) for r, _ in pairs),
        )


def run(out, epochs):
    heads = {k: ctc.fit(out / k, epochs) for k in ("human", "teacher")}
    results = {}
    with torch.inference_mode():
        for x, times, baseline, ref, onset, lang in ctc.records(out, "eval"):
            events = {"native": baseline}
            for arm, (head, vocab) in heads.items():
                ids = torch.cat(
                    [head(chunk).argmax(-1) for chunk in x.split(8)]
                ).tolist()
                events[arm] = ctc.collapse(ids, times, vocab)
            for k, ev in events.items():
                results.setdefault((lang, k), []).append(scale.score(ev, ref, onset))
    for (lang, arm), rr in results.items():
        scale.report(lang, arm, rr)
    return all(
        scale.passes(base, student)
        for (lang, k), scores in results.items()
        if k == "teacher"
        for base, student in zip(results[lang, "native"], scores, strict=True)
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("root", "cache", "out", "model"):
        parser.add_argument(key, type=Path)
    parser.add_argument("--train", type=int, default=16)
    parser.add_argument("--test", type=int, default=4)
    parser.add_argument("--epochs", type=int, default=15)
    a = parser.parse_args()
    if min(a.train, a.test, a.epochs) < 1 or a.train + a.test > 128:
        parser.error("Invalid counts")
    os.umask(0o077)
    a.out.mkdir()
    prepare(a.root, a.cache, a.out, a.model, a.train, a.test)
    return 0 if run(a.out, a.epochs) else 3


if __name__ == "__main__":
    raise SystemExit(main())
