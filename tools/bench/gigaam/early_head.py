"""Fit opening character readouts on FLEURS only. Score the frozen Vis evaluation rows."""

import argparse
import hashlib
import io
import json
import tarfile
from pathlib import Path

import numpy as np
import soundfile as sf
from early import corpus, words
from early_report import score

DIGESTS = {
    "pl_pl": "c4d7be870be2d252184fc7a415117064a386e39a04e7eb5bfefb0e70c4a1607c",
    "en_us": "9d57ee7e91e9d4c92edb39f6bbea668ef8dc2a3ff96eb510d5580b2ad05d17ec",
}


def gate(x):
    rms = np.sqrt(np.mean(x[: len(x) // 160 * 160].reshape(-1, 160) ** 2, axis=1))
    found = np.flatnonzero(
        np.convolve((rms > 200 / 32768).astype(int), np.ones(4), "valid") >= 3
    )
    return int(found[0]) * 10 if len(found) else len(x) / 16


def aligned_start(x):
    level = np.sqrt(np.mean(x[: len(x) // 320 * 320].reshape(-1, 320) ** 2, axis=1))
    idx = np.flatnonzero(level >= 0.01)
    return max(0, 20 * (int(idx[0]) - 2)) if len(idx) else None


def labels(folder, aligned):
    for lang, digest in DIGESTS.items():
        data = (folder / f"{lang}.tsv").read_bytes()
        if hashlib.sha256(data).hexdigest() != digest:
            raise ValueError("Check FLEURS labels")
        mapping = {
            r[1]: words(r[3])[0][0]
            for r in (line.split("\t") for line in data.decode().splitlines())
        }
        with tarfile.open(folder / f"{lang}.tar.gz") as tf:
            n = 0
            for item in tf:
                if not item.name.endswith(".wav") or not item.isfile():
                    continue
                with sf.SoundFile(io.BytesIO(tf.extractfile(item).read())) as f:
                    if len(f) < 20640:
                        continue
                    samples = f.read(dtype="float32")
                    start = aligned_start(samples) if aligned else gate(samples[:20640])
                if not aligned or (
                    start is not None and len(samples) - 16 * start >= 20640
                ):
                    yield lang[:2], mapping[Path(item.name).name], start
                n += 1
                if n == 160:
                    break


def pool(x, starts):
    x = x.reshape(len(x), -1, 1024).astype("d")
    x /= np.maximum(1e-8, np.linalg.norm(x, axis=2, keepdims=True))
    if starts is not None:
        x *= (np.arange(x.shape[1])[None, :] * 40 + 40 > np.array(starts)[:, None])[
            :, :, None
        ]
    x = x.mean(axis=1)
    return x / np.maximum(np.linalg.norm(x, axis=1, keepdims=True), 1e-8)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for n in ("root", "english", "folder", "trace"):
        parser.add_argument(n, type=Path)
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--gate", action="store_true")
    mode.add_argument("--aligned", action="store_true")
    mode.add_argument("--gain", action="store_true")
    args = parser.parse_args()
    clips = corpus(args.root, args.english)
    rows = [
        r
        for r in map(json.loads, args.trace.read_text().splitlines())
        if r[:2] == [320, "auto"]
    ]
    with np.load(args.folder / ("gain.npz" if args.gain else "features.npz")) as data:
        train, langs, val = (data[f"arr_{i}"] for i in range(3))
    if args.aligned:
        with np.load(args.folder / "aligned.npz") as data:
            train, langs = data["arr_0"], data["arr_1"]
    pairs = list(labels(args.folder, args.aligned))
    # The gain-adjusted fit retains every training file in archive order.
    aligned = args.gain or args.aligned
    if [p[0] for p in pairs] != langs.tolist():
        raise ValueError("Check feature order")
    vocab, idx = np.unique([p[1] for p in pairs], return_inverse=True)
    y = np.eye(len(vocab))[idx]
    observed = [[] for _ in clips]
    print("classes", len(vocab), "training", len(train))
    valid_starts = [gate(x[:20640]) for x, *_ in clips] if args.gate else None
    if aligned:
        valid_starts = [aligned_start(x[:20640]) for x, *_ in clips]
        valid_starts = [start if start is not None else 1290 for start in valid_starts]
    train_starts = [p[2] for p in pairs] if args.gate else None
    for i, r in enumerate(rows):
        r[5] = observed[i]
    heads = []
    for k in (1, 2, 3, 4):
        x = pool(train[:, :k], train_starts)
        w = x.T @ np.linalg.solve(x @ x.T + np.eye(len(x)), y)
        heads.append(w)
        pooled = pool(val[: len(clips), :k], valid_starts)
        scores = pooled @ w
        if aligned:
            for i, start in enumerate(valid_starts):
                idx = max(0, (k * 320 - start - 1) // 320)
                scores[i] = pooled[i] @ heads[idx]
        ordered = np.argsort(scores, axis=1)
        for i, (_, onset, ref, lang) in enumerate(clips):
            if rows[i][2:5] != [lang, i, ref]:
                raise ValueError("Trace order")
            if valid_starts is not None and 320 * k + 10 < valid_starts[i] + (
                200 if aligned else 160
            ):
                continue
            runner, best = ordered[i, -2:]
            observed[i].append(
                (
                    320 * k + 10 - onset,
                    0,
                    scores[i, best] - scores[i, runner],
                    vocab[best],
                )
            )
    for group in ("pl", "en", "all"):
        items = [r for r in rows if group in ("all", r[2])]
        for threshold in (None, 0, 0.025, 0.05, 0.1, 0.2, 0.3, 0.4):
            print(
                group,
                threshold,
                *score(items, (None if threshold is None else 0, threshold, 1)),
            )


if __name__ == "__main__":
    main()
