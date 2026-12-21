"""Public-only cross-encoder feature projection. Neither ASR model is updated."""

import argparse
import time
from pathlib import Path
from statistics import median

import numpy as np


def pair(native, teacher):
    if abs(len(native) - 2 * len(teacher)) > 3:
        raise ValueError("unexpected subsampling")
    count = min(len(native) // 2, len(teacher))
    if count < 2:
        raise ValueError("short utterance")
    x = native[: 2 * count].reshape(count, 2, -1).mean(1)
    return x, teacher[:count]


def fit(x, y):
    mx, my = x.mean(0), y.mean(0)
    z = x - mx
    gram = z.T @ z
    gram.flat[:: len(gram) + 1] += 0.01 * np.trace(gram) / len(gram)
    w = np.linalg.solve(gram, z.T @ (y - my))
    if not np.isfinite(w).all():
        raise ValueError("invalid projection")
    return mx, my, w


def cosine(a, b):
    scale = np.linalg.norm(a, axis=1) * np.linalg.norm(b, axis=1)
    return float(np.mean((a * b).sum(1) / np.maximum(scale, 1e-10)))


def encode(session, x):
    from compare_stream import features

    f = features(x)
    f = (f - f.mean(1, keepdims=True)) / (f.std(1, ddof=1, keepdims=True) + 1e-5)
    y, n = session.run(
        None,
        {
            "audio_signal": np.ascontiguousarray(f[None]),
            "length": np.array([f.shape[1]], np.int64),
        },
    )
    return y[0, :, : int(n[0])].T.copy()


def collect(root, cache, encoder, count):
    import onnxruntime as rt
    from ctc import public

    opts = rt.SessionOptions()
    opts.intra_op_num_threads = 1
    opts.add_session_config_entry("session.intra_op.allow_spinning", "0")
    session = rt.InferenceSession(
        str(encoder), opts, providers=["CPUExecutionProvider"]
    )
    if session.get_modelmeta().custom_metadata_map.get("subsampling_factor") != "8":
        raise ValueError("unexpected teacher")
    data = {}
    for pcm, _, text, lang in public(root / "lid", count, set(), set()):
        clips = data.setdefault(lang, [])
        i = (len(data) - 1) * 128 + len(clips)
        with np.load(cache / f"train-{i:04}.npz") as r:
            if str(r["ref"]) != text or str(r["lang"]) != lang:
                raise ValueError("cache order or reference mismatch")
            native = r["features"]
            if len(native) != (len(pcm) // 160 - 1 + 3) // 4:
                raise ValueError("cache length mismatch")
        t = time.perf_counter()
        y = encode(session, pcm)
        elapsed = (time.perf_counter() - t) * 1000
        a, b = pair(native, y)
        clips.append((a, b, elapsed))
        print(lang, len(clips), len(a), round(elapsed, 2), flush=True)
    return data


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("root", "cache", "encoder", "output"):
        parser.add_argument(name, type=Path)
    args = parser.parse_args()
    data = collect(args.root, args.cache, args.encoder, 12)
    train = [row for clips in data.values() for row in clips[:8]]
    x, y = [np.concatenate([row[i] for row in train]) for i in range(2)]
    mx, my, w = fit(x, y)
    with args.output.open("xb") as f:
        np.savez(f, mx=mx, my=my, w=w)
    rng = np.random.default_rng(42)
    print("frames", len(x), "bytes", args.output.stat().st_size)
    for lang, clips in data.items():
        scores = []
        for a, b, elapsed in clips[8:]:
            t = time.perf_counter()
            z = (a - mx) @ w
            ms = (time.perf_counter() - t) * 1000
            target = b - my
            scores.append(
                (
                    cosine(z, target),
                    cosine(z, target[rng.permutation(len(b))]),
                    elapsed,
                    ms,
                )
            )
        print(
            lang,
            "frames",
            sum(len(c[0]) for c in clips[8:]),
            "median",
            *[round(median(v), 5) for v in zip(*scores, strict=True)],
        )


if __name__ == "__main__":
    main()
