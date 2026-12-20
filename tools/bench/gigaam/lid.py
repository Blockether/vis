"""Private, CPU-only language probe using a native TSTT encoder."""

import argparse
import ctypes as c
import hashlib
import io
import subprocess
import tarfile
import tempfile
from pathlib import Path

import numpy as np
import soundfile as sf
from compare_stream import corpus, measure, native
from ffn_bench import bind
from profile_encoder import SRC

HASHES = {
    "pl_pl": "f14102f21a1be72af158f5cd1165ebf5fc750e0bbb0e01844e35b21b2571832b",
    "en_us": "2658fda72f199e12676ecac9415094667a4e14e149b146e568ea00b2a2f0954c",
}


def build(tmp, lib):
    src = (SRC / "gigaam.inc").read_text()
    src = src.replace(
        "static int giga_stream_chunk(",
        Path(__file__).with_name("lid_probe.inc").read_text()
        + "\nstatic int giga_stream_chunk(",
    )
    needle = "giga_fuse(g, st, x, len3, emb,"
    if src.count(needle) != 1:
        raise ValueError("Check probe insertion")
    (tmp / "gigaam.inc").write_text(
        src.replace(
            needle,
            "if (lid_output) memcpy(lid_output, x, sizeof(float) * len3 * 1024);\n    "
            + """
            if (lid_enabled && !s->any && !st->giga_lang) {
                int choice = lid_pick(x, len3);
                if (choice) {
                    int slot = giga_find_lang(g, choice > 0 ? "pl" : "en");
                    if (slot < 0) return -1;
                    st->giga_lang = slot;
                    emb = g->lang + (size_t)slot * g->E;
                }
            }
            """
            + needle,
        )
    )
    (tmp / "model.c").write_text(
        "static float *lid_output;\nvoid lid_set_output(float *p) { lid_output=p; }\n"
        + (SRC / "model.c").read_text()
    )
    dest = tmp / "lid.dylib"
    subprocess.run(
        [
            "clang",
            "-O3",
            "-dynamiclib",
            "-D_DARWIN_C_SOURCE",
            "-DTSTT_COHERE",
            "-DTSTT_GIGAAM",
            "-DTSTT_SUPERTONIC",
            "-DTSTT_NO_SERVE",
            "-DTSTT_DISPATCH_ARM64",
            f"-I{SRC}",
            f"-I{SRC.parent}/d3-headers",
            tmp / "model.c",
            lib / "libtstt.a",
            *sorted(lib.glob("libtstt_kernels*.a")),
            "-framework",
            "Accelerate",
            "-o",
            dest,
        ],
        check=True,
    )
    a = bind(dest)
    a.lid_set_output.argtypes = [c.c_void_p]
    a.lid_set_output.restype = None
    a.lid_route.argtypes = []
    a.lid_route.restype = c.c_int
    a.lid_begin.argtypes = [c.c_void_p, c.c_uint]
    a.lid_begin.restype = None
    return a


def sample(a, m, x):
    if len(x) < 20640:
        raise ValueError("short")
    if a.tstt_set_language(m, b"auto") < 0:
        raise ValueError("language")
    s = a.tstt_stream_new(m, 320, 4)
    if not s:
        raise RuntimeError("stream")
    buf = c.create_string_buffer(4096)
    y = np.zeros((4, 8, 1024), np.float32)
    try:
        start = 0
        for i in range(4):
            stop = 160 + (i + 1) * 5120
            a.lid_set_output(y[i].ctypes.data)
            if (
                a.tstt_stream_feed(
                    s, x.ctypes.data + 4 * start, stop - start, 0, buf, len(buf)
                )
                < 0
            ):
                raise RuntimeError("feed")
            start = stop
    finally:
        a.lid_set_output(None)
        a.tstt_stream_free(s)
    return y


def train_audio(folder):
    for lang, digest in HASHES.items():
        archive = folder / f"{lang}.tar.gz"
        with archive.open("rb") as f:
            if hashlib.file_digest(f, "sha256").hexdigest() != digest:
                raise ValueError("Archive mismatch")
        count = 0
        with tarfile.open(archive) as tf:
            for item in tf:
                if item.name.endswith(".wav") and item.isfile():
                    x, sr = sf.read(
                        io.BytesIO(tf.extractfile(item).read()), dtype="float32"
                    )
                    if sr != 16000 or x.ndim != 1:
                        raise ValueError("wav")
                    if len(x) < 20640:
                        continue
                    yield x, lang[:2]
                    count += 1
                    if count == 160:
                        break
        if count != 160:
            raise ValueError("Too few files")


def extract(a, m, folder, rows, align, match_gain):
    seen = {hashlib.sha256(x).digest() for x, *_ in rows}
    data = []
    for i, (x, lang) in enumerate(train_audio(folder)):
        key = hashlib.sha256(x).digest()
        if key in seen:
            raise ValueError("Duplicate recording")
        seen.add(key)
        if align:
            level = np.sqrt(
                np.mean(x[: len(x) // 320 * 320].reshape(-1, 320) ** 2, axis=1)
            )
            if match_gain:
                # Match training speech levels across corpora. Live input stays causal.
                gain = 0.06 / max(float(np.percentile(level, 95)), 1e-6)
                x = np.clip(x * gain, -1.0, 1.0).astype(np.float32)
                level *= gain
            idx = np.flatnonzero(level >= 0.01)
            if not len(idx):
                continue
            x = x[max(0, 320 * (idx[0] - 2)) :]
            if len(x) < 20640:
                continue
        data.append((sample(a, m, x), lang))
        if (i + 1) % 40 == 0:
            print("FLEURS", i + 1, flush=True)
    tr, labels = zip(*data, strict=True)
    val = np.array([sample(a, m, x) for x, *_ in rows])
    return np.array(tr), np.array(labels), val


def probabilities(train, labels, val, balanced=False):
    from sklearn.linear_model import LogisticRegression

    def pool(x):
        x = x.reshape(len(x), -1, 1024).astype("d")
        x = x / np.maximum(np.linalg.norm(x, axis=2, keepdims=True), 1e-8)
        y = np.cumsum(x, axis=1)[:, 7::8]
        return y / np.maximum(np.linalg.norm(y, axis=2, keepdims=True), 1e-8)

    a, b = pool(train), pool(val)
    model = LogisticRegression(
        alpha=0.1, max_iter=500, class_weight="balanced" if balanced else None
    )
    model.fit(a.reshape(-1, 1024), np.repeat(labels, 4))
    if list(model.classes_) != ["en", "pl"]:
        raise RuntimeError("classes")
    return np.r_[model.coef_[0], model.intercept_].astype("f"), model.predict_proba(
        b.reshape(-1, 1024)
    )[:, 1].reshape(-1, 4)


def score(a, m, data, rows, align, balanced):
    from statistics import median

    train, labels, val = data
    energy = np.stack(
        [np.sqrt((x[:20480].reshape(4, -1) ** 2).mean(1)) for x, *_ in rows]
    )
    if align:
        val = val * (energy >= 0.01)[:, :, None, None]
    weights, probs = probabilities(train, labels, val, balanced)
    cache = {}

    def get(i, code):
        if (i, code) not in cache:
            cache[i, code] = native(a, m, rows[i][0], code)
        return cache[i, code]

    for language in ("pl", "en", "mix"):
        idx = [i for i, r in enumerate(rows) if r[3] == language]
        for steps in (0, -2, -1) if align else (0, -2, 1, 2, 3, 4, -1):
            edits = words = starts = lost = wc = cyr = routed = missing = worse = 0
            first = []
            for i in idx:
                _, onset, ref, lang = rows[i]
                ev = get(i, "auto")
                baseline = measure(ev, ref, onset)
                if steps == -2:
                    # A chunk only consumes its own energy bit after the last sample.
                    mask = sum(
                        1 << j for j in range(4) if not align or energy[i, j] >= 0.01
                    )
                    a.lid_begin(weights.ctypes.data, mask)
                    try:
                        ev = native(a, m, rows[i][0], "auto")
                        route = a.lid_route()
                    finally:
                        a.lid_begin(None, 0)
                    if route:
                        routed += 1
                        wc += int(
                            lang != "mix" and ("pl" if route > 0 else "en") != lang
                        )
                choices = range(4) if steps == -1 else [steps - 1] if steps > 0 else []
                for j in choices:
                    ms = 330 + j * 320
                    if ev and ev[0][0] <= ms:
                        break
                    if align and energy[i, j] < 0.01:
                        continue
                    p = probs[i, j]
                    if max(p, 1 - p) < 0.8:
                        continue
                    selected = "pl" if p >= 0.5 else "en"
                    wc += int(lang != "mix" and selected != lang)
                    routed += 1
                    ev = [(max(ms, t), s) for t, s in get(i, selected)]
                    break
                n, e, ok, f, c, miss, _ = measure(ev, ref, onset)
                first.append(f)
                words += n
                worse += e > baseline[1]
                edits += e
                starts += ok
                lost += baseline[2] and not ok
                cyr += c
                missing += miss
            print(
                language,
                steps,
                routed,
                wc,
                edits,
                words,
                starts,
                lost,
                cyr,
                missing,
                median(first),
                worse,
                flush=True,
            )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("lib", "model", "folder", "manifest", "english"):
        parser.add_argument(name, type=Path)
    parser.add_argument("--match-gain", action="store_true")
    parser.add_argument("--shift", type=int, default=0)
    parser.add_argument("--balanced", action="store_true")
    parser.add_argument("--speech-only", action="store_true")
    parser.add_argument("--save-features", type=Path)
    args = parser.parse_args()
    if args.match_gain and not args.speech_only:
        parser.error("--match-gain requires --speech-only")
    rows = corpus(args.manifest, args.english)
    if args.shift < 0:
        parser.error("--shift must be nonnegative")
    if args.shift:
        rows = [
            (np.pad(x, (16 * args.shift, 0)), onset + args.shift, ref, lang)
            for x, onset, ref, lang in rows
        ]
    with tempfile.TemporaryDirectory() as tmp:
        a = build(Path(tmp), args.lib)
        m = a.tstt_load(bytes(args.model))
        if not m:
            raise RuntimeError("model")
        try:
            if a.tstt_set_threads(m, 4) < 0:
                raise RuntimeError("threads")
            data = extract(a, m, args.folder, rows, args.speech_only, args.match_gain)
            if args.save_features:
                with args.save_features.open("xb") as f:
                    np.savez(f, *data)
            score(a, m, data, rows, args.speech_only, args.balanced)
        finally:
            a.tstt_free(m)


if __name__ == "__main__":
    main()
