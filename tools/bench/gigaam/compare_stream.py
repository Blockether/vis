"""Compare Vis TSTT with an external 320 ms Nemotron control on private audio."""

import argparse
import io
import json
import re
import statistics
import time
from functools import lru_cache
from pathlib import Path

import numpy as np
import onnxruntime as rt
import pyarrow.parquet as pq
import soundfile as sf
from ffn_bench import bind, clips, run
from lab import edits
from librosa.filters import mel


def load(folder):
    V = json.loads((folder / "vocab.json").read_text())
    L = json.loads((folder / "languages.json").read_text())["promptDictionary"]
    so = rt.SessionOptions()
    so.intra_op_num_threads = 4
    so.add_session_config_entry("session.intra_op.allow_spinning", "0")

    def session(m):
        return rt.InferenceSession(
            str(folder / (m + ".onnx")), so, providers=["CPUExecutionProvider"]
        )

    enc, dec, joint = map(session, ["encoder", "decoder", "joint"])
    return enc, dec, joint, V, L


@lru_cache(maxsize=1)
def filters():
    return mel(sr=16000, n_fft=512, n_mels=128)


def features(x):
    x = np.r_[x[:1], x[1:] - 0.97 * x[:-1]]
    fr = np.lib.stride_tricks.sliding_window_view(np.pad(x, 256, mode="reflect"), 512)[
        ::160
    ]
    power = abs(np.fft.rfft(fr * np.pad(np.hanning(401)[:-1], 56))) ** 2
    return np.log(filters() @ power.T + 2**-24).astype("f")


def nemo(models, x, lang):
    enc, dec, joint, V, L = models
    mask = np.zeros((1, 128), "f")
    mask[0, L[lang]] = 1
    state = [
        np.zeros(i.shape, "i" if "int" in i.type else "f") for i in enc.get_inputs()[3:]
    ]
    h = c = np.zeros((2, 1, 640), "f")

    def pred(k, h, c):
        return dec.run(None, {"token": np.array([[k]], np.int64), "h": h, "c": c})

    y, h, c = pred(13087, h, c)
    s = ""
    events = []
    for j in range(0, len(x), 5120):
        part = x[j : j + 5120]
        a = features(np.pad(part, (0, 5120 - len(part))))[:, :32]
        feed = [
            np.ascontiguousarray(a[None]),
            np.array([32], "i"),
            mask,
            *state,
        ]
        z, length, *state = enc.run(
            None, dict(zip([i.name for i in enc.get_inputs()], feed, strict=True))
        )
        for v in z[0, : length[0]]:
            for _ in range(10):
                k = int(
                    joint.run(
                        None, {"encoder_output": v[None, None], "decoder_output": y}
                    )[0].argmax()
                )
                if k == 13087:
                    break
                s += V[str(k)].replace("▁", " ")
                events.append((min(len(x) / 16, (j + 5120) / 16), s))
                y, h, c = pred(k, h, c)
    return events


def words(t):
    return re.findall(
        r"\w+", re.sub(r"<[^>]+>", "", t.casefold()).replace("'", "").replace("’", "")
    )


def corpus(manifest, english):
    pl = [(x, onset, t, "pl") for x, onset, t in clips(manifest)]
    en = []
    for r in pq.read_table(english).to_pylist():
        x, s = sf.read(io.BytesIO(r["audio"]["bytes"]), dtype="float32")
        if s != 16000 or x.ndim != 1:
            raise ValueError("Expected mono 16 kHz")
        if len(x) < 100000:
            en.append((x, 0, words(r["text"]), "en"))
        if len(en) == len(pl):
            break
    if not pl or len(en) != len(pl):
        raise ValueError("Need equal nonempty Polish and English samples")
    mix = []
    for i, ((x, _, t, _), (y, _, u, _)) in enumerate(zip(pl, en, strict=False)):
        if i % 2:
            x, y, t, u = y, x, u, t
        mix.append((np.r_[x, np.zeros(2400, "f"), y], 0, t + u, "mix"))
    return pl + en + mix[:10]


def native(lib, model, x, prompt):
    if lib.tstt_set_language(model, prompt.encode()) < 0:
        raise ValueError(prompt)
    pieces, _, _ = run(lib, model, 320, x, 0)
    text = ""
    events = []
    for sample, piece in pieces:
        text += piece
        events.append((sample / 16, text))
    return events


def measure(events, ref, onset):
    hyp = words(events[-1][1]) if events else []
    first = next((ms - onset for ms, text in events if words(text)), float("inf"))
    prefix = next((words(text)[0] for _, text in events if words(text)), None)
    return (
        len(ref),
        edits(ref, hyp),
        ref[:1] == hyp[:1],
        first,
        bool(re.search("[а-я]", " ".join(hyp))),
        not hyp,
        bool(prefix and ref[0].startswith(prefix)),
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("manifest", "english", "library", "tstt", "nemotron"):
        parser.add_argument(name, type=Path)
    a = parser.parse_args()
    rows = corpus(a.manifest, a.english)
    lib = bind(a.library)
    models = load(a.nemotron)
    model = lib.tstt_load(bytes(a.tstt))
    if not model:
        raise ValueError(a.tstt)
    try:
        if lib.tstt_set_threads(model, 4) < 0:
            raise ValueError("threads")
        separate = {}
        data = {}
        for i, (x, onset, ref, lang) in enumerate(rows):
            for p in ["auto", lang] if lang != "mix" else ["auto"]:
                pair = {}
                for arm in ["vis", "nemo"] if i % 2 else ["nemo", "vis"]:
                    start = time.perf_counter()
                    ev = (
                        native(lib, model, x, p) if arm == "vis" else nemo(models, x, p)
                    )
                    rtf = (time.perf_counter() - start) * 16000 / len(x)
                    if lang != "mix":
                        separate[i, arm, p] = words(ev[-1][1]) if ev else []
                    pair[arm] = measure(ev, ref, onset)
                    data.setdefault((lang, p, arm), []).append((*pair[arm], rtf))
                fastest = min(pair, key=lambda arm: pair[arm][3])
                data.setdefault((lang, p, "race"), []).append(
                    (
                        *pair["vis"][:3],
                        pair[fastest][3],
                        *pair["vis"][4:6],
                        pair[fastest][6],
                        None,
                    )
                )
        count = sum(row[3] == "pl" for row in rows)
        for pol in ("vis", "nemo"):
            for eng in ("vis", "nemo"):
                for prompt in ("auto", "known"):
                    err = 0
                    for i, (_, _, ref, _) in enumerate(rows[count * 2 :]):
                        left = separate[i, pol, "auto" if prompt == "auto" else "pl"]
                        right = separate[
                            count + i, eng, "auto" if prompt == "auto" else "en"
                        ]
                        err += edits(ref, right + left if i % 2 else left + right)
                    print("split", pol, eng, prompt, err)
        for key, results in sorted(data.items()):
            total, err, ok, first, cyr, missing, prefix, rtf = zip(
                *results, strict=False
            )
            print(
                *key,
                len(results),
                sum(err),
                sum(total),
                sum(ok),
                statistics.median(first),
                sum(cyr),
                sum(missing),
                sum(prefix),
                statistics.median(rtf) if rtf[0] is not None else "-",
            )
    finally:
        lib.tstt_free(model)


if __name__ == "__main__":
    main()
