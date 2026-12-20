"""Fit a causal character CTC head to frozen native TSTT encoder rows."""

import argparse
import ctypes
import hashlib
import io
import json
import statistics
import tarfile
import tempfile
import time
from pathlib import Path

import ctc_weights
import numpy as np
import soundfile as sf
import torch
from compare_stream import corpus, words
from early_head import DIGESTS
from lab import edits
from lid import HASHES, build
from torch.nn import functional as F


def public(folder, limit, seen, texts):
    for code, digest in HASHES.items():
        data = (folder / f"{code}.tsv").read_bytes()
        if hashlib.sha256(data).hexdigest() != DIGESTS[code]:
            raise ValueError("Transcript mismatch")
        labels = {
            r[1]: " ".join(words(r[3]))
            for r in (line.split("\t") for line in data.decode().splitlines())
        }
        archive = folder / f"{code}.tar.gz"
        with archive.open("rb") as f:
            if hashlib.file_digest(f, "sha256").hexdigest() != digest:
                raise ValueError("Audio mismatch")
        count = 0
        with tarfile.open(archive) as tf:
            for item in tf:
                if not item.isfile() or not item.name.endswith(".wav"):
                    continue
                text = labels[Path(item.name).name]
                if not text or text in texts:
                    continue
                x, sr = sf.read(
                    io.BytesIO(tf.extractfile(item).read()), dtype="float32"
                )
                if sr != 16000 or x.ndim != 1:
                    raise ValueError("Expected 16 kHz mono")
                key = hashlib.sha256(x).digest()
                n = (len(x) // 160 - 1 + 3) // 4
                if (
                    key in seen
                    or len(text)
                    + sum(a == b for a, b in zip(text, text[1:], strict=False))
                    > n
                ):
                    continue
                seen.add(key)
                texts.add(text)
                yield x, 0, text, code[:2]
                count += 1
                if count == limit:
                    break
        if count != limit:
            raise ValueError("Insufficient independent examples")


def extract(a, m, x):
    stream = a.tstt_stream_new(m, 320, 2)
    if not stream:
        raise RuntimeError("Cannot create stream")
    buf = ctypes.create_string_buffer(8192)
    feat = []
    times = []
    ev = []
    hyp = ""
    try:
        start = 0
        while start < len(x):
            stop = min(len(x), start + (5120 if start else 5280))
            z = np.zeros((8, 1024), np.float32)
            a.lid_set_output(z.ctypes.data)
            n = a.tstt_stream_feed(
                stream,
                x.ctypes.data + 4 * start,
                stop - start,
                int(stop == len(x)),
                buf,
                len(buf),
            )
            if n < 0 or n >= len(buf):
                raise RuntimeError("Feed")
            if n:
                hyp += buf.value.decode()
                if words(hyp):
                    ev.append((stop / 16, " ".join(words(hyp))))
            frames = max(0, (stop - start) // 160 - int(start == 0))
            size = (frames + 3) // 4
            feat.extend(z[:size])
            times.extend([stop / 16] * size)
            start = stop
    finally:
        a.lid_set_output(None)
        a.tstt_stream_free(stream)
    return np.array(feat), times, ev


def examples(args):
    rows = []
    for x, onset, ref, lang in corpus(args.root / "clips.jsonl", args.english):
        if lang == "mix":
            continue
        if lang == "en":
            rms = x[: len(x) // 160 * 160].reshape(-1, 160).std(1)
            onset = (
                int(
                    np.flatnonzero(
                        np.convolve(rms > 200 / 32768, [1] * 4, "valid") >= 3
                    )[0]
                )
                * 10
            )
        rows.append((x, onset, " ".join(ref), lang))
    seen = {hashlib.sha256(x).digest() for x, *_ in rows}
    texts = {r[2] for r in rows}
    train = public(args.root / "lid", args.limit, seen, texts)
    for name, items in (("train", train), ("eval", rows)):
        for i, row in enumerate(items):
            yield name, i, row


def encode(args, jobs):
    with tempfile.TemporaryDirectory() as tmp:
        a = build(Path(tmp), args.lib)
        m = a.tstt_load(bytes(args.model))
        if not m:
            raise RuntimeError("Model load")
        try:
            if a.tstt_set_threads(m, 2) < 0 or a.tstt_set_language(m, b"auto") < 0:
                raise ValueError("Model settings")
            for name, i, (x, onset, text, lang) in jobs:
                z, t, e = extract(a, m, x)
                if not len(z) or not np.all(np.isfinite(z)):
                    raise ValueError("Invalid features")
                np.savez(
                    args.out / f"{name}-{i:04}.npz",
                    features=z,
                    times=t,
                    events=json.dumps(e),
                    ref=text,
                    onset=onset,
                    lang=lang,
                )
                print(name, i, lang, len(z), flush=True)
        finally:
            a.tstt_free(m)


def collapse(ids, times, vocab):
    last = 0
    result = []
    text = ""
    for k, t in zip(ids, times, strict=True):
        if k and k != last:
            text += vocab[k - 1]
            if text.strip():
                result.append((t, text.strip()))
        last = k
    return result


def records(out, group):
    for p in sorted(out.glob(group + "-*.npz")):
        with np.load(p) as data:
            yield (
                torch.from_numpy(data["features"]),
                data["times"].tolist(),
                json.loads(data["events"].item()),
                data["ref"].item(),
                data["onset"].item(),
                data["lang"].item(),
            )


def fit(out, epochs):
    torch.manual_seed(42)
    torch.set_num_threads(2)
    train = list(records(out, "train"))
    vocab = "".join(sorted(set("".join(row[3] for row in train))))
    head = torch.nn.Sequential(
        torch.nn.LayerNorm(1024, elementwise_affine=False),
        torch.nn.Linear(1024, len(vocab) + 1),
    )
    opt = torch.optim.AdamW(head.parameters(), lr=0.003)
    for epoch in range(epochs):
        losses = []
        for batch in torch.randperm(len(train)).split(8):
            xs = [train[i][0] for i in batch]
            targets = [
                torch.tensor([vocab.index(c) + 1 for c in train[i][3]]) for i in batch
            ]
            scores = head(torch.nn.utils.rnn.pad_sequence(xs)).log_softmax(-1)
            loss = F.ctc_loss(
                scores, torch.cat(targets), list(map(len, xs)), list(map(len, targets))
            )
            if not torch.isfinite(loss):
                raise ValueError("Nonfinite loss")
            opt.zero_grad()
            loss.backward()
            torch.nn.utils.clip_grad_norm_(head.parameters(), 1.0)
            opt.step()
            losses.append(loss.item())
        if epoch in (0, epochs - 1):
            print("epoch", epoch + 1, statistics.mean(losses), flush=True)
    path = out / "ctc.tstt"
    ctc_weights.save(
        path, head[1].weight.detach().numpy(), head[1].bias.detach().numpy(), vocab
    )
    return reload(path)


def reload(path):
    w, b, vocab = ctc_weights.load(path)
    head = torch.nn.Sequential(
        torch.nn.LayerNorm(1024, elementwise_affine=False),
        torch.nn.Linear(1024, len(vocab) + 1),
    )
    with torch.no_grad():
        head[1].weight.copy_(torch.from_numpy(w.copy()))
        head[1].bias.copy_(torch.from_numpy(b.copy()))
    return head.eval(), vocab


def metric(ev, ref, onset):
    text = ev[-1][1] if ev else ""
    ms = ev[0][0] - onset if ev else float("inf")
    ok = bool(ev and ref.split()[0].startswith(ev[0][1].split()[0]))
    stable = next(
        (
            t - onset
            for i, (t, _) in enumerate(ev)
            if all(s.split()[0] == ref.split()[0] for _, s in ev[i:])
        ),
        float("inf"),
    )
    return (
        edits(ref, text),
        len(ref),
        ms,
        ok,
        ok and 0 <= ms <= 500,
        not text,
        stable,
        ms < 0,
    )


def passes(stats):
    for lang in ("pl", "en"):
        ref = stats.get((lang, "native"), [])
        candidate = stats.get((lang, "ctc"), [])
        if not ref or len(candidate) != len(ref):
            return False
        for a, b in zip(ref, candidate, strict=True):
            if b[0] > a[0] or b[2] > a[2] or b[3] < a[3] or b[5] or b[6] > a[6] or b[7]:
                return False
    return True


@torch.inference_mode()
def evaluate(out, head, vocab):
    stats = {}
    runtime = []
    for x, times, baseline, ref, onset, lang in records(out, "eval"):
        start = time.perf_counter()
        ids = torch.cat([head(chunk).argmax(-1) for chunk in x.split(8)]).tolist()
        runtime.append(1000 * (time.perf_counter() - start))
        preview = collapse(ids, times, vocab)
        for arm, ev in [("native", baseline), ("ctc", preview)]:
            stats.setdefault((lang, arm), []).append(metric(ev, ref, onset))
    for key, rows in stats.items():
        err, chars, first, correct, hit, empty, stable, early = zip(*rows, strict=True)
        print(
            *key,
            len(rows),
            sum(err),
            sum(chars),
            statistics.median(first),
            sum(correct),
            sum(hit),
            sum(empty),
            statistics.median(stable),
            sum(early),
        )
    print("head_ms_per_clip", statistics.median(runtime))
    return passes(stats)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("lib", "model", "root", "english", "out"):
        parser.add_argument(name, type=Path)
    parser.add_argument("--limit", type=int, default=12)
    parser.add_argument("--epochs", type=int, default=40)
    args = parser.parse_args()
    if min(args.limit, args.epochs) < 1:
        parser.error("Positive counts required")
    args.out.mkdir(mode=0o700)
    encode(args, examples(args))
    return 0 if evaluate(args.out, *fit(args.out, args.epochs)) else 3


if __name__ == "__main__":
    raise SystemExit(main())
