"""Local streaming RNN-T experiment. Keep recordings and weights outside Git."""

import argparse
import hashlib
import importlib.util
import json
import random
import re
import shutil
import statistics
import sys
import urllib.request
import wave
from pathlib import Path

import numpy as np
import sentencepiece as spm
import torch
from safetensors.torch import load_file, save_file

REV = "c21483b5e185ff32f6fb2e2c801f92f4e7fbfee8"
ARMS = {"control": (0.0, 0.0), "fastemit": (0.05, 0.0), "delay": (0.0, 0.01)}


def verify(base, download=False):
    for line in Path(__file__).with_name("SHA256SUMS").read_text().splitlines():
        digest, name = line.split()
        path = base / name
        if download and not path.exists():
            base.mkdir(parents=True, exist_ok=True)
            url = f"https://huggingface.co/ai-sage/GigaAM-Multilingual-v2/resolve/{REV}/{name}"
            temp = path.with_suffix(".part")
            with (
                urllib.request.urlopen(url, timeout=120) as src,
                temp.open("wb") as out,
            ):
                shutil.copyfileobj(src, out)
        else:
            temp = path
        with temp.open("rb") as f:
            if hashlib.file_digest(f, "sha256").hexdigest() != digest:
                raise ValueError(f"Bad checkpoint file: {name}")
        if temp != path:
            temp.replace(path)


def load(base):
    verify(base)
    spec = importlib.util.spec_from_file_location(
        "vis_giga", base / "modeling_gigaam.py"
    )
    mod = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = mod
    spec.loader.exec_module(mod)
    cfg = mod.GigaAMConfig(**json.loads((base / "config.json").read_text()))
    cfg._name_or_path = str(base.resolve())
    cfg.local_files_only = True
    model = mod.GigaAMModel(cfg)
    model.load_state_dict(load_file(base / "model.safetensors"), strict=True)
    return model.model.eval().requires_grad_(False), spm.SentencePieceProcessor(
        model_file=str(base / "e2e_tokenizer.model")
    )


def words(t):
    return re.findall(r"\w+", t.casefold())


def dataset(path):
    sets = {"train": [], "dev": [], "test": []}
    seen = {}
    for line in path.read_text().splitlines():
        row = json.loads(line)
        s = row["split"]
        with wave.open(str(path.parent / row["audio"])) as w:
            if (w.getframerate(), w.getnchannels(), w.getsampwidth()) != (16000, 1, 2):
                raise ValueError("Expected 16 kHz mono PCM16")
            pcm = w.readframes(w.getnframes())
        if (
            not words(row["text"])
            or not row["group"]
            or not 0 <= row["onset_ms"] < len(pcm) / 32
        ):
            raise ValueError("Invalid annotation")
        for key in [
            ("group", row["group"]),
            ("audio", hashlib.sha256(pcm).hexdigest()),
            ("words", tuple(words(row["text"]))),
        ]:
            if seen.setdefault(key, s) != s:
                raise ValueError("Cross-split duplicate")
        sets[s].append(
            (torch.tensor(np.frombuffer(pcm, "<i2"), dtype=torch.float32) / 32768, row)
        )
    if not all(sets.values()):
        raise ValueError("Empty split")
    return sets


def loss(blank, label, fast=0.0, delay=0.0):
    # Log-space RNN-T forward sum. The last transition must be blank.
    T, U = label.shape
    if blank.shape != (T, U + 1) or not T:
        raise ValueError("Invalid lattice")
    label = label + fast * (label - label.detach())
    label = label + delay * (T / 2 - torch.arange(T, device=label.device))[:, None]
    prefix = torch.cat([blank.new_zeros(1, U + 1), blank.cumsum(0)], 0)
    reach = prefix[:-1, 0]
    for u in range(U):
        p = prefix[:-1, u + 1]
        reach = p + torch.logcumsumexp(reach + label[:, u] - p, 0)
    return -(reach[-1] + blank[-1, -1])


def encode(model, x, ms):
    y, n = model(x[None], torch.tensor([len(x)]), "pl", future_context_ms=ms)
    return y.transpose(1, 2)[:, : int(n.item())]


def objective(head, enc, ids, arm):
    labels = torch.tensor(ids, dtype=torch.long)
    start, state = head.decoder.predict(None, None)
    rest, _ = head.decoder.predict(labels[None], state)
    probs = head.joint.joint(enc, torch.cat([start, rest], 1))[0]
    selected = probs[:, :-1].gather(-1, labels[None, :, None].expand(len(probs), -1, 1))
    return loss(probs[:, :, -1], selected[:, :, 0], *ARMS[arm]) / len(ids)


def greedy(head, enc, tok, ms, samples):
    pred, state = head.decoder.predict(None, None)
    ids = []
    events = []
    for i, frame in enumerate(enc[0]):
        for _ in range(3):
            k = int(head.joint.joint(frame[None, None], pred).argmax())
            if k == len(tok):
                break
            ids.append(k)
            text = words(tok.decode(ids))
            if text:
                events.append(
                    (min(samples / 16, ((i * 40) // ms + 1) * ms + 10), text[0])
                )
            pred, state = head.decoder.predict(torch.tensor([[k]]), state)
    return words(tok.decode(ids)), events


def edits(a, b):
    prev = list(range(len(b) + 1))
    for i, x in enumerate(a, 1):
        curr = [i]
        for j, y in enumerate(b, 1):
            curr.append(min(prev[j] + 1, curr[-1] + 1, prev[j - 1] + int(x != y)))
        prev = curr
    return prev[-1]


@torch.no_grad()
def evaluate(model, tok, rows, shifts):
    results = []
    for ms in (160, 320):
        for index, (x, row) in enumerate(rows):
            ref = words(row["text"])
            for shift in shifts:
                data = torch.nn.functional.pad(x, (shift * 16, 0))
                hyp, events = greedy(
                    model.heads.e2e, encode(model, data, ms), tok, ms, len(data)
                )
                onset = row["onset_ms"] + shift
                first = stable = None
                if events:
                    first = events[0][0] - onset
                    stable = next(
                        t - onset
                        for i, (t, _) in enumerate(events)
                        if all(w == events[-1][1] for _, w in events[i:])
                    )
                results.append(
                    {
                        "clip": index,
                        "chunk_ms": ms,
                        "shift_ms": shift,
                        "first_ms": first,
                        "stable_ms": stable,
                        "correct": hyp[:1] == ref[:1],
                        "prefix": bool(events and ref[0].startswith(events[0][1])),
                        "errors": edits(ref, hyp),
                        "reference_words": len(ref),
                        "early": first is not None and first < 0,
                    }
                )
    return results


def summary(rows):
    for ms in (160, 320):
        a = [r for r in rows if r["chunk_ms"] == ms]

        def median(key, cases=a):
            values = [r[key] if r[key] is not None else float("inf") for r in cases]
            return statistics.median(values)

        print(
            ms,
            len(a),
            median("first_ms"),
            median("stable_ms"),
            sum(r["correct"] for r in a),
            sum(r["prefix"] for r in a),
            sum(r["errors"] for r in a),
            sum(r["reference_words"] for r in a),
            flush=True,
        )


def tune(model, tok, rows, params, arm, epochs):
    opt = torch.optim.AdamW(params.values(), lr=1e-5, weight_decay=0)
    rng = random.Random(42)
    history = []
    for epoch in range(epochs):
        order = list(range(len(rows)))
        rng.shuffle(order)
        for i in order:
            x, row = rows[i]
            ids = tok.encode(row["text"])
            if not ids or tok.unk_id() in ids:
                raise ValueError(f"Unknown training label in row {i}")
            x = torch.nn.functional.pad(x, (rng.randrange(320) * 16, 0))
            opt.zero_grad(set_to_none=True)
            enc = encode(model, x, 160 if (epoch + i) % 2 == 0 else 320)
            cost = objective(model.heads.e2e, enc, ids, arm)
            cost.backward()
            norm = torch.nn.utils.clip_grad_norm_(
                list(params.values()), 1.0, error_if_nonfinite=True
            )
            opt.step()
            history.append([float(cost.detach()), float(norm)])
        print(arm, epoch + 1, history[-1], flush=True)
    return history


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("command", choices=["fetch", "pilot", "test"])
    parser.add_argument(
        "--root", type=Path, default=Path.home() / ".cache/vis-giga-lab"
    )
    parser.add_argument("--run", default="pilot")
    parser.add_argument("--epochs", type=int, default=1)
    parser.add_argument("--shifts", type=int, nargs="+", default=[0, 80, 160, 240])
    parser.add_argument("--arm", choices=list(ARMS))
    args = parser.parse_args()
    if (
        args.epochs < 1
        or min(args.shifts) < 0
        or len(set(args.shifts)) != len(args.shifts)
    ):
        parser.error("Use positive epochs and unique nonnegative shifts")
    if not re.fullmatch(r"[a-zA-Z0-9_-]+", args.run):
        parser.error("Invalid run name")
    base = args.root / "base"
    if args.command == "fetch":
        verify(base, True)
        return
    torch.manual_seed(42)
    torch.set_num_threads(4)
    manifest = args.root / "clips.jsonl"
    sets = dataset(manifest)
    digest = hashlib.sha256(manifest.read_bytes())
    for rows in sets.values():
        for x, _ in rows:
            digest.update(hashlib.sha256(x.numpy().tobytes()).digest())
    config = json.dumps(
        {
            "revision": REV,
            "arms": ARMS,
            "seed": 42,
            "epochs": args.epochs,
            "shifts": args.shifts,
            "data": digest.hexdigest(),
            "script": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
        }
    )
    model, tok = load(base)
    params = {
        k: p
        for k, p in model.named_parameters()
        if k.startswith(
            (
                "encoder.encoder.encoders.2.layers.5.conv_module.out_proj.",
                "heads.e2e.joint.enc.",
            )
        )
    }
    if len(params) != 4:
        raise RuntimeError(list(params))
    initial = {k: p.detach().clone() for k, p in params.items()}
    for p in params.values():
        p.requires_grad_(True)
    out = args.root / args.run
    print(
        {k: len(v) for k, v in sets.items()},
        sum(p.numel() for p in params.values()),
        flush=True,
    )
    if args.command == "pilot":
        out.mkdir()
        (out / "config.json").write_text(config)
        arms = ["base", *ARMS]
    else:
        if not args.arm:
            parser.error("--arm required for test")
        if (out / "config.json").read_text() != config:
            parser.error("Pilot settings, code or data changed")
        out = out / "test"
        out.mkdir()
        arms = ["base", args.arm]
    for arm in arms:
        with torch.no_grad():
            for k, p in params.items():
                p.copy_(initial[k])
        if arm != "base":
            if args.command == "pilot":
                hist = tune(model, tok, sets["train"], params, arm, args.epochs)
                (out / f"{arm}.loss.json").write_text(json.dumps(hist))
                save_file(
                    {k: p.detach().contiguous() for k, p in params.items()},
                    out / f"{arm}.safetensors",
                )
            else:
                weights = load_file(out.parent / f"{arm}.safetensors")
                if weights.keys() != params.keys():
                    raise ValueError("Unexpected checkpoint keys")
                with torch.no_grad():
                    for k, p in params.items():
                        p.copy_(weights[k])
        results = evaluate(
            model, tok, sets["dev" if args.command == "pilot" else "test"], args.shifts
        )
        print(arm)
        summary(results)
        (out / f"{arm}.json").write_text(json.dumps(results, indent=2))


if __name__ == "__main__":
    main()
