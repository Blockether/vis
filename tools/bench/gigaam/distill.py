"""Fit narrow Q8 FFNs to native teacher activations. See distill.md."""

import argparse
import ctypes as c
import json
import statistics
import subprocess
import tempfile
from pathlib import Path

import numpy as np
from ffn import ENTRY, HEADER, read_directory
from ffn_bench import bind, clips, run
from lab import edits, words
from profile_encoder import SRC

HOOK = c.CFUNCTYPE(None, c.c_int, c.c_int, c.c_int, c.c_int, c.c_void_p, c.c_void_p)


def instrument(tmp, lib):
    # Capture teacher hidden rows and residual contributions at the same time.
    text = (SRC / "gigaam.inc").read_text()
    for branch in (1, 2):
        line = f"giga_ffn(st, &l->f{branch}i, &l->f{branch}o, h, T, d, l->hid, s->hid, s->y);"
        if text.count(line) != 1:
            raise ValueError("Check FFN hook")
        text = text.replace(
            line,
            line
            + f"\n if (callback && si==2) callback(li,{branch},Tv,l->hid,s->hid,s->y);",
        )
    (tmp / "gigaam.inc").write_text(text)
    (tmp / "model.c").write_text(
        "void (*callback)(int,int,int,int,float*,float*);\n"
        + (SRC / "model.c").read_text()
    )
    out = tmp / "probe.dylib"
    subprocess.run(
        [
            "clang",
            "-dynamiclib",
            "-O3",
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
            out,
        ],
        check=True,
    )
    return bind(out)


def replay(lib, path, rows, chunk=320, capture=False):
    data = {}

    def collect(layer, b, frames, hid, x, y):
        def read(p, width):
            return np.frombuffer(
                c.string_at(p, 4 * frames * width), dtype="<f4"
            ).reshape(frames, width)

        data.setdefault(f"l{layer}.{b}", []).append((read(x, hid), read(y, 1024)))

    hook = HOOK(collect)
    pointer = c.c_void_p.in_dll(lib, "callback")
    model = lib.tstt_load(bytes(path))
    if not model:
        raise ValueError(path)
    try:
        if capture:
            pointer.value = c.cast(hook, c.c_void_p).value
        if (
            lib.tstt_set_threads(model, 4) < 0
            or lib.tstt_set_language(model, b"auto") < 0
        ):
            raise ValueError("Invalid settings")
        results = []
        for pcm, onset, ref in rows:
            events, first, cost = run(lib, model, chunk, pcm, onset)
            hyp = words("".join(t for _, t in events))
            results.append(
                (
                    edits(ref, hyp),
                    hyp[:1] == ref[:1],
                    first if first is not None else float("inf"),
                    cost,
                    hyp,
                )
            )
        return results, data
    finally:
        pointer.value = None
        lib.tstt_free(model)


def split(manifest):
    rows = {"train": [], "dev": []}
    groups = {}
    for info, audio in zip(
        (
            json.loads(s)
            for s in manifest.read_text().splitlines()
            if json.loads(s)["split"] in rows
        ),
        clips(manifest),
        strict=True,
    ):
        key = info["split"]
        if groups.setdefault(info["group"], key) != key:
            raise ValueError("Overlapping split")
        rows[key].append(audio)
    if not all(rows.values()):
        raise ValueError("Empty split")
    return rows


def fit(x, y, w, b, width, distill):
    # Approximate energy of each channel's contribution to the residual.
    score = (x * x).sum(0) * (w * w).sum(0)
    keep = np.sort(np.argsort(score)[-width:])
    a = x[:, keep]
    base = w[:, keep].copy()
    if distill:
        # Dual ridge regression toward the surviving output columns.
        gram = a @ a.T
        gram.flat[:: len(a) + 1] += max(1e-6, 0.05 * np.trace(gram) / len(a))
        target = y - b - a @ base.T
        base += (a.T @ np.linalg.solve(gram, target)).T
    if not np.isfinite(base).all():
        raise ValueError("Nonfinite student")
    scale = np.maximum(abs(base).max(1) / 127, 1e-12)
    return keep, np.rint(base / scale[:, None]).clip(-127, 127).astype("i1"), scale


def shrink(source, dest, data, distill):
    with source.open("rb") as f, dest.open("xb") as out:
        header, entries = read_directory(f)
        tensors = {e[0].rstrip(b"\0").decode(): e for e in entries}

        def fetch(name, dtype, slot=-4):
            e = tensors[name]
            f.seek(e[slot])
            return np.frombuffer(f.read(e[slot + 1]), dtype=dtype)

        cfg = fetch("giga.cfg", "<u4").copy()
        if list(cfg[6:12]) != [1024, 1280, 1024, 7, 12, 6] or cfg[23] != 4:
            raise ValueError("Unexpected GigaAM dimensions")
        cfg[23] = 3
        updates = {"giga.cfg": (cfg, None)}
        for layer in range(19, 25):
            for branch in (1, 2):
                prefix = f"l{layer}.{branch}"
                inp = prefix + ".in.w"
                output = prefix + ".out.w"
                if any(
                    tensors[k][1] != 1 or tensors[k][7] != tensors[k][4]
                    for k in (inp, output)
                ):
                    raise ValueError("Need per-channel Q8")
                x, y = (
                    np.concatenate(rows) for rows in zip(*data[prefix], strict=True)
                )
                idx = np.linspace(0, len(x) - 1, min(512, len(x)), dtype=int)
                w = (
                    fetch(output, "i1").reshape(1024, 4096)
                    * fetch(output, "<f4", -2)[:, None]
                )
                keep, q, s = fit(
                    x[idx], y[idx], w, fetch(prefix + ".out.b", "<f4"), 3072, distill
                )
                updates[inp] = (
                    fetch(inp, "i1").reshape(4096, 1024)[keep],
                    fetch(inp, "<f4", -2)[keep],
                )
                updates[prefix + ".in.b"] = (fetch(prefix + ".in.b", "<f4")[keep], None)
                updates[output] = (q, s)
        directory = []
        out.seek(HEADER.size + ENTRY.size * len(entries))
        for name, e in tensors.items():
            fields = list(e)
            if name in updates and name != "giga.cfg":
                arr = updates[name][0]
                fields[3 : 3 + arr.ndim] = arr.shape
                if arr.ndim == 2:
                    fields[7] = arr.shape[1]
            for i, pos in enumerate((-4, -2)):
                if not e[pos + 1]:
                    continue
                if name in updates:
                    blob = updates[name][i].tobytes()
                else:
                    blob = fetch(name, "u1", pos)
                out.write(bytes(-out.tell() % 64))
                fields[pos], fields[pos + 1] = out.tell(), len(blob)
                out.write(blob)
            directory.append(ENTRY.pack(*fields))
        out.seek(0)
        out.write(header)
        out.writelines(directory)


def english_rows(path, limit):
    from io import BytesIO

    import pyarrow.parquet as pq
    import soundfile as sf

    rows = []
    for record in pq.read_table(path).to_pylist():
        pcm, sr = sf.read(BytesIO(record["audio"]["bytes"]), dtype="float32")
        if sr != 16000 or pcm.ndim != 1:
            raise ValueError("Expected 16 kHz mono")
        if len(pcm) < 100000:
            rows.append((pcm, 0, words(record["text"].replace("'", ""))))
        if len(rows) == limit:
            return rows
    raise ValueError("Not enough English clips")


def bench(lib, model, dev, english=False):
    for ms in (320, 160):
        rows, _ = replay(lib, model, dev, ms)
        err, ok, first, cost, _ = zip(*rows, strict=True)
        print(
            "en" if english else "pl",
            model.name,
            model.stat().st_size,
            ms,
            sum(err),
            sum(ok),
            statistics.median(first),
            statistics.median(cost),
            flush=True,
        )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("lib", "model", "manifest"):
        parser.add_argument(name, type=Path)
    parser.add_argument("--english", type=Path)
    args = parser.parse_args()
    rows = split(args.manifest)
    samples = english_rows(args.english, len(rows["dev"])) if args.english else []
    with tempfile.TemporaryDirectory() as path:
        root = Path(path)
        engine = instrument(root, args.lib)
        _, teacher = replay(engine, args.model, rows["train"], capture=True)
        print(
            len(rows["train"]),
            len(rows["dev"]),
            sum(len(x[2]) for x in rows["dev"]),
            flush=True,
        )
        bench(engine, args.model, rows["dev"])
        if samples:
            print("English words", sum(len(r[2]) for r in samples))
            bench(engine, args.model, samples, True)
        for flag in (False, True):
            student = root / ("distilled.tstt" if flag else "pruned.tstt")
            shrink(args.model, student, teacher, flag)
            bench(engine, student, rows["dev"])
            if samples:
                bench(engine, student, samples, True)
            student.unlink()


if __name__ == "__main__":
    main()
