"""Depth-reduced native GigaAM with stack-level feature distillation."""

import argparse
import ctypes as c
import re
import statistics
import subprocess
import tempfile
from pathlib import Path

import numpy as np
from distill import HOOK, english_rows, replay, split
from ffn import ENTRY, HEADER, read_directory
from ffn_bench import bind, run
from profile_encoder import SRC

KEEP = ((0, 2, 3, 5, 6), (0, 1, 3, 6, 8, 10, 11), (0, 2, 4, 5))
DEPTH = (7, 12, 6)


def build(tmp, lib):
    src = (SRC / "gigaam.inc").read_text()
    key = "gemm(st, &sk->projT, NULL, by, T, s->hid);"
    if src.count(key) != 1:
        raise ValueError("Check projection boundary")
    (tmp / "gigaam.inc").write_text(
        src.replace(
            key,
            key
            + """
        if (callback) callback(si,Din,Tv,d,by,s->hid);""",
        )
    )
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


def capture(lib, path, rows, teacher):
    data = [[], [], []]

    @HOOK
    def collect(stage, outdim, n, dim, x, y):
        ptr, width = (y, outdim) if teacher else (x, dim)
        data[stage].append(
            np.frombuffer(c.string_at(ptr, 4 * n * width), dtype="<f4").reshape(
                n, width
            )
        )

    model = lib.tstt_load(bytes(path))
    if not model:
        raise ValueError(path)
    hook = c.c_void_p.in_dll(lib, "callback")
    try:
        if lib.tstt_set_language(model, b"auto") < 0:
            raise ValueError("language")
        hook.value = c.cast(collect, c.c_void_p).value
        for pcm, onset, _ in rows:
            run(lib, model, 320, pcm, onset)
        return [np.concatenate(d) for d in data]
    finally:
        hook.value = None
        lib.tstt_free(model)


def fit(x, y, w):
    if len(x) != len(y):
        raise ValueError("Unpaired frames")
    idx = np.linspace(0, len(x) - 1, min(len(x), 1024), dtype=int)
    a = x[idx]
    gram = a @ a.T
    gram.flat[:: len(a) + 1] += max(1e-6, 0.1 * np.trace(gram) / len(a))
    w = w + (a.T @ np.linalg.solve(gram, y[idx] - a @ w.T)).T
    if not np.isfinite(w).all():
        raise ValueError("Bad projection")
    scale = np.maximum(abs(w).max(1) / 127, 1e-12)
    return np.rint(w / scale[:, None]).clip(-127, 127).astype("i1"), scale.astype("<f4")


def write(source, dest, features=None):
    keep = [
        j + int(offset)
        for offset, ids in zip(np.cumsum((0, *DEPTH[:-1])), KEEP, strict=True)
        for j in ids
    ]
    with source.open("rb") as f, dest.open("xb") as out:
        header, entries = read_directory(f)
        tensors = {}
        for e in entries:
            name = e[0].rstrip(b"\0").decode()
            m = re.fullmatch(r"l(\d+)\.(.+)", name)
            if m:
                old = int(m[1])
                if old not in keep:
                    continue
                name = f"l{keep.index(old)}.{m[2]}"
            tensors[name] = e

        def read(name, idx=-4, dtype="u1"):
            e = tensors[name]
            f.seek(e[idx])
            return np.frombuffer(f.read(e[idx + 1]), dtype=dtype)

        cfg = read("giga.cfg", dtype="<u4").copy()
        if tuple(cfg[9:12]) != DEPTH:
            raise ValueError("Unexpected stack depths")
        cfg[9:12] = list(map(len, KEEP))
        updates = {"giga.cfg": (cfg,)}
        for stage, ids in enumerate(KEEP):
            rs = f"s{stage}.rs"
            updates[rs] = (read(rs, dtype="<f4")[[0, *[j + 1 for j in ids]]],)
            name = f"s{stage}.projT.w"
            e = tensors[name]
            if e[1] != 1 or e[7] != e[4]:
                raise ValueError("Expected Q8")
            if features:
                w = (
                    read(name, dtype="i1").reshape(e[3], e[4])
                    * read(name, -2, "<f4")[:, None]
                )
                updates[name] = fit(features[0][stage], features[1][stage], w)
        head = list(HEADER.unpack(header))
        head[2] = len(tensors)
        out.write(HEADER.pack(*head))
        out.seek(HEADER.size + ENTRY.size * len(tensors))
        directory = []
        for name, e in tensors.items():
            fields = list(e)
            fields[0] = name.encode()
            if name.endswith(".rs"):
                fields[3] = len(updates[name][0])
            for i, pos in enumerate((-4, -2)):
                if not e[pos + 1]:
                    continue
                blob = (
                    updates[name][i].tobytes() if name in updates else read(name, pos)
                )
                out.write(bytes(-out.tell() % 64))
                fields[pos], fields[pos + 1] = out.tell(), len(blob)
                out.write(blob)
            directory.append(ENTRY.pack(*fields))
        out.seek(HEADER.size)
        out.writelines(directory)


def passes(ref, results):
    return bool(ref) and all(
        b[0] <= a[0] and (not a[1] or b[1]) and b[4] and 0 <= b[2] <= a[2]
        for a, b in zip(ref, results, strict=True)
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("lib", "model", "manifest", "english"):
        parser.add_argument(name, type=Path)
    args = parser.parse_args()
    rows = split(args.manifest)
    en = english_rows(args.english, len(rows["dev"]))
    with tempfile.TemporaryDirectory() as folder:
        root = Path(folder)
        lib = build(root, args.lib)
        prune = root / "pruned.tstt"
        student = root / "distilled.tstt"
        write(args.model, prune)
        print("bytes", prune.stat().st_size, flush=True)
        y = capture(lib, args.model, rows["train"], True)
        print("frames", [len(v) for v in y], flush=True)
        x = capture(lib, prune, rows["train"], False)
        write(args.model, student, (x, y))
        accepted = True
        for chunk in (320, 160):
            for name, cases in [("pl", rows["dev"]), ("en", en)]:
                ref = None
                for model in (args.model, prune, student):
                    results, _ = replay(lib, model, cases, chunk)
                    if ref is None:
                        ref = results
                    if model == student:
                        accepted &= passes(ref, results)
                    err, ok, first, cost, _ = zip(*results, strict=True)
                    print(
                        chunk,
                        name,
                        model.name,
                        sum(err),
                        sum(ok),
                        sum(
                            a[1] and not b[1] for a, b in zip(ref, results, strict=True)
                        ),
                        statistics.median(first),
                        statistics.median(cost),
                        flush=True,
                    )
    return 0 if accepted else 3


if __name__ == "__main__":
    raise SystemExit(main())
