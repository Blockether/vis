"""Read public test audio and save the GigaAM emissions once for all scoring methods."""

import argparse
import ctypes as c
import hashlib
import io
import json
import tarfile
import time
from pathlib import Path

import numpy as np
import soundfile as sf

RATE = 16000
LIMITS = {"pl_pl": 500, "en_us": 500, "test-clean": 250, "test-other": 250}
MODEL = "461f86b253b2636f970db0e0c5ff5ca2052d1226a478848531b1c08aa830c147"


def digest(path):
    with path.open("rb") as f:
        return hashlib.file_digest(f, "sha256").hexdigest()


def verified(root, name):
    lines = Path(__file__).with_name("confidence.sha256").read_text().splitlines()
    hashes = {filename: sha for sha, filename in map(str.split, lines)}
    path = root / name
    if digest(path) != hashes[name]:
        raise ValueError(f"Unexpected digest for {name}")
    return path


def samples(data):
    pcm, rate = sf.read(io.BytesIO(data), dtype="float32")
    if rate != RATE or pcm.ndim != 1 or not pcm.size or not np.isfinite(pcm).all():
        raise ValueError("Expected finite 16 kHz mono audio")
    return pcm


def selected(ids, count):
    if len(ids) < count:
        raise ValueError(f"Only {len(ids)} recordings for {count} requested")
    return set(sorted(ids, key=lambda x: hashlib.sha256(x.encode()).digest())[:count])


def fleurs(root, corpus, count):
    labels = {}
    for line in verified(root, f"{corpus}.test.tsv").read_text().splitlines():
        group, name, raw, _, _, frames, _ = line.split("\t")
        if int(frames) <= 20 * RATE:
            labels[name] = group, raw, int(frames)
    pending = selected(labels, count)
    with tarfile.open(verified(root, f"{corpus}.test.tar.gz"), "r|gz") as archive:
        for member in archive:
            name = Path(member.name).name
            if name in pending and member.isfile():
                group, text, frames = labels[name]
                pcm = samples(archive.extractfile(member).read())
                if len(pcm) != frames:
                    raise ValueError(name)
                pending.remove(name)
                yield name, group, text, pcm
    if pending:
        raise ValueError(f"Missing {len(pending)} files")


def libri(root, corpus, count):
    path = verified(root, f"{corpus}.tar.gz")
    labels = {}
    with tarfile.open(path, "r|gz") as archive:
        for member in archive:
            if member.isfile() and member.name.endswith(".trans.txt"):
                for line in archive.extractfile(member).read().decode().splitlines():
                    key, text = line.split(" ", 1)
                    if key in labels:
                        raise ValueError(f"Duplicate transcript: {key}")
                    labels[key] = text
    pending = selected(labels, count)
    with tarfile.open(path, "r|gz") as archive:
        for member in archive:
            key = Path(member.name).stem
            if key in pending and member.isfile() and member.name.endswith(".flac"):
                pcm = samples(archive.extractfile(member).read())
                if len(pcm) > 35 * RATE:
                    raise ValueError(f"Long recording: {key}")
                pending.remove(key)
                yield key, key.split("-")[0], labels[key], pcm
    if pending:
        raise ValueError(f"Missing {len(pending)} files")


Emit = c.CFUNCTYPE(
    None, c.c_void_p, c.c_int, c.c_size_t, c.c_size_t, c.c_uint64, c.c_float
)


class Output(c.Structure):
    _fields_ = [
        ("text", c.c_void_p),
        ("cap", c.c_size_t),
        ("context", c.c_void_p),
        ("emit", Emit),
    ]


def load(library, weights, language, threads):
    if digest(weights) != MODEL:
        raise ValueError("Unexpected GigaAM weights")
    lib = c.CDLL(str(library.resolve()))
    ptr, num = c.c_void_p, c.c_int
    lib.tstt_load.argtypes = [c.c_char_p]
    lib.tstt_load.restype = ptr
    lib.tstt_free.argtypes = [ptr]
    lib.tstt_free.restype = None
    lib.tstt_set_threads.argtypes = [ptr, num]
    lib.tstt_set_language.argtypes = [ptr, c.c_char_p]
    lib.tstt_transcribe_auto.argtypes = [ptr, ptr, num, Output, Output]
    model = lib.tstt_load(bytes(weights))
    if not model:
        raise RuntimeError("Cannot load model")
    if (
        lib.tstt_set_threads(model, threads) != threads
        or lib.tstt_set_language(model, language.encode()) != 0
    ):
        lib.tstt_free(model)
        raise ValueError("Invalid thread count or language")
    return lib, model


def decode(lib, model, pcm, scores=True):
    if (
        pcm.ndim != 1
        or pcm.dtype != np.float32
        or not pcm.flags.c_contiguous
        or not pcm.size
    ):
        raise ValueError("Expected contiguous mono float32 samples")
    buf = c.create_string_buffer(16384)
    spans = []

    def emit(_, token, start, end, ms, score):
        spans.append((start, end, score))

    alt = c.create_string_buffer(16384)
    latin = Output(c.addressof(alt), len(alt), None, Emit())
    output = Output(c.addressof(buf), len(buf), None, Emit(emit) if scores else Emit())
    start = time.perf_counter_ns()
    n = lib.tstt_transcribe_auto(model, pcm.ctypes.data, len(pcm), output, latin)
    elapsed = time.perf_counter_ns() - start
    if not 0 <= n < len(buf) - 1:
        raise RuntimeError("Failed or truncated decode")
    raw = buf.value
    pieces = []
    offset = 0
    for a, b, score in spans:
        if a != offset or not a <= b <= n or not 0 <= score <= 1:
            raise ValueError("Invalid emission")
        pieces.append((raw[a:b].decode(), score))
        offset = b
    if n != len(raw) or (scores and offset != n):
        raise ValueError("Incomplete token coverage")
    return raw.decode(), pieces, elapsed


def infer(lib, model, clips):
    for name, group, ref, pcm in clips:
        _, tokens, elapsed = decode(lib, model, pcm)
        yield {
            "name": name,
            "group": group,
            "ref": ref,
            "tokens": tokens,
            "frames": len(pcm),
            "elapsed_ns": elapsed,
        }


def run(root, corpus, library, weights, threads):
    language = "pl" if corpus == "pl_pl" else "en"
    lib, model = load(library, weights, language, threads)
    dest = root / f"{corpus}.jsonl"
    clips = fleurs if corpus in ("pl_pl", "en_us") else libri
    try:
        start = time.monotonic()
        with dest.with_suffix(".part").open("w") as out:
            rows = infer(lib, model, clips(root, corpus, LIMITS[corpus]))
            for i, row in enumerate(rows, 1):
                row["corpus"] = corpus
                print(json.dumps(row, ensure_ascii=False), file=out, flush=True)
                if i == 1 or i % 25 == 0:
                    print(corpus, i, round(time.monotonic() - start, 2), flush=True)
        dest.with_suffix(".part").replace(dest)
    finally:
        lib.tstt_free(model)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path)
    parser.add_argument("library", type=Path)
    parser.add_argument("weights", type=Path)
    parser.add_argument("corpora", nargs="+", choices=LIMITS)
    parser.add_argument("--threads", type=int, default=4)
    args = parser.parse_args()
    for corpus in args.corpora:
        run(args.root, corpus, args.library, args.weights, args.threads)
