"""Build the private PL/EN pilot index. No network access or archive extraction."""

import argparse
import hashlib
import io
import json
import os
import re
import tarfile
import tempfile
from collections import Counter
from pathlib import Path

import numpy as np
import pyarrow.parquet as pq
import soundfile as sf

HASHES = {
    "pl_pl": "f14102f21a1be72af158f5cd1165ebf5fc750e0bbb0e01844e35b21b2571832b",
    "en_us": "2658fda72f199e12676ecac9415094667a4e14e149b146e568ea00b2a2f0954c",
}
DIGESTS = {
    "pl_pl": "c4d7be870be2d252184fc7a415117064a386e39a04e7eb5bfefb0e70c4a1607c",
    "en_us": "9d57ee7e91e9d4c92edb39f6bbea668ef8dc2a3ff96eb510d5580b2ad05d17ec",
}
LIBRI = "4e69a06fa5edc90921e5e7e39a7084881f8b3ed9c805c574f4f39c6fde27c603"


def verify(path, expected):
    with path.open("rb") as f:
        if hashlib.file_digest(f, "sha256").hexdigest() != expected:
            raise ValueError(f"Unexpected file digest: {path.name}")


def record(audio, source, language, path, member, group, text, onset=None):
    x, sr = sf.read(audio, dtype="float32")
    if (
        sr != 16000
        or x.ndim != 1
        or not len(x)
        or not np.isfinite(x).all()
        or not x.any()
    ):
        raise ValueError(f"Invalid mono 16 kHz audio in {path} {member}")
    if onset is not None and not 0 <= onset * 16 < len(x):
        raise ValueError("Bad onset")
    pcm = np.clip(np.rint(x * 32768), -32768, 32767).astype("<i2")
    return {
        "source": source,
        "language": language,
        "audio": path,
        "member": member,
        "group": f"{source}/{group}",
        "text": text.strip(),
        "onset_ms": onset,
        "samples": len(x),
        "sha256": hashlib.sha256(pcm).hexdigest(),
        "split": "train" if source == "fleurs" else "dev",
        "label": "approximate" if source == "vis" else "reference",
    }


def fleurs(root):
    for lang, digest in HASHES.items():
        path = f"lid/{lang}.tar.gz"
        table = root / f"lid/{lang}.tsv"
        verify(root / path, digest)
        verify(table, DIGESTS[lang])
        labels = {}
        for line in table.read_text().splitlines():
            _, name, _, text, _, frames, _ = line.split("\t")
            if name in labels:
                raise ValueError("Duplicate WAV label")
            labels[name] = text, int(frames)
        with tarfile.open(root / path, "r|gz") as archive:
            for item in archive:
                if item.isfile() and item.name.endswith(".wav"):
                    text, frames = labels.pop(Path(item.name).name)
                    row = record(
                        io.BytesIO(archive.extractfile(item).read()),
                        "fleurs",
                        lang[:2],
                        path,
                        item.name,
                        lang,
                        text,
                    )
                    if row["samples"] != frames:
                        raise ValueError("FLEURS frame count mismatch")
                    yield row
        if labels:
            raise ValueError("Missing WAV")


def controls(root):
    path = "nemo-probe/en.parquet"
    verify(root / path, LIBRI)
    for r in pq.read_table(root / path).to_pylist():
        yield record(
            io.BytesIO(r["audio"]["bytes"]),
            "librispeech",
            "en",
            path,
            r["id"],
            r["speaker_id"],
            r["text"],
        )
    folder = (root / "audio").resolve()
    for line in (root / "clips.jsonl").read_text().splitlines():
        r = json.loads(line)
        if r["split"] == "test":
            continue
        if r["split"] not in ("train", "dev") or not r.get("group"):
            raise ValueError("Invalid Vis group")
        path = (root / r["audio"]).resolve()
        if path.parent != folder or path.suffix != ".wav":
            raise ValueError("Expected reviewed Vis WAV")
        yield record(
            path,
            "vis",
            "pl",
            str(path.relative_to(root)),
            None,
            r["group"],
            r["text"],
            r["onset_ms"],
        )


def validate(rows):
    seen = {}
    for r in rows:
        words = tuple(re.findall(r"\w+", r["text"].casefold()))
        if not words:
            raise ValueError("Empty reference")
        for key in [("pcm", r["sha256"]), ("text", words), ("group", r["group"])]:
            if seen.setdefault(key, r["split"]) != r["split"]:
                raise ValueError(f"Cross-split {key[0]} collision")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--root", type=Path, default=Path.home() / ".cache/vis-giga-lab"
    )
    root = parser.parse_args().root.resolve()
    rows = [*fleurs(root), *controls(root)]
    validate(rows)
    out = root / "corpus.jsonl"
    with tempfile.NamedTemporaryFile(mode="w", dir=root, delete=False) as f:
        for row in rows:
            f.write(json.dumps(row, sort_keys=True, ensure_ascii=False) + "\n")
    os.replace(f.name, out)
    print("source language split clips seconds")
    for key in Counter((r["source"], r["language"], r["split"]) for r in rows):
        items = [
            r["samples"]
            for r in rows
            if (r["source"], r["language"], r["split"]) == key
        ]
        print(*key, len(items), round(sum(items) / 16000, 2))
    print("sha256", hashlib.sha256(out.read_bytes()).hexdigest())


if __name__ == "__main__":
    main()
