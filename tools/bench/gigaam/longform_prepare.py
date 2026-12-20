"""Decode full sessions into a new private lab. Keep no identifying filenames."""

import argparse
import concurrent.futures
import hashlib
import json
import os
import subprocess
import tempfile
from pathlib import Path

import soundfile as sf


def decode(item):
    group, source, dest = item
    with source.open("rb") as f:
        key = hashlib.file_digest(f, "sha256").hexdigest()
    target = dest / (key + ".flac")
    # Disjoint temporary files also handle duplicate inputs across roots.
    with tempfile.NamedTemporaryFile(dir=dest, suffix=".flac", delete=False) as t:
        tmp = Path(t.name)
    subprocess.run(
        [
            "ffmpeg",
            "-v",
            "error",
            "-nostdin",
            "-xerror",
            "-y",
            "-i",
            source,
            "-map",
            "0:a:0",
            "-map_metadata",
            "-1",
            "-ac",
            "1",
            "-ar",
            "16000",
            "-sample_fmt",
            "s16",
            "-compression_level",
            "1",
            tmp,
        ],
        check=True,
    )
    info = sf.info(tmp)
    if (
        info.frames <= 0
        or info.channels != 1
        or info.samplerate != 16000
        or info.subtype != "PCM_16"
    ):
        raise ValueError("Invalid output")
    tmp.replace(target)
    return {"id": key, "group": group, "samples": info.frames}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path)
    parser.add_argument("sources", nargs="+", type=Path)
    parser.add_argument("--workers", type=int, default=2)
    args = parser.parse_args()
    os.umask(0o077)
    if args.root.resolve().is_relative_to(Path(__file__).resolve().parents[3]):
        parser.error("Choose a private root outside the checkout")
    items = []
    for group, folder in enumerate(args.sources):
        paths = sorted(
            p for p in folder.rglob("*") if p.is_file() and p.suffix.lower() == ".m4a"
        )
        if not paths:
            raise ValueError("Empty source")
        items.extend((group, p, args.root / "pcm") for p in paths)
    args.root.mkdir(parents=True)
    (args.root / "pcm").mkdir()
    index = args.root / "index.jsonl"
    seen = set()
    with (
        concurrent.futures.ThreadPoolExecutor(args.workers) as pool,
        index.with_suffix(".tmp").open("x") as f,
    ):
        for row in pool.map(decode, items):
            if row["id"] in seen:
                raise ValueError("Duplicate recording")
            seen.add(row["id"])
            print(json.dumps(row), file=f)
    index.with_suffix(".tmp").rename(index)
    print("recordings", len(seen))


if __name__ == "__main__":
    main()
