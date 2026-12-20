"""Integration check on a private continuous stream with a known missing turn."""

import argparse
import json
from itertools import islice
from pathlib import Path

import soundfile as sf
from ffn_bench import bind
from gap_report import tokens
from longform import stream


def word_count(events):
    return len(tokens("".join(t for _, t in events)))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("library", "model", "root"):
        parser.add_argument(name, type=Path)
    parser.add_argument("--index", type=int, default=0)
    args = parser.parse_args()
    row = json.loads((args.root / "index.jsonl").read_text().splitlines()[args.index])
    lib = bind(args.library)
    model = lib.tstt_load(bytes(args.model))
    if not model:
        raise RuntimeError("Model load")
    try:
        if (
            lib.tstt_set_threads(model, 3) < 0
            or lib.tstt_set_language(model, b"auto") < 0
        ):
            raise RuntimeError("Invalid AUTO configuration")
        with sf.SoundFile(args.root / "pcm" / (row["id"] + ".flac")) as audio:
            rows = list(islice(stream(lib, model, audio, 4), 2))
        if len(rows) != 2 or rows[-1]["end"] >= row["samples"]:
            raise ValueError("Need more than 56 seconds of input")
        counts = [word_count(r["events"]) for r in rows]
        print("word counts", counts, flush=True)
        if not all(counts):
            raise AssertionError("Missing speech in continuous stream")
    finally:
        lib.tstt_free(model)


if __name__ == "__main__":
    main()
