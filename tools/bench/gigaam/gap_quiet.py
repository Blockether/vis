"""Count text deliveries after sustained low-level audio in paired stream logs."""

import argparse
import json
import re
from bisect import bisect_left, bisect_right
from collections import Counter
from pathlib import Path

import numpy as np
import soundfile as sf
from gap_report import read, tokens

RATE = 16000
HISTORY = 4 * RATE
BLOCK = RATE // 10
POWER_LIMIT = 10 ** (-50 / 10)


def audit(audio, rows):
    if audio.samplerate != RATE or audio.channels != 1:
        raise ValueError("Expected 16 kHz mono audio")
    cursor = 0
    deliveries = {}
    stamps = []
    for base, candidate, whisper, parakeet in zip(*rows, strict=True):
        end = base["end"]
        if end <= cursor or any(
            row["start"] != cursor or row["end"] != end
            for row in (base, candidate, whisper, parakeet)
        ):
            raise ValueError("Unpaired sample ranges")
        for arm, row in (("base", base), ("candidate", candidate)):
            previous = cursor
            for stop, text in row["events"]:
                if not previous < stop <= end:
                    raise ValueError("Invalid delivery time")
                previous = stop
                if stop >= HISTORY and tokens(text):
                    deliveries.setdefault(stop, []).append(arm)
        # Include the draft margins. A word in either reading vetoes the probe.
        for draft in (whisper, parakeet):
            stamps.extend(
                (lo + hi) // 2 for lo, hi, text, *_ in draft["words"] if tokens(text)
            )
        cursor = end
    if cursor != len(audio):
        raise ValueError("Missing or extra audio")
    stamps.sort()
    counts = Counter(base=0, candidate=0)
    for stop, arms in deliveries.items():
        start = stop - HISTORY
        if bisect_left(stamps, start) != bisect_right(stamps, stop + RATE):
            continue
        audio.seek(start)
        samples = audio.read(HISTORY)
        if len(samples) != HISTORY or not np.isfinite(samples).all():
            raise ValueError("Invalid audio")
        if np.all(np.mean(samples.reshape(-1, BLOCK) ** 2, axis=1) < POWER_LIMIT):
            counts.update(arms)
    return counts


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path, help="Directory with index.jsonl and pcm/")
    parser.add_argument(
        "dirs", type=Path, nargs=4, help="Base, candidate, Whisper, Parakeet"
    )
    parser.add_argument(
        "--skip",
        type=int,
        default=0,
        help="Exclude the first N recordings used for tuning",
    )
    args = parser.parse_args()
    entries = (args.root / "index.jsonl").read_text().splitlines()
    if not 0 <= args.skip < len(entries):
        parser.error("Expected at least one recording")
    total = Counter()
    seen = set()
    for i, line in enumerate(entries):
        record = json.loads(line)
        key = record["id"]
        if not re.fullmatch("[0-9a-f]{64}", key) or key in seen:
            raise ValueError("Invalid or duplicate recording")
        seen.add(key)
        if i < args.skip:
            continue
        rows = [read(d / (key + ".jsonl"), False)[0] for d in args.dirs]
        with sf.SoundFile(args.root / "pcm" / (key + ".flac")) as audio:
            if len(audio) != record["samples"]:
                raise ValueError("Sample count mismatch")
            counts = audit(audio, rows)
        total.update(counts)
        total["recordings"] += 1
        total["worse_recordings"] += counts["candidate"] > counts["base"]
    print(json.dumps(total, sort_keys=True))
    return 3 if total["worse_recordings"] else 0


if __name__ == "__main__":
    raise SystemExit(main())
