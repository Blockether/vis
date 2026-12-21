"""Local offline TDT control on the long-form audio and context grid."""

import argparse
import hashlib
import json
import os
import re
import time
from pathlib import Path

import soundfile as sf
from longform import windows, write


def timed(result, left):
    words = []
    for token, t, duration in zip(
        result.tokens, result.timestamps, result.durations, strict=True
    ):
        a = left + round(t * 16000)
        b = left + round((t + duration) * 16000)
        if not words or token[:1].isspace():
            words.append([a, b, token])
        else:
            words[-1][1] = b
            words[-1][2] += token
    return words


def decode(rec, audio):
    for start, end, left, right in windows(len(audio)):
        audio.seek(left)
        x = audio.read(right - left, dtype="float32")
        if len(x) != right - left:
            raise EOFError("Short read")
        before = time.monotonic_ns()
        stream = rec.create_stream()
        stream.accept_waveform(16000, x)
        rec.decode_stream(stream)
        result = stream.result
        yield {
            "start": start,
            "end": end,
            "left": left,
            "right": right,
            "words": timed(result, left),
            "raw": result.text,
            "elapsed_ms": (time.monotonic_ns() - before) // 1000000,
        }


def main():
    import sherpa_onnx

    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("root", type=Path)
    p.add_argument("model", type=Path)
    p.add_argument("--threads", type=int, default=2)
    args = p.parse_args()
    os.umask(0o077)
    paths = {
        k: str(args.model / (k + ".int8.onnx"))
        for k in ("encoder", "decoder", "joiner")
    }
    paths["tokens"] = str(args.model / "tokens.txt")
    digest = hashlib.sha256()
    for path in paths.values():
        with open(path, "rb") as f:
            digest.update(hashlib.file_digest(f, "sha256").digest())
    out = args.root / "results" / ("parakeet-" + digest.hexdigest())
    out.mkdir(parents=True, exist_ok=True)
    rec = sherpa_onnx.OfflineRecognizer.from_transducer(
        **paths, model_type="nemo_transducer", feature_dim=128, num_threads=args.threads
    )
    for i, row in enumerate(
        map(json.loads, (args.root / "index.jsonl").read_text().splitlines())
    ):
        if not re.fullmatch("[0-9a-f]{64}", row["id"]):
            raise ValueError("Invalid input ID")
        dest = out / (row["id"] + ".jsonl")
        if dest.exists():
            continue
        with sf.SoundFile(args.root / "pcm" / (row["id"] + ".flac")) as audio:
            if (
                audio.samplerate != 16000
                or audio.channels != 1
                or len(audio) != row["samples"]
            ):
                raise ValueError("Invalid input")
            write(dest, decode(rec, audio), len(audio))
        print("complete", i, row["samples"], flush=True)


if __name__ == "__main__":
    main()
