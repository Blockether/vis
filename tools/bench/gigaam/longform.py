"""Private, resumable long-form paired inference. No network or pseudo-label promotion."""

import argparse
import ctypes as c
import hashlib
import json
import os
import re
import time
from pathlib import Path

import soundfile as sf
from ffn_bench import bind


def windows(samples, size=28 * 16000, margin=16000):
    if samples <= 0 or size <= 0 or margin < 0:
        raise ValueError("Invalid sample bounds")
    for start in range(0, samples, size):
        end = min(start + size, samples)
        yield start, end, max(0, start - margin), min(samples, end + margin)


def stream(lib, model, audio, threads):
    handle = lib.tstt_stream_new(model, 320, threads)
    if not handle:
        raise RuntimeError("Stream allocation")
    buf = c.create_string_buffer(8192)
    try:
        # Keep a single recognizer across all storage boundaries.
        for start, end, _, _ in windows(len(audio)):
            begin = time.monotonic_ns()
            events = []
            for pos in range(start, end, 5120):
                pcm = audio.read(min(5120, end - pos), dtype="float32")
                if len(pcm) != min(5120, end - pos):
                    raise EOFError("Short read")
                stop = pos + len(pcm)
                n = lib.tstt_stream_feed(
                    handle, pcm.ctypes.data, len(pcm), stop == len(audio), buf, len(buf)
                )
                if not 0 <= n < len(buf) - 1:
                    raise RuntimeError("Stream feed")
                if n:
                    events.append([stop, buf.raw[:n].decode()])
            yield {
                "start": start,
                "end": end,
                "events": events,
                "elapsed_ms": (time.monotonic_ns() - begin) // 1000000,
            }
    finally:
        lib.tstt_stream_free(handle)


def batch(lib, model, audio):
    lib.tstt_transcribe.argtypes = [
        c.c_void_p,
        c.c_void_p,
        c.c_int,
        c.c_void_p,
        c.c_size_t,
    ]
    lib.tstt_transcribe.restype = c.c_int
    buf = c.create_string_buffer(16384)
    for start, end, _, _ in windows(len(audio)):
        x = audio.read(end - start, dtype="float32")
        if len(x) != end - start:
            raise EOFError("Short read")
        begin = time.monotonic_ns()
        n = lib.tstt_transcribe(model, x.ctypes.data, len(x), buf, len(buf))
        if not 0 <= n < len(buf) - 1:
            raise RuntimeError("Batch decode")
        yield {
            "start": start,
            "end": end,
            "events": [[end, buf.raw[:n].decode()]] if n else [],
            "elapsed_ms": (time.monotonic_ns() - begin) // 1000000,
        }


def offline(transcribe, audio, fp16=False):
    for start, end, left, right in windows(len(audio)):
        audio.seek(left)
        x = audio.read(right - left, dtype="float32")
        if len(x) != right - left:
            raise EOFError("Short read")
        begin = time.monotonic_ns()
        result = transcribe(
            x,
            task="transcribe",
            verbose=None,
            temperature=0.0,
            fp16=fp16,
            condition_on_previous_text=False,
            word_timestamps=True,
        )
        words = []
        for segment in result["segments"]:
            for word in segment["words"]:
                lo = left + round(word["start"] * 16000)
                hi = left + round(word["end"] * 16000)
                words.append([lo, hi, word["word"], word["probability"]])
        yield {
            "start": start,
            "end": end,
            "left": left,
            "right": right,
            "words": words,
            "raw": result["text"],
            "elapsed_ms": (time.monotonic_ns() - begin) // 1000000,
        }


def write(dest, rows, samples):
    partial = dest.with_suffix(".partial")
    with partial.open("w") as f:
        cursor = 0
        for row in rows:
            if row["start"] != cursor or row["end"] <= cursor:
                raise ValueError("Gap or overlap")
            cursor = row["end"]
            print(json.dumps(row, ensure_ascii=False), file=f, flush=True)
        if cursor != samples:
            raise ValueError("Missing tail")
    partial.replace(dest)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("root", type=Path)
    parser.add_argument("arm", choices=["native", "batch", "offline", "metal"])
    parser.add_argument("--lib", type=Path)
    parser.add_argument("--model", type=Path, required=True)
    parser.add_argument("--threads", type=int, default=3)
    parser.add_argument("--shards", type=int, default=1)
    parser.add_argument("--shard", type=int, default=0)
    args = parser.parse_args()
    if not 0 <= args.shard < args.shards or args.threads < 1:
        parser.error("Invalid worker")
    os.umask(0o077)
    with args.model.open("rb") as f:
        tag = hashlib.file_digest(f, "sha256").hexdigest()
    if args.arm in ("native", "batch"):
        if not args.lib:
            parser.error("Missing native library")
        lib = bind(args.lib)
        model = lib.tstt_load(bytes(args.model))
        if (
            not model
            or lib.tstt_set_threads(model, args.threads) < 0
            or lib.tstt_set_language(model, b"auto") < 0
        ):
            raise RuntimeError("Native setup")
    elif args.arm == "metal":
        from functools import partial

        import mlx_whisper

        folder = args.model.resolve().parent
        if (
            args.model.name != "weights.safetensors"
            or not (folder / "config.json").is_file()
        ):
            parser.error("Expected local MLX weights and config")
        transcribe = partial(mlx_whisper.transcribe, path_or_hf_repo=str(folder))
    else:
        import torch
        import whisper

        torch.set_num_threads(args.threads)
        transcribe = whisper.load_model(str(args.model), device="cpu").transcribe
    out = args.root / "results" / (args.arm + "-" + tag)
    out.mkdir(parents=True, exist_ok=True)
    try:
        for i, line in enumerate((args.root / "index.jsonl").read_text().splitlines()):
            row = json.loads(line)
            key = row["id"]
            if not re.fullmatch("[0-9a-f]{64}", key):
                raise ValueError("Invalid ID")
            dest = out / (key + ".jsonl")
            if i % args.shards != args.shard or dest.exists():
                continue
            with sf.SoundFile(args.root / "pcm" / (key + ".flac")) as audio:
                if (
                    audio.channels != 1
                    or audio.samplerate != 16000
                    or len(audio) != row["samples"]
                ):
                    raise ValueError("Invalid PCM")
                if args.arm == "native":
                    rows = stream(lib, model, audio, args.threads)
                elif args.arm == "batch":
                    rows = batch(lib, model, audio)
                else:
                    rows = offline(transcribe, audio, args.arm == "metal")
                write(dest, rows, len(audio))
                print("complete", i, len(audio), flush=True)
    finally:
        if args.arm in ("native", "batch"):
            lib.tstt_free(model)


if __name__ == "__main__":
    main()
