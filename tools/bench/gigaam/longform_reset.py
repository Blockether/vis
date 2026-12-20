"""Replay a core with identical packets, without stream history or an early flush."""

import argparse
import io
import json
from pathlib import Path

import soundfile as sf
from ffn_bench import bind
from longform import stream


def reset(lib, model, audio, start, end, threads):
    audio.seek(start)
    x = audio.read(end - start + 5120, dtype="float32")
    if len(x) <= end - start:
        raise ValueError("Select an interior core to avoid flushing")
    buf = io.BytesIO()
    sf.write(buf, x, 16000, format="WAV", subtype="FLOAT")
    buf.seek(0)
    with sf.SoundFile(buf) as b:
        if not (b.read(dtype="float32") == x).all():
            raise ValueError("PCM changed")
        b.seek(0)
        rows = stream(lib, model, b, threads)
        try:
            return next(rows)
        finally:
            rows.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("root", "lib", "model", "result"):
        parser.add_argument(name, type=Path)
    parser.add_argument("indices", nargs="+", type=int)
    args = parser.parse_args()
    lines = args.result.read_text().splitlines()
    lib = bind(args.lib)
    model = lib.tstt_load(bytes(args.model))
    if not model:
        raise RuntimeError("Model load")
    try:
        if (
            lib.tstt_set_threads(model, 3) < 0
            or lib.tstt_set_language(model, b"auto") < 0
        ):
            raise RuntimeError("Setup failed")
        with sf.SoundFile(args.root / "pcm" / (args.result.stem + ".flac")) as audio:
            for i in args.indices:
                before = json.loads(lines[i])
                if before["start"] != i * 448000 or before["end"] != (i + 1) * 448000:
                    raise ValueError("Expected a complete core")
                after = reset(lib, model, audio, before["start"], before["end"], 4)
                print(
                    i,
                    *[
                        len("".join(t for _, t in z["events"]).split())
                        for z in [before, after]
                    ],
                    flush=True,
                )
    finally:
        lib.tstt_free(model)


if __name__ == "__main__":
    main()
