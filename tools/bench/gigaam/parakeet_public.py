"""Offline screen on the same short clips for two TSTT builds and Parakeet."""

import argparse
import ctypes as c
import statistics
import time
from pathlib import Path

from compare_stream import corpus
from compare_stream import words as control_words
from ffn_bench import bind
from lab import words
from poly import align, batch, clips


def score(ref, hyp):
    if not ref:
        raise ValueError("Missing reference")
    return (*align(ref, hyp), ref[:1] == hyp[:1], ref[-1:] == hyp[-1:], not hyp)


def groups(root, count, controls):
    for group, langs in [
        ("lid", ["pl_pl", "en_us"]),
        ("poly", ["de_de", "fr_fr", "es_419", "ru_ru"]),
    ]:
        for lang in langs:
            yield lang, list(clips(root / group, lang, count))
    if controls:
        rows = corpus(root / "clips.jsonl", root / "nemo-probe/en.parquet")
        for lang in ("pl", "en"):
            yield (
                "control-" + lang,
                [(x, ref) for x, _, ref, key in rows if key == lang],
            )


def main():
    import sherpa_onnx

    p = argparse.ArgumentParser(description=__doc__)
    for name in ("root", "model", "base", "candidate", "parakeet"):
        p.add_argument(name, type=Path)
    p.add_argument("--count", type=int, default=3)
    p.add_argument("--controls", action="store_true")
    args = p.parse_args()
    if args.count < 1:
        p.error("Expected positive clip count")
    q = args.parakeet
    rec = sherpa_onnx.OfflineRecognizer.from_transducer(
        encoder=str(q / "encoder.int8.onnx"),
        decoder=str(q / "decoder.int8.onnx"),
        joiner=str(q / "joiner.int8.onnx"),
        tokens=str(q / "tokens.txt"),
        num_threads=4,
        feature_dim=128,
        model_type="nemo_transducer",
    )
    models = []
    try:
        for path in (args.base, args.candidate):
            lib = bind(path)
            lib.tstt_transcribe.argtypes = [
                c.c_void_p,
                c.c_void_p,
                c.c_int,
                c.c_void_p,
                c.c_size_t,
            ]
            lib.tstt_transcribe.restype = c.c_int
            m = lib.tstt_load(bytes(args.model))
            if not m:
                raise RuntimeError("Bad model")
            models.append((lib, m))
            if lib.tstt_set_threads(m, 4) < 0 or lib.tstt_set_language(m, b"auto") < 0:
                raise RuntimeError("Bad settings")
        for group, rows in groups(args.root, args.count, args.controls):
            scores = [[], [], []]
            changed = 0
            for x, ref in rows:
                outputs = []
                for lib, m in models:
                    events, _, elapsed = batch(lib, m, x)
                    outputs.append((events[0][1], elapsed))
                changed += outputs[0][0] != outputs[1][0]
                start = time.perf_counter_ns()
                stream = rec.create_stream()
                stream.accept_waveform(16000, x)
                rec.decode_stream(stream)
                outputs.append(
                    (stream.result.text, (time.perf_counter_ns() - start) / 1e6)
                )
                for arm, (text, ms) in zip(scores, outputs, strict=True):
                    arm.append(
                        (
                            *score(
                                ref,
                                control_words(text)
                                if group.startswith("control-")
                                else words(text),
                            ),
                            ms,
                            ms * 16 / len(x),
                        )
                    )
            print(
                group,
                len(rows),
                sum(len(ref) for _, ref in rows),
                "changed",
                changed,
                flush=True,
            )
            for name, arm in zip(
                ("base", "candidate", "parakeet"), scores, strict=True
            ):
                *metrics, times, rtfs = zip(*arm, strict=True)
                print(
                    name,
                    *map(sum, metrics),
                    round(statistics.median(times), 2),
                    round(statistics.median(rtfs), 3),
                    flush=True,
                )
    finally:
        for lib, m in models:
            lib.tstt_free(m)


if __name__ == "__main__":
    main()
