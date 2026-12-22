"""Measure cross-language voice similarity on held-out PCM16 WAV clips."""

import argparse
import csv
import hashlib
import json
import wave
from pathlib import Path

import numpy as np
import sherpa_onnx as sh
import soxr


def score(pl, en):
    result = {}
    for key, values in (("pl", pl), ("en", en)):
        if len(values) < 2:
            raise ValueError(f"Need at least two {key} clips")
        values = np.asarray(values)
        pairs = (values @ values.T)[np.triu_indices(len(values), 1)]
        result[key] = float(np.median(pairs))
    cross = np.asarray(pl) @ np.asarray(en).T
    result.update(
        pairs=cross.size,
        median=float(np.median(cross)),
        p10=float(np.percentile(cross, 10)),
    )
    return result


def measure(table, model):
    encoder = sh.SpeakerEmbeddingExtractor(
        sh.SpeakerEmbeddingExtractorConfig(model=str(model), num_threads=1)
    )
    vectors = {"pl": [], "en": []}
    seen = set()
    with table.open(newline="", encoding="utf-8") as f:
        for row in csv.DictReader(f):
            path = table.parent / row["audio"]
            with wave.open(str(path)) as clip:
                if clip.getnchannels() != 1 or clip.getsampwidth() != 2:
                    raise ValueError(f"Expected mono PCM16: {path}")
                raw = clip.readframes(clip.getnframes())
                fingerprint = hashlib.sha256(raw).digest()
                if fingerprint in seen or not any(raw):
                    raise ValueError(f"Repeated or empty clip: {path}")
                seen.add(fingerprint)
                audio = np.frombuffer(raw, "<i2").astype(np.float32) / 32768
                stream = encoder.create_stream()
                stream.accept_waveform(
                    16000, soxr.resample(audio, clip.getframerate(), 16000)
                )
                stream.input_finished()
            if not encoder.is_ready(stream):
                raise ValueError(f"Clip too short: {path}")
            v = np.asarray(encoder.compute(stream))
            norm = np.linalg.norm(v)
            if not np.isfinite(norm) or not norm:
                raise ValueError(f"Invalid embedding: {path}")
            vectors[row["lang"]].append(v / norm)
    return score(**vectors)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("table", type=Path)
    parser.add_argument("model", type=Path)
    print(json.dumps(measure(**vars(parser.parse_args()))))
