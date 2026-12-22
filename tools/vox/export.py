"""Repack VoxCPM2 LoRA attention updates into a fresh Vis TSTT model."""

import argparse
import hashlib
import json
import math
import shutil
import struct
import tempfile
from pathlib import Path

import mlx.core as mx
import numpy as np


def field(name):
    if len(name) < 64:
        return name
    return name[:44] + "." + hashlib.sha256(name.encode()).hexdigest()[:16]


def directory(header):
    magic, count = struct.unpack_from("<8sI", header)
    if magic != b"TSTTVOX2" or len(header) != 76 + 128 * count:
        raise ValueError("Unexpected VOX2 header")
    entries = {}
    for entry in struct.iter_unpack("<64s8I4Q", header[76:]):
        name = entry[0].rstrip(b"\0").decode()
        if name in entries:
            raise ValueError(f"Duplicate tensor: {name}")
        entries[name] = entry[9:11]
    return entries


def pack(weight):
    blocks = mx.quantize(weight, group_size=64, bits=4)
    for name, value in zip(("weight", "scales", "biases"), blocks, strict=True):
        if name != "weight":
            value = value.view(mx.uint16)
        yield name, np.asarray(value).tobytes()


def export(base, runtime, adapter, out):
    header = (runtime / "VOX2.header").read_bytes()
    entries = directory(header)
    weights = mx.load(str(base / "model.safetensors"))
    config = json.loads((adapter / "lora_config.json").read_text())["lora_config"]
    rank, alpha = config["r"], config["alpha"]
    if rank <= 0 or not math.isfinite(alpha) or alpha <= 0 or config.get("enable_proj"):
        raise ValueError("Expected attention LoRA with positive rank and alpha")
    delta = mx.load(str(adapter / "lora_weights.safetensors"))
    roots = []
    if config["enable_lm"]:
        roots.extend(["base_lm.", "residual_lm."])
    if config["enable_dit"]:
        roots.append("feat_decoder.estimator.")
    targets = set()
    for name in weights:
        if not name.startswith(tuple(roots)) or not name.endswith(".weight"):
            continue
        kind = "dit" if name.startswith("feat_decoder.") else "lm"
        if name.split(".")[-2] in config[f"target_modules_{kind}"]:
            targets.add(name.removesuffix(".weight"))
    if not targets or set(delta) != {
        f"{t}.lora_{side}" for side in "AB" for t in targets
    }:
        raise ValueError("Adapter coverage does not match the base model and config")
    if out.exists():
        raise FileExistsError(out)
    changed = 0
    with tempfile.TemporaryDirectory(dir=out.parent) as temp:
        dest = Path(temp) / "VOX2.tstt"
        shutil.copyfile(runtime / dest.name, dest)
        with dest.open("r+b") as f:
            if f.read(len(header)) != header:
                raise ValueError("TSTT header mismatch")
            for target in sorted(targets):
                w = weights[target + ".weight"]
                a, b = (delta[target + ".lora_" + side] for side in "AB")
                if a.shape != (rank, w.shape[1]) or b.shape != (w.shape[0], rank):
                    raise ValueError(f"Wrong adapter shape: {target}")
                update = b.astype(mx.float32) @ a.astype(mx.float32)
                merged = (w.astype(mx.float32) + update * (alpha / rank)).astype(
                    w.dtype
                )
                if not mx.all(mx.isfinite(merged)).item():
                    raise ValueError(f"Invalid merged weights: {target}")
                for (suffix, old), (_, new) in zip(pack(w), pack(merged), strict=True):
                    key = target + "." + suffix
                    offset, size = entries[field(key)]
                    f.seek(offset)
                    if len(old) != size or len(new) != size or f.read(size) != old:
                        raise ValueError(f"Q4 base mismatch: {key}")
                    changed += old != new
                    f.seek(offset)
                    f.write(new)
        if not changed:
            raise ValueError("No adapter change survived Q4")
        (dest.parent / "VOX2.header").write_bytes(header)
        dest.parent.rename(out)
    print(f"{len(targets)} layers checked, {changed} Q4 tensors changed")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("base", "runtime", "adapter", "out"):
        parser.add_argument(name, type=Path)
    export(**vars(parser.parse_args()))
