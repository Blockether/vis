"""Read local export metadata without instantiating either recognizer."""

import argparse
import mmap
import re
import struct
from collections import Counter
from pathlib import Path

from ffn import read_directory


def varint(data, pos, end):
    value = 0
    for shift in range(0, 70, 7):
        if pos >= end:
            raise ValueError("Truncated varint")
        b = data[pos]
        pos += 1
        value |= (b & 127) << shift
        if b < 128:
            return value, pos
    raise ValueError("Long varint")


def fields(data, start, end):
    """Skip payloads of ONNX protobuf fields, including raw tensor data."""
    pos = start
    while pos < end:
        tag, pos = varint(data, pos, end)
        key, kind = divmod(tag, 8)
        if not key:
            raise ValueError("Invalid key")
        if kind == 0:
            val, pos = varint(data, pos, end)
            yield key, kind, val, pos
            continue
        if kind == 2:
            size, pos = varint(data, pos, end)
        elif kind in (1, 5):
            size = 8 if kind == 1 else 4
        else:
            raise ValueError("Unsupported wire type")
        if size > end - pos:
            raise ValueError("Truncated field")
        yield key, kind, pos, pos + size
        pos += size


def tensor(data, start, end):
    shape = []
    name = None
    dtype = None
    for k, t, a, b in fields(data, start, end):
        if k == 1 and t == 0:
            shape.append(a)
        elif k == 1 and t == 2:
            while a < b:
                n, a = varint(data, a, b)
                shape.append(n)
        elif k == 2 and t == 0:
            dtype = a
        elif k == 8 and t == 2:
            name = data[a:b].decode()
    if not name or not dtype:
        raise ValueError("Missing tensor metadata")
    return name, dtype, tuple(shape)


def graph(path):
    init = []
    ops = Counter()
    meta = {}
    with (
        path.open("rb") as f,
        mmap.mmap(f.fileno(), 0, access=mmap.ACCESS_READ) as data,
    ):
        for i, wire, start, end in fields(data, 0, len(data)):
            if wire != 2:
                continue
            if i == 14:
                pair = {
                    k: data[a:b].decode()
                    for k, t, a, b in fields(data, start, end)
                    if t == 2
                }
                meta[pair[1]] = pair[2]
            if i != 7:
                continue
            for key, kind, a, b in fields(data, start, end):
                if key == 5 and kind == 2:
                    init.append(tensor(data, a, b))
                if key == 1 and kind == 2:
                    for k, t, p, q in fields(data, a, b):
                        if k == 4 and t == 2:
                            ops[data[p:q].decode()] += 1
    if not init:
        raise ValueError("Missing ONNX initializers")
    return init, ops, meta


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("teacher", type=Path)
    parser.add_argument("student", type=Path)
    args = parser.parse_args()
    for part in ("encoder", "decoder", "joiner"):
        path = args.teacher / (part + ".int8.onnx")
        init, ops, meta = graph(path)
        layers = {
            int(m[1])
            for name, _, _ in init
            if (m := re.match(r"layers\.(\d+)\.", name))
        }
        print(part, path.stat().st_size, Counter(t for _, t, _ in init), ops)
        print("layer ids", sorted(layers))
        print(
            {
                k: v
                for k, v in meta.items()
                if k
                in (
                    "vocab_size",
                    "feat_dim",
                    "subsampling_factor",
                    "pred_hidden",
                    "pred_rnn_layers",
                    "normalize_type",
                )
            }
        )
        print(Counter((t, s) for _, t, s in init if len(s) >= 2))
    with args.student.open("rb") as f:
        _, entries = read_directory(f)
        rows = {r[0].rstrip(b"\0").decode(): r for r in entries}
        cfg = rows["giga.cfg"]
        f.seek(cfg[-4])
        print("config", struct.unpack("<35I", f.read(140)))
        print("native", args.student.stat().st_size, Counter(r[1] for r in entries))
        for name, r in rows.items():
            if name.startswith(("raw.", "e2e.", "l0.", "fe.out.")) and r[2] >= 2:
                print(name, r[1], r[3 : 3 + r[2]])
        tokens = [
            line.rsplit(" ", 1)[0].encode()
            for line in (args.teacher / "tokens.txt").read_text().splitlines()
        ]
        for key in ("raw.vocab", "e2e.vocab"):
            r = rows[key]
            f.seek(r[-4])
            pieces = f.read(r[-3]).split(b"\0")[:-1]
            print(
                key,
                len(tokens),
                len(pieces),
                len(set(tokens) & set(pieces)),
                sum(a == b for a, b in zip(tokens, pieces, strict=False)),
            )


if __name__ == "__main__":
    main()
