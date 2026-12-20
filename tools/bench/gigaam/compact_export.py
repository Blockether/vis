"""Use per-row INT8 for both predictor recurrent matrices."""

import argparse
from pathlib import Path

import numpy as np
from ffn import ENTRY, HEADER, read_directory


def export(source, output):
    with source.open("rb") as f:
        header, entries = read_directory(f)
    names = {b"raw.whh", b"e2e.whh"}
    targets = [e for e in entries if e[0].rstrip(b"\0") in names]
    if len(targets) != 2 or {e[0].rstrip(b"\0") for e in targets} != names:
        raise ValueError("Expected both predictor matrices")
    if any(
        e[1] != 0 or e[2] != 2 or not e[4] or e[4] % 16 or e[-3] != 4 * e[3] * e[4]
        for e in targets
    ):
        raise ValueError("Expected FP32 predictor matrices")
    with source.open("rb") as f, output.open("xb") as out:
        out.write(header)
        out.seek(HEADER.size + ENTRY.size * len(entries))
        directory = []
        for e in entries:
            fields = list(e)
            blobs = []
            for pos in (-4, -2):
                f.seek(e[pos])
                blobs.append(f.read(e[pos + 1]))
            if e in targets:
                a = np.frombuffer(blobs[0], dtype="<f4").reshape(e[3], e[4])
                if not np.isfinite(a).all():
                    raise ValueError("Nonfinite matrix")
                s = np.abs(a).max(1) / 127
                s[s == 0] = 1
                w = np.rint(a / s[:, None]).clip(-127, 127).astype("i1")
                blobs = [w.tobytes(), s.astype("<f4").tobytes()]
                fields[1], fields[7] = 1, e[4]
            for pos, blob in zip((-4, -2), blobs, strict=True):
                if not blob:
                    continue
                out.write(bytes(-out.tell() % 64))
                fields[pos], fields[pos + 1] = out.tell(), len(blob)
                out.write(blob)
            directory.append(ENTRY.pack(*fields))
        out.seek(HEADER.size)
        out.writelines(directory)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    export(args.source, args.output)
