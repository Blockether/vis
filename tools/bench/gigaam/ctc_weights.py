"""Experimental TSTT directory with just the CTC projection and alphabet."""

import numpy as np
from ffn import ENTRY, HEADER, read_directory


def save(path, weight, bias, alphabet):
    if weight.shape != (len(alphabet) + 1, 1024) or bias.shape != (len(alphabet) + 1,):
        raise ValueError("Invalid CTC projection")
    vocab = np.frombuffer(
        b"\x00".join(c.encode() for c in alphabet) + b"\x00", dtype="u1"
    )
    tensors = [
        (b"ctc.w", 0, weight.astype("<f4")),
        (b"ctc.b", 0, bias.astype("<f4")),
        (b"ctc.vocab", 3, vocab),
    ]
    with path.open("xb") as f:
        f.write(HEADER.pack(b"TSTT", 4, len(tensors), *([0] * 16)))
        f.seek(ENTRY.size * len(tensors), 1)
        entries = []
        for name, kind, x in tensors:
            f.write(bytes(-f.tell() % 64))
            entries.append(
                ENTRY.pack(
                    name,
                    kind,
                    x.ndim,
                    *x.shape,
                    *([1] * (4 - x.ndim)),
                    0,
                    0,
                    f.tell(),
                    x.nbytes,
                    0,
                    0,
                )
            )
            f.write(x.tobytes())
        f.seek(HEADER.size)
        f.writelines(entries)


def load(path):
    with path.open("rb") as f:
        _, entries = read_directory(f)
        if len(entries) != 3:
            raise ValueError("Missing CTC data")

        def read(i, name, kind, shape):
            e = entries[i]
            if (
                e[0].rstrip(b"\x00") != name
                or e[1] != kind
                or e[2] != len(shape)
                or e[3 : 3 + len(shape)] != shape
            ):
                raise ValueError("Invalid tensor")
            f.seek(e[-4])
            return f.read(e[-3])

        vocab = read(2, b"ctc.vocab", 3, (entries[2][-3],))
        tokens = vocab.decode().split("\x00")
        if tokens[-1] or len(tokens) < 2 or any(len(c) != 1 for c in tokens[:-1]):
            raise ValueError("Invalid vocabulary")
        n = len(tokens)
        w = np.frombuffer(read(0, b"ctc.w", 0, (n, 1024)), dtype="<f4").reshape(n, 1024)
        b = np.frombuffer(read(1, b"ctc.b", 0, (n,)), dtype="<f4").reshape(n)
        return w, b, "".join(tokens)
