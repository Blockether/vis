"""Make the compact o200k category file from the pinned Unicode 16.0 UCD."""

import argparse
import hashlib
from pathlib import Path


# Bits: letter, number, first word group, second word group.
GROUPS = {
    "Lu": 1 | 4, "Lt": 1 | 4, "Ll": 1 | 8,
    "Lm": 1 | 4 | 8, "Lo": 1 | 4 | 8,
    "Mn": 4 | 8, "Mc": 4 | 8, "Me": 4 | 8,
    "Nd": 2, "Nl": 2, "No": 2,
}


def boundaries(text):
    start = None
    union = [0] * 0x110000
    for line in text.splitlines():
        code, name, category, *_ = line.split(";")
        code = int(code, 16)
        group = GROUPS.get(category, 0)
        if name.endswith(", First>"):
            start = code
        elif name.endswith(", Last>"):
            assert start is not None
            union[start:code + 1] = [group] * (code + 1 - start)
            start = None
        else:
            union[code] = group
    assert start is None
    return "".join(f"{cp:06x}{flags:x}\n" for cp, flags in enumerate(union)
                   if cp == 0 or flags != union[cp - 1])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    data = args.source.read_bytes()
    if hashlib.sha256(data).hexdigest() != "ff58e5823bd095166564a006e47d111130813dcf8bf234ef79fa51a870edb48f":
        parser.error("The UnicodeData.txt digest does not match Unicode 16.0.")
    args.output.write_bytes(boundaries(data.decode("utf-8")).encode("ascii"))


if __name__ == "__main__":
    main()
