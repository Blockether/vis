"""Combine Q8 and Q4 TSTT exports from the same GigaAM snapshot."""

import argparse
import re
import struct
from pathlib import Path

HEADER = struct.Struct("<4sII16I")
ENTRY = struct.Struct("<64sII4IIIQQQQ")


def read_directory(file):
    header = file.read(HEADER.size)
    if len(header) != HEADER.size:
        raise ValueError("Short header")
    magic, version, count, *_ = HEADER.unpack(header)
    if magic != b"TSTT" or version != 4:
        raise ValueError("Expected TSTT v4")
    length = file.seek(0, 2)
    end = HEADER.size + count * ENTRY.size
    if end > length:
        raise ValueError("Short directory")
    file.seek(HEADER.size)
    entries = [ENTRY.unpack(file.read(ENTRY.size)) for _ in range(count)]
    for entry in entries:
        for index in (-4, -2):
            offset, size = entry[index], entry[index + 1]
            if size and (offset < end or offset % 64 or offset + size > length):
                raise ValueError("Invalid tensor range")
    return header, entries


def pack(q8, q4, output, branch):
    with q8.open("rb") as base, q4.open("rb") as small:
        header, entries = read_directory(base)
        other, compressed = read_directory(small)
        if header != other:
            raise ValueError("Different headers")
        chosen = []
        for a, b in zip(entries, compressed, strict=True):
            if a[0] != b[0] or a[2:7] != b[2:7]:
                raise ValueError("Different tensor names or shapes")
            name = a[0].rstrip(b"\0").decode()
            match = re.fullmatch(r"l\d+\.([12])\.(in|out)\.w", name)
            if match and branch in ("both", match[1]):
                if (a[1], b[1]) != (1, 2):
                    raise ValueError(f"Expected Q8 and Q4 for {name}")
                chosen.append((small, b))
            else:
                chosen.append((base, a))
        if not any(src is small for src, _ in chosen):
            raise ValueError("No matching FFN tensors")
        with output.open("xb") as dest:
            dest.seek(HEADER.size + ENTRY.size * len(entries))
            directory = []
            for src, entry in chosen:
                fields = list(entry)
                for pos in (-4, -2):
                    offset, size = entry[pos], entry[pos + 1]
                    if not size:
                        continue
                    src.seek(offset)
                    blob = src.read(size)
                    if len(blob) != size:
                        raise ValueError("Short tensor")
                    dest.write(bytes(-dest.tell() % 64))
                    fields[pos] = dest.tell()
                    dest.write(blob)
                directory.append(ENTRY.pack(*fields))
            dest.seek(0)
            dest.write(header)
            dest.writelines(directory)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("q8", type=Path)
    parser.add_argument("q4", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--branch", choices=("1", "2", "both"), default="both")
    args = parser.parse_args()
    pack(args.q8, args.q4, args.output, args.branch)
