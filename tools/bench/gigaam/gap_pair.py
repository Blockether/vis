"""Measure primary-first shadow decoding from paired native event logs."""

import argparse
import json
from pathlib import Path

from gap_report import compare, read


def shadow(base, candidate, hold_samples=15360, *, guarded=False):
    # Diagnostic only. Packet times approximate token alignment.
    previous = 0
    branch = False
    switches = 0
    joins = 0
    windows = []
    for a, b in zip(base, candidate, strict=True):
        if (a["start"], a["end"]) != (b["start"], b["end"]):
            raise ValueError("Mismatched intervals")
        events = []
        primary = dict(a["events"])
        other = dict(b["events"])
        if len(primary) != len(a["events"]) or len(other) != len(b["events"]):
            raise ValueError("Expected one event per feed")
        for t in sorted(primary.keys() | other.keys()):
            piece = primary.get(t, "")
            if guarded and branch:
                piece = piece[piece.index(" ") :] if " " in piece else ""
            if piece:
                previous = t
                alternate = False
            else:
                # The 320 ms stream needs 160 extra samples for its first
                # mel window. A final feed may deliver multiple chunks.
                if guarded:
                    elapsed = (t - 160) // 5120 - (previous - 160) // 5120
                    available = branch or elapsed > 3
                else:
                    available = t - previous > hold_samples
                if not previous or not available or t not in other:
                    continue
                alternate = True
                piece = other[t]
                if guarded and not branch:
                    if " " not in piece:
                        continue
                    piece = piece[piece.index(" ") :]
            if branch != alternate:
                switches += 1
                joins += not piece.startswith(" ")
            events.append([t, piece])
            branch = alternate
        windows.append({**a, "events": events})
    return windows, switches, joins


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("index", type=Path)
    parser.add_argument("dirs", type=Path, nargs=3)
    parser.add_argument("--guarded", action="store_true")
    args = parser.parse_args()
    for i, rec in enumerate(map(json.loads, args.index.read_text().splitlines())):
        paths = [d / (rec["id"] + ".jsonl") for d in args.dirs]
        if not all(p.is_file() for p in paths):
            continue
        a, b, ref = [read(p, False)[0] for p in paths]
        pair, switches, joins = shadow(a, b, guarded=args.guarded)
        single = compare([a, b, ref], rec["samples"], True, edits=True)
        fused = compare([a, pair, ref], rec["samples"], True, edits=True)
        print(
            json.dumps(
                {
                    "index": i,
                    "switches": switches,
                    "nonspace_switches": joins,
                    "single": single,
                    "shadow": fused,
                }
            ),
            flush=True,
        )


if __name__ == "__main__":
    main()
