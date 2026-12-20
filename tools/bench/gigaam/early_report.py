"""Score opening logits using thresholds fixed across languages."""

import argparse
import json
import statistics
from pathlib import Path


def choose(events, base, gap, lead, length):
    if gap is not None:
        for t, g, margin, w in events:
            if base and t >= base[0]:
                break
            if g <= gap and margin >= lead and len(w) >= length:
                return t, w
    return base or (float("inf"), "")


def score(rows, threshold):
    times = []
    ok = hit = wrong = lost = early = spec = missing = 0
    for _, _, _, _, ref, events, base in rows:
        t, w = choose(events, base, *threshold)
        times.append(t)
        match = bool(w and ref.startswith(w))
        ok += match
        hit += match and 0 <= t <= 500
        early += t < 0
        wrong += bool(w and not match)
        lost += bool(base and ref.startswith(base[1]) and not match)
        spec += bool(w and (not base or t < base[0]))
        missing += not w
    return statistics.median(times), ok, hit, wrong, lost, early, spec, missing


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("path", type=Path)
    args = parser.parse_args()
    rows = list(map(json.loads, args.path.read_text().splitlines()))
    print(
        "ms prompt lang n gap lead chars median correct correct500 wrong lost pre_onset speculative missing"
    )
    for ms in (160, 320):
        for prompt in ("auto", "known"):
            for lang in ("pl", "en", "all"):
                items = [
                    r for r in rows if r[:2] == [ms, prompt] and lang in ("all", r[2])
                ]
                if not items:
                    continue
                for threshold in [
                    (None, 0, 1),
                    *[
                        (g, margin, n)
                        for g in (1, 2, 4, 6, 8, 10, 12)
                        for margin in (0, 1, 2, 4)
                        for n in (1, 2)
                    ],
                ]:
                    print(
                        ms,
                        prompt,
                        lang,
                        len(items),
                        *threshold,
                        *score(items, threshold),
                    )


if __name__ == "__main__":
    main()
