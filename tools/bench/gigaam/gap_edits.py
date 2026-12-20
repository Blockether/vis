"""Word edits against an offline draft, per window and across each recording."""

import re
from collections import Counter


def distance(a, b):
    """Myers bit-vector Levenshtein distance with one bit per word."""
    if len(a) > len(b):
        a, b = b, a
    if not a:
        return len(b)
    masks = {}
    for i, word in enumerate(a):
        masks[word] = masks.get(word, 0) | (1 << i)
    positive, negative = -1, 0
    score = len(a)
    last = 1 << (score - 1)
    for word in b:
        equal = masks.get(word, 0)
        vertical = equal | negative
        horizontal = (((equal & positive) + positive) ^ positive) | equal
        up = negative | ~(horizontal | positive)
        down = positive & horizontal
        score += bool(up & last) - bool(down & last)
        up = (up << 1) | 1
        positive = (down << 1) | ~(vertical | up)
        negative = up & vertical
    return score


def measure(rows):
    """Each row holds raw draft, baseline and candidate text for one window."""
    stats = Counter()
    streams = [[], [], []]
    arms = ("base", "candidate")
    for row in rows:
        for stream, piece in zip(streams, row, strict=True):
            stream.append(piece)
        ref, base, candidate = [tokens(piece) for piece in row]
        before, after = distance(ref, base), distance(ref, candidate)
        stats["base_window_edits"] += before
        stats["candidate_window_edits"] += after
        stats["edit_improved"] += after < before
        stats["edit_worse"] += after > before

    # A storage boundary can split a token or delay it until the next window.
    ref = tokens(" ".join(streams[0]))
    base, candidate = [tokens("".join(parts)) for parts in streams[1:]]
    stats["continuous_reference_words"] = len(ref)
    for arm, hyp in zip(arms, (base, candidate), strict=True):
        stats[arm + "_edits"] = distance(ref, hyp)
    return stats


def tokens(text):
    return re.findall(r"\w+", text.casefold())
