"""Packs a ModernBERT BPE tokenizer (a HuggingFace tokenizer.json) into the bytes c/src/bpe.c reads.

The engine carries no JSON parser, no regex engine and no Unicode tables, so every decision the tokenizer makes is
resolved here and stored as data:

  * the vocabulary in id order and the merge ranks as plain id pairs;
  * the normalizer as a short op list: the ANSI escape rules, per-character rewrites (the tag characters, the deleted
    invisible characters), full NFKC, and the space -> U+2581 rewrite, which also marks the word breaks the
    pre-tokenizer splits on (see bpe.c);
  * the added tokens ("<pad>", "<mask>", ...) that match the raw text before any normalization;
  * for a normalizer with an NFKC step: the NFKC tables (NFKD decompositions, canonical combining classes, primary
    composite pairs) built from this interpreter's Unicode data.

pack() refuses a construct the engine does not implement, so a new model fails loud instead of tokenizing differently.

Layout: the magic "BPE1", then 24 little-endian u32 header fields, then the sections in this order (each padded to
four bytes): vocabulary, merges, string blob, normalizer ops, character map, added tokens, decompositions, combining
classes, composite pairs. The header field order is the one bpe.c reads.  Every string is a (offset, length) pair
into a section; no section holds a pointer.

Usage: tools/modern_bpe.py [--verify] <tokenizer.json> <out.data>
"""
from __future__ import annotations

import json
import re
import struct
import sys
import unicodedata

MAGIC = b"BPE1"
HEADER_FIELDS = 24
HEADER_BYTES = len(MAGIC) + 4 * HEADER_FIELDS

FLAG_BYTE_FALLBACK = 1
FLAG_PREPEND = 2  # the pre-tokenizer puts the replacement character at the start of a chunk that lacks it
FLAG_SPLIT = 4    # a space starts a new word

OP_ANSI = 1   # the four ANSI escape rewrites, in order
OP_MAP = 2    # a range of character-map entries
OP_NFKC = 3   # full NFKC over the whole text
OP_SPACE = 4  # a space becomes the replacement character and starts a word

ADDED_LSTRIP = 1

_ESC = "\x1b"
# The ANSI escape rewrites, as the tokenizer file spells them: a colour/CSI sequence vanishes, an escaped backslash
# or a BEL becomes a space, an OSC introducer and its number become a space, and any ESC left becomes nothing.
_ANSI = (
    (_ESC + "\\[[0-9;:]*m", ""),
    (_ESC + "\\\\|\x07", " "),
    (_ESC + "\\][0-9]*;?", " "),
    (_ESC, ""),
)
_LATE = (
    (0x07FD, 0x07FD), (0x0899, 0x089B), (0x08CF, 0x08D3), (0x0C3C, 0x0C3C), (0x0D3B, 0x0D3C), (0x0EBA, 0x0EBA),
    (0x1715, 0x1715), (0x1ABF, 0x1AC0), (0x1AC3, 0x1AC4), (0x1ACA, 0x1ACA), (0x1DF7, 0x1DFA), (0x32FF, 0x32FF),
    (0xA7F2, 0xA7F4), (0xA82C, 0xA82C), (0xAB69, 0xAB69), (0x105C9, 0x105C9), (0x105E4, 0x105E4),
    (0x10781, 0x10785), (0x10787, 0x107B0), (0x107B2, 0x107BA), (0x10EFD, 0x10EFF), (0x10F46, 0x10F47),
    (0x10F4B, 0x10F4B), (0x10F4D, 0x10F50), (0x10F83, 0x10F83), (0x10F85, 0x10F85), (0x11070, 0x11070),
    (0x1133B, 0x1133B), (0x11383, 0x11383), (0x11385, 0x11385), (0x1138E, 0x1138E), (0x11391, 0x11391),
    (0x113C5, 0x113C5), (0x113C7, 0x113C8), (0x113CE, 0x113D0), (0x11839, 0x1183A), (0x11938, 0x11938),
    (0x1193D, 0x1193E), (0x11943, 0x11943), (0x119E0, 0x119E0), (0x11A34, 0x11A34), (0x11A47, 0x11A47),
    (0x11A99, 0x11A99), (0x11D42, 0x11D42), (0x11D44, 0x11D45), (0x11D97, 0x11D97), (0x11F41, 0x11F42),
    (0x16121, 0x16128), (0x1612F, 0x1612F), (0x16D68, 0x16D6A), (0x16FF0, 0x16FF1), (0x1CCD6, 0x1CCF9),
    (0x1E030, 0x1E06D), (0x1E4EE, 0x1E4EE), (0x1E5EF, 0x1E5EF), (0x1F16C, 0x1F16C), (0x1FBF0, 0x1FBF9),
)
"""The codepoints the tokenizer library's Unicode 8.0 tables have no entry for, one (first, last) range each: it gives
them no NFKD decomposition, no combining class and no composition pair, while this interpreter's newer tables do. Some
of them (a squared era name, the segmented digits, the Cyrillic modifier letters) come up in real text, so the engine
follows the library, which is what every model saw when it was trained. verify_tables() re-measures the ranges."""

_NO_CLASS = frozenset((0x1DF6, 0x1E4EC, 0x1E4ED))
"""Codepoints the tokenizer library's tables call a starter, while newer tables give them a combining class. The engine
follows the library: a mark it does not know cannot reorder or block anything."""

_LATE_SET = frozenset(cp for first, last in _LATE for cp in range(first, last + 1))


def _late(cp: int) -> bool:
    """True when the tokenizer library's tables have no entry for this codepoint."""
    return cp in _LATE_SET


_CLASS = re.compile(r"\[(?:[^\]\\]|\\.)*\]")


class _Blob:
    """The string blob: every literal the tokenizer needs, as a (offset, length) pair."""

    def __init__(self) -> None:
        self.data = bytearray()

    def add(self, text: str) -> tuple[int, int]:
        raw = text.encode()
        at = len(self.data)
        self.data += raw
        return at, len(raw)


def pack(tokenizer: dict) -> bytes:
    """The bytes of one tokenizer: see the module docstring for the layout."""
    pieces, unk, byte_fallback = _model(tokenizer["model"])
    merges = _merges(tokenizer["model"], pieces)
    replacement, prepend, split = _pre_tokenizer(tokenizer.get("pre_tokenizer"))
    blob = _Blob()
    repl_at, repl_len = blob.add(replacement)
    ops, charmap = _normalizer(tokenizer.get("normalizer"), replacement, blob)
    added = _added(tokenizer.get("added_tokens"), pieces, blob)
    decomp, ccc, pairs = _nfkc(blob) if any(op[0] == OP_NFKC for op in ops) else ([], [], [])
    flags = FLAG_BYTE_FALLBACK if byte_fallback else 0
    if prepend:
        flags |= FLAG_PREPEND
    if split:
        flags |= FLAG_SPLIT
    sections = [
        b"".join(piece.encode() + b"\0" for piece in pieces),
        b"".join(struct.pack("<2I", left, right) for left, right in merges),
        bytes(blob.data),
        b"".join(struct.pack("<BBH3I", kind, 0, count, first, 0, 0) for kind, first, count in ops),
        b"".join(struct.pack("<3I", cp, at, n) for cp, at, n in charmap),
        b"".join(struct.pack("<4I", *entry) for entry in added),
        b"".join(struct.pack("<3I", cp, at, n) for cp, at, n in decomp),
        b"".join(struct.pack("<2I", cp, klass) for cp, klass in ccc),
        b"".join(struct.pack("<3I", left, right, cp) for left, right, cp in pairs),
    ]
    offsets = []
    at = HEADER_BYTES
    for section in sections:
        offsets.append(at)
        at += len(section) + (-len(section) % 4)
    header = struct.pack(
        "<24I",
        len(pieces), unk, flags,
        offsets[0], len(sections[0]),
        offsets[1], len(merges),
        offsets[2], len(sections[2]),
        offsets[3], len(ops),
        offsets[4], len(charmap),
        offsets[5], len(added),
        offsets[6], len(decomp),
        offsets[7], len(ccc),
        offsets[8], len(pairs),
        repl_at, repl_len,
        0,
    )
    body = b"".join(section + bytes(-len(section) % 4) for section in sections)
    return MAGIC + header + body


def _model(model: dict) -> tuple[list[str], int, bool]:
    """The pieces in id order, the unknown id and whether a character outside the vocabulary falls back to bytes."""
    if model.get("type") != "BPE":
        raise ValueError(f"model type {model.get('type')!r}: only BPE is packed")
    if model.get("dropout"):
        raise ValueError("BPE dropout is not deterministic: not packed")
    if model.get("ignore_merges"):
        raise ValueError("ignore_merges is not packed")
    if model.get("fuse_unk") is False:
        raise ValueError("fuse_unk=false is not packed")
    for key in ("continuing_subword_prefix", "end_of_word_suffix"):
        if model.get(key) not in (None, ""):
            raise ValueError(f"{key} is not packed")
    vocab = model["vocab"]
    pieces: list = [None] * len(vocab)
    for piece, i in vocab.items():
        if not 0 <= i < len(pieces) or pieces[i] is not None:
            raise ValueError("the vocabulary ids are not 0..n-1")
        pieces[i] = piece
    if not pieces or any(piece is None for piece in pieces):
        raise ValueError("the vocabulary has a hole")
    unknown = model.get("unk_token")
    if unknown not in vocab:
        raise ValueError(f"the unknown token {unknown!r} is not in the vocabulary")
    return pieces, vocab[unknown], bool(model.get("byte_fallback"))


def _merges(model: dict, pieces: list[str]) -> list[tuple[int, int]]:
    """The merge pairs in rank order, as piece ids."""
    known = {piece: i for i, piece in enumerate(pieces)}
    merges = []
    for rank, merge in enumerate(model.get("merges") or ()):
        if isinstance(merge, str):
            left, _, right = merge.partition(" ")
        elif len(merge) == 2:
            left, right = merge[0], merge[1]
        else:
            raise ValueError(f"merge {rank} is neither a pair nor two pieces")
        if left not in known or right not in known:
            raise ValueError(f"merge {rank} names a piece outside the vocabulary")
        merges.append((known[left], known[right]))
    if not merges:
        raise ValueError("the model has no merges")
    return merges


def _pre_tokenizer(pre: dict | None) -> tuple[str, bool, bool]:
    """The replacement character, whether it is prepended and whether a space starts a word."""
    pre = pre or {}
    if pre.get("type") != "Metaspace":
        raise ValueError(f"pre-tokenizer {pre.get('type')!r}: only Metaspace is packed")
    if pre.get("split") is not True:
        raise ValueError("Metaspace without split is not packed")
    if pre.get("prepend_scheme", "always") != "always":
        raise ValueError("a Metaspace prepend scheme other than 'always' is not packed")
    replacement = pre.get("replacement", "\u2581")
    if len(replacement) != 1:
        raise ValueError("a Metaspace replacement that is not one character is not packed")
    return replacement, True, True


def _normalizer(normalizer: dict | None, replacement: str, blob: _Blob) -> tuple[list[tuple], list[tuple]]:
    """The op list and the character-map entries (codepoint, replacement bytes) they index."""
    rules = []
    if normalizer:
        if normalizer.get("type") == "Sequence":
            rules = normalizer["normalizers"]
        else:
            rules = [normalizer]
    ops: list[tuple[int, int, int]] = []
    charmap: list[tuple[int, int, int]] = []
    space = False
    i = 0
    while i < len(rules):
        kind = rules[i].get("type")
        if kind == "NFKC":
            ops.append((OP_NFKC, 0, 0))
            i += 1
            continue
        if kind != "Replace":
            raise ValueError(f"normalizer rule {kind!r}: not packed")
        pattern, content = _replace(rules[i])
        if _ansi_run(rules, i):
            ops.append((OP_ANSI, 0, 0))
            i += len(_ANSI)
            continue
        if pattern == " " and content == replacement:
            if space:
                raise ValueError("the space rewrite appears twice")
            ops.append((OP_SPACE, 0, 0))
            space = True
            i += 1
            continue
        entries = _rewrite(pattern, content, blob)
        ops.append((OP_MAP, len(charmap), len(entries)))
        charmap += entries
        i += 1
    if not space:
        # The Metaspace pre-tokenizer rewrites spaces itself, after the normalizer has run.
        ops.append((OP_SPACE, 0, 0))
    return ops, charmap


def _replace(rule: dict) -> tuple[str, str]:
    pattern = rule["pattern"]
    for kind in ("String", "Regex"):
        if kind in pattern:
            return pattern[kind], rule.get("content", "")
    raise ValueError(f"replace pattern {pattern!r}: not packed")


def _ansi_run(rules: list[dict], i: int) -> bool:
    """True when rules[i:] starts with the four ANSI rewrites, in the order this engine applies them."""
    if i + len(_ANSI) > len(rules):
        return False
    for step, expected in enumerate(_ANSI):
        rule = rules[i + step]
        if rule.get("type") != "Replace" or _replace(rule) != expected:
            return False
    return True


def _rewrite(pattern: str, content: str, blob: _Blob) -> list[tuple[int, int, int]]:
    """The character-map entries of one Replace: a single character, or one bracket class."""
    at, n = blob.add(content)
    if len(pattern) == 1:
        return [(ord(pattern), at, n)]
    if _CLASS.fullmatch(pattern):
        rx = re.compile(pattern)
        return [
            (cp, at, n)
            for cp in range(0x110000)
            if not 0xD800 <= cp <= 0xDFFF and rx.fullmatch(chr(cp))
        ]
    raise ValueError(f"replace pattern {pattern!r}: only one character or one bracket class is packed")


def _added(added: list[dict] | None, pieces: list[str], blob: _Blob) -> list[tuple[int, int, int, int]]:
    """The added tokens as (id, flags, offset, length), longest first: at one position the longest match wins."""
    out = []
    known = {piece: i for i, piece in enumerate(pieces)}
    for token in added or ():
        if token.get("normalized"):
            raise ValueError("an added token that matches normalized text is not packed")
        if token.get("rstrip") or token.get("single_word"):
            raise ValueError("an added token with rstrip or single_word is not packed")
        content = token["content"]
        i = known.get(content, token.get("id"))
        if not isinstance(i, int) or not 0 <= i < len(pieces) or pieces[i] != content:
            raise ValueError(f"added token {content!r} has no piece of its own")
        if not content:
            raise ValueError("an empty added token is not packed")
        at, n = blob.add(content)
        out.append((i, ADDED_LSTRIP if token.get("lstrip") else 0, at, n))
    out.sort(key=lambda entry: -entry[3])
    return out


def _nfkc(blob: _Blob) -> tuple[list[tuple], list[tuple], list[tuple]]:
    """The NFKC tables: NFKD decompositions, nonzero combining classes, primary composite pairs."""
    decompose = []
    classes = []
    pairs = []
    for cp in range(0x110000):
        if 0xD800 <= cp <= 0xDFFF:
            continue
        if _late(cp):
            continue
        char = chr(cp)
        full = unicodedata.normalize("NFKD", char)
        if full != char:
            at, n = blob.add(full)
            decompose.append((cp, at, n))
        klass = unicodedata.combining(char)
        if klass and cp not in _NO_CLASS:
            classes.append((cp, klass))
    for cp in range(0x110000):
        if 0xD800 <= cp <= 0xDFFF:
            continue
        canonical = unicodedata.decomposition(chr(cp))
        if not canonical or canonical.startswith("<"):
            continue
        parts = canonical.split()
        if len(parts) != 2:
            continue
        left, right = int(parts[0], 16), int(parts[1], 16)
        if _late(left) or _late(right) or _late(cp):
            continue
        if unicodedata.normalize("NFC", chr(left) + chr(right)) == chr(cp):
            pairs.append((left, right, cp))
    pairs.sort()
    return decompose, classes, pairs


def verify_tables() -> list[str]:
    """The codepoints whose tables differ between this interpreter and the tokenizer library, measured codepoint by
    codepoint. Needs the tokenizers library. An empty list means _LATE holds exactly the measured difference."""
    from tokenizers import normalizers

    nfkd, nfkc = normalizers.NFKD(), normalizers.NFKC()
    found = []
    for cp in range(0x110000):
        if 0xD800 <= cp <= 0xDFFF:
            continue
        char = chr(cp)
        probe = "\u0301" + char
        differs = nfkd.normalize_str(char) != unicodedata.normalize("NFKD", char)
        differs = differs or (bool(unicodedata.combining(char)) and
                              nfkd.normalize_str(probe) != unicodedata.normalize("NFKD", probe))
        if differs != _late(cp):
            found.append(f"U+{cp:04X}: {'missing from' if differs else 'stale in'} _LATE")
        parts = unicodedata.decomposition(char).split()
        if len(parts) != 2 or parts[0].startswith("<"):
            continue
        pair = chr(int(parts[0], 16)) + chr(int(parts[1], 16))
        skew = nfkc.normalize_str(pair) != unicodedata.normalize("NFKC", pair)
        if skew != _late(cp):
            found.append(f"U+{cp:04X}: composition pair {'missing from' if skew else 'stale in'} _LATE")
    return found


def main(argv: list[str]) -> int:
    verify = "--verify" in argv
    argv = [arg for arg in argv if arg != "--verify"]
    if len(argv) != 3:
        print("usage: tools/modern_bpe.py [--verify] <tokenizer.json> <out.data>", file=sys.stderr)
        return 2
    if verify:
        bad = verify_tables()
        if bad:
            print(f"{len(bad)} codepoints differ from the tokenizer library's tables:", file=sys.stderr)
            print("  " + ", ".join(bad[:20]), file=sys.stderr)
            return 1
    with open(argv[1], "rb") as handle:
        tokenizer = json.load(handle)
    data = pack(tokenizer)
    with open(argv[2], "wb") as handle:
        handle.write(data)
    fields = struct.unpack("<24I", data[len(MAGIC):HEADER_BYTES])
    names = ("vocabulary", "merges", "strings", "ops", "chars", "added", "decompose", "classes", "pairs")
    print(f"{argv[2]}: {len(data)} bytes ({len(data) / 1_000_000:.2f} MB)")
    print(f"  {fields[0]} pieces, {fields[6]} merges, {fields[14]} added tokens")
    sizes = (fields[4], fields[6] * 8, fields[8], fields[10] * 16, fields[12] * 12, fields[14] * 16,
             fields[16] * 12, fields[18] * 8, fields[20] * 12)
    print("  " + ", ".join(f"{name} {size}" for name, size in zip(names, sizes) if size))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
