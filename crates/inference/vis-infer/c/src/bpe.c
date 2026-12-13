/* A byte-level BPE tokenizer with the normalization a ModernBERT tokenizer file describes. See bpe.h.
 *
 * The normalizer is the op list tools/modern_bpe.py packs: the ANSI escape rewrites, per-character rewrites, full NFKC
 * and the space -> U+2581 rewrite. NFKC needs Unicode data, so the packed file carries the NFKD decompositions, the
 * canonical combining classes and the primary composite pairs; the ordering and composition below are the canonical
 * algorithms, with Hangul spelled out because Unicode composes it arithmetically.
 *
 * The pre-tokenizer is the Metaspace one: the replacement character is put at the start of a chunk that lacks it, and
 * every space the normalizer rewrote starts a word. A word is then encoded as BPE: characters become pieces (or byte
 * pieces, the byte fallback), and the lowest-ranked adjacent pair merges until no pair is left. Each word is encoded on
 * its own. */
#include <stdlib.h>
#include <string.h>
#include "bpe.h"

#define BPE_HEADER 100u        /* "BPE1" and 24 u32 fields */
#define BPE_OP_ANSI 1
#define BPE_OP_MAP 2
#define BPE_OP_NFKC 3
#define BPE_OP_SPACE 4
#define BPE_ADDED_LSTRIP 1
#define BPE_FLAG_BYTE_FALLBACK 1
#define BPE_FLAG_PREPEND 2
#define BPE_FLAG_SPLIT 4
#define BPE_MAX_PIECE 0xFFFFu      /* a piece length fits the u16 table */
#define BPE_JOIN 512u              /* two pieces joined by a merge must fit this */
#define BPE_RAW 0x110000u          /* a byte that is not UTF-8, kept as it came in */

#define S_BASE 0xAC00u
#define L_BASE 0x1100u
#define V_BASE 0x1161u
#define T_BASE 0x11A7u
#define L_COUNT 19u
#define V_COUNT 21u
#define T_COUNT 28u
#define N_COUNT (V_COUNT * T_COUNT)
#define S_COUNT (L_COUNT * N_COUNT)

struct bpe {
    const uint8_t *pieces;
    const uint32_t *poff;
    const uint16_t *plen;
    uint32_t *tab; /* open addressing over piece ids (+1, 0 = empty) */
    uint32_t tcap;
    const uint8_t *merges;
    int nmerges;
    uint32_t *mtab; /* open addressing over merge ranks (+1, 0 = empty) */
    uint32_t mcap;
    const uint8_t *str;
    size_t str_bytes;
    const uint8_t *repl;
    size_t repl_bytes;
    const uint8_t *ops;
    int nops;
    const uint8_t *map;
    int nmap;
    const uint8_t *added;
    int nadded;
    const uint8_t *decomp;
    int ndecomp;
    const uint8_t *ccc;
    int nccc;
    const uint8_t *pairs;
    int npairs;
    int n;
    int unk;
    int flags;
};

/* ------------------------------------------------------------------ packed data */
static uint32_t u16_at(const uint8_t *p) {
    uint16_t v;
    memcpy(&v, p, sizeof v);
    return v;
}

static uint32_t u32_at(const uint8_t *p) {
    uint32_t v;
    memcpy(&v, p, sizeof v);
    return v;
}

/* A section of the packed file, NULL when it runs past the end. */
static const uint8_t *section(const uint8_t *data, size_t bytes, uint32_t off, uint32_t len) {
    if (off > bytes || len > bytes - off) return NULL;
    return data + off;
}

static uint32_t hash_bytes(const uint8_t *p, size_t n) {
    uint32_t h = 2166136261u;
    for (size_t i = 0; i < n; i++) h = (h ^ p[i]) * 16777619u;
    return h;
}

static uint32_t hash_pair(uint32_t a, uint32_t b) {
    uint32_t h = a * 0x9E3779B1u + (b + 0x7F4A7C15u);
    h ^= h >> 16;
    h *= 0x2545F491u;
    h ^= h >> 15;
    return h;
}

static int find_piece(const bpe *t, const uint8_t *p, size_t n) {
    if (n > BPE_MAX_PIECE) return -1;
    uint32_t i = hash_bytes(p, n) & (t->tcap - 1);
    for (uint32_t probe = 0; probe < t->tcap; probe++, i = (i + 1) & (t->tcap - 1)) {
        const uint32_t v = t->tab[i];
        if (!v) return -1;
        const int id = (int)v - 1;
        if (t->plen[id] == n && memcmp(t->pieces + t->poff[id], p, n) == 0) return id;
    }
    return -1;
}

/* Rank of one merge, -1 when the pair does not merge. */
static int find_merge(const bpe *t, uint32_t a, uint32_t b) {
    uint32_t i = hash_pair(a, b) & (t->mcap - 1);
    for (uint32_t probe = 0; probe < t->mcap; probe++, i = (i + 1) & (t->mcap - 1)) {
        const uint32_t v = t->mtab[i];
        if (!v) return -1;
        const uint8_t *m = t->merges + (size_t)(v - 1) * 8;
        if (u32_at(m) == a && u32_at(m + 4) == b) return (int)v - 1;
    }
    return -1;
}

/* Id of the piece two merged pieces spell, -1 when the table has no such piece. */
static int joined_id(const bpe *t, uint32_t a, uint32_t b) {
    uint8_t both[BPE_JOIN];
    const size_t la = t->plen[a], lb = t->plen[b];
    if (la + lb > sizeof both) return -1;
    memcpy(both, t->pieces + t->poff[a], la);
    memcpy(both + la, t->pieces + t->poff[b], lb);
    return find_piece(t, both, la + lb);
}

static int build_pieces(bpe *t, const uint8_t *vocab, size_t vocab_bytes) {
    t->pieces = vocab;
    const uint8_t *p = vocab, *end = vocab + vocab_bytes;
    uint32_t *off = (uint32_t *)calloc((size_t)t->n, sizeof *off);
    uint16_t *len = (uint16_t *)calloc((size_t)t->n, sizeof *len);
    if (!off || !len) {
        free(off);
        free(len);
        return -1;
    }
    t->poff = off;
    t->plen = len;
    uint32_t cap = 8;
    while (cap < (uint32_t)t->n * 2u) cap *= 2;
    t->tab = (uint32_t *)calloc(cap, sizeof *t->tab);
    if (!t->tab) return -1;
    t->tcap = cap;
    for (int id = 0; id < t->n; id++) {
        const uint8_t *z = memchr(p, 0, (size_t)(end - p));
        if (!z) return -1;
        const size_t n = (size_t)(z - p);
        if (n > BPE_MAX_PIECE) return -1;
        off[id] = (uint32_t)(p - vocab);
        len[id] = (uint16_t)n;
        uint32_t i = hash_bytes(p, n) & (cap - 1);
        while (t->tab[i]) i = (i + 1) & (cap - 1); /* a duplicate piece keeps its first id */
        t->tab[i] = (uint32_t)id + 1;
        p = z + 1;
    }
    return p == end ? 0 : -1;
}

static int build_merges(bpe *t, const uint8_t *data, uint32_t off, uint32_t count) {
    if (!count) return -1;
    t->merges = data + off;
    t->nmerges = (int)count;
    uint32_t cap = 4;
    while ((uint64_t)cap * 3u < (uint64_t)count * 4u) cap *= 2; /* under two thirds full */
    t->mtab = (uint32_t *)calloc(cap, sizeof *t->mtab);
    if (!t->mtab) return -1;
    t->mcap = cap;
    for (uint32_t rank = 0; rank < count; rank++) {
        const uint8_t *m = t->merges + (size_t)rank * 8;
        const uint32_t a = u32_at(m), b = u32_at(m + 4);
        if ((int)a >= t->n || (int)b >= t->n) return -1;
        uint32_t i = hash_pair(a, b) & (cap - 1);
        while (t->mtab[i]) { /* one rank per pair */
            const uint8_t *was = t->merges + (size_t)(t->mtab[i] - 1) * 8;
            if (u32_at(was) == a && u32_at(was + 4) == b) return -1;
            i = (i + 1) & (cap - 1);
        }
        t->mtab[i] = rank + 1;
    }
    return 0;
}

bpe *bpe_new(const uint8_t *data, size_t bytes, int n, int unk) {
    if (!data || bytes < BPE_HEADER || n < 1 || unk < 0 || unk >= n) return NULL;
    if (memcmp(data, "BPE1", 4) != 0) return NULL;
    const uint8_t *h = data + 4;
    if ((int)u32_at(h + 0) != n || (int)u32_at(h + 4) != unk) return NULL;
    bpe *t = (bpe *)calloc(1, sizeof *t);
    if (!t) return NULL;
    t->n = n;
    t->unk = unk;
    t->flags = (int)u32_at(h + 8);
    const uint32_t vocab_off = u32_at(h + 12), vocab_bytes = u32_at(h + 16);
    const uint32_t merge_off = u32_at(h + 20), merge_n = u32_at(h + 24);
    const uint32_t str_off = u32_at(h + 28), str_bytes = u32_at(h + 32);
    const uint32_t norm_off = u32_at(h + 36), norm_n = u32_at(h + 40);
    const uint32_t map_off = u32_at(h + 44), map_n = u32_at(h + 48);
    const uint32_t added_off = u32_at(h + 52), added_n = u32_at(h + 56);
    const uint32_t decomp_off = u32_at(h + 60), decomp_n = u32_at(h + 64);
    const uint32_t ccc_off = u32_at(h + 68), ccc_n = u32_at(h + 72);
    const uint32_t pair_off = u32_at(h + 76), pair_n = u32_at(h + 80);
    const uint32_t repl_off = u32_at(h + 84), repl_len = u32_at(h + 88);
    const uint8_t *vocab = section(data, bytes, vocab_off, vocab_bytes);
    const uint8_t *merges = section(data, bytes, merge_off, merge_n * 8u);
    if (!vocab || !merges || !norm_n || !repl_len) goto bad;
    if (!section(data, bytes, str_off, str_bytes)) goto bad;
    if (!section(data, bytes, norm_off, norm_n * 16u)) goto bad;
    if (!section(data, bytes, map_off, map_n * 12u)) goto bad;
    if (!section(data, bytes, added_off, added_n * 16u)) goto bad;
    if (!section(data, bytes, decomp_off, decomp_n * 12u)) goto bad;
    if (!section(data, bytes, ccc_off, ccc_n * 8u)) goto bad;
    if (!section(data, bytes, pair_off, pair_n * 12u)) goto bad;
    if (repl_off > str_bytes || repl_len > str_bytes - repl_off) goto bad;
    t->str = data + str_off;
    t->str_bytes = str_bytes;
    t->repl = t->str + repl_off;
    t->repl_bytes = repl_len;
    t->ops = data + norm_off;
    t->nops = (int)norm_n;
    t->map = data + map_off;
    t->nmap = (int)map_n;
    t->added = data + added_off;
    t->nadded = (int)added_n;
    t->decomp = data + decomp_off;
    t->ndecomp = (int)decomp_n;
    t->ccc = data + ccc_off;
    t->nccc = (int)ccc_n;
    t->pairs = data + pair_off;
    t->npairs = (int)pair_n;
    for (int i = 0; i < t->nops; i++) {
        const uint8_t *op = t->ops + (size_t)i * 16;
        const uint32_t kind = op[0], first = u32_at(op + 4), count = u16_at(op + 2);
        if (kind < BPE_OP_ANSI || kind > BPE_OP_SPACE) goto bad;
        if (kind != BPE_OP_MAP) continue;
        if (first > (uint32_t)t->nmap || count > (uint32_t)t->nmap - first) goto bad;
        for (uint32_t e = 1; e < count; e++) /* a range binary-searches on the codepoint */
            if (u32_at(t->map + (size_t)(first + e) * 12) <= u32_at(t->map + (size_t)(first + e - 1) * 12)) goto bad;
    }
    for (int i = 1; i < t->ndecomp; i++)
        if (u32_at(t->decomp + (size_t)i * 12) <= u32_at(t->decomp + (size_t)(i - 1) * 12)) goto bad;
    for (int i = 1; i < t->nccc; i++)
        if (u32_at(t->ccc + (size_t)i * 8) <= u32_at(t->ccc + (size_t)(i - 1) * 8)) goto bad;
    for (int i = 1; i < t->npairs; i++) { /* the pair table binary-searches on (left, right) */
        const uint8_t *p = t->pairs + (size_t)i * 12;
        const uint32_t left = u32_at(p), right = u32_at(p + 4);
        const uint32_t was_left = u32_at(p - 12), was_right = u32_at(p - 8);
        if (left < was_left || (left == was_left && right <= was_right)) goto bad;
    }
    for (int i = 0; i < t->nadded; i++) {
        const uint8_t *e = t->added + (size_t)i * 16;
        if ((int)u32_at(e) >= t->n) goto bad;
        if (u32_at(e + 8) > str_bytes || u32_at(e + 12) > str_bytes - u32_at(e + 8) || !u32_at(e + 12)) goto bad;
    }
    if (build_pieces(t, vocab, vocab_bytes)) goto bad;
    if (build_merges(t, data, merge_off, merge_n)) goto bad;
    return t;
bad:
    bpe_free(t);
    return NULL;
}

void bpe_free(bpe *t) {
    if (!t) return;
    free((void *)t->poff);
    free((void *)t->plen);
    free(t->tab);
    free(t->mtab);
    free(t);
}

/* ------------------------------------------------------------------ text buffer */
/* The normalized text: the bytes, the source offset of every byte (for spans) and where a word starts. */
typedef struct {
    uint8_t *b;
    uint32_t *at;
    uint8_t *mark;
    size_t len, cap;
} text;

static int text_room(text *t, size_t extra) {
    if (t->len + extra <= t->cap) return 0;
    size_t cap = t->cap ? t->cap : 256;
    while (cap < t->len + extra) cap *= 2;
    uint8_t *b = (uint8_t *)realloc(t->b, cap);
    if (!b) return -1;
    t->b = b;
    uint32_t *at = (uint32_t *)realloc(t->at, cap * sizeof *at);
    if (!at) return -1;
    t->at = at;
    uint8_t *mark = (uint8_t *)realloc(t->mark, cap);
    if (!mark) return -1;
    t->mark = mark;
    t->cap = cap;
    return 0;
}

static int text_put(text *t, const uint8_t *p, size_t n, uint32_t at, int mark) {
    if (!n) return 0;
    if (text_room(t, n)) return -1;
    memcpy(t->b + t->len, p, n);
    for (size_t i = 0; i < n; i++) {
        t->at[t->len + i] = at;
        t->mark[t->len + i] = 0;
    }
    if (mark) t->mark[t->len] = 1;
    t->len += n;
    return 0;
}

static int text_take(text *t, const text *from) {
    if (text_room(t, from->len)) return -1;
    memcpy(t->b, from->b, from->len);
    memcpy(t->at, from->at, from->len * sizeof *from->at);
    memcpy(t->mark, from->mark, from->len);
    t->len = from->len;
    return 0;
}

static void text_free(text *t) {
    free(t->b);
    free(t->at);
    free(t->mark);
    memset(t, 0, sizeof *t);
}

/* ------------------------------------------------------------------ UTF-8 */
/* The length of the character at p, 1 for a byte that is not part of a valid sequence. */
static size_t char_len(const uint8_t *p, size_t left) {
    const uint8_t c = p[0];
    size_t n = c < 0x80 ? 1 : (c & 0xE0) == 0xC0 ? 2 : (c & 0xF0) == 0xE0 ? 3 : (c & 0xF8) == 0xF0 ? 4 : 1;
    if (n > left) return 1;
    for (size_t i = 1; i < n; i++)
        if ((p[i] & 0xC0) != 0x80) return 1;
    return n;
}

/* The codepoint of a character char_len returned, BPE_RAW + byte for a byte that is not UTF-8. */
static uint32_t char_code(const uint8_t *p, size_t n) {
    if (n == 1) return p[0] < 0x80 ? p[0] : BPE_RAW + p[0];
    uint32_t cp = p[0] & (n == 2 ? 0x1Fu : n == 3 ? 0x0Fu : 0x07u);
    for (size_t i = 1; i < n; i++) cp = (cp << 6) | (p[i] & 0x3Fu);
    return cp;
}

static size_t code_bytes(uint32_t cp, uint8_t *out) {
    if (cp >= BPE_RAW) {
        out[0] = (uint8_t)(cp - BPE_RAW);
        return 1;
    }
    if (cp < 0x80) {
        out[0] = (uint8_t)cp;
        return 1;
    }
    if (cp < 0x800) {
        out[0] = (uint8_t)(0xC0 | (cp >> 6));
        out[1] = (uint8_t)(0x80 | (cp & 0x3F));
        return 2;
    }
    if (cp < 0x10000) {
        out[0] = (uint8_t)(0xE0 | (cp >> 12));
        out[1] = (uint8_t)(0x80 | ((cp >> 6) & 0x3F));
        out[2] = (uint8_t)(0x80 | (cp & 0x3F));
        return 3;
    }
    out[0] = (uint8_t)(0xF0 | (cp >> 18));
    out[1] = (uint8_t)(0x80 | ((cp >> 12) & 0x3F));
    out[2] = (uint8_t)(0x80 | ((cp >> 6) & 0x3F));
    out[3] = (uint8_t)(0x80 | (cp & 0x3F));
    return 4;
}

/* ------------------------------------------------------------------ normalizer ops */
/* The four ANSI escape rewrites as one pass: a colour sequence vanishes, an escaped backslash or a BEL anywhere is a
 * space, an OSC introducer with its number is a space, and any ESC left vanishes. */
static int op_ansi(const text *in, text *out) {
    size_t i = 0;
    while (i < in->len) {
        const uint8_t *p = in->b + i;
        if (p[0] == 0x07) {
            if (text_put(out, (const uint8_t *)" ", 1, in->at[i], in->mark[i])) return -1;
            i++;
            continue;
        }
        if (p[0] != 0x1b) {
            const size_t n = char_len(p, in->len - i);
            if (text_put(out, p, n, in->at[i], in->mark[i])) return -1;
            i += n;
            continue;
        }
        if (i + 1 < in->len && p[1] == '[') {
            size_t k = i + 2;
            while (k < in->len && (in->b[k] == ';' || in->b[k] == ':' || (in->b[k] >= '0' && in->b[k] <= '9'))) k++;
            if (k < in->len && in->b[k] == 'm') {
                i = k + 1;
                continue;
            }
        } else if (i + 1 < in->len && p[1] == '\\') {
            if (text_put(out, (const uint8_t *)" ", 1, in->at[i], in->mark[i])) return -1;
            i += 2;
            continue;
        } else if (i + 1 < in->len && p[1] == ']') {
            size_t k = i + 2;
            while (k < in->len && in->b[k] >= '0' && in->b[k] <= '9') k++;
            if (k < in->len && in->b[k] == ';') k++;
            if (text_put(out, (const uint8_t *)" ", 1, in->at[i], in->mark[i])) return -1;
            i = k;
            continue;
        }
        i++; /* a bare ESC vanishes */
    }
    return 0;
}

/* A range of character-map entries: (codepoint, offset into the string blob, bytes), sorted by codepoint. */
static const uint8_t *map_entry(const bpe *t, uint32_t first, uint32_t count, uint32_t cp) {
    uint32_t lo = 0, hi = count;
    while (lo < hi) {
        const uint32_t mid = lo + (hi - lo) / 2;
        const uint8_t *e = t->map + (size_t)(first + mid) * 12;
        const uint32_t key = u32_at(e);
        if (key < cp) {
            lo = mid + 1;
        } else if (key > cp) {
            hi = mid;
        } else {
            return e;
        }
    }
    return NULL;
}

static int op_map(const bpe *t, uint32_t first, uint32_t count, const text *in, text *out) {
    for (size_t i = 0; i < in->len;) {
        const uint8_t *p = in->b + i;
        const size_t n = char_len(p, in->len - i);
        const uint8_t *e = map_entry(t, first, count, char_code(p, n));
        if (!e) {
            if (text_put(out, p, n, in->at[i], in->mark[i])) return -1;
        } else {
            const uint32_t off = u32_at(e + 4), len = u32_at(e + 8);
            if (off > t->str_bytes || len > t->str_bytes - off) return -1;
            if (text_put(out, t->str + off, len, in->at[i], in->mark[i])) return -1;
        }
        i += n;
    }
    return 0;
}

static int op_space(const bpe *t, const text *in, text *out) {
    for (size_t i = 0; i < in->len;) {
        const uint8_t *p = in->b + i;
        const size_t n = char_len(p, in->len - i);
        if (p[0] == ' ' && n == 1) {
            if (text_put(out, t->repl, t->repl_bytes, in->at[i], 1)) return -1;
        } else if (text_put(out, p, n, in->at[i], in->mark[i])) {
            return -1;
        }
        i += n;
    }
    return 0;
}

/* ------------------------------------------------------------------ NFKC */
typedef struct {
    uint32_t *cp;
    uint32_t *at;
    uint8_t *mark;
    size_t len, cap;
} seq;

static int seq_room(seq *s, size_t extra) {
    if (s->len + extra <= s->cap) return 0;
    size_t cap = s->cap ? s->cap : 256;
    while (cap < s->len + extra) cap *= 2;
    uint32_t *cp = (uint32_t *)realloc(s->cp, cap * sizeof *cp);
    if (!cp) return -1;
    s->cp = cp;
    uint32_t *at = (uint32_t *)realloc(s->at, cap * sizeof *at);
    if (!at) return -1;
    s->at = at;
    uint8_t *mark = (uint8_t *)realloc(s->mark, cap);
    if (!mark) return -1;
    s->mark = mark;
    s->cap = cap;
    return 0;
}

static int seq_push(seq *s, uint32_t cp, uint32_t at, int mark) {
    if (seq_room(s, 1)) return -1;
    s->cp[s->len] = cp;
    s->at[s->len] = at;
    s->mark[s->len] = (uint8_t)(mark ? 1 : 0);
    s->len++;
    return 0;
}

static void seq_free(seq *s) {
    free(s->cp);
    free(s->at);
    free(s->mark);
    memset(s, 0, sizeof *s);
}

/* The NFKD decomposition of one codepoint: (offset into the string blob, bytes), NULL for a composed character. */
static const uint8_t *decomp_of(const bpe *t, uint32_t cp, uint32_t *bytes) {
    uint32_t lo = 0, hi = (uint32_t)t->ndecomp;
    while (lo < hi) {
        const uint32_t mid = lo + (hi - lo) / 2;
        const uint8_t *e = t->decomp + (size_t)mid * 12;
        const uint32_t key = u32_at(e);
        if (key < cp) {
            lo = mid + 1;
        } else if (key > cp) {
            hi = mid;
        } else {
            const uint32_t off = u32_at(e + 4);
            *bytes = u32_at(e + 8);
            if (off > t->str_bytes || *bytes > t->str_bytes - off) return NULL;
            return t->str + off;
        }
    }
    return NULL;
}

/* The canonical combining class of a codepoint, 0 for a starter. */
static uint32_t ccc_of(const bpe *t, uint32_t cp) {
    uint32_t lo = 0, hi = (uint32_t)t->nccc;
    while (lo < hi) {
        const uint32_t mid = lo + (hi - lo) / 2;
        const uint8_t *e = t->ccc + (size_t)mid * 8;
        const uint32_t key = u32_at(e);
        if (key < cp) {
            lo = mid + 1;
        } else if (key > cp) {
            hi = mid;
        } else {
            return u32_at(e + 4);
        }
    }
    return 0;
}

/* The Hangul syllables Unicode composes arithmetically, 0 when the pair is not one. */
static uint32_t hangul_pair(uint32_t a, uint32_t b) {
    if (a >= L_BASE && a < L_BASE + L_COUNT && b >= V_BASE && b < V_BASE + V_COUNT)
        return S_BASE + ((a - L_BASE) * V_COUNT + (b - V_BASE)) * T_COUNT;
    if (a >= S_BASE && a < S_BASE + S_COUNT && (a - S_BASE) % T_COUNT == 0 && b > T_BASE && b < T_BASE + T_COUNT)
        return a + (b - T_BASE);
    return 0;
}

/* The composite of two codepoints, 0 when they do not compose. */
static uint32_t compose_pair(const bpe *t, uint32_t a, uint32_t b) {
    const uint32_t hangul = hangul_pair(a, b);
    if (hangul) return hangul;
    uint32_t lo = 0, hi = (uint32_t)t->npairs;
    while (lo < hi) {
        const uint32_t mid = lo + (hi - lo) / 2;
        const uint8_t *e = t->pairs + (size_t)mid * 12;
        const uint32_t left = u32_at(e), right = u32_at(e + 4);
        if (left < a || (left == a && right < b)) {
            lo = mid + 1;
        } else if (left > a || right > b) {
            hi = mid;
        } else {
            return u32_at(e + 8);
        }
    }
    return 0;
}

/* The Hangul decomposition: 2 or 3 jamo, 0 when the codepoint is not a syllable. */
static int hangul_split(uint32_t cp, uint32_t *out) {
    if (cp < S_BASE || cp >= S_BASE + S_COUNT) return 0;
    const uint32_t s = cp - S_BASE;
    out[0] = L_BASE + s / N_COUNT;
    out[1] = V_BASE + (s % N_COUNT) / T_COUNT;
    out[2] = T_BASE + s % T_COUNT;
    return s % T_COUNT ? 3 : 2;
}

/* Full NFKC: decompose every codepoint, put the marks in canonical order, then compose what Unicode composes. */
static int op_nfkc(const bpe *t, const text *in, text *out) {
    seq s = {0};
    int rc = -1;
    for (size_t i = 0; i < in->len;) {
        const uint8_t *p = in->b + i;
        const size_t n = char_len(p, in->len - i);
        const uint32_t cp = char_code(p, n);
        uint32_t jamo[3];
        const int jn = hangul_split(cp, jamo);
        if (jn) {
            for (int k = 0; k < jn; k++)
                if (seq_push(&s, jamo[k], in->at[i], k ? 0 : in->mark[i])) goto done;
        } else {
            uint32_t bytes = 0;
            const uint8_t *d = decomp_of(t, cp, &bytes);
            if (!d) {
                if (seq_push(&s, cp, in->at[i], in->mark[i])) goto done;
            } else {
                for (size_t k = 0; k < bytes;) {
                    const size_t len = char_len(d + k, bytes - k);
                    if (seq_push(&s, char_code(d + k, len), in->at[i], k ? 0 : in->mark[i])) goto done;
                    k += len;
                }
            }
        }
        i += n;
    }
    for (size_t i = 1; i < s.len; i++) { /* canonical ordering: marks sort by class, stably */
        const uint32_t klass = ccc_of(t, s.cp[i]);
        if (!klass) continue;
        size_t j = i;
        while (j > 0) {
            const uint32_t prev = ccc_of(t, s.cp[j - 1]);
            if (prev <= klass) break;
            const uint32_t cp = s.cp[j];
            s.cp[j] = s.cp[j - 1];
            s.cp[j - 1] = cp;
            const uint32_t at = s.at[j];
            s.at[j] = s.at[j - 1];
            s.at[j - 1] = at;
            const uint8_t mark = s.mark[j];
            s.mark[j] = s.mark[j - 1];
            s.mark[j - 1] = mark;
            j--;
        }
    }
    size_t kept = 0;
    uint32_t prev_klass = 0; /* the class of the last character that stayed, which is what blocks a compose */
    size_t starter = (size_t)-1;
    if (s.len) {
        prev_klass = ccc_of(t, s.cp[0]);
        if (!prev_klass) starter = 0;
        kept = 1;
    }
    for (size_t i = 1; i < s.len; i++) { /* canonical composition */
        const uint32_t cp = s.cp[i];
        const uint32_t klass = ccc_of(t, cp);
        uint32_t composite = 0;
        if (starter != (size_t)-1 && (prev_klass == 0 || prev_klass < klass))
            composite = compose_pair(t, s.cp[starter], cp);
        if (composite) {
            s.cp[starter] = composite;
            continue; /* the composite took the mark's place, so the next mark is not blocked by it */
        }
        if (!klass) starter = kept;
        s.cp[kept] = cp;
        s.at[kept] = s.at[i];
        s.mark[kept] = s.mark[i];
        kept++;
        prev_klass = klass;
    }
    s.len = kept;
    for (size_t i = 0; i < s.len; i++) {
        uint8_t raw[4];
        const size_t n = code_bytes(s.cp[i], raw);
        if (text_put(out, raw, n, s.at[i], s.mark[i])) goto done;
    }
    rc = 0;
done:
    seq_free(&s);
    return rc;
}

/* ------------------------------------------------------------------ words */
typedef struct {
    int *ids;
    uint32_t *spans;
    size_t cap;
    size_t n;
} outbuf;

static void emit(outbuf *o, int id, uint32_t start, uint32_t end) {
    if (o->n < o->cap) {
        o->ids[o->n] = id;
        if (o->spans) {
            o->spans[2 * o->n] = start;
            o->spans[2 * o->n + 1] = end;
        }
    }
    o->n++;
}

typedef struct {
    uint32_t rank;
    uint32_t pos;
} cand;

static int cand_first(const cand *a, const cand *b) {
    return a->rank < b->rank || (a->rank == b->rank && a->pos < b->pos);
}

static void heap_push(cand *heap, size_t *n, uint32_t rank, uint32_t pos) {
    size_t i = (*n)++;
    heap[i].rank = rank;
    heap[i].pos = pos;
    while (i) {
        const size_t up = (i - 1) / 2;
        if (!cand_first(&heap[i], &heap[up])) break;
        const cand swap = heap[i];
        heap[i] = heap[up];
        heap[up] = swap;
        i = up;
    }
}

static cand heap_pop(cand *heap, size_t *n) {
    const cand top = heap[0];
    heap[0] = heap[--(*n)];
    size_t i = 0;
    for (;;) {
        size_t low = i;
        const size_t l = 2 * i + 1, r = l + 1;
        if (l < *n && cand_first(&heap[l], &heap[low])) low = l;
        if (r < *n && cand_first(&heap[r], &heap[low])) low = r;
        if (low == i) break;
        const cand swap = heap[i];
        heap[i] = heap[low];
        heap[low] = swap;
        i = low;
    }
    return top;
}

/* One word through the merges: symbols, then the lowest-ranked pair at a time (leftmost of equal ranks), as the
 * tokenizer library does. */
static int word_encode(const bpe *t, const uint8_t *w, size_t n, outbuf *o, uint32_t start, uint32_t end) {
    if (!n) return 0;
    int rc = -1;
    uint32_t *id = NULL, *key = NULL;
    int32_t *prev = NULL, *next = NULL;
    uint8_t *dead = NULL;
    cand *heap = NULL;
    id = (uint32_t *)malloc(n * sizeof *id);
    key = (uint32_t *)malloc(n * sizeof *key); /* the id of the piece a symbol became, for the merges */
    prev = (int32_t *)malloc(n * sizeof *prev);
    next = (int32_t *)malloc(n * sizeof *next);
    dead = (uint8_t *)calloc(n, 1);
    heap = (cand *)malloc((3 * n + 8) * sizeof *heap);
    if (!id || !key || !prev || !next || !dead || !heap) goto done;
    size_t m = 0;
    for (size_t i = 0; i < n;) {
        const size_t len = char_len(w + i, n - i);
        const int piece = find_piece(t, w + i, len);
        if (piece >= 0) {
            if (!(piece == t->unk && m && id[m - 1] == (uint32_t)t->unk)) id[m++] = (uint32_t)piece;
        } else if (t->flags & BPE_FLAG_BYTE_FALLBACK) {
            for (size_t b = 0; b < len; b++) {
                static const char hex[] = "0123456789ABCDEF";
                char byte_piece[6] = {'<', '0', 'x', hex[w[i + b] >> 4], hex[w[i + b] & 15], '>'};
                int bid = find_piece(t, (const uint8_t *)byte_piece, sizeof byte_piece);
                if (bid < 0) bid = t->unk;
                if (!(bid == t->unk && m && id[m - 1] == (uint32_t)t->unk)) id[m++] = (uint32_t)bid;
            }
        } else if (!(m && id[m - 1] == (uint32_t)t->unk)) {
            id[m++] = (uint32_t)t->unk;
        }
        i += len;
    }
    if (!m) {
        rc = 0;
        goto done;
    }
    size_t heap_n = 0;
    for (size_t i = 0; i < m; i++) {
        key[i] = id[i];
        prev[i] = (int32_t)i - 1;
        next[i] = i + 1 < m ? (int32_t)i + 1 : -1;
        if (i + 1 < m) {
            const int rank = find_merge(t, id[i], id[i + 1]);
            if (rank >= 0) heap_push(heap, &heap_n, (uint32_t)rank, (uint32_t)i);
        }
    }
    while (heap_n) {
        const cand top = heap_pop(heap, &heap_n);
        if (top.pos >= m || dead[top.pos]) continue;
        const int32_t right = next[top.pos];
        if (right < 0 || dead[right]) continue;
        const int rank = find_merge(t, key[top.pos], key[right]);
        if (rank != (int)top.rank) continue; /* a pair that has moved since it was queued */
        const int joined = joined_id(t, key[top.pos], key[right]);
        if (joined < 0) continue;
        key[top.pos] = (uint32_t)joined;
        dead[right] = 1;
        next[top.pos] = next[right];
        if (next[right] >= 0) prev[next[right]] = (int32_t)top.pos;
        if (next[top.pos] >= 0) {
            const int rank_next = find_merge(t, key[top.pos], key[next[top.pos]]);
            if (rank_next >= 0) heap_push(heap, &heap_n, (uint32_t)rank_next, top.pos);
        }
        if (prev[top.pos] >= 0) {
            const int rank_prev = find_merge(t, key[prev[top.pos]], key[top.pos]);
            if (rank_prev >= 0) heap_push(heap, &heap_n, (uint32_t)rank_prev, (uint32_t)prev[top.pos]);
        }
    }
    for (int32_t i = 0; i >= 0; i = next[i]) emit(o, (int)key[i], start, end);
    rc = 0;
done:
    free(id);
    free(key);
    free(prev);
    free(next);
    free(dead);
    free(heap);
    return rc;
}

/* A byte a ModernBERT tokenizer treats as whitespace for the left strip of an added token; the tokenizer library
 * leaves a newline alone. */
static int strip_space(uint32_t cp) {
    return (cp >= 0x09 && cp <= 0x0D) || cp == 0x20 || cp == 0x85 || cp == 0xA0 || cp == 0x1680 ||
           (cp >= 0x2000 && cp <= 0x200A) || cp == 0x2028 || cp == 0x2029 || cp == 0x202F || cp == 0x205F ||
           cp == 0x3000;
}

/* The end of text[from..to) without its trailing whitespace: where an added token with lstrip takes over. */
static size_t strip_tail(const char *text, size_t from, size_t to) {
    const uint8_t *p = (const uint8_t *)text;
    size_t keep = from, i = from;
    while (i < to) {
        const size_t n = char_len(p + i, to - i);
        const uint32_t cp = char_code(p + i, n);
        if (cp != '\n' && !strip_space(cp)) keep = i + n;
        i += n;
    }
    return keep;
}

/* The normalization ops over one chunk of raw text[base..base+len). */
static int normalize(const bpe *t, const char *raw, size_t base, size_t len, text *out) {
    text a = {0}, b = {0};
    int rc = -1;
    for (size_t i = 0; i < len;) {
        const uint8_t *p = (const uint8_t *)raw + base + i;
        const size_t n = char_len(p, len - i);
        if (text_put(&a, p, n, (uint32_t)(base + i), 0)) goto done;
        i += n;
    }
    text *from = &a, *to = &b;
    for (int i = 0; i < t->nops; i++) {
        const uint8_t *op = t->ops + (size_t)i * 16;
        const uint32_t kind = op[0], first = u32_at(op + 4), count = u16_at(op + 2);
        to->len = 0;
        int rc_op;
        switch (kind) {
        case BPE_OP_ANSI: rc_op = op_ansi(from, to); break;
        case BPE_OP_MAP: rc_op = op_map(t, first, count, from, to); break;
        case BPE_OP_NFKC: rc_op = op_nfkc(t, from, to); break;
        default: rc_op = op_space(t, from, to); break;
        }
        if (rc_op) goto done;
        text *swap = from;
        from = to;
        to = swap;
    }
    if (text_take(out, from)) goto done;
    rc = 0;
done:
    text_free(&a);
    text_free(&b);
    return rc;
}

/* Whether the replacement character starts here: every one of them starts a word, whether a space became it or the
 * text carried it. */
static int repl_at(const bpe *t, const uint8_t *p, size_t left) {
    return left >= t->repl_bytes && memcmp(p, t->repl, t->repl_bytes) == 0;
}

/* One chunk of raw text: normalize, put the replacement character in front, split into words, encode each. `base` is
 * the chunk's offset in the text and `limit` the offset just past it. */
static int tokenize_chunk(const bpe *t, const char *raw, size_t base, size_t limit, outbuf *o) {
    text norm = {0};
    int rc = -1;
    if (normalize(t, raw, base, limit - base, &norm)) goto done;
    if (!norm.len) {
        rc = 0;
        goto done;
    }
    if ((t->flags & BPE_FLAG_PREPEND) && (norm.len < t->repl_bytes || memcmp(norm.b, t->repl, t->repl_bytes) != 0)) {
        if (text_room(&norm, t->repl_bytes)) goto done;
        memmove(norm.b + t->repl_bytes, norm.b, norm.len);
        memmove(norm.at + t->repl_bytes, norm.at, norm.len * sizeof *norm.at);
        memmove(norm.mark + t->repl_bytes, norm.mark, norm.len);
        memcpy(norm.b, t->repl, t->repl_bytes);
        for (size_t i = 0; i < t->repl_bytes; i++) {
            norm.at[i] = norm.at[t->repl_bytes];
            norm.mark[i] = 0;
        }
        norm.len += t->repl_bytes;
    }
    size_t at = 0;
    for (size_t i = 1; i <= norm.len; i++) {
        const int split = i == norm.len || ((t->flags & BPE_FLAG_SPLIT) && repl_at(t, norm.b + i, norm.len - i));
        if (!split) continue;
        const uint32_t start = norm.at[at];
        const uint32_t end = i < norm.len ? norm.at[i] : (uint32_t)limit;
        if (word_encode(t, norm.b + at, i - at, o, start, end)) goto done;
        at = i;
    }
    rc = 0;
done:
    text_free(&norm);
    return rc;
}

long bpe_ids(const bpe *t, const char *raw, size_t len, int *ids, size_t cap, uint32_t *spans) {
    if (!t || !raw || (!ids && cap)) return -1;
    if (len > 0xFFFFFFF0u) return -1;
    outbuf o = {ids, spans, cap, 0};
    unsigned char head[256] = {0}; /* which first bytes an added token starts with */
    for (int a = 0; a < t->nadded; a++) {
        const uint8_t *e = t->added + (size_t)a * 16;
        head[t->str[u32_at(e + 8)]] = 1;
    }
    size_t pos = 0;
    while (pos <= len) {
        /* The next added token in the raw text ends this chunk: they match before normalization, leftmost and then
         * longest, because the table is sorted longest first. */
        size_t found = 0, tok = 0;
        int which = -1;
        for (size_t p = pos; p < len && which < 0; p++) {
            if (!head[(unsigned char)raw[p]]) continue;
            for (int a = 0; a < t->nadded; a++) {
                const uint8_t *e = t->added + (size_t)a * 16;
                const uint32_t n = u32_at(e + 12);
                if (n > len - p) continue;
                if (memcmp(raw + p, t->str + u32_at(e + 8), n) == 0) {
                    which = a;
                    found = p;
                    tok = n;
                    break;
                }
            }
        }
        const size_t end = which >= 0 ? found : len;
        size_t from = end;
        if (which >= 0 && (u32_at(t->added + (size_t)which * 16 + 4) & BPE_ADDED_LSTRIP)) from = strip_tail(raw, pos, end);
        if (tokenize_chunk(t, raw, pos, from, &o)) return -1;
        if (which < 0) break;
        emit(&o, (int)u32_at(t->added + (size_t)which * 16), (uint32_t)from, (uint32_t)(found + tok));
        pos = found + tok;
    }
    return (long)o.n;
}
