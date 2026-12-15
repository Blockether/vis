/* SentencePiece unigram tokenizer: the precompiled charsmap normalizer, the metaspace, the Viterbi search over piece
 * scores. See spm.h. The charsmap is a Darts double-array trie over input byte sequences; every leaf holds an offset
 * into the replacement blob, and normalization rewrites the longest match at each byte position, which is what
 * sentencepiece does. No Unicode table and no dependency is needed here. */
#include <math.h>
#include <stdlib.h>
#include <string.h>
#include "spm.h"

#define SPM_META "\xe2\x96\x81" /* U+2581, the metaspace replacement */
#define SPM_META_LEN 3

typedef struct {
    int id;
    const uint8_t *p;
    size_t n;
} spm_added;

struct spm {
    const uint8_t *pieces;
    size_t pieces_bytes;
    const uint8_t **pp; /* piece bytes and length, in id order */
    uint32_t *plen;
    const float *scores;
    int n;
    int unk;
    int flags;
    int maxlen; /* longest piece, bytes */
    int maxkey; /* charsmap key limit: the walk stops there */
    float unk_pen;
    uint32_t *tab; /* open addressing over piece ids (+1, 0 = empty slot) */
    uint32_t tcap;
    uint32_t *units; /* charsmap trie, copied so 4-byte reads stay aligned */
    int nunits;
    const uint8_t *strs;
    size_t strs_bytes;
    spm_added *added;
    int nadded;
};

/* ------------------------------------------------------------------ charsmap */
static uint32_t u32_at(const uint8_t *p) {
    uint32_t v;
    memcpy(&v, p, sizeof v);
    return v;
}

#define TRIE_LEAF(u) (((u) >> 8) & 1)
#define TRIE_VALUE(u) ((u) & 0x7FFFFFFFu)
#define TRIE_LABEL(u) ((u) & 0x800000FFu)
#define TRIE_OFFSET(u) (((u) >> 10) << (((u) & 0x200u) >> 6))

/* Longest rewrite that starts at key[0..len): its length, with the replacement in rep and rlen. 0: none. */
static size_t trie_longest(const spm *s, const uint8_t *key, size_t len, size_t *rlen, const uint8_t **rep) {
    uint32_t node = 0;
    size_t best = 0;
    uint32_t unit = s->units[node];
    node ^= TRIE_OFFSET(unit);
    if (len > (size_t)s->maxkey) len = (size_t)s->maxkey;
    for (size_t i = 0; i < len; i++) {
        node ^= key[i];
        if ((int)node >= s->nunits) break; /* a malformed table must not read past the trie */
        unit = s->units[node];
        if (TRIE_LABEL(unit) != key[i]) break;
        node ^= TRIE_OFFSET(unit);
        if (TRIE_LEAF(unit)) {
            const uint32_t v = TRIE_VALUE(s->units[node]);
            if (v < s->strs_bytes) {
                const uint8_t *p = s->strs + v;
                const uint8_t *z = memchr(p, 0, s->strs_bytes - v);
                if (!z) break;
                best = i + 1;
                *rlen = (size_t)(z - p);
                *rep = p;
            }
        }
    }
    return best;
}

/* Growable bytes plus a map from every output byte to the input offset it came from (for token spans). */
typedef struct {
    uint8_t *b;
    uint32_t *map;
    size_t len, cap;
} buf;

static int buf_put(buf *b, const uint8_t *p, size_t n, uint32_t at) {
    if (b->len + n > b->cap) {
        size_t cap = b->cap ? b->cap : 256;
        while (cap < b->len + n) cap *= 2;
        uint8_t *nb = (uint8_t *)realloc(b->b, cap);
        if (!nb) return -1;
        b->b = nb;
        uint32_t *nm = (uint32_t *)realloc(b->map, cap * sizeof(uint32_t));
        if (!nm) return -1;
        b->map = nm;
        b->cap = cap;
    }
    if (n) memcpy(b->b + b->len, p, n);
    for (size_t i = 0; i < n; i++) b->map[b->len + i] = at;
    b->len += n;
    return 0;
}

/* One UTF-8 character at p: its length in bytes (1 for a stray continuation byte). */
static size_t char_len(const uint8_t *p, size_t left) {
    const uint8_t c = p[0];
    size_t n = c < 0x80 ? 1 : c < 0xE0 ? 2 : c < 0xF0 ? 3 : 4;
    return n <= left ? n : 1;
}

/* The tokenizer's normalizer: the longest charsmap rewrite at each byte, then runs of spaces collapsed into one
 * (the " {2,}" -> " " rule of the XLM-R tokenizer). */
static int norm_apply(const spm *s, const char *text, size_t len, buf *out) {
    const uint8_t *in = (const uint8_t *)text;
    buf raw = {0};
    size_t i = 0;
    while (i < len) {
        size_t rlen = 0;
        const uint8_t *rep = NULL;
        const size_t m = s->units ? trie_longest(s, in + i, len - i, &rlen, &rep) : 0;
        if (m > 0) {
            if (buf_put(&raw, rep, rlen, (uint32_t)i)) goto bad;
            i += m;
            continue;
        }
        const size_t n = char_len(in + i, len - i);
        if (buf_put(&raw, in + i, n, (uint32_t)i)) goto bad;
        i += n;
    }
    for (size_t k = 0; k < raw.len; k++) {
        uint32_t at = raw.map[k];
        if (raw.b[k] == ' ' && k > 0 && raw.b[k - 1] == ' ') {
            continue;
        }
        /* A run of spaces survives as one space placed at the run's last source byte: a token that starts after it
         * (its metaspace) then reports the byte range the tokenizers' alignment does. */
        if (raw.b[k] == ' ' && k + 1 < raw.len && raw.b[k + 1] == ' ') {
            size_t e = k;
            while (e + 1 < raw.len && raw.b[e + 1] == ' ') e++;
            at = raw.map[e];
        }
        if (buf_put(out, raw.b + k, 1, at)) goto bad;
    }
    free(raw.b);
    free(raw.map);
    return 0;
bad:
    free(raw.b);
    free(raw.map);
    return -1;
}

/* ------------------------------------------------------------------ vocabulary */
static uint32_t hash_bytes(const uint8_t *p, size_t n) {
    uint32_t h = 2166136261u;
    for (size_t i = 0; i < n; i++) h = (h ^ p[i]) * 16777619u;
    return h;
}

static int find_piece(const spm *s, const uint8_t *p, size_t n) {
    uint32_t i = hash_bytes(p, n) & (s->tcap - 1);
    for (uint32_t probe = 0; probe < s->tcap; probe++, i = (i + 1) & (s->tcap - 1)) {
        const uint32_t v = s->tab[i];
        if (!v) return -1;
        const int id = (int)v - 1;
        if (s->plen[id] == n && memcmp(s->pp[id], p, n) == 0) return id;
    }
    return -1;
}

static int build_table(spm *s) {
    uint32_t cap = 8;
    while (cap < (uint32_t)s->n * 2u) cap *= 2;
    s->tab = (uint32_t *)calloc(cap, sizeof(uint32_t));
    s->pp = (const uint8_t **)calloc((size_t)s->n, sizeof(*s->pp));
    s->plen = (uint32_t *)calloc((size_t)s->n, sizeof(*s->plen));
    if (!s->tab || !s->pp || !s->plen) return -1;
    s->tcap = cap;
    const uint8_t *p = s->pieces, *end = s->pieces + s->pieces_bytes;
    for (int id = 0; id < s->n; id++) {
        const uint8_t *z = memchr(p, 0, (size_t)(end - p));
        if (!z) return -1;
        const size_t n = (size_t)(z - p);
        s->pp[id] = p;
        s->plen[id] = (uint32_t)n;
        if ((int)n > s->maxlen) s->maxlen = (int)n;
        uint32_t i = hash_bytes(p, n) & (cap - 1);
        while (s->tab[i]) i = (i + 1) & (cap - 1); /* a duplicate piece keeps its first id, as the model does */
        s->tab[i] = (uint32_t)id + 1;
        p = z + 1;
    }
    return 0;
}

spm *spm_new(const uint8_t *pieces, size_t pieces_bytes, int n, const float *scores, const uint8_t *charsmap,
             size_t charsmap_bytes, const uint8_t *added, size_t added_bytes, int flags, int unk) {
    if (!pieces || n < 1 || !scores || unk < 0 || unk >= n) return NULL;
    spm *s = (spm *)calloc(1, sizeof *s);
    if (!s) return NULL;
    s->pieces = pieces;
    s->pieces_bytes = pieces_bytes;
    s->scores = scores;
    s->n = n;
    s->unk = unk;
    s->flags = flags;
    s->maxkey = 64;
    if (build_table(s)) goto bad;
    float min_score = scores[0];
    for (int i = 1; i < n; i++)
        if (scores[i] < min_score) min_score = scores[i];
    s->unk_pen = min_score - 10.f; /* what sentencepiece gives a character no piece covers */
    if (charsmap && charsmap_bytes > 4) {
        const uint32_t bytes = u32_at(charsmap);
        if (bytes >= 4 && (uint64_t)bytes + 4 <= charsmap_bytes && bytes % 4 == 0) {
            s->nunits = (int)(bytes / 4);
            s->units = (uint32_t *)malloc((size_t)bytes);
            if (!s->units) goto bad;
            memcpy(s->units, charsmap + 4, bytes);
            s->strs = charsmap + 4 + bytes;
            s->strs_bytes = charsmap_bytes - 4 - bytes;
        }
    }
    if (added && added_bytes) {
        s->added = (spm_added *)calloc(added_bytes / 3 + 1, sizeof(spm_added));
        if (!s->added) goto bad;
        const uint8_t *p = added, *end = added + added_bytes;
        while (p < end) {
            const uint8_t *nl = memchr(p, '\n', (size_t)(end - p));
            const uint8_t *stop = nl ? nl : end;
            const uint8_t *tab = memchr(p, '\t', (size_t)(stop - p));
            if (tab && tab > p && tab + 1 < stop) {
                int id = 0;
                for (const uint8_t *q = p; q < tab; q++) {
                    if (*q < '0' || *q > '9') {
                        id = -1;
                        break;
                    }
                    id = id * 10 + (*q - '0');
                }
                if (id >= 0 && id < n) {
                    s->added[s->nadded].id = id;
                    s->added[s->nadded].p = tab + 1;
                    s->added[s->nadded].n = (size_t)(stop - tab - 1);
                    s->nadded++;
                }
            }
            p = stop + (nl ? 1 : 0);
        }
        for (int i = 1; i < s->nadded; i++) { /* longest first: the match is the greedy one */
            const spm_added a = s->added[i];
            int j = i - 1;
            while (j >= 0 && s->added[j].n < a.n) {
                s->added[j + 1] = s->added[j];
                j--;
            }
            s->added[j + 1] = a;
        }
    }
    return s;
bad:
    spm_free(s);
    return NULL;
}

void spm_free(spm *s) {
    if (!s) return;
    free(s->pp);
    free(s->plen);
    free(s->tab);
    free(s->units);
    free(s->added);
    free(s);
}

/* ------------------------------------------------------------------ unigram */
/* Viterbi over one word (metaspace prefix included). Pieces go onto `stack` back to front, -1 for an unknown
 * character; returns the count. */
static void viterbi(const spm *s, const uint8_t *w, size_t n, double *best, int *bstart, int *bid, int *stack,
                    int *count) {
    for (size_t i = 0; i <= n; i++) best[i] = -INFINITY;
    best[0] = 0.f;
    for (size_t i = 0; i < n; i++) {
        if (best[i] == -INFINITY) continue;
        const size_t top = (size_t)s->maxlen < n - i ? (size_t)s->maxlen : n - i;
        for (size_t len = 1; len <= top; len++) {
            const int id = find_piece(s, w + i, len);
            if (id < 0) continue;
            const double v = best[i] + (double)s->scores[id];
            if (v > best[i + len]) {
                best[i + len] = v;
                bstart[i + len] = (int)i;
                bid[i + len] = id;
            }
        }
        const size_t c = char_len(w + i, n - i);
        const size_t j = i + c <= n ? i + c : n;
        const double v = best[i] + (double)s->unk_pen; /* one unknown piece per character: a real piece wins */
        if (v > best[j]) {
            best[j] = v;
            bstart[j] = (int)i;
            bid[j] = -1;
        }
    }
    int k = 0;
    for (size_t i = n; i > 0;) {
        const int st = bstart[i];
        stack[k++] = bid[i];
        i = (size_t)st;
    }
    *count = k;
}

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

/* Tokenizes one chunk of raw text: normalize, metaspace, Viterbi, emit. `base` is the chunk's offset in the text. */
static int tokenize_chunk(const spm *s, const char *text, size_t len, size_t base, outbuf *o) {
    buf norm = {0};
    int rc = -1;
    size_t wcap = 0;
    uint8_t *w = NULL;
    double *best = NULL;
    int *bstart = NULL, *bid = NULL, *stack = NULL;
    if (norm_apply(s, text, len, &norm)) goto done;
    const size_t n = norm.len;
    /* Every space starts a word. Without a WhitespaceSplit the leading empty word is dropped (the metaspace prefix
     * covers it) and a trailing space is a word of its own, so it becomes a bare U+2581. */
    size_t i = 0;
    while (i <= n) {
        size_t seg = i;
        while (seg < n && norm.b[seg] != ' ') seg++;
        const size_t seg_len = seg - i;
        /* A WhitespaceSplit drops every empty word. Metaspace alone drops only the leading one, so a trailing space
         * stays a bare U+2581. */
        const int keep = seg_len > 0 || ((s->flags & SPM_WS_SPLIT) == 0 && i > 0);
        if (keep) {
            const size_t wn = seg_len + SPM_META_LEN;
            if (wn + 1 > wcap) {
                wcap = wn + 1;
                uint8_t *nw = (uint8_t *)realloc(w, wcap);
                if (!nw) goto done;
                w = nw;
                double *nb = (double *)realloc(best, wcap * sizeof(double));
                if (!nb) goto done;
                best = nb;
                int *ns = (int *)realloc(bstart, wcap * sizeof(int));
                if (!ns) goto done;
                bstart = ns;
                int *ni = (int *)realloc(bid, wcap * sizeof(int));
                if (!ni) goto done;
                bid = ni;
                int *nk = (int *)realloc(stack, wcap * sizeof(int));
                if (!nk) goto done;
                stack = nk;
            }
            memcpy(w, SPM_META, SPM_META_LEN);
            if (seg_len) memcpy(w + SPM_META_LEN, norm.b + i, seg_len);
            int count = 0;
            viterbi(s, w, wn, best, bstart, bid, stack, &count);
            /* word byte k < 3 is the synthetic metaspace; k >= 3 is normalized byte i + (k - 3) */
            /* The synthetic metaspace of a word that follows a space belongs to the space (what the tokenizers'
             * offsets report), unless a WhitespaceSplit already cut the space off; the prefix of the first word
             * belongs to nothing. */
            const uint32_t head_at = i > 0 && (s->flags & SPM_WS_SPLIT) == 0 ? norm.map[i - 1]
                                    : seg_len ? norm.map[i]
                                    : seg < n ? norm.map[seg]
                                              : (uint32_t)len;
            const uint32_t tail_at = seg < n ? norm.map[seg] : (uint32_t)len;
            int off = 0;
            int prev_unk = 0;
            for (int k = count - 1; k >= 0; k--) {
                const int raw = stack[k];
                const int before = off;
                off += raw < 0 ? 1 : (int)s->plen[raw];
                if (raw < 0 && prev_unk) continue; /* one <unk> per run of unknown characters */
                prev_unk = raw < 0;
                const uint32_t a = before < SPM_META_LEN ? head_at : norm.map[i + (size_t)(before - SPM_META_LEN)];
                const uint32_t b = off < 3 ? head_at : (off - 3 < (int)seg_len ? norm.map[i + (size_t)(off - 3)] : tail_at);
                emit(o, raw < 0 ? s->unk : raw, base + a, base + b);
            }
        }
        if (seg >= n) break;
        i = seg + 1;
    }
    rc = 0;
done:
    free(w);
    free(best);
    free(bstart);
    free(bid);
    free(stack);
    free(norm.b);
    free(norm.map);
    return rc;
}

long spm_ids(const spm *s, const char *text, size_t len, int *ids, size_t cap, uint32_t *spans) {
    if (!s || !text || (!ids && cap)) return -1;
    if (len > 0xFFFFFFF0u) return -1;
    outbuf o = {ids, spans, cap, 0};
    size_t pos = 0;
    while (pos <= len) {
        /* The next added token in the raw text ends this chunk (they match before normalization). */
        size_t at = 0, tok = 0;
        int which = -1;
        for (size_t p = pos; p < len && which < 0; p++)
            for (int a = 0; a < s->nadded; a++) {
                if (s->added[a].n > len - p) continue;
                if (memcmp((const uint8_t *)text + p, s->added[a].p, s->added[a].n) == 0) {
                    which = a;
                    at = p;
                    tok = s->added[a].n;
                    break;
                }
            }
        const size_t end = which >= 0 ? at : len;
        if (tokenize_chunk(s, text + pos, end - pos, pos, &o)) return -1;
        if (which < 0) break;
        emit(&o, s->added[which].id, (uint32_t)at, (uint32_t)(at + tok));
        pos = at + tok;
    }
    return (long)o.n;
}
