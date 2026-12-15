/* BERT and ModernBERT text classifiers. The tokenizer and encoder come from the VBRT file.
 * BERT uses absolute positions and post-LN blocks. ModernBERT uses rotary positions,
 * local and global attention, pre-LN blocks and a gated feed-forward layer.
 * The result is the highest score over up to maxwin evenly spaced token windows.
 * The file is a 'VBRT' container (tools/convert_bert.py) with the same header, directory and quantized matrix layout
 * as the speech models, so weights are used in place: one 14 MB int8 model scores any number of texts from any number
 * of threads at once (all mutable state is per call; the model itself never changes after load).
 * Activations are f32; every matrix product goes through the kernel table of internal.h (int8 sdot on arm64,
 * AVX-VNNI / AVX2 on x86, portable scalar elsewhere). */
#include <math.h>
#include <stdlib.h>
#include <string.h>
#ifndef TSTT_NO_STDIO
#include <stdarg.h>
#include <stdio.h>
#endif
#include "bert.h"
#include "bpe.h"
#include "internal.h"
#include "spm.h"
#include "simd.h"
#include "tstt.h"

#define BERT_MAXL 24       /* layers */
#define BERT_MAX_WINDOWS 64

typedef struct {
    const float *g, *b;
} bln;
typedef struct {
    mat_t w;
    const float *b;
} blin;
typedef struct {
    bln att_ln, out_ln;
    blin q, k, v, o, f1, f2;
} blayer;

struct vis_bert {
    int err; /* set on the first load error */
    const uint8_t *base;
    size_t size;
    void *image; /* the file read by vis_bert_load, freed with the model */
    void **owned; /* heap copies: int8 row sums */
    int n_owned;
    const tstt_kernels *k;
    const tdir_t *dir;
    int n_tensors;
    int L, d, H, dh, dff, V, P, ntype, pooler, win, stride, maxwin;
    int unk, cls, sep, pad, tokflags;
    float eps;
    const tdir_t *ew, *ep, *et;
    bln eln, final_ln, head_ln;
    int modern, interval, radius;
    float *rope[2]; /* shared cos/sin tables for global and local heads */
    bpe *bp;
    blayer l[BERT_MAXL];
    blin pool, head;
    bert_tok *tok; /* WordPiece */
    spm *sp;       /* or the SentencePiece unigram tokenizer */
#ifndef TSTT_NO_STDIO
    char info[256];
#endif
};

#ifndef TSTT_NO_STDIO
static void fail(vis_bert *b, const char *fmt, ...) {
    if (!b->err) { /* the first error only: later ones are usually consequences */
        va_list ap;
        va_start(ap, fmt);
        fputs("vis_bert: ", stderr);
        vfprintf(stderr, fmt, ap);
        fputc('\n', stderr);
        va_end(ap);
    }
    b->err = 1;
}
#else
static void fail(vis_bert *b, const char *fmt, ...) {
    (void)fmt;
    b->err = 1;
}
#endif

static void *own(vis_bert *b, size_t n) {
    void *p = malloc(n ? n : 1);
    void **o = p ? (void **)realloc(b->owned, sizeof(void *) * (size_t)(b->n_owned + 1)) : NULL;
    if (!o) {
        free(p);
        fail(b, "out of memory");
        return NULL;
    }
    b->owned = o;
    b->owned[b->n_owned++] = p;
    return p;
}

/* ------------------------------------------------------------------ loading */
static int in_file(const vis_bert *b, uint64_t off, uint64_t n) { return off <= b->size && n <= b->size - off; }

static const tdir_t *find(const vis_bert *b, const char *name) {
    for (int i = 0; i < b->n_tensors; i++)
        if (strncmp(b->dir[i].name, name, 64) == 0) return &b->dir[i];
    return NULL;
}

static const float *f32_tensor(vis_bert *b, const char *name, uint64_t count, int optional) {
    const tdir_t *t = find(b, name);
    if (!t) {
        if (!optional) fail(b, "missing tensor %s", name);
        return NULL;
    }
    if (t->dtype != DT_F32 || t->ndim != 1 || t->shape[0] != count || t->nbytes != count * 4 || t->offset % 4 || !in_file(b, t->offset, t->nbytes)) {
        fail(b, "%s: expected %llu f32 values", name, (unsigned long long)count);
        return NULL;
    }
    return (const float *)(b->base + t->offset);
}

/* W[N][K] as f32, or int8 with one f32 scale per row (what tools/convert_bert.py writes). */
static mat_t bmat(vis_bert *b, const char *name, int N, int K) {
    mat_t w;
    memset(&w, 0, sizeof w);
    const tdir_t *t = find(b, name);
    if (!t) {
        fail(b, "missing matrix %s", name);
        return w;
    }
    if (t->ndim != 2 || (int)t->shape[0] != N || (int)t->shape[1] != K) {
        fail(b, "%s: shape %ux%u, expected %dx%d", name, t->shape[0], t->ndim > 1 ? t->shape[1] : 1, N, K);
        return w;
    }
    if (t->offset % 64 || !in_file(b, t->offset, t->nbytes)) {
        fail(b, "%s: data outside the file or not 64-byte aligned", name);
        return w;
    }
    w.N = N;
    w.K = K;
    w.G = K;
    if (t->dtype == DT_F32) {
        if (t->nbytes != (uint64_t)N * (uint64_t)K * 4 || K % 4) {
            fail(b, "%s: bad f32 block or K=%d not a multiple of 4", name, K);
            return w;
        }
        w.f = (const float *)(b->base + t->offset);
        return w;
    }
    if (t->dtype != DT_I8 || (int)t->group != K || K % 16) {
        fail(b, "%s: expected f32, or int8 with one scale per row and K=%d a multiple of 16", name, K);
        return w;
    }
    if (t->nbytes != (uint64_t)N * (uint64_t)K || t->scale_nbytes != 4ull * (uint64_t)N || t->scale_offset % 64 ||
        !in_file(b, t->scale_offset, t->scale_nbytes)) {
        fail(b, "%s: bad int8 block", name);
        return w;
    }
    w.q = (const int8_t *)(b->base + t->offset);
    w.s = (const float *)(b->base + t->scale_offset);
    if (b->k->gemm_q8u) { /* AVX-VNNI runs unsigned activations: the row sums (4 bytes per row) */
        int32_t *ws = (int32_t *)own(b, sizeof(int32_t) * (size_t)N);
        if (!ws) return w;
        tstt_row_sums(w.q, N, K, ws);
        w.wsum = ws;
    }
    return w;
}

static blin blinear(vis_bert *b, const char *prefix, int N, int K) {
    char a[96], c[96];
    blin l;
    snprintf(a, sizeof a, "%s.w", prefix);
    snprintf(c, sizeof c, "%s.b", prefix);
    l.w = bmat(b, a, N, K);
    l.b = f32_tensor(b, c, (uint64_t)N, b->modern && strcmp(prefix, "head") != 0);
    return l;
}

static bln blayernorm(vis_bert *b, const char *prefix, int d) {
    char a[96], c[96];
    bln l;
    snprintf(a, sizeof a, "%s.g", prefix);
    snprintf(c, sizeof c, "%s.b", prefix);
    l.g = f32_tensor(b, a, (uint64_t)d, 0);
    l.b = f32_tensor(b, c, (uint64_t)d, b->modern);
    return l;
}

/* An embedding table [rows][d]: f32, or int8 with one scale per row. */
static void check_emb(vis_bert *b, const tdir_t *t, int rows, const char *name) {
    if (!t) {
        fail(b, "missing tensor %s", name);
        return;
    }
    if (t->ndim != 2 || (int)t->shape[0] < rows || (int)t->shape[1] != b->d || t->offset % 64 ||
        !in_file(b, t->offset, t->nbytes)) {
        fail(b, "%s: bad shape or offset", name);
        return;
    }
    if (t->dtype == DT_F32) {
        if (t->nbytes != (uint64_t)t->shape[0] * (uint64_t)b->d * 4) fail(b, "%s: bad f32 block", name);
    } else if (t->dtype == DT_I8) {
        if ((int)t->group != b->d || t->nbytes != (uint64_t)t->shape[0] * (uint64_t)b->d ||
            t->scale_nbytes != 4ull * t->shape[0] || t->scale_offset % 64 || !in_file(b, t->scale_offset, t->scale_nbytes))
            fail(b, "%s: bad int8 block", name);
    } else {
        fail(b, "%s: expected f32 or int8", name);
    }
}

static vis_bert *init(vis_bert *b) {
    const uint8_t *p = b->base;
    b->k = tstt_pick_kernels(0);
    if (b->size < HDR_SIZE || memcmp(p, "VBRT", 4) != 0) {
        fail(b, "not a vis-inference-c BERT model");
        return NULL;
    }
    uint32_t hdr[18];
    memcpy(hdr, p + 4, sizeof hdr);
    if (hdr[0] != 1) {
        fail(b, "unsupported version %u", hdr[0]);
        return NULL;
    }
    b->L = (int)hdr[2];
    b->d = (int)hdr[3];
    b->H = (int)hdr[4];
    b->dff = (int)hdr[5];
    b->V = (int)hdr[6];
    b->P = (int)hdr[7];
    b->ntype = (int)hdr[8];
    b->pooler = (int)hdr[9];
    b->win = (int)hdr[10];
    b->stride = (int)hdr[11];
    b->maxwin = (int)hdr[12];
    b->unk = (int)hdr[13];
    b->cls = (int)hdr[14];
    b->sep = (int)hdr[15];
    b->pad = (int)hdr[16];
    b->tokflags = (int)hdr[17];
    b->modern = b->pooler >= 2;
    b->dh = b->H > 0 ? b->d / b->H : 0;
    if (b->L < 1 || b->L > BERT_MAXL || b->d < 16 || b->d > 4096 || b->H < 1 || b->d % b->H != 0 || b->dh % 4 != 0 ||
        b->dff < 16 || b->V < 1 || b->P < 1 || b->ntype < 1 || b->ntype > 2 || b->pooler < 0 || b->pooler > 3 || b->win < 3 || b->win > b->P ||
        b->dff > 32768 || b->V > 1048576 || (b->modern && (b->ntype != 1 || b->tokflags != 64)) ||
        b->win > 1024 || b->stride < 1 || b->stride > b->win || b->maxwin < 1 || b->maxwin > BERT_MAX_WINDOWS ||
        b->unk < 0 || b->unk >= b->V || b->cls < 0 || b->cls >= b->V || b->sep < 0 || b->sep >= b->V) {
        fail(b, "bad hyper-parameters");
        return NULL;
    }
    if ((b->tokflags & BERT_TOK_STRIP_ACCENTS) && !(b->tokflags & BERT_TOK_LOWER)) {
        fail(b, "a tokenizer that strips accents must lowercase as well");
        return NULL;
    }
    const uint32_t n = hdr[1];
    if (n == 0 || n > 4096 || (uint64_t)HDR_SIZE + (uint64_t)n * 128 > b->size) {
        fail(b, "bad tensor count %u", n);
        return NULL;
    }
    b->dir = (const tdir_t *)(p + HDR_SIZE);
    b->n_tensors = (int)n;
    for (int i = 0; i < b->n_tensors; i++) {
        const tdir_t *t = &b->dir[i];
        if (!memchr(t->name, 0, 64) || t->dtype > DT_F16 || t->ndim < 1 || t->ndim > 4 || t->offset % 64 ||
            !in_file(b, t->offset, t->nbytes)) {
            fail(b, "bad tensor directory entry %d", i);
            return NULL;
        }
    }
    b->ew = find(b, "e.word");
    b->ep = find(b, "e.pos");
    b->et = find(b, "e.type");
    check_emb(b, b->ew, b->V, "e.word");
    if (!b->modern) check_emb(b, b->ep, b->P, "e.pos");
    if (b->ntype > 1) check_emb(b, b->et, b->ntype, "e.type");
    b->eln = blayernorm(b, "e.ln", b->d);
    const float *eps = f32_tensor(b, "cfg.eps", 1, 0);
    b->eps = eps ? eps[0] : 1e-12f;
    if (b->modern) {
        const float *cfg = f32_tensor(b, "cfg.modern", 4, 0);
        if (!cfg || !(cfg[2] >= 1 && cfg[2] <= 256 && cfg[3] >= 1 && cfg[3] <= 8192) ||
            truncf(cfg[2]) != cfg[2] || truncf(cfg[3]) != cfg[3]) return NULL;
        b->interval = (int)cfg[2];
        b->radius = (int)cfg[3];
        for (int j = 0; j < 2; j++) {
            if (!(cfg[j] >= 1 && cfg[j] <= 1e10f)) return NULL;
            float *table = own(b, sizeof(float) * (size_t)b->win * b->dh);
            if (!table) return NULL;
            b->rope[j] = table;
            for (int k = 0; k < b->dh / 2; k++) {
                const float freq = powf(cfg[j], -2.f * (float)k / (float)b->dh);
                for (int t = 0; t < b->win; t++) {
                    table[t * b->dh + k] = cosf((float)t * freq);
                    table[t * b->dh + k + b->dh / 2] = sinf((float)t * freq);
                }
            }
        }
        b->final_ln = blayernorm(b, "final.ln", b->d);
        b->head_ln = blayernorm(b, "head.ln", b->d);
    }
    for (int i = 0; i < b->L && !b->err; i++) {
        char pre[64];
        snprintf(pre, sizeof pre, "l%d", i);
        char nm[96];
        snprintf(nm, sizeof nm, "%s.att.ln", pre);
        if (!b->modern || i) b->l[i].att_ln = blayernorm(b, nm, b->d);
        snprintf(nm, sizeof nm, "%s.out.ln", pre);
        b->l[i].out_ln = blayernorm(b, nm, b->d);
        snprintf(nm, sizeof nm, "%s.att.q", pre);
        b->l[i].q = blinear(b, nm, b->d, b->d);
        snprintf(nm, sizeof nm, "%s.att.k", pre);
        b->l[i].k = blinear(b, nm, b->d, b->d);
        snprintf(nm, sizeof nm, "%s.att.v", pre);
        b->l[i].v = blinear(b, nm, b->d, b->d);
        snprintf(nm, sizeof nm, "%s.att.o", pre);
        b->l[i].o = blinear(b, nm, b->d, b->d);
        snprintf(nm, sizeof nm, "%s.ffn.1", pre);
        b->l[i].f1 = blinear(b, nm, b->modern ? 2 * b->dff : b->dff, b->d);
        snprintf(nm, sizeof nm, "%s.ffn.2", pre);
        b->l[i].f2 = blinear(b, nm, b->d, b->dff);
    }
    if (b->pooler) {
        b->pool = blinear(b, "head.pool", b->d, b->d);
    }
    b->head = blinear(b, "head", 1, b->d);
    const tdir_t *vt = find(b, b->modern ? "bpe.data" : "vocab");
    if (!vt || vt->dtype != DT_BYTES || vt->ndim != 1 || vt->nbytes < 2 || vt->offset % 64 ||
        !in_file(b, vt->offset, vt->nbytes)) {
        fail(b, "missing or bad vocab");
        return NULL;
    }
    if (b->modern) {
        b->bp = bpe_new(b->base + vt->offset, (size_t)vt->nbytes, b->V, b->unk);
        if (!b->bp) return NULL;
    } else if (b->tokflags & BERT_TOK_SPM) {
        const tdir_t *st = find(b, "spm.scores");
        if (!st || st->dtype != DT_F32 || st->ndim != 1 || (int)st->shape[0] != b->V || st->offset % 64 ||
            !in_file(b, st->offset, st->nbytes)) {
            fail(b, "missing or bad spm.scores");
            return NULL;
        }
        const tdir_t *nm = find(b, "spm.norm");
        const tdir_t *ad = find(b, "spm.added");
        const uint8_t *nb = NULL, *ab = NULL;
        size_t nn = 0, an = 0;
        if (nm && nm->dtype == DT_BYTES && in_file(b, nm->offset, nm->nbytes)) {
            nb = b->base + nm->offset;
            nn = (size_t)nm->nbytes;
        }
        if (ad && ad->dtype == DT_BYTES && in_file(b, ad->offset, ad->nbytes)) {
            ab = b->base + ad->offset;
            an = (size_t)ad->nbytes;
        }
        const int ws = (b->tokflags & BERT_TOK_SPM_WS) ? SPM_WS_SPLIT : 0;
        b->sp = spm_new((const uint8_t *)(b->base + vt->offset), (size_t)vt->nbytes, b->V,
                        (const float *)(b->base + st->offset), nb, nn, ab, an, ws, b->unk);
        if (!b->sp) {
            fail(b, "malformed SentencePiece vocabulary");
            return NULL;
        }
    } else {
        b->tok = bert_tok_new((const char *)(b->base + vt->offset), (size_t)vt->nbytes, b->tokflags, b->unk);
        if (!b->tok) {
            fail(b, "malformed vocab");
            return NULL;
        }
    }
#ifndef TSTT_NO_STDIO
    snprintf(b->info, sizeof b->info, "bert %d layers, d=%d, %d heads, dff=%d, vocab %d, window %d/%d, %s",
             b->L, b->d, b->H, b->dff, b->V, b->win, b->stride, b->k->name);
#endif
    return b->err ? NULL : b;
}

vis_bert *vis_bert_load_from_memory(const void *buf, size_t size) {
    if (!buf || ((uintptr_t)buf & 63) != 0) {
#ifndef TSTT_NO_STDIO
        fputs("vis_bert: buffer is NULL or not 64-byte aligned\n", stderr);
#endif
        return NULL;
    }
    vis_bert *b = (vis_bert *)calloc(1, sizeof *b);
    if (!b) return NULL;
    b->base = (const uint8_t *)buf;
    b->size = size;
    if (!init(b)) {
        vis_bert_free(b);
        return NULL;
    }
    return b;
}

vis_bert *vis_bert_load(const char *path) {
    if (!path) return NULL;
#ifndef TSTT_NO_STDIO
    FILE *f = fopen(path, "rb");
    if (!f) {
        fprintf(stderr, "vis_bert: cannot open %s\n", path);
        return NULL;
    }
    if (fseek(f, 0, SEEK_END) != 0) {
        fclose(f);
        return NULL;
    }
    const long end = ftell(f);
    if (end <= 0 || fseek(f, 0, SEEK_SET) != 0) {
        fclose(f);
        return NULL;
    }
    uint8_t *raw = (uint8_t *)malloc((size_t)end + 63);
    if (!raw || fread(raw, 1, (size_t)end, f) != (size_t)end) {
        free(raw);
        fclose(f);
        return NULL;
    }
    fclose(f);
    const uintptr_t aligned = ((uintptr_t)raw + 63) & ~(uintptr_t)63;
    vis_bert *b = vis_bert_load_from_memory((const void *)aligned, (size_t)end);
    if (!b) {
        free(raw);
        return NULL;
    }
    b->image = raw; /* kept alive as long as the model: the weights are used in place */
    return b;
#else
    (void)path;
    return NULL;
#endif
}

void vis_bert_free(vis_bert *b) {
    if (!b) return;
    bert_tok_free(b->tok);
    spm_free(b->sp);
    bpe_free(b->bp);
    for (int i = 0; i < b->n_owned; i++) free(b->owned[i]);
    free(b->owned);
    free(b->image);
    free(b);
}

const char *vis_bert_info(const vis_bert *b) {
#ifndef TSTT_NO_STDIO
    return b ? b->info : "";
#else
    (void)b;
    return "bert";
#endif
}

/* ------------------------------------------------------------------ tokenizer */
long vis_bert_tokenize(const vis_bert *b, const char *text, size_t len, int *ids, size_t cap, uint32_t *spans) {
    if (!b || !text) return -1;
    if (b->bp) return bpe_ids(b->bp, text, len, ids, cap, spans);
    if (b->sp) return spm_ids(b->sp, text, len, ids, cap, spans);
    return bert_tok_ids(b->tok, text, len, ids, cap, spans);
}

/* ------------------------------------------------------------------ forward pass */
/* The [CLS] row and the head: logits -> probability. */
static float sigmoidf_(float x) { return 1.f / (1.f + tstt_fexp(-x)); }

static void emb_row(const vis_bert *b, const tdir_t *t, int row, float *out) {
    const int d = b->d;
    if (t->dtype == DT_F32) {
        memcpy(out, (const float *)(b->base + t->offset) + (size_t)row * d, sizeof(float) * (size_t)d);
        return;
    }
    const int8_t *q = (const int8_t *)(b->base + t->offset) + (size_t)row * d;
    const float s = ((const float *)(b->base + t->scale_offset))[row];
    const vf vs = vf_set1(s);
    int k = 0;
    for (; k + 4 <= d; k += 4) {
        const int32_t v0 = q[k], v1 = q[k + 1], v2 = q[k + 2], v3 = q[k + 3];
        const float f[4] = {(float)v0, (float)v1, (float)v2, (float)v3};
        vf_store(out + k, vf_mul(vs, vf_load(f)));
    }
    for (; k < d; k++) out[k] = (float)q[k] * s;
}

/* Layer norm with the model's epsilon (1e-12 for BERT, unlike the speech models' 1e-5). */
static void ln_rows(const float *x, int T, int D, const bln *l, float eps, float *out) {
    for (int m = 0; m < T; m++) {
        const float *r = x + (size_t)m * D;
        float *o = out + (size_t)m * D;
        vf s0 = vf_zero(), s1 = vf_zero(), s2 = vf_zero(), s3 = vf_zero();
        int k = 0;
        for (; k + 16 <= D; k += 16) {
            s0 = vf_add(s0, vf_load(r + k));
            s1 = vf_add(s1, vf_load(r + k + 4));
            s2 = vf_add(s2, vf_load(r + k + 8));
            s3 = vf_add(s3, vf_load(r + k + 12));
        }
        for (; k + 4 <= D; k += 4) s0 = vf_add(s0, vf_load(r + k));
        float sum = vf_sum(vf_add(vf_add(s0, s1), vf_add(s2, s3)));
        for (; k < D; k++) sum += r[k];
        const float mean = sum / (float)D;
        const vf vm = vf_set1(mean);
        s0 = s1 = s2 = s3 = vf_zero();
        k = 0;
        for (; k + 16 <= D; k += 16) {
            const vf d0 = vf_sub(vf_load(r + k), vm), d1 = vf_sub(vf_load(r + k + 4), vm);
            const vf d2 = vf_sub(vf_load(r + k + 8), vm), d3 = vf_sub(vf_load(r + k + 12), vm);
            s0 = vf_fma(s0, d0, d0);
            s1 = vf_fma(s1, d1, d1);
            s2 = vf_fma(s2, d2, d2);
            s3 = vf_fma(s3, d3, d3);
        }
        for (; k + 4 <= D; k += 4) {
            const vf d0 = vf_sub(vf_load(r + k), vm);
            s0 = vf_fma(s0, d0, d0);
        }
        float var = vf_sum(vf_add(vf_add(s0, s1), vf_add(s2, s3)));
        for (; k < D; k++) var += (r[k] - mean) * (r[k] - mean);
        const float inv = 1.f / sqrtf(var / (float)D + eps);
        k = 0;
        for (; k + 4 <= D; k += 4)
            vf_store(o + k, vf_fma(l->b ? vf_load(l->b + k) : vf_zero(), vf_mul_s(vf_sub(vf_load(r + k), vm), inv), vf_load(l->g + k)));
        for (; k < D; k++) o[k] = (r[k] - mean) * inv * l->g[k] + (l->b ? l->b[k] : 0.f);
    }
}

/* gelu(x) = 0.5 x (1 + erf(x / sqrt(2))), with erf by the Abramowitz-Stegun 7.1.26 rational form (~1e-7 absolute).
 * Written as 0.5 (x + |x| erf(|x| / sqrt(2))) so the odd symmetry needs no sign test. */
static void gelu_rows(float *x, int n) {
    const vf half = vf_set1(0.5f), c = vf_set1(0.70710678118654752f), one = vf_set1(1.f);
    int i = 0;
    for (; i + 4 <= n; i += 4) {
        const vf v = vf_load(x + i);
        const vf a = vf_mul(vf_abs(v), c);
        const vf t = vf_div(one, vf_fma_s(one, a, 0.3275911f));
        vf p = vf_set1(1.061405429f); /* a5 + t (a4 + t (a3 + t (a2 + t a1))) */
        p = vf_fma(vf_set1(-1.453152027f), t, p);
        p = vf_fma(vf_set1(1.421413741f), t, p);
        p = vf_fma(vf_set1(-0.284496736f), t, p);
        p = vf_fma(vf_set1(0.254829592f), t, p);
        const vf e = vf_sub(one, vf_mul(vf_mul(p, t), vf_exp(vf_sub(vf_zero(), vf_mul(a, a)))));
        vf_store(x + i, vf_mul(half, vf_add(v, vf_mul(vf_abs(v), e))));
    }
    for (; i < n; i++) {
        const float a = fabsf(x[i]) * 0.70710678f;
        const float t = 1.f / (1.f + 0.3275911f * a);
        float p = 1.061405429f;
        p = p * t - 1.453152027f;
        p = p * t + 1.421413741f;
        p = p * t - 0.284496736f;
        p = p * t + 0.254829592f;
        const float e = 1.f - p * t * expf(-a * a);
        x[i] = 0.5f * (x[i] + fabsf(x[i]) * e);
    }
}

/* Softmax in place over one row, on the table's exp. */
static void softmax_row(float *s, int T) {
    float mx = s[0];
    for (int j = 1; j < T; j++) mx = s[j] > mx ? s[j] : mx;
    const vf vm = vf_set1(mx);
    vf acc = vf_zero();
    int j = 0;
    for (; j + 4 <= T; j += 4) {
        const vf e = vf_exp(vf_sub(vf_load(s + j), vm));
        vf_store(s + j, e);
        acc = vf_add(acc, e);
    }
    float sum = vf_sum(acc);
    for (; j < T; j++) {
        s[j] = tstt_fexp(s[j] - mx);
        sum += s[j];
    }
    const float inv = 1.f / sum;
    for (j = 0; j + 4 <= T; j += 4) vf_store(s + j, vf_mul_s(vf_load(s + j), inv));
    for (; j < T; j++) s[j] *= inv;
}

typedef struct {
    float *x, *y, *q, *k, *v, *tmp, *ctx, *ffn; /* [T][d] (x, y, q, k, v, tmp, ctx) and [T][dff] */
    float *qh, *kh, *vh, *ch;                   /* one attention head: [T][dh] */
    float *vt;                                  /* V transposed for the value mix: [dh][t4] */
    float *s;                                   /* attention scores, [T][t4] */
    float *hs;                                  /* the pooler output and the logit: [2][d] */
    tstt_ctx ctx_engine;
} bwork;

static float *take(float **p, size_t n) {
    float *r = *p;
    *p += (n + 7) & ~(size_t)7;
    return r;
}

/* Work memory for one call: 4.8 MB for a 256-token window, freed at the end (so concurrent calls are independent). */
static void *work_new(const vis_bert *b, int T, bwork *w) {
    const size_t d = (size_t)b->d, dh = (size_t)b->dh, dff = (size_t)b->dff * (b->modern ? 2u : 1u), row = (size_t)T * d;
    const int t4 = (T + 3) & ~3;
    const size_t n = 7 * row + (size_t)T * dff + 3 * (size_t)t4 * dh + (size_t)T * dh + dh * (size_t)t4 +
                     (size_t)T * (size_t)t4 + 2 * d + 64;
    float *p = (float *)malloc(sizeof(float) * n);
    if (!p) return NULL;
    memset(w, 0, sizeof *w);
    w->x = take(&p, row);
    w->y = take(&p, row);
    w->q = take(&p, row);
    w->k = take(&p, row);
    w->v = take(&p, row);
    w->tmp = take(&p, row);
    w->ctx = take(&p, row);
    w->ffn = take(&p, (size_t)T * dff);
    w->qh = take(&p, (size_t)t4 * dh);
    w->kh = take(&p, (size_t)t4 * dh);
    w->vh = take(&p, (size_t)t4 * dh);
    w->ch = take(&p, (size_t)T * dh);
    w->vt = take(&p, dh * (size_t)t4);
    w->s = take(&p, (size_t)T * (size_t)t4);
    w->hs = take(&p, 2 * d + 8);
    w->ctx_engine.k = b->k;
    return w->x;
}

static void work_free(bwork *w) {
    tstt_qbuf_free(&w->ctx_engine.qb);
    tstt_qbuf_free(&w->ctx_engine.qa);
    free(w->x);
}

/* Rotary positions pair the first half of each head with the second half. */
static void rotate_head(float *x, const float *cs, int half) {
    for (int k = 0; k < half; k++) {
        const float u = x[k], v = x[k + half];
        x[k] = u * cs[k] - v * cs[k + half];
        x[k + half] = v * cs[k] + u * cs[k + half];
    }
}

/* QK^T and the value mix use the same f32 kernels for full and sliding attention. */
static int attention(vis_bert *b, bwork *w, int T, int layer) {
    const int local = b->modern && layer % b->interval != 0;
    const int d = b->d, H = b->H, dh = b->dh;
    const int t4 = (T + 3) & ~3; /* the f32 GEMM reads the key vector a whole vector at a time: zero padding */
    const float scale = 1.f / sqrtf((float)dh);
    tstt_ctx *c = &w->ctx_engine;
    for (int h = 0; h < H; h++) {
        for (int t = 0; t < T; t++) { /* gather this head's rows; the softmax needs no bias */
            const float *src = w->q + (size_t)t * d + h * dh;
            memcpy(w->qh + (size_t)t * dh, src, sizeof(float) * (size_t)dh);
            memcpy(w->kh + (size_t)t * dh, w->k + (size_t)t * d + h * dh, sizeof(float) * (size_t)dh);
            if (b->modern) {
                const float *cs = b->rope[local] + (size_t)t * dh;
                rotate_head(w->qh + (size_t)t * dh, cs, dh / 2);
                rotate_head(w->kh + (size_t)t * dh, cs, dh / 2);
            }
            memcpy(w->vh + (size_t)t * dh, w->v + (size_t)t * d + h * dh, sizeof(float) * (size_t)dh);
        }
        for (int j = 0; j < T; j++) /* the value mix wants V transposed, padded to a whole f32 vector */
            for (int k = 0; k < dh; k++) w->vt[(size_t)k * t4 + j] = w->vh[(size_t)j * dh + k];
        for (int k = 0; k < dh; k++)
            for (int j = T; j < t4; j++) w->vt[(size_t)k * t4 + j] = 0.f;
        for (int t = T; t < t4; t++) memset(w->kh + (size_t)t * dh, 0, sizeof(float) * (size_t)dh);
        mat_t km, pm;
        memset(&km, 0, sizeof km);
        km.N = t4; /* the GEMM writes N floats per row: the scores keep the t4 stride the value mix reads */
        km.K = dh;
        km.G = dh;
        km.f = w->kh;
        memset(&pm, 0, sizeof pm);
        pm.N = dh;
        pm.K = t4;
        pm.G = t4;
        pm.f = w->vt;
        if (tstt_gemm(c, &km, NULL, w->qh, T, w->s)) return -1; /* s[m][n] = Q_m . K_n */
        for (int i = 0; i < T; i++) {
            float *r = w->s + (size_t)i * t4;
            const int lo = local && i > b->radius ? i - b->radius : 0;
            const int hi = local && i + b->radius + 1 < T ? i + b->radius + 1 : T;
            for (int j = lo; j < hi; j++) r[j] *= scale;
            softmax_row(r + lo, hi - lo);
            memset(r, 0, sizeof(float) * (size_t)lo);
            memset(r + hi, 0, sizeof(float) * (size_t)(t4 - hi));
        }
        if (tstt_gemm(c, &pm, NULL, w->s, T, w->ch)) return -1; /* ch[m][k] = sum_j s[m][j] V[j][k] */
        for (int t = 0; t < T; t++)
            memcpy(w->ctx + (size_t)t * d + h * dh, w->ch + (size_t)t * dh, sizeof(float) * (size_t)dh);
    }
    return 0;
}

/* GeGLU: compact two projections into one row, in place from left to right. */
static void gated_gelu(float *ffn, int T, int width) {
    for (int t = 0; t < T; t++) {
        float *out = ffn + (size_t)t * width;
        float *row = ffn + (size_t)t * 2 * width;
        gelu_rows(row, width);
        for (int k = 0; k < width; k++) out[k] = row[k] * row[width + k];
    }
}

static int modern_head(vis_bert *b, bwork *w, int T) {
    const int d = b->d;
    ln_rows(w->x, T, d, &b->final_ln, b->eps, w->y);
    if (b->pooler == 2) {
        for (int t = 1; t < T; t++)
            for (int k = 0; k < d; k++) w->y[k] += w->y[(size_t)t * d + k];
        for (int k = 0; k < d; k++) w->y[k] /= (float)T;
    }
    if (tstt_gemm(&w->ctx_engine, &b->pool.w, b->pool.b, w->y, 1, w->tmp)) return -1;
    gelu_rows(w->tmp, d);
    ln_rows(w->tmp, 1, d, &b->head_ln, b->eps, w->hs);
    return 0;
}

static int forward(vis_bert *b, bwork *w, const int *ids, int T, float *prob) {
    const int d = b->d, dff = b->dff;
    tstt_ctx *c = &w->ctx_engine;
    if (b->ntype > 1) emb_row(b, b->et, 0, w->tmp); /* token type of every window is 0 */
    for (int t = 0; t < T; t++) {
        float *x = w->x + (size_t)t * d;
        emb_row(b, b->ew, ids[t], x);
        if (b->modern) continue;
        emb_row(b, b->ep, t, w->y);
        for (int k = 0; k < d; k++) x[k] += w->y[k] + (b->ntype > 1 ? w->tmp[k] : 0.f);
    }
    ln_rows(w->x, T, d, &b->eln, b->eps, w->y);
    memcpy(w->x, w->y, sizeof(float) * (size_t)T * d);
    for (int i = 0; i < b->L; i++) {
        const blayer *l = &b->l[i];
        const mat_t *wq[3] = {&l->q.w, &l->k.w, &l->v.w};
        const float *bq[3] = {l->q.b, l->k.b, l->v.b};
        float *yq[3] = {w->q, w->k, w->v};
        /* ModernBERT skips pre-normalization in the first attention block. */
        const float *input = w->x;
        if (b->modern && i) {
            ln_rows(w->x, T, d, &l->att_ln, b->eps, w->y);
            input = w->y;
        }
        if (tstt_gemm_multi(c, 3, wq, bq, input, T, yq)) return -1;
        if (attention(b, w, T, i)) return -1;
        if (tstt_gemm_ex(c, &l->o.w, l->o.b, w->ctx, NULL, T, w->tmp, w->x)) return -1; /* x += ctx W_o^T + b */
        ln_rows(w->x, T, d, b->modern ? &l->out_ln : &l->att_ln, b->eps, w->y);
        if (tstt_gemm(c, &l->f1.w, l->f1.b, w->y, T, w->ffn)) return -1;
        if (b->modern) gated_gelu(w->ffn, T, dff);
        else gelu_rows(w->ffn, T * dff);
        float *residual = b->modern ? w->x : w->y;
        if (tstt_gemm_ex(c, &l->f2.w, l->f2.b, w->ffn, NULL, T, w->tmp, residual)) return -1;
        if (!b->modern) ln_rows(w->y, T, d, &l->out_ln, b->eps, w->x);
    }
    const float *pooled = w->x;
    if (b->modern) {
        if (modern_head(b, w, T)) return -1;
        pooled = w->hs;
    } else if (b->pooler) {
        if (tstt_gemm(c, &b->pool.w, b->pool.b, pooled, 1, w->hs)) return -1;
        for (int k = 0; k < d; k++) w->hs[k] = tanhf(w->hs[k]);
        pooled = w->hs;
    }
    if (tstt_gemm(c, &b->head.w, b->head.b, pooled, 1, w->hs + d)) return -1;
    *prob = sigmoidf_(w->hs[d]);
    return 0;
}

/* ------------------------------------------------------------------ scoring */
int vis_bert_score_ex(const vis_bert *b, const char *text, size_t len, float *prob, size_t *win_start,
                      size_t *win_end, float *probs, int cap) {
    if (!b || !text || !prob) return -1;
    if (len > 0x0FFFFFFFu) return -1;
    const size_t idcap = b->modern ? 3 * len + 5 : len + 2; /* metaspace and byte fallback */
    int *ids = (int *)malloc(sizeof(int) * idcap);
    uint32_t *spans = (uint32_t *)malloc(sizeof(uint32_t) * 2 * idcap);
    if (!ids || !spans) {
        free(ids);
        free(spans);
        return -1;
    }
    const long body = vis_bert_tokenize(b, text, len, ids + 1, idcap - 2, spans + 2);
    if (body < 0 || (size_t)body > idcap - 2) {
        free(ids);
        free(spans);
        return -1;
    }
    const int n = (int)body + 2;
    ids[0] = b->cls;
    ids[n - 1] = b->sep;
    spans[0] = 0;
    spans[1] = 0;
    spans[2 * (size_t)(n - 1)] = (uint32_t)len;
    spans[2 * (size_t)(n - 1) + 1] = (uint32_t)len;
    const int room = b->win - 2; /* body tokens per window */
    const int nwin = n <= b->win ? 1 : 1 + (n - 2 - room + b->stride - 1) / b->stride;
    const int run = nwin < b->maxwin ? nwin : b->maxwin;
    bwork w;
    int T = b->win < n ? b->win : n;
    if (!work_new(b, T, &w)) {
        free(ids);
        free(spans);
        return -1;
    }
    float best = -1.f;
    size_t bstart = 0, bend = (size_t)len;
    for (int i = 0; i < run; i++) {
        const int pick = run == 1 ? 0 : (int)(((long)i * (nwin - 1) + (run - 1) / 2) / (run - 1)); /* evenly spread */
        const int a = 1 + pick * b->stride;
        int z = a + room;                           /* first body token not in the window */
        if (z > n - 1) z = n - 1;
        const int t = z - a + 2;
        int *win = (int *)malloc(sizeof(int) * (size_t)t);
        if (!win) {
            work_free(&w);
            free(ids);
            free(spans);
            return -1;
        }
        win[0] = b->cls;
        memcpy(win + 1, ids + a, sizeof(int) * (size_t)(z - a));
        win[t - 1] = b->sep;
        float p = 0.f;
        if (forward((vis_bert *)b, &w, win, t, &p)) {
            free(win);
            work_free(&w);
            free(ids);
            free(spans);
            return -1;
        }
        free(win);
        if (probs && i < cap) probs[i] = p;
        if (p > best) {
            best = p;
            bstart = z > a ? spans[2 * (size_t)a] : 0;
            bend = z > a ? spans[2 * (size_t)(z - 1) + 1] : 0;
        }
    }
    work_free(&w);
    free(ids);
    free(spans);
    *prob = best;
    if (win_start) *win_start = bstart;
    if (win_end) *win_end = bend;
    return 0;
}

float vis_bert_score(const vis_bert *b, const char *text, size_t len, size_t *win_start, size_t *win_end) {
    float p = -1.f;
    if (vis_bert_score_ex(b, text, len, &p, win_start, win_end, NULL, 0) != 0) return -1.f;
    return p;
}
