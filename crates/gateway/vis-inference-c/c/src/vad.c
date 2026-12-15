/* Voice activity detection: FireRedVAD Stream-VAD (FireRedTeam, Apache-2.0), converted by tools/convert_fireredvad.py.
 *
 * Front end: Kaldi fbank (25 ms Povey window every 10 ms, DC removal, pre-emphasis 0.97, 512-point FFT, 80 mel bins
 * from 20 Hz, log), then the global CMVN of the model. Network: a causal DFSMN. Each layer is Linear + ReLU (H), Linear
 * (P), and a depthwise FIR over the last N frames whose newest tap carries the skip; layers after the first add their
 * input. A Linear + ReLU and a sigmoid give the speech probability of each 10 ms frame.
 *
 * The model is immutable after load and shared by any number of streams. A stream keeps the samples of an unfinished
 * frame and N - 1 frames of history per FSMN layer, and runs the frames that are ready as one batch, so the result of
 * a frame does not depend on how the audio was cut into calls. Every matrix product goes through the kernel table. */
#include <float.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>
#ifndef TSTT_NO_STDIO
#include <stdarg.h>
#include <stdio.h>
#endif
#include "internal.h"
#include "tstt.h"

#define VAD_WIN 400
#define VAD_HOP 160
#define VAD_BINS 256 /* FFT bins 0..255 feed the mel bank (Kaldi leaves out the Nyquist bin) */
#define VAD_MEL 80
#define VAD_MAXR 16
#define VAD_MAXN 64
#define VAD_BLOCK 32 /* frames per batch */
#define VAD_BUF (VAD_WIN + VAD_HOP * VAD_BLOCK)

typedef struct {
    mat_t w;
    const float *b;
} vlin;

struct tstt_vad {
    int err;
    const uint8_t *base;
    size_t size;
    void *image; /* the file read by tstt_vad_load, freed with the model */
    void **owned;
    int n_owned;
    const tstt_kernels *k;
    const tdir_t *dir;
    int n_tensors;
    int R, H, P, N;
    const float *window, *fb, *mean, *istd, *out_w, *out_b;
    int fb_lo[VAD_MEL], fb_hi[VAD_MEL]; /* nonzero bins of each mel filter: [lo, hi) */
    vlin fc1[VAD_MAXR], fc2[VAD_MAXR], dnn;
    const float *mem[VAD_MAXR]; /* [N][P] */
#ifndef TSTT_NO_STDIO
    char info[160];
#endif
};

struct tstt_vad_stream {
    const tstt_vad *v;
    tstt_ctx ctx;
    float buf[VAD_BUF]; /* samples from the start of the next frame */
    int n_buf;
    float *hist; /* [R][N-1][P]: the last FSMN inputs of each layer */
    float *feat, *h, *x, *seq, *scr; /* work: [B][80], [B][H], [B][P], [N-1+B][P], FFT scratch */
};

#ifndef TSTT_NO_STDIO
static void fail(tstt_vad *v, const char *fmt, ...) {
    if (!v->err) {
        va_list ap;
        va_start(ap, fmt);
        fputs("tstt_vad: ", stderr);
        vfprintf(stderr, fmt, ap);
        fputc('\n', stderr);
        va_end(ap);
    }
    v->err = 1;
}
#else
static void fail(tstt_vad *v, const char *fmt, ...) {
    (void)fmt;
    v->err = 1;
}
#endif

static void *own(tstt_vad *v, size_t n) {
    void *p = malloc(n ? n : 1);
    void **o = p ? (void **)realloc(v->owned, sizeof(void *) * (size_t)(v->n_owned + 1)) : NULL;
    if (!o) {
        free(p);
        fail(v, "out of memory");
        return NULL;
    }
    v->owned = o;
    v->owned[v->n_owned++] = p;
    return p;
}

/* ------------------------------------------------------------------ loading */
static int in_file(const tstt_vad *v, uint64_t off, uint64_t n) { return off <= v->size && n <= v->size - off; }

static const tdir_t *find(const tstt_vad *v, const char *name) {
    for (int i = 0; i < v->n_tensors; i++)
        if (strncmp(v->dir[i].name, name, 64) == 0) return &v->dir[i];
    return NULL;
}

static const float *f32_tensor(tstt_vad *v, const char *name, uint64_t count) {
    const tdir_t *t = find(v, name);
    if (!t) {
        fail(v, "missing tensor %s", name);
        return NULL;
    }
    if (t->dtype != DT_F32 || t->ndim != 1 || t->shape[0] != count || t->nbytes != 4 * count || t->offset % 4 ||
        !in_file(v, t->offset, t->nbytes)) {
        fail(v, "%s: expected %llu f32 values", name, (unsigned long long)count);
        return NULL;
    }
    const float *p = (const float *)(v->base + t->offset);
    for (uint64_t i = 0; i < count; i++)
        if (!isfinite(p[i])) {
            fail(v, "%s: not finite", name);
            return NULL;
        }
    return p;
}

/* W[N][K] as f32, or int8 with one f32 scale per row. */
static mat_t vmat(tstt_vad *v, const char *name, int N, int K) {
    mat_t w;
    memset(&w, 0, sizeof w);
    const tdir_t *t = find(v, name);
    if (!t) {
        fail(v, "missing matrix %s", name);
        return w;
    }
    if (t->ndim != 2 || (int)t->shape[0] != N || (int)t->shape[1] != K || t->offset % 64 || !in_file(v, t->offset, t->nbytes)) {
        fail(v, "%s: expected %dx%d, 64-byte aligned inside the file", name, N, K);
        return w;
    }
    w.N = N;
    w.K = K;
    w.G = K;
    if (t->dtype == DT_F32) {
        if (t->nbytes != (uint64_t)N * (uint64_t)K * 4 || K % 4) fail(v, "%s: bad f32 block", name);
        else w.f = (const float *)(v->base + t->offset);
        return w;
    }
    if (t->dtype != DT_I8 || (int)t->group != K || K % 16 || t->nbytes != (uint64_t)N * (uint64_t)K ||
        t->scale_nbytes != 4ull * (uint64_t)N || t->scale_offset % 64 || !in_file(v, t->scale_offset, t->scale_nbytes)) {
        fail(v, "%s: expected f32, or int8 with one scale per row and K a multiple of 16", name);
        return w;
    }
    w.q = (const int8_t *)(v->base + t->offset);
    w.s = (const float *)(v->base + t->scale_offset);
    if (v->k->gemm_q8u) { /* AVX-VNNI runs unsigned activations: the row sums */
        int32_t *ws = (int32_t *)own(v, sizeof(int32_t) * (size_t)N);
        if (!ws) return w;
        tstt_row_sums(w.q, N, K, ws);
        w.wsum = ws;
    }
    return w;
}

static vlin vlinear(tstt_vad *v, const char *prefix, int N, int K, int bias) {
    char a[64], c[64];
    vlin l;
    snprintf(a, sizeof a, "%s.w", prefix);
    snprintf(c, sizeof c, "%s.b", prefix);
    l.w = vmat(v, a, N, K);
    l.b = bias ? f32_tensor(v, c, (uint64_t)N) : NULL;
    return l;
}

static tstt_vad *init(tstt_vad *v) {
    v->k = tstt_pick_kernels(0);
    tstt_frontend_init();
    if (v->size < HDR_SIZE || memcmp(v->base, "VVAD", 4) != 0) {
        fail(v, "not a vis-inference-c VAD model");
        return NULL;
    }
    uint32_t hdr[18];
    memcpy(hdr, v->base + 4, sizeof hdr);
    if (hdr[0] != 1) {
        fail(v, "unsupported version %u", hdr[0]);
        return NULL;
    }
    if (hdr[1] < 1 || hdr[1] > (v->size - HDR_SIZE) / sizeof(tdir_t)) {
        fail(v, "bad tensor count %u", hdr[1]);
        return NULL;
    }
    v->n_tensors = (int)hdr[1];
    v->dir = (const tdir_t *)(v->base + HDR_SIZE);
    for (int i = 0; i < v->n_tensors; i++)
        if (!memchr(v->dir[i].name, 0, 64)) {
            fail(v, "tensor name without NUL");
            return NULL;
        }
    v->R = (int)hdr[2];
    v->H = (int)hdr[3];
    v->P = (int)hdr[4];
    v->N = (int)hdr[5];
    if (hdr[2] < 1 || hdr[2] > VAD_MAXR || hdr[3] < 16 || hdr[3] > 4096 || hdr[3] % 16 || hdr[4] < 16 || hdr[4] > 4096 ||
        hdr[4] % 16 || hdr[5] < 1 || hdr[5] > VAD_MAXN || hdr[6] != VAD_MEL) {
        fail(v, "unsupported hparams");
        return NULL;
    }
    const int R = v->R, H = v->H, P = v->P, N = v->N;
    v->window = f32_tensor(v, "fe.window", VAD_WIN);
    v->fb = f32_tensor(v, "fe.fb", (uint64_t)VAD_MEL * VAD_BINS);
    v->mean = f32_tensor(v, "fe.mean", VAD_MEL);
    v->istd = f32_tensor(v, "fe.istd", VAD_MEL);
    v->fc1[0] = vlinear(v, "in.fc1", H, VAD_MEL, 1);
    v->fc2[0] = vlinear(v, "in.fc2", P, H, 1);
    v->mem[0] = f32_tensor(v, "in.mem", (uint64_t)N * P);
    for (int i = 1; i < R; i++) {
        char p[32];
        snprintf(p, sizeof p, "b%d.fc1", i - 1);
        v->fc1[i] = vlinear(v, p, H, P, 1);
        snprintf(p, sizeof p, "b%d.fc2", i - 1);
        v->fc2[i] = vlinear(v, p, P, H, 0);
        snprintf(p, sizeof p, "b%d.mem", i - 1);
        v->mem[i] = f32_tensor(v, p, (uint64_t)N * P);
    }
    v->dnn = vlinear(v, "dnn", H, P, 1);
    v->out_w = f32_tensor(v, "out.w", (uint64_t)H);
    v->out_b = f32_tensor(v, "out.b", 1);
    if (v->err) return NULL;
    for (int m = 0; m < VAD_MEL; m++) {
        const float *f = v->fb + (size_t)m * VAD_BINS;
        int lo = 0, hi = VAD_BINS;
        while (lo < hi && f[lo] == 0.f) lo++;
        while (hi > lo && f[hi - 1] == 0.f) hi--;
        v->fb_lo[m] = lo;
        v->fb_hi[m] = hi;
    }
#ifndef TSTT_NO_STDIO
    snprintf(v->info, sizeof v->info, "vad dfsmn %d layers, H=%d, P=%d, %d taps, %s weights, %s", R, H, P, N,
             v->fc2[0].w.q ? "int8" : "f32", v->k->name);
#endif
    return v;
}

tstt_vad *tstt_vad_load_from_memory(const void *buf, size_t size) {
    if (!buf || ((uintptr_t)buf & 63) != 0) return NULL;
    tstt_vad *v = (tstt_vad *)calloc(1, sizeof *v);
    if (!v) return NULL;
    v->base = (const uint8_t *)buf;
    v->size = size;
    if (!init(v)) {
        tstt_vad_free(v);
        return NULL;
    }
    return v;
}

tstt_vad *tstt_vad_load(const char *path) {
#ifndef TSTT_NO_STDIO
    FILE *f = path ? fopen(path, "rb") : NULL;
    if (!f) return NULL;
    long end = -1;
    if (fseek(f, 0, SEEK_END) == 0) end = ftell(f);
    uint8_t *raw = end > 0 && fseek(f, 0, SEEK_SET) == 0 ? (uint8_t *)malloc((size_t)end + 63) : NULL;
    const uintptr_t aligned = ((uintptr_t)raw + 63) & ~(uintptr_t)63;
    if (!raw || fread((void *)aligned, 1, (size_t)end, f) != (size_t)end) {
        free(raw);
        fclose(f);
        return NULL;
    }
    fclose(f);
    tstt_vad *v = tstt_vad_load_from_memory((const void *)aligned, (size_t)end);
    if (!v) {
        free(raw);
        return NULL;
    }
    v->image = raw; /* the weights are used in place */
    return v;
#else
    (void)path;
    return NULL;
#endif
}

void tstt_vad_free(tstt_vad *v) {
    if (!v) return;
    for (int i = 0; i < v->n_owned; i++) free(v->owned[i]);
    free(v->owned);
    free(v->image);
    free(v);
}

const char *tstt_vad_info(const tstt_vad *v) {
#ifndef TSTT_NO_STDIO
    return v ? v->info : "";
#else
    (void)v;
    return "vad";
#endif
}

/* ------------------------------------------------------------------ streams */
tstt_vad_stream *tstt_vad_stream_new(const tstt_vad *v) {
    if (!v) return NULL;
    tstt_vad_stream *s = (tstt_vad_stream *)calloc(1, sizeof *s);
    if (!s) return NULL;
    s->v = v;
    s->ctx.k = v->k;
    const size_t P = (size_t)v->P, H = (size_t)v->H, N1 = (size_t)v->N - 1;
    s->hist = (float *)calloc((size_t)v->R * N1 * P + 1, sizeof(float));
    s->feat = (float *)malloc(sizeof(float) * VAD_BLOCK * VAD_MEL);
    s->h = (float *)malloc(sizeof(float) * VAD_BLOCK * H);
    s->x = (float *)malloc(sizeof(float) * VAD_BLOCK * P);
    s->seq = (float *)malloc(sizeof(float) * (N1 + VAD_BLOCK) * P);
    s->scr = (float *)malloc(sizeof(float) * (512 + 257 + 256 + 256));
    if (!s->hist || !s->feat || !s->h || !s->x || !s->seq || !s->scr) {
        tstt_vad_stream_free(s);
        return NULL;
    }
    return s;
}

void tstt_vad_stream_reset(tstt_vad_stream *s) {
    if (!s) return;
    s->n_buf = 0;
    memset(s->hist, 0, sizeof(float) * (size_t)s->v->R * (size_t)(s->v->N - 1) * (size_t)s->v->P);
}

void tstt_vad_stream_free(tstt_vad_stream *s) {
    if (!s) return;
    tstt_qbuf_free(&s->ctx.qb);
    free(s->hist);
    free(s->feat);
    free(s->h);
    free(s->x);
    free(s->seq);
    free(s->scr);
    free(s);
}

long tstt_vad_frames(const tstt_vad_stream *s, long n_samples) {
    if (!s || n_samples < 0) return -1;
    const long n = s->n_buf + n_samples;
    return n < VAD_WIN ? 0 : (n - VAD_WIN) / VAD_HOP + 1;
}

/* Kaldi fbank of one 400-sample frame (input scaled to 16-bit range), normalized with the model's CMVN. */
static void fbank(const tstt_vad *v, const float *x, float *scr, float *out) {
    float *f = scr, *pw = scr + 512, *re = pw + 257, *im = re + 256;
    float mean = 0.f;
    for (int i = 0; i < VAD_WIN; i++) mean += x[i];
    mean = mean * 32768.f / VAD_WIN;
    for (int i = 0; i < VAD_WIN; i++) f[i] = x[i] * 32768.f - mean;
    for (int i = VAD_WIN - 1; i > 0; i--) f[i] -= 0.97f * f[i - 1];
    f[0] -= 0.97f * f[0];
    for (int i = 0; i < VAD_WIN; i++) f[i] *= v->window[i];
    memset(f + VAD_WIN, 0, sizeof(float) * (512 - VAD_WIN));
    tstt_power512(f, pw, re, im);
    for (int m = 0; m < VAD_MEL; m++) {
        const float *w = v->fb + (size_t)m * VAD_BINS;
        float e = 0.f;
        for (int i = v->fb_lo[m]; i < v->fb_hi[m]; i++) e += w[i] * pw[i];
        out[m] = (logf(e > FLT_EPSILON ? e : FLT_EPSILON) - v->mean[m]) * v->istd[m];
    }
}

static void relu(float *x, size_t n) {
    for (size_t i = 0; i < n; i++) x[i] = x[i] > 0.f ? x[i] : 0.f;
}

/* FIR memory of layer l over the B new rows at seq + (N-1)*P: out[t][c] = sum_j mem[j][c] * seq[t + j][c], plus add[t][c]
 * when add is given; then the last N-1 rows become the history. */
static void fsmn(tstt_vad_stream *s, int l, int B, const float *add, float *out) {
    const tstt_vad *v = s->v;
    const int P = v->P, N = v->N;
    const float *w = v->mem[l];
    float *hist = s->hist + (size_t)l * (size_t)(N - 1) * P;
    for (int t = 0; t < B; t++) {
        float *o = out + (size_t)t * P;
        for (int c = 0; c < P; c++) o[c] = add ? add[(size_t)t * P + c] : 0.f;
        for (int j = 0; j < N; j++) {
            const float *x = s->seq + (size_t)(t + j) * P, *wj = w + (size_t)j * P;
            for (int c = 0; c < P; c++) o[c] = TSTT_FMAF(wj[c], x[c], o[c]);
        }
    }
    memcpy(hist, s->seq + (size_t)B * P, sizeof(float) * (size_t)(N - 1) * P);
}

/* Runs B frames of s->feat through the network; writes B probabilities. */
static int forward(tstt_vad_stream *s, int B, float *prob) {
    const tstt_vad *v = s->v;
    const int P = v->P, H = v->H, N = v->N;
    const size_t lead = (size_t)(N - 1) * P;
    for (int l = 0; l < v->R; l++) {
        const float *in = l ? s->x : s->feat;
        memcpy(s->seq, s->hist + (size_t)l * lead, sizeof(float) * lead);
        if (tstt_gemm(&s->ctx, &v->fc1[l].w, v->fc1[l].b, in, B, s->h)) return -1;
        relu(s->h, (size_t)B * H);
        if (tstt_gemm(&s->ctx, &v->fc2[l].w, v->fc2[l].b, s->h, B, s->seq + lead)) return -1;
        if (l == 0) relu(s->seq + lead, (size_t)B * P);
        fsmn(s, l, B, l ? s->x : NULL, s->x); /* in place: each output row only reads its own input row */
    }
    if (tstt_gemm(&s->ctx, &v->dnn.w, v->dnn.b, s->x, B, s->h)) return -1;
    relu(s->h, (size_t)B * H);
    for (int t = 0; t < B; t++) {
        const float *h = s->h + (size_t)t * H;
        float z = v->out_b[0];
        for (int i = 0; i < H; i++) z = TSTT_FMAF(v->out_w[i], h[i], z);
        prob[t] = 1.f / (1.f + tstt_fexp(-z));
    }
    return 0;
}

int tstt_vad_feed(tstt_vad_stream *s, const float *pcm, int n_samples, float *prob, int cap) {
    if (!s || n_samples < 0 || (n_samples && !pcm) || cap < 0) return -1;
    const long need = tstt_vad_frames(s, n_samples);
    if (need > cap || need > 0x7fffffffL || (need && !prob)) return -1;
    for (int i = 0; i < n_samples; i++)
        if (!isfinite(pcm[i])) return -1;
    int done = 0;
    while (n_samples > 0 || s->n_buf >= VAD_WIN) {
        const int take = n_samples < VAD_BUF - s->n_buf ? n_samples : VAD_BUF - s->n_buf;
        memcpy(s->buf + s->n_buf, pcm, sizeof(float) * (size_t)take);
        s->n_buf += take;
        pcm += take;
        n_samples -= take;
        int B = 0;
        while (B < VAD_BLOCK && B * VAD_HOP + VAD_WIN <= s->n_buf) {
            fbank(s->v, s->buf + B * VAD_HOP, s->scr, s->feat + (size_t)B * VAD_MEL);
            B++;
        }
        if (!B) break;
        if (forward(s, B, prob + done)) return -1;
        done += B;
        s->n_buf -= B * VAD_HOP;
        memmove(s->buf, s->buf + B * VAD_HOP, sizeof(float) * (size_t)s->n_buf);
    }
    return done;
}

