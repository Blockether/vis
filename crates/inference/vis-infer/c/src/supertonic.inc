#ifdef _WIN32
#include "winthreads.h"
#else
#include <pthread.h>
#endif
/* Supertonic 3 text to speech (Supertone, OpenRAIL-M). Weights come from tools/convert_supertonic.py (.tstt
 * version 5). This part: the duration predictor. Included by model.c when TSTT_SUPERTONIC is set. */

#define ST_C 64
#define ST_FF 256
#define ST_HD 32
#define ST_WIN 4
#define ST_VOCAB 8322

/* A 1x1 convolution weight [N][K] (st_conv1). tools/convert_supertonic.py --q8 stores the large ones as int8 with one
 * f32 scale per output row (<name> int8 [N][K], scales [N]); the rest, and every file from the plain converter, is
 * f32. TSTT_FLAG_DEQUANT widens the int8 rows at load, so one file gives both paths for an A/B measurement. */
typedef struct { const float *f; const int8_t *q; const float *s; const int32_t *wsum; int N, K; } st_w_t;

typedef struct { const float *dw, *dwb, *lnw, *lnb, *p1b, *p2b, *gamma; st_w_t p1, p2; } st_cnx_t;
typedef struct {
    st_w_t q, k, v, o, f1, f2;
    const float *qb, *kb, *vb, *ob, *ek, *ev, *n1w, *n1b, *f1b, *f2b, *n2w, *n2b;
} st_att_t;
typedef struct {
    const float *emb, *sent_tok, *proj, *g0, *g0b, *prelu, *g1, *g1b;
    st_cnx_t dpc[6];
    st_att_t dpa[2];
} st_dp_t;

static const float *st_f32(tstt_model *m, size_t count, const char *fmt, int i)
{
    char name[128];
    snprintf(name, sizeof name, fmt, i);
    return F32(m, name, count, 0);
}


/* GEMM context for the int8 weights: the kernel table the model picked and a pool of ST_THREADS threads (default 4,
 * the same default the f32 path below uses). Supertonic synthesis is single-threaded per model, like st_threads. */
static tstt_ctx st_ctx;
static int st_ctx_ready;

static st_w_t st_w(tstt_model *m, int N, int K, const char *name)
{
    st_w_t w;
    memset(&w, 0, sizeof w);
    w.N = N;
    w.K = K;
    const tdir_t *t = find(m, name);
    if (!t) { fail(m, "missing tensor %s", name); return w; }
    if (t->dtype == DT_F32) {
        if (n_elems(t) != (uint64_t)N * (uint64_t)K) { fail(m, "%s: expected %dx%d f32 values", name, N, K); return w; }
        w.f = (const float *)(m->base + t->offset);
        return w;
    }
    if (t->dtype != DT_I8) { fail(m, "%s: expected f32 or int8 weights", name); return w; }
    if (t->ndim != 2 || (int)t->shape[0] != N || (int)t->shape[1] != K || (int)t->group != K) {
        fail(m, "%s: int8 weights are not [%d][%d] with per-row scales", name, N, K);
        return w;
    }
    if (K % 16) { fail(m, "%s: int8 weights need K %% 16 (K=%d)", name, K); return w; }
    const int8_t *q = (const int8_t *)(m->base + t->offset);
    if (m->flags & TSTT_FLAG_DEQUANT) {
        float *f = (float *)own(m, sizeof(float) * (size_t)N * K);
        if (!f) return w;
        for (size_t n = 0; n < (size_t)N * K; n++) f[n] = q[n] * ((const float *)(m->base + t->scale_offset))[n / K];
        w.f = f;
        return w;
    }
    w.q = q;
    w.s = (const float *)(m->base + t->scale_offset);
    if (m->k->gemm_q8u) { /* AVX-VNNI: row sums for the unsigned-activation GEMM (computed once, N int32) */
        int32_t *ws = (int32_t *)own(m, sizeof(int32_t) * (size_t)N);
        if (!ws) return w;
        tstt_row_sums(q, N, K, ws);
        w.wsum = ws;
    }
    return w;
}

static st_w_t st_wf(tstt_model *m, int N, int K, const char *fmt, int i)
{
    char name[192];
    snprintf(name, sizeof name, fmt, i);
    return st_w(m, N, K, name);
}

static int st_dp_load(tstt_model *m, st_dp_t *s)
{
    s->emb = F32(m, "dp:text_embedder/char_embedder/Gather#0", (size_t)ST_VOCAB * ST_C, 0);
    s->sent_tok = F32(m, "dp:Expand#0", ST_C, 0);
    for (int i = 0; i < 6; i++) {
        st_cnx_t *c = &s->dpc[i];
        c->dw = st_f32(m, ST_C * 5, "dp:convnext/convnext.%d/dwconv/Conv#1", i);
        c->dwb = st_f32(m, ST_C, "dp:convnext/convnext.%d/dwconv/Conv#2", i);
        c->lnw = st_f32(m, ST_C, "dp:convnext/convnext.%d/norm/norm/LayerNormalization#1", i);
        c->lnb = st_f32(m, ST_C, "dp:convnext/convnext.%d/norm/norm/LayerNormalization#2", i);
        c->p1 = st_wf(m, ST_FF, ST_C, "dp:convnext/convnext.%d/pwconv1/Conv#1", i);
        c->p1b = st_f32(m, ST_FF, "dp:convnext/convnext.%d/pwconv1/Conv#2", i);
        c->p2 = st_wf(m, ST_C, ST_FF, "dp:convnext/convnext.%d/pwconv2/Conv#1", i);
        c->p2b = st_f32(m, ST_C, "dp:convnext/convnext.%d/pwconv2/Conv#2", i);
        c->gamma = st_f32(m, ST_C, "dp:convnext/convnext.%d/Mul_2#0", i);
    }
    for (int i = 0; i < 2; i++) {
        st_att_t *a = &s->dpa[i];
        a->q = st_wf(m, ST_C, ST_C, "dp:attn_encoder/attn_layers.%d/conv_q/Conv#1", i);
        a->qb = st_f32(m, ST_C, "dp:attn_encoder/attn_layers.%d/conv_q/Conv#2", i);
        a->k = st_wf(m, ST_C, ST_C, "dp:attn_encoder/attn_layers.%d/conv_k/Conv#1", i);
        a->kb = st_f32(m, ST_C, "dp:attn_encoder/attn_layers.%d/conv_k/Conv#2", i);
        a->v = st_wf(m, ST_C, ST_C, "dp:attn_encoder/attn_layers.%d/conv_v/Conv#1", i);
        a->vb = st_f32(m, ST_C, "dp:attn_encoder/attn_layers.%d/conv_v/Conv#2", i);
        a->o = st_wf(m, ST_C, ST_C, "dp:attn_encoder/attn_layers.%d/conv_o/Conv#1", i);
        a->ob = st_f32(m, ST_C, "dp:attn_encoder/attn_layers.%d/conv_o/Conv#2", i);
        a->ek = st_f32(m, (2 * ST_WIN + 1) * ST_HD, "dp:attn_encoder/attn_layers.%d/Pad#0", i);
        a->ev = st_f32(m, (2 * ST_WIN + 1) * ST_HD, "dp:attn_encoder/attn_layers.%d/Pad_5#0", i);
        a->n1w = st_f32(m, ST_C, "dp:attn_encoder/norm_layers_1.%d/norm/LayerNormalization#1", i);
        a->n1b = st_f32(m, ST_C, "dp:attn_encoder/norm_layers_1.%d/norm/LayerNormalization#2", i);
        a->f1 = st_wf(m, ST_FF, ST_C, "dp:attn_encoder/ffn_layers.%d/conv_1/Conv#1", i);
        a->f1b = st_f32(m, ST_FF, "dp:attn_encoder/ffn_layers.%d/conv_1/Conv#2", i);
        a->f2 = st_wf(m, ST_C, ST_FF, "dp:attn_encoder/ffn_layers.%d/conv_2/Conv#1", i);
        a->f2b = st_f32(m, ST_C, "dp:attn_encoder/ffn_layers.%d/conv_2/Conv#2", i);
        a->n2w = st_f32(m, ST_C, "dp:attn_encoder/norm_layers_2.%d/norm/LayerNormalization#1", i);
        a->n2b = st_f32(m, ST_C, "dp:attn_encoder/norm_layers_2.%d/norm/LayerNormalization#2", i);
    }
    s->proj = F32(m, "dp:proj_out/net/Conv#1", ST_C * ST_C, 0);
    s->g0 = F32(m, "dp:predictor/layers.0/Gemm#1", 128 * 192, 0);
    s->g0b = F32(m, "dp:predictor/layers.0/Gemm#2", 128, 0);
    s->prelu = F32(m, "dp:predictor/activation/PRelu#1", 1, 0);
    s->g1 = F32(m, "dp:predictor/layers.1/Gemm#1", 128, 0);
    s->g1b = F32(m, "dp:predictor/layers.1/Gemm#2", 1, 0);
    return m->err ? -1 : 0;
}

/* y[O][L] = W[O][C] x[C][L] + b (a 1x1 convolution). */
typedef struct { const float *W, *b, *x; float *y; int O, C, L, o0, o1; } st_conv_job;

/* Output rows [o0, o1) of y[O][L] = W[O][C] x[C][L] + b, four rows at a time so each x row is read once per block. */
static void st_conv_rows(const st_conv_job *j)
{
    const int C = j->C, L = j->L;
    int o = j->o0;
    for (; o + 4 <= j->o1; o += 4) {
        float *y0 = j->y + (size_t)o * L, *y1 = y0 + L, *y2 = y1 + L, *y3 = y2 + L;
        for (int t = 0; t < L; t++) {
            y0[t] = j->b ? j->b[o] : 0.0f; y1[t] = j->b ? j->b[o + 1] : 0.0f;
            y2[t] = j->b ? j->b[o + 2] : 0.0f; y3[t] = j->b ? j->b[o + 3] : 0.0f;
        }
        const float *w0 = j->W + (size_t)o * C, *w1 = w0 + C, *w2 = w1 + C, *w3 = w2 + C;
        for (int c = 0; c < C; c++) {
            const float a0 = w0[c], a1 = w1[c], a2 = w2[c], a3 = w3[c], *xr = j->x + (size_t)c * L;
            for (int t = 0; t < L; t++) {
                const float v = xr[t];
                y0[t] += a0 * v; y1[t] += a1 * v; y2[t] += a2 * v; y3[t] += a3 * v;
            }
        }
    }
    for (; o < j->o1; o++) {
        float *yr = j->y + (size_t)o * L;
        for (int t = 0; t < L; t++) yr[t] = j->b ? j->b[o] : 0.0f;
        for (int c = 0; c < C; c++) {
            const float w = j->W[(size_t)o * C + c], *xr = j->x + (size_t)c * L;
            for (int t = 0; t < L; t++) yr[t] += w * xr[t];
        }
    }
}

static void *st_conv_main(void *p) { st_conv_rows((const st_conv_job *)p); return NULL; }

static int st_threads = 0; /* 0: read ST_THREADS, default 4 */
static int st_err;         /* sticky: an allocation failed (the callers of st_conv1 return void) */

/* int8 weights, O(L*C) reads instead of O*C per frame: y[o][t] = b[o] + s[o] * sum_c q[o][c] * xq[t][c]. The GEMM
 * kernels take one activation row per time step, so the input is transposed to [L][C] and the result read back from
 * [L][O]; two buffers keep the largest shapes between convolutions (the vocoder's reach tens of MB). */
static float *st_xf, *st_yf;
static size_t st_xcap, st_ycap;

static void st_conv1_q8(const st_w_t *W, const float *b, const float *x, float *y, int O, int C, int L)
{
    const size_t xs = (size_t)C * L, ys = (size_t)O * L;
    if (st_xcap < xs) {
        float *p = (float *)realloc(st_xf, sizeof(float) * xs);
        if (!p) { st_err = 1; return; }
        st_xf = p;
        st_xcap = xs;
    }
    if (st_ycap < ys) {
        float *p = (float *)realloc(st_yf, sizeof(float) * ys);
        if (!p) { st_err = 1; return; }
        st_yf = p;
        st_ycap = ys;
    }
    for (int c = 0; c < C; c++)
        for (int t = 0; t < L; t++) st_xf[(size_t)t * C + c] = x[(size_t)c * L + t];
    mat_t w = { .N = O, .K = C, .G = C, .q = W->q, .s = W->s, .wsum = W->wsum };
    if (tstt_gemm(&st_ctx, &w, b, st_xf, L, st_yf)) { st_err = 1; return; }
    for (int t = 0; t < L; t++)
        for (int o = 0; o < O; o++) y[(size_t)o * L + t] = st_yf[(size_t)t * O + o];
}

/* y[O][L] = W[O][C] x[C][L] + b (b may be NULL); large products are split by output rows across threads. */
static void st_conv1(const st_w_t *W, const float *b, const float *x, float *y, int O, int C, int L)
{
    if (W->q) { st_conv1_q8(W, b, x, y, O, C, L); return; }
    const float *Wf = W->f;
    if (!Wf) return;
    if (st_threads <= 0) {
        const char *e = getenv("ST_THREADS");
        st_threads = e && atoi(e) > 0 ? atoi(e) : 4;
        if (st_threads > 16) st_threads = 16;
    }
    int n = st_threads;
    if ((double)O * C * L < 2e6 || O < 8 * n) n = 1;
    st_conv_job jobs[16];
    pthread_t th[16];
    int per = ((O + n - 1) / n + 3) & ~3;
    for (int i = 0; i < n; i++) {
        int o0 = i * per, o1 = o0 + per < O ? o0 + per : O;
        jobs[i] = (st_conv_job){ Wf, b, x, y, O, C, L, o0 < O ? o0 : O, o1 };
    }
    for (int i = 1; i < n; i++)
        if (pthread_create(&th[i], NULL, st_conv_main, &jobs[i]) != 0) { st_conv_rows(&jobs[i]); th[i] = 0; }
    st_conv_rows(&jobs[0]);
    for (int i = 1; i < n; i++) if (th[i]) pthread_join(th[i], NULL);
}

/* Layer norm over channels for each time step, eps 1e-6. */
static void st_ln(float *x, const float *w, const float *b, int C, int L)
{
    for (int t = 0; t < L; t++) {
        double mean = 0, var = 0;
        for (int c = 0; c < C; c++) mean += x[(size_t)c * L + t];
        mean /= C;
        for (int c = 0; c < C; c++) { double d = x[(size_t)c * L + t] - mean; var += d * d; }
        const float inv = (float)(1.0 / sqrt(var / C + 1e-6));
        for (int c = 0; c < C; c++) {
            float *p = x + (size_t)c * L + t;
            *p = (float)(*p - mean) * inv * w[c] + b[c];
        }
    }
}

/* Relative-position self attention with C/HD heads of HD and a window of 4 (VITS style); x stays [C][L]. */
static void st_attend(const st_att_t *a, const float *x, float *q, float *k, float *v, float *o, float *sc, int C,
                      int HD, int L)
{
    st_conv1(&a->q, a->qb, x, q, C, C, L);
    st_conv1(&a->k, a->kb, x, k, C, C, L);
    st_conv1(&a->v, a->vb, x, v, C, C, L);
    const float scale = 1.0f / sqrtf((float)HD);
    for (int h = 0; h < C / HD; h++) {
        const float *Q = q + (size_t)h * HD * L, *K = k + (size_t)h * HD * L, *V = v + (size_t)h * HD * L;
        float *Oh = o + (size_t)h * HD * L;
        for (int i = 0; i < L; i++) {
            float mx = -1e30f;
            for (int j = 0; j < L; j++) {
                float s = 0;
                for (int d = 0; d < HD; d++) s += Q[(size_t)d * L + i] * K[(size_t)d * L + j];
                int r = j - i;
                if (r >= -ST_WIN && r <= ST_WIN)
                    for (int d = 0; d < HD; d++) s += Q[(size_t)d * L + i] * a->ek[(r + ST_WIN) * HD + d];
                sc[j] = s * scale;
                if (sc[j] > mx) mx = sc[j];
            }
            float sum = 0;
            for (int j = 0; j < L; j++) { sc[j] = expf(sc[j] - mx); sum += sc[j]; }
            for (int j = 0; j < L; j++) sc[j] /= sum;
            for (int d = 0; d < HD; d++) {
                float acc = 0;
                for (int j = 0; j < L; j++) acc += sc[j] * V[(size_t)d * L + j];
                for (int r = -ST_WIN; r <= ST_WIN; r++)
                    if (i + r >= 0 && i + r < L) acc += sc[i + r] * a->ev[(r + ST_WIN) * HD + d];
                Oh[(size_t)d * L + i] = acc;
            }
        }
    }
}

/* Utterance duration in seconds before the speed factor: ids are Supertonic text ids, style the voice's dp style
 * (128 floats). swap puts the style before the sentence vector (parity check only). */
static float st_duration(const st_dp_t *s, const int *ids, int n, const float *style, int swap)
{
    const int L = n + 1, C = ST_C;
    float *x = malloc(sizeof(float) * (size_t)C * L * 7 + sizeof(float) * (size_t)ST_FF * L + sizeof(float) * L);
    if (!x) return -1.0f;
    float *xc = x + (size_t)C * L, *r = xc + (size_t)C * L, *q = r + (size_t)C * L, *k = q + (size_t)C * L;
    float *v = k + (size_t)C * L, *o = v + (size_t)C * L, *h = o + (size_t)C * L, *sc = h + (size_t)ST_FF * L;
    for (int c = 0; c < C; c++) {
        x[(size_t)c * L] = s->sent_tok[c];
        for (int t = 0; t < n; t++) x[(size_t)c * L + t + 1] = s->emb[(size_t)ids[t] * C + c];
    }
    for (int i = 0; i < 6; i++) {
        const st_cnx_t *b = &s->dpc[i];
        for (int c = 0; c < C; c++)
            for (int t = 0; t < L; t++) {
                float acc = b->dwb[c];
                for (int j = 0; j < 5; j++) {
                    int tt = t + j - 2;
                    tt = tt < 0 ? 0 : tt >= L ? L - 1 : tt;
                    acc += b->dw[c * 5 + j] * x[(size_t)c * L + tt];
                }
                r[(size_t)c * L + t] = acc;
            }
        st_ln(r, b->lnw, b->lnb, C, L);
        st_conv1(&b->p1, b->p1b, r, h, ST_FF, C, L);
        for (size_t e = 0; e < (size_t)ST_FF * L; e++) h[e] = 0.5f * h[e] * (1.0f + erff(h[e] * 0.70710678f));
        st_conv1(&b->p2, b->p2b, h, r, C, ST_FF, L);
        for (int c = 0; c < C; c++)
            for (int t = 0; t < L; t++) x[(size_t)c * L + t] += b->gamma[c] * r[(size_t)c * L + t];
    }
    memcpy(xc, x, sizeof(float) * (size_t)C * L);
    for (int i = 0; i < 2; i++) {
        const st_att_t *a = &s->dpa[i];
        st_attend(a, x, q, k, v, o, sc, ST_C, ST_HD, L);
        st_conv1(&a->o, a->ob, o, r, C, C, L);
        for (size_t e = 0; e < (size_t)C * L; e++) x[e] += r[e];
        st_ln(x, a->n1w, a->n1b, C, L);
        st_conv1(&a->f1, a->f1b, x, h, ST_FF, C, L);
        for (size_t e = 0; e < (size_t)ST_FF * L; e++) h[e] = h[e] > 0 ? h[e] : 0;
        st_conv1(&a->f2, a->f2b, h, r, C, ST_FF, L);
        for (size_t e = 0; e < (size_t)C * L; e++) x[e] += r[e];
        st_ln(x, a->n2w, a->n2b, C, L);
    }
    float z[192];
    float *sent = swap ? z + 128 : z, *sty = swap ? z : z + C;
    for (int oo = 0; oo < C; oo++) {
        float acc = 0;
        for (int c = 0; c < C; c++) acc += s->proj[oo * C + c] * (x[(size_t)c * L] + xc[(size_t)c * L]);
        sent[oo] = acc;
    }
    memcpy(sty, style, sizeof(float) * 128);
    float out = s->g1b[0];
    for (int oo = 0; oo < 128; oo++) {
        float g = s->g0b[oo];
        for (int e = 0; e < 192; e++) g += s->g0[oo * 192 + e] * z[e];
        g = g < 0 ? g * s->prelu[0] : g;
        out += s->g1[oo] * g;
    }
    free(x);
    return expf(out);
}

/* Vocoder: latents [144][L] to 44.1 kHz audio, 3072 samples per latent frame. Causal convolutions repeat the
 * first column on the left. */
#define ST_VC 512
#define ST_VFF 2048

typedef struct {
    const float *scale, *std, *mean, *emb, *embb, *bnw, *bnb, *bnm, *bnv, *h1, *h1b, *act;
    st_w_t h2;
    st_cnx_t cnx[10];
} st_voc_t;

static const int st_voc_dil[10] = {1, 2, 4, 1, 2, 4, 1, 1, 1, 1};

static int st_voc_load(tstt_model *m, st_voc_t *v)
{
    v->scale = F32(m, "voc:Div#1", 1, 0);
    v->std = F32(m, "voc:Mul#1", 24, 0);
    v->mean = F32(m, "voc:Add#1", 24, 0);
    v->emb = F32(m, "voc:embed/net/Conv#1", (size_t)ST_VC * 24 * 7, 0);
    v->embb = F32(m, "voc:embed/net/Conv#2", ST_VC, 0);
    for (int i = 0; i < 10; i++) {
        st_cnx_t *c = &v->cnx[i];
        c->dw = st_f32(m, ST_VC * 7, "voc:convnext.%d/dwconv/net/Conv#1", i);
        c->dwb = st_f32(m, ST_VC, "voc:convnext.%d/dwconv/net/Conv#2", i);
        c->lnw = st_f32(m, ST_VC, "voc:convnext.%d/norm/norm/LayerNormalization#1", i);
        c->lnb = st_f32(m, ST_VC, "voc:convnext.%d/norm/norm/LayerNormalization#2", i);
        c->p1 = st_wf(m, ST_VFF, ST_VC, "voc:convnext.%d/pwconv1/Conv#1", i);
        c->p1b = st_f32(m, ST_VFF, "voc:convnext.%d/pwconv1/Conv#2", i);
        c->p2 = st_wf(m, ST_VC, ST_VFF, "voc:convnext.%d/pwconv2/Conv#1", i);
        c->p2b = st_f32(m, ST_VC, "voc:convnext.%d/pwconv2/Conv#2", i);
        c->gamma = st_f32(m, ST_VC, "voc:convnext.%d/Mul#0", i);
    }
    v->bnw = F32(m, "voc:final_norm/BatchNormalization#1", ST_VC, 0);
    v->bnb = F32(m, "voc:final_norm/BatchNormalization#2", ST_VC, 0);
    v->bnm = F32(m, "voc:final_norm/BatchNormalization#3", ST_VC, 0);
    v->bnv = F32(m, "voc:final_norm/BatchNormalization#4", ST_VC, 0);
    v->h1 = F32(m, "voc:head/layer1/net/Conv#1", (size_t)ST_VFF * ST_VC * 3, 0);
    v->h1b = F32(m, "voc:head/layer1/net/Conv#2", ST_VFF, 0);
    v->act = F32(m, "voc:head/act/PRelu#1", 1, 0);
    v->h2 = st_w(m, ST_VC, ST_VFF, "voc:head/layer2/Conv#1");
    return m->err ? -1 : 0;
}

/* Causal convolution, kernel K, dilation 1: y[o][t] = b[o] + sum W[o][c][j] * x[c][max(t + j - K + 1, 0)]. */
static void st_cconv(const float *W, const float *b, const float *x, float *y, int O, int C, int K, int T)
{
    for (int o = 0; o < O; o++) {
        float *yr = y + (size_t)o * T;
        for (int t = 0; t < T; t++) yr[t] = b ? b[o] : 0.0f;
        for (int c = 0; c < C; c++) {
            const float *xr = x + (size_t)c * T;
            for (int j = 0; j < K; j++) {
                const float w = W[((size_t)o * C + c) * K + j];
                const int s = K - 1 - j, edge = s < T ? s : T;
                for (int t = 0; t < edge; t++) yr[t] += w * xr[0];
                for (int t = edge; t < T; t++) yr[t] += w * xr[t - s];
            }
        }
    }
}

/* Writes L * 3072 samples to out. Returns 0, or -1 when memory runs out. */
static int st_vocode(const st_voc_t *v, const float *lat, int L, float *out)
{
    const int T = L * 6;
    float *x0 = malloc(sizeof(float) * 24 * T), *x = malloc(sizeof(float) * ST_VC * T);
    float *y = malloc(sizeof(float) * ST_VC * T), *h = malloc(sizeof(float) * ST_VFF * T);
    int rc = -1;
    if (!x0 || !x || !y || !h) goto done;
    for (int c = 0; c < 24; c++)
        for (int t = 0; t < L; t++)
            for (int k = 0; k < 6; k++)
                x0[(size_t)c * T + t * 6 + k] = lat[(size_t)(c * 6 + k) * L + t] / v->scale[0] * v->std[c] + v->mean[c];
    st_cconv(v->emb, v->embb, x0, x, ST_VC, 24, 7, T);
    for (int i = 0; i < 10; i++) {
        const st_cnx_t *c = &v->cnx[i];
        const int d = st_voc_dil[i];
        for (int ch = 0; ch < ST_VC; ch++) {
            const float *xr = x + (size_t)ch * T, *k = c->dw + ch * 7;
            float *yr = y + (size_t)ch * T;
            for (int t = 0; t < T; t++) {
                float s = c->dwb[ch];
                for (int j = 0; j < 7; j++) {
                    const int at = t + (j - 6) * d;
                    s += k[j] * xr[at < 0 ? 0 : at];
                }
                yr[t] = s;
            }
        }
        st_ln(y, c->lnw, c->lnb, ST_VC, T);
        st_conv1(&c->p1, c->p1b, y, h, ST_VFF, ST_VC, T);
        for (size_t n = 0; n < (size_t)ST_VFF * T; n++) h[n] = 0.5f * h[n] * (1.0f + erff(h[n] * 0.70710678f));
        st_conv1(&c->p2, c->p2b, h, y, ST_VC, ST_VFF, T);
        for (int ch = 0; ch < ST_VC; ch++)
            for (int t = 0; t < T; t++) x[(size_t)ch * T + t] += c->gamma[ch] * y[(size_t)ch * T + t];
    }
    for (int ch = 0; ch < ST_VC; ch++) {
        const float a = v->bnw[ch] / sqrtf(v->bnv[ch] + 1e-5f), b = v->bnb[ch] - v->bnm[ch] * a;
        for (int t = 0; t < T; t++) x[(size_t)ch * T + t] = x[(size_t)ch * T + t] * a + b;
    }
    st_cconv(v->h1, v->h1b, x, h, ST_VFF, ST_VC, 3, T);
    for (size_t n = 0; n < (size_t)ST_VFF * T; n++) if (h[n] < 0) h[n] *= v->act[0];
    st_conv1(&v->h2, NULL, h, y, ST_VC, ST_VFF, T);
    for (int t = 0; t < T; t++)
        for (int ch = 0; ch < ST_VC; ch++) out[(size_t)t * ST_VC + ch] = y[(size_t)ch * T + t];
    rc = 0;
done:
    free(x0); free(x); free(y); free(h);
    return rc;
}

/* Text encoder: Supertonic ids and the voice's ttl style [50][256] to text features [256][n]. */
#define ST_TC 256
#define ST_TFF 1024
#define ST_THD 64
#define ST_SK 50

typedef struct {
    const float *emb, *skey, *nw, *nb;
    const float *w[2][4], *b[2][4]; /* query, key, value, out; W is [in][out] */
    st_cnx_t cnx[6];
    st_att_t att[4];
} st_te_t;

static const int st_te_dil[6] = {1, 1, 2, 2, 4, 4};

static void st_cnx_load(tstt_model *m, st_cnx_t *c, const char *g, int i, int C, int FF)
{
    char f[160];
#define ST_N(field, n, part) (snprintf(f, sizeof f, "%s:convnext/convnext.%%d/" part, g), c->field = st_f32(m, n, f, i))
    ST_N(dw, (size_t)C * 5, "dwconv/Conv#1");
    ST_N(dwb, C, "dwconv/Conv#2");
    ST_N(lnw, C, "norm/norm/LayerNormalization#1");
    ST_N(lnb, C, "norm/norm/LayerNormalization#2");
    ST_N(p1b, FF, "pwconv1/Conv#2");
    ST_N(p2b, C, "pwconv2/Conv#2");
    ST_N(gamma, C, "Mul_2#0");
#undef ST_N
    snprintf(f, sizeof f, "%s:convnext/convnext.%d/pwconv1/Conv#1", g, i);
    c->p1 = st_w(m, FF, C, f);
    snprintf(f, sizeof f, "%s:convnext/convnext.%d/pwconv2/Conv#1", g, i);
    c->p2 = st_w(m, C, FF, f);
}

static void st_att_load(tstt_model *m, st_att_t *a, const char *g, int i, int C, int HD, int FF)
{
    char f[160];
#define ST_N(field, n, part) (snprintf(f, sizeof f, "%s:attn_encoder/" part, g), a->field = st_f32(m, n, f, i))
#define ST_Q(field, part, N, K) (snprintf(f, sizeof f, "%s:" part "/Conv#1", g, i), a->field = st_w(m, N, K, f))
    ST_Q(q, "attn_encoder/attn_layers.%d/conv_q", C, C);
    ST_N(qb, C, "attn_layers.%%d/conv_q/Conv#2");
    ST_Q(k, "attn_encoder/attn_layers.%d/conv_k", C, C);
    ST_N(kb, C, "attn_layers.%%d/conv_k/Conv#2");
    ST_Q(v, "attn_encoder/attn_layers.%d/conv_v", C, C);
    ST_N(vb, C, "attn_layers.%%d/conv_v/Conv#2");
    ST_Q(o, "attn_encoder/attn_layers.%d/conv_o", C, C);
    ST_N(ob, C, "attn_layers.%%d/conv_o/Conv#2");
    ST_N(ek, (2 * ST_WIN + 1) * HD, "attn_layers.%%d/Pad#0");
    ST_N(ev, (2 * ST_WIN + 1) * HD, "attn_layers.%%d/Pad_5#0");
    ST_N(n1w, C, "norm_layers_1.%%d/norm/LayerNormalization#1");
    ST_N(n1b, C, "norm_layers_1.%%d/norm/LayerNormalization#2");
    ST_Q(f1, "attn_encoder/ffn_layers.%d/conv_1", FF, C);
    ST_N(f1b, FF, "ffn_layers.%%d/conv_1/Conv#2");
    ST_Q(f2, "attn_encoder/ffn_layers.%d/conv_2", C, FF);
    ST_N(f2b, C, "ffn_layers.%%d/conv_2/Conv#2");
    ST_N(n2w, C, "norm_layers_2.%%d/norm/LayerNormalization#1");
    ST_N(n2b, C, "norm_layers_2.%%d/norm/LayerNormalization#2");
#undef ST_N
#undef ST_Q
}

/* One ConvNeXt block in place on x [C][L]: depthwise k5 with dilation d and edge padding, LN, pw GELU pw, gamma
 * residual. r is C*L scratch, h FF*L. */
static void st_cnx(const st_cnx_t *b, float *x, float *r, float *h, int C, int FF, int L, int d)
{
    for (int c = 0; c < C; c++)
        for (int t = 0; t < L; t++) {
            float acc = b->dwb[c];
            for (int j = 0; j < 5; j++) {
                int tt = t + (j - 2) * d;
                tt = tt < 0 ? 0 : tt >= L ? L - 1 : tt;
                acc += b->dw[c * 5 + j] * x[(size_t)c * L + tt];
            }
            r[(size_t)c * L + t] = acc;
        }
    st_ln(r, b->lnw, b->lnb, C, L);
    st_conv1(&b->p1, b->p1b, r, h, FF, C, L);
    for (size_t e = 0; e < (size_t)FF * L; e++) h[e] = 0.5f * h[e] * (1.0f + erff(h[e] * 0.70710678f));
    st_conv1(&b->p2, b->p2b, h, r, C, FF, L);
    for (int c = 0; c < C; c++)
        for (int t = 0; t < L; t++) x[(size_t)c * L + t] += b->gamma[c] * r[(size_t)c * L + t];
}

/* One self-attention layer with its feed-forward part, in place on x [C][L]. */
static void st_att_layer(const st_att_t *a, float *x, float *q, float *k, float *v, float *o, float *r, float *h,
                         float *sc, int C, int HD, int FF, int L)
{
    const size_t cl = (size_t)C * L;
    st_attend(a, x, q, k, v, o, sc, C, HD, L);
    st_conv1(&a->o, a->ob, o, r, C, C, L);
    for (size_t e = 0; e < cl; e++) x[e] += r[e];
    st_ln(x, a->n1w, a->n1b, C, L);
    st_conv1(&a->f1, a->f1b, x, h, FF, C, L);
    for (size_t e = 0; e < (size_t)FF * L; e++) h[e] = h[e] > 0 ? h[e] : 0;
    st_conv1(&a->f2, a->f2b, h, r, C, FF, L);
    for (size_t e = 0; e < cl; e++) x[e] += r[e];
    st_ln(x, a->n2w, a->n2b, C, L);
}

static int st_te_load(tstt_model *m, st_te_t *e)
{
    static const char *const part[4] = {"W_query", "W_key", "W_value", "out_fc"};
    char name[160];
    memset(e, 0, sizeof *e);
    e->emb = F32(m, "te:text_embedder/char_embedder/Gather#0", (size_t)ST_VOCAB * ST_TC, 0);
    e->skey = F32(m, "te:Expand#0", ST_SK * ST_TC, 0);
    e->nw = F32(m, "te:norm/norm/LayerNormalization#1", ST_TC, 0);
    e->nb = F32(m, "te:norm/norm/LayerNormalization#2", ST_TC, 0);
    for (int i = 0; i < 6; i++) st_cnx_load(m, &e->cnx[i], "te", i, ST_TC, ST_TFF);
    for (int i = 0; i < 4; i++) st_att_load(m, &e->att[i], "te", i, ST_TC, ST_THD, ST_TFF);
    for (int j = 0; j < 2; j++)
        for (int p = 0; p < 4; p++) {
            snprintf(name, sizeof name, "te:attention%d/%s/linear/MatMul#1", j + 1, part[p]);
            e->w[j][p] = F32(m, name, ST_TC * ST_TC, 0);
            snprintf(name, sizeof name, "te:attention%d/%s/linear/Add#0", j + 1, part[p]);
            e->b[j][p] = F32(m, name, ST_TC, 0);
        }
    return m->err ? -1 : 0;
}

/* out [256][n] = text features for ids, conditioned on the voice's ttl style [50][256]. */
static int st_text_encode(const st_te_t *e, const int *ids, int n, const float *style, float *out)
{
    const int L = n, C = ST_TC, SH = 128, scl = L > ST_SK ? L : ST_SK;
    const size_t cl = (size_t)C * L;
    float *x = malloc(sizeof(float) * (cl * 7 + (size_t)ST_TFF * L + (size_t)scl + 2u * ST_SK * C));
    if (!x) return -1;
    float *x5 = x + cl, *r = x5 + cl, *q = r + cl, *k = q + cl, *v = k + cl, *o = v + cl, *h = o + cl;
    float *sc = h + (size_t)ST_TFF * L, *sk = sc + scl, *sv = sk + (size_t)ST_SK * C;
    for (int c = 0; c < C; c++)
        for (int t = 0; t < L; t++) x[(size_t)c * L + t] = e->emb[(size_t)ids[t] * C + c];
    for (int i = 0; i < 6; i++) st_cnx(&e->cnx[i], x, r, h, C, ST_TFF, L, st_te_dil[i]);
    memcpy(x5, x, sizeof(float) * cl);
    for (int i = 0; i < 4; i++) st_att_layer(&e->att[i], x, q, k, v, o, r, h, sc, C, ST_THD, ST_TFF, L);
    for (size_t i = 0; i < cl; i++) x[i] += x5[i];
    memcpy(x5, x, sizeof(float) * cl); /* x5 now holds the residual of both style attentions */
    for (int j = 0; j < 2; j++) {
        const float *const *w = e->w[j], *const *b = e->b[j];
        for (int t = 0; t < L; t++)
            for (int oo = 0; oo < C; oo++) {
                float acc = b[0][oo];
                for (int c = 0; c < C; c++) acc += x[(size_t)c * L + t] * w[0][(size_t)c * C + oo];
                q[(size_t)t * C + oo] = acc;
            }
        for (int s = 0; s < ST_SK; s++)
            for (int oo = 0; oo < C; oo++) {
                float ak = b[1][oo], av = b[2][oo];
                for (int c = 0; c < C; c++) {
                    ak += e->skey[(size_t)s * C + c] * w[1][(size_t)c * C + oo];
                    av += style[(size_t)s * C + c] * w[2][(size_t)c * C + oo];
                }
                sk[(size_t)s * C + oo] = tanhf(ak);
                sv[(size_t)s * C + oo] = av;
            }
        for (int t = 0; t < L; t++)
            for (int hh = 0; hh < C / SH; hh++) {
                float mx = -1e30f, sum = 0;
                for (int s = 0; s < ST_SK; s++) {
                    float acc = 0;
                    for (int d = 0; d < SH; d++) acc += q[(size_t)t * C + hh * SH + d] * sk[(size_t)s * C + hh * SH + d];
                    sc[s] = acc / 16.0f;
                    if (sc[s] > mx) mx = sc[s];
                }
                for (int s = 0; s < ST_SK; s++) { sc[s] = expf(sc[s] - mx); sum += sc[s]; }
                for (int d = 0; d < SH; d++) {
                    float acc = 0;
                    for (int s = 0; s < ST_SK; s++) acc += sc[s] * sv[(size_t)s * C + hh * SH + d];
                    o[(size_t)t * C + hh * SH + d] = acc / sum;
                }
            }
        for (int t = 0; t < L; t++)
            for (int oo = 0; oo < C; oo++) {
                float acc = b[3][oo] + x5[(size_t)oo * L + t];
                for (int c = 0; c < C; c++) acc += o[(size_t)t * C + c] * w[3][(size_t)c * C + oo];
                r[(size_t)oo * L + t] = acc;
            }
        memcpy(x, r, sizeof(float) * cl);
    }
    st_ln(x, e->nw, e->nb, C, L);
    memcpy(out, x, sizeof(float) * cl);
    free(x);
    return 0;
}

/* ---- vector estimator (flow-matching velocity field) ---- */
#define ST_EC 512
#define ST_EFF 2048
#define ST_LAT 144

typedef struct {
    const float *tscale, *tfreq, *m0, *m0b, *m2, *m2b, *pinb, *poutb, *theta, *ckey, *utext, *ukey, *uval, *cfga, *cfgb;
    st_w_t pin, pout;
    st_cnx_t cnx[24][4], last[4];
    const float *lin[24], *linb[24], *aw[24][4], *ab[24][4], *nw[24], *nb[24];
} st_ve_t;

static void st_cnx_loadp(tstt_model *m, st_cnx_t *c, const char *pre, int C, int FF)
{
    char f[192];
#define ST_N(field, n, part) (snprintf(f, sizeof f, "%s" part, pre), c->field = F32(m, f, n, 0))
#define ST_Q(field, part, N, K) (snprintf(f, sizeof f, "%s" part, pre), c->field = st_w(m, N, K, f))
    ST_N(dw, (size_t)C * 5, "dwconv/Conv#1");
    ST_N(dwb, C, "dwconv/Conv#2");
    ST_N(lnw, C, "norm/norm/LayerNormalization#1");
    ST_N(lnb, C, "norm/norm/LayerNormalization#2");
    ST_N(p1b, FF, "pwconv1/Conv#2");
    ST_N(p2b, C, "pwconv2/Conv#2");
    ST_N(gamma, C, "Mul_2#0");
#undef ST_N
#undef ST_Q
    snprintf(f, sizeof f, "%spwconv1/Conv#1", pre);
    c->p1 = st_w(m, FF, C, f);
    snprintf(f, sizeof f, "%spwconv2/Conv#1", pre);
    c->p2 = st_w(m, C, FF, f);
}

static int st_ve_load(tstt_model *m, st_ve_t *e)
{
    static const char *const part[4] = {"W_query", "W_key", "W_value", "out_fc"};
    static const int xa[4][2] = {{ST_EC, ST_EC}, {ST_TC, ST_EC}, {ST_TC, ST_EC}, {ST_EC, ST_EC}};
    static const int sa[4][2] = {{ST_EC, ST_TC}, {ST_TC, ST_TC}, {ST_TC, ST_TC}, {ST_TC, ST_EC}};
    char pre[160], name[192];
    memset(e, 0, sizeof *e);
    e->tscale = F32(m, "ve:time_encoder/sinusoidal/Mul#1", 1, 0);
    e->tfreq = F32(m, "ve:time_encoder/sinusoidal/Mul_1#1", 32, 0);
    e->m0 = F32(m, "ve:time_encoder/mlp/mlp.0/linear/Gemm#1", 256 * 64, 0);
    e->m0b = F32(m, "ve:time_encoder/mlp/mlp.0/linear/Gemm#2", 256, 0);
    e->m2 = F32(m, "ve:time_encoder/mlp/mlp.2/linear/Gemm#1", 64 * 256, 0);
    e->m2b = F32(m, "ve:time_encoder/mlp/mlp.2/linear/Gemm#2", 64, 0);
    e->pin = st_w(m, ST_EC, ST_LAT, "ve:proj_in/net/Conv#1");
    e->pinb = F32(m, "ve:proj_in/net/Conv#2", ST_EC, 1);
    e->pout = st_w(m, ST_LAT, ST_EC, "ve:proj_out/net/Conv#1");
    e->poutb = F32(m, "ve:proj_out/net/Conv#2", ST_LAT, 1);
    e->theta = F32(m, "ve:main_blocks.3/attn/Mul#1", 32, 0);
    e->ckey = F32(m, "ve:Tile#0", ST_SK * ST_TC, 0);
    e->utext = F32(m, "ve:Expand_1#0", ST_TC, 0);
    e->ukey = F32(m, "ve:Expand_2#0", ST_SK * ST_TC, 0);
    e->uval = F32(m, "ve:Expand_3#0", ST_SK * ST_TC, 0);
    e->cfga = F32(m, "ve:Mul_1#1", 1, 0);
    e->cfgb = F32(m, "ve:Mul_2#1", 1, 0);
    for (int i = 0; i < 24; i++) {
        const int kind = i % 6;
        if (kind == 0 || kind == 2 || kind == 4)
            for (int j = 0; j < (kind == 0 ? 4 : 1); j++) {
                snprintf(pre, sizeof pre, "ve:main_blocks.%d/convnext.%d/", i, j);
                st_cnx_loadp(m, &e->cnx[i][j], pre, ST_EC, ST_EFF);
            }
        else if (kind == 1) {
            snprintf(name, sizeof name, "ve:main_blocks.%d/linear/linear/MatMul#1", i);
            e->lin[i] = F32(m, name, 64 * ST_EC, 0);
            snprintf(name, sizeof name, "ve:main_blocks.%d/linear/linear/Add#0", i);
            e->linb[i] = F32(m, name, ST_EC, 0);
        } else {
            const char *blk = kind == 3 ? "attn" : "attention";
            for (int p = 0; p < 4; p++) {
                const int *d = kind == 3 ? xa[p] : sa[p];
                snprintf(name, sizeof name, "ve:main_blocks.%d/%s/%s/linear/MatMul#1", i, blk, part[p]);
                e->aw[i][p] = F32(m, name, (size_t)d[0] * d[1], 0);
                snprintf(name, sizeof name, "ve:main_blocks.%d/%s/%s/linear/Add#0", i, blk, part[p]);
                e->ab[i][p] = F32(m, name, d[1], 0);
            }
            snprintf(name, sizeof name, "ve:main_blocks.%d/norm/norm/LayerNormalization#1", i);
            e->nw[i] = F32(m, name, ST_EC, 0);
            snprintf(name, sizeof name, "ve:main_blocks.%d/norm/norm/LayerNormalization#2", i);
            e->nb[i] = F32(m, name, ST_EC, 0);
        }
    }
    for (int j = 0; j < 4; j++) {
        snprintf(pre, sizeof pre, "ve:last_convnext/convnext.%d/", j);
        st_cnx_loadp(m, &e->last[j], pre, ST_EC, ST_EFF);
    }
    return m->err ? -1 : 0;
}

/* Rotary position on n rows of D values, H heads; each head rotates its first half against its second half. */
static void st_rope(float *q, int n, int D, int H, const float *theta)
{
    const int hd = D / H, half = hd / 2;
    for (int p = 0; p < n; p++)
        for (int h = 0; h < H; h++)
            for (int i = 0; i < half; i++) {
                const float ang = (float)p / (float)n * theta[i], c = cosf(ang), s = sinf(ang);
                float *a = &q[(size_t)p * D + h * hd + i], *b = a + half;
                const float A = *a, B = *b;
                *a = A * c - B * s;
                *b = A * s + B * c;
            }
}

/* Cross attention from x [C][L] to S rows of KC features (element (c,s) at kin[c*kcs + s*kss]); writes
 * out [C][L] = attention output projected back to C channels (bias included, no residual). */
static void st_xatt(const float *x, int L, int C, const float *kin, const float *vin, size_t kcs, size_t kss, size_t vcs,
                    size_t vss, int S, int KC, const float *const *w, const float *const *b, int D, int H, int tanhk,
                    const float *theta, float *q, float *k, float *v, float *o, float *sc, float *out)
{
    const int hd = D / H;
    for (int t = 0; t < L; t++) {
        float *qr = q + (size_t)t * D;
        for (int j = 0; j < D; j++) qr[j] = b[0][j];
        for (int c = 0; c < C; c++) {
            const float xv = x[(size_t)c * L + t], *wr = w[0] + (size_t)c * D;
            for (int j = 0; j < D; j++) qr[j] += xv * wr[j];
        }
    }
    for (int s = 0; s < S; s++) {
        float *kr = k + (size_t)s * D, *vr = v + (size_t)s * D;
        for (int j = 0; j < D; j++) { kr[j] = b[1][j]; vr[j] = b[2][j]; }
        for (int c = 0; c < KC; c++) {
            const float kv = kin[c * kcs + s * kss], vv = vin[c * vcs + s * vss];
            const float *wk = w[1] + (size_t)c * D, *wv = w[2] + (size_t)c * D;
            for (int j = 0; j < D; j++) { kr[j] += kv * wk[j]; vr[j] += vv * wv[j]; }
        }
        if (tanhk) for (int j = 0; j < D; j++) kr[j] = tanhf(kr[j]);
    }
    if (theta) {
        st_rope(q, L, D, H, theta);
        st_rope(k, S, D, H, theta);
    }
    for (int t = 0; t < L; t++)
        for (int h = 0; h < H; h++) {
            float mx = -1e30f, sum = 0;
            for (int s = 0; s < S; s++) {
                float acc = 0;
                for (int d = 0; d < hd; d++) acc += q[(size_t)t * D + h * hd + d] * k[(size_t)s * D + h * hd + d];
                sc[s] = acc / 16.0f;
                if (sc[s] > mx) mx = sc[s];
            }
            for (int s = 0; s < S; s++) { sc[s] = expf(sc[s] - mx); sum += sc[s]; }
            for (int d = 0; d < hd; d++) {
                float acc = 0;
                for (int s = 0; s < S; s++) acc += sc[s] * v[(size_t)s * D + h * hd + d];
                o[(size_t)t * D + h * hd + d] = acc / sum;
            }
        }
    float row[C];
    for (int t = 0; t < L; t++) {
        for (int c = 0; c < C; c++) row[c] = b[3][c];
        for (int j = 0; j < D; j++) {
            const float ov = o[(size_t)t * D + j], *wr = w[3] + (size_t)j * C;
            for (int c = 0; c < C; c++) row[c] += ov * wr[c];
        }
        for (int c = 0; c < C; c++) out[(size_t)c * L + t] = row[c];
    }
}

/* One velocity evaluation. te: text features, element (c,s) at te[c*tcs + s*tss]; keys/vals [50][256]. */
static void st_ve_eval(const st_ve_t *e, const float *xin, int L, const float *te, size_t tcs, size_t tss, int T,
                       const float *keys, const float *vals, const float *temb, float *buf, float *vout)
{
    const int C = ST_EC, S = T > ST_SK ? T : ST_SK;
    const size_t cl = (size_t)C * L;
    float *x = buf, *r = x + cl, *h = r + cl, *q = h + (size_t)ST_EFF * L, *k = q + cl, *v = k + (size_t)S * C,
          *o = v + (size_t)S * C, *sc = o + cl;
    st_conv1(&e->pin, e->pinb, xin, x, C, ST_LAT, L);
    for (int i = 0; i < 24; i++) {
        const int kind = i % 6;
        if (kind == 0)
            for (int j = 0; j < 4; j++) st_cnx(&e->cnx[i][j], x, r, h, C, ST_EFF, L, 1 << j);
        else if (kind == 2 || kind == 4)
            st_cnx(&e->cnx[i][0], x, r, h, C, ST_EFF, L, 1);
        else if (kind == 1)
            for (int c = 0; c < C; c++) {
                float acc = e->linb[i][c];
                for (int j = 0; j < 64; j++) acc += temb[j] * e->lin[i][(size_t)j * C + c];
                for (int t = 0; t < L; t++) x[(size_t)c * L + t] += acc;
            }
        else {
            if (kind == 3)
                st_xatt(x, L, C, te, te, tcs, tss, tcs, tss, T, ST_TC, e->aw[i], e->ab[i], C, 8, 0, e->theta, q, k, v, o,
                        sc, r);
            else
                st_xatt(x, L, C, keys, vals, 1, ST_TC, 1, ST_TC, ST_SK, ST_TC, e->aw[i], e->ab[i], ST_TC, 2, 1, NULL, q,
                        k, v, o, sc, r);
            for (size_t n = 0; n < cl; n++) x[n] += r[n];
            st_ln(x, e->nw[i], e->nb[i], C, L);
        }
    }
    for (int j = 0; j < 4; j++) st_cnx(&e->last[j], x, r, h, C, ST_EFF, L, 1);
    st_conv1(&e->pout, e->poutb, x, vout, ST_LAT, C, L);
}

/* out [144][L] = next latent after one flow step from x with classifier-free guidance. te [256][T]. */
static int st_vfield(const st_ve_t *e, const float *x, int L, const float *te, int T, const float *style, int cur,
                     int total, float *out)
{
    const int S = T > ST_SK ? T : ST_SK;
    const size_t cl = (size_t)ST_EC * L;
    float e64[64], h256[256], temb[64];
    float *buf = malloc(sizeof(float) * (cl * 4 + (size_t)ST_EFF * L + 2u * S * ST_EC + (size_t)S + 2u * ST_LAT * L));
    if (!buf) return -1;
    float *vc = buf + cl * 4 + (size_t)ST_EFF * L + 2u * S * ST_EC + (size_t)S, *vu = vc + (size_t)ST_LAT * L;
    const float t = (float)cur / (float)total;
    for (int i = 0; i < 32; i++) {
        const float a = t * e->tscale[0] * e->tfreq[i];
        e64[i] = sinf(a);
        e64[32 + i] = cosf(a);
    }
    for (int o = 0; o < 256; o++) {
        float acc = e->m0b[o];
        for (int i = 0; i < 64; i++) acc += e->m0[o * 64 + i] * e64[i];
        h256[o] = acc * tanhf(log1pf(expf(acc)));
    }
    for (int o = 0; o < 64; o++) {
        float acc = e->m2b[o];
        for (int i = 0; i < 256; i++) acc += e->m2[o * 256 + i] * h256[i];
        temb[o] = acc;
    }
    st_ve_eval(e, x, L, te, (size_t)T, 1, T, e->ckey, style, temb, buf, vc);
    st_ve_eval(e, x, L, e->utext, 1, 0, T, e->ukey, e->uval, temb, buf, vu);
    const float a = e->cfga[0], b = e->cfgb[0], dt = 1.0f / (float)total;
    for (size_t n = 0; n < (size_t)ST_LAT * L; n++) out[n] = x[n] + dt * (a * vc[n] - b * vu[n]);
    free(buf);
    return 0;
}

struct st_model { st_dp_t dp; st_te_t te; st_ve_t ve; st_voc_t voc; };
typedef struct st_model st_model_t;

static int st_load(tstt_model *m, int flags)
{
    (void)flags;
    st_model_t *s = (st_model_t *)own(m, sizeof *s);
    if (!s) return -1;
    memset(s, 0, sizeof *s);
    m->st = s;
    st_dp_load(m, &s->dp);
    st_te_load(m, &s->te);
    st_ve_load(m, &s->ve);
    st_voc_load(m, &s->voc);
    if (!st_ctx_ready) { /* the int8 GEMM path: one context for the process, threads from ST_THREADS (default 4) */
        const char *e = getenv("ST_THREADS");
        st_threads = e && atoi(e) > 0 ? atoi(e) : 4;
        if (st_threads > 16) st_threads = 16;
        st_ctx.k = m->k;
        st_ctx.pool = tstt_pool_new(st_threads);
        st_ctx_ready = 1;
    }
    return m->err ? -1 : 0;
}


/* ---- text front end (supertonic core.py _preprocess_text) ---- */
static const uint8_t *st_bytes(tstt_model *m, const char *name, uint64_t *len) {
    const tdir_t *t = find(m, name);
    if (!t || t->dtype != DT_BYTES) { fail(m, "missing bytes %s", name); return NULL; }
    *len = t->nbytes;
    return m->base + t->offset;
}

static int st_i32(const uint8_t *p, size_t i) { int32_t v; memcpy(&v, p + 4 * i, 4); return v; }

static int st_emoji(uint32_t c) {
    static const uint32_t r[][2] = {{0x1F600,0x1F64F},{0x1F300,0x1F5FF},{0x1F680,0x1F6FF},{0x1F700,0x1F77F},
        {0x1F780,0x1F7FF},{0x1F800,0x1F8FF},{0x1F900,0x1F9FF},{0x1FA00,0x1FA6F},{0x1FA70,0x1FAFF},{0x2600,0x26FF},
        {0x2700,0x27BF},{0x1F1E6,0x1F1FF}};
    for (size_t i = 0; i < sizeof r / sizeof r[0]; i++) if (c >= r[i][0] && c <= r[i][1]) return 1;
    return 0;
}

static int st_quote(uint32_t c) { return c == '"' || c == '\'' || c == '`'; }

/* Replaces each occurrence of the ASCII pattern pat in b[0..n) with rep; returns the new length (cap bounded). */
static int st_subst(uint32_t *b, int n, int cap, const char *pat, const char *rep) {
    int pl = (int)strlen(pat), rl = (int)strlen(rep);
    for (int i = 0; i + pl <= n; i++) {
        int k = 0;
        while (k < pl && b[i + k] == (uint32_t)(unsigned char)pat[k]) k++;
        if (k < pl) continue;
        if (n - pl + rl > cap) return n;
        memmove(b + i + rl, b + i + pl, sizeof(uint32_t) * (size_t)(n - i - pl));
        for (k = 0; k < rl; k++) b[i + k] = (uint32_t)(unsigned char)rep[k];
        n += rl - pl;
        i += rl - 1;
    }
    return n;
}

/* UTF-8 text -> model ids for lang (unknown language -> "na"). Returns the id count, -1 on error.
 * *ids is malloc'd; the caller frees it. */
static int st_text_ids(tstt_model *m, const char *text, const char *lang, int **ids) {
    static const char *langs[] = {"en","ko","ja","ar","bg","cs","da","de","el","es","et","fi","fr","hi","hr","hu","id",
        "it","lt","lv","nl","pl","pt","ro","ru","sk","sl","sv","tr","uk","vi","na"};
    const char *lg = "na";
    for (size_t i = 0; lang && i < sizeof langs / sizeof langs[0]; i++) if (!strcmp(lang, langs[i])) lg = langs[i];
    uint64_t ulen, nlen;
    const uint8_t *ux = st_bytes(m, "st.uidx", &ulen), *nf = st_bytes(m, "st.nfkd", &nlen);
    if (!ux || !nf) return -1;
    int nrow = st_i32(nf, 0);
    const uint8_t *pool = nf + 4 + (size_t)nrow * 12;
    size_t tl = strlen(text);
    int cap = (int)tl * 8 + 64, n = 0;
    uint32_t *a = (uint32_t *)malloc(sizeof(uint32_t) * (size_t)cap), *b = (uint32_t *)malloc(sizeof(uint32_t) * (size_t)cap);
    if (!a || !b) { free(a); free(b); return -1; }
    /* UTF-8 decode + NFKD (precomputed full decompositions of BMP code points) */
    for (size_t i = 0; i < tl;) {
        unsigned char c = (unsigned char)text[i];
        uint32_t cp; int k;
        if (c < 0x80) { cp = c; k = 1; }
        else if ((c >> 5) == 6) { cp = c & 0x1f; k = 2; }
        else if ((c >> 4) == 14) { cp = c & 0x0f; k = 3; }
        else if ((c >> 3) == 30) { cp = c & 0x07; k = 4; }
        else { i++; continue; }
        if (i + (size_t)k > tl) break;
        for (int j = 1; j < k; j++) cp = (cp << 6) | ((unsigned char)text[i + j] & 0x3f);
        i += (size_t)k;
        int lo = 0, hi = nrow - 1, row = -1;
        while (cp < 0x10000 && lo <= hi) {
            int mid = (lo + hi) / 2, mc = st_i32(nf, 1 + (size_t)mid * 3);
            if (mc == (int)cp) { row = mid; break; }
            if (mc < (int)cp) lo = mid + 1; else hi = mid - 1;
        }
        if (row < 0) { if (n < cap) a[n++] = cp; continue; }
        int off = st_i32(nf, 2 + (size_t)row * 3), len = st_i32(nf, 3 + (size_t)row * 3);
        for (int j = 0; j < len && n < cap; j++) a[n++] = (uint32_t)st_i32(pool, (size_t)(off + j));
    }
    /* emojis, symbols, special characters */
    int w = 0;
    for (int i = 0; i < n; i++) {
        uint32_t c = a[i];
        if (st_emoji(c)) continue;
        if (c == 0x2013 || c == 0x2011 || c == 0x2014) c = '-';
        else if (c == 0x00AF || c == '_' || c == '[' || c == ']' || c == '|' || c == '/' || c == '#' || c == 0x2192 || c == 0x2190) c = ' ';
        else if (c == 0x201C || c == 0x201D) c = '"';
        else if (c == 0x2018 || c == 0x2019 || c == 0x00B4 || c == '`') c = '\'';
        if (c == 0x2665 || c == 0x2606 || c == 0x2661 || c == 0x00A9 || c == '\\') continue;
        a[w++] = c;
    }
    n = w;
    n = st_subst(a, n, cap, "@", " at ");
    n = st_subst(a, n, cap, "e.g.,", "for example, ");
    n = st_subst(a, n, cap, "i.e.,", "that is, ");
    /* no space before punctuation, no repeated quotes, single spaces */
    w = 0;
    for (int i = 0; i < n; i++) {
        uint32_t c = a[i];
        if (c == ',' || c == '.' || c == '!' || c == '?' || c == ';' || c == ':' || c == '\'')
            while (w > 0 && b[w - 1] == ' ') w--;
        if (st_quote(c) && w > 0 && b[w - 1] == c) continue;
        int sp = c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == 0x0B || c == 0x0C;
        if (sp) { if (w == 0 || b[w - 1] == ' ') continue; c = ' '; }
        b[w++] = c;
    }
    while (w > 0 && b[w - 1] == ' ') w--;
    static const uint32_t ends[] = {'.','!','?',';',':',',','\'','"',')',']','}',0x2026,0x3002,0x300D,0x300F,0x3011,0x3009,0x300B,0x203A,0x00BB};
    int has = 0;
    for (size_t i = 0; w > 0 && i < sizeof ends / sizeof ends[0]; i++) if (b[w - 1] == ends[i]) has = 1;
    if (w > 0 && !has && w < cap) b[w++] = '.';
    /* <lang>text</lang> -> ids */
    int *out = (int *)malloc(sizeof(int) * (size_t)(w + 16));
    if (!out) { free(a); free(b); return -1; }
    char tag[16];
    int k = 0;
    snprintf(tag, sizeof tag, "<%s>", lg);
    for (const char *p = tag; *p; p++) { int id = st_i32(ux, (unsigned char)*p); if (id >= 0) out[k++] = id; }
    for (int i = 0; i < w; i++) {
        int id = b[i] < 0x10000 ? st_i32(ux, b[i]) : -1;
        if (id >= 0) out[k++] = id;
    }
    snprintf(tag, sizeof tag, "</%s>", lg);
    for (const char *p = tag; *p; p++) { int id = st_i32(ux, (unsigned char)*p); if (id >= 0) out[k++] = id; }
    (void)ulen;
    free(a); free(b);
    *ids = out;
    return k;
}


/* ---- full synthesis: text -> 44.1 kHz mono float PCM ---- */
#define ST_SR 44100
#define ST_HOP 3072

static uint64_t st_rng(uint64_t *s) { *s ^= *s << 13; *s ^= *s >> 7; *s ^= *s << 17; return *s; }

static float st_gauss(uint64_t *s) {
    double u = ((st_rng(s) >> 11) + 1.0) / 9007199254740993.0, v = (st_rng(s) >> 11) / 9007199254740992.0;
    return (float)(sqrt(-2.0 * log(u)) * cos(6.283185307179586 * v));
}

/* Synthesizes text with preset voice (F1..F5, M1..M5). steps <= 0 -> 5, speed <= 0 -> 1.05.
 * Returns the sample count and a malloc'd buffer in *pcm, or -1. */
static int st_synthesize(tstt_model *m, const char *text, const char *lang, const char *voice, int steps, float speed,
                         uint64_t seed, float **pcm) {
    const st_model_t *s = m->st;
    char nm[64];
    snprintf(nm, sizeof nm, "voice.%s.ttl", voice);
    const float *ttl = F32(m, nm, 50 * 256, 1);
    snprintf(nm, sizeof nm, "voice.%s.dp", voice);
    const float *sdp = F32(m, nm, 128, 1);
    if (!s || !ttl || !sdp) return -1;
    if (steps <= 0) steps = 5;
    if (speed <= 0) speed = 1.05f;
    st_err = 0;
    int *ids = NULL, n = st_text_ids(m, text, lang, &ids);
    if (n <= 0) { free(ids); return -1; }
    float dur = st_duration(&s->dp, ids, n, sdp, 0) / speed;
    int L = (int)ceil(dur * ST_SR / (double)ST_HOP);
    if (L < 1) L = 1;
    float *te = (float *)malloc(sizeof(float) * 256 * (size_t)n);
    float *x = (float *)malloc(sizeof(float) * ST_LAT * (size_t)L), *y = (float *)malloc(sizeof(float) * ST_LAT * (size_t)L);
    float *wav = (float *)malloc(sizeof(float) * ST_HOP * (size_t)L);
    int rc = -1;
    if (!te || !x || !y || !wav || st_text_encode(&s->te, ids, n, ttl, te) != 0 || st_err) goto done;
    uint64_t st = seed ? seed : 0x9E3779B97F4A7C15ull;
    for (size_t i = 0; i < (size_t)ST_LAT * L; i++) x[i] = st_gauss(&st);
    for (int i = 0; i < steps; i++) {
        if (st_vfield(&s->ve, x, L, te, n, ttl, i, steps, y) != 0) goto done;
        float *t = x; x = y; y = t;
    }
    if (st_vocode(&s->voc, x, L, wav) != 0) goto done;
    if (st_err) goto done;
    rc = (int)(dur * ST_SR);
    if (rc > ST_HOP * L) rc = ST_HOP * L;
    *pcm = wav; wav = NULL;
done:
    free(ids); free(te); free(x); free(y); free(wav);
    return rc;
}
