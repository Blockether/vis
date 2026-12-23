/* GigaAM Multilingual v2 (ai-sage, MIT): Zapformer encoder (3 stacks, RoPE, gated attention, FiLM language
 * conditioning) and two RNN-T heads (raw and formatted e2e). Offline, whole-utterance mode. Weights come from
 * tools/convert_gigaam.py (.tstt version 4). Included by model.c under TSTT_GIGAAM. */
#ifdef TSTT_GIGAAM

#define GIGA_MAX_LAYERS 64
#define GIGA_MAX_LANGS 64
#define GIGA_HD 64 /* query and value head width */

typedef struct {
    int dim, heads, hid, ksz;
    lin_t f1i, f1o, f2i, f2o, qk, vg, ao, ci, co;
    const float *qkn, *cdw_w, *cdw_b, *cwm, *norm, *film_w, *film_b;
} giga_layer_t;
typedef struct {
    int ds, dim, n;
    mat_t proj, projT;
    const float *rs, *is;
} giga_stack_t;
typedef struct {
    int V; /* classes = V + 1 (blank last) */
    const float *gx;
    mat_t whh;
    lin_t enc, pred, out;
    const char **vocab;
} giga_head_t;
typedef struct giga_model {
    int nmel, E, nlang, nlang_rows, H, J, maxsym, lf_hidden, nl;
    float on_scale, on_eps;
    char langs[GIGA_MAX_LANGS][5];
    const float *window, *fb, *c1w, *c1b, *c2b, *c3b, *dww, *dwb, *lang, *rcos, *rsin, *w1l;
    mat_t c2, c3;
    lin_t pw1, pw2, fout, w1, w2;
    float *dcos, *dsin; /* DFT table [161][320] */
    giga_stack_t s[3];
    giga_layer_t l[GIGA_MAX_LAYERS];
    giga_head_t head[2]; /* 0 raw, 1 e2e */
} giga_model_t;

static inline float giga_silu(float x) { return x / (1.f + expf(-x)); }
static inline float giga_swr(float x) { return giga_silu(0.683202862739563f * x - 0.31602001190185547f) - 0.012898006476461887f * x + 0.133248575988922f; }
static inline float giga_swl(float x) { return giga_silu(0.639521598815918f * x - 2.087040662765503f) - 0.021007252857089043f * x + 0.2303316444158554f; }
static inline float giga_sig(float x) { return 1.f / (1.f + expf(-x)); }
static void giga_swr_n(float *x, size_t n) { for (size_t i = 0; i < n; i++) x[i] = giga_swr(x[i]); }
static void giga_swl_n(float *x, size_t n) { for (size_t i = 0; i < n; i++) x[i] = giga_swl(x[i]); }

static int giga_find_lang(const giga_model_t *g, const char *lang) {
    if (!lang || !lang[0] || strcmp(lang, "auto") == 0) return 0;
    for (int i = 0; i < g->nlang; i++)
        if (strcmp(g->langs[i], lang) == 0) return i + 1;
    return -1;
}

static const char **giga_vocab(tstt_model *m, const char *name, int V) {
    const tdir_t *t = find(m, name);
    if (!t || t->dtype != DT_BYTES || t->ndim != 1) { fail(m, "missing %s", name); return NULL; }
    const char **v = (const char **)own(m, sizeof(char *) * (size_t)V);
    if (!v) return NULL;
    const char *s = (const char *)(m->base + t->offset), *end = s + t->nbytes;
    for (int i = 0; i < V; i++) {
        const char *z = memchr(s, 0, (size_t)(end - s));
        if (!z) { fail(m, "%s: fewer than %d pieces", name, V); return NULL; }
        v[i] = s;
        s = z + 1;
    }
    return v;
}

static int giga_load(tstt_model *m, int flags) {
    const tdir_t *ct = find(m, "giga.cfg");
    if (!ct || ct->dtype != DT_BYTES || ct->ndim != 1 || ct->nbytes < 148) { fail(m, "missing or truncated giga.cfg"); return -1; }
    const uint8_t *cb = m->base + ct->offset;
    uint32_t u[35];
    float fl[2];
    memcpy(u, cb, sizeof u);
    memcpy(fl, cb + 140, sizeof fl);
    if (u[0] != 1 || u[2] != 3 || u[28] > GIGA_MAX_LANGS || ct->nbytes != 148ull + 4ull * u[28]) { fail(m, "bad giga.cfg"); return -1; }
    giga_model_t *g = (giga_model_t *)own(m, sizeof *g);
    if (!g) return -1;
    memset(g, 0, sizeof *g);
    m->giga = g;
    g->nmel = (int)u[1]; g->E = (int)u[27]; g->nlang = (int)u[28]; g->H = (int)u[29]; g->J = (int)u[30];
    g->maxsym = (int)u[33]; g->lf_hidden = (int)u[34]; g->on_scale = fl[0]; g->on_eps = fl[1];
    for (int i = 0; i < g->nlang; i++) { memcpy(g->langs[i], cb + 148 + 4 * i, 4); g->langs[i][4] = 0; }
    if (g->nmel != 64 || g->E < 1 || g->E > 1024 || g->H < 16 || g->H > 4096 || g->J < 16 || g->J > 4096 || g->maxsym < 1 ||
        g->lf_hidden < 16 || g->lf_hidden > 65536 || u[31] < 2 || u[31] > 262144 || u[32] < 2 || u[32] > 262144) {
        fail(m, "unsupported giga hparams"); return -1;
    }
    const int D0 = (int)u[6];
    if (D0 != 1024) { fail(m, "giga: frontend width %d", D0); return -1; }
    m->window = g->window = F32(m, "fe.window", 320, 0);
    m->fb = g->fb = F32(m, "fe.fb", 64ull * 161, 0);
    g->c1w = F32(m, "fe.c1.w", 16ull * 9, 0); g->c1b = F32(m, "fe.c1.b", 16, 0);
    g->c2 = MAT(m, "fe.c2.w", 64, 16 * 9); g->c2b = F32(m, "fe.c2.b", 64, 0);
    g->c3 = MAT(m, "fe.c3.w", 128, 64 * 9); g->c3b = F32(m, "fe.c3.b", 128, 0);
    g->dww = F32(m, "fe.cn.dw.w", 128ull * 9, 0); g->dwb = F32(m, "fe.cn.dw.b", 128, 0);
    g->pw1 = LIN(m, "fe.cn.pw1", 384, 128); g->pw2 = LIN(m, "fe.cn.pw2", 128, 384);
    g->fout = LIN(m, "fe.out", D0, 1920);
    int li = 0;
    for (int s = 0; s < 3 && !m->err; s++) {
        giga_stack_t *st = &g->s[s];
        st->ds = (int)u[3 + s]; st->dim = (int)u[6 + s]; st->n = (int)u[9 + s];
        const int heads = (int)u[12 + s], mult = (int)u[21 + s], ksz = (int)u[24 + s], Din = D0 * st->ds;
        if (st->ds < 1 || st->ds > 2 || st->dim < 16 || st->dim > 4096 || st->dim % 16 || st->n < 1 || li + st->n > GIGA_MAX_LAYERS ||
            u[15 + s] != GIGA_HD || u[18 + s] != GIGA_HD || heads < 1 || mult < 1 || mult > 8 || ksz < 1 || ksz > 63 || ksz % 2 == 0) {
            fail(m, "unsupported giga stack %d", s); return -1;
        }
        char a[32];
        nm_put(nm_u32(nm_put(a, a + sizeof a, "s"), a + sizeof a, (unsigned)s), a + sizeof a, ".proj.w");
        st->proj = MAT(m, a, st->dim, Din);
        nm_put(nm_u32(nm_put(a, a + sizeof a, "s"), a + sizeof a, (unsigned)s), a + sizeof a, ".projT.w");
        st->projT = MAT(m, a, Din, st->dim);
        nm_put(nm_u32(nm_put(a, a + sizeof a, "s"), a + sizeof a, (unsigned)s), a + sizeof a, ".rs");
        st->rs = F32(m, a, (uint64_t)st->n + 1, 0);
        nm_put(nm_u32(nm_put(a, a + sizeof a, "s"), a + sizeof a, (unsigned)s), a + sizeof a, ".is");
        st->is = F32(m, a, 1, 0);
        const int d = st->dim, hd = heads * GIGA_HD, hid = d * mult;
        for (int j = 0; j < st->n && !m->err; j++, li++) {
            giga_layer_t *l = &g->l[li];
            l->dim = d; l->heads = heads; l->hid = hid; l->ksz = ksz;
            char p[96];
            char *lp = nm_put(nm_u32(nm_put(p, p + sizeof p, "l"), p + sizeof p, (unsigned)li), p + sizeof p, ".");
#define P(x) (nm_put(lp, p + sizeof p, x), p)
            l->f1i = LIN(m, P("1.in"), hid, d); l->f1o = LIN(m, P("1.out"), d, hid);
            l->f2i = LIN(m, P("2.in"), hid, d); l->f2o = LIN(m, P("2.out"), d, hid);
            l->qkn = F32(m, P("qkn"), (uint64_t)d, 0);
            l->qk = LIN(m, P("qk"), 2 * hd, d); l->vg = LIN(m, P("vg"), 3 * hd, d); l->ao = LIN(m, P("ao"), d, hd);
            l->ci = LIN(m, P("ci"), 2 * d, d);
            l->cdw_w = F32(m, P("cdw.w"), (uint64_t)ksz * d, 0); l->cdw_b = F32(m, P("cdw.b"), (uint64_t)d, 0);
            l->cwm = F32(m, P("cwm"), (uint64_t)d, 0);
            l->co = LIN(m, P("co"), d, d); l->norm = F32(m, P("norm"), (uint64_t)d, 0);
            if (find(m, P("film.w"))) {
                l->film_w = F32(m, P("film.w"), 2ull * d * g->E, 0);
                l->film_b = F32(m, P("film.b"), 2ull * d, 0);
            }
#undef P
        }
    }
    g->nl = li;
    const tdir_t *lt = find(m, "lang");
    if (!lt || lt->ndim != 2 || (int)lt->shape[1] != g->E || (int)lt->shape[0] < g->nlang + 1) { fail(m, "giga: bad lang table"); return -1; }
    g->nlang_rows = (int)lt->shape[0];
    g->lang = F32(m, "lang", (uint64_t)g->nlang_rows * g->E, 0);
    g->rcos = F32(m, "rope.cos", 10000ull * 32, 0); g->rsin = F32(m, "rope.sin", 10000ull * 32, 0);
    g->w1 = LIN(m, "lf.w1", g->lf_hidden, D0);
    g->w1l = F32(m, "lf.w1l", (uint64_t)g->lf_hidden * g->E, 0);
    g->w2 = LIN(m, "lf.w2", D0, g->lf_hidden);
    static const char *hn[2] = {"raw", "e2e"};
    for (int h = 0; h < 2 && !m->err; h++) {
        giga_head_t *hp = &g->head[h];
        hp->V = (int)u[31 + h];
        char a[32];
        nm_put(nm_put(a, a + sizeof a, hn[h]), a + sizeof a, ".gx");
        hp->gx = F32(m, a, (uint64_t)(hp->V + 2) * 4 * g->H, 0); /* blank row V, start row V + 1 */
        nm_put(nm_put(a, a + sizeof a, hn[h]), a + sizeof a, ".whh");
        hp->whh = MAT(m, a, 4 * g->H, g->H);
        nm_put(nm_put(a, a + sizeof a, hn[h]), a + sizeof a, ".enc");
        hp->enc = LIN(m, a, g->J, D0);
        nm_put(nm_put(a, a + sizeof a, hn[h]), a + sizeof a, ".pred");
        hp->pred = LIN(m, a, g->J, g->H);
        nm_put(nm_put(a, a + sizeof a, hn[h]), a + sizeof a, ".out");
        hp->out = LIN(m, a, hp->V + 1, g->J);
        nm_put(nm_put(a, a + sizeof a, hn[h]), a + sizeof a, ".vocab");
        hp->vocab = giga_vocab(m, a, hp->V);
    }
    if (m->err) return -1;
    g->dcos = (float *)own(m, sizeof(float) * 161 * 320);
    g->dsin = (float *)own(m, sizeof(float) * 161 * 320);
    if (!g->dcos || !g->dsin) return -1;
    for (int k = 0; k < 161; k++)
        for (int n = 0; n < 320; n++) {
            const double ang = 2.0 * 3.14159265358979323846 * (double)((k * n) % 320) / 320.0;
            g->dcos[k * 320 + n] = (float)cos(ang);
            g->dsin[k * 320 + n] = (float)sin(ang);
        }
    m->n_layers = g->nl; m->d = D0; m->H = g->s[0].dim / GIGA_HD; m->n_vocab = g->head[1].V;
    m->def = tstt_state_new(m);
    if (!m->def) return -1;
#ifndef TSTT_NO_STDIO
    snprintf(m->info, sizeof m->info, "gigaam_v2 enc=%d+%d+%d layers dims=%d/%d/%d langs=%d V=%d/%d weights=%s kernels=%s%s",
             g->s[0].n, g->s[1].n, g->s[2].n, g->s[0].dim, g->s[1].dim, g->s[2].dim, g->nlang, g->head[0].V, g->head[1].V,
             m->n_i8 ? "int8 per-channel" : "f32", m->k->name, tstt_gemm_backend());
#endif
    (void)flags;
    return 0;
}

/* ------------------------------------------------------------------ work memory */
typedef struct {
    int L, Tm, T2, F2, T3, Tp;
    size_t n[24];
    size_t total;
} giga_plan_t;
enum { GB_X, GB_MEL, GB_A1, GB_COL, GB_A2, GB_A3, GB_DW, GB_P1, GB_H, GB_RES, GB_QN, GB_BY, GB_HID, GB_QK, GB_VG, GB_O,
       GB_CT, GB_Y, GB_SC, GB_LH, GB_ENC, GB_EP, GB_MISC, GB_N };

static int giga_plan(const tstt_model *m, int n_samples, int nthreads, giga_plan_t *p) {
    const giga_model_t *g = m->giga;
    memset(p, 0, sizeof *p);
    if (n_samples < 320 * 8) return 0;
    p->L = n_samples;
    p->Tm = (n_samples - 320) / 160 + 1;
    p->T2 = (p->Tm - 1) / 2 + 1; p->F2 = 31;
    p->T3 = (p->T2 - 1) / 2 + 1;
    p->Tp = p->T3 + (p->T3 & 1);
    const size_t Tm = (size_t)p->Tm, T2 = (size_t)p->T2, T3 = (size_t)p->T3, Tp = (size_t)p->Tp;
    size_t dmax = 0, hmax = 0, hdmax = 0;
    for (int i = 0; i < g->nl; i++) {
        if ((size_t)g->l[i].dim > dmax) dmax = (size_t)g->l[i].dim;
        if ((size_t)g->l[i].hid > hmax) hmax = (size_t)g->l[i].hid;
        if ((size_t)g->l[i].heads * GIGA_HD > hdmax) hdmax = (size_t)g->l[i].heads * GIGA_HD;
    }
    p->n[GB_X] = Tp * 1024;
    p->n[GB_MEL] = Tm * 64;
    p->n[GB_A1] = Tm * 64 * 16;
    const size_t col2 = T2 * 31 * 144, col3 = T3 * 15 * 576;
    p->n[GB_COL] = col2 > col3 ? col2 : col3;
    p->n[GB_A2] = T2 * 31 * 64;
    p->n[GB_A3] = T3 * 15 * 128;
    p->n[GB_DW] = T3 * 15 * 128;
    p->n[GB_P1] = T3 * 15 * 384 > T3 * 1920 ? T3 * 15 * 384 : T3 * 1920;
    p->n[GB_H] = p->n[GB_RES] = p->n[GB_QN] = p->n[GB_BY] = Tp * dmax;
    p->n[GB_HID] = Tp * hmax;
    p->n[GB_QK] = Tp * 2 * hdmax;
    p->n[GB_VG] = Tp * 3 * hdmax;
    p->n[GB_O] = Tp * (hdmax > dmax ? hdmax : dmax);
    p->n[GB_CT] = Tp * 2 * dmax;
    p->n[GB_Y] = Tp * dmax;
    p->n[GB_SC] = (size_t)(nthreads < 1 ? 1 : nthreads) * Tp * (GIGA_HD + 1);
    p->n[GB_LH] = T3 * (size_t)g->lf_hidden;
    p->n[GB_ENC] = T3 * 1024;
    p->n[GB_EP] = T3 * (size_t)g->J;
    p->n[GB_MISC] = 16 * (size_t)g->H + 4 * (size_t)g->J + 2 * (size_t)(g->head[1].V > g->head[0].V ? g->head[1].V : g->head[0].V) + 8 +
                    2 * dmax + 2 * (size_t)g->lf_hidden;
    size_t t = 0;
    for (int i = 0; i < GB_N; i++) t += (p->n[i] * sizeof(float) + 63) & ~(size_t)63;
    p->total = t;
    return 1;
}
static size_t giga_arena_bytes(const tstt_model *m, int n_samples, int threads) {
    giga_plan_t p;
    return giga_plan(m, n_samples, threads, &p) == 1 ? p.total + 64 : 0;
}

/* ------------------------------------------------------------------ pieces */
typedef struct { const giga_model_t *g; const float *audio; float *mel; } giga_meljob_t;
static void giga_mel_rows(void *a, int t0, int t1) {
    const giga_meljob_t *j = (const giga_meljob_t *)a;
    const giga_model_t *g = j->g;
    float xw[320], pw[161];
    for (int t = t0; t < t1; t++) {
        const float *s = j->audio + (size_t)t * 160;
        for (int n = 0; n < 320; n++) xw[n] = s[n] * g->window[n];
        for (int k = 0; k < 161; k++) {
            const float *c = g->dcos + k * 320, *sn = g->dsin + k * 320;
            float re = 0.f, im = 0.f;
            for (int n = 0; n < 320; n++) { re += xw[n] * c[n]; im += xw[n] * sn[n]; }
            pw[k] = re * re + im * im;
        }
        float *o = j->mel + (size_t)t * 64;
        for (int b = 0; b < 64; b++) {
            const float *f = g->fb + b * 161;
            float v = 0.f;
            for (int k = 0; k < 161; k++) v += f[k] * pw[k];
            v = v < 1e-9f ? 1e-9f : v > 1e9f ? 1e9f : v;
            o[b] = logf(v);
        }
    }
}

/* conv1 (1 -> 16, pad time 2/0, freq 1/1) + SwishR; out [Tm][64][16] */
typedef struct { const giga_model_t *g; const float *mel; float *out; int Tm, lo; } giga_c1job_t; /* lo: first readable row (-2 with a cache) */
static void giga_c1_rows(void *a, int t0, int t1) {
    const giga_c1job_t *j = (const giga_c1job_t *)a;
    for (int t = t0; t < t1; t++)
        for (int f = 0; f < 64; f++) {
            float *o = j->out + ((size_t)t * 64 + f) * 16;
            for (int c = 0; c < 16; c++) {
                float v = j->g->c1b[c];
                for (int kt = 0; kt < 3; kt++) {
                    const int ti = t + kt - 2;
                    if (ti < j->lo) continue;
                    for (int kf = 0; kf < 3; kf++) {
                        const int fi = f + kf - 1;
                        if (fi < 0 || fi >= 64) continue;
                        v += j->g->c1w[c * 9 + kt * 3 + kf] * j->mel[(ptrdiff_t)ti * 64 + fi];
                    }
                }
                o[c] = giga_swr(v);
            }
        }
}
/* im2col for a 3x3 stride-2 conv, time pad 1/1, freq pad 0: in [Ti][Fi][C] -> col [To*Fo][C*9] */
typedef struct { const float *in; float *col; int Ti, Fi, C, Fo, lo; } giga_i2cjob_t;
static void giga_i2c_rows(void *a, int t0, int t1) {
    const giga_i2cjob_t *j = (const giga_i2cjob_t *)a;
    const int K = j->C * 9;
    for (int t = t0; t < t1; t++)
        for (int f = 0; f < j->Fo; f++) {
            float *r = j->col + ((size_t)t * j->Fo + f) * K;
            for (int kt = 0; kt < 3; kt++) {
                const int ti = 2 * t + kt - 1;
                for (int kf = 0; kf < 3; kf++) {
                    const int fi = 2 * f + kf;
                    const float *src = ti >= j->lo && ti < j->Ti ? j->in + ((ptrdiff_t)ti * j->Fi + fi) * j->C : NULL;
                    for (int c = 0; c < j->C; c++) r[c * 9 + kt * 3 + kf] = src ? src[c] : 0.f;
                }
            }
        }
}
/* ConvNeXt depthwise 3x3 (pad time 2/0, freq 1/1): in/out [T][15][128] */
typedef struct { const giga_model_t *g; const float *in; float *out; int lo; } giga_dwjob_t;
static void giga_dw_rows(void *a, int t0, int t1) {
    const giga_dwjob_t *j = (const giga_dwjob_t *)a;
    for (int t = t0; t < t1; t++)
        for (int f = 0; f < 15; f++) {
            float *o = j->out + ((size_t)t * 15 + f) * 128;
            for (int c = 0; c < 128; c++) o[c] = j->g->dwb[c];
            for (int kt = 0; kt < 3; kt++) {
                const int ti = t + kt - 2;
                if (ti < j->lo) continue;
                for (int kf = 0; kf < 3; kf++) {
                    const int fi = f + kf - 1;
                    if (fi < 0 || fi >= 15) continue;
                    const float *s = j->in + ((ptrdiff_t)ti * 15 + fi) * 128;
                    for (int c = 0; c < 128; c++) o[c] += j->g->dww[c * 9 + kt * 3 + kf] * s[c];
                }
            }
        }
}

static void giga_rms_rows(float *x, const float *in, int M, int D, const float *w, float eps) {
    for (int t = 0; t < M; t++) {
        const float *r = in + (size_t)t * D;
        float *o = x + (size_t)t * D;
        double ss = 0;
        for (int i = 0; i < D; i++) ss += (double)r[i] * r[i];
        const float s = 1.f / sqrtf((float)(ss / D) + eps);
        for (int i = 0; i < D; i++) o[i] = r[i] * s * w[i];
    }
}

typedef struct {
    const giga_model_t *g; const giga_layer_t *l;
    float *qk, *vg, *o, *sc; int T, Tv;
} giga_attjob_t;
static void giga_att_head(void *a, int hd, int th) {
    const giga_attjob_t *j = (const giga_attjob_t *)a;
    const int H = j->l->heads, W = H * GIGA_HD, T = j->T, Tv = j->Tv;
    float *sc = j->sc + (size_t)th * T * (GIGA_HD + 1), *kt = sc + T; /* kt: this head's keys, [64][Tv] */
    for (int s = 0; s < Tv; s++) {
        const float *k = j->qk + (size_t)s * 2 * W + W + hd * GIGA_HD;
        for (int i = 0; i < GIGA_HD; i++) kt[(size_t)i * Tv + s] = k[i] * 0.125f;
    }
    for (int t = 0; t < T; t++) {
        const float *q = j->qk + (size_t)t * 2 * W + hd * GIGA_HD;
        for (int s = 0; s < Tv; s++) sc[s] = 0.f;
        for (int i = 0; i < GIGA_HD; i++) {
            const float qi = q[i], *kr = kt + (size_t)i * Tv;
            for (int s = 0; s < Tv; s++) sc[s] += qi * kr[s];
        }
        float mx = -1e30f;
        for (int s = 0; s < Tv; s++) mx = sc[s] > mx ? sc[s] : mx;
        float sum = 0.f;
        for (int s = 0; s < Tv; s++) { sc[s] = tstt_fexp(sc[s] - mx); sum += sc[s]; }
        const float inv = 1.f / sum;
        float acc[GIGA_HD] = {0};
        for (int s = 0; s < Tv; s++) {
            const float *v = j->vg + (size_t)s * 3 * W + hd * GIGA_HD;
            const float w = sc[s] * inv;
            for (int i = 0; i < GIGA_HD; i++) acc[i] += w * v[i];
        }
        float *o = j->o + (size_t)t * W + hd * GIGA_HD;
        const float *go = j->vg + (size_t)t * 3 * W + 2 * W + hd * GIGA_HD;
        for (int i = 0; i < GIGA_HD; i++) o[i] = acc[i] * giga_sig(go[i]);
    }
}
static void giga_rope(const giga_model_t *g, float *x, int T, int stride, int heads, int p0) {
    for (int t = 0; t < T; t++)
        for (int h = 0; h < heads; h++) {
            float *v = x + (size_t)t * stride + h * GIGA_HD;
            const float *c = g->rcos + (size_t)(t + p0) * 32, *s = g->rsin + (size_t)(t + p0) * 32;
            for (int i = 0; i < 32; i++) {
                const float x0 = v[2 * i], x1 = v[2 * i + 1];
                v[2 * i] = x0 * c[i] - x1 * s[i];
                v[2 * i + 1] = x0 * s[i] + x1 * c[i];
            }
        }
}

typedef struct { const giga_layer_t *l; const float *ct; const float *mean; float *y; int T; } giga_cdwjob_t;
static void giga_cdw_rows(void *a, int t0, int t1) {
    const giga_cdwjob_t *j = (const giga_cdwjob_t *)a;
    const int d = j->l->dim, K = j->l->ksz, P = (K - 1) / 2;
    for (int t = t0; t < t1; t++) {
        float *y = j->y + (size_t)t * d;
        for (int c = 0; c < d; c++) y[c] = j->l->cdw_b[c];
        for (int k = 0; k < K; k++) {
            const int s = t + k - P;
            if (s < 0 || s >= j->T) continue;
            const float *x = j->ct + (size_t)s * 2 * d, *w = j->l->cdw_w + (size_t)k * d;
            for (int c = 0; c < d; c++) y[c] += w[c] * x[c];
        }
        const float *gt = j->ct + (size_t)t * 2 * d + d;
        for (int c = 0; c < d; c++) y[c] = giga_swr((y[c] + j->mean[c]) * giga_sig(gt[c]));
    }
}

static void giga_ffn(tstt_state *st, const lin_t *in, const lin_t *out, float *h, int T, int d, int hid, float *buf, float *tmp) {
    linear(st, in, h, T, buf);
    giga_swr_n(buf, (size_t)T * hid);
    linear(st, out, buf, T, tmp);
    for (size_t i = 0; i < (size_t)T * d; i++) h[i] += tmp[i];
}

static size_t giga_put(const char *pc, char *out, size_t cap, size_t n, int any) {
    for (const unsigned char *p = (const unsigned char *)pc; *p; p++) {
        if (p[0] == 0xE2 && p[1] == 0x96 && p[2] == 0x81) {
            if ((n > 0 || any) && n + 1 < cap) out[n++] = ' ';
            p += 2;
            continue;
        }
        if (n + 1 < cap) out[n++] = (char)*p;
    }
    if (cap) out[n < cap ? n : cap - 1] = 0;
    return n;
}

static void giga_lstm(const giga_model_t *g, tstt_state *st, const giga_head_t *hp, int tok, float *h, float *c, float *gates) {
    const int H = g->H;
    gemm(st, &hp->whh, NULL, h, 1, gates);
    const float *gx = hp->gx + (size_t)tok * 4 * H;
    for (int i = 0; i < H; i++) {
        const float ig = giga_sig(gates[i] + gx[i]), fg = giga_sig(gates[H + i] + gx[H + i]);
        const float gg = tanhf(gates[2 * H + i] + gx[2 * H + i]), og = giga_sig(gates[3 * H + i] + gx[3 * H + i]);
        c[i] = fg * c[i] + ig * gg;
        h[i] = og * tanhf(c[i]);
    }
}


/* RMSNorm of res + 0.25 * (h - res) into h, then the layer's FiLM language conditioning (gb: 2 * dim scratch) */
static void giga_layer_out(const giga_model_t *g, const giga_layer_t *l, float *h, const float *res, float *tmp, float *gb, int T,
                           const float *emb) {
    const int d = l->dim;
    for (size_t i = 0; i < (size_t)T * d; i++) tmp[i] = res[i] + 0.25f * (h[i] - res[i]);
    giga_rms_rows(h, tmp, T, d, l->norm, 1e-6f);
    if (!l->film_w) return;
    for (int r = 0; r < 2 * d; r++) {
        float v = l->film_b[r];
        const float *w = l->film_w + (size_t)r * g->E;
        for (int e = 0; e < g->E; e++) v += w[e] * emb[e];
        gb[r] = v;
    }
    for (int t = 0; t < T; t++) {
        float *r = h + (size_t)t * d;
        for (int c = 0; c < d; c++) r[c] = r[c] * (1.f + gb[c]) + gb[d + c];
    }
}

/* Output RMS norm of the encoder rows, then late language fusion into enc (lb: lf_hidden scratch) */
static void giga_fuse(const giga_model_t *g, tstt_state *st, float *x, int T, const float *emb, float *lb, float *lh, float *enc) {
    for (int t = 0; t < T; t++) {
        float *r = x + (size_t)t * 1024;
        double ss = 0;
        for (int i = 0; i < 1024; i++) ss += (double)r[i] * r[i];
        const float sc = g->on_scale / sqrtf((float)(ss / 1024) + g->on_eps * g->on_eps);
        for (int i = 0; i < 1024; i++) r[i] *= sc;
    }
    for (int r = 0; r < g->lf_hidden; r++) {
        float v = g->w1.b[r];
        const float *w = g->w1l + (size_t)r * g->E;
        for (int e = 0; e < g->E; e++) v += w[e] * emb[e];
        lb[r] = v;
    }
    gemm(st, &g->w1.w, lb, x, T, lh);
    for (size_t i = 0; i < (size_t)T * g->lf_hidden; i++) lh[i] = lh[i] > 0.f ? lh[i] : 0.f;
    linear(st, &g->w2, lh, T, enc);
    for (size_t i = 0; i < (size_t)T * 1024; i++) enc[i] += x[i];
}

/* Decoder state dec = [h H][c H][gates 4H][pred J][joint J][logits V + 1]: start token, empty history */
static void giga_dec_start(const giga_model_t *g, tstt_state *st, const giga_head_t *hp, float *dec) {
    const int H = g->H;
    memset(dec, 0, sizeof(float) * 2 * H);
    giga_lstm(g, st, hp, hp->V + 1, dec, dec + H, dec + 2 * H);
    linear(st, &hp->pred, dec, 1, dec + 6 * H);
}

/* UTF-8 lead bytes for U+0400..U+047F. This is a soft bias, never a ban. */
static int giga_cyrillic(const char *text) {
    return strpbrk(text, "\xd0\xd1") != NULL;
}

enum giga_pass { GIGA_FINAL, GIGA_LATIN, GIGA_PREVIEW, GIGA_STREAM };

/* Score the emitted token against the original distribution, including blank at V. */
static float giga_confidence(const float *lo, int V, int token, float peak) {
    double sum = 0;
    for (int i = 0; i <= V; i++) sum += expf(lo[i] - peak);
    return (float)(expf(lo[token] - peak) / sum);
}

/* Greedy RNN-T over T encoder rows (projected), from and into the carried state dec; text appends at out + n */
static size_t giga_decode(const giga_model_t *g, tstt_state *st, const giga_head_t *hp, const float *ep, int T, float *dec,
                          tstt_output output, size_t n, int any, enum giga_pass pass, uint64_t frame_base, int *blank_run, int *active) {
    const int H = g->H, J = g->J, V = hp->V;
    float *hh = dec, *cc = hh + H, *gates = cc + H, *pp = gates + 4 * H, *z = pp + J, *lo = z + J;
    int reps = 0, pending = -1, token = 0;
    float pending_confidence = 0.f;
    int opening = !any && !n && (pass == GIGA_FINAL || pass == GIGA_PREVIEW);
    for (int t = 0; t < T && !st->err;) {
        const float *e = ep + (size_t)t * J;
        for (int i = 0; i < J; i++) { const float v = e[i] + pp[i]; z[i] = v > 0.f ? v : 0.f; }
        linear(st, &hp->out, z, 1, lo);
        int best = 0;
        for (int i = 1; i < V; i++) if (lo[i] > lo[best]) best = i;
        /* A blank carries the predictor unchanged. After two seconds of
         * blank-only frames, gradually reduce its advantage over the best
         * token. Never force a token, change the opening, or rewind state.
         * One encoder row is 40 ms, regardless of the packet size. */
        float blank_score = lo[V];  /* Keep the original logits for confidence. */
        if (blank_run && !reps && *blank_run > 50)
            blank_score -= 3.f * (1.f - expf(-0.04f * (float)(*blank_run - 50)));
        if (blank_score > lo[best]) {
            /* The predictor stays unchanged across blanks. Keep the first
             * close call until speech confirms it. All-blank files must
             * still reach the fallback. Live chunks cannot look ahead. */
            if (opening && pending < 0 && lo[V] - 1.f <= lo[best]) {
                pending = t;
                token = best;
                if (output.emit) pending_confidence = giga_confidence(lo, V, best, lo[V]);
            }
            if (pass != GIGA_PREVIEW || pending < 0) {
                if (blank_run && !reps && (any || n) && *blank_run < 500) (*blank_run)++;
                t++;
                reps = 0;
                continue;
            }
        }
        const int replay = pending >= 0;
        const float peak = lo[V] > lo[best] ? lo[V] : lo[best];
        if (replay) {
            t = pending;
            best = token;
            pending = -1;
        }
        opening = 0;
        /* Only a Cyrillic winner can lose after a uniform penalty. */
        if (pass == GIGA_LATIN && best != V && giga_cyrillic(hp->vocab[best])) {
            float score = lo[best] - 2.f;
            for (int i = 0; i <= V; i++) {
                if (lo[i] > score && (i == V || !giga_cyrillic(hp->vocab[i]))) {
                    best = i;
                    score = lo[i];
                }
            }
        }
        if (best == V) { t++; reps = 0; continue; }
        if (blank_run) *blank_run = 0;
        /* Both histories advance. Switch only on a SentencePiece word
         * boundary so a suffix cannot attach to the other prediction. */
        const int branch = blank_run != NULL;
        if (active && *active != branch && !strncmp(hp->vocab[best], "\xe2\x96\x81", 3))
            *active = branch;
        if (!active || *active == branch) {
            const size_t start = n;
            n = giga_put(hp->vocab[best], output.text, output.cap, n, any);
            if (output.emit) {
                const float confidence = replay ? pending_confidence : giga_confidence(lo, V, best, peak);
                if (!isfinite(confidence)) { st->err = 1; return n; }
                output.emit(output.context, best, start, n, (frame_base + (uint64_t)t) * 40, confidence);
            }
        }
        giga_lstm(g, st, hp, best, hh, cc, gates);
        linear(st, &hp->pred, hh, 1, pp);
        if (++reps >= g->maxsym) { t++; reps = 0; }
    }
    return n;
}

static int giga_transcribe_state(const tstt_model *m, tstt_state *st, const float *audio, int n_samples, tstt_output primary, tstt_output latin) {
    const giga_model_t *g = m->giga;
    giga_plan_t pl;
    const int lr = giga_plan(m, n_samples, st->nthreads, &pl);
    if (lr <= 0) return lr;
    if (pl.total + 64 > st->arena_cap) {
        if (st->arena_ext) return -1;
        uint8_t *p = (uint8_t *)malloc(pl.total + 64);
        if (!p) return -1;
        free(st->arena);
        st->arena = p;
        st->arena_cap = pl.total + 64;
    }
    uint8_t *ap = (uint8_t *)(((uintptr_t)st->arena + 63) & ~(uintptr_t)63);
    float *B[GB_N];
    for (int i = 0; i < GB_N; i++) { B[i] = (float *)ap; ap += (pl.n[i] * sizeof(float) + 63) & ~(size_t)63; }
    st->err = 0;
    const int Tm = pl.Tm, T2 = pl.T2, T3 = pl.T3, Tp = pl.Tp;
    tstt_pool *pool = st->ctx.pool;
    const int slot = st->giga_lang;
    const float *emb = g->lang + (size_t)slot * g->E;

    /* frontend */
    {
        giga_meljob_t mj = {g, audio, B[GB_MEL]};
        tstt_parallel_for(pool, Tm, 1, 8, giga_mel_rows, &mj);
        dump(m, "mel", B[GB_MEL], (size_t)Tm * 64);
        giga_c1job_t c1 = {g, B[GB_MEL], B[GB_A1], Tm, 0};
        tstt_parallel_for(pool, Tm, 1, 8, giga_c1_rows, &c1);
        giga_i2cjob_t i2 = {B[GB_A1], B[GB_COL], Tm, 64, 16, 31, 0};
        tstt_parallel_for(pool, T2, 1, 4, giga_i2c_rows, &i2);
        gemm(st, &g->c2, g->c2b, B[GB_COL], T2 * 31, B[GB_A2]);
        giga_swr_n(B[GB_A2], (size_t)T2 * 31 * 64);
        giga_i2cjob_t i3 = {B[GB_A2], B[GB_COL], T2, 31, 64, 15, 0};
        tstt_parallel_for(pool, T3, 1, 4, giga_i2c_rows, &i3);
        gemm(st, &g->c3, g->c3b, B[GB_COL], T3 * 15, B[GB_A3]);
        giga_swr_n(B[GB_A3], (size_t)T3 * 15 * 128);
        giga_dwjob_t dj = {g, B[GB_A3], B[GB_DW], 0};
        tstt_parallel_for(pool, T3, 1, 4, giga_dw_rows, &dj);
        linear(st, &g->pw1, B[GB_DW], T3 * 15, B[GB_P1]);
        giga_swl_n(B[GB_P1], (size_t)T3 * 15 * 384);
        linear(st, &g->pw2, B[GB_P1], T3 * 15, B[GB_DW]);
        for (size_t i = 0; i < (size_t)T3 * 15 * 128; i++) B[GB_A3][i] += B[GB_DW][i];
        float *feat = B[GB_P1];
        for (int t = 0; t < T3; t++)
            for (int c = 0; c < 128; c++)
                for (int f = 0; f < 15; f++) feat[(size_t)t * 1920 + c * 15 + f] = B[GB_A3][((size_t)t * 15 + f) * 128 + c];
        memset(B[GB_X], 0, sizeof(float) * (size_t)Tp * 1024);
        linear(st, &g->fout, feat, T3, B[GB_X]);
        dump(m, "front", B[GB_X], (size_t)T3 * 1024);
    }
    if (st->err) return -1;

    /* encoder */
    float *x = B[GB_X], *misc = B[GB_MISC];
    int li = 0;
    for (int s = 0; s < 3 && !st->err; s++) {
        const giga_stack_t *sk = &g->s[s];
        const int ds = sk->ds, T = Tp / ds, d = sk->dim, Din = 1024 * ds;
        const int Tv = ds == 1 ? T3 : (T3 + ds - 1) / ds;
        if (ds > 1)
            for (int t = T3; t < Tp; t++) memset(x + (size_t)t * 1024, 0, sizeof(float) * 1024);
        float *h = B[GB_H], *by = B[GB_BY], *res = B[GB_RES], *qn = B[GB_QN];
        gemm(st, &sk->proj, NULL, x, T, h);
        for (size_t i = 0; i < (size_t)T * d; i++) { by[i] = sk->rs[0] * h[i]; h[i] *= sk->is[0]; }
        for (int j = 0; j < sk->n && !st->err; j++, li++) {
            const giga_layer_t *l = &g->l[li];
            const int W = l->heads * GIGA_HD;
            memcpy(res, h, sizeof(float) * (size_t)T * d);
            giga_rms_rows(qn, h, T, d, l->qkn, 1e-6f);
            giga_ffn(st, &l->f1i, &l->f1o, h, T, d, l->hid, B[GB_HID], B[GB_Y]);
            linear(st, &l->qk, qn, T, B[GB_QK]);
            giga_rope(g, B[GB_QK], T, 2 * W, l->heads, 0);
            giga_rope(g, B[GB_QK] + W, T, 2 * W, l->heads, 0);
            linear(st, &l->vg, h, T, B[GB_VG]);
            for (int t = 0; t < T; t++) {
                float *v = B[GB_VG] + (size_t)t * 3 * W;
                for (int i = 0; i < W; i++) v[i] *= giga_sig(v[W + i]);
            }
            giga_attjob_t aj = {g, l, B[GB_QK], B[GB_VG], B[GB_O], B[GB_SC], T, Tv};
            if (st->nthreads > 1) tstt_pool_run(pool, l->heads, giga_att_head, &aj);
            else for (int hd = 0; hd < l->heads; hd++) giga_att_head(&aj, hd, 0);
            linear(st, &l->ao, B[GB_O], T, B[GB_Y]);
            for (size_t i = 0; i < (size_t)T * d; i++) h[i] += B[GB_Y][i];
            /* convolution module */
            float *ct = B[GB_CT], *mean = misc;
            linear(st, &l->ci, h, T, ct);
            for (int t = Tv; t < T; t++) memset(ct + (size_t)t * 2 * d, 0, sizeof(float) * d);
            for (int c = 0; c < d; c++) {
                double sm = 0;
                for (int t = 0; t < Tv; t++) sm += ct[(size_t)t * 2 * d + c];
                mean[c] = (float)(sm / Tv) * l->cwm[c];
            }
            giga_cdwjob_t cj = {l, ct, mean, B[GB_Y], T};
            tstt_parallel_for(pool, T, 1, 4, giga_cdw_rows, &cj);
            linear(st, &l->co, B[GB_Y], T, B[GB_O]);
            for (size_t i = 0; i < (size_t)T * d; i++) h[i] += B[GB_O][i];
            giga_ffn(st, &l->f2i, &l->f2o, h, T, d, l->hid, B[GB_HID], B[GB_Y]);
            giga_layer_out(g, l, h, res, B[GB_Y], misc + d, T, emb);
            const float rs = sk->rs[j + 1];
            for (size_t i = 0; i < (size_t)T * d; i++) by[i] += rs * h[i];
#ifndef TSTT_NO_STDIO
            if (j == 0) { char nm[16]; snprintf(nm, sizeof nm, "s%d_l0", s); dump(m, nm, h, (size_t)T * d); }
#endif
        }
        gemm(st, &sk->projT, NULL, by, T, B[GB_HID]);
        for (size_t i = 0; i < (size_t)T * Din; i++) x[i] += B[GB_HID][i];
#ifndef TSTT_NO_STDIO
        { char nm[16]; snprintf(nm, sizeof nm, "s%d_out", s); dump(m, nm, x, (size_t)Tp * 1024); }
#endif
    }
    if (st->err) return -1;
    giga_fuse(g, st, x, T3, emb, misc, B[GB_LH], B[GB_ENC]);
    dump(m, "enc", B[GB_ENC], (size_t)T3 * 1024);
    if (st->err) return -1;

    /* RNN-T greedy */
    const giga_head_t *hp = &g->head[st->giga_raw ? 0 : 1];
    linear(st, &hp->enc, B[GB_ENC], T3, B[GB_EP]);
    giga_dec_start(g, st, hp, misc);
    const size_t n = giga_decode(g, st, hp, B[GB_EP], T3, misc, primary, 0, 0, GIGA_FINAL, 0, NULL, NULL);
    /* Only the predictor needs to restart. Keep the primary text and projected encoder rows. */
    if (latin.text && !slot && !st->giga_raw && !st->err && n && n < primary.cap && giga_cyrillic(primary.text) &&
        strpbrk(primary.text, "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ")) {
        giga_dec_start(g, st, hp, misc);
        size_t len = giga_decode(g, st, hp, B[GB_EP], T3, misc, latin, 0, 0, GIGA_LATIN, 0, NULL, NULL);
        if (len + 1 >= latin.cap) latin.text[0] = 0;
    }
    if (st->err) return -1;
    return (int)n;
}
/* ------------------------------------------------------------------ streaming
 * Chunked attention with a 32-frame left window and carried caches, as GigaAM's own stream: each chunk of
 * 4 * chunk mel frames goes through the causal frontend (conv caches), every layer (cached pre-RoPE keys, gated
 * values, conv inputs for the weighted mean, depthwise tail) and the RNN-T decoder (carried LSTM state). */
#define GIGA_LEFT 32 /* left attention context, in 40 ms frames */

typedef struct { float *k, *v, *m, *c; int n; } giga_lcache_t;

struct tstt_stream {
    const tstt_model *m;
    tstt_state *st;
    int chunk, size, done, any, blank_run, primary_quiet, alternate;
    uint64_t frames;
    float *wave, *mel;
    int nwave, cwave, nmel, cmel;
    int quiet_rows;
    float *c1c, *c2c, *c3c, *dwc;
    giga_lcache_t lc[GIGA_MAX_LAYERS];
    float *melj, *a1j, *col, *a2j, *a3j, *dw, *p1, *x, *h, *res, *qn, *by, *y, *hid, *qk, *vg, *kh, *vh, *o, *ct, *mean, *sc,
          *lh, *enc, *ep, *misc, *dec, *shadow;
    void *own[192];
    int nown;
};

static float *giga_salloc(tstt_stream *s, size_t n) {
    if (s->nown >= (int)(sizeof s->own / sizeof s->own[0])) return NULL;
    float *p = (float *)calloc(n ? n : 1, sizeof(float));
    if (p) s->own[s->nown++] = p;
    return p;
}

void tstt_stream_free(tstt_stream *s) {
    if (!s) return;
    for (int i = 0; i < s->nown; i++) free(s->own[i]);
    free(s->wave);
    free(s->mel);
    tstt_state_free(s->st);
    free(s);
}

tstt_stream *tstt_stream_new(const tstt_model *m, int chunk_ms, int threads) {
    if (!m || !m->giga || (chunk_ms != 160 && chunk_ms != 320 && chunk_ms != 640)) return NULL;
    const giga_model_t *g = m->giga;
    tstt_stream *s = (tstt_stream *)calloc(1, sizeof *s);
    if (!s) return NULL;
    s->m = m;
    s->chunk = chunk_ms / 40;
    s->size = 4 * s->chunk;
    if (!(s->st = tstt_state_new(m))) { free(s); return NULL; }
    tstt_state_set_threads(s->st, threads < 1 ? 1 : threads);
    s->st->giga_lang = m->def->giga_lang;
    s->st->giga_raw = m->def->giga_raw;
    const size_t size = (size_t)s->size, T2 = size / 2, T = size / 4, NK = GIGA_LEFT + T;
    const size_t nt = (size_t)tstt_state_get_threads(s->st);
    size_t dmax = 0, hmax = 2048, vmax = (size_t)(g->head[0].V > g->head[1].V ? g->head[0].V : g->head[1].V);
    for (int i = 0; i < g->nl; i++) {
        const size_t w = (size_t)g->l[i].heads * GIGA_HD;
        if ((size_t)g->l[i].dim > dmax) dmax = (size_t)g->l[i].dim;
        if (w > dmax) dmax = w;
        if ((size_t)g->l[i].hid > hmax) hmax = (size_t)g->l[i].hid;
    }
    int ok = 1;
#define A(f, n) ok &= (s->f = giga_salloc(s, (size_t)(n))) != NULL
    A(c1c, 2 * 64); A(c2c, 64 * 16); A(c3c, 31 * 64); A(dwc, 2 * 15 * 128);
    A(melj, (2 + size) * 64); A(a1j, (1 + size) * 64 * 16);
    /* Attention starts after the frontend consumes col and p1. Reuse both
     * scratch buffers for the history plus the current chunk. */
    const size_t col = T2 * 31 * 144 > T * 15 * 576 ? T2 * 31 * 144 : T * 15 * 576;
    const size_t history = NK * dmax;
    A(col, col > history ? col : history);
    A(a2j, (1 + T2) * 31 * 64); A(a3j, (2 + T) * 15 * 128); A(dw, T * 15 * 128); A(p1, T * 15 * 384 > history ? T * 15 * 384 : history);
    A(x, T * 1024); A(h, T * dmax); A(res, T * dmax); A(qn, T * dmax); A(by, T * dmax); A(y, T * dmax);
    A(hid, T * hmax); A(qk, T * 2 * dmax); A(vg, T * 3 * dmax); A(o, T * dmax);
    s->kh = s->col;
    s->vh = s->p1;
    /* The convolution follows the attention barrier and needs no Q/K or gates. */
    s->ct = s->qk;
    s->mean = s->vg;
    A(sc, nt * NK); A(lh, T * (size_t)g->lf_hidden); A(enc, T * 1024);
    A(ep, T * (size_t)g->J); A(misc, 3 * dmax + (size_t)g->lf_hidden);
    const size_t dec_size = 6 * (size_t)g->H + 2 * (size_t)g->J + vmax + 2;
    A(dec, dec_size); A(shadow, dec_size);
    for (int si = 0, li = 0; si < 3; si++)
        for (int j = 0; j < g->s[si].n; j++, li++) {
            const giga_layer_t *l = &g->l[li];
            const size_t L = (size_t)(GIGA_LEFT / g->s[si].ds), w = (size_t)l->heads * GIGA_HD, d = (size_t)l->dim;
            ok &= (s->lc[li].k = giga_salloc(s, L * w)) != NULL;
            ok &= (s->lc[li].v = giga_salloc(s, L * w)) != NULL;
            ok &= (s->lc[li].m = giga_salloc(s, L * d)) != NULL;
            ok &= (s->lc[li].c = giga_salloc(s, (size_t)((l->ksz - 1) / 2) * d)) != NULL;
        }
#undef A
    if (!ok) { tstt_stream_free(s); return NULL; }
    giga_dec_start(g, s->st, &g->head[s->st->giga_raw ? 0 : 1], s->dec);
    memcpy(s->shadow, s->dec, sizeof(float) * dec_size);
    if (s->st->err) { tstt_stream_free(s); return NULL; }
    return s;
}

typedef struct { const giga_layer_t *l; const float *q, *k, *v, *vg; float *o, *sc; int T, np, Tv, ds; } giga_sattjob_t;
static void giga_satt_head(void *a, int hd, int th) {
    const giga_sattjob_t *j = (const giga_sattjob_t *)a;
    const int Wd = j->l->heads * GIGA_HD, nk = j->np + j->T;
    float *sc = j->sc + (size_t)th * nk;
    for (int t = 0; t < j->T; t++) {
        const float *q = j->q + (size_t)t * 2 * Wd + hd * GIGA_HD;
        /* Valid keys form one interval, including all real rows in this chunk. */
        const int left = j->np + t - GIGA_LEFT / j->ds;
        const int begin = left > 0 ? left : 0, end = j->np + j->Tv;
        float mx = -1e30f;
        for (int s = begin; s < end; s++) {
            const float *k = j->k + (size_t)s * Wd + hd * GIGA_HD;
            float d = 0.f;
            for (int i = 0; i < GIGA_HD; i++) d += q[i] * k[i];
            sc[s] = d * 0.125f;
            if (sc[s] > mx) mx = sc[s];
        }
        float sum = 0.f;
        for (int s = begin; s < end; s++) { sc[s] = sc[s] <= -1e29f ? 0.f : tstt_fexp(sc[s] - mx); sum += sc[s]; }
        const float inv = 1.f / sum;
        float acc[GIGA_HD] = {0};
        for (int s = begin; s < end; s++) {
            if (sc[s] == 0.f) continue;
            const float *v = j->v + (size_t)s * Wd + hd * GIGA_HD, w = sc[s] * inv;
            for (int i = 0; i < GIGA_HD; i++) acc[i] += w * v[i];
        }
        float *o = j->o + (size_t)t * Wd + hd * GIGA_HD;
        const float *go = j->vg + (size_t)t * 3 * Wd + 2 * Wd + hd * GIGA_HD;
        for (int i = 0; i < GIGA_HD; i++) o[i] = acc[i] * giga_sig(go[i]);
    }
}

static void giga_zero_rows(float *x, int from, int to, size_t width) {
    if (to > from) memset(x + (size_t)from * width, 0, sizeof(float) * (size_t)(to - from) * width);
}

/* One chunk of count (<= size) mel frames; appends text at out + *pos. */
/* Require recent acoustic activity for extra words. Measure up to
 * 100 ms at a time within encoder chunks, independent of feed size.
 * Keep both histories running even during long quiet stretches. */
static void giga_activity(tstt_stream *s, const float *pcm, int count) {
    for (int i = 0; i < count; i += 10) {
        const int rows = count - i < 10 ? count - i : 10;
        double power = 0;
        for (int j = 0; j < rows * 160; j++) {
            const float x = pcm[i * 160 + j];
            power += (double)x * x;
        }
        if (power >= 1e-5 * rows * 160) s->quiet_rows = 0;
        else if (s->quiet_rows < 100) s->quiet_rows += rows;
    }
}

static int giga_stream_chunk(tstt_stream *s, const float *mel, const float *pcm, int count, tstt_output output, size_t *pos) {
    const giga_model_t *g = s->m->giga;
    tstt_state *st = s->st;
    tstt_pool *pool = st->ctx.pool;
    const int size = s->size, T2 = size / 2, T3 = size / 4;
    const int len1 = count, len2 = (len1 + 1) / 2, len3 = (len2 + 1) / 2;
    const float *emb = g->lang + (size_t)st->giga_lang * g->E;
    st->err = 0;
    float *mj = s->melj, *a1 = s->a1j + 64 * 16, *a2 = s->a2j + 31 * 64, *a3 = s->a3j + 2 * 15 * 128;
    memcpy(mj, s->c1c, sizeof(float) * 2 * 64);
    memcpy(mj + 2 * 64, mel, sizeof(float) * (size_t)count * 64);
    giga_zero_rows(mj + 2 * 64, count, size, 64);
    memcpy(s->c1c, mj + (size_t)len1 * 64, sizeof(float) * 2 * 64);
    giga_c1job_t c1 = {g, mj + 2 * 64, a1, size, -2};
    tstt_parallel_for(pool, size, 1, 8, giga_c1_rows, &c1);
    giga_zero_rows(a1, len1, size, 64 * 16);
    memcpy(s->a1j, s->c2c, sizeof(float) * 64 * 16);
    memcpy(s->c2c, s->a1j + (size_t)len1 * 64 * 16, sizeof(float) * 64 * 16);
    giga_i2cjob_t i2 = {a1, s->col, size, 64, 16, 31, -1};
    tstt_parallel_for(pool, T2, 1, 4, giga_i2c_rows, &i2);
    gemm(st, &g->c2, g->c2b, s->col, T2 * 31, a2);
    giga_swr_n(a2, (size_t)T2 * 31 * 64);
    giga_zero_rows(a2, len2, T2, 31 * 64);
    memcpy(s->a2j, s->c3c, sizeof(float) * 31 * 64);
    memcpy(s->c3c, s->a2j + (size_t)len2 * 31 * 64, sizeof(float) * 31 * 64);
    giga_i2cjob_t i3 = {a2, s->col, T2, 31, 64, 15, -1};
    tstt_parallel_for(pool, T3, 1, 4, giga_i2c_rows, &i3);
    gemm(st, &g->c3, g->c3b, s->col, T3 * 15, a3);
    giga_swr_n(a3, (size_t)T3 * 15 * 128);
    giga_zero_rows(a3, len3, T3, 15 * 128);
    memcpy(s->a3j, s->dwc, sizeof(float) * 2 * 15 * 128);
    memcpy(s->dwc, s->a3j + (size_t)len3 * 15 * 128, sizeof(float) * 2 * 15 * 128);
    giga_dwjob_t dj = {g, a3, s->dw, -2};
    tstt_parallel_for(pool, T3, 1, 4, giga_dw_rows, &dj);
    linear(st, &g->pw1, s->dw, T3 * 15, s->p1);
    giga_swl_n(s->p1, (size_t)T3 * 15 * 384);
    linear(st, &g->pw2, s->p1, T3 * 15, s->dw);
    for (size_t i = 0; i < (size_t)T3 * 15 * 128; i++) a3[i] += s->dw[i];
    for (int t = 0; t < T3; t++)
        for (int c = 0; c < 128; c++)
            for (int f = 0; f < 15; f++) s->p1[(size_t)t * 1920 + c * 15 + f] = a3[((size_t)t * 15 + f) * 128 + c];
    float *x = s->x;
    linear(st, &g->fout, s->p1, T3, x);
    giga_zero_rows(x, len3, T3, 1024);
    if (st->err) return -1;

    int li = 0;
    for (int si = 0; si < 3 && !st->err; si++) {
        const giga_stack_t *sk = &g->s[si];
        const int ds = sk->ds, T = T3 / ds, d = sk->dim, Din = 1024 * ds, L = GIGA_LEFT / ds, Tv = (len3 + ds - 1) / ds;
        float *h = s->h, *res = s->res, *by = s->by;
        if (ds > 1) giga_zero_rows(x, len3, T3, 1024);
        gemm(st, &sk->proj, NULL, x, T, h);
        for (size_t i = 0; i < (size_t)T * d; i++) { by[i] = sk->rs[0] * h[i]; h[i] *= sk->is[0]; }
        for (int j = 0; j < sk->n && !st->err; j++, li++) {
            const giga_layer_t *l = &g->l[li];
            giga_lcache_t *c = &s->lc[li];
            const int Wd = l->heads * GIGA_HD, np = c->n, nk = np + T, R = (l->ksz - 1) / 2, keep = nk < L ? nk : L;
            memcpy(res, h, sizeof(float) * (size_t)T * d);
            giga_rms_rows(s->qn, h, T, d, l->qkn, 1e-6f);
            giga_ffn(st, &l->f1i, &l->f1o, h, T, d, l->hid, s->hid, s->y);
            linear(st, &l->qk, s->qn, T, s->qk);
            linear(st, &l->vg, h, T, s->vg);
            memcpy(s->kh, c->k, sizeof(float) * (size_t)np * Wd);
            memcpy(s->vh, c->v, sizeof(float) * (size_t)np * Wd);
            for (int t = 0; t < T; t++) {
                const float *v = s->vg + (size_t)t * 3 * Wd;
                float *dv = s->vh + (size_t)(np + t) * Wd;
                memcpy(s->kh + (size_t)(np + t) * Wd, s->qk + (size_t)t * 2 * Wd + Wd, sizeof(float) * Wd);
                for (int i = 0; i < Wd; i++) dv[i] = v[i] * giga_sig(v[Wd + i]);
            }
            memcpy(c->k, s->kh + (size_t)(nk - keep) * Wd, sizeof(float) * (size_t)keep * Wd);
            memcpy(c->v, s->vh + (size_t)(nk - keep) * Wd, sizeof(float) * (size_t)keep * Wd);
            giga_rope(g, s->qk, T, 2 * Wd, l->heads, np);
            giga_rope(g, s->kh, nk, Wd, l->heads, 0);
            giga_sattjob_t aj = {l, s->qk, s->kh, s->vh, s->vg, s->o, s->sc, T, np, Tv, ds};
            if (st->nthreads > 1) tstt_pool_run(pool, l->heads, giga_satt_head, &aj);
            else for (int hd = 0; hd < l->heads; hd++) giga_satt_head(&aj, hd, 0);
            linear(st, &l->ao, s->o, T, s->y);
            for (size_t i = 0; i < (size_t)T * d; i++) h[i] += s->y[i];
            /* convolution module: weighted mean over the attention context, causal depthwise tail */
            float *ct = s->ct, *mh = s->kh, *jc = s->vh;
            linear(st, &l->ci, h, T, ct);
            for (int t = Tv; t < T; t++) memset(ct + (size_t)t * 2 * d, 0, sizeof(float) * d);
            memcpy(mh, c->m, sizeof(float) * (size_t)np * d);
            for (int t = 0; t < T; t++) memcpy(mh + (size_t)(np + t) * d, ct + (size_t)t * 2 * d, sizeof(float) * d);
            for (int t = 0; t < T; t++) {
                float *mu = s->mean + (size_t)t * d;
                memset(mu, 0, sizeof(float) * d);
                const int begin = np + t > L ? np + t - L : 0;
                const int cnt = np + Tv - begin;
                for (int k = begin; k < np + Tv; k++) {
                    const float *r = mh + (size_t)k * d;
                    for (int ch = 0; ch < d; ch++) mu[ch] += r[ch];
                }
                const float inv = 1.f / (float)(cnt > 0 ? cnt : 1);
                for (int ch = 0; ch < d; ch++) mu[ch] *= inv * l->cwm[ch];
            }
            memcpy(c->m, mh + (size_t)(nk - keep) * d, sizeof(float) * (size_t)keep * d);
            memcpy(jc, c->c, sizeof(float) * (size_t)R * d);
            for (int t = 0; t < T; t++) memcpy(jc + (size_t)(R + t) * d, ct + (size_t)t * 2 * d, sizeof(float) * d);
            memcpy(c->c, jc + (size_t)T * d, sizeof(float) * (size_t)R * d);
            for (int t = 0; t < T; t++) {
                float *y = s->y + (size_t)t * d;
                for (int ch = 0; ch < d; ch++) y[ch] = l->cdw_b[ch];
                for (int k = 0; k <= R; k++) {
                    const float *r = jc + (size_t)(t + k) * d, *w = l->cdw_w + (size_t)k * d;
                    for (int ch = 0; ch < d; ch++) y[ch] += w[ch] * r[ch];
                }
                for (int q = 1; q <= R && t + q < T; q++) {
                    const float *r = ct + (size_t)(t + q) * 2 * d, *w = l->cdw_w + (size_t)(R + q) * d;
                    for (int ch = 0; ch < d; ch++) y[ch] += w[ch] * r[ch];
                }
                const float *gt = ct + (size_t)t * 2 * d + d, *mu = s->mean + (size_t)t * d;
                for (int ch = 0; ch < d; ch++) y[ch] = giga_swr((y[ch] + mu[ch]) * giga_sig(gt[ch]));
            }
            linear(st, &l->co, s->y, T, s->o);
            for (size_t i = 0; i < (size_t)T * d; i++) h[i] += s->o[i];
            giga_ffn(st, &l->f2i, &l->f2o, h, T, d, l->hid, s->hid, s->y);
            giga_layer_out(g, l, h, res, s->y, s->misc, T, emb);
            const float rs = sk->rs[j + 1];
            for (size_t i = 0; i < (size_t)T * d; i++) by[i] += rs * h[i];
            c->n = keep;
        }
        gemm(st, &sk->projT, NULL, by, T, s->hid);
        for (size_t i = 0; i < (size_t)T * Din; i++) x[i] += s->hid[i];
    }
    if (st->err) return -1;
    giga_fuse(g, st, x, len3, emb, s->misc, s->lh, s->enc);
    const giga_head_t *hp = &g->head[st->giga_raw ? 0 : 1];
    linear(st, &hp->enc, s->enc, len3, s->ep);
    /* Only the 320 ms preview uses onset bias. Keep the wide fallback
     * independent so it can recover words when full context returns blanks. */
    const enum giga_pass pass = s->chunk * 40 == 320 ? GIGA_PREVIEW : GIGA_STREAM;
    /* Share the encoder, keep the original predictor intact. Let the
     * second predictor fill gaps after 960 ms without a primary emission.
     * Once selected, keep it until the primary starts another word. */
    const size_t start = *pos;
    *pos = giga_decode(g, st, hp, s->ep, len3, s->dec, output, start, s->any, pass, s->frames, NULL, &s->alternate);
    if (*pos != start) s->primary_quiet = 0;
    else if (s->primary_quiet <= 24) s->primary_quiet += len3;
    giga_activity(s, pcm, count);
    /* Below -50 dBFS for a second, only the original path may speak. */
    const int use = s->quiet_rows < 100 && (s->alternate || s->primary_quiet > 24);
    const size_t next = giga_decode(g, st, hp, s->ep, len3, s->shadow, use ? output : (tstt_output){0},
                                    start, s->any, pass, s->frames, &s->blank_run, use ? &s->alternate : NULL);
    if (use) *pos = next;
    s->frames += (uint64_t)len3;
    return st->err ? -1 : 0;
}

int tstt_stream_decode(tstt_stream *s, const float *pcm, int n, int final, tstt_output output) {
    char *out = output.text;
    size_t cap = output.cap;
    if (out && cap) out[0] = 0;
    if (!s || s->done || n < 0 || (!pcm && n > 0) || (!out && cap)) return -1;
    for (int i = 0; i < n; i++)
        if (!isfinite(pcm[i])) return -1;
    if (s->nwave + n > s->cwave) {
        const int c = 2 * (s->nwave + n) + 4096;
        float *w = (float *)realloc(s->wave, sizeof(float) * (size_t)c);
        if (!w) return -1;
        s->wave = w;
        s->cwave = c;
    }
    if (n) memcpy(s->wave + s->nwave, pcm, sizeof(float) * (size_t)n);
    s->nwave += n;
    /* Retain PCM until its mel rows have reached the decoder. */
    const int pending = s->nmel * 160;
    if (s->nwave - pending >= 320) {
        const int fr = (s->nwave - pending - 320) / 160 + 1;
        if (s->nmel + fr > s->cmel) {
            const int c = 2 * (s->nmel + fr) + 64;
            float *mm = (float *)realloc(s->mel, sizeof(float) * (size_t)c * 64);
            if (!mm) return -1;
            s->mel = mm;
            s->cmel = c;
        }
        giga_meljob_t mj = {s->m->giga, s->wave + pending, s->mel + (size_t)s->nmel * 64};
        tstt_parallel_for(s->st->ctx.pool, fr, 1, 8, giga_mel_rows, &mj);
        s->nmel += fr;
    }
    size_t pos = 0;
    int r = 0, off = 0;
    for (; r == 0 && s->nmel - off >= s->size; off += s->size) r = giga_stream_chunk(s, s->mel + (size_t)off * 64, s->wave + (size_t)off * 160, s->size, output, &pos);
    if (r == 0 && final && s->nmel > off) { r = giga_stream_chunk(s, s->mel + (size_t)off * 64, s->wave + (size_t)off * 160, s->nmel - off, output, &pos); off = s->nmel; }
    if (off > s->nmel) off = s->nmel;
    memmove(s->mel, s->mel + (size_t)off * 64, sizeof(float) * (size_t)(s->nmel - off) * 64);
    s->nmel -= off;
    s->nwave -= off * 160;
    if (off) memmove(s->wave, s->wave + (size_t)off * 160, sizeof(float) * (size_t)s->nwave);
    if (final) s->done = 1;
    if (r) return -1;
    if (pos) s->any = 1;
    return (int)(pos < cap ? pos : (cap ? cap - 1 : 0));
}
#endif /* TSTT_GIGAAM */

/* Copy the live state so a reading of an unfinished chunk can be thrown away. Same model and chunk size. */
int tstt_stream_copy(tstt_stream *d, const tstt_stream *s) {
    if (!d || !s || d->m != s->m || d->chunk != s->chunk) return -1;
    const giga_model_t *g = s->m->giga;
    if (s->nwave > d->cwave) { float *w = (float *)realloc(d->wave, sizeof(float) * (size_t)s->nwave); if (!w) return -1; d->wave = w; d->cwave = s->nwave; }
    if (s->nmel > d->cmel) { float *w = (float *)realloc(d->mel, sizeof(float) * (size_t)s->nmel * 64); if (!w) return -1; d->mel = w; d->cmel = s->nmel; }
    if (s->nwave) memcpy(d->wave, s->wave, sizeof(float) * (size_t)s->nwave);
    if (s->nmel) memcpy(d->mel, s->mel, sizeof(float) * (size_t)s->nmel * 64);
    d->nwave = s->nwave; d->nmel = s->nmel; d->done = s->done; d->any = s->any; d->blank_run = s->blank_run;
    d->primary_quiet = s->primary_quiet; d->alternate = s->alternate; d->frames = s->frames; d->quiet_rows = s->quiet_rows;
    d->st->giga_lang = s->st->giga_lang; d->st->giga_raw = s->st->giga_raw;
#define C(f, n) memcpy(d->f, s->f, sizeof(float) * (size_t)(n))
    C(c1c, 2 * 64); C(c2c, 64 * 16); C(c3c, 31 * 64); C(dwc, 2 * 15 * 128);
    const size_t vmax = (size_t)(g->head[0].V > g->head[1].V ? g->head[0].V : g->head[1].V);
    const size_t dec = 6 * (size_t)g->H + 2 * (size_t)g->J + vmax + 2;
    C(dec, dec); C(shadow, dec);
#undef C
    for (int si = 0, li = 0; si < 3; si++)
        for (int j = 0; j < g->s[si].n; j++, li++) {
            const giga_layer_t *l = &g->l[li];
            const size_t rows = (size_t)(GIGA_LEFT / g->s[si].ds), w = (size_t)l->heads * GIGA_HD, dd = (size_t)l->dim;
            memcpy(d->lc[li].k, s->lc[li].k, sizeof(float) * rows * w); memcpy(d->lc[li].v, s->lc[li].v, sizeof(float) * rows * w);
            memcpy(d->lc[li].m, s->lc[li].m, sizeof(float) * rows * dd);
            memcpy(d->lc[li].c, s->lc[li].c, sizeof(float) * (size_t)((l->ksz - 1) / 2) * dd);
            d->lc[li].n = s->lc[li].n;
        }
    return 0;
}
