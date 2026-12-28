/* GigaAM Multilingual v2 (ai-sage, MIT): Zapformer encoder (3 stacks, RoPE, gated attention, FiLM language
 * conditioning) and two RNN-T heads (raw and formatted e2e). Offline, whole-utterance mode. Weights come from
 * tools/convert_gigaam.py (.tstt version 4). Included by model.c under TSTT_GIGAAM. */
#ifdef TSTT_GIGAAM

#define GIGA_MAX_LAYERS 64
#define GIGA_MAX_LANGS 64
#define GIGA_HD 64 /* query and value head width */
#define GIGA_ROWS_MAX 10000 /* rows of the position tables, one for each 40 ms */
#define GIGA_MAX_CLIP_S 399.f /* the longest audio that one pass can read */

typedef struct {
    int dim, heads, hid, ksz;
    lin_t f1i, f1o, f2i, f2o, qk, vg, ao, ci, co;
    const float *qkn, *cdw_w, *cdw_b, *cwm, *norm, *film_w, *film_b;
    size_t film_at; /* its [2 * dim] conditioning in tstt_state.giga_cond */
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
    const giga_loops *f;
    float *dft;             /* [320][384]: 161 cos, zeros up to 192, 161 sin, zeros */
    float *fbt, *c1t, *dwt; /* fb, c1w and dww, transposed to [161][64], [9][16] and [9][128] */
    const float *c2p, *c3p; /* c2 and c3 in panels of 16 rows, [K][16], for f->product4 */
    size_t cond;            /* floats of language conditioning: every film, then the late fusion */
    giga_stack_t s[3];
    giga_layer_t l[GIGA_MAX_LAYERS];
    giga_head_t head[2]; /* 0 raw, 1 e2e */
    tstt_words *words[2]; /* software words for the e2e head, as in tstt_state.giga_words */
} giga_model_t;

static inline float giga_sig(float x) { return 1.f / (1.f + expf(-x)); }

static int giga_find_lang(const giga_model_t *g, const char *lang) {
    if (!lang || !lang[0] || strcmp(lang, "auto") == 0) return 0;
    for (int i = 0; i < g->nlang; i++)
        if (strcmp(g->langs[i], lang) == 0) return i + 1;
    return -1;
}

static void giga_free(tstt_model *m) {
    for (int i = 0; m->giga && i < 2; i++) tstt_words_free(m->giga->words[i]);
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

/* Rows and columns swapped, in memory that the model owns */
static float *giga_transposed(tstt_model *m, const float *x, int rows, int cols) {
    float *t = (float *)own(m, sizeof(float) * (size_t)rows * cols);
    for (int r = 0; t && r < rows; r++)
        for (int c = 0; c < cols; c++) t[(size_t)c * rows + r] = x[(size_t)r * cols + c];
    return t;
}
static const float *giga_panels(tstt_model *m, const mat_t *w) {
    if (!w->f || w->N % 16) return NULL;
    float *p = (float *)own(m, sizeof(float) * (size_t)w->N * w->K);
    for (int n = 0; p && n < w->N; n++)
        for (int k = 0; k < w->K; k++) p[((size_t)(n / 16) * w->K + k) * 16 + n % 16] = w->f[(size_t)n * w->K + k];
    return p;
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
                l->film_at = g->cond;
                g->cond += 2 * (size_t)d;
            }
#undef P
        }
    }
    g->nl = li;
    const tdir_t *lt = find(m, "lang");
    if (!lt || lt->ndim != 2 || (int)lt->shape[1] != g->E || (int)lt->shape[0] < g->nlang + 1) { fail(m, "giga: bad lang table"); return -1; }
    g->nlang_rows = (int)lt->shape[0];
    g->lang = F32(m, "lang", (uint64_t)g->nlang_rows * g->E, 0);
    g->rcos = F32(m, "rope.cos", GIGA_ROWS_MAX * 32ull, 0); g->rsin = F32(m, "rope.sin", GIGA_ROWS_MAX * 32ull, 0);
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
    for (int i = 0; i < 2; i++)
        if (!(g->words[i] = tstt_software_words(!i, g->head[1].vocab, g->head[1].V))) return -1;
    g->cond += (size_t)g->lf_hidden;
    g->f = tstt_pick_giga_loops(flags);
    g->dft = (float *)own(m, sizeof(float) * 320 * 384);
    g->fbt = giga_transposed(m, g->fb, 64, 161);
    g->c1t = giga_transposed(m, g->c1w, 16, 9);
    g->dwt = giga_transposed(m, g->dww, 128, 9);
    if (!g->dft || !g->fbt || !g->c1t || !g->dwt) return -1;
    memset(g->dft, 0, sizeof(float) * 320 * 384);
    for (int n = 0; n < 320; n++)
        for (int k = 0; k < 161; k++) {
            const double ang = 2.0 * 3.14159265358979323846 * (double)((k * n) % 320) / 320.0;
            g->dft[n * 384 + k] = (float)cos(ang);
            g->dft[n * 384 + 192 + k] = (float)sin(ang);
        }
    if (g->f->product4) {
        g->c2p = giga_panels(m, &g->c2);
        g->c3p = giga_panels(m, &g->c3);
        if (m->err) return -1;
    }
    m->n_layers = g->nl; m->d = D0; m->H = g->s[0].dim / GIGA_HD; m->n_vocab = g->head[1].V;
    m->def = tstt_state_new(m);
    if (!m->def) return -1;
#ifndef TSTT_NO_STDIO
    snprintf(m->info, sizeof m->info, "gigaam_v2 enc=%d+%d+%d layers dims=%d/%d/%d langs=%d V=%d/%d weights=%s kernels=%s%s",
             g->s[0].n, g->s[1].n, g->s[2].n, g->s[0].dim, g->s[1].dim, g->s[2].dim, g->nlang, g->head[0].V, g->head[1].V,
             m->n_i8 ? "int8 per-channel" : "f32", g->f->product4 ? g->f->name : m->p ? m->p->name : m->k->name, tstt_gemm_backend());
#endif
    return 0;
}

/* ------------------------------------------------------------------ work memory */
typedef struct {
    int L, Tm, T2, F2, T3, Tp;
    size_t n[24], at[24]; /* floats and byte offset of each buffer */
    size_t total;
} giga_plan_t;
enum { GB_X, GB_MEL, GB_A1, GB_COL, GB_A2, GB_A3, GB_DW, GB_P1, GB_H, GB_RES, GB_QN, GB_BY, GB_HID, GB_QK, GB_VG, GB_O,
       GB_CT, GB_Y, GB_SC, GB_LH, GB_ENC, GB_EP, GB_MISC, GB_N };

/* Scratch of one thread in giga_att_head for at most `keys` keys */
static size_t giga_head_floats(const giga_model_t *g, size_t keys) {
    const size_t nk = (keys + 15) / 16, group = (size_t)g->f->group;
    return (nk + group) * 16 * GIGA_HD + group * nk * 256 + 16 * GIGA_HD;
}

static int giga_plan(const tstt_model *m, int n_samples, int nthreads, giga_plan_t *p) {
    const giga_model_t *g = m->giga;
    memset(p, 0, sizeof *p);
    if (n_samples < 320 * 8) return 0;
    p->L = n_samples;
    p->Tm = (n_samples - 320) / 160 + 1;
    p->T2 = (p->Tm - 1) / 2 + 1; p->F2 = 31;
    p->T3 = (p->T2 - 1) / 2 + 1;
    p->Tp = p->T3 + (p->T3 & 1);
    if (p->Tp > GIGA_ROWS_MAX) return -1; /* tstt_transcribe splits longer audio */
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
    p->n[GB_SC] = (size_t)(nthreads < 1 ? 1 : nthreads) * giga_head_floats(g, Tp);
    p->n[GB_LH] = T3 * (size_t)g->lf_hidden;
    p->n[GB_ENC] = T3 * 1024;
    p->n[GB_EP] = T3 * (size_t)g->J;
    p->n[GB_MISC] = 16 * (size_t)g->H + 4 * (size_t)g->J + 2 * (size_t)(g->head[1].V > g->head[0].V ? g->head[1].V : g->head[0].V) + 8 +
                    dmax;
    /* X and MISC live for the whole reading. The front end, the encoder and the fusion with the decoder run one after
     * the other and hand over only X, so their buffers share one space. */
    static const uint8_t part[GB_N] = {
        [GB_MEL] = 1, [GB_A1] = 1, [GB_COL] = 1, [GB_A2] = 1, [GB_A3] = 1, [GB_DW] = 1, [GB_P1] = 1,
        [GB_H] = 2, [GB_RES] = 2, [GB_QN] = 2, [GB_BY] = 2, [GB_HID] = 2, [GB_QK] = 2, [GB_VG] = 2, [GB_O] = 2,
        [GB_CT] = 2, [GB_Y] = 2, [GB_SC] = 2, [GB_LH] = 3, [GB_ENC] = 3, [GB_EP] = 3};
    size_t end[4] = {0};
    for (int s = 0; s < 4; s++) {
        if (s) end[s] = end[0];
        for (int i = 0; i < GB_N; i++) {
            if (part[i] != s) continue;
            p->at[i] = end[s];
            end[s] += (p->n[i] * sizeof(float) + 63) & ~(size_t)63;
        }
        if (end[s] > p->total) p->total = end[s];
    }
    return 1;
}
static size_t giga_arena_bytes(const tstt_model *m, int n_samples, int threads) {
    giga_plan_t p;
    return giga_plan(m, n_samples, threads, &p) == 1 ? p.total + 64 : 0;
}

/* ------------------------------------------------------------------ pieces
 * Jobs over rows for tstt_parallel_for. The arithmetic is in giga_loops.c. */
typedef struct { const giga_model_t *g; const float *audio; float *mel; } giga_meljob_t;
static void giga_mel_rows(void *a, int t0, int t1) {
    const giga_meljob_t *j = (const giga_meljob_t *)a;
    j->g->f->mel(j->audio, j->g->window, j->g->dft, j->g->fbt, t0, t1, j->mel);
}

/* conv1 (1 -> 16, pad time 2/0, freq 1/1) + SwishR; out [Tm][64][16] */
typedef struct { const giga_model_t *g; const float *mel; float *out; int lo; } giga_c1job_t; /* lo: first readable row (-2 with a cache) */
static void giga_c1_rows(void *a, int t0, int t1) {
    const giga_c1job_t *j = (const giga_c1job_t *)a;
    for (int t = t0; t < t1; t++)
        j->g->f->conv1(j->mel + (ptrdiff_t)t * 64, t - j->lo < 2 ? t - j->lo : 2, j->g->c1t, j->g->c1b, j->out + (size_t)t * 64 * 16);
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
/* y = swish_r(col w^T + b), M rows */
typedef struct { const giga_model_t *g; const mat_t *w; const float *b, *panels, *col; float *y; int M; } giga_convjob_t;
static void giga_conv_panels(void *a, int p0, int p1) {
    const giga_convjob_t *j = (const giga_convjob_t *)a;
    const int N = j->w->N, K = j->w->K;
    float x[16 * 64 * 9], sum[4 * 256];
    for (int p = p0; p < p1; p++) {
        const int rows = j->M - 16 * p < 16 ? j->M - 16 * p : 16;
        float *y = j->y + (size_t)p * 16 * N;
        j->g->f->pack(j->col + (size_t)p * 16 * K, (size_t)K, rows, K, x);
        for (int n = 0; n < N; n += 16) {
            j->g->f->product4(x, j->panels + (size_t)n * K, K, sum);
            for (int r = 0; r < rows; r++)
                for (int c = 0; c < 16; c++) {
                    const float *s = sum + 16 * r + c;
                    y[(size_t)r * N + n + c] = ((s[0] + s[256]) + (s[512] + s[768])) + j->b[n + c];
                }
        }
        j->g->f->swish_r(y, (size_t)rows * N);
    }
}
static void giga_conv(const giga_model_t *g, tstt_state *st, const mat_t *w, const float *b, const float *panels, const float *col, int M, float *y) {
    giga_convjob_t j = {g, w, b, panels, col, y, M};
    if (panels) tstt_parallel_for(st->ctx.pool, (M + 15) / 16, 1, 4, giga_conv_panels, &j);
    else if (tstt_gemm_post(&st->ctx, w, b, col, M, y, g->f->swish_r)) st->err = 1;
}
/* ConvNeXt depthwise 3x3 (pad time 2/0, freq 1/1): in/out [T][15][128] */
typedef struct { const giga_model_t *g; const float *in; float *out; int lo; } giga_dwjob_t;
static void giga_dw_rows(void *a, int t0, int t1) {
    const giga_dwjob_t *j = (const giga_dwjob_t *)a;
    for (int t = t0; t < t1; t++)
        for (int f = 0; f < 15; f++) {
            float *o = j->out + ((size_t)t * 15 + f) * 128;
            memcpy(o, j->g->dwb, sizeof(float) * 128);
            for (int kt = 0; kt < 3; kt++) {
                const int ti = t + kt - 2;
                if (ti < j->lo) continue;
                for (int kf = 0; kf < 3; kf++) {
                    const int fi = f + kf - 1;
                    if (fi < 0 || fi >= 15) continue;
                    j->g->f->mul_add(o, j->g->dwt + (kt * 3 + kf) * 128, j->in + ((ptrdiff_t)ti * 15 + fi) * 128, 128);
                }
            }
        }
}
/* The ConvNeXt block and the projection to 1024: in [T][15][128] -> x [T][1024]. p1: [T][15][384] of scratch */
typedef struct { const float *in; float *out; } giga_foldjob_t;
static void giga_fold_rows(void *a, int t0, int t1) { /* [15][128] -> [128][15] */
    const giga_foldjob_t *j = (const giga_foldjob_t *)a;
    for (int t = t0; t < t1; t++)
        for (int c = 0; c < 128; c++)
            for (int f = 0; f < 15; f++) j->out[(size_t)t * 1920 + c * 15 + f] = j->in[((size_t)t * 15 + f) * 128 + c];
}
static void giga_front_out(const giga_model_t *g, tstt_state *st, float *in, int lo, int T, float *dw, float *p1, float *x) {
    giga_dwjob_t dj = {g, in, dw, lo};
    tstt_parallel_for(st->ctx.pool, T, 1, 4, giga_dw_rows, &dj);
    if (tstt_gemm_post(&st->ctx, &g->pw1.w, g->pw1.b, dw, T * 15, p1, g->f->swish_l)) st->err = 1;
    linear_add(st, &g->pw2, p1, NULL, T * 15, dw, in);
    giga_foldjob_t fj = {in, p1};
    tstt_parallel_for(st->ctx.pool, T, 1, 16, giga_fold_rows, &fj);
    linear(st, &g->fout, p1, T, x);
}

/* One head of 64-wide attention: T queries over nk keys. Row t of q, k, v and gate starts at t * ld. */
typedef struct {
    const giga_model_t *g;
    const float *q, *k, *v, *gate;
    size_t ldq, ldk, ldv, ldg, ldo;
    float *o, *tmp; /* tmp: `stride` floats per thread (giga_head_floats) */
    size_t stride;
    int T, nk;
    const int *begin; /* first key of each query, 16 values that never fall, for T <= 16; NULL: 0 */
} giga_attjob_t;
static void giga_att_head(void *a, int hd, int th) {
    const giga_attjob_t *j = (const giga_attjob_t *)a;
    const giga_loops *f = j->g->f;
    const int T = j->T, nk = j->nk, np = (nk + 15) / 16, group = f->group, at = hd * GIGA_HD;
    float *kp = j->tmp + (size_t)th * j->stride, *qp = kp + (size_t)np * 1024, *s = qp + (size_t)group * 1024;
    float *mixed = s + (size_t)group * np * 256;
    for (int p = 0; p < np; p++) f->pack(j->k + (size_t)p * 16 * j->ldk + at, j->ldk, nk - p * 16 < 16 ? nk - p * 16 : 16, GIGA_HD, kp + (size_t)p * 1024);
    for (size_t i = 0; i < (size_t)np * 1024; i++) kp[i] *= 0.125f;
    for (int t0 = 0; t0 < T; t0 += 16 * group) {
        const int nq = (T - t0 + 15) / 16 < group ? (T - t0 + 15) / 16 : group;
        for (int p = 0; p < nq; p++) {
            const int t = t0 + 16 * p;
            f->pack(j->q + (size_t)t * j->ldq + at, j->ldq, T - t < 16 ? T - t : 16, GIGA_HD, qp + (size_t)p * 1024);
        }
        f->scores(qp, nq, kp, np, s);
        for (int p = 0; p < nq; p++) {
            const int t = t0 + 16 * p, rows = T - t < 16 ? T - t : 16;
            float *sp = s + (size_t)p * np * 256;
            f->softmax(sp, nk, j->begin);
            f->mix(sp, nk, j->v + at, j->ldv, mixed);
            for (int r = 0; r < rows; r++) {
                float *o = j->o + (size_t)(t + r) * j->ldo + at;
                memcpy(o, mixed + 64 * r, sizeof(float) * 64);
                f->gate(o, j->gate + (size_t)(t + r) * j->ldg + at, 64);
            }
        }
    }
}

/* Row jobs of one encoder layer of a whole recording */
typedef struct {
    const giga_model_t *g;
    const giga_layer_t *l;
    float *h, *res, *qn, *qk, *vg, *ct, *mean, *y, *by;
    const float *film;
    float rs;
    int T, Tv;
} giga_rowjob_t;
static void giga_norm_rows(void *a, int t0, int t1) { /* res = h, qn = norm(h) */
    const giga_rowjob_t *j = (const giga_rowjob_t *)a;
    const size_t d = (size_t)j->l->dim;
    memcpy(j->res + t0 * d, j->h + t0 * d, sizeof(float) * (size_t)(t1 - t0) * d);
    for (int t = t0; t < t1; t++) j->g->f->rms(j->qn + t * d, j->h + t * d, j->l->qkn, d);
}
static void giga_rot_rows(void *a, int t0, int t1) { /* RoPE on queries and keys, gate on values */
    const giga_rowjob_t *j = (const giga_rowjob_t *)a;
    const size_t W = (size_t)j->l->heads * GIGA_HD;
    for (int t = t0; t < t1; t++) {
        const float *c = j->g->rcos + (size_t)t * 32, *s = j->g->rsin + (size_t)t * 32;
        float *x = j->qk + t * 2 * W, *v = j->vg + t * 3 * W;
        j->g->f->rope(x, c, s, j->l->heads);
        j->g->f->rope(x + W, c, s, j->l->heads);
        j->g->f->gate(v, v + W, W);
    }
}
static void giga_mean_cols(void *a, int c0, int c1) { /* weighted mean over time */
    const giga_rowjob_t *j = (const giga_rowjob_t *)a;
    const size_t d = (size_t)j->l->dim;
    for (int b = c0; b < c1; b += 64) {
        const int n = c1 - b < 64 ? c1 - b : 64;
        double sum[64] = {0};
        for (int t = 0; t < j->Tv; t++) {
            const float *x = j->ct + (size_t)t * 2 * d + b;
            for (int c = 0; c < n; c++) sum[c] += x[c];
        }
        for (int c = 0; c < n; c++) j->mean[b + c] = (float)(sum[c] / j->Tv) * j->l->cwm[b + c];
    }
}
static void giga_cdw_rows(void *a, int t0, int t1) {
    const giga_rowjob_t *j = (const giga_rowjob_t *)a;
    const int d = j->l->dim, K = j->l->ksz, P = (K - 1) / 2;
    for (int t = t0; t < t1; t++) {
        float *y = j->y + (size_t)t * d;
        memcpy(y, j->l->cdw_b, sizeof(float) * (size_t)d);
        for (int k = 0; k < K; k++) {
            const int s = t + k - P;
            if (s >= 0 && s < j->T) j->g->f->mul_add(y, j->l->cdw_w + (size_t)k * d, j->ct + (size_t)s * 2 * d, (size_t)d);
        }
        j->g->f->swish_gate(y, j->mean, j->ct + (size_t)t * 2 * d + d, (size_t)d);
    }
}
static void giga_out_rows(void *a, int t0, int t1) { /* mix with the layer input, norm, language, sum of the stack */
    const giga_rowjob_t *j = (const giga_rowjob_t *)a;
    const size_t d = (size_t)j->l->dim;
    for (int t = t0; t < t1; t++) {
        float *h = j->h + t * d;
        j->g->f->layer_out(h, j->res + t * d, j->l->norm, j->film, d);
        j->g->f->scale_add(j->by + t * d, h, j->rs, d);
    }
}

typedef struct { float *h, *by; float rs, is; size_t d; } giga_injob_t;
static void giga_in_rows(void *a, int t0, int t1) { /* start of a stack */
    const giga_injob_t *j = (const giga_injob_t *)a;
    for (size_t i = t0 * j->d; i < t1 * j->d; i++) { j->by[i] = j->rs * j->h[i]; j->h[i] *= j->is; }
}

static void giga_ffn(const giga_model_t *g, tstt_state *st, const lin_t *in, const lin_t *out, float *h, int T, float *buf, float *tmp) {
    if (tstt_gemm_post(&st->ctx, &in->w, in->b, h, T, buf, g->f->swish_r)) st->err = 1;
    linear_add(st, out, buf, NULL, T, tmp, h);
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

/* gates: [4H] of h * whh for the state before the token */
static void giga_lstm_cell(const giga_model_t *g, const giga_head_t *hp, int tok, const float *gates, float *h, float *c) {
    const int H = g->H;
    const float *gx = hp->gx + (size_t)tok * 4 * H;
    for (int i = 0; i < H; i++) {
        const float ig = giga_sig(gates[i] + gx[i]), fg = giga_sig(gates[H + i] + gx[H + i]);
        const float gg = tanhf(gates[2 * H + i] + gx[2 * H + i]), og = giga_sig(gates[3 * H + i] + gx[3 * H + i]);
        c[i] = fg * c[i] + ig * gg;
        h[i] = og * tanhf(c[i]);
    }
}
static void giga_lstm(const giga_model_t *g, tstt_state *st, const giga_head_t *hp, int tok, float *h, float *c, float *gates) {
    gemm(st, &hp->whh, NULL, h, 1, gates);
    giga_lstm_cell(g, hp, tok, gates, h, c);
}


/* y = b + W emb, rows of E values */
static void giga_affine(const float *b, const float *w, const float *emb, int rows, int E, float *y) {
    for (int r = 0; r < rows; r++, w += E) {
        float v = b[r];
        for (int e = 0; e < E; e++) v += w[e] * emb[e];
        y[r] = v;
    }
}
/* The language conditioning depends only on the language, so a state computes it once: 2 * dim values for each layer
 * with FiLM at film_at, then the bias of the late fusion. NULL: out of memory */
static const float *giga_condition(const giga_model_t *g, tstt_state *st) {
    if (!st->giga_cond) {
        if (!(st->giga_cond = (float *)malloc(sizeof(float) * g->cond))) { st->err = 1; return NULL; }
        st->giga_cond_lang = -1;
    }
    if (st->giga_cond_lang != st->giga_lang) {
        const float *emb = g->lang + (size_t)st->giga_lang * g->E;
        for (int i = 0; i < g->nl; i++) {
            const giga_layer_t *l = &g->l[i];
            if (l->film_w) giga_affine(l->film_b, l->film_w, emb, 2 * l->dim, g->E, st->giga_cond + l->film_at);
        }
        giga_affine(g->w1.b, g->w1l, emb, g->lf_hidden, g->E, st->giga_cond + g->cond - g->lf_hidden);
        st->giga_cond_lang = st->giga_lang;
    }
    return st->giga_cond;
}

/* Output RMS norm of the encoder rows, then the late language fusion added to x (lh, tmp: scratch) */
typedef struct { const giga_model_t *g; float *x; } giga_fusejob_t;
static void giga_fuse_rows(void *a, int t0, int t1) {
    const giga_fusejob_t *j = (const giga_fusejob_t *)a;
    for (int t = t0; t < t1; t++) {
        float *r = j->x + (size_t)t * 1024;
        double ss = 0;
        for (int i = 0; i < 1024; i++) ss += (double)r[i] * r[i];
        const float sc = j->g->on_scale / sqrtf((float)(ss / 1024) + j->g->on_eps * j->g->on_eps);
        for (int i = 0; i < 1024; i++) r[i] *= sc;
    }
}
static void giga_relu(float *x, size_t n) { for (size_t i = 0; i < n; i++) x[i] = x[i] > 0.f ? x[i] : 0.f; }
static void giga_fuse(const giga_model_t *g, tstt_state *st, float *x, int T, const float *cond, float *lh, float *tmp) {
    giga_fusejob_t j = {g, x};
    tstt_parallel_for(st->ctx.pool, T, 1, 8, giga_fuse_rows, &j);
    if (tstt_gemm_post(&st->ctx, &g->w1.w, cond + g->cond - g->lf_hidden, x, T, lh, giga_relu)) st->err = 1;
    linear_add(st, &g->w2, lh, NULL, T, tmp, x);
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

/* ------------------------------------------------------------------ preferred words
 * The greedy pass keeps what it computes. Where a listed word (words.c) could be, a small beam search reads the same rows
 * again, and each letter of such a word earns a bonus. Speech without such a place costs almost nothing more. */
#define GIGA_SLOTS 40  /* predictor states of branches that stay in memory: 3 * TSTT_BEAM_MAX to 64 */
#define GIGA_RARE -14.f /* no bonus helps a token below this log probability */
#define GIGA_SURE -.01f /* a blank above this one lets no token start */
#define GIGA_HOPE 6.f  /* a listed word is worth a search if its first token with the bonus is this close to certain */
#define GIGA_WIDTH 6.  /* a path this far behind the best one ends */
#define GIGA_SHIFT 3   /* rows between the places where two readings put the same token */
#define GIGA_LOST 3    /* tokens of the greedy reading that a better one may leave without a match */

/* A token of a reading, with the one before it: readings share their beginnings. */
typedef struct { int before, id, frame; float confidence; } giga_token_t;
/* What one row says after some tokens: one product of the greedy pass, with the tokens that a bonus can still help */
typedef struct {
    int after, next;   /* the tokens before it, and the view of the same row after fewer tokens or -1 */
    int from, to, top; /* its tokens in giga_greedy_t, and the likeliest one */
    float blank, peak, total; /* logits of the blank and of `top`, and the logarithm of the sum */
    float first[2];    /* the best first token of a listed word with its bonus: with a space before it, or any */
} giga_view_t;
typedef struct {
    const tstt_words *words;
    const float *dec;
    size_t width;           /* floats of a state */
    int H, J, count, views, likely, err;
    int states_room, views_room, likely_room;
    giga_token_t *token;
    float *state;           /* predictor states [h H][c H][pred J] before each token and at the end */
    int *row;               /* the last view of each row, or -1 */
    giga_view_t *view;
    int *id;                /* the tokens of the views, and their logits */
    float *logit;
} giga_greedy_t;

/* Room for n more items of an array */
static int giga_grow(void **items, size_t size, int *room, int used, int n) {
    if (used + n <= *room) return 0;
    const int more = 2 * (used + n);
    void *p = realloc(*items, size * (size_t)more);
    if (!p) return -1;
    *items = p;
    *room = more;
    return 0;
}
static void giga_state(giga_greedy_t *k) {
    if (k->err || giga_grow((void **)&k->state, sizeof(float) * k->width, &k->states_room, k->count, 1)) { k->err = 1; return; }
    float *state = k->state + k->width * (size_t)k->count;
    memcpy(state, k->dec, sizeof(float) * 2 * (size_t)k->H);
    memcpy(state + 2 * k->H, k->dec + 6 * (size_t)k->H, sizeof(float) * (size_t)k->J);
}
/* tstt_output.emit of the greedy pass */
static void giga_note(void *context, int id, size_t start, size_t end, uint64_t time_ms, float confidence) {
    (void)start; (void)end;
    giga_greedy_t *k = (giga_greedy_t *)context;
    giga_state(k);
    k->token[k->count] = (giga_token_t){k->count - 1, id, (int)(time_ms / 40), confidence};
    k->count++;
}
/* Tokens above `least`, in order. Few of the thousands pass, so blocks of them go at once. */
static int giga_above(const float *lo, int V, float least, int *id) {
    int n = 0;
    for (int i = 0; i < V; i += 16) {
        const int end = i + 16 < V ? i + 16 : V;
        int any = 0;
        for (int j = i; j < end; j++) any |= lo[j] > least;
        for (int j = i; any && j < end; j++)
            if (lo[j] > least) id[n++] = j;
    }
    return n;
}
static void giga_view(giga_greedy_t *k, int t, const float *lo, int V, int top) {
    int room = k->likely_room;
    if (k->err || giga_grow((void **)&k->view, sizeof *k->view, &k->views_room, k->views, 1) ||
        giga_grow((void **)&k->id, sizeof *k->id, &room, k->likely, V) ||
        giga_grow((void **)&k->logit, sizeof *k->logit, &k->likely_room, k->likely, V)) { k->err = 1; return; }
    const float peak = lo[V] > lo[top] ? lo[V] : lo[top];
    giga_view_t *v = &k->view[k->views];
    *v = (giga_view_t){.after = k->count, .next = k->row[t], .from = k->likely, .top = top, .blank = lo[V], .peak = lo[top]};
    k->likely += giga_above(lo, V, peak + GIGA_RARE, k->id + k->likely);
    v->to = k->likely;
    float sum = tstt_fexp(lo[V] - peak);
    for (int i = v->from; i < v->to; i++) {
        k->logit[i] = lo[k->id[i]];
        sum += tstt_fexp(k->logit[i] - peak);
    }
    v->total = peak + logf(sum);
    float best = -INFINITY;
    for (int i = 0; i < k->words->n_first; i++) {
        const tstt_first *f = &k->words->first[i];
        if (i == k->words->n_spaced) v->first[0] = best;
        if (f->id != top && lo[f->id] + f->gain > best) best = lo[f->id] + f->gain;
    }
    if (k->words->n_first == k->words->n_spaced) v->first[0] = best;
    v->first[1] = best;
    k->row[t] = k->views++;
}
static const giga_view_t *giga_seen(const giga_greedy_t *k, int t, int after) {
    int v = k->row[t];
    while (v >= 0 && k->view[v].after != after) v = k->view[v].next;
    return v < 0 ? NULL : &k->view[v];
}

/* Greedy RNN-T over T encoder rows (projected), from and into the carried state dec; text appends at out + n. It leaves
 * what it computed in `keep`. */
static size_t giga_decode(const giga_model_t *g, tstt_state *st, const giga_head_t *hp, const float *ep, int T, float *dec,
                          tstt_output output, size_t n, int any, enum giga_pass pass, uint64_t frame_base, int *blank_run, int *active,
                          giga_greedy_t *keep) {
    const int H = g->H, J = g->J, V = hp->V;
    float *hh = dec, *cc = hh + H, *gates = cc + H, *pp = gates + 4 * H, *z = pp + J, *lo = z + J;
    int reps = 0, pending = -1, token = 0;
    float pending_confidence = 0.f;
    int opening = !any && !n && (pass == GIGA_FINAL || pass == GIGA_PREVIEW);
    for (int t = 0; t < T && !st->err;) {
        const float *e = ep + (size_t)t * J;
        for (int i = 0; i < J; i++) { const float v = e[i] + pp[i]; z[i] = v > 0.f ? v : 0.f; }
        linear(st, &hp->out, z, 1, lo);
        int best = g->f->argmax(lo, V);
        if (keep) giga_view(keep, t, lo, V, best);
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
            for (int i = 0; i < V; i++) {
                if (lo[i] > score && !giga_cyrillic(hp->vocab[i])) {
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

/* A reading that branched off: log probability of its tokens and blanks plus the bonus, last token (-1: none), its
 * predictor state, the bonus alone. States from GIGA_SLOTS on belong to the greedy pass. */
typedef struct { double score; int last, state; float bonus; tstt_match at; } giga_path_t;
typedef struct { double score; int from, id; float bonus; tstt_match at; } giga_choice_t;
/* A text of a branch: the number of the text before it, one token, its own number, and when it was used. The greedy text
 * of n tokens has number n. */
typedef struct { int before, id, self, used; } giga_slot_t;

/* No bonus pays for lost speech. After a listed word the model can stay silent to the end: "zrób commit" for "zrób
 * commit i push na main". So a reading may not have a gap where the greedy one, from its token `first` to `count`, has
 * more than a few tokens. */
static int giga_covers(const giga_token_t *greedy, int first, int count, const giga_token_t *token, int at) {
    if (count <= first) return 1;
    for (int to = greedy[count - 1].frame + GIGA_SHIFT + 1;; at = token[at].before) {
        const int from = at < 0 ? -GIGA_SHIFT - 1 : token[at].frame;
        int lost = 0;
        for (; count > first && greedy[count - 1].frame > from + GIGA_SHIFT; count--)
            lost += greedy[count - 1].frame < to - GIGA_SHIFT;
        if (lost > GIGA_LOST) return 0;
        if (at < 0) return 1;
        to = from;
    }
}

static int giga_same_text(const giga_token_t *token, int a, int b) {
    while (a != b) {
        if (a < 0 || b < 0 || token[a].id != token[b].id) return 0;
        a = token[a].before;
        b = token[b].before;
    }
    return 1;
}

/* log(sum(exp(lo))) */
static double giga_total(const float *lo, int n, float peak) {
    float sum[8] = {0};
    double all = 0;
    int i = 0;
    for (; i + 8 <= n; i += 8)
        for (int j = 0; j < 8; j++) sum[j] += tstt_fexp(lo[i + j] - peak);
    for (; i < n; i++) all += tstt_fexp(lo[i] - peak);
    for (int j = 0; j < 8; j++) all += sum[j];
    return log(all) + peak;
}

typedef struct {
    const giga_model_t *g;
    const giga_head_t *hp;
    const tstt_words *words;
    const giga_greedy_t *greedy;
    float *state;                     /* a row for each slot, as in the greedy pass */
    float *z, *lo, *h, *gates, *pred; /* inputs and outputs of the products, a row for each path */
    int *id;                          /* likely tokens of a path */
    giga_token_t *token;
    giga_slot_t slot[GIGA_SLOTS];
    int count, texts;
} giga_beam_t;

static const float *giga_state_of(const giga_beam_t *b, int state) {
    const giga_greedy_t *k = b->greedy;
    return state < GIGA_SLOTS ? b->state + (size_t)state * k->width : k->state + (size_t)(state - GIGA_SLOTS) * k->width;
}
static int giga_text_of(const giga_beam_t *b, int state) { return state < GIGA_SLOTS ? b->slot[state].self : state - GIGA_SLOTS; }

/* Can a listed word start or go on in this view of the greedy pass? */
static int giga_hope(const giga_beam_t *b, const giga_view_t *v, const tstt_match *at) {
    const giga_greedy_t *k = b->greedy;
    float least = v->total - GIGA_HOPE;
    if (at->node <= 0) return v->first[!at->node] > least;
    if (v->peak > v->blank) { /* the greedy token can lose the bonus of the word so far */
        tstt_match m = *at;
        const float gain = tstt_words_step(b->words, &m, b->hp->vocab[v->top]);
        if (gain < 0.f) least += gain;
    }
    for (int i = v->from; i < v->to; i++) {
        if (k->id[i] == v->top) continue;
        tstt_match m = *at;
        const float gain = tstt_words_step(b->words, &m, b->hp->vocab[k->id[i]]);
        if (gain > 0.f && m.node > 0 && k->logit[i] + gain > least) return 1;
    }
    return 0;
}

/* Reads rows from *row on after `from` tokens of the greedy pass, with all branches, until each of them hears the same
 * token as that pass, or none is left. Returns the last token of the best path that covers the greedy reading, or -1.
 * *after: the greedy tokens up to there. */
static int giga_beam(giga_beam_t *b, tstt_state *st, const float *ep, int T, int *row, int from, tstt_match at, int *after, float *bonus) {
    const giga_model_t *g = b->g;
    const giga_head_t *hp = b->hp;
    const giga_greedy_t *k = b->greedy;
    const tstt_words *w = b->words;
    const int H = g->H, J = g->J, V = hp->V, B = w->beam;
    giga_path_t done[2 * TSTT_BEAM_MAX] = {{.last = -1, .state = GIGA_SLOTS + from, .at = at}}, open[TSTT_BEAM_MAX], next[TSTT_BEAM_MAX];
    int nd = 1, heard = from, t = *row, taken = 0;
    /* The tokens of the first row that came before count for its limit too. */
    while (taken < from && k->token[from - 1 - taken].frame == t) taken++;
    b->count = 0;
    for (; t < T; t++) {
        const float *e = ep + (size_t)t * J;
        int no = nd;
        memcpy(open, done, sizeof *open * (size_t)no);
        nd = 0;
        for (int step = t == *row ? taken : 0; no; step++) {
            /* The greedy pass has read this row after its own text. The others need a product. */
            const giga_view_t *seen[TSTT_BEAM_MAX];
            int place[TSTT_BEAM_MAX], nz = 0;
            for (int p = 0; p < no; p++) {
                seen[p] = open[p].state < GIGA_SLOTS ? NULL : giga_seen(k, t, open[p].state - GIGA_SLOTS);
                if (seen[p]) continue;
                const float *pred = giga_state_of(b, open[p].state) + 2 * H;
                float *z = b->z + (size_t)nz * J;
                for (int i = 0; i < J; i++) { const float v = e[i] + pred[i]; z[i] = v > 0.f ? v : 0.f; }
                place[p] = nz++;
            }
            if (nz) linear(st, &hp->out, b->z, nz, b->lo);
            if (st->err) return -1;
            double total[TSTT_BEAM_MAX];
            int top1[TSTT_BEAM_MAX];
            float blank[TSTT_BEAM_MAX];
            for (int p = 0; p < no; p++) { /* a blank ends the row for a path */
                if (seen[p]) {
                    top1[p] = seen[p]->top;
                    blank[p] = seen[p]->blank;
                    total[p] = seen[p]->total;
                } else {
                    const float *lo = b->lo + (size_t)place[p] * (V + 1);
                    const float best = lo[top1[p] = g->f->argmax(lo, V)];
                    blank[p] = lo[V];
                    total[p] = giga_total(lo, V + 1, lo[V] > best ? lo[V] : best);
                }
                if (!isfinite(total[p])) { st->err = 1; return -1; }
                giga_path_t path = open[p];
                path.score += blank[p] - total[p];
                int d = 0;
                while (d < nd && done[d].state != path.state && !giga_same_text(b->token, done[d].last, path.last)) d++;
                if (d == nd) { done[nd++] = path; continue; }
                const double hi = done[d].score > path.score ? done[d].score : path.score;
                const double low = done[d].score > path.score ? path.score : done[d].score;
                if (path.score > done[d].score) done[d] = path;
                done[d].score = hi + log1p(exp(low - hi));
            }
            for (int i = 1; i < nd; i++) /* best first */
                for (int j = i; j && done[j].score > done[j - 1].score; j--) { const giga_path_t x = done[j]; done[j] = done[j - 1]; done[j - 1] = x; }
            if (nd > B) nd = B;
            while (nd && done[nd - 1].score < done[0].score - GIGA_WIDTH) nd--;
            const double least = nd == B ? done[B - 1].score : nd ? done[0].score - GIGA_WIDTH : -INFINITY;
            giga_choice_t top[TSTT_BEAM_MAX];
            int nt = 0;
            for (int p = 0; p < no && step < g->maxsym; p++) {
                if (blank[p] - total[p] > GIGA_SURE) continue;
                const float *lo = seen[p] ? k->logit + seen[p]->from : b->lo + (size_t)place[p] * (V + 1);
                const int *id = seen[p] ? k->id + seen[p]->from : b->id;
                const int n = seen[p] ? seen[p]->to - seen[p]->from : giga_above(lo, V, (float)total[p] + GIGA_RARE, b->id);
                const int start = open[p].at.node < 0 ? TSTT_START_SPACED : TSTT_START;
                for (int i = 0; i < n; i++) {
                    /* Only a listed word is worth another path. */
                    if (id[i] != top1[p] && open[p].at.node <= 0 && !(w->starts[id[i]] & start)) continue;
                    const double loss = (seen[p] ? lo[i] : lo[id[i]]) - total[p];
                    if (loss < GIGA_RARE) continue;
                    giga_choice_t c = {open[p].score + loss, p, id[i], open[p].bonus, open[p].at};
                    const float gain = tstt_words_step(w, &c.at, hp->vocab[id[i]]);
                    if (id[i] != top1[p] && !(gain > 0.f && c.at.node > 0)) continue;
                    c.score += gain;
                    c.bonus += gain;
                    if (c.score < least || (nt == B && c.score <= top[B - 1].score)) continue;
                    int j = nt < B ? nt++ : B - 1;
                    for (; j && top[j - 1].score < c.score; j--) top[j] = top[j - 1];
                    top[j] = c;
                }
            }
            /* The paths that finished the row and the new ones share the beam. An equal score goes to the token. */
            while (nd + nt > B) {
                if (nd && (!nt || done[nd - 1].score <= top[nt - 1].score)) nd--;
                else nt--;
            }
            /* The new paths need their states. Many texts come back in the next rows, so the states stay for a while. */
            uint64_t used = 0;
            for (int d = 0; d < nd; d++) if (done[d].state < GIGA_SLOTS) used |= (uint64_t)1 << done[d].state;
            for (int p = 0; p < no; p++) if (open[p].state < GIGA_SLOTS) used |= (uint64_t)1 << open[p].state;
            int fresh[TSTT_BEAM_MAX], nf = 0;
            for (int i = 0; i < nt; i++) {
                const giga_path_t *old = &open[top[i].from];
                const int text = giga_text_of(b, old->state);
                int to = -1;
                if (old->state >= GIGA_SLOTS && text < k->count && k->token[text].id == top[i].id) to = old->state + 1;
                else {
                    int oldest = -1;
                    for (int s = 0; s < GIGA_SLOTS && to < 0; s++) {
                        if (b->slot[s].before == text && b->slot[s].id == top[i].id) to = s;
                        else if (!(used >> s & 1) && (oldest < 0 || b->slot[s].used < b->slot[oldest].used)) oldest = s;
                    }
                    if (to < 0) {
                        to = oldest;
                        const float *state = giga_state_of(b, old->state);
                        b->slot[to] = (giga_slot_t){text, top[i].id, ++b->texts, 0};
                        memcpy(b->state + (size_t)to * k->width, state, sizeof(float) * 2 * H);
                        memcpy(b->h + (size_t)nf * H, state, sizeof(float) * H);
                        fresh[nf++] = to;
                    }
                    b->slot[to].used = b->texts;
                    used |= (uint64_t)1 << to;
                }
                b->token[b->count] = (giga_token_t){old->last, top[i].id, t, 0.f};
                next[i] = (giga_path_t){top[i].score, b->count++, to, top[i].bonus, top[i].at};
            }
            if (nf) gemm(st, &hp->whh, NULL, b->h, nf, b->gates);
            for (int i = 0; i < nf; i++) {
                float *h = b->state + (size_t)fresh[i] * k->width;
                giga_lstm_cell(g, hp, b->slot[fresh[i]].id, b->gates + (size_t)i * 4 * H, h, h + H);
                memcpy(b->h + (size_t)i * H, h, sizeof(float) * H);
            }
            if (nf) linear(st, &hp->pred, b->h, nf, b->pred);
            for (int i = 0; i < nf; i++)
                memcpy(b->state + (size_t)fresh[i] * k->width + 2 * H, b->pred + (size_t)i * J, sizeof(float) * J);
            no = nt;
            memcpy(open, next, sizeof *open * (size_t)no);
        }
        if (!nd) { st->err = 1; return -1; }
        while (heard < k->count && k->token[heard].frame <= t) heard++;
        int d = 0;
        while (d < nd && done[d].state == GIGA_SLOTS + heard) d++;
        if (d == nd) break; /* no branch is left */
        if (heard == from) continue;
        const giga_token_t *last = &k->token[heard - 1];
        for (d = 0; d < nd && done[d].last >= 0; d++) {
            const giga_token_t *own = &b->token[done[d].last];
            if (own->id != last->id || abs(own->frame - last->frame) > 1) break;
            /* The rest of a listed word can still be missing, or a long ending can take its bonus back. */
            if (done[d].at.part > 0.f || done[d].at.tail) break;
        }
        if (d == nd) break;
    }
    int last = -1;
    double best = -INFINITY;
    for (int d = 0; d < nd; d++) {
        const double score = done[d].score - done[d].at.part; /* an unfinished word earns nothing */
        if (score <= best || !giga_covers(k->token, from, heard, b->token, done[d].last)) continue;
        best = score;
        last = done[d].last;
        *bonus = done[d].bonus - done[d].at.part;
    }
    *row = t < T ? t : T - 1;
    *after = heard;
    return last;
}

/* The confidence of n tokens that follow the state in dec, as the greedy decoder gives it. The beam does not keep them:
 * most paths die. */
static void giga_score(const giga_model_t *g, tstt_state *st, const giga_head_t *hp, const float *ep, float *dec, giga_token_t *token, int n) {
    const int H = g->H, J = g->J, V = hp->V;
    float *pred = dec + 6 * H, *z = pred + J, *lo = z + J;
    for (int k = 0; k < n && !st->err; k++) {
        const float *e = ep + (size_t)token[k].frame * J;
        for (int i = 0; i < J; i++) { const float v = e[i] + pred[i]; z[i] = v > 0.f ? v : 0.f; }
        linear(st, &hp->out, z, 1, lo);
        const float best = lo[g->f->argmax(lo, V)];
        token[k].confidence = giga_confidence(lo, V, token[k].id, lo[V] > best ? lo[V] : best);
        if (!isfinite(token[k].confidence)) st->err = 1;
        giga_lstm(g, st, hp, token[k].id, dec, dec + H, dec + 2 * H);
        linear(st, &hp->pred, dec, 1, pred);
    }
}

/* The final reading with a word list: the greedy reading, except where a branch finds more of the listed words */
static size_t giga_decode_words(const giga_model_t *g, tstt_state *st, const giga_head_t *hp, const tstt_words *w, const float *ep, int T,
                                float *dec, tstt_output output) {
    const size_t H = (size_t)g->H, J = (size_t)g->J, B = (size_t)w->beam, V = (size_t)hp->V, tokens = (size_t)T * g->maxsym, width = 2 * H + J;
    const size_t floats = GIGA_SLOTS * width + B * (V + 1 + 2 * J + 5 * H);
    giga_token_t *text = (giga_token_t *)malloc(sizeof *text * tokens * (B + 2) + sizeof(float) * floats + sizeof(int) * (V + (size_t)T));
    if (!text) { st->err = 1; return 0; }
    giga_greedy_t k = {.words = w, .dec = dec, .width = width, .H = g->H, .J = g->J, .token = text + tokens};
    giga_beam_t b = {.g = g, .hp = hp, .words = w, .greedy = &k, .token = text + 2 * tokens};
    b.state = (float *)(b.token + tokens * B);
    b.z = b.state + GIGA_SLOTS * width;
    b.lo = b.z + B * J;
    b.h = b.lo + B * (V + 1);
    b.gates = b.h + B * H;
    b.pred = b.gates + B * 4 * H;
    b.id = (int *)(b.state + floats);
    k.row = b.id + V;
    for (int t = 0; t < T; t++) k.row[t] = -1;
    giga_decode(g, st, hp, ep, T, dec, (tstt_output){.context = &k, .emit = giga_note}, 0, 0, GIGA_FINAL, 0, NULL, NULL, &k);
    giga_state(&k);
    st->err |= k.err;
    b.texts = k.count;
    for (int s = 0; s < GIGA_SLOTS; s++) b.slot[s] = (giga_slot_t){-1, -1, -1, 0};
    int count = 0, at = 0, better = 0;
    tstt_match match = {0};
    float sure = 0.f;
    for (int i = 0; i < k.count; i++) sure += logf(k.token[i].confidence);
    const int search = sure >= w->sure * (float)k.count;
    /* Silence stays silence, whatever the list says. */
    for (int t = 0; k.count && t < T && !st->err; t++) {
        for (;;) {
            const giga_view_t *v = search ? giga_seen(&k, t, at) : NULL;
            if (v && giga_hope(&b, v, &match)) {
                float bonus = 0.f, plain = 0.f;
                int after = at, n = 0;
                const int last = giga_beam(&b, st, ep, T, &t, at, match, &after, &bonus);
                tstt_match old = match;
                for (int i = at; i < after; i++) plain += tstt_words_step(w, &old, hp->vocab[k.token[i].id]);
                if (last >= 0 && bonus > plain - old.part) {
                    for (int i = last; i >= 0; i = b.token[i].before) n++;
                    for (int i = last, to = count + n; i >= 0; i = b.token[i].before) text[--to] = b.token[i];
                    if (output.emit) {
                        const float *state = k.state + width * (size_t)at;
                        memcpy(dec, state, sizeof(float) * 2 * H);
                        memcpy(dec + 6 * H, state + 2 * H, sizeof(float) * J);
                        giga_score(g, st, hp, ep, dec, text + count, n);
                    }
                    better = 1;
                } else
                    for (int i = at; i < after; i++) text[count + n++] = k.token[i];
                for (int i = 0; i < n; i++) tstt_words_step(w, &match, hp->vocab[text[count + i].id]);
                count += n;
                at = after;
                break;
            }
            if (at == k.count || k.token[at].frame > t) break;
            tstt_words_step(w, &match, hp->vocab[k.token[at].id]);
            text[count++] = k.token[at++];
        }
    }
    for (int i = 0; better && output.plain && i < k.count; i++) output.plain(output.context, k.token[i].confidence);
    size_t n = 0;
    if (output.cap) output.text[0] = 0;
    for (int i = 0; i < count && !st->err; i++) {
        const size_t start = n;
        n = giga_put(hp->vocab[text[i].id], output.text, output.cap, n, 0);
        if (output.emit) output.emit(output.context, text[i].id, start, n, (uint64_t)text[i].frame * 40, text[i].confidence);
    }
    free(k.state);
    free(k.view);
    free(k.id);
    free(k.logit);
    free(text);
    return n;
}

int tstt_state_set_words(tstt_state *st, const tstt_words *english, const tstt_words *others) {
    if (!st || !st->m->giga) return -1;
    st->giga_words[0] = english;
    st->giga_words[1] = others;
    return 0;
}
int tstt_set_words(tstt_model *m, const tstt_words *w) { return m ? tstt_state_set_words(m->def, w, w) : -1; }
tstt_words *tstt_model_words(const tstt_model *m, const char *list, float bonus, int beam) {
    return m && m->giga ? tstt_words_new(list, bonus, beam, m->giga->head[1].vocab, m->giga->head[1].V) : NULL;
}
int tstt_prefer_software(tstt_model *m, int on) {
    return m && m->giga ? tstt_state_set_words(m->def, on ? m->giga->words[0] : NULL, on ? m->giga->words[1] : NULL) : -1;
}

static int giga_transcribe_state(const tstt_model *m, tstt_state *st, const float *audio, int n_samples, tstt_output primary, tstt_output latin) {
    const giga_model_t *g = m->giga;
    giga_plan_t pl;
    const int lr = giga_plan(m, n_samples, st->nthreads, &pl);
    if (lr <= 0) return lr;
    if (arena_reserve(st, pl.total + 64)) return -1;
    uint8_t *ap = (uint8_t *)(((uintptr_t)st->arena + 63) & ~(uintptr_t)63);
    float *B[GB_N];
    for (int i = 0; i < GB_N; i++) B[i] = (float *)(ap + pl.at[i]);
    st->err = 0;
    const int Tm = pl.Tm, T2 = pl.T2, T3 = pl.T3, Tp = pl.Tp;
    tstt_pool *pool = st->ctx.pool;
    const float *cond = giga_condition(g, st);
    if (!cond) return -1;

    /* frontend */
    {
        giga_meljob_t mj = {g, audio, B[GB_MEL]};
        tstt_parallel_for(pool, Tm, 1, 8, giga_mel_rows, &mj);
        dump(m, "mel", B[GB_MEL], (size_t)Tm * 64);
        giga_c1job_t c1 = {g, B[GB_MEL], B[GB_A1], 0};
        tstt_parallel_for(pool, Tm, 1, 8, giga_c1_rows, &c1);
        giga_i2cjob_t i2 = {B[GB_A1], B[GB_COL], Tm, 64, 16, 31, 0};
        tstt_parallel_for(pool, T2, 1, 4, giga_i2c_rows, &i2);
        giga_conv(g, st, &g->c2, g->c2b, g->c2p, B[GB_COL], T2 * 31, B[GB_A2]);
        giga_i2cjob_t i3 = {B[GB_A2], B[GB_COL], T2, 31, 64, 15, 0};
        tstt_parallel_for(pool, T3, 1, 4, giga_i2c_rows, &i3);
        giga_conv(g, st, &g->c3, g->c3b, g->c3p, B[GB_COL], T3 * 15, B[GB_A3]);
        memset(B[GB_X], 0, sizeof(float) * (size_t)Tp * 1024);
        giga_front_out(g, st, B[GB_A3], 0, T3, B[GB_DW], B[GB_P1], B[GB_X]);
        dump(m, "front", B[GB_X], (size_t)T3 * 1024);
    }
    if (st->err) return -1;

    /* encoder */
    float *x = B[GB_X], *misc = B[GB_MISC];
    int li = 0;
    for (int s = 0; s < 3 && !st->err; s++) {
        const giga_stack_t *sk = &g->s[s];
        const int ds = sk->ds, T = Tp / ds, d = sk->dim;
        const int Tv = ds == 1 ? T3 : (T3 + ds - 1) / ds;
        if (ds > 1)
            for (int t = T3; t < Tp; t++) memset(x + (size_t)t * 1024, 0, sizeof(float) * 1024);
        float *h = B[GB_H], *by = B[GB_BY];
        gemm(st, &sk->proj, NULL, x, T, h);
        giga_injob_t ij = {h, by, sk->rs[0], sk->is[0], (size_t)d};
        tstt_parallel_for(pool, T, 1, 16, giga_in_rows, &ij);
        for (int j = 0; j < sk->n && !st->err; j++, li++) {
            const giga_layer_t *l = &g->l[li];
            const size_t W = (size_t)l->heads * GIGA_HD;
            giga_rowjob_t r = {g, l, h, B[GB_RES], B[GB_QN], B[GB_QK], B[GB_VG], B[GB_CT], misc, B[GB_Y], by,
                               l->film_w ? cond + l->film_at : NULL, sk->rs[j + 1], T, Tv};
            tstt_parallel_for(pool, T, 1, 8, giga_norm_rows, &r);
            giga_ffn(g, st, &l->f1i, &l->f1o, h, T, B[GB_HID], B[GB_Y]);
            linear(st, &l->qk, r.qn, T, r.qk);
            linear(st, &l->vg, h, T, r.vg);
            tstt_parallel_for(pool, T, 1, 8, giga_rot_rows, &r);
            giga_attjob_t aj = {g, r.qk, r.qk + W, r.vg, r.vg + 2 * W, 2 * W, 2 * W, 3 * W, 3 * W, W, B[GB_O], B[GB_SC],
                                giga_head_floats(g, (size_t)Tp), T, Tv, NULL};
            tstt_pool_run(pool, l->heads, giga_att_head, &aj);
            linear_add(st, &l->ao, B[GB_O], NULL, T, B[GB_Y], h);
            /* convolution module */
            linear(st, &l->ci, h, T, r.ct);
            for (int t = Tv; t < T; t++) memset(r.ct + (size_t)t * 2 * d, 0, sizeof(float) * d);
            tstt_parallel_for(pool, d, 16, 256, giga_mean_cols, &r);
            tstt_parallel_for(pool, T, 1, 4, giga_cdw_rows, &r);
            linear_add(st, &l->co, r.y, NULL, T, B[GB_O], h);
            giga_ffn(g, st, &l->f2i, &l->f2o, h, T, B[GB_HID], B[GB_Y]);
            tstt_parallel_for(pool, T, 1, 8, giga_out_rows, &r);
#ifndef TSTT_NO_STDIO
            if (j == 0) { char nm[16]; snprintf(nm, sizeof nm, "s%d_l0", s); dump(m, nm, h, (size_t)T * d); }
#endif
        }
        if (tstt_gemm_ex(&st->ctx, &sk->projT, NULL, by, NULL, T, B[GB_HID], x)) st->err = 1;
#ifndef TSTT_NO_STDIO
        { char nm[16]; snprintf(nm, sizeof nm, "s%d_out", s); dump(m, nm, x, (size_t)Tp * 1024); }
#endif
    }
    if (st->err) return -1;
    giga_fuse(g, st, x, T3, cond, B[GB_LH], B[GB_ENC]);
    dump(m, "enc", x, (size_t)T3 * 1024);
    if (st->err) return -1;

    /* RNN-T: greedy, then a look at the places where a preferred word could be */
    const giga_head_t *hp = &g->head[st->giga_raw ? 0 : 1];
    linear(st, &hp->enc, x, T3, B[GB_EP]);
    giga_dec_start(g, st, hp, misc);
    const int english = !st->giga_lang || !strcmp(g->langs[st->giga_lang - 1], "en");
    const tstt_words *words = st->giga_raw ? NULL : st->giga_words[!english];
    const size_t n = words ? giga_decode_words(g, st, hp, words, B[GB_EP], T3, misc, primary)
                           : giga_decode(g, st, hp, B[GB_EP], T3, misc, primary, 0, 0, GIGA_FINAL, 0, NULL, NULL, NULL);
    /* Only the predictor needs to restart. Keep the primary text and projected encoder rows. */
    if (latin.text && !st->giga_raw && !st->err && n && n < primary.cap && giga_cyrillic(primary.text)) {
        giga_dec_start(g, st, hp, misc);
        size_t len = giga_decode(g, st, hp, B[GB_EP], T3, misc, latin, 0, 0, GIGA_LATIN, 0, NULL, NULL, NULL);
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
          *lh, *enc, *ep, *dec, *shadow;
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

tstt_stream *tstt_stream_new(const tstt_model *m, const char *lang, int chunk_ms, int threads) {
    if (!m || !m->giga || (chunk_ms != 160 && chunk_ms != 320 && chunk_ms != 640)) return NULL;
    const giga_model_t *g = m->giga;
    tstt_stream *s = (tstt_stream *)calloc(1, sizeof *s);
    if (!s) return NULL;
    s->m = m;
    s->chunk = chunk_ms / 40;
    s->size = 4 * s->chunk;
    if (!(s->st = tstt_state_new(m))) { free(s); return NULL; }
    tstt_state_set_threads(s->st, threads < 1 ? 1 : threads);
    if (!lang) {
        s->st->giga_lang = m->def->giga_lang;
        s->st->giga_raw = m->def->giga_raw;
    } else if (tstt_state_set_language(s->st, lang) < 0) {
        tstt_stream_free(s);
        return NULL;
    }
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
    A(sc, nt * giga_head_floats(g, NK)); A(lh, T * (size_t)g->lf_hidden); A(enc, T * 1024);
    A(ep, T * (size_t)g->J);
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

/* Row jobs of one encoder layer of a live chunk: np cached rows, then T new ones, Tv of them real */
typedef struct { const giga_model_t *g; const giga_layer_t *l; tstt_stream *s; int np, T, Tv, L, R; } giga_live_t;
static void giga_live_rot(void *a, int t0, int t1) { /* history of keys and gated values; RoPE on queries */
    const giga_live_t *j = (const giga_live_t *)a;
    const size_t W = (size_t)j->l->heads * GIGA_HD;
    for (int t = t0; t < t1; t++) {
        const float *v = j->s->vg + t * 3 * W;
        float *q = j->s->qk + t * 2 * W, *to = j->s->vh + (size_t)(j->np + t) * W;
        memcpy(j->s->kh + (size_t)(j->np + t) * W, q + W, sizeof(float) * W);
        memcpy(to, v, sizeof(float) * W);
        j->g->f->gate(to, v + W, W);
        j->g->f->rope(q, j->g->rcos + (size_t)(t + j->np) * 32, j->g->rsin + (size_t)(t + j->np) * 32, j->l->heads);
    }
}
static void giga_live_keys(void *a, int t0, int t1) { /* the cache holds the keys before RoPE */
    const giga_live_t *j = (const giga_live_t *)a;
    const size_t W = (size_t)j->l->heads * GIGA_HD;
    for (int t = t0; t < t1; t++)
        j->g->f->rope(j->s->kh + t * W, j->g->rcos + (size_t)t * 32, j->g->rsin + (size_t)t * 32, j->l->heads);
}
static void giga_live_conv(void *a, int t0, int t1) { /* weighted mean over the attention context, causal depthwise tail */
    const giga_live_t *j = (const giga_live_t *)a;
    const giga_loops *f = j->g->f;
    const giga_layer_t *l = j->l;
    const int d = l->dim, np = j->np, R = j->R;
    const float *ct = j->s->ct;
    for (int t = t0; t < t1; t++) {
        float *mu = j->s->mean + (size_t)t * d, *y = j->s->y + (size_t)t * d;
        const int begin = np + t > j->L ? np + t - j->L : 0, count = np + j->Tv - begin;
        memset(mu, 0, sizeof(float) * (size_t)d);
        f->add_rows(mu, j->s->kh + (size_t)begin * d, count, (size_t)d, (size_t)d);
        const float inv = 1.f / (float)(count > 0 ? count : 1);
        for (int c = 0; c < d; c++) mu[c] *= inv * l->cwm[c];
        memcpy(y, l->cdw_b, sizeof(float) * (size_t)d);
        for (int k = 0; k <= R; k++) f->mul_add(y, l->cdw_w + (size_t)k * d, j->s->vh + (size_t)(t + k) * d, (size_t)d);
        for (int q = 1; q <= R && t + q < j->T; q++) f->mul_add(y, l->cdw_w + (size_t)(R + q) * d, ct + (size_t)(t + q) * 2 * d, (size_t)d);
        f->swish_gate(y, mu, ct + (size_t)t * 2 * d + d, (size_t)d);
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
    /* A last, short chunk needs no padding beyond whole rows of the slowest stack (8 mel frames). */
    const int size = count < s->size ? (count + 7) / 8 * 8 : s->size, T2 = size / 2, T3 = size / 4;
    const int len1 = count, len2 = (len1 + 1) / 2, len3 = (len2 + 1) / 2;
    st->err = 0;
    const float *cond = giga_condition(g, st);
    if (!cond) return -1;
    float *mj = s->melj, *a1 = s->a1j + 64 * 16, *a2 = s->a2j + 31 * 64, *a3 = s->a3j + 2 * 15 * 128;
    memcpy(mj, s->c1c, sizeof(float) * 2 * 64);
    memcpy(mj + 2 * 64, mel, sizeof(float) * (size_t)count * 64);
    giga_zero_rows(mj + 2 * 64, count, size, 64);
    memcpy(s->c1c, mj + (size_t)len1 * 64, sizeof(float) * 2 * 64);
    giga_c1job_t c1 = {g, mj + 2 * 64, a1, -2};
    tstt_parallel_for(pool, size, 1, 8, giga_c1_rows, &c1);
    giga_zero_rows(a1, len1, size, 64 * 16);
    memcpy(s->a1j, s->c2c, sizeof(float) * 64 * 16);
    memcpy(s->c2c, s->a1j + (size_t)len1 * 64 * 16, sizeof(float) * 64 * 16);
    giga_i2cjob_t i2 = {a1, s->col, size, 64, 16, 31, -1};
    tstt_parallel_for(pool, T2, 1, 4, giga_i2c_rows, &i2);
    giga_conv(g, st, &g->c2, g->c2b, g->c2p, s->col, T2 * 31, a2);
    giga_zero_rows(a2, len2, T2, 31 * 64);
    memcpy(s->a2j, s->c3c, sizeof(float) * 31 * 64);
    memcpy(s->c3c, s->a2j + (size_t)len2 * 31 * 64, sizeof(float) * 31 * 64);
    giga_i2cjob_t i3 = {a2, s->col, T2, 31, 64, 15, -1};
    tstt_parallel_for(pool, T3, 1, 4, giga_i2c_rows, &i3);
    giga_conv(g, st, &g->c3, g->c3b, g->c3p, s->col, T3 * 15, a3);
    giga_zero_rows(a3, len3, T3, 15 * 128);
    memcpy(s->a3j, s->dwc, sizeof(float) * 2 * 15 * 128);
    memcpy(s->dwc, s->a3j + (size_t)len3 * 15 * 128, sizeof(float) * 2 * 15 * 128);
    float *x = s->x;
    giga_front_out(g, st, a3, -2, T3, s->dw, s->p1, x);
    giga_zero_rows(x, len3, T3, 1024);
    if (st->err) return -1;

    int li = 0;
    for (int si = 0; si < 3 && !st->err; si++) {
        const giga_stack_t *sk = &g->s[si];
        const int ds = sk->ds, T = T3 / ds, d = sk->dim, L = GIGA_LEFT / ds, Tv = (len3 + ds - 1) / ds;
        float *h = s->h, *by = s->by;
        if (ds > 1) giga_zero_rows(x, len3, T3, 1024);
        gemm(st, &sk->proj, NULL, x, T, h);
        giga_injob_t ij = {h, by, sk->rs[0], sk->is[0], (size_t)d};
        giga_in_rows(&ij, 0, T);
        for (int j = 0; j < sk->n && !st->err; j++, li++) {
            const giga_layer_t *l = &g->l[li];
            giga_lcache_t *c = &s->lc[li];
            const int Wd = l->heads * GIGA_HD, np = c->n, nk = np + T, R = (l->ksz - 1) / 2, keep = nk < L ? nk : L;
            giga_rowjob_t r = {g, l, h, s->res, s->qn, NULL, NULL, NULL, NULL, NULL, by, l->film_w ? cond + l->film_at : NULL, sk->rs[j + 1], T, Tv};
            giga_live_t lj = {g, l, s, np, T, Tv, L, R};
            giga_norm_rows(&r, 0, T);
            giga_ffn(g, st, &l->f1i, &l->f1o, h, T, s->hid, s->y);
            linear(st, &l->qk, s->qn, T, s->qk);
            linear(st, &l->vg, h, T, s->vg);
            memcpy(s->kh, c->k, sizeof(float) * (size_t)np * Wd);
            memcpy(s->vh, c->v, sizeof(float) * (size_t)np * Wd);
            tstt_parallel_for(pool, T, 1, 2, giga_live_rot, &lj);
            memcpy(c->k, s->kh + (size_t)(nk - keep) * Wd, sizeof(float) * (size_t)keep * Wd);
            memcpy(c->v, s->vh + (size_t)(nk - keep) * Wd, sizeof(float) * (size_t)keep * Wd);
            tstt_parallel_for(pool, nk, 1, 8, giga_live_keys, &lj);
            /* Valid keys form one interval, including all real rows in this chunk. */
            int begin[16];
            for (int t = 0; t < 16; t++) {
                const int left = np + (t < T ? t : T - 1) - L;
                begin[t] = left > 0 ? left : 0;
            }
            giga_attjob_t aj = {g, s->qk, s->kh, s->vh, s->vg + 2 * Wd, 2 * (size_t)Wd, (size_t)Wd, (size_t)Wd, 3 * (size_t)Wd, (size_t)Wd,
                                s->o, s->sc, giga_head_floats(g, GIGA_LEFT + (size_t)s->chunk), T, np + Tv, begin};
            tstt_pool_run(pool, l->heads, giga_att_head, &aj);
            linear_add(st, &l->ao, s->o, NULL, T, s->y, h);
            /* convolution module: histories of its input for the mean and for the depthwise tail */
            float *ct = s->ct, *mh = s->kh, *jc = s->vh;
            linear(st, &l->ci, h, T, ct);
            for (int t = Tv; t < T; t++) memset(ct + (size_t)t * 2 * d, 0, sizeof(float) * d);
            memcpy(mh, c->m, sizeof(float) * (size_t)np * d);
            memcpy(jc, c->c, sizeof(float) * (size_t)R * d);
            for (int t = 0; t < T; t++) {
                memcpy(mh + (size_t)(np + t) * d, ct + (size_t)t * 2 * d, sizeof(float) * d);
                memcpy(jc + (size_t)(R + t) * d, ct + (size_t)t * 2 * d, sizeof(float) * d);
            }
            memcpy(c->m, mh + (size_t)(nk - keep) * d, sizeof(float) * (size_t)keep * d);
            memcpy(c->c, jc + (size_t)T * d, sizeof(float) * (size_t)R * d);
            tstt_parallel_for(pool, T, 1, 2, giga_live_conv, &lj);
            linear_add(st, &l->co, s->y, NULL, T, s->o, h);
            giga_ffn(g, st, &l->f2i, &l->f2o, h, T, s->hid, s->y);
            giga_out_rows(&r, 0, T);
            c->n = keep;
        }
        if (tstt_gemm_ex(&st->ctx, &sk->projT, NULL, by, NULL, T, s->hid, x)) st->err = 1;
    }
    if (st->err) return -1;
    giga_fuse(g, st, x, len3, cond, s->lh, s->enc);
    const giga_head_t *hp = &g->head[st->giga_raw ? 0 : 1];
    linear(st, &hp->enc, x, len3, s->ep);
    /* Only the 320 ms preview uses onset bias. Keep the wide fallback
     * independent so it can recover words when full context returns blanks. */
    const enum giga_pass pass = s->chunk * 40 == 320 ? GIGA_PREVIEW : GIGA_STREAM;
    /* Share the encoder, keep the original predictor intact. Let the
     * second predictor fill gaps after 960 ms without a primary emission.
     * Once selected, keep it until the primary starts another word. */
    const size_t start = *pos;
    *pos = giga_decode(g, st, hp, s->ep, len3, s->dec, output, start, s->any, pass, s->frames, NULL, &s->alternate, NULL);
    if (*pos != start) s->primary_quiet = 0;
    else if (s->primary_quiet <= 24) s->primary_quiet += len3;
    giga_activity(s, pcm, count);
    /* Below -50 dBFS for a second, only the original path may speak. */
    const int use = s->quiet_rows < 100 && (s->alternate || s->primary_quiet > 24);
    const size_t next = giga_decode(g, st, hp, s->ep, len3, s->shadow, use ? output : (tstt_output){0},
                                    start, s->any, pass, s->frames, &s->blank_run, use ? &s->alternate : NULL, NULL);
    if (use) *pos = next;
    s->frames += (uint64_t)len3;
    return st->err ? -1 : 0;
}

static int giga_stream_decode(tstt_stream *s, const float *pcm, int n, int final, tstt_output output) {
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

int tstt_stream_decode(tstt_stream *s, const float *pcm, int n, int final, tstt_output output) {
    void *mark = tstt_caller_begin();
    const int len = giga_stream_decode(s, pcm, n, final, output);
    tstt_caller_end(mark);
    return len;
}
#endif /* TSTT_GIGAAM */

/* ------------------------------------------------------------------ packed weights in a file
 * The matrix unit of Apple chips needs the int8 weights in panels, and packing them takes over half of the time of a
 * live chunk. The panels have the size of the weights, so a copy in memory would double the model. A second file holds
 * them at the offsets of the model file. It is mapped like the model: its pages are clean, and the pages of the model
 * that it stands for are not read. */
#define GIGA_MATS (9 * GIGA_MAX_LAYERS + 6)
typedef struct { char magic[8], kind[8]; uint64_t size, id; } giga_panels_t;

/* The matrices to keep packed. 0 when this CPU gains nothing: the panels of the others are larger or cheap to pack. */
static int giga_mats(const tstt_model *m, mat_t **out) {
    giga_model_t *g = m->giga;
    if (!g || !m->mapped || !m->p || strcmp(m->p->name, "sme2") != 0) return 0;
    int n = 0;
    for (int s = 0; s < 3; s++) { out[n++] = &g->s[s].proj; out[n++] = &g->s[s].projT; }
    for (int i = 0; i < g->nl; i++) {
        giga_layer_t *l = &g->l[i];
        lin_t *w[9] = {&l->f1i, &l->f1o, &l->f2i, &l->f2o, &l->qk, &l->vg, &l->ao, &l->ci, &l->co};
        for (int j = 0; j < 9; j++) out[n++] = &w[j]->w;
    }
    int kept = 0;
    for (int i = 0; i < n; i++) {
        const uintptr_t q = (uintptr_t)out[i]->q, base = (uintptr_t)m->base;
        if (tstt_panels_fit(out[i]) && q >= base + sizeof(giga_panels_t) && q < base + m->size && m->p->w_bytes(out[i]->K) == 16 * (size_t)out[i]->K)
            out[kept++] = out[i];
    }
    return kept;
}

/* Names the model by its tensors and by the scales of the packed ones, which change with the weights. */
static giga_panels_t giga_panels_head(const tstt_model *m, mat_t *const *w, int n) {
    giga_panels_t h = {.magic = "TSTTPAN1", .size = m->size, .id = 14695981039346656037ull};
    memcpy(h.kind, m->p->name, strlen(m->p->name) + 1);
#define MIX(ptr, bytes) for (size_t b_ = 0; b_ < (bytes); b_++) h.id = (h.id ^ ((const uint8_t *)(ptr))[b_]) * 1099511628211ull
    MIX(m->dir, sizeof(tdir_t) * (size_t)m->n_tensors);
    for (int i = 0; i < n; i++) {
        const uint64_t at = (uint64_t)((const uint8_t *)w[i]->q - m->base);
        MIX(&at, sizeof at);
        MIX(w[i]->s, sizeof(float) * (size_t)w[i]->N);
    }
#undef MIX
    return h;
}

static int panels_hold(const tstt_model *m, uint64_t offset) {
    mat_t *w[GIGA_MATS];
    for (int i = giga_mats(m, w); i-- > 0;)
        if ((const uint8_t *)w[i]->q == m->base + offset) return 1;
    return 0;
}

int tstt_panels_state(const tstt_model *m) {
    mat_t *w[GIGA_MATS];
    if (!m || !giga_mats(m, w)) return 0;
    return m->panels ? 2 : 1;
}

int tstt_panels_use(tstt_model *m, const char *path) {
#ifdef TSTT_HAVE_MMAP
    mat_t *w[GIGA_MATS];
    const int n = m ? giga_mats(m, w) : 0;
    if (!n || m->panels) return -1;
    const int fd = open(path, O_RDONLY | O_CLOEXEC);
    if (fd < 0) return -1;
    struct stat st;
    /* The head below reads the scales of every matrix: ask for all of them at once. */
    for (int i = 0; i < n; i++) read_ahead(m->fd, (uint64_t)((const uint8_t *)w[i]->s - m->base), sizeof(float) * (size_t)w[i]->N);
    giga_panels_t got, want = giga_panels_head(m, w, n);
    if (fstat(fd, &st) != 0 || (uint64_t)st.st_size != m->size || pread(fd, &got, sizeof got, 0) != (ssize_t)sizeof got ||
        memcmp(&got, &want, sizeof got) != 0) {
        close(fd);
        return -1;
    }
    void *p = mmap(NULL, m->size, PROT_READ, MAP_PRIVATE, fd, 0);
    if (p == MAP_FAILED) { close(fd); return -1; }
    m->panels = (const uint8_t *)p;
    m->panels_fd = fd;
    for (int i = 0; i < n; i++) w[i]->p = (const int8_t *)m->panels + ((const uint8_t *)w[i]->q - m->base);
    return 0;
#else
    (void)m; (void)path;
    return -1;
#endif
}

#ifdef TSTT_HAVE_MMAP
static int giga_pwrite(int fd, const void *data, size_t n, uint64_t at) {
    for (const uint8_t *p = (const uint8_t *)data; n;) {
        const ssize_t r = pwrite(fd, p, n, (off_t)at);
        if (r <= 0) return -1;
        p += r; n -= (size_t)r; at += (uint64_t)r;
    }
    return 0;
}
static int giga_panels_fill(const tstt_model *m, mat_t *const *w, int n, int fd) {
    enum { ROWS = 256 };
    int8_t *buf = (int8_t *)malloc((size_t)ROWS * TSTT_PANEL_MAX_K);
    if (!buf) return -1;
    int bad = ftruncate(fd, 0) != 0 || ftruncate(fd, (off_t)m->size) != 0;
    for (int i = 0; i < n && !bad; i++)
        for (int r = 0; r < w[i]->N && !bad; r += ROWS) {
            const int rows = w[i]->N - r < ROWS ? w[i]->N - r : ROWS;
            const int8_t *q = w[i]->q + (size_t)r * w[i]->K;
            m->p->pack_w(q, rows / 16, w[i]->K, buf);
            bad = giga_pwrite(fd, buf, (size_t)rows * w[i]->K, (uint64_t)((const uint8_t *)q - m->base));
        }
    free(buf);
    /* The head goes last: a file without it is never used. */
    const giga_panels_t h = giga_panels_head(m, w, n);
    return bad || fsync(fd) != 0 || giga_pwrite(fd, &h, sizeof h, 0) || fsync(fd) != 0 ? -1 : 0;
}
#endif

int tstt_panels_write(const tstt_model *m, const char *part, const char *path) {
#ifdef TSTT_HAVE_MMAP
    mat_t *w[GIGA_MATS];
    const int n = m ? giga_mats(m, w) : 0;
    if (!n) return -1;
    const int fd = open(part, O_RDWR | O_CREAT | O_CLOEXEC, 0600);
    if (fd < 0) return -1;
    /* One writer at a time. Another one may have renamed this file before the lock came. */
    struct stat held, named;
    if (flock(fd, LOCK_EX | LOCK_NB) != 0 || fstat(fd, &held) != 0 || stat(part, &named) != 0 || held.st_ino != named.st_ino) {
        close(fd);
        return -1;
    }
    struct statvfs disk;
    const int room = fstatvfs(fd, &disk) == 0 && (uint64_t)disk.f_bavail * disk.f_frsize / 4 > m->size;
    const int ok = room && giga_panels_fill(m, w, n, fd) == 0 && rename(part, path) == 0;
    if (!ok) unlink(part);
    close(fd);
    return ok ? 0 : -1;
#else
    (void)m; (void)part; (void)path;
    return -1;
#endif
}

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
