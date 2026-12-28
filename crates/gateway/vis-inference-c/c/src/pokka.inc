/* Pokka text-to-speech (TSTT version 5): a prefix LM writes 32-value audio latents, a flow net refines each one and a
 * causal Vocos turns them into 24 kHz audio. Included by model.c. The caller makes the token ids. */
enum { PK_D = 1024, PK_L = 28, PK_H = 16, PK_KV = 4, PK_HD = 64, PK_FF = 3072, PK_F = 768, PK_FB = 6, PK_Z = 32,
       PK_VOCAB = 12161, PK_V = 640, PK_VB = 10, PK_VM = 1920, PK_IN = 2 * PK_D + 2 * PK_KV * PK_HD,
       PK_HOP = 240, PK_FFT = 960, PK_BINS = 481, PK_UP = 8, PK_CHUNK = 4, PK_MAX_TOKENS = 4096, PK_MAX_STEPS = 4096, PK_AFTER_EOS = 2, PK_MIN_STEPS = 6 };
static const float PK_EOS = -4.f, PK_STD = 0.5f; /* std: the root of the temperature 0.25 */
static const uint32_t PK_HP[13] = {PK_D, PK_L, PK_H, PK_KV, PK_FF, PK_F, PK_FB, PK_Z, PK_VOCAB, PK_V, PK_VB, PK_VM, 24000};
static const int PK_RIGHT[PK_VB] = {1, 1, 1, 1, 1, 1, 0, 0, 0, 0};

struct pokka_model {
    const uint16_t *embed;
    const float *bos_voice, *bos, *mean, *std, *out_norm, *eos_w, *eos_b, *t;
    mat_t speaker, input, pre;
    lin_t fin, fout, cond, mod, up, head;
    const float *pre_b;
    ln_t pre_ln, up_ln, fin_ln;
    struct { lin_t in, out, ff1, ff2; const float *n1, *n1p, *n2, *n2p, *qn, *kn, *lam; } l[PK_L];
    struct { lin_t a, b; ln_t ln; } f[PK_FB];
    struct { lin_t a, b; ln_t ln; const float *gamma, *w, *bias; } v[PK_VB];
};

static int pokka_load(tstt_model *m, const uint32_t *hp) {
    if (memcmp(hp, PK_HP, sizeof PK_HP)) { fail(m, "pokka: unsupported shape"); return -1; }
    struct pokka_model *p = (struct pokka_model *)own(m, sizeof *p);
    if (!p) return -1;
    memset(p, 0, sizeof *p);
    m->pokka = p;
    const tdir_t *e = find(m, "embed");
    if (!e || e->dtype != DT_F16 || e->ndim != 2 || e->shape[0] != PK_VOCAB || e->shape[1] != PK_D) { fail(m, "pokka: bad embed"); return -1; }
    p->embed = (const uint16_t *)(m->base + e->offset);
    p->bos_voice = F32(m, "bos_voice", PK_D, 0); p->bos = F32(m, "bos", PK_Z, 0);
    p->mean = F32(m, "mean", PK_Z, 0); p->std = F32(m, "std", PK_Z, 0);
    p->out_norm = F32(m, "out_norm", PK_D, 0); p->eos_w = F32(m, "eos.w", PK_D, 0); p->eos_b = F32(m, "eos.b", 1, 0);
    p->speaker = MAT(m, "speaker.w", PK_D, PK_Z); p->input = MAT(m, "input.w", PK_D, PK_Z);
    char n[48];
#define PK_NAME(...) (snprintf(n, sizeof n, __VA_ARGS__), n)
    for (int i = 0; i < PK_L; i++) {
        p->l[i].in = LIN(m, PK_NAME("l%d.in", i), PK_IN, PK_D); p->l[i].out = LIN(m, PK_NAME("l%d.out", i), PK_D, PK_D);
        p->l[i].ff1 = LIN(m, PK_NAME("l%d.ff1", i), 2 * PK_FF, PK_D); p->l[i].ff2 = LIN(m, PK_NAME("l%d.ff2", i), PK_D, PK_FF);
        p->l[i].n1 = F32(m, PK_NAME("l%d.n1", i), PK_D, 0); p->l[i].n1p = F32(m, PK_NAME("l%d.n1p", i), PK_D, 0);
        p->l[i].n2 = F32(m, PK_NAME("l%d.n2", i), PK_D, 0); p->l[i].n2p = F32(m, PK_NAME("l%d.n2p", i), PK_D, 0);
        p->l[i].qn = F32(m, PK_NAME("l%d.qn", i), PK_HD, 0); p->l[i].kn = F32(m, PK_NAME("l%d.kn", i), PK_HD, 0);
        p->l[i].lam = F32(m, PK_NAME("l%d.lam", i), PK_KV, 0);
    }
    p->fin = LIN(m, "f.in", PK_F, PK_Z); p->fout = LIN(m, "f.out", PK_Z, PK_F); p->t = F32(m, "f.t", PK_F, 0);
    p->cond = LIN(m, "f.cond", PK_F, PK_D); p->mod = LIN(m, "f.mod", (3 * PK_FB + 2) * PK_F, PK_F);
    for (int i = 0; i < PK_FB; i++) {
        p->f[i].a = LIN(m, PK_NAME("f%d.a", i), PK_F, PK_F); p->f[i].b = LIN(m, PK_NAME("f%d.b", i), PK_F, PK_F);
        p->f[i].ln = LN(m, PK_NAME("f%d.ln", i), PK_F, 1);
    }
    p->pre = MAT(m, "v.pre.w", PK_V, 3 * PK_Z); p->pre_b = F32(m, "v.pre.b", PK_V, 0);
    p->pre_ln = LN(m, "v.pre.ln", PK_V, 1); p->up_ln = LN(m, "v.up.ln", PK_V, 1); p->fin_ln = LN(m, "v.fin.ln", PK_V, 1);
    p->up = LIN(m, "v.up", PK_UP * PK_V, PK_V); p->head = LIN(m, "v.head", 2 * PK_BINS, PK_V);
    for (int i = 0; i < PK_VB; i++) {
        p->v[i].a = LIN(m, PK_NAME("v%d.a", i), PK_VM, PK_V); p->v[i].b = LIN(m, PK_NAME("v%d.b", i), PK_V, PK_VM);
        p->v[i].ln = LN(m, PK_NAME("v%d.ln", i), PK_V, 1); p->v[i].gamma = F32(m, PK_NAME("v%d.gamma", i), PK_V, 0);
        p->v[i].w = F32(m, PK_NAME("v%d.dw.w", i), 7 * PK_V, 0); p->v[i].bias = F32(m, PK_NAME("v%d.dw.b", i), PK_V, 0);
    }
#undef PK_NAME
    return m->err ? -1 : 0;
}

/* Sums in 16 lanes, so that the compiler can use vectors without a change of the result between builds. */
static float pk_dot(const float *a, const float *b, int n) {
    float s[16] = {0}, r = 0;
    int i = 0;
    for (; i + 16 <= n; i += 16) for (int j = 0; j < 16; j++) s[j] = TSTT_FMAF(a[i + j], b[i + j], s[j]);
    for (; i < n; i++) r += a[i] * b[i];
    for (int j = 0; j < 16; j++) r += s[j];
    return r;
}
static void pk_rms(const float *x, const float *g, int n, float *o) {
    const float s = 1.f / sqrtf(pk_dot(x, x, n) / (float)n + 1e-6f);
    for (int i = 0; i < n; i++) o[i] = x[i] * s * g[i];
}
static void pk_ln(const float *x, const ln_t *ln, int n, float *o) {
    float s[16] = {0}, mean = 0;
    for (int i = 0; i < n; i += 16) for (int j = 0; j < 16; j++) s[j] += x[i + j]; /* n is a multiple of 16 */
    for (int j = 0; j < 16; j++) mean += s[j];
    mean /= (float)n;
    for (int i = 0; i < n; i++) o[i] = x[i] - mean;
    const float r = 1.f / sqrtf(pk_dot(o, o, n) / (float)n + 1e-6f);
    if (ln) for (int i = 0; i < n; i++) o[i] = o[i] * r * ln->g[i] + ln->b[i];
    else for (int i = 0; i < n; i++) o[i] *= r;
}
static void pk_rope(float *x, const float *cs) {
    for (int i = 0; i < PK_HD / 2; i++) {
        const float c = cs[2 * i], s = cs[2 * i + 1], a = x[2 * i], b = x[2 * i + 1];
        x[2 * i] = a * c - b * s;
        x[2 * i + 1] = a * s + b * c;
    }
}
static void pk_gelu(float *x, size_t n) {
    for (size_t i = 0; i < n; i++) {
        const float v = x[i] * 0.70710678f, a = fabsf(v), t = 1.f / (1.f + 0.3275911f * a);
        const float y = 1.f - ((((1.061405429f * t - 1.453152027f) * t + 1.421413741f) * t - 0.284496736f) * t + 0.254829592f) * t * tstt_fexp(-a * a);
        x[i] = 0.5f * x[i] * (1.f + (v < 0 ? -y : y));
    }
}

/* Threefry2x32-20 and the inverse error function: the noise of the reference for the same seed. */
static void pk_fry(const uint32_t k[2], uint32_t x, uint32_t y, uint32_t o[2]) {
    static const int R[8] = {13, 15, 26, 6, 17, 29, 16, 24};
    const uint32_t ks[3] = {k[0], k[1], k[0] ^ k[1] ^ 0x1bd11bdau};
    x += k[0]; y += k[1];
    for (int i = 0; i < 20; i++) {
        x += y; y = (y << R[i % 8] | y >> (32 - R[i % 8])) ^ x;
        if (i % 4 == 3) { const uint32_t s = (uint32_t)i / 4 + 1; x += ks[s % 3]; y += ks[(s + 1) % 3] + s; }
    }
    o[0] = x; o[1] = y;
}
static float pk_normal(uint32_t bits) {
    static const float A[9] = {2.8102264e-8f, 3.4327394e-7f, -3.5233877e-6f, -4.3915065e-6f, 0.00021858087f, -0.001253725f, -0.0041776816f, 0.24664073f, 1.5014094f};
    static const float B[9] = {-0.00020021426f, 0.00010095056f, 0.0013493432f, -0.0036734284f, 0.0057395087f, -0.0076224613f, 0.009438871f, 1.001674f, 2.8329768f};
    const float edge = 0.99999994f;
    float x = (float)bits * (2.f / 4294967296.f) - edge;
    if (x > edge) x = edge;
    const float w = -logf((1.f - x) * (1.f + x)), t = w < 5.f ? w - 2.5f : sqrtf(w) - 3.f, *c = w < 5.f ? A : B;
    float p = 0;
    for (int i = 0; i < 9; i++) p = TSTT_FMAF(p, t, c[i]);
    return 1.41421356f * (p * x);
}
static void pk_noise(uint32_t key[2], float *z, float std) {
    uint32_t a[2], b[2], o[2];
    pk_fry(key, 0, 2, a); pk_fry(key, 1, 3, b);
    key[0] = a[0]; key[1] = b[0];
    const uint32_t k[2] = {a[1], b[1]};
    for (uint32_t i = 0; i < PK_Z / 2; i++) {
        pk_fry(k, i, i + PK_Z / 2, o);
        z[i] = pk_normal(o[0]) * std; z[i + PK_Z / 2] = pk_normal(o[1]) * std;
    }
}

typedef struct { float *x; int len; } pk_hist; /* left context and frames that wait for their right context */
struct tstt_voice {
    const tstt_model *m;
    tstt_ctx c;
    int cap, len, step, eos, max_steps, dropped, fill, done, tmax;
    float *k, *v, *work, *cs, *zero;
    float prev[PK_Z], lat[PK_CHUNK * PK_Z];
    uint32_t key[2];
    pk_hist pre, blk[PK_VB];
    float ola[3 * PK_FFT], tw[2 * PK_FFT], win[PK_FFT];
};

typedef struct { struct tstt_voice *s; const float *q; float *o; const float *kc, *vc; int T, n; } pk_att;
/* One head. Many rows of a prefix share products with the f32 kernel. */
static void pk_head(void *arg, int h, int thread) {
    const pk_att *a = (const pk_att *)arg;
    struct tstt_voice *s = a->s;
    const int n = a->n, w = (n + 3) & ~3;
    const float *kc = a->kc + (size_t)(h / (PK_H / PK_KV)) * s->cap * PK_HD, *vc = a->vc + (size_t)(h / (PK_H / PK_KV)) * s->cap * PK_HD;
    float *score = s->work + (size_t)thread * (s->cap + 4);
    mat_t K;
    memset(&K, 0, sizeof K);
    K.N = n; K.K = K.G = PK_HD; K.f = kc;
    for (int t = 0; t < a->T; t++) {
        float *o = a->o + (size_t)t * PK_D + h * PK_HD, top = -1e30f, sum = 0;
        s->m->k->gemm_f32(&K, s->zero, a->q + (size_t)t * PK_IN + h * PK_HD, 1, score, 0, n);
        for (int i = 0; i < n; i++) top = score[i] > top ? score[i] : top;
        for (int i = n; i < w; i++) score[i] = -1e30f;
        for (int i = 0; i < w; i++) score[i] = tstt_fexp((score[i] - top) * 0.125f);
        for (int i = 0; i < n; i++) sum += score[i];
        float acc[PK_HD] = {0};
        for (int i = 0; i < n; i++) for (int j = 0; j < PK_HD; j++) acc[j] = TSTT_FMAF(score[i], vc[(size_t)i * PK_HD + j], acc[j]);
        for (int j = 0; j < PK_HD; j++) o[j] = acc[j] / sum;
    }
}

/* Add T rows to the cache. Each row sees all rows: the prefix is not causal. */
static int pk_layers(struct tstt_voice *s, float *x, int T) {
    const struct pokka_model *p = s->m->pokka;
    const size_t n = (size_t)T;
    float *buf = (float *)malloc(sizeof(float) * n * (2 * PK_D + PK_IN + 2 * PK_FF + PK_KV * PK_HD));
    if (!buf || s->len + T > s->cap) { free(buf); return -1; }
    float *y = buf, *att = y + n * PK_D, *in = att + n * PK_D, *ff = in + n * PK_IN, *v0 = ff + n * 2 * PK_FF;
    for (int i = 0; i < PK_L; i++) {
        float *kc = s->k + (size_t)i * PK_KV * s->cap * PK_HD, *vc = s->v + (size_t)i * PK_KV * s->cap * PK_HD;
        for (int t = 0; t < T; t++) pk_rms(x + (size_t)t * PK_D, p->l[i].n1, PK_D, y + (size_t)t * PK_D);
        if (tstt_gemm(&s->c, &p->l[i].in.w, p->l[i].in.b, y, T, in)) goto bad;
        for (int t = 0; t < T; t++) {
            float *q = in + (size_t)t * PK_IN, *k = q + 2 * PK_D, *v = k + PK_KV * PK_HD, *f = v0 + (size_t)t * PK_KV * PK_HD;
            const float *cs = s->cs + (size_t)(s->len + t) * PK_HD;
            if (!i) memcpy(f, v, sizeof(float) * PK_KV * PK_HD);
            for (int h = 0; h < PK_H; h++) { pk_rms(q + h * PK_HD, p->l[i].qn, PK_HD, q + h * PK_HD); pk_rope(q + h * PK_HD, cs); }
            for (int h = 0; h < PK_KV; h++) {
                float *kd = kc + ((size_t)h * s->cap + s->len + t) * PK_HD, *vd = vc + ((size_t)h * s->cap + s->len + t) * PK_HD;
                const float g = p->l[i].lam[h];
                pk_rms(k + h * PK_HD, p->l[i].kn, PK_HD, kd); pk_rope(kd, cs);
                for (int j = 0; j < PK_HD; j++) vd[j] = (1.f - g) * v[h * PK_HD + j] + g * f[h * PK_HD + j];
            }
        }
        if (T > 1 && i == PK_L - 1) break; /* a prefix gives only its keys and values */
        pk_att a = {s, in, att, kc, vc, T, s->len + T};
        if (T > 1 || a.n >= 64) tstt_pool_run(s->c.pool, PK_H, pk_head, &a);
        else for (int h = 0; h < PK_H; h++) pk_head(&a, h, 0);
        for (int t = 0; t < T; t++) {
            float *o = att + (size_t)t * PK_D; const float *g = in + (size_t)t * PK_IN + PK_D;
            for (int j = 0; j < PK_D; j++) o[j] *= 1.f / (1.f + tstt_fexp(-g[j]));
        }
        if (tstt_gemm(&s->c, &p->l[i].out.w, p->l[i].out.b, att, T, y)) goto bad;
        for (int t = 0; t < T; t++) {
            float *o = y + (size_t)t * PK_D, *r = x + (size_t)t * PK_D;
            pk_rms(o, p->l[i].n1p, PK_D, o);
            for (int j = 0; j < PK_D; j++) r[j] += o[j];
            pk_rms(r, p->l[i].n2, PK_D, o);
        }
        if (tstt_gemm(&s->c, &p->l[i].ff1.w, p->l[i].ff1.b, y, T, ff)) goto bad;
        for (int t = 0; t < T; t++) { /* pack the gated rows: row t only reads what is at or after its place */
            const float *a1 = ff + (size_t)t * 2 * PK_FF, *b1 = a1 + PK_FF; float *o = ff + (size_t)t * PK_FF;
            for (int j = 0; j < PK_FF; j++) o[j] = a1[j] / (1.f + tstt_fexp(-a1[j])) * b1[j];
        }
        if (tstt_gemm(&s->c, &p->l[i].ff2.w, p->l[i].ff2.b, ff, T, y)) goto bad;
        for (int t = 0; t < T; t++) {
            float *o = y + (size_t)t * PK_D, *r = x + (size_t)t * PK_D;
            pk_rms(o, p->l[i].n2p, PK_D, o);
            for (int j = 0; j < PK_D; j++) r[j] += o[j];
        }
    }
    s->len += T;
    free(buf);
    return 0;
bad:
    free(buf);
    return -1;
}

static int pk_flow(struct tstt_voice *s, const float *z, const float *noise, float *out) {
    const struct pokka_model *p = s->m->pokka;
    float h[PK_F], y[PK_F], u[PK_F], mod[(3 * PK_FB + 2) * PK_F];
    int e = tstt_gemm(&s->c, &p->fin.w, p->fin.b, noise, 1, h) | tstt_gemm(&s->c, &p->cond.w, p->cond.b, z, 1, y);
    for (int j = 0; j < PK_F; j++) y[j] += p->t[j];
    s->m->k->silu(y, PK_F);
    e |= tstt_gemm(&s->c, &p->mod.w, p->mod.b, y, 1, mod);
    for (int i = 0; i <= PK_FB; i++) {
        const float *shift = mod + 3 * i * PK_F, *scale = shift + PK_F, *gate = scale + PK_F;
        pk_ln(h, i < PK_FB ? &p->f[i].ln : NULL, PK_F, u);
        for (int j = 0; j < PK_F; j++) u[j] = u[j] * (1.f + scale[j]) + shift[j];
        if (i == PK_FB) break;
        e |= tstt_gemm(&s->c, &p->f[i].a.w, p->f[i].a.b, u, 1, y);
        s->m->k->silu(y, PK_F);
        e |= tstt_gemm(&s->c, &p->f[i].b.w, p->f[i].b.b, y, 1, u);
        for (int j = 0; j < PK_F; j++) h[j] += gate[j] * u[j];
    }
    e |= tstt_gemm(&s->c, &p->fout.w, p->fout.b, u, 1, out);
    for (int j = 0; j < PK_Z; j++) out[j] += noise[j];
    return e;
}

/* Complex inverse FFT of n = 2^a 3^b 5^c points; tw holds e^(2 pi i k / PK_FFT). */
static void pk_ifft(const float *x, int stride, float *o, int n, const float *tw) {
    if (n == 1) { o[0] = x[0]; o[1] = x[1]; return; }
    const int r = n % 2 == 0 ? 2 : n % 3 == 0 ? 3 : 5, q = n / r, unit = PK_FFT / n;
    for (int i = 0; i < r; i++) pk_ifft(x + 2 * i * stride, stride * r, o + 2 * i * q, q, tw);
    for (int k = 0; k < q; k++) {
        float a[10], b[10] = {0};
        for (int i = 0; i < r; i++) a[2 * i] = o[2 * (i * q + k)], a[2 * i + 1] = o[2 * (i * q + k) + 1];
        for (int j = 0; j < r; j++)
            for (int i = 0; i < r; i++) {
                const int w = i * (k + j * q) % n * unit;
                b[2 * j] += a[2 * i] * tw[2 * w] - a[2 * i + 1] * tw[2 * w + 1];
                b[2 * j + 1] += a[2 * i] * tw[2 * w + 1] + a[2 * i + 1] * tw[2 * w];
            }
        for (int j = 0; j < r; j++) o[2 * (j * q + k)] = b[2 * j], o[2 * (j * q + k) + 1] = b[2 * j + 1];
    }
}
typedef struct { struct tstt_voice *s; const float *spec; float *fr; } pk_istft;
static void pk_frame(void *arg, int t, int thread) {
    (void)thread;
    const pk_istft *a = (const pk_istft *)arg;
    const float *g = a->spec + (size_t)t * 2 * PK_BINS, *ph = g + PK_BINS, *tw = a->s->tw;
    float X[2 * PK_BINS], Z[PK_FFT], *o = a->fr + (size_t)t * PK_FFT;
    for (int k = 0; k < PK_BINS; k++) {
        const float e = tstt_fexp(g[k] < -12.f ? -12.f : g[k] > 6.f ? 6.f : g[k]);
        X[2 * k] = e * cosf(ph[k]);
        X[2 * k + 1] = k == 0 || k == PK_BINS - 1 ? 0.f : e * sinf(ph[k]);
    }
    for (int k = 0; k < PK_FFT / 2; k++) {
        const float *c = X + 2 * (PK_FFT / 2 - k), dr = X[2 * k] - c[0], di = X[2 * k + 1] + c[1];
        const float wr = dr * tw[2 * k] - di * tw[2 * k + 1], wi = dr * tw[2 * k + 1] + di * tw[2 * k];
        Z[2 * k] = X[2 * k] + c[0] - wi;
        Z[2 * k + 1] = X[2 * k + 1] - c[1] + wr;
    }
    pk_ifft(Z, 1, o, PK_FFT / 2, tw);
    for (int i = 0; i < PK_FFT; i++) o[i] *= a->s->win[i];
}

/* Put t rows after the history h of a convolution over `width` rows. Returns the rows it can write now. */
static int pk_push(pk_hist *h, const float *x, int t, int c, int width, int zeros) {
    if (t) memcpy(h->x + (size_t)h->len * c, x, sizeof(float) * (size_t)t * c);
    memset(h->x + (size_t)(h->len + t) * c, 0, sizeof(float) * (size_t)zeros * c);
    h->len += t + zeros;
    return h->len >= width ? h->len - width + 1 : 0;
}
static void pk_pop(pk_hist *h, int n, int c) {
    h->len -= n;
    memmove(h->x, h->x + (size_t)n * c, sizeof(float) * (size_t)h->len * c);
}

typedef struct { const struct tstt_voice *s; const float *x; float *o; int i; } pk_dw;
static void pk_dw_rows(void *arg, int t0, int t1) {
    const pk_dw *a = (const pk_dw *)arg;
    const struct pokka_model *p = a->s->m->pokka;
    const float *w = p->v[a->i].w;
    for (int t = t0; t < t1; t++) {
        const float *x = a->x + (size_t)t * PK_V;
        float u[PK_V];
        for (int c = 0; c < PK_V; c++) {
            float r = p->v[a->i].bias[c];
            for (int k = 0; k < 7; k++) r = TSTT_FMAF(x[k * PK_V + c], w[k * PK_V + c], r);
            u[c] = r;
        }
        pk_ln(u, &p->v[a->i].ln, PK_V, a->o + (size_t)t * PK_V);
    }
}

/* Latents to audio. last: also what waits for its right context. Returns samples, or -1. */
static int pk_vocos(struct tstt_voice *s, const float *lat, int n, int last, float *pcm) {
    const struct pokka_model *p = s->m->pokka;
    const int cap = (PK_CHUNK + 2) * PK_UP + 8;
    float *a = (float *)malloc(sizeof(float) * (size_t)cap * (2 * PK_V + PK_VM + 2 * PK_BINS + PK_FFT) + sizeof(float) * 3 * PK_FFT);
    if (!a) return -1;
    float *b = a + (size_t)cap * PK_V, *mid = b + (size_t)cap * PK_V, *spec = mid + (size_t)cap * PK_VM, *fr = spec + (size_t)cap * 2 * PK_BINS;
    int e = 0, t = pk_push(&s->pre, lat, n, PK_Z, 3, last);
    for (int i = 0; i < t; i++) {
        e |= tstt_gemm(&s->c, &p->pre, p->pre_b, s->pre.x + (size_t)i * PK_Z, 1, b);
        pk_ln(b, &p->pre_ln, PK_V, a + (size_t)i * PK_V);
    }
    pk_pop(&s->pre, t, PK_Z);
    if (t) e |= tstt_gemm(&s->c, &p->up.w, p->up.b, a, t, mid);
    t *= PK_UP;
    for (int i = 0; i < t; i++) pk_ln(mid + (size_t)i * PK_V, &p->up_ln, PK_V, a + (size_t)i * PK_V);
    for (int i = 0; i < PK_VB && !e; i++) {
        const int right = PK_RIGHT[i], left = 6 - right;
        t = pk_push(&s->blk[i], a, t, PK_V, 7, last ? right : 0);
        if (!t) continue;
        pk_dw d = {s, s->blk[i].x, b, i};
        tstt_parallel_for(s->c.pool, t, 1, 4, pk_dw_rows, &d);
        e |= tstt_gemm_post(&s->c, &p->v[i].a.w, p->v[i].a.b, b, t, mid, pk_gelu);
        e |= tstt_gemm(&s->c, &p->v[i].b.w, p->v[i].b.b, mid, t, b);
        const float *res = s->blk[i].x + (size_t)left * PK_V, *g = p->v[i].gamma;
        for (int r = 0; r < t; r++) for (int c = 0; c < PK_V; c++) a[(size_t)r * PK_V + c] = res[(size_t)r * PK_V + c] + g[c] * b[(size_t)r * PK_V + c];
        pk_pop(&s->blk[i], t, PK_V);
    }
    for (int i = 0; i < t; i++) pk_ln(a + (size_t)i * PK_V, &p->fin_ln, PK_V, b + (size_t)i * PK_V);
    if (t) e |= tstt_gemm(&s->c, &p->head.w, p->head.b, b, t, spec);
    memcpy(fr, s->ola, sizeof s->ola);
    pk_istft f = {s, spec, fr + 3 * PK_FFT};
    if (t) tstt_pool_run(s->c.pool, t, pk_frame, &f);
    if (last) { memset(fr + (size_t)(3 + t) * PK_FFT, 0, sizeof(float) * 2 * PK_FFT); t += 2; }
    int out = 0;
    for (int i = 0; i < t; i++) {
        if (s->dropped < 2) { s->dropped++; continue; } /* the first two hops have no full overlap */
        for (int j = 0; j < PK_HOP; j++)
            pcm[out++] = fr[(size_t)(3 + i) * PK_FFT + j] + fr[(size_t)(2 + i) * PK_FFT + PK_HOP + j] + fr[(size_t)(1 + i) * PK_FFT + 2 * PK_HOP + j] + fr[(size_t)i * PK_FFT + 3 * PK_HOP + j];
    }
    memcpy(s->ola, fr + (size_t)t * PK_FFT, sizeof s->ola);
    free(a);
    return e ? -1 : out;
}

void tstt_voice_free(tstt_voice *s) {
    if (!s) return;
    tstt_pool_free(s->c.pool);
    tstt_qbuf_free(&s->c.qb); tstt_qbuf_free(&s->c.qa);
    free(s->k); free(s->v); free(s->work); free(s->cs); free(s->zero); free(s->pre.x);
    for (int i = 0; i < PK_VB; i++) free(s->blk[i].x);
    free(s);
}

tstt_voice *tstt_voice_new(const tstt_model *m, int threads) {
    if (!m || !m->pokka) return NULL;
    tstt_voice *s = (tstt_voice *)calloc(1, sizeof *s);
    if (!s) return NULL;
    s->m = m; s->c.k = m->k; s->c.p = m->p;
    s->tmax = threads < 1 ? 1 : threads;
    if (s->tmax > 1 && !(s->c.pool = tstt_pool_new(s->tmax))) goto bad;
    if (!(s->pre.x = (float *)malloc(sizeof(float) * (3 + 8) * PK_Z))) goto bad;
    for (int i = 0; i < PK_VB; i++)
        if (!(s->blk[i].x = (float *)malloc(sizeof(float) * (7 + (PK_CHUNK + 2) * PK_UP + 8 + 2) * PK_V))) goto bad;
    for (int i = 0; i < PK_FFT; i++) {
        const double a = 6.283185307179586 * i / PK_FFT;
        s->tw[2 * i] = (float)cos(a); s->tw[2 * i + 1] = (float)sin(a);
        s->win[i] = (float)((0.5 - 0.5 * cos(a)) / (1.5 * PK_FFT));
    }
    return s;
bad:
    tstt_voice_free(s);
    return NULL;
}

static int pk_reserve(tstt_voice *s, int cap) {
    if (cap <= s->cap) return 0;
    cap = (cap + 255) & ~255;
    free(s->k); free(s->v); free(s->work); free(s->cs); free(s->zero);
    s->cap = 0;
    const size_t kv = sizeof(float) * PK_L * PK_KV * PK_HD * (size_t)cap;
    s->k = (float *)malloc(kv); s->v = (float *)malloc(kv);
    s->work = (float *)malloc(sizeof(float) * (size_t)s->tmax * (cap + 4));
    s->cs = (float *)malloc(sizeof(float) * (size_t)cap * PK_HD);
    s->zero = (float *)calloc((size_t)cap + PK_D, sizeof(float));
    if (!s->k || !s->v || !s->work || !s->cs || !s->zero) return -1;
    for (int i = 0; i < PK_HD / 2; i++) {
        const double f = pow(10000.0, -2.0 * i / PK_HD);
        for (int t = 0; t < cap; t++) {
            s->cs[(size_t)t * PK_HD + 2 * i] = (float)cos(t * f);
            s->cs[(size_t)t * PK_HD + 2 * i + 1] = (float)sin(t * f);
        }
    }
    s->cap = cap;
    return 0;
}

int tstt_voice_begin(tstt_voice *s, const uint32_t *tokens, int n_tokens, const float *latents, int frames, uint64_t seed, int max_steps) {
    if (!s) return -1;
    s->done = 1;
    if (!tokens || !latents || n_tokens < 1 || n_tokens > PK_MAX_TOKENS || frames < 1 || frames > PK_MAX_TOKENS || max_steps < 1 || max_steps > PK_MAX_STEPS) return -1;
    for (int i = 0; i < n_tokens; i++) if (tokens[i] >= PK_VOCAB) return -1;
    const struct pokka_model *p = s->m->pokka;
    const int T = 1 + frames + n_tokens;
    float *x = (float *)malloc(sizeof(float) * (size_t)T * PK_D);
    if (!x || pk_reserve(s, T + max_steps)) { free(x); return -1; }
    memcpy(x, p->bos_voice, sizeof(float) * PK_D);
    int e = tstt_gemm(&s->c, &p->speaker, s->zero, latents, frames, x + PK_D);
    for (int i = 0; i < n_tokens; i++) {
        float *o = x + (size_t)(1 + frames + i) * PK_D;
        const uint16_t *w = p->embed + (size_t)tokens[i] * PK_D;
        for (int j = 0; j < PK_D; j++) o[j] = f16_to_f32(w[j]);
    }
    s->len = s->step = s->dropped = s->fill = 0;
    s->eos = -1; s->max_steps = max_steps;
    s->key[0] = (uint32_t)(seed >> 32); s->key[1] = (uint32_t)seed;
    memcpy(s->prev, p->bos, sizeof s->prev);
    memset(s->ola, 0, sizeof s->ola);
    s->pre.len = 1; memset(s->pre.x, 0, sizeof(float) * PK_Z);
    for (int i = 0; i < PK_VB; i++) { s->blk[i].len = 6 - PK_RIGHT[i]; memset(s->blk[i].x, 0, sizeof(float) * 6 * PK_V); }
    e |= pk_layers(s, x, T);
    free(x);
    s->done = e != 0;
    return e ? -1 : 0;
}

int tstt_voice_next(tstt_voice *s, float *pcm) {
    if (!s || !pcm) return -1;
    const struct pokka_model *p = s->m->pokka;
    while (!s->done) {
        const int last = s->step >= s->max_steps || (s->eos >= 0 && s->step >= s->eos + PK_AFTER_EOS);
        if (!last) {
            float x[PK_D], z[PK_D], noise[PK_Z];
            pk_noise(s->key, noise, PK_STD);
            int e = tstt_gemm(&s->c, &p->input, s->zero, s->prev, 1, x) | pk_layers(s, x, 1);
            pk_rms(x, p->out_norm, PK_D, z);
            const float eos = pk_dot(p->eos_w, z, PK_D) + p->eos_b[0];
            e |= pk_flow(s, z, noise, s->prev);
            if (e || s->c.err || !isfinite(eos)) { s->done = 1; return -1; }
            if (s->eos < 0 && s->step >= PK_MIN_STEPS && eos > PK_EOS) s->eos = s->step;
            for (int j = 0; j < PK_Z; j++) s->lat[s->fill * PK_Z + j] = s->prev[j] * p->std[j] + p->mean[j];
            s->fill++; s->step++;
            /* Small steps first: the first sound must come soon. */
            if (s->fill < (s->step <= 3 ? 3 : s->step <= 8 ? 1 : PK_CHUNK)) continue;
        }
        const int n = pk_vocos(s, s->lat, s->fill, last, pcm);
        s->fill = 0;
        if (last || n < 0) s->done = 1;
        if (n) return n;
    }
    return 0;
}
