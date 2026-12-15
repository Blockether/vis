/* Cohere Transcribe 2 (cohere_asr_v2) loader and inference engine, included by src/model.c under -DTSTT_COHERE.
 * Compiled out completely when TSTT_COHERE is not defined (0-byte impact on WASM / MCU / minimal builds).
 * Reuses tstt's GEMM, quantization, conv, activation, thread pool, and mmap/validation infrastructure. */
#ifdef TSTT_COHERE

#define COHERE_MAX_ENC_L 64
#define COHERE_MAX_DEC_L 32
#define COHERE_MAX_LANGS 64
#define COHERE_MAX_MARKS 64
#define COHERE_MAX_DK    256
#define COHERE_MAX_CLIP_S 35
#define COHERE_SUB_STRIP 16
#define COHERE_ATTN_QB   32
#define COHERE_NPROMPT   6

static inline size_t cohere_al64(size_t n) { return (n + 63) & ~(size_t)63; }

typedef struct {
    char code[4];
    uint32_t tok_id;
} cohere_lang_t;

typedef struct {
    const float *ffn_ln[2];
    lin_t ffn_gate[2], ffn_up[2], ffn_down[2];
    const float *att_ln, *att_qn, *att_kn;
    mat_t att_q, att_k, att_v;
    lin_t att_o;
    const float *conv_ln, *dw_w, *dw_b;
    lin_t pw1, pw2;
} cohere_enc_layer_t;

typedef struct {
    const float *s_ln, *s_qn, *s_kn;
    mat_t s_q, s_k, s_v, s_o;
    const float *x_ln, *x_qn, *x_kn;
    mat_t x_q, x_k, x_v, x_o; /* x_k, x_v have encoder_bridge fused offline: [d_dec, d_enc] */
    const float *m_ln;
    mat_t m_gate, m_up, m_down;
} cohere_dec_layer_t;

typedef struct cohere_model {
    int L_enc, d_enc, H_enc, dk_enc, dff_enc, ksz, C, n_mel, n_fft, hop, win;
    int L_dec, d_dec, H_dec, H_kv_dec, dk_dec, dff_dec, V, max_length;
    int eos_id, bos_id, pad_id, start_id, ctx_id, pnc_id, verb_id, clean_id, unklang_id;
    float rms_eps_enc, rms_eps_dec, rope_theta_enc, rope_theta_dec;
    int n_langs;
    cohere_lang_t langs[COHERE_MAX_LANGS];
    const uint16_t *tok_meta; /* [V]: 0=normal, 0xFFFF=special, 0x0100|b=byte fallback */
    int n_marks, marks[COHERE_MAX_MARKS]; /* punctuation tokens used by the decoder style guard */
    const float *e_final_ln, *d_final_ln;
    mat_t d_emb; /* tied [V, d_dec] for both token embedding lookup and LM head */
    cohere_enc_layer_t *enc;
    cohere_dec_layer_t *dec;
} cohere_model_t;

#ifdef TSTT_PROFILE
static double cprof[9];
static const char *cprof_name[9] = {"frontend", "subsample", "enc-ffn", "enc-attn", "enc-conv", "cross-kv", "dec-attn", "dec-mlp", "dec-lmhead"};
static void cprof_dump(void) {
    double s = 0;
    for (int i = 0; i < 9; i++) s += cprof[i];
    if (s <= 0) return;
    for (int i = 0; i < 9; i++)
        fprintf(stderr, "[cohere-prof] %-10s %7.3f s %5.1f%%\n", cprof_name[i], cprof[i], 100.0 * cprof[i] / s);
}
#define CPB(i) (_cpt[i] = pnow())
#define CPE(i) (cprof[i] += pnow() - _cpt[i])
#else
#define CPB(i) ((void)0)
#define CPE(i) ((void)0)
#endif

/* ------------------------------------------------------------------ validation & load */
static int cohere_find_lang(const cohere_model_t *c, const char *lang) {
    if (!lang || !lang[0] || strcmp(lang, "auto") == 0) return c->unklang_id;
    for (int i = 0; i < c->n_langs; i++)
        if (strncmp(c->langs[i].code, lang, 4) == 0) return (int)c->langs[i].tok_id;
    return -1;
}

/* A "mark" piece is all punctuation (after an optional leading U+2581) and holds a clause or sentence mark,
 * e.g. "," "▁." "?\"" "..." "。". Used by the style guard in the decoder. */
static int cohere_is_mark_piece(const char *p) {
    static const char *const wide[] = {"\xe3\x80\x82", "\xe3\x80\x81", "\xef\xbc\x8c", "\xef\xbc\x9f",
                                       "\xef\xbc\x81", "\xd8\x8c", "\xd8\x9f"}; /* 。、，？！،؟ */
    const int n_wide = (int)(sizeof wide / sizeof wide[0]);
    if (strncmp(p, "\xe2\x96\x81", 3) == 0) p += 3;
    int has = 0;
    while (*p) {
        const unsigned char ch = (unsigned char)*p;
        if (ch < 0x80) {
            if (!((ch >= 0x21 && ch <= 0x2f) || (ch >= 0x3a && ch <= 0x40) || (ch >= 0x5b && ch <= 0x60) || (ch >= 0x7b && ch <= 0x7e)))
                return 0;
            if (strchr(",.?!;:", ch)) has = 1;
            p++;
            continue;
        }
        int k = 0;
        while (k < n_wide && strncmp(p, wide[k], strlen(wide[k])) != 0) k++;
        if (k == n_wide) return 0;
        p += strlen(wide[k]);
        has = 1;
    }
    return has;
}

static int cohere_load(tstt_model *m, const uint32_t *hp, int flags) {
    const tdir_t *cfgt = find(m, "cohere.cfg");
    if (!cfgt || cfgt->dtype != DT_BYTES || cfgt->ndim != 1 || cfgt->nbytes < 140) {
        fail(m, "missing or truncated cohere.cfg");
        return -1;
    }
    const uint8_t *cb = m->base + cfgt->offset;
    uint32_t u[30], n_langs = 0;
    float fl[4];
    memcpy(u, cb, sizeof u);
    memcpy(fl, cb + 120, sizeof fl);
    memcpy(&n_langs, cb + 136, 4);
    if (u[0] != 1 || u[1] != 1) { fail(m, "unsupported cohere.cfg version/arch %u/%u", u[0], u[1]); return -1; }
    if (n_langs > COHERE_MAX_LANGS || cfgt->nbytes != 140ull + 8ull * n_langs) {
        fail(m, "bad cohere.cfg language table");
        return -1;
    }
    cohere_model_t *c = (cohere_model_t *)own(m, sizeof *c);
    if (!c) return -1;
    memset(c, 0, sizeof *c);
    m->cohere = c;

    c->L_enc = (int)u[2]; c->d_enc = (int)u[3]; c->H_enc = (int)u[4]; c->dk_enc = (int)u[5];
    c->dff_enc = (int)u[6]; c->ksz = (int)u[7]; c->C = (int)u[8];
    c->n_mel = (int)u[9]; c->n_fft = (int)u[10]; c->hop = (int)u[11]; c->win = (int)u[12];
    c->L_dec = (int)u[13]; c->d_dec = (int)u[14]; c->H_dec = (int)u[15]; c->H_kv_dec = (int)u[16];
    c->dk_dec = (int)u[17]; c->dff_dec = (int)u[18]; c->V = (int)u[19]; c->max_length = (int)u[20];
    c->eos_id = (int)u[21]; c->bos_id = (int)u[22]; c->pad_id = (int)u[23]; c->start_id = (int)u[24];
    c->ctx_id = (int)u[25]; c->pnc_id = (int)u[26]; c->verb_id = (int)u[27]; c->clean_id = (int)u[28];
    c->unklang_id = (int)u[29];
    c->rms_eps_enc = fl[0]; c->rms_eps_dec = fl[1]; c->rope_theta_enc = fl[2]; c->rope_theta_dec = fl[3];
    c->n_langs = (int)n_langs;

    /* Validate all hyperparameters and cross-check header mirror */
    if (c->L_enc < 1 || c->L_enc > COHERE_MAX_ENC_L || c->L_dec < 1 || c->L_dec > COHERE_MAX_DEC_L ||
        c->H_enc < 1 || c->dk_enc < 16 || c->dk_enc > COHERE_MAX_DK || c->dk_enc % 16 || c->d_enc != c->H_enc * c->dk_enc || c->d_enc > 4096 ||
        c->dff_enc < 16 || c->dff_enc > 65536 || c->dff_enc % 16 ||
        c->ksz < 1 || c->ksz > MAX_KSZ || c->ksz % 2 == 0 ||
        c->C < 16 || c->C > 4096 || c->C % 16 ||
        c->n_mel < 16 || c->n_mel > 256 || c->n_mel % 8 ||
        c->n_fft != NFFT || c->hop != HOP || c->win != WIN ||
        c->H_dec < 1 || c->H_kv_dec < 1 || c->H_dec % c->H_kv_dec ||
        c->dk_dec < 16 || c->dk_dec > COHERE_MAX_DK || c->dk_dec % 16 || c->d_dec != c->H_dec * c->dk_dec || c->d_dec > 4096 ||
        c->dff_dec < 16 || c->dff_dec > 65536 || c->dff_dec % 16 ||
        c->V < 16 || c->V > 262144 || c->max_length < 16 || c->max_length > 4096 ||
        !isfinite(c->rms_eps_enc) || c->rms_eps_enc <= 0.f || !isfinite(c->rms_eps_dec) || c->rms_eps_dec <= 0.f ||
        !isfinite(c->rope_theta_enc) || c->rope_theta_enc <= 1.f || !isfinite(c->rope_theta_dec) || c->rope_theta_dec <= 1.f ||
        (int)hp[0] != c->L_enc || (int)hp[1] != c->d_enc || (int)hp[5] != c->n_mel || (int)hp[9] != c->V) {
        fail(m, "unsupported cohere hparams");
        return -1;
    }
    const int ids[9] = {c->eos_id, c->bos_id, c->pad_id, c->start_id, c->ctx_id, c->pnc_id, c->verb_id, c->clean_id, c->unklang_id};
    for (int i = 0; i < 9; i++)
        if (ids[i] < 0 || ids[i] >= c->V) { fail(m, "cohere special token id out of range"); return -1; }
    for (int i = 0; i < c->n_langs; i++) {
        memcpy(c->langs[i].code, cb + 140 + 8 * i, 4);
        memcpy(&c->langs[i].tok_id, cb + 140 + 8 * i + 4, 4);
        if (c->langs[i].tok_id >= (uint32_t)c->V) { fail(m, "cohere language token id out of range"); return -1; }
    }

    m->n_layers = c->L_enc; m->d = c->d_enc; m->H = c->H_enc; m->dff = c->dff_enc; m->ksz = c->ksz;
    m->n_vocab = c->V; m->sub_type = SUB_DW_STRIDING; m->C = c->C;

    /* Frontend & subsampling */
    m->window = F32(m, "fe.window", (uint64_t)c->win, 0);
    m->fb = F32(m, "fe.fb", (uint64_t)c->n_mel * (NFFT / 2 + 1), 0);
    m->c0_w = F32(m, "sub.conv0.w", 9ull * c->C, 0);
    m->c0_b = F32(m, "sub.conv0.b", (uint64_t)c->C, 0);
    for (int i = 0; i < 2; i++) {
        char a[32], b[32], dnm[32];
        nm_put(nm_u32(nm_put(a, a + sizeof a, "sub.dw"), a + sizeof a, (unsigned)(i + 2)), a + sizeof a, ".w");
        nm_put(nm_u32(nm_put(b, b + sizeof b, "sub.dw"), b + sizeof b, (unsigned)(i + 2)), b + sizeof b, ".b");
        nm_u32(nm_put(dnm, dnm + sizeof dnm, "sub.pw"), dnm + sizeof dnm, (unsigned)(i + 2));
        m->dw_w[i] = F32(m, a, 9ull * c->C, 0);
        m->dw_b[i] = F32(m, b, (uint64_t)c->C, 0);
        m->pw[i] = LIN(m, dnm, c->C, c->C);
    }
    m->sub_out = LIN(m, "sub.out", c->d_enc, (c->n_mel / 8) * c->C);

    /* Encoder layers */
    c->enc = (cohere_enc_layer_t *)own(m, sizeof(cohere_enc_layer_t) * (size_t)c->L_enc);
    c->dec = (cohere_dec_layer_t *)own(m, sizeof(cohere_dec_layer_t) * (size_t)c->L_dec);
    if (!c->enc || !c->dec) return -1;
    memset(c->enc, 0, sizeof(cohere_enc_layer_t) * (size_t)c->L_enc);
    memset(c->dec, 0, sizeof(cohere_dec_layer_t) * (size_t)c->L_dec);

    const int de = c->d_enc, dfe = c->dff_enc, dke = c->dk_enc;
    for (int i = 0; i < c->L_enc && !m->err; i++) {
        cohere_enc_layer_t *l = &c->enc[i];
        char p[96];
        char *lp = nm_put(nm_u32(nm_put(p, p + sizeof p, "e"), p + sizeof p, (unsigned)i), p + sizeof p, ".");
#define P(s) (nm_put(lp, p + sizeof p, s), p)
        l->ffn_ln[0] = F32(m, P("ffn1.ln"), (uint64_t)de, 0);
        l->ffn_gate[0] = LIN(m, P("ffn1.gate"), dfe, de);
        l->ffn_up[0]   = LIN(m, P("ffn1.up"),   dfe, de);
        l->ffn_down[0] = LIN(m, P("ffn1.down"), de, dfe);
        l->ffn_ln[1] = F32(m, P("ffn2.ln"), (uint64_t)de, 0);
        l->ffn_gate[1] = LIN(m, P("ffn2.gate"), dfe, de);
        l->ffn_up[1]   = LIN(m, P("ffn2.up"),   dfe, de);
        l->ffn_down[1] = LIN(m, P("ffn2.down"), de, dfe);
        l->att_ln = F32(m, P("att.ln"), (uint64_t)de, 0);
        l->att_q  = MAT(m, P("att.q.w"), de, de);
        l->att_k  = MAT(m, P("att.k.w"), de, de);
        l->att_v  = MAT(m, P("att.v.w"), de, de);
        l->att_o  = LIN(m, P("att.o"), de, de);
        l->att_qn = F32(m, P("att.qn"), (uint64_t)dke, 0);
        l->att_kn = F32(m, P("att.kn"), (uint64_t)dke, 0);
        l->conv_ln = F32(m, P("conv.ln"), (uint64_t)de, 0);
        l->pw1  = LIN(m, P("conv.pw1"), 2 * de, de);
        l->dw_w = F32(m, P("conv.dw.w"), (uint64_t)c->ksz * de, 0);
        l->dw_b = F32(m, P("conv.dw.b"), (uint64_t)de, 0);
        l->pw2  = LIN(m, P("conv.pw2"), de, de);
#undef P
    }
    c->e_final_ln = F32(m, "e.final_ln", (uint64_t)de, 0);

    /* Decoder layers */
    const int dd = c->d_dec, dfd = c->dff_dec, dkd = c->dk_dec, kvd = c->H_kv_dec * dkd;
    for (int i = 0; i < c->L_dec && !m->err; i++) {
        cohere_dec_layer_t *l = &c->dec[i];
        char p[96];
        char *lp = nm_put(nm_u32(nm_put(p, p + sizeof p, "d"), p + sizeof p, (unsigned)i), p + sizeof p, ".");
#define P(s) (nm_put(lp, p + sizeof p, s), p)
        l->s_ln = F32(m, P("s.ln"), (uint64_t)dd, 0);
        l->s_q  = MAT(m, P("s.q.w"), dd, dd);
        l->s_k  = MAT(m, P("s.k.w"), kvd, dd);
        l->s_v  = MAT(m, P("s.v.w"), kvd, dd);
        l->s_o  = MAT(m, P("s.o.w"), dd, dd);
        l->s_qn = F32(m, P("s.qn"), (uint64_t)dkd, 0);
        l->s_kn = F32(m, P("s.kn"), (uint64_t)dkd, 0);
        l->x_ln = F32(m, P("x.ln"), (uint64_t)dd, 0);
        l->x_q  = MAT(m, P("x.q.w"), dd, dd);
        l->x_k  = MAT(m, P("x.k.w"), dd, de); /* bridge fused */
        l->x_v  = MAT(m, P("x.v.w"), dd, de); /* bridge fused */
        l->x_o  = MAT(m, P("x.o.w"), dd, dd);
        l->x_qn = F32(m, P("x.qn"), (uint64_t)dkd, 0);
        l->x_kn = F32(m, P("x.kn"), (uint64_t)dkd, 0);
        l->m_ln   = F32(m, P("m.ln"), (uint64_t)dd, 0);
        l->m_gate = MAT(m, P("m.gate.w"), dfd, dd);
        l->m_up   = MAT(m, P("m.up.w"),   dfd, dd);
        l->m_down = MAT(m, P("m.down.w"), dd, dfd);
#undef P
    }
    c->d_final_ln = F32(m, "d.final_ln", (uint64_t)dd, 0);
    c->d_emb      = MAT(m, "d.emb.w", c->V, dd);

    /* Token metadata & vocab */
    const tdir_t *tm = find(m, "tok.meta");
    if (!tm || tm->dtype != DT_BYTES || tm->ndim != 1 || tm->nbytes != (uint64_t)c->V * 2) {
        fail(m, "missing or bad tok.meta");
        return -1;
    }
    c->tok_meta = (const uint16_t *)(m->base + tm->offset);

    const tdir_t *vt = find(m, "vocab");
    if (!vt || vt->dtype != DT_BYTES || vt->ndim != 1) { fail(m, "missing vocab"); return -1; }
    if (m->err) return -1;
    m->vocab = (const char **)own(m, sizeof(char *) * (size_t)c->V);
    if (!m->vocab) return -1;
    const char *s = (const char *)(m->base + vt->offset), *end = s + vt->nbytes;
    for (int i = 0; i < c->V; i++) {
        const char *z = (const char *)memchr(s, 0, (size_t)(end - s));
        if (!z) { fail(m, "vocab has fewer than %d pieces", c->V); return -1; }
        m->vocab[i] = s;
        s = z + 1;
    }
    for (int i = 0; i < c->V && c->n_marks < COHERE_MAX_MARKS; i++)
        if (c->tok_meta[i] == 0 && cohere_is_mark_piece(m->vocab[i])) c->marks[c->n_marks++] = i;

    tstt_frontend_init();
    m->def = tstt_state_new(m);
    if (!m->def) return -1;

#ifndef TSTT_NO_STDIO
    char wdesc[160];
    if (m->n_q4)
        snprintf(wdesc, sizeof wdesc, "int4 (%d matrices%s)%s", m->n_q4,
                 (flags & TSTT_FLAG_Q4_GROUPED) ? ", grouped" : " -> int8 at load", m->n_i8 ? " + int8" : "");
    else if (m->n_f16)
        snprintf(wdesc, sizeof wdesc, "f16 (%d matrices%s)%s", m->n_f16,
                 m->k->gemm_f16 && !(flags & TSTT_FLAG_DEQUANT) ? ", f16 GEMM" : " -> f32 at load", m->n_i8 ? " + int8" : "");
    else snprintf(wdesc, sizeof wdesc, "%s", m->n_i8 ? "int8 per-channel" : "f32");
    if (m->n_file_wsum) snprintf(wdesc + strlen(wdesc), sizeof wdesc - strlen(wdesc), " (row sums: %d)", m->n_file_wsum);
    snprintf(m->info, sizeof m->info, "cohere_asr_v2 enc=%dx%d(H=%d,ff=%d) dec=%dx%d(H=%d/%d,ff=%d) V=%d weights=%s kernels=%s%s",
             c->L_enc, c->d_enc, c->H_enc, c->dff_enc, c->L_dec, c->d_dec, c->H_dec, c->H_kv_dec, c->dff_dec,
             c->V, wdesc, m->k->name, tstt_gemm_backend());
#endif
#ifdef TSTT_PROFILE
    static int cprof_reg = 0;
    if (!cprof_reg) { atexit(cprof_dump); cprof_reg = 1; }
#endif
    return 0;
}

/* ------------------------------------------------------------------ math helpers */
static inline void rmsnorm_vec(const float *x, int D, const float *g, float eps, float *out) {
    float ss = 0.f;
    for (int i = 0; i < D; i++) ss = TSTT_FMAF(x[i], x[i], ss);
    const float inv = 1.0f / sqrtf(ss / (float)D + eps);
    for (int i = 0; i < D; i++) out[i] = x[i] * inv * g[i];
}

typedef struct { const float *x, *g; float *out; int D; float eps; } rmsjob_t;
static void rmsnorm_rows(void *a, int i0, int i1) {
    const rmsjob_t *j = (const rmsjob_t *)a;
    const int D = j->D;
    for (int r = i0; r < i1; r++)
        rmsnorm_vec(j->x + (size_t)r * D, D, j->g, j->eps, j->out + (size_t)r * D);
}
static void rmsnorm_par(tstt_state *st, const float *x, int M, int D, const float *g, float eps, float *out) {
    rmsjob_t j = {x, g, out, D, eps};
    tstt_parallel_for(st->ctx.pool, M, 1, 8, rmsnorm_rows, &j);
}

/* Split-half RoPE in place on vector v[dk] (half = dk/2):
 * v'[i] = v[i]*cos[i] - v[i+half]*sin[i],  v'[i+half] = v[i+half]*cos[i] + v[i]*sin[i]. */
static inline void rope_apply(float *v, int half, const float *cs, const float *sn) {
    for (int i = 0; i < half; i++) {
        const float a = v[i], b = v[i + half], c = cs[i], s = sn[i];
        v[i] = a * c - b * s;
        v[i + half] = b * c + a * s;
    }
}

static void rope_build_table(int T, int dk, float theta, float *cos_tab, float *sin_tab) {
    const int half = dk / 2;
    double inv_freq[128]; /* dk <= 256 */
    for (int i = 0; i < half; i++)
        inv_freq[i] = 1.0 / pow((double)theta, (double)(2 * i) / (double)dk);
    for (int t = 0; t < T; t++) {
        float *cp = cos_tab + (size_t)t * half;
        float *sp = sin_tab + (size_t)t * half;
        for (int i = 0; i < half; i++) {
            const double ang = (double)t * inv_freq[i];
            cp[i] = (float)cos(ang);
            sp[i] = (float)sin(ang);
        }
    }
}

/* Embed lookup for one row of tied d_emb (supports f32, f16, per-channel int8, grouped int8). */
static void cohere_embed_row(const mat_t *E, int id, float *out) {
    const int K = E->K;
    if (E->f) {
        memcpy(out, E->f + (size_t)id * K, sizeof(float) * (size_t)K);
    } else if (E->h) {
        const uint16_t *h = E->h + (size_t)id * K;
        for (int k = 0; k < K; k++) out[k] = f16_to_f32(h[k]);
    } else if (E->G == K) {
        const int8_t *q = E->q + (size_t)id * K;
        const float sc = E->s[id];
        for (int k = 0; k < K; k++) out[k] = (float)q[k] * sc;
    } else {
        const int G = E->G, NG = K / G;
        const int8_t *q = E->q + (size_t)id * K;
        const float *sc = E->s + (size_t)id * NG;
        for (int g = 0; g < NG; g++) {
            const float s = sc[g];
            const int8_t *qg = q + (size_t)g * G;
            float *og = out + (size_t)g * G;
            for (int j = 0; j < G; j++) og[j] = (float)qg[j] * s;
        }
    }
}

/* Plain-C conv0 (1 -> C, 3x3, stride 2, pad 1, NO ReLU) followed by SiLU via kernel table. */
static void cohere_conv0_row(const float *mel, int T, int F0, int t, int C, const float *w, const float *b, float *o) {
    const int F1 = (F0 - 1) / 2 + 1;
    for (int f = 0; f < F1; f++) {
        float *of = o + (size_t)f * C;
        memcpy(of, b, sizeof(float) * (size_t)C);
        for (int kh = 0; kh < 3; kh++) {
            const int ti = 2 * t + kh - 1;
            if (ti < 0 || ti >= T) continue;
            const float *mt = mel + (size_t)ti * F0;
            for (int kw = 0; kw < 3; kw++) {
                const int fi = 2 * f + kw - 1;
                if (fi < 0 || fi >= F0) continue;
                const float x = mt[fi];
                const float *wk = w + (size_t)(kh * 3 + kw) * C;
                for (int c = 0; c < C; c++) of[c] = TSTT_FMAF(wk[c], x, of[c]);
            }
        }
    }
}

typedef struct { const tstt_model *m; const float *mel; int T, F0, t0; float *out; } cohere_c0job_t;
static void cohere_c0_rows(void *a, int i0, int i1) {
    const cohere_c0job_t *j = (const cohere_c0job_t *)a;
    const tstt_model *m = j->m;
    const int F1 = (j->F0 - 1) / 2 + 1, C = m->C;
    for (int r = i0; r < i1; r++) {
        float *o = j->out + (size_t)r * F1 * C;
        cohere_conv0_row(j->mel, j->T, j->F0, j->t0 + r, C, m->c0_w, m->c0_b, o);
        m->k->silu(o, F1 * C);
    }
}

typedef struct {
    const tstt_model *m;
    const float *in;
    int Ti, Fi, Fo, t_off, out_base;
    const float *dw_w, *dw_b;
    float *out, *tmp3;
    size_t tmp3_stride;
} cdw_job_t;
static void cdw_rows(void *a, int task, int th) {
    const cdw_job_t *j = (const cdw_job_t *)a;
    const int C = j->m->C, Fi = j->Fi, Fo = j->Fo;
    const size_t rsz = (size_t)Fi * C;
    float *tmp3 = j->tmp3 + (size_t)th * j->tmp3_stride;
    const int t = j->out_base + task;
    for (int kh = 0; kh < 3; kh++) {
        const int ti = 2 * t + kh - 1;
        float *dst = tmp3 + (size_t)kh * rsz;
        if (ti < 0 || ti >= j->Ti) memset(dst, 0, sizeof(float) * rsz);
        else memcpy(dst, j->in + (size_t)(ti - j->t_off) * rsz, sizeof(float) * rsz);
    }
    j->m->k->dw3x3s2(tmp3, Fi, Fo, C, j->dw_w, j->dw_b, j->out + (size_t)task * Fo * C);
}

/* Strip-chunked dw_striding x8 subsampling with SiLU (no xscaling): mel[T_mel][n_mel] -> x[T_enc][d_enc]. */
static void cohere_subsample(const tstt_model *m, tstt_state *st, const float *mel, int T_mel, float *x,
                             float *s1, float *s2, float *s3, float *s4, float *dw_tmp3) {
    const cohere_model_t *c = m->cohere;
    const int F0 = c->n_mel, F1 = F0 / 2, F2 = F1 / 2, F3 = F2 / 2, C = c->C;
    const int T1 = (T_mel - 1) / 2 + 1, T2 = (T1 - 1) / 2 + 1, T3 = (T2 - 1) / 2 + 1;
    const size_t t3_stride = (size_t)3 * F1 * C;
    for (int t3 = 0; t3 < T3 && !st->err; t3 += COHERE_SUB_STRIP) {
        const int n3 = T3 - t3 < COHERE_SUB_STRIP ? T3 - t3 : COHERE_SUB_STRIP;
        const int t2_lo = 2 * t3 - 1 > 0 ? 2 * t3 - 1 : 0;
        const int t2_hi = 2 * (t3 + n3 - 1) + 2 < T2 ? 2 * (t3 + n3 - 1) + 2 : T2;
        const int n2 = t2_hi - t2_lo;
        const int t1_lo = 2 * t2_lo - 1 > 0 ? 2 * t2_lo - 1 : 0;
        const int t1_hi = 2 * (t2_hi - 1) + 2 < T1 ? 2 * (t2_hi - 1) + 2 : T1;
        const int n1 = t1_hi - t1_lo;

        cohere_c0job_t cj = {m, mel, T_mel, F0, t1_lo, s1};
        tstt_parallel_for(st->ctx.pool, n1, 1, 4, cohere_c0_rows, &cj);

        cdw_job_t dj1 = {m, s1, T1, F1, F2, t1_lo, t2_lo, m->dw_w[0], m->dw_b[0], s2, dw_tmp3, t3_stride};
        tstt_pool_run(st->ctx.pool, n2, cdw_rows, &dj1);
        linear(st, &m->pw[0], s2, n2 * F2, s3);
        silu_par(m, st, s3, n2 * F2 * C);

        cdw_job_t dj2 = {m, s3, T2, F2, F3, t2_lo, t3, m->dw_w[1], m->dw_b[1], s2, dw_tmp3, t3_stride};
        tstt_pool_run(st->ctx.pool, n3, cdw_rows, &dj2);
        linear(st, &m->pw[1], s2, n3 * F3, s4);
        silu_par(m, st, s4, n3 * F3 * C);

        linear(st, &m->sub_out, s4, n3, x + (size_t)t3 * c->d_enc);
    }
}

/* ------------------------------------------------------------------ encoder layers */
typedef struct { const tstt_model *m; float *g; const float *u; } swiglu_job_t;
static void swiglu_rows(void *a, int i0, int i1) {
    const swiglu_job_t *j = (const swiglu_job_t *)a;
    const int n = i1 - i0;
    float *g = j->g + i0;
    const float *u = j->u + i0;
    j->m->k->silu(g, n);
    for (int i = 0; i < n; i++) g[i] *= u[i];
}

static void cohere_enc_ffn(const tstt_model *m, tstt_state *st, const lin_t *gate, const lin_t *up, const lin_t *down,
                           const float *h, int T, float *gbuf, float *ubuf, float *tmp, float *x) {
    const mat_t *W[2] = {&gate->w, &up->w};
    const float *b[2] = {gate->b, up->b};
    float *Y[2] = {gbuf, ubuf};
    if (tstt_gemm_multi(&st->ctx, 2, W, b, h, T, Y)) st->err = 1;
    swiglu_job_t sj = {m, gbuf, ubuf};
    tstt_parallel_for(st->ctx.pool, T * m->cohere->dff_enc, 16, 4096, swiglu_rows, &sj);
    linear_add(st, down, gbuf, NULL, T, tmp, x);
}

typedef struct {
    const tstt_model *m;
    const cohere_enc_layer_t *l;
    const float *q, *k, *v, *cos_t, *sin_t;
    float *hq, *hk, *hvt, *att, *S, *A, *O;
    int T, Tp, nblk;
    tstt_state *st;
} eatt_job_t;

/* Single pass per head: QK-RMSNorm (1/sqrt(dk) folded into qn) + split-half RoPE + head de-interleave + V transpose */
static void eatt_prep_head(void *a, int hd, int th) {
    const eatt_job_t *j = (const eatt_job_t *)a;
    const cohere_model_t *c = j->m->cohere;
    const int d = c->d_enc, dk = c->dk_enc, half = dk / 2, T = j->T, Tp = j->Tp;
    const float eps = c->rms_eps_enc;
    float *hq = j->hq + (size_t)hd * T * dk;
    float *hk = j->hk + (size_t)hd * T * dk;
    float *hvt = j->hvt + (size_t)hd * dk * Tp;
    (void)th;
    for (int t = 0; t < T; t++) {
        float *qr = hq + (size_t)t * dk, *kr = hk + (size_t)t * dk;
        rmsnorm_vec(j->q + (size_t)t * d + hd * dk, dk, j->l->att_qn, eps, qr);
        rmsnorm_vec(j->k + (size_t)t * d + hd * dk, dk, j->l->att_kn, eps, kr);
        const float *cs = j->cos_t + (size_t)t * half, *sn = j->sin_t + (size_t)t * half;
        rope_apply(qr, half, cs, sn);
        rope_apply(kr, half, cs, sn);
        const float *vr = j->v + (size_t)t * d + hd * dk;
        for (int i = 0; i < dk; i++) hvt[(size_t)i * Tp + t] = vr[i];
    }
    for (int i = 0; i < dk; i++)
        for (int t = T; t < Tp; t++) hvt[(size_t)i * Tp + t] = 0.f;
}

static inline void softmax_row_fexp(const float *s, float *a, int n) {
    float mx = s[0];
    for (int i = 1; i < n; i++) if (s[i] > mx) mx = s[i];
    float sum = 0.f;
    for (int i = 0; i < n; i++) { float e = tstt_fexp(s[i] - mx); a[i] = e; sum += e; }
    const float inv = 1.0f / sum;
    for (int i = 0; i < n; i++) a[i] *= inv;
}

static void eatt_block(void *a, int task, int th) {
    const eatt_job_t *j = (const eatt_job_t *)a;
    const cohere_model_t *c = j->m->cohere;
    const int d = c->d_enc, dk = c->dk_enc, T = j->T, Tp = j->Tp;
    const int hd = task / j->nblk, i0 = (task % j->nblk) * COHERE_ATTN_QB;
    const int nb = T - i0 < COHERE_ATTN_QB ? T - i0 : COHERE_ATTN_QB;
    const float *hq = j->hq + (size_t)hd * T * dk + (size_t)i0 * dk;
    const float *hk = j->hk + (size_t)hd * T * dk;
    const float *hvt = j->hvt + (size_t)hd * dk * Tp;
    float *S = j->S + (size_t)th * COHERE_ATTN_QB * T;
    float *A = j->A + (size_t)th * COHERE_ATTN_QB * Tp;
    float *O = j->O + (size_t)th * COHERE_ATTN_QB * dk;
    mat_t Km = {T, dk, 0, hk, NULL, NULL, NULL, NULL};
    mat_t Vt = {dk, Tp, 0, hvt, NULL, NULL, NULL, NULL};
    tstt_ctx *ctx = j->st->nthreads > 1 ? &j->st->tctx[th] : &j->st->ctx;
    int err = tstt_gemm(ctx, &Km, NULL, hq, nb, S);
    for (int ii = 0; ii < nb; ii++) {
        float *ar = A + (size_t)ii * Tp;
        softmax_row_fexp(S + (size_t)ii * T, ar, T);
        for (int t = T; t < Tp; t++) ar[t] = 0.f;
    }
    err |= tstt_gemm(ctx, &Vt, NULL, A, nb, O);
    for (int ii = 0; ii < nb; ii++)
        memcpy(j->att + (size_t)(i0 + ii) * d + hd * dk, O + (size_t)ii * dk, sizeof(float) * (size_t)dk);
    if (err) ctx->err = 1;
}

typedef struct { const tstt_model *m; const cohere_enc_layer_t *l; const float *x; float *o; int T; qbuf_t *q; int u8; } cdw_enc_job_t;
static void cdw_enc_rows(void *a, int t0, int t1) {
    const cdw_enc_job_t *j = (const cdw_enc_job_t *)a;
    const int d = j->m->cohere->d_enc;
    j->m->k->dwconv(j->x, j->T, d, j->m->cohere->ksz, j->l->dw_w, j->l->dw_b, j->o, t0, t1);
    if (!j->q) return;
    float *o = j->o + (size_t)t0 * d;
    j->m->k->silu(o, (t1 - t0) * d);
    (j->u8 ? j->m->k->quantize_rows_u8 : j->m->k->quantize_rows)(o, t1 - t0, d, j->q->xq + (size_t)t0 * d, j->q->xs + t0);
}

static void cohere_enc_conv(const tstt_model *m, tstt_state *st, const cohere_enc_layer_t *l, const float *h, int T,
                            float *big, float *q, float *k, float *tmp, float *x) {
    const int d = m->cohere->d_enc;
    linear(st, &l->pw1, h, T, big);
    ew_t e = {m, big, 0, 0, 0, q, d};
    tstt_parallel_for(st->ctx.pool, T, 1, 4, glu_rows, &e);
    const int fuse = tstt_gemm_q8(&l->pw2.w);
    if (fuse && tstt_qbuf_reserve(&st->ctx.qa, T, d)) { st->err = 1; return; }
    cdw_enc_job_t dj = {m, l, q, k, T, fuse ? &st->ctx.qa : NULL, tstt_gemm_u8(&st->ctx, &l->pw2.w)};
    tstt_parallel_for(st->ctx.pool, T, 1, 4, cdw_enc_rows, &dj);
    if (!fuse) silu_par(m, st, k, T * d);
    linear_add(st, &l->pw2, k, fuse ? &st->ctx.qa : NULL, T, tmp, x);
}

/* ------------------------------------------------------------------ cross-KV prep & decoder attention */
typedef struct {
    const cohere_model_t *c;
    const cohere_dec_layer_t *l;
    const float *ck_in, *cv_in;
    float *ck_out, *cv_out;
    int T;
} ckv_job_t;
static void ckv_prep_head(void *a, int hd, int th) {
    const ckv_job_t *j = (const ckv_job_t *)a;
    const cohere_model_t *c = j->c;
    const int dd = c->d_dec, dk = c->dk_dec, T = j->T;
    float *ko = j->ck_out + (size_t)hd * T * dk;
    float *vo = j->cv_out + (size_t)hd * T * dk;
    (void)th;
    for (int t = 0; t < T; t++) {
        rmsnorm_vec(j->ck_in + (size_t)t * dd + hd * dk, dk, j->l->x_kn, c->rms_eps_dec, ko + (size_t)t * dk);
        memcpy(vo + (size_t)t * dk, j->cv_in + (size_t)t * dd + hd * dk, sizeof(float) * (size_t)dk);
    }
}

static inline float dot_f32(const float *a, const float *b, int n) {
    float s0 = 0.f, s1 = 0.f, s2 = 0.f, s3 = 0.f;
    int i = 0;
    for (; i + 4 <= n; i += 4) {
        s0 = TSTT_FMAF(a[i],     b[i],     s0);
        s1 = TSTT_FMAF(a[i + 1], b[i + 1], s1);
        s2 = TSTT_FMAF(a[i + 2], b[i + 2], s2);
        s3 = TSTT_FMAF(a[i + 3], b[i + 3], s3);
    }
    float s = (s0 + s1) + (s2 + s3);
    for (; i < n; i++) s = TSTT_FMAF(a[i], b[i], s);
    return s;
}

typedef struct {
    const float *q, *k, *v;
    float *out, *scr;
    int T, dk, stride_kv; /* stride_kv: number of time slots per KV head */
    int kv_groups;
} datt_job_t;

static void dec_attn_head(void *a, int hd, int th) {
    const datt_job_t *j = (const datt_job_t *)a;
    const int T = j->T, dk = j->dk, kh = hd / j->kv_groups;
    const float *qh = j->q + (size_t)hd * dk;
    const float *khp = j->k + (size_t)kh * j->stride_kv * dk;
    const float *vhp = j->v + (size_t)kh * j->stride_kv * dk;
    float *scores = j->scr + (size_t)th * j->stride_kv;
    float *oh = j->out + (size_t)hd * dk;
    float mx = -1e30f;
    for (int t = 0; t < T; t++) {
        float s = dot_f32(qh, khp + (size_t)t * dk, dk);
        scores[t] = s;
        if (s > mx) mx = s;
    }
    float sum = 0.f;
    for (int t = 0; t < T; t++) { float e = tstt_fexp(scores[t] - mx); scores[t] = e; sum += e; }
    const float inv = 1.0f / sum;
    memset(oh, 0, sizeof(float) * (size_t)dk);
    for (int t = 0; t < T; t++) {
        const float w = scores[t] * inv;
        const float *vt = vhp + (size_t)t * dk;
        for (int i = 0; i < dk; i++) oh[i] = TSTT_FMAF(w, vt[i], oh[i]);
    }
}

/* ------------------------------------------------------------------ UTF-8 safe token decoding */
static void utf8_emit_byte(char *out, size_t cap, size_t *n, unsigned char b) {
    if (*n + 1 < cap) out[(*n)++] = (char)b;
}
static void utf8_emit_replacement(char *out, size_t cap, size_t *n) {
    if (*n + 3 < cap) {
        out[(*n)++] = (char)0xEF;
        out[(*n)++] = (char)0xBF;
        out[(*n)++] = (char)0xBD;
    }
}

/* Flush accumulated byte-fallback bytes with strict UTF-8 validation (invalid runs -> U+FFFD).
 * When keep_tail != 0 (buffer full mid-run), stops before an incomplete trailing UTF-8 sequence and returns the
 * number of bytes consumed so the caller can carry the 1..3 tail bytes into the next flush without splitting a char. */
static size_t flush_byte_buf(const uint8_t *buf, size_t len, int keep_tail, char *out, size_t cap, size_t *n) {
    size_t i = 0;
    while (i < len) {
        const uint8_t b0 = buf[i];
        if (b0 < 0x80) {
            utf8_emit_byte(out, cap, n, b0);
            i += 1;
        } else if ((b0 & 0xE0) == 0xC0) {
            if (keep_tail && i + 1 >= len) break;
            if (i + 1 < len && (buf[i + 1] & 0xC0) == 0x80 && b0 >= 0xC2) {
                if (*n + 2 < cap) { out[(*n)++] = (char)b0; out[(*n)++] = (char)buf[i + 1]; }
                i += 2;
            } else { utf8_emit_replacement(out, cap, n); i += 1; }
        } else if ((b0 & 0xF0) == 0xE0) {
            if (keep_tail && i + 2 >= len) break;
            if (i + 2 < len && (buf[i + 1] & 0xC0) == 0x80 && (buf[i + 2] & 0xC0) == 0x80) {
                const uint32_t cp = ((uint32_t)(b0 & 0x0F) << 12) | ((uint32_t)(buf[i + 1] & 0x3F) << 6) | (buf[i + 2] & 0x3F);
                if (cp >= 0x800 && !(cp >= 0xD800 && cp <= 0xDFFF)) {
                    if (*n + 3 < cap) { out[(*n)++] = (char)b0; out[(*n)++] = (char)buf[i + 1]; out[(*n)++] = (char)buf[i + 2]; }
                    i += 3;
                } else { utf8_emit_replacement(out, cap, n); i += 1; }
            } else { utf8_emit_replacement(out, cap, n); i += 1; }
        } else if ((b0 & 0xF8) == 0xF0) {
            if (keep_tail && i + 3 >= len) break;
            if (i + 3 < len && (buf[i + 1] & 0xC0) == 0x80 && (buf[i + 2] & 0xC0) == 0x80 && (buf[i + 3] & 0xC0) == 0x80) {
                const uint32_t cp = ((uint32_t)(b0 & 0x07) << 18) | ((uint32_t)(buf[i + 1] & 0x3F) << 12) |
                                    ((uint32_t)(buf[i + 2] & 0x3F) << 6) | (buf[i + 3] & 0x3F);
                if (cp >= 0x10000 && cp <= 0x10FFFF) {
                    if (*n + 4 < cap) {
                        out[(*n)++] = (char)b0; out[(*n)++] = (char)buf[i + 1];
                        out[(*n)++] = (char)buf[i + 2]; out[(*n)++] = (char)buf[i + 3];
                    }
                    i += 4;
                } else { utf8_emit_replacement(out, cap, n); i += 1; }
            } else { utf8_emit_replacement(out, cap, n); i += 1; }
        } else {
            utf8_emit_replacement(out, cap, n);
            i += 1;
        }
    }
    return i;
}

/* Back up length n so out[0..n-1] never ends mid-UTF-8 codepoint. */
static size_t utf8_safe_trim_end(const char *out, size_t n) {
    if (n == 0) return 0;
    size_t i = n;
    while (i > 0 && ((unsigned char)out[i - 1] & 0xC0) == 0x80) i--;
    if (i == 0) return 0;
    const unsigned char lead = (unsigned char)out[i - 1];
    size_t need = 1;
    if (lead < 0x80) need = 1;
    else if ((lead & 0xE0) == 0xC0) need = 2;
    else if ((lead & 0xF0) == 0xE0) need = 3;
    else if ((lead & 0xF8) == 0xF0) need = 4;
    else return i - 1;
    return (n - (i - 1) == need) ? n : (i - 1);
}

static size_t cohere_decode_tokens(const tstt_model *m, const int *toks, int n_toks, char *out, size_t out_cap) {
    const cohere_model_t *c = m->cohere;
    uint8_t bbuf[256];
    size_t blen = 0, n = 0;
    for (int i = 0; i < n_toks; i++) {
        const int id = toks[i];
        if (id < 0 || id >= c->V) continue;
        const uint16_t meta = c->tok_meta[id];
        if (meta == 0xFFFF) continue; /* special token */
        if ((meta & 0xFF00) == 0x0100) {
            if (blen == sizeof bbuf) {
                const size_t used = flush_byte_buf(bbuf, blen, 1, out, out_cap, &n);
                const size_t rem = blen - used;
                if (rem) memmove(bbuf, bbuf + used, rem);
                blen = rem;
            }
            bbuf[blen++] = (uint8_t)(meta & 0xFF);
            continue;
        }
        if (blen) { flush_byte_buf(bbuf, blen, 0, out, out_cap, &n); blen = 0; }
        const char *pc = m->vocab[id];
        for (; *pc && n + 1 < out_cap; ) {
            if ((unsigned char)pc[0] == 0xE2 && (unsigned char)pc[1] == 0x96 && (unsigned char)pc[2] == 0x81) {
                if (n > 0) out[n++] = ' ';
                pc += 3;
            } else {
                out[n++] = *pc++;
            }
        }
    }
    if (blen) flush_byte_buf(bbuf, blen, 0, out, out_cap, &n);
    n = utf8_safe_trim_end(out, n);
    /* Strip leading/trailing spaces */
    size_t lead = 0;
    while (lead < n && out[lead] == ' ') lead++;
    if (lead > 0 && lead < n) { memmove(out, out + lead, n - lead); n -= lead; }
    else if (lead == n) n = 0;
    while (n > 0 && out[n - 1] == ' ') n--;
    if (out_cap) out[n] = 0;
    return n;
}

/* CJK script check for auto-language chunk joining (matches processing_cohere_asr_v2.py). */
static int cohere_is_cjk_text(const char *s) {
    int cjk = 0, total = 0;
    for (const unsigned char *p = (const unsigned char *)s; *p; ) {
        uint32_t cp = 0;
        if (*p < 0x80) {
            cp = *p++;
            if ((cp >= 'A' && cp <= 'Z') || (cp >= 'a' && cp <= 'z')) total++;
            continue;
        } else if ((*p & 0xE0) == 0xC0 && p[1]) {
            cp = ((uint32_t)(p[0] & 0x1F) << 6) | (p[1] & 0x3F); p += 2;
        } else if ((*p & 0xF0) == 0xE0 && p[1] && p[2]) {
            cp = ((uint32_t)(p[0] & 0x0F) << 12) | ((uint32_t)(p[1] & 0x3F) << 6) | (p[2] & 0x3F); p += 3;
        } else if ((*p & 0xF8) == 0xF0 && p[1] && p[2] && p[3]) {
            cp = ((uint32_t)(p[0] & 0x07) << 18) | ((uint32_t)(p[1] & 0x3F) << 12) |
                 ((uint32_t)(p[2] & 0x3F) << 6) | (p[3] & 0x3F); p += 4;
        } else { p++; continue; }
        int is_cjk = (cp >= 0x4E00 && cp <= 0x9FFF) || (cp >= 0x3400 && cp <= 0x4DBF) ||
                     (cp >= 0x3040 && cp <= 0x30FF) || (cp >= 0x31F0 && cp <= 0x31FF) ||
                     (cp >= 0xF900 && cp <= 0xFAFF) || (cp >= 0xFF66 && cp <= 0xFF9F) ||
                     (cp >= 0x20000 && cp <= 0x2CEAF);
        if (is_cjk) { cjk++; total++; }
        else if (cp >= 0x00C0) total++;
    }
    return total > 0 && 2 * cjk > total;
}

static int cohere_no_space_join(const tstt_state *st, const char *joined_sample) {
    if (st->cohere_lang[0])
        return strcmp(st->cohere_lang, "ja") == 0 || strcmp(st->cohere_lang, "zh") == 0;
    return cohere_is_cjk_text(joined_sample);
}

/* ------------------------------------------------------------------ overlaid arena layout & forward pass
 * Disjoint lifetime overlay (cuts peak arena 40-56% vs side-by-side):
 *   [cross_k, cross_v]  (persistent from Stage 4 through Stage 5)
 *   then max of:
 *     [x] + max(A: [mel, mscr, s1..s4, dw_tmp3],
 *               B: [h/att, tmp, g1, g2, q, k, v, hq, hk, hvt, eS, eA, eO, e_cos, e_sin],
 *               C: [ck_tmp, cv_tmp])
 *     D: [self_k, self_v, d_cos, d_sin, dx, dh, dtmp, dq, dk, dv, datt, dmg, dmu, dscr, logits, gen_toks]
 */
typedef struct {
    int Tm, T, Tp, max_len, NT;
    size_t cross_k, cross_v, x;
    size_t mel, mscr, s1, s2, s3, s4, dw_tmp3;
    size_t h, tmp, g1, g2, q, k, v, hq, hk, hvt, eS, eA, eO, e_cos, e_sin;
    size_t ck_tmp, cv_tmp;
    size_t self_k, self_v, d_cos, d_sin, dx, dh, dtmp, dq, dk, dv, datt, dmg, dmu, dscr, logits, gen_toks;
    size_t total;
} cohere_layout_t;

static int cohere_plan(const tstt_model *m, int n_samples, int nthreads, cohere_layout_t *lo) {
    const cohere_model_t *c = m->cohere;
    memset(lo, 0, sizeof *lo);
    if (n_samples > COHERE_MAX_CLIP_S * 16000) return -1;
    const int Tm = tstt_mel_frames_cohere(n_samples);
    if (Tm == 0) return 0;
    const int T1 = (Tm - 1) / 2 + 1, T2 = (T1 - 1) / 2 + 1, T = (T2 - 1) / 2 + 1;
    const int Tp = (T + 3) & ~3;
    const int NT = nthreads > 1 ? nthreads : 1;
    const int de = c->d_enc, dfe = c->dff_enc, He = c->H_enc, dke = c->dk_enc;
    const int dd = c->d_dec, dfd = c->dff_dec, Hd = c->H_dec, Hkv = c->H_kv_dec, dkd = c->dk_dec;
    const int64_t wide = dfe > 2 * de ? dfe : 2 * de;
    if ((int64_t)T * wide > INT32_MAX || (int64_t)Tm * c->n_mel > INT32_MAX || (int64_t)T * dd > INT32_MAX) return -1;
    const int F1 = c->n_mel / 2, F2 = F1 / 2, F3 = F2 / 2, C = c->C;
    const int max_n2 = 2 * COHERE_SUB_STRIP + 2;
    const int max_n1 = 2 * max_n2 + 2;
    const int max_len = c->max_length;
    const int max_kv_t = T > max_len ? T : max_len;

    lo->Tm = Tm; lo->T = T; lo->Tp = Tp; lo->max_len = max_len; lo->NT = NT;
    const size_t F = sizeof(float);
    uint64_t regP = 0, regX = 0, regA = 0, regB = 0, regC = 0, regD = 0;
#define ADD(acc, field, bytes) do { lo->field = (size_t)(bytes); (acc) += cohere_al64(lo->field); } while (0)
    ADD(regP, cross_k, (uint64_t)c->L_dec * Hd * T * dkd * F);
    ADD(regP, cross_v, (uint64_t)c->L_dec * Hd * T * dkd * F);

    ADD(regX, x,       (uint64_t)T * de * F);

    /* A: frontend + subsampling */
    ADD(regA, mel,     (uint64_t)Tm * c->n_mel * F);
    ADD(regA, mscr,    (uint64_t)NT * TSTT_MEL_SCRATCH_FLOATS * F);
    ADD(regA, s1,      (uint64_t)max_n1 * F1 * C * F);
    ADD(regA, s2,      (uint64_t)max_n2 * F2 * C * F);
    ADD(regA, s3,      (uint64_t)max_n2 * F2 * C * F);
    ADD(regA, s4,      (uint64_t)COHERE_SUB_STRIP * F3 * C * F);
    ADD(regA, dw_tmp3, (uint64_t)NT * 3 * F1 * C * F);

    /* B: encoder (att aliases h since h is dead after QKV projection) */
    ADD(regB, h,       (uint64_t)T * de * F);
    ADD(regB, tmp,     (uint64_t)T * de * F);
    ADD(regB, g1,      (uint64_t)T * (uint64_t)wide * F);
    ADD(regB, g2,      (uint64_t)T * dfe * F);
    ADD(regB, q,       (uint64_t)T * de * F);
    ADD(regB, k,       (uint64_t)T * de * F);
    ADD(regB, v,       (uint64_t)T * de * F);
    ADD(regB, hq,      (uint64_t)He * T * dke * F);
    ADD(regB, hk,      (uint64_t)He * T * dke * F);
    ADD(regB, hvt,     (uint64_t)He * dke * Tp * F);
    ADD(regB, eS,      (uint64_t)NT * COHERE_ATTN_QB * T * F);
    ADD(regB, eA,      (uint64_t)NT * COHERE_ATTN_QB * Tp * F);
    ADD(regB, eO,      (uint64_t)NT * COHERE_ATTN_QB * dke * F);
    ADD(regB, e_cos,   (uint64_t)T * (dke / 2) * F);
    ADD(regB, e_sin,   (uint64_t)T * (dke / 2) * F);

    /* C: cross-KV projection */
    ADD(regC, ck_tmp,  (uint64_t)T * dd * F);
    ADD(regC, cv_tmp,  (uint64_t)T * dd * F);

    /* D: decoder (overlays x + max(A, B, C) once cross_k/v are filled; 6-row prompt prefill buffers) */
    ADD(regD, self_k,  (uint64_t)c->L_dec * Hkv * max_len * dkd * F);
    ADD(regD, self_v,  (uint64_t)c->L_dec * Hkv * max_len * dkd * F);
    ADD(regD, d_cos,   (uint64_t)max_len * (dkd / 2) * F);
    ADD(regD, d_sin,   (uint64_t)max_len * (dkd / 2) * F);
    ADD(regD, dx,      (uint64_t)COHERE_NPROMPT * dd * F);
    ADD(regD, dh,      (uint64_t)COHERE_NPROMPT * dd * F);
    ADD(regD, dtmp,    (uint64_t)COHERE_NPROMPT * dd * F);
    ADD(regD, dq,      (uint64_t)COHERE_NPROMPT * dd * F);
    ADD(regD, dk,      (uint64_t)COHERE_NPROMPT * Hkv * dkd * F);
    ADD(regD, dv,      (uint64_t)COHERE_NPROMPT * Hkv * dkd * F);
    ADD(regD, datt,    (uint64_t)COHERE_NPROMPT * dd * F);
    ADD(regD, dmg,     (uint64_t)COHERE_NPROMPT * dfd * F);
    ADD(regD, dmu,     (uint64_t)COHERE_NPROMPT * dfd * F);
    ADD(regD, dscr,    (uint64_t)NT * max_kv_t * F);
    ADD(regD, logits,  (uint64_t)c->V * F);
    ADD(regD, gen_toks,(uint64_t)max_len * sizeof(int));
#undef ADD
    uint64_t abc = regA > regB ? regA : regB;
    if (regC > abc) abc = regC;
    const uint64_t body = (regX + abc) > regD ? (regX + abc) : regD;
    const uint64_t total = regP + body;
    if (total > (uint64_t)SIZE_MAX / 2) return -1;
    lo->total = (size_t)total;
    return 1;
}

static size_t cohere_arena_bytes(const tstt_model *m, int n_samples, int threads) {
    cohere_layout_t lo;
    return cohere_plan(m, n_samples, threads, &lo) == 1 ? lo.total : 0;
}

typedef struct { const tstt_model *m; const float *audio; int L, Tm, chunk; float *mel, *scr; } cmeljob_t;
static void cmel_task(void *a, int task, int th) {
    const cmeljob_t *j = (const cmeljob_t *)a;
    const int t0 = task * j->chunk, t1 = t0 + j->chunk < j->Tm ? t0 + j->chunk : j->Tm;
    tstt_mel_range_cohere_s(j->m->window, j->m->fb, j->audio, j->L, j->m->cohere->n_mel,
                            t0, t1, j->mel, j->scr + (size_t)th * TSTT_MEL_SCRATCH_FLOATS);
}

static int cohere_transcribe_state(const tstt_model *m, tstt_state *st, const float *audio, int n_samples,
                                   char *out, size_t out_cap) {
    const cohere_model_t *c = m->cohere;
    cohere_layout_t lo;
    const int lr = cohere_plan(m, n_samples, st->nthreads, &lo);
    if (lr <= 0) return lr;
    if (lo.total > st->arena_cap) {
        if (st->arena_ext) return -1;
        uint8_t *p = (uint8_t *)malloc(lo.total + 64);
        if (!p) return -1;
        free(st->arena);
        st->arena = p;
        st->arena_cap = lo.total;
    }
    uint8_t *ap = (uint8_t *)(((uintptr_t)st->arena + 63) & ~(uintptr_t)63);
#ifdef TSTT_POISON_ARENA
    memset(ap, 0xff, lo.total);
#endif
#define CV(field) (float *)carve(&ap, lo.field)
    /* Persistent Region P: cross-KV */
    float *cross_k = CV(cross_k), *cross_v = CV(cross_v);
    uint8_t *const r_after_p = ap;
    /* Region X: encoder hidden states x */
    float *x = CV(x);
    uint8_t *const r_after_x = ap;

    const int Tm = lo.Tm, T = lo.T, Tp = lo.Tp, de = c->d_enc, He = c->H_enc;
    const int dd = c->d_dec, Hd = c->H_dec, Hkv = c->H_kv_dec, dkd = c->dk_dec, dfd = c->dff_dec;
#ifdef TSTT_PROFILE
    double _cpt[9] = {0};
#endif
    st->err = 0;

    /* 1-2. Front-end & subsampling (Region A) */
    {
        float *mel = CV(mel), *mscr = CV(mscr), *s1 = CV(s1), *s2 = CV(s2), *s3 = CV(s3), *s4 = CV(s4), *dw_tmp3 = CV(dw_tmp3);
        CPB(0);
        {
            const int nt = st->nthreads > 1 ? st->nthreads : 1;
            const int chunk = (Tm + nt * 2 - 1) / (nt * 2);
            cmeljob_t mj = {m, audio, n_samples, Tm, chunk > 0 ? chunk : 1, mel, mscr};
            tstt_pool_run(st->ctx.pool, (Tm + mj.chunk - 1) / mj.chunk, cmel_task, &mj);
            tstt_mel_normalize_n(mel, Tm, c->n_mel);
        }
        dump(m, "mel", mel, (size_t)Tm * c->n_mel);
        CPE(0);

        CPB(1);
        cohere_subsample(m, st, mel, Tm, x, s1, s2, s3, s4, dw_tmp3);
        dump(m, "sub", x, (size_t)T * de);
        CPE(1);
    }
    if (st->err) return -1;

    /* 3. Encoder (Region B overlays Region A; att aliases h) */
    ap = r_after_x;
    {
        float *h = CV(h), *tmp = CV(tmp), *g1 = CV(g1), *g2 = CV(g2);
        float *q = CV(q), *k = CV(k), *v = CV(v), *att = h;
        float *hq = CV(hq), *hk = CV(hk), *hvt = CV(hvt), *eS = CV(eS), *eA = CV(eA), *eO = CV(eO);
        float *e_cos = CV(e_cos), *e_sin = CV(e_sin);

        rope_build_table(T, c->dk_enc, c->rope_theta_enc, e_cos, e_sin);
        const int nblk = (T + COHERE_ATTN_QB - 1) / COHERE_ATTN_QB;
        for (int i = 0; i < c->L_enc && !st->err; i++) {
            const cohere_enc_layer_t *l = &c->enc[i];

            CPB(2);
            rmsnorm_par(st, x, T, de, l->ffn_ln[0], c->rms_eps_enc, h);
            cohere_enc_ffn(m, st, &l->ffn_gate[0], &l->ffn_up[0], &l->ffn_down[0], h, T, g1, g2, tmp, x);
            CPE(2);

            CPB(3);
            rmsnorm_par(st, x, T, de, l->att_ln, c->rms_eps_enc, h);
            {
                const mat_t *W[3] = {&l->att_q, &l->att_k, &l->att_v};
                const float *b[3] = {NULL, NULL, NULL};
                float *Y[3] = {q, k, v};
                if (tstt_gemm_multi(&st->ctx, 3, W, b, h, T, Y)) st->err = 1;
            }
            {
                eatt_job_t ej = {m, l, q, k, v, e_cos, e_sin, hq, hk, hvt, att, eS, eA, eO, T, Tp, nblk, st};
                if (st->nthreads > 1) {
                    tstt_pool_run(st->ctx.pool, He, eatt_prep_head, &ej);
                    tstt_pool_run(st->ctx.pool, He * nblk, eatt_block, &ej);
                    for (int ti = 0; ti < st->nthreads; ti++)
                        if (st->tctx[ti].err) { st->err = 1; st->tctx[ti].err = 0; }
                } else {
                    for (int hd = 0; hd < He; hd++) eatt_prep_head(&ej, hd, 0);
                    for (int task = 0; task < He * nblk; task++) eatt_block(&ej, task, 0);
                    if (st->ctx.err) { st->err = 1; st->ctx.err = 0; }
                }
            }
            linear_add(st, &l->att_o, att, NULL, T, tmp, x);
            CPE(3);

            CPB(4);
            rmsnorm_par(st, x, T, de, l->conv_ln, c->rms_eps_enc, h);
            cohere_enc_conv(m, st, l, h, T, g1, q, k, tmp, x);
            CPE(4);

            CPB(2);
            rmsnorm_par(st, x, T, de, l->ffn_ln[1], c->rms_eps_enc, h);
            cohere_enc_ffn(m, st, &l->ffn_gate[1], &l->ffn_up[1], &l->ffn_down[1], h, T, g1, g2, tmp, x);
            CPE(2);

#ifndef TSTT_NO_STDIO
            if (m->dump_dir[0]) {
                char nm[16];
                snprintf(nm, sizeof nm, "e%02d", i);
                dump(m, nm, x, (size_t)T * de);
            }
#endif
        }
        rmsnorm_par(st, x, T, de, c->e_final_ln, c->rms_eps_enc, x);
        dump(m, "enc_out", x, (size_t)T * de);
    }
    if (st->err) return -1;

    /* 4. Precompute cross-attention K/V (Region C overlays Region B; bridge fused) */
    ap = r_after_x;
    const size_t ckv_layer_stride = (size_t)Hd * T * dkd;
    {
        float *ck_tmp = CV(ck_tmp), *cv_tmp = CV(cv_tmp);
        CPB(5);
        for (int li = 0; li < c->L_dec && !st->err; li++) {
            const cohere_dec_layer_t *dl = &c->dec[li];
            const mat_t *W[2] = {&dl->x_k, &dl->x_v};
            const float *b[2] = {NULL, NULL};
            float *Y[2] = {ck_tmp, cv_tmp};
            if (tstt_gemm_multi(&st->ctx, 2, W, b, x, T, Y)) st->err = 1;
            ckv_job_t cj = {c, dl, ck_tmp, cv_tmp, cross_k + (size_t)li * ckv_layer_stride,
                            cross_v + (size_t)li * ckv_layer_stride, T};
            if (st->nthreads > 1) tstt_pool_run(st->ctx.pool, Hd, ckv_prep_head, &cj);
            else for (int hd = 0; hd < Hd; hd++) ckv_prep_head(&cj, hd, 0);
        }
        CPE(5);
    }
    if (st->err) return -1;

    /* 5. Autoregressive greedy decoder (Region D overlays x + max(A, B, C)!) */
    ap = r_after_p;
    float *self_k = CV(self_k), *self_v = CV(self_v), *d_cos = CV(d_cos), *d_sin = CV(d_sin);
    float *dx = CV(dx), *dh = CV(dh), *dtmp = CV(dtmp), *dq = CV(dq), *dk = CV(dk), *dv = CV(dv);
    float *datt = CV(datt), *dmg = CV(dmg), *dmu = CV(dmu), *dscr = CV(dscr), *logits = CV(logits);
    int *gen_toks = (int *)carve(&ap, lo.gen_toks);
#undef CV

    const int lang_tok = st->cohere_lang[0] ? cohere_find_lang(c, st->cohere_lang) : c->unklang_id;
    const int mode_tok = st->cohere_clean ? c->clean_id : c->verb_id;
    const int prompt[COHERE_NPROMPT] = {c->start_id, c->ctx_id, c->bos_id, c->pnc_id, mode_tok,
                                        lang_tok >= 0 ? lang_tok : c->unklang_id};

    const int max_new = c->max_length - COHERE_NPROMPT;
    const int total_steps = COHERE_NPROMPT + max_new;
    rope_build_table(total_steps, dkd, c->rope_theta_dec, d_cos, d_sin);

    int n_gen = 0;
    const int half_d = dkd / 2, kv_groups = Hd / Hkv, kvd = Hkv * dkd;
    const size_t skv_layer_stride = (size_t)Hkv * lo.max_len * dkd;

    /* 5a. Batched prompt prefill (M = 6, bit-identical to 6 M=1 steps; last layer computes only row 5 after KV write) */
    for (int p = 0; p < COHERE_NPROMPT; p++) cohere_embed_row(&c->d_emb, prompt[p], dx + (size_t)p * dd);
    for (int li = 0; li < c->L_dec && !st->err; li++) {
        const cohere_dec_layer_t *dl = &c->dec[li];
        const int last_l = (li == c->L_dec - 1);
        const int r0 = last_l ? (COHERE_NPROMPT - 1) : 0;
        const int nr = COHERE_NPROMPT - r0;

        CPB(6);
        for (int p = 0; p < COHERE_NPROMPT; p++)
            rmsnorm_vec(dx + (size_t)p * dd, dd, dl->s_ln, c->rms_eps_dec, dh + (size_t)p * dd);
        {
            const mat_t *W[3] = {&dl->s_q, &dl->s_k, &dl->s_v};
            const float *b[3] = {NULL, NULL, NULL};
            float *Y[3] = {dq, dk, dv};
            if (tstt_gemm_multi(&st->ctx, 3, W, b, dh, COHERE_NPROMPT, Y)) st->err = 1;
        }
        float *sk_l = self_k + (size_t)li * skv_layer_stride;
        float *sv_l = self_v + (size_t)li * skv_layer_stride;
        for (int p = 0; p < COHERE_NPROMPT; p++) {
            const float *cs = d_cos + (size_t)p * half_d;
            const float *sn = d_sin + (size_t)p * half_d;
            if (p >= r0) {
                for (int hd = 0; hd < Hd; hd++) {
                    float *qh = dq + (size_t)p * dd + (size_t)hd * dkd;
                    rmsnorm_vec(qh, dkd, dl->s_qn, c->rms_eps_dec, qh);
                    rope_apply(qh, half_d, cs, sn);
                }
            }
            for (int kh = 0; kh < Hkv; kh++) {
                float *kdst = sk_l + ((size_t)kh * lo.max_len + p) * dkd;
                float *vdst = sv_l + ((size_t)kh * lo.max_len + p) * dkd;
                rmsnorm_vec(dk + (size_t)p * kvd + (size_t)kh * dkd, dkd, dl->s_kn, c->rms_eps_dec, kdst);
                rope_apply(kdst, half_d, cs, sn);
                memcpy(vdst, dv + (size_t)p * kvd + (size_t)kh * dkd, sizeof(float) * (size_t)dkd);
            }
            if (p >= r0) {
                datt_job_t dj = {dq + (size_t)p * dd, sk_l, sv_l, datt + (size_t)p * dd, dscr, p + 1, dkd, lo.max_len, kv_groups};
                for (int hd = 0; hd < Hd; hd++) dec_attn_head(&dj, hd, 0);
            }
        }
        if (tstt_gemm_ex(&st->ctx, &dl->s_o, NULL, datt + (size_t)r0 * dd, NULL, nr, dtmp + (size_t)r0 * dd, dx + (size_t)r0 * dd))
            st->err = 1;

        /* Cross-attention (nr rows: 6 for layers 0..L-2, 1 row (row 5) for final layer) */
        for (int p = r0; p < COHERE_NPROMPT; p++)
            rmsnorm_vec(dx + (size_t)p * dd, dd, dl->x_ln, c->rms_eps_dec, dh + (size_t)p * dd);
        if (tstt_gemm(&st->ctx, &dl->x_q, NULL, dh + (size_t)r0 * dd, nr, dq + (size_t)r0 * dd)) st->err = 1;
        {
            const float *ck_l = cross_k + (size_t)li * ckv_layer_stride;
            const float *cv_l = cross_v + (size_t)li * ckv_layer_stride;
            for (int p = r0; p < COHERE_NPROMPT; p++) {
                for (int hd = 0; hd < Hd; hd++) {
                    float *qh = dq + (size_t)p * dd + (size_t)hd * dkd;
                    rmsnorm_vec(qh, dkd, dl->x_qn, c->rms_eps_dec, qh);
                }
                datt_job_t dj = {dq + (size_t)p * dd, ck_l, cv_l, datt + (size_t)p * dd, dscr, T, dkd, T, 1};
                if (st->nthreads > 1 && T >= 64) tstt_pool_run(st->ctx.pool, Hd, dec_attn_head, &dj);
                else for (int hd = 0; hd < Hd; hd++) dec_attn_head(&dj, hd, 0);
            }
        }
        if (tstt_gemm_ex(&st->ctx, &dl->x_o, NULL, datt + (size_t)r0 * dd, NULL, nr, dtmp + (size_t)r0 * dd, dx + (size_t)r0 * dd))
            st->err = 1;
        CPE(6);

        /* SwiGLU MLP */
        CPB(7);
        for (int p = r0; p < COHERE_NPROMPT; p++)
            rmsnorm_vec(dx + (size_t)p * dd, dd, dl->m_ln, c->rms_eps_dec, dh + (size_t)p * dd);
        {
            const mat_t *W[2] = {&dl->m_gate, &dl->m_up};
            const float *b[2] = {NULL, NULL};
            float *Y[2] = {dmg, dmu};
            if (tstt_gemm_multi(&st->ctx, 2, W, b, dh + (size_t)r0 * dd, nr, Y)) st->err = 1;
        }
        m->k->silu(dmg, nr * dfd);
        for (int i = 0; i < nr * dfd; i++) dmg[i] *= dmu[i];
        if (tstt_gemm_ex(&st->ctx, &dl->m_down, NULL, dmg, NULL, nr, dtmp + (size_t)r0 * dd, dx + (size_t)r0 * dd))
            st->err = 1;
        CPE(7);
    }

    /* First predicted token from prompt row 5 */
    int cur_tok = c->eos_id;
    if (!st->err) {
        CPB(8);
        rmsnorm_vec(dx + (size_t)(COHERE_NPROMPT - 1) * dd, dd, c->d_final_ln, c->rms_eps_dec, dh);
        if (tstt_gemm(&st->ctx, &c->d_emb, NULL, dh, 1, logits)) st->err = 1;
        else {
            dump(m, "d_logits0", logits, (size_t)c->V);
            int best = 0;
            float best_v = logits[0];
            for (int vi = 1; vi < c->V; vi++)
                if (logits[vi] > best_v) { best_v = logits[vi]; best = vi; }
            cur_tok = best;
            if (best != c->eos_id && n_gen < lo.max_len) gen_toks[n_gen++] = best;
        }
        CPE(8);
    }

    /* Style guard (issue #14). On some audio, often audiobooks, the model drifts into a lowercase, unpunctuated,
     * number-dropping style and stays there. The reference implementation does the same, and the drifted output is
     * more confident, not less. When SG_RUN tokens pass with no punctuation, or the model wants to stop after a long
     * unpunctuated run, go back to the step in the first SG_WIN tokens of that run where a mark scored closest to the
     * winner, emit the mark there and decode on. One mark is enough to pull the decoder back to its normal style.
     * Normal punctuated speech never triggers it. sg_redo caps the extra decode work at max_len tokens.
     * TSTT_FLAG_NO_STYLE_GUARD (--no-style-guard) turns it off. */
    enum { SG_RUN = 96, SG_WIN = 40, SG_EOS_RUN = 24 };
    const float sg_min_margin = -6.0f;
    const int sg_on = c->n_marks > 0 && !(m->flags & TSTT_FLAG_NO_STYLE_GUARD);
    int sg_run0 = 0, sg_bj = -1, sg_bt = 0, sg_redo = 0;
    float sg_bm = -INFINITY;

    /* 5b. Autoregressive M=1 decode loop (positions 6..total_steps-1) */
    for (int pos = COHERE_NPROMPT; pos < total_steps && cur_tok != c->eos_id && !st->err; pos++) {
        cohere_embed_row(&c->d_emb, cur_tok, dx);
        const float *cs = d_cos + (size_t)pos * half_d;
        const float *sn = d_sin + (size_t)pos * half_d;

        for (int li = 0; li < c->L_dec && !st->err; li++) {
            const cohere_dec_layer_t *dl = &c->dec[li];

            /* Self-attention (causal GQA with QK-norm + RoPE) */
            CPB(6);
            rmsnorm_vec(dx, dd, dl->s_ln, c->rms_eps_dec, dh);
            {
                const mat_t *W[3] = {&dl->s_q, &dl->s_k, &dl->s_v};
                const float *b[3] = {NULL, NULL, NULL};
                float *Y[3] = {dq, dk, dv};
                if (tstt_gemm_multi(&st->ctx, 3, W, b, dh, 1, Y)) st->err = 1;
            }
            for (int hd = 0; hd < Hd; hd++) {
                float *qh = dq + (size_t)hd * dkd;
                rmsnorm_vec(qh, dkd, dl->s_qn, c->rms_eps_dec, qh);
                rope_apply(qh, half_d, cs, sn);
            }
            float *sk_l = self_k + (size_t)li * skv_layer_stride;
            float *sv_l = self_v + (size_t)li * skv_layer_stride;
            for (int kh = 0; kh < Hkv; kh++) {
                float *kdst = sk_l + ((size_t)kh * lo.max_len + pos) * dkd;
                float *vdst = sv_l + ((size_t)kh * lo.max_len + pos) * dkd;
                rmsnorm_vec(dk + (size_t)kh * dkd, dkd, dl->s_kn, c->rms_eps_dec, kdst);
                rope_apply(kdst, half_d, cs, sn);
                memcpy(vdst, dv + (size_t)kh * dkd, sizeof(float) * (size_t)dkd);
            }
            {
                datt_job_t dj = {dq, sk_l, sv_l, datt, dscr, pos + 1, dkd, lo.max_len, kv_groups};
                if (st->nthreads > 1 && pos + 1 >= 64) tstt_pool_run(st->ctx.pool, Hd, dec_attn_head, &dj);
                else for (int hd = 0; hd < Hd; hd++) dec_attn_head(&dj, hd, 0);
            }
            if (tstt_gemm_ex(&st->ctx, &dl->s_o, NULL, datt, NULL, 1, dtmp, dx)) st->err = 1;

            /* Cross-attention (MHA with QK-norm, NO RoPE) */
            rmsnorm_vec(dx, dd, dl->x_ln, c->rms_eps_dec, dh);
            if (tstt_gemm(&st->ctx, &dl->x_q, NULL, dh, 1, dq)) st->err = 1;
            for (int hd = 0; hd < Hd; hd++) {
                float *qh = dq + (size_t)hd * dkd;
                rmsnorm_vec(qh, dkd, dl->x_qn, c->rms_eps_dec, qh);
            }
            {
                const float *ck_l = cross_k + (size_t)li * ckv_layer_stride;
                const float *cv_l = cross_v + (size_t)li * ckv_layer_stride;
                datt_job_t dj = {dq, ck_l, cv_l, datt, dscr, T, dkd, T, 1};
                if (st->nthreads > 1 && T >= 64) tstt_pool_run(st->ctx.pool, Hd, dec_attn_head, &dj);
                else for (int hd = 0; hd < Hd; hd++) dec_attn_head(&dj, hd, 0);
            }
            if (tstt_gemm_ex(&st->ctx, &dl->x_o, NULL, datt, NULL, 1, dtmp, dx)) st->err = 1;
            CPE(6);

            /* SwiGLU MLP */
            CPB(7);
            rmsnorm_vec(dx, dd, dl->m_ln, c->rms_eps_dec, dh);
            {
                const mat_t *W[2] = {&dl->m_gate, &dl->m_up};
                const float *b[2] = {NULL, NULL};
                float *Y[2] = {dmg, dmu};
                if (tstt_gemm_multi(&st->ctx, 2, W, b, dh, 1, Y)) st->err = 1;
            }
            m->k->silu(dmg, dfd);
            for (int i = 0; i < dfd; i++) dmg[i] *= dmu[i];
            if (tstt_gemm_ex(&st->ctx, &dl->m_down, NULL, dmg, NULL, 1, dtmp, dx)) st->err = 1;
            CPE(7);
        }

        /* LM head (tied d_emb) + greedy argmax */
        CPB(8);
        rmsnorm_vec(dx, dd, c->d_final_ln, c->rms_eps_dec, dh);
        if (tstt_gemm(&st->ctx, &c->d_emb, NULL, dh, 1, logits)) { st->err = 1; break; }
        int best = 0;
        float best_v = logits[0];
        for (int vi = 1; vi < c->V; vi++)
            if (logits[vi] > best_v) { best_v = logits[vi]; best = vi; }
        CPE(8);

        const int at_eos = best == c->eos_id;
        if (sg_on && sg_redo < lo.max_len) {
            int is_mark = 0, mt = c->marks[0];
            float mv = -INFINITY;
            for (int k = 0; k < c->n_marks; k++) {
                if (best == c->marks[k]) is_mark = 1;
                if (logits[c->marks[k]] > mv) { mv = logits[c->marks[k]]; mt = c->marks[k]; }
            }
            const int run = n_gen - sg_run0;
            if (is_mark) {
                sg_run0 = n_gen + 1; sg_bj = -1; sg_bm = -INFINITY;
            } else {
                if (!at_eos && run > 0 && run < SG_WIN && mv - best_v > sg_bm) { sg_bm = mv - best_v; sg_bj = n_gen; sg_bt = mt; }
                if (sg_bj >= 0 && sg_bm >= sg_min_margin && (at_eos ? run >= SG_EOS_RUN : run + 1 >= SG_RUN)) {
                    sg_redo += n_gen - sg_bj;
                    n_gen = sg_bj;
                    gen_toks[n_gen++] = sg_bt;
                    cur_tok = sg_bt;
                    pos = COHERE_NPROMPT + sg_bj - 1; /* loop ++ feeds the mark at its own position; later KV rows get overwritten */
                    sg_run0 = n_gen; sg_bj = -1; sg_bm = -INFINITY;
                    continue;
                }
            }
        }
        if (at_eos) break;
        if (n_gen < lo.max_len) gen_toks[n_gen++] = best;

        /* Conservative runaway-hallucination guard (24 identical tokens or 8 consecutive period-4 repeats) */
        if (n_gen >= 24) {
            int same1 = 1;
            for (int r = 1; r < 24; r++) if (gen_toks[n_gen - 1 - r] != best) { same1 = 0; break; }
            if (same1) { n_gen -= 23; break; }
        }
        if (n_gen >= 32) {
            int same4 = 1;
            for (int r = 0; r < 28; r++) if (gen_toks[n_gen - 1 - r] != gen_toks[n_gen - 5 - r]) { same4 = 0; break; }
            if (same4) { n_gen -= 28; break; }
        }
        cur_tok = best;
    }
    if (st->err) {
        if (out_cap) out[0] = 0;
        return -1;
    }
    return (int)cohere_decode_tokens(m, gen_toks, n_gen, out, out_cap);
}

#endif /* TSTT_COHERE */
