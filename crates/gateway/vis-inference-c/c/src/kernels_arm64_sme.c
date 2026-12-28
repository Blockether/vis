/* SME2 kernels for a streaming vector length of 512 bits (Apple M4 and later): the int8 product in packed panels and the
 * float products of the GigaAM encoder. A ZA32 tile holds 16 x 16 sums.
 * SMOPA: tile[r][c] += sum over k < 4 of zn[4r + k] * zm[4c + k].
 * Panels of x: [K/4][16 rows][4 bytes]. Panels of W: [K/4][16 columns][4 bytes].
 * The float products are fused and add in the order of the loops in giga_loops.c, so the bits are the same. */
#include <arm_neon.h>
#include <arm_sme.h>
#include <stddef.h>
#include <stdint.h>
#include "panels.h"
#include "panels_finish.h"
#define X4(v, i) svget4_s8(v, i)
#define SME __arm_locally_streaming __arm_new("za")

/* rows <= 32 (one or two x panels) against npan weight panels; int32 results, row-major */
SME static void product32(const int8_t *xp, int rows, const int8_t *wp, int npan, int K, int32_t *out, int ldo) {
    const svbool_t pt = svptrue_b8(), ps = svptrue_b32();
    const svcount_t pc = svptrue_c8();
    const long P = 16L * K; /* bytes per panel */
    int p = 0;
    if (rows > 16) {
        const int r2 = rows - 16;
        for (; p + 2 <= npan; p += 2) {
            const int8_t *x0 = xp, *x1 = xp + P, *w0 = wp + p * P, *w1 = w0 + P;
            svzero_za();
            for (long k = 0; k < P; k += 256) {
                const svint8x4_t a = svld1_s8_x4(pc, x0 + k), b = svld1_s8_x4(pc, x1 + k);
                const svint8x4_t c = svld1_s8_x4(pc, w0 + k), d = svld1_s8_x4(pc, w1 + k);
#define S(i) svmopa_za32_s8_m(0, pt, pt, X4(a, i), X4(c, i)); svmopa_za32_s8_m(1, pt, pt, X4(a, i), X4(d, i)); \
             svmopa_za32_s8_m(2, pt, pt, X4(b, i), X4(c, i)); svmopa_za32_s8_m(3, pt, pt, X4(b, i), X4(d, i));
                S(0) S(1) S(2) S(3)
#undef S
            }
            int32_t *o = out + p * 16;
            for (int r = 0; r < 16; r++) {
                svst1_hor_za32(0, r, ps, o + (long)r * ldo);
                svst1_hor_za32(1, r, ps, o + (long)r * ldo + 16);
            }
            o += 16L * ldo;
            for (int r = 0; r < r2; r++) {
                svst1_hor_za32(2, r, ps, o + (long)r * ldo);
                svst1_hor_za32(3, r, ps, o + (long)r * ldo + 16);
            }
        }
        for (; p < npan; p++) {
            const int8_t *x0 = xp, *x1 = xp + P, *w0 = wp + p * P;
            svzero_za();
            for (long k = 0; k < P; k += 256) {
                const svint8x4_t a = svld1_s8_x4(pc, x0 + k), b = svld1_s8_x4(pc, x1 + k), c = svld1_s8_x4(pc, w0 + k);
#define S(i) svmopa_za32_s8_m(0, pt, pt, X4(a, i), X4(c, i)); svmopa_za32_s8_m(2, pt, pt, X4(b, i), X4(c, i));
                S(0) S(1) S(2) S(3)
#undef S
            }
            int32_t *o = out + p * 16;
            for (int r = 0; r < 16; r++) svst1_hor_za32(0, r, ps, o + (long)r * ldo);
            for (int r = 0; r < r2; r++) svst1_hor_za32(2, r, ps, o + (long)(16 + r) * ldo);
        }
        return;
    }
    for (; p + 4 <= npan; p += 4) {
        const int8_t *w0 = wp + p * P, *w1 = w0 + P, *w2 = w1 + P, *w3 = w2 + P;
        svzero_za();
        for (long k = 0; k < P; k += 256) {
            const svint8x4_t a = svld1_s8_x4(pc, xp + k);
            const svint8x4_t c = svld1_s8_x4(pc, w0 + k), d = svld1_s8_x4(pc, w1 + k);
            const svint8x4_t e = svld1_s8_x4(pc, w2 + k), f = svld1_s8_x4(pc, w3 + k);
#define S(i) svmopa_za32_s8_m(0, pt, pt, X4(a, i), X4(c, i)); svmopa_za32_s8_m(1, pt, pt, X4(a, i), X4(d, i)); \
             svmopa_za32_s8_m(2, pt, pt, X4(a, i), X4(e, i)); svmopa_za32_s8_m(3, pt, pt, X4(a, i), X4(f, i));
            S(0) S(1) S(2) S(3)
#undef S
        }
        int32_t *o = out + p * 16;
        for (int r = 0; r < rows; r++) {
            svst1_hor_za32(0, r, ps, o + (long)r * ldo);
            svst1_hor_za32(1, r, ps, o + (long)r * ldo + 16);
            svst1_hor_za32(2, r, ps, o + (long)r * ldo + 32);
            svst1_hor_za32(3, r, ps, o + (long)r * ldo + 48);
        }
    }
    for (; p < npan; p++) {
        const int8_t *w0 = wp + p * P;
        svzero_za();
        for (long k = 0; k < P; k += 256) {
            const svint8x4_t a = svld1_s8_x4(pc, xp + k), c = svld1_s8_x4(pc, w0 + k);
#define S(i) svmopa_za32_s8_m(0, pt, pt, X4(a, i), X4(c, i));
            S(0) S(1) S(2) S(3)
#undef S
        }
        for (int r = 0; r < rows; r++) svst1_hor_za32(0, r, ps, out + p * 16 + (long)r * ldo);
    }
}

/* row-major int8 weights -> panels, through the tiles (a 16 x 16 transpose of 32-bit words) */
SME static void pack_panels(const int8_t *w, int npan, int K, int8_t *out) {
    const svcount_t pc = svptrue_c32();
    const svbool_t ps = svptrue_b32();
    for (int p = 0; p < npan; p++, w += 16L * K, out += 16L * K) {
        long k = 0;
        for (; k + 256 <= K; k += 256) {
            for (int r = 0; r < 16; r += 1) {
                const svint32x4_t v = svld1_s32_x4(pc, (const int32_t *)(w + (long)r * K + k));
                svwrite_hor_za32_s32_m(0, r, ps, svget4_s32(v, 0));
                svwrite_hor_za32_s32_m(1, r, ps, svget4_s32(v, 1));
                svwrite_hor_za32_s32_m(2, r, ps, svget4_s32(v, 2));
                svwrite_hor_za32_s32_m(3, r, ps, svget4_s32(v, 3));
            }
            int32_t *o = (int32_t *)(out + 16 * k);
            for (int c = 0; c < 16; c += 4) svst1_s32_x4(pc, o + 16 * c, svread_ver_za32_s32_vg4(0, c));
            for (int c = 0; c < 16; c += 4) svst1_s32_x4(pc, o + 256 + 16 * c, svread_ver_za32_s32_vg4(1, c));
            for (int c = 0; c < 16; c += 4) svst1_s32_x4(pc, o + 512 + 16 * c, svread_ver_za32_s32_vg4(2, c));
            for (int c = 0; c < 16; c += 4) svst1_s32_x4(pc, o + 768 + 16 * c, svread_ver_za32_s32_vg4(3, c));
        }
        for (; k < K; k += 64) { /* the last words of a row may be fewer than 16 */
            const int words = K - k < 64 ? (int)(K - k) / 4 : 16;
            const svbool_t pw = svwhilelt_b32_s32(0, words);
            for (int r = 0; r < 16; r++) svld1_hor_za32(0, r, pw, (const int32_t *)(w + (long)r * K + k));
            for (int c = 0; c < words; c += 4) svst1_s32_x4(pc, (int32_t *)(out + 16 * k) + 16 * c, svread_ver_za32_s32_vg4(0, c));
        }
    }
}

/* scores: nq query panels [64][16 t], nk key panels [64][16 s] -> out[q panel][s][16 t], i ascending from 0 as the scalar loop */
SME void tstt_sme_scores(const float *qp, int nq, const float *kp, int nk, float *out) {
    const svcount_t pc = svptrue_c32();
    const svbool_t pt = svptrue_b32();
#define F(v, i) svget4_f32(v, i)
    for (int q = 0; q < nq; q++, qp += 1024, out += (long)nk * 256) {
        int s = 0;
        for (; s + 4 <= nk; s += 4) {
            const float *k0 = kp + s * 1024, *k1 = k0 + 1024, *k2 = k1 + 1024, *k3 = k2 + 1024;
            svzero_za();
            for (int i = 0; i < 1024; i += 64) {
                const svfloat32x4_t a = svld1_f32_x4(pc, qp + i);
                const svfloat32x4_t b = svld1_f32_x4(pc, k0 + i), c = svld1_f32_x4(pc, k1 + i);
                const svfloat32x4_t d = svld1_f32_x4(pc, k2 + i), e = svld1_f32_x4(pc, k3 + i);
#define S(j) svmopa_za32_f32_m(0, pt, pt, F(b, j), F(a, j)); svmopa_za32_f32_m(1, pt, pt, F(c, j), F(a, j)); \
             svmopa_za32_f32_m(2, pt, pt, F(d, j), F(a, j)); svmopa_za32_f32_m(3, pt, pt, F(e, j), F(a, j));
                S(0) S(1) S(2) S(3)
#undef S
            }
            float *o = out + (long)s * 256;
            for (int r = 0; r < 16; r += 4) svst1_f32_x4(pc, o + 16 * r, svread_hor_za32_f32_vg4(0, r));
            for (int r = 0; r < 16; r += 4) svst1_f32_x4(pc, o + 256 + 16 * r, svread_hor_za32_f32_vg4(1, r));
            for (int r = 0; r < 16; r += 4) svst1_f32_x4(pc, o + 512 + 16 * r, svread_hor_za32_f32_vg4(2, r));
            for (int r = 0; r < 16; r += 4) svst1_f32_x4(pc, o + 768 + 16 * r, svread_hor_za32_f32_vg4(3, r));
        }
        for (; s < nk; s++) {
            const float *k0 = kp + s * 1024;
            svzero_za();
            for (int i = 0; i < 1024; i += 64) {
                const svfloat32x4_t a = svld1_f32_x4(pc, qp + i), b = svld1_f32_x4(pc, k0 + i);
#define S(j) svmopa_za32_f32_m(0, pt, pt, F(b, j), F(a, j));
                S(0) S(1) S(2) S(3)
#undef S
            }
            float *o = out + (long)s * 256;
            for (int r = 0; r < 16; r += 4) svst1_f32_x4(pc, o + 16 * r, svread_hor_za32_f32_vg4(0, r));
        }
    }
}

/* out[16 t][64] = sum over s ascending of a[s][t] * v[s][0..63] */
SME void tstt_sme_mix(const float *ap, int n, const float *v, size_t ldv, float *out) {
    const svcount_t pc = svptrue_c32();
    const svbool_t pt = svptrue_b32();
    svzero_za();
    for (int s = 0; s < n; s++) {
        const svfloat32_t a = svld1_f32(pt, ap + 16L * s);
        const svfloat32x4_t b = svld1_f32_x4(pc, v + (long)s * ldv);
        svmopa_za32_f32_m(0, pt, pt, a, F(b, 0));
        svmopa_za32_f32_m(1, pt, pt, a, F(b, 1));
        svmopa_za32_f32_m(2, pt, pt, a, F(b, 2));
        svmopa_za32_f32_m(3, pt, pt, a, F(b, 3));
    }
    for (int r = 0; r < 16; r++) {
        svst1_hor_za32(0, r, pt, out + 64 * r);
        svst1_hor_za32(1, r, pt, out + 64 * r + 16);
        svst1_hor_za32(2, r, pt, out + 64 * r + 32);
        svst1_hor_za32(3, r, pt, out + 64 * r + 48);
    }
}

/* f32 product in the summation order of dot_f32: four lane sums (k mod 4), one per tile.
 * xp [K][16 rows], wp [K][16 cols]; out[4 lanes][16 rows][16 cols] */
SME void tstt_sme_product4(const float *xp, const float *wp, int K, float *out) {
    const svcount_t pc = svptrue_c32();
    const svbool_t pt = svptrue_b32();
    svzero_za();
    for (long k = 0; k < 16L * K; k += 64) {
        const svfloat32x4_t a = svld1_f32_x4(pc, xp + k), b = svld1_f32_x4(pc, wp + k);
        svmopa_za32_f32_m(0, pt, pt, F(a, 0), F(b, 0));
        svmopa_za32_f32_m(1, pt, pt, F(a, 1), F(b, 1));
        svmopa_za32_f32_m(2, pt, pt, F(a, 2), F(b, 2));
        svmopa_za32_f32_m(3, pt, pt, F(a, 3), F(b, 3));
    }
    for (int r = 0; r < 16; r += 4) svst1_f32_x4(pc, out + 16 * r, svread_hor_za32_f32_vg4(0, r));
    for (int r = 0; r < 16; r += 4) svst1_f32_x4(pc, out + 256 + 16 * r, svread_hor_za32_f32_vg4(1, r));
    for (int r = 0; r < 16; r += 4) svst1_f32_x4(pc, out + 512 + 16 * r, svread_hor_za32_f32_vg4(2, r));
    for (int r = 0; r < 16; r += 4) svst1_f32_x4(pc, out + 768 + 16 * r, svread_hor_za32_f32_vg4(3, r));
}

/* ------------------------------------------------------------------ the table */
static size_t panel_bytes(int K) { return (size_t)16 * K; }
/* 16 rows of 16 bytes, seen as 32-bit words: transposed four rows at a time */
static void pack_x(const int8_t *x, int rows, int K, void *out) {
    static const int8_t zero[TSTT_PANEL_MAX_K];
    const int8_t *r[16];
    int8_t *o = (int8_t *)out;
    for (int i = 0; i < 16; i++) r[i] = i < rows ? x + (size_t)i * K : zero;
    for (int k = 0; k < K; k += 16, o += 256)
        for (int g = 0; g < 4; g++) {
            const int32x4_t a = vreinterpretq_s32_s8(vld1q_s8(r[4 * g] + k)), b = vreinterpretq_s32_s8(vld1q_s8(r[4 * g + 1] + k));
            const int32x4_t c = vreinterpretq_s32_s8(vld1q_s8(r[4 * g + 2] + k)), d = vreinterpretq_s32_s8(vld1q_s8(r[4 * g + 3] + k));
            const int64x2_t t0 = vreinterpretq_s64_s32(vtrn1q_s32(a, b)), t1 = vreinterpretq_s64_s32(vtrn2q_s32(a, b));
            const int64x2_t t2 = vreinterpretq_s64_s32(vtrn1q_s32(c, d)), t3 = vreinterpretq_s64_s32(vtrn2q_s32(c, d));
            vst1q_s8(o + 16 * g, vreinterpretq_s8_s64(vtrn1q_s64(t0, t2)));
            vst1q_s8(o + 64 + 16 * g, vreinterpretq_s8_s64(vtrn1q_s64(t1, t3)));
            vst1q_s8(o + 128 + 16 * g, vreinterpretq_s8_s64(vtrn2q_s64(t0, t2)));
            vst1q_s8(o + 192 + 16 * g, vreinterpretq_s8_s64(vtrn2q_s64(t1, t3)));
        }
}
static void pack_w(const int8_t *w, int npan, int K, void *out) { pack_panels(w, npan, K, (int8_t *)out); }
static void product(const void *xp, int rows, const void *wp, int npan, int K, int32_t *out, int ldo) {
    for (int r = 0; r < rows; r += 32)
        product32((const int8_t *)xp + (size_t)r * K, rows - r < 32 ? rows - r : 32, (const int8_t *)wp, npan, K, out + (size_t)r * ldo, ldo);
}
const tstt_panels tstt_panels_sme = {"sme2", 16, 3, 256, panel_bytes, panel_bytes, pack_x, pack_w, product, panel_finish};
