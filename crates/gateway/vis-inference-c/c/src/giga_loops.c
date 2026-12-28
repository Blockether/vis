/* Float loops of the GigaAM encoder (giga_loops.h), compiled once per instruction set. */
#include "giga_loops.h"
#include <math.h>
#include <string.h>
#include "simd.h"

/* Every table gives the same bits as the plain C loops that it replaces, compiled for the oldest CPU of the target. So
 * products and sums stay apart on x86, also where the CPU could fuse them, and on Arm the compiler decides as in C.
 * Only the activations of the tables with TSTT_HALF differ: they work in half precision. */
#if defined(__clang__) && defined(__x86_64__)
#pragma STDC FP_CONTRACT OFF
#endif

/* vw: the widest float vector of the target, VW lanes */
#if defined(TSTT_X86_256)
#if defined(__AVX512F__)
#define VW 16
#define VX(op) _mm512_##op
typedef __m512 vw;
typedef __m512i vwi;
#define vw_from_bits _mm512_castsi512_ps
#else
#define VW 8
#define VX(op) _mm256_##op
typedef __m256 vw;
typedef __m256i vwi;
#define vw_from_bits _mm256_castsi256_ps
#endif
#define vw_set1 VX(set1_ps)
#define vw_load VX(loadu_ps)
#define vw_store VX(storeu_ps)
#define vw_add VX(add_ps)
#define vw_sub VX(sub_ps)
#define vw_mul VX(mul_ps)
#define vw_div VX(div_ps)
#define vw_max VX(max_ps)
static inline vw vw_fma(vw acc, vw a, vw b) { return vw_add(acc, vw_mul(a, b)); }
static inline vw vw_fexp(vw x) { /* tstt_fexp */
    x = VX(min_ps)(vw_max(x, vw_set1(TSTT_EXP_LO)), vw_set1(TSTT_EXP_HI));
    const vw h = VX(or_ps)(vw_set1(0.5f), VX(and_ps)(vw_set1(-0.f), x));
    const vwi ni = VX(cvttps_epi32)(vw_fma(h, x, vw_set1(TSTT_LOG2E)));
    const vw n = VX(cvtepi32_ps)(ni);
    const vw r = vw_add(vw_mul(n, vw_set1(TSTT_EXP_C2)), vw_sub(x, vw_mul(n, vw_set1(TSTT_EXP_C1))));
    vw p = vw_set1(1.9875691500E-4f);
    p = vw_fma(vw_set1(1.3981999507E-3f), p, r);
    p = vw_fma(vw_set1(8.3334519073E-3f), p, r);
    p = vw_fma(vw_set1(4.1665795894E-2f), p, r);
    p = vw_fma(vw_set1(1.6666665459E-1f), p, r);
    p = vw_fma(vw_set1(5.0000001201E-1f), p, r);
    p = vw_add(vw_fma(r, vw_mul(p, r), r), vw_set1(1.f));
    return vw_mul(p, vw_from_bits(VX(slli_epi32)(VX(add_epi32)(ni, VX(set1_epi32)(127)), 23)));
}
#elif defined(__ARM_NEON) && !defined(TSTT_SCALAR_PATH)
#define VW 4
typedef vf vw;
static inline vw vw_fma(vw acc, vw a, vw b) { return acc + a * b; }
#define vw_fexp vf_exp
#else
#define VW 4
typedef vf vw;
#define vw_fma vf_fma
#define vw_fexp vf_exp
#endif
#if VW == 4
#define vw_set1 vf_set1
#define vw_load vf_load
#define vw_store vf_store
#define vw_add vf_add
#define vw_sub vf_sub
#define vw_mul vf_mul
#define vw_div vf_div
#define vw_max vf_max
#endif
#define VN(n) ((n) / VW) /* vectors for n floats */

#if defined(__clang__)
#define UNROLL _Pragma("unroll")
#elif defined(__GNUC__)
#define UNROLL _Pragma("GCC unroll 32")
#else
#define UNROLL
#endif

/* ------------------------------------------------------------------ activations */
#define SWISH_R 0.683202862739563f, 0.31602001190185547f, 0.012898006476461887f, 0.133248575988922f
#define SWISH_L 0.639521598815918f, 2.087040662765503f, 0.021007252857089043f, 0.2303316444158554f
#include "giga_exp.h"
static inline vw exp_plus_1(vw x) { return vw_add(vw_set1(1.f), vw_exp(vw_sub(vw_set1(0.f), x))); }
static inline vw swish(vw x, float a, float b, float c, float d) {
    const vw z = vw_fma(vw_set1(-b), vw_set1(a), x);
    return vw_add(vw_fma(vw_div(z, exp_plus_1(z)), vw_set1(-c), x), vw_set1(d));
}
static void swish_l(float *x, size_t n) { for (size_t i = 0; i < n; i += VW) vw_store(x + i, swish(vw_load(x + i), SWISH_L)); }
#ifdef TSTT_HALF
/* Twice as many lanes in half precision. The results go into 8-bit rows or through a gate, where 11 bits are enough:
 * 900 synthetic clips gave no more wrong words. The error stays below 0.3 % for values up to 200. Speech gives at most
 * 60, and loud noise 197. */
typedef float16x8_t vh;
#define vh_set1(v) vdupq_n_f16((float16_t)(v))
static inline vh vh_load(const float *x) { return vcvt_high_f16_f32(vcvt_f16_f32(vld1q_f32(x)), vld1q_f32(x + 4)); }
static inline void vh_store(float *x, vh v) {
    vst1q_f32(x, vcvt_f32_f16(vget_low_f16(v)));
    vst1q_f32(x + 4, vcvt_high_f32_f16(v));
}
/* 1 + e^-x. The clamp keeps 2^n a normal number. */
static inline vh vh_exp_plus_1(vh x) {
    const vh t = vminnmq_f16(vmaxnmq_f16(vnegq_f16(x), vh_set1(-9.7f)), vh_set1(10.3f));
    const vh n = vrndnq_f16(vmulq_f16(t, vh_set1(1.442695f)));
    const vh r = vfmsq_f16(vfmsq_f16(t, n, vh_set1(0.6933594f)), n, vh_set1(-2.12e-4f)); /* t - n ln 2 */
    vh p = vfmaq_f16(vh_set1(0.16666f), r, vh_set1(0.0416666f));
    p = vfmaq_f16(vh_set1(0.5f), p, r);
    p = vfmaq_f16(vh_set1(1.f), p, r);
    p = vfmaq_f16(vh_set1(1.f), p, r);
    const int16x8_t power = vshlq_n_s16(vaddq_s16(vcvtq_s16_f16(n), vdupq_n_s16(15)), 10);
    return vfmaq_f16(vh_set1(1.f), p, vreinterpretq_f16_s16(power));
}
static inline vh vh_swish(vh x, float a, float b, float c, float d) {
    const vh z = vfmaq_f16(vh_set1(-b), x, vh_set1(a));
    return vaddq_f16(vfmsq_f16(vdivq_f16(z, vh_exp_plus_1(z)), x, vh_set1(c)), vh_set1(d));
}
static void swish_r(float *x, size_t n) { for (size_t i = 0; i < n; i += 8) vh_store(x + i, vh_swish(vh_load(x + i), SWISH_R)); }
static void gate(float *x, const float *g, size_t n) {
    for (size_t i = 0; i < n; i += 8) vh_store(x + i, vdivq_f16(vh_load(x + i), vh_exp_plus_1(vh_load(g + i))));
}
static void swish_gate(float *y, const float *add, const float *g, size_t n) {
    for (size_t i = 0; i < n; i += 8) {
        const vh v = vdivq_f16(vaddq_f16(vh_load(y + i), vh_load(add + i)), vh_exp_plus_1(vh_load(g + i)));
        vh_store(y + i, vh_swish(v, SWISH_R));
    }
}
#else
static inline vw sigmoid(vw x) { return vw_div(vw_set1(1.f), exp_plus_1(x)); }
static void swish_r(float *x, size_t n) { for (size_t i = 0; i < n; i += VW) vw_store(x + i, swish(vw_load(x + i), SWISH_R)); }
static void gate(float *x, const float *g, size_t n) {
    for (size_t i = 0; i < n; i += VW) vw_store(x + i, vw_mul(vw_load(x + i), sigmoid(vw_load(g + i))));
}
static void swish_gate(float *y, const float *add, const float *g, size_t n) {
    for (size_t i = 0; i < n; i += VW) {
        const vw v = vw_mul(vw_add(vw_load(y + i), vw_load(add + i)), sigmoid(vw_load(g + i)));
        vw_store(y + i, swish(v, SWISH_R));
    }
}
#endif

/* ------------------------------------------------------------------ rows */
static void scale_add(float *y, const float *x, float s, size_t n) {
    const vw v = vw_set1(s);
    for (size_t i = 0; i < n; i += VW) vw_store(y + i, vw_fma(vw_load(y + i), v, vw_load(x + i)));
}
static void mul_add(float *y, const float *w, const float *x, size_t n) {
    for (size_t i = 0; i < n; i += VW) vw_store(y + i, vw_fma(vw_load(y + i), vw_load(w + i), vw_load(x + i)));
}
static void add_rows(float *y, const float *x, int rows, size_t ld, size_t n) {
    int r = 0;
    for (; r + 4 <= rows; r += 4, x += 4 * ld)
        for (size_t i = 0; i < n; i += VW) {
            const vw a = vw_add(vw_add(vw_load(y + i), vw_load(x + i)), vw_load(x + ld + i));
            vw_store(y + i, vw_add(vw_add(a, vw_load(x + 2 * ld + i)), vw_load(x + 3 * ld + i)));
        }
    for (; r < rows; r++, x += ld)
        for (size_t i = 0; i < n; i += VW) vw_store(y + i, vw_add(vw_load(y + i), vw_load(x + i)));
}
static void rope(float *x, const float *c, const float *s, int heads) {
    for (int h = 0; h < heads; h++, x += 64)
        for (int i = 0; i < 32; i++) {
            const float x0 = x[2 * i], x1 = x[2 * i + 1];
            x[2 * i] = x0 * c[i] - x1 * s[i];
            x[2 * i + 1] = x0 * s[i] + x1 * c[i];
        }
}
static inline float inverse_rms(const float *x, size_t n) {
    double s[8] = {0};
    for (size_t i = 0; i < n; i += 8)
        for (int k = 0; k < 8; k++) {
            const double v = x[i + k];
            s[k] += v * v;
        }
    const double sum = ((s[0] + s[1]) + (s[2] + s[3])) + ((s[4] + s[5]) + (s[6] + s[7]));
    return 1.f / sqrtf((float)(sum / (double)n) + 1e-6f);
}
static void rms(float *out, const float *in, const float *w, size_t n) {
    const vw s = vw_set1(inverse_rms(in, n));
    for (size_t i = 0; i < n; i += VW) vw_store(out + i, vw_mul(vw_mul(vw_load(in + i), s), vw_load(w + i)));
}
static void layer_out(float *h, const float *res, const float *w, const float *film, size_t n) {
    for (size_t i = 0; i < n; i += VW) {
        const vw r = vw_load(res + i);
        vw_store(h + i, vw_fma(r, vw_set1(0.25f), vw_sub(vw_load(h + i), r)));
    }
    rms(h, h, w, n);
    if (!film) return;
    for (size_t i = 0; i < n; i += VW)
        vw_store(h + i, vw_fma(vw_load(film + n + i), vw_load(h + i), vw_add(vw_set1(1.f), vw_load(film + i))));
}
static int argmax(const float *x, int n) {
    float m = x[0];
    int i = 0;
    if (n >= 4 * VW) {
        vw a[4];
        for (int k = 0; k < 4; k++) a[k] = vw_load(x + k * VW);
        for (i = 4 * VW; i + 4 * VW <= n; i += 4 * VW)
            UNROLL for (int k = 0; k < 4; k++) a[k] = vw_max(a[k], vw_load(x + i + k * VW));
        float t[VW];
        vw_store(t, vw_max(vw_max(a[0], a[1]), vw_max(a[2], a[3])));
        for (int k = 0; k < VW; k++) m = t[k] > m ? t[k] : m;
    }
    for (; i < n; i++) m = x[i] > m ? x[i] : m;
    for (i = 0; i < n; i++) if (x[i] == m) return i;
    return 0;
}

/* ------------------------------------------------------------------ front end */
/* out[c] = sum over i of x[i] * tab[i * ld + c], c < 32: each product is rounded, then added in order */
static void dot32(const float *x, int n, const float *tab, int ld, float *out) {
    vw a[VN(32)];
    UNROLL for (int k = 0; k < VN(32); k++) a[k] = vw_set1(0.f);
    for (int i = 0; i < n; i++, tab += ld) {
        const vw v = vw_set1(x[i]);
        UNROLL for (int k = 0; k < VN(32); k++) a[k] = vw_add(a[k], vw_mul(v, vw_load(tab + k * VW)));
    }
    UNROLL for (int k = 0; k < VN(32); k++) vw_store(out + k * VW, a[k]);
}
static void mel(const float *audio, const float *window, const float *dft, const float *fb, int t0, int t1, float *out) {
    for (int t = t0; t < t1; t++) {
        const float *s = audio + (size_t)t * 160;
        float x[320], sp[384], power[161], *o = out + (size_t)t * 64;
        for (int n = 0; n < 320; n++) x[n] = s[n] * window[n];
        for (int b = 0; b < 384; b += 32) dot32(x, 320, dft + b, 384, sp + b);
        for (int k = 0; k < 161; k++) power[k] = sp[k] * sp[k] + sp[192 + k] * sp[192 + k];
        for (int b = 0; b < 64; b += 32) dot32(power, 161, fb + b, 64, o + b);
        for (int b = 0; b < 64; b++) o[b] = logf(o[b] < 1e-9f ? 1e-9f : o[b] > 1e9f ? 1e9f : o[b]);
    }
}

static void conv1(const float *mel, int before, const float *w, const float *b, float *out) {
    for (int f = 0; f < 64; f++) {
        vw o[VN(16)];
        UNROLL for (int l = 0; l < VN(16); l++) o[l] = vw_load(b + l * VW);
        for (int t = 0; t < 3; t++)
            for (int i = 0; t >= 2 - before && i < 3; i++) {
                if (f + i < 1 || f + i > 64) continue;
                const vw x = vw_set1(mel[(t - 2) * 64 + f + i - 1]);
                const float *tap = w + (3 * t + i) * 16;
                UNROLL for (int l = 0; l < VN(16); l++) o[l] = vw_fma(o[l], x, vw_load(tap + l * VW));
            }
        UNROLL for (int l = 0; l < VN(16); l++) vw_store(out + f * 16 + l * VW, o[l]);
    }
    swish_r(out, 64 * 16);
}

/* ------------------------------------------------------------------ attention */
#if defined(__ARM_NEON) && !defined(TSTT_SCALAR_PATH)
static inline void transpose4(vf *a, vf *b, vf *c, vf *d) {
    const float32x4x2_t ab = vtrnq_f32(*a, *b), cd = vtrnq_f32(*c, *d);
    *a = vcombine_f32(vget_low_f32(ab.val[0]), vget_low_f32(cd.val[0]));
    *b = vcombine_f32(vget_low_f32(ab.val[1]), vget_low_f32(cd.val[1]));
    *c = vcombine_f32(vget_high_f32(ab.val[0]), vget_high_f32(cd.val[0]));
    *d = vcombine_f32(vget_high_f32(ab.val[1]), vget_high_f32(cd.val[1]));
}
#elif defined(TSTT_X86_256)
static inline void transpose4(vf *a, vf *b, vf *c, vf *d) { _MM_TRANSPOSE4_PS(*a, *b, *c, *d); }
#else
static inline void transpose4(vf *a, vf *b, vf *c, vf *d) {
    float t[4][4];
    vf *v[4] = {a, b, c, d};
    for (int i = 0; i < 4; i++) vf_store(t[i], *v[i]);
    for (int i = 0; i < 4; i++) {
        const float r[4] = {t[0][i], t[1][i], t[2][i], t[3][i]};
        *v[i] = vf_load(r);
    }
}
#endif
static void pack(const float *x, size_t ld, int rows, int n, float *out) {
    static const float zero[4];
    for (int g = 0; g < 16; g += 4) {
        const float *r[4];
        int step[4]; /* 0 for a missing row */
        for (int i = 0; i < 4; i++) step[i] = g + i < rows, r[i] = step[i] ? x + (size_t)(g + i) * ld : zero;
        for (int k = 0; k < n; k += 4) {
            vf a = vf_load(r[0] + k * step[0]), b = vf_load(r[1] + k * step[1]);
            vf c = vf_load(r[2] + k * step[2]), d = vf_load(r[3] + k * step[3]);
            transpose4(&a, &b, &c, &d);
            vf_store(out + 16 * k + g, a);
            vf_store(out + 16 * (k + 1) + g, b);
            vf_store(out + 16 * (k + 2) + g, c);
            vf_store(out + 16 * (k + 3) + g, d);
        }
    }
}
/* Keys per tile of scores and queries per tile of mix: 16 of 32 registers on NEON and AVX-512, 8 of 16 on AVX2 */
#if VW == 16
#define KEYS 16
#define QUERIES 4
#else
#define KEYS 4
#define QUERIES 1
#endif
static void scores(const float *qp, int nq, const float *kp, int nk, float *out) {
    for (int p = 0; p < nq; p++, qp += 1024)
        for (int s = 0; s < 16 * nk; s += KEYS, out += 16 * KEYS) {
            const float *q = qp, *k = kp + (size_t)(s / 16) * 1024 + s % 16;
            vw a[KEYS * VN(16)];
            UNROLL for (int i = 0; i < KEYS * VN(16); i++) a[i] = vw_set1(0.f);
            for (int i = 0; i < 64; i++, q += 16, k += 16)
                UNROLL for (int j = 0; j < KEYS; j++) {
                    const vw v = vw_set1(k[j]);
                    UNROLL for (int l = 0; l < VN(16); l++) a[j * VN(16) + l] = vw_fma(a[j * VN(16) + l], v, vw_load(q + l * VW));
                }
            UNROLL for (int i = 0; i < KEYS * VN(16); i++) vw_store(out + i * VW, a[i]);
        }
}
static void softmax(float *s, int n, const int *begin) {
    const int first = begin ? begin[0] : 0, all = begin ? begin[15] : 0; /* from key `all` on, every query takes part */
    vw top[VN(16)], sum[VN(16)];
    memset(s, 0, sizeof(float) * 16 * (size_t)first);
    for (int k = first; k < all; k++)
        for (int t = 0; t < 16; t++) if (k < begin[t]) s[16 * k + t] = -1e30f;
    for (int l = 0; l < VN(16); l++) top[l] = vw_set1(-1e30f), sum[l] = vw_set1(0.f);
    for (int k = first; k < n; k++)
        for (int l = 0; l < VN(16); l++) top[l] = vw_max(top[l], vw_load(s + 16 * k + l * VW));
    for (int k = first; k < n; k++) {
        float *r = s + 16 * k;
        for (int l = 0; l < VN(16); l++) vw_store(r + l * VW, vw_fexp(vw_sub(vw_load(r + l * VW), top[l])));
        if (k < all) for (int t = 0; t < 16; t++) if (k < begin[t]) r[t] = 0.f;
        for (int l = 0; l < VN(16); l++) sum[l] = vw_add(sum[l], vw_load(r + l * VW));
    }
    for (int l = 0; l < VN(16); l++) sum[l] = vw_div(vw_set1(1.f), sum[l]);
    for (int k = first; k < n; k++)
        for (int l = 0; l < VN(16); l++) vw_store(s + 16 * k + l * VW, vw_mul(vw_load(s + 16 * k + l * VW), sum[l]));
}
static void mix(const float *a, int n, const float *v, size_t ld, float *out) {
    for (int t = 0; t < 16; t += QUERIES, a += QUERIES, out += 64 * QUERIES) {
        vw o[QUERIES * VN(64)];
        UNROLL for (int l = 0; l < QUERIES * VN(64); l++) o[l] = vw_set1(0.f);
        for (int s = 0; s < n; s++) {
            const float *r = v + (size_t)s * ld;
            UNROLL for (int q = 0; q < QUERIES; q++) {
                const vw w = vw_set1(a[16 * s + q]);
                UNROLL for (int l = 0; l < VN(64); l++) o[q * VN(64) + l] = vw_fma(o[q * VN(64) + l], w, vw_load(r + l * VW));
            }
        }
        UNROLL for (int l = 0; l < QUERIES * VN(64); l++) vw_store(out + l * VW, o[l]);
    }
}

#define GIGA_ROWS mel, conv1, swish_r, swish_l, gate, swish_gate, scale_add, mul_add, add_rows, rope, rms, layer_out
#if VW == 16
#define LOOPS_NAME "avx512"
#elif defined(TSTT_HALF)
#define LOOPS_NAME "fp16"
#else
#define LOOPS_NAME TSTT_SIMD_NAME
#endif
const giga_loops GIGA_LOOPS_NAME = {LOOPS_NAME, 1, GIGA_ROWS, pack, scores, softmax, mix, argmax, NULL};
#ifdef TSTT_SME
void tstt_sme_scores(const float *q, int nq, const float *k, int nk, float *out);
void tstt_sme_mix(const float *a, int n, const float *v, size_t ld, float *out);
void tstt_sme_product4(const float *x, const float *w, int K, float *out);
const giga_loops tstt_giga_loops_sme = {"sme2", 8, GIGA_ROWS, pack, tstt_sme_scores, softmax,
                                        tstt_sme_mix, argmax, tstt_sme_product4};
#endif
