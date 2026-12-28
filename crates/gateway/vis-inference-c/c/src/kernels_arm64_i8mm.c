/* int8 GEMM with smmla (FEAT_I8MM), compiled once with -march=armv8.2-a+dotprod+i8mm. The weights stay row-major, only
 * the activations are packed. smmla multiplies 2 rows of 8 bytes by 2 rows of 8 bytes: 32 products per instruction.
 * Same results as tstt_gemm_q8_sdot bit for bit: the integer sums are exact and the float operations are the same. */
#include "internal.h"

#if defined(__ARM_NEON) && defined(__ARM_FEATURE_MATMUL_INT8) && !defined(TSTT_SCALAR)
#if defined(__GNUC__) && !defined(__clang__)
#pragma GCC optimize("no-schedule-insns") /* GCC 13 moves the loads up before it assigns registers, and sums spill */
#endif
#include <arm_neon.h>

#define I8MM_AI static inline __attribute__((always_inline))
#define I8MM_AHEAD 1024 /* bytes of prefetch in each weight row */
#if defined(__APPLE__)
#define I8MM_LINE 128
#else
#define I8MM_LINE 64
#endif

extern void tstt_gemm_q8_sdot(const mat_t *W, const float *bias, const int8_t *X, const float *xs, int M, float *Y,
                              int n0, int n1);
void tstt_gemm_q8_i8mm(const mat_t *W, const float *bias, const int8_t *X, const float *xs, int M, float *Y,
                       int n0, int n1);

/* 16 bytes of two rows -> their first (lo) and their second (hi) 8 bytes */
I8MM_AI int64x2_t load(const int8_t *p) { return vreinterpretq_s64_s8(vld1q_s8(p)); }
I8MM_AI int8x16_t lo(int64x2_t a, int64x2_t b) { return vreinterpretq_s8_s64(vzip1q_s64(a, b)); }
I8MM_AI int8x16_t hi(int64x2_t a, int64x2_t b) { return vreinterpretq_s8_s64(vzip2q_s64(a, b)); }

/* 8 rows -> [K/8][8 rows][8 bytes] */
static void pack_x8(const int8_t *x, int K, int8_t *d) {
    for (int k = 0; k < K; k += 16, d += 128)
        for (int r = 0; r < 8; r += 2) {
            const int64x2_t a = load(x + (size_t)r * (size_t)K + k), b = load(x + (size_t)(r + 1) * (size_t)K + k);
            vst1q_s8(d + 8 * r, lo(a, b));
            vst1q_s8(d + 8 * r + 64, hi(a, b));
        }
}

I8MM_AI void row4(int64x2_t a, int64x2_t b, int odd, float32x4_t s, float32x4_t bias, float xs, float *y) {
    const int64x2_t v = odd ? vzip2q_s64(a, b) : vzip1q_s64(a, b);
    vst1q_f32(y, vfmaq_n_f32(bias, vmulq_f32(vcvtq_f32_s32(vreinterpretq_s32_s64(v)), s), xs));
}
/* two rows of 8 results: a..d hold the 2 x 2 sums of the column pairs */
I8MM_AI void rows2(int32x4_t a, int32x4_t b, int32x4_t c, int32x4_t d, const float *s, const float *bias,
                   const float *xs, float *y, size_t ldy) {
    const int64x2_t p = vreinterpretq_s64_s32(a), q = vreinterpretq_s64_s32(b);
    const int64x2_t r = vreinterpretq_s64_s32(c), t = vreinterpretq_s64_s32(d);
    const float32x4_t s0 = vld1q_f32(s), s1 = vld1q_f32(s + 4);
    const float32x4_t b0 = bias ? vld1q_f32(bias) : vdupq_n_f32(0.f);
    const float32x4_t b1 = bias ? vld1q_f32(bias + 4) : vdupq_n_f32(0.f);
    row4(p, q, 0, s0, b0, xs[0], y);
    row4(r, t, 0, s1, b1, xs[0], y + 4);
    row4(p, q, 1, s0, b0, xs[1], y + ldy);
    row4(r, t, 1, s1, b1, xs[1], y + ldy + 4);
}

#define ZERO4(i) int32x4_t a##i = vdupq_n_s32(0), b##i = a##i, c##i = a##i, d##i = a##i;
#define PAIR(j) /* the weight rows 2 j and 2 j + 1 */                                                                  \
    const int64x2_t p##j = load(p + (j) * k2), q##j = load(q + (j) * k2);                                              \
    const int8x16_t lo##j = lo(p##j, q##j), hi##j = hi(p##j, q##j)
#define MUL4(i, at, h) do {                                                                                            \
    const int8x16_t x = vld1q_s8(at);                                                                                  \
    a##i = vmmlaq_s32(a##i, x, h##0), b##i = vmmlaq_s32(b##i, x, h##1);                                      \
    c##i = vmmlaq_s32(c##i, x, h##2), d##i = vmmlaq_s32(d##i, x, h##3);                                      \
} while (0)

/* 8 packed rows x the 8 weight rows at w: 16 sums, 8 weight registers, 1 activation register */
static __attribute__((noinline)) void tile_8x8(const int8_t *xp, const int8_t *w, int K, const float *s,
                                               const float *bias, const float *xs, float *y, size_t ldy) {
    const size_t k1 = (size_t)K, k2 = 2 * k1;
    const int8_t *p = w, *q = w + k1; /* rows 0, 2, 4, 6 and 1, 3, 5, 7 */
    ZERO4(0) ZERO4(1) ZERO4(2) ZERO4(3)
    for (int k = 0; k < K; k += 16, p += 16, q += 16, xp += 128) {
        if (!(k & (I8MM_LINE - 1))) { /* at the end of the rows go on with the next 8 rows */
            const int8_t *f = p + I8MM_AHEAD + (k + I8MM_AHEAD < K ? 0 : 7 * k1);
            __builtin_prefetch(f); __builtin_prefetch(f + k1);
            __builtin_prefetch(f + k2); __builtin_prefetch(f + k2 + k1);
            f += 2 * k2;
            __builtin_prefetch(f); __builtin_prefetch(f + k1);
            __builtin_prefetch(f + k2); __builtin_prefetch(f + k2 + k1);
        }
        PAIR(0); PAIR(1); PAIR(2); PAIR(3);
        MUL4(0, xp, lo); MUL4(1, xp + 16, lo); MUL4(2, xp + 32, lo); MUL4(3, xp + 48, lo);
        MUL4(0, xp + 64, hi); MUL4(1, xp + 80, hi); MUL4(2, xp + 96, hi); MUL4(3, xp + 112, hi);
    }
    rows2(a0, b0, c0, d0, s, bias, xs, y, ldy);
    rows2(a1, b1, c1, d1, s, bias, xs + 2, y + 2 * ldy, ldy);
    rows2(a2, b2, c2, d2, s, bias, xs + 4, y + 4 * ldy, ldy);
    rows2(a3, b3, c3, d3, s, bias, xs + 6, y + 6 * ldy, ldy);
}

void tstt_gemm_q8_i8mm(const mat_t *W, const float *bias, const int8_t *X, const float *xs, int M, float *Y,
                       int n0, int n1) {
    const int K = W->K, N = W->N, nend = n0 + ((n1 - n0) & ~7);
    int m = 0;
    if (W->G == K && K <= 4096) {
        int8_t xb[32768]; /* 8 to 64 packed rows */
        const int fit = (int)sizeof xb / K & ~7, mb = fit > 64 ? 64 : fit;
        int nb = 32768 / K & ~7; /* weight rows that stay in the first cache level */
        if (nb < 16) nb = 16;
        for (int b; m + 8 <= M; m += b) {
            b = (M - m) & ~7;
            if (b > mb) b = mb;
            for (int r = 0; r < b; r += 8) pack_x8(X + (size_t)(m + r) * (size_t)K, K, xb + (size_t)r * (size_t)K);
            for (int p = n0; p < nend; p += nb)
                for (int r = 0; r < b; r += 8)
                    for (int n = p; n < nend && n < p + nb; n += 8)
                        tile_8x8(xb + (size_t)r * (size_t)K, W->q + (size_t)n * (size_t)K, K, W->s + n,
                                 bias ? bias + n : NULL, xs + m + r, Y + (size_t)(m + r) * (size_t)N + n, (size_t)N);
        }
        if (m && nend < n1) tstt_gemm_q8_sdot(W, bias, X, xs, m, Y, nend, n1);
    }
    if (m < M) tstt_gemm_q8_sdot(W, bias, X + (size_t)m * (size_t)K, xs + m, M - m, Y + (size_t)m * (size_t)N, n0, n1);
}
#else
typedef int tstt_arm64_i8mm_unused;
#endif
