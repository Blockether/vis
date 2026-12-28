/* Exact int8 matrix products in packed panels (panels.h) with smmla (FEAT_I8MM), 32 products per instruction. For CPUs
 * that run smmla as fast as sdot. With sdot, panels are not faster than kernels_arm64_sdot.c, so they have no table.
 *
 * A tile has 12 rows x 8 columns: 24 sums, 4 weight registers and the activation.
 *   weights: 16 columns = two halves of 8 columns, [K/8][8 columns][8 bytes].
 *   activations: [K/8][12 rows][8 bytes].
 * K is cut into blocks of at most 2048: 24 KB of activations and 16 KB of weights per tile fit in 64 KB. */
#include "panels.h"

#if defined(__ARM_NEON) && defined(__ARM_FEATURE_MATMUL_INT8)
#if defined(__GNUC__) && !defined(__clang__)
#pragma GCC optimize("no-schedule-insns") /* GCC 13 moves the loads up before it assigns registers, and sums spill */
#endif
#include <arm_neon.h>
#include "panels_finish.h"

#define PANELS_KC 2048 /* largest K block */
#define PANELS_AHEAD 1024 /* bytes of prefetch while the weights are packed */
#if defined(__APPLE__)
#define PANELS_LINE 128
#else
#define PANELS_LINE 64
#endif
#define MR 12
#define PANEL_INLINE static inline __attribute__((always_inline))
#define PANEL_NOINLINE static __attribute__((noinline))

static size_t x_bytes(int K) { return (size_t)MR * (size_t)K; }
static size_t w_bytes(int K) { return (size_t)16 * (size_t)K; }

/* one vector of results: replace or add */
PANEL_INLINE void put(int32_t *o, int32x4_t v, int add) { vst1q_s32(o, add ? vaddq_s32(vld1q_s32(o), v) : v); }

/* ------------------------------------------------------------------ tiles: 2 rows x 2 columns x 8 per instruction */
#define UNIT 8 /* bytes of one row that stay together in a panel */

/* two rows of 16 bytes -> their first and their second 8 bytes, d0 and d1 */
PANEL_INLINE void zip8(const int8_t *a, const int8_t *b, int8_t *d0, int8_t *d1) {
    const int64x2_t p = vreinterpretq_s64_s8(vld1q_s8(a)), q = vreinterpretq_s64_s8(vld1q_s8(b));
    vst1q_s8(d0, vreinterpretq_s8_s64(vzip1q_s64(p, q)));
    vst1q_s8(d1, vreinterpretq_s8_s64(vzip2q_s64(p, q)));
}
/* rows r .. r + 3 of a panel with `rows` rows per unit, 16 bytes of K */
PANEL_INLINE void pack4(const int8_t *const *s, int k, int r, int rows, int8_t *d) {
    d += r * UNIT;
    zip8(s[r] + k, s[r + 1] + k, d, d + rows * UNIT);
    zip8(s[r + 2] + k, s[r + 3] + k, d + 16, d + rows * UNIT + 16);
}

/* sums of the rows 2 i and 2 i + 1 */
#define ZERO4(i) int32x4_t a##i = vdupq_n_s32(0), b##i = a##i, c##i = a##i, d##i = a##i;
#define WEIGHTS4(w)                                                                                                    \
    const int8x16_t w0 = vld1q_s8(w), w1 = vld1q_s8((w) + 16), w2 = vld1q_s8((w) + 32), w3 = vld1q_s8((w) + 48)
#define MUL4(i, at) do {                                                                                               \
    const int8x16_t v = vld1q_s8(at);                                                                                  \
    a##i = vmmlaq_s32(a##i, v, w0), b##i = vmmlaq_s32(b##i, v, w1);                                                    \
    c##i = vmmlaq_s32(c##i, v, w2), d##i = vmmlaq_s32(d##i, v, w3);                                                    \
} while (0)
#define PUT4(i, o) put2(a##i, b##i, c##i, d##i, (o) + 2 * (i) * ldo, ldo, add)
PANEL_INLINE void put2(int32x4_t a, int32x4_t b, int32x4_t c, int32x4_t d, int32_t *o, ptrdiff_t ldo, int add) {
    const int64x2_t p = vreinterpretq_s64_s32(a), q = vreinterpretq_s64_s32(b);
    const int64x2_t r = vreinterpretq_s64_s32(c), s = vreinterpretq_s64_s32(d);
    put(o, vreinterpretq_s32_s64(vzip1q_s64(p, q)), add);
    put(o + 4, vreinterpretq_s32_s64(vzip1q_s64(r, s)), add);
    put(o + ldo, vreinterpretq_s32_s64(vzip2q_s64(p, q)), add);
    put(o + ldo + 4, vreinterpretq_s32_s64(vzip2q_s64(r, s)), add);
}

PANEL_NOINLINE void tile_12x8(const int8_t *xp, const int8_t *wp, int K, int32_t *out, ptrdiff_t ldo, int add) {
    ZERO4(0) ZERO4(1) ZERO4(2) ZERO4(3) ZERO4(4) ZERO4(5)
#define STEP(x, w) do {                                                                                                \
    WEIGHTS4(w); MUL4(0, x); MUL4(1, (x) + 16); MUL4(2, (x) + 32);                                                     \
    MUL4(3, (x) + 48); MUL4(4, (x) + 64); MUL4(5, (x) + 80);                                                           \
} while (0)
    for (int k = K; k > 0; k -= 16, xp += 192, wp += 128) { STEP(xp, wp); STEP(xp + 96, wp + 64); }
#undef STEP
    PUT4(0, out); PUT4(1, out); PUT4(2, out); PUT4(3, out); PUT4(4, out); PUT4(5, out);
}
PANEL_NOINLINE void tile_8x8(const int8_t *xp, const int8_t *wp, int K, int32_t *out, ptrdiff_t ldo, int add) {
    ZERO4(0) ZERO4(1) ZERO4(2) ZERO4(3)
#define STEP(x, w) do { WEIGHTS4(w); MUL4(0, x); MUL4(1, (x) + 16); MUL4(2, (x) + 32); MUL4(3, (x) + 48); } while (0)
    for (int k = K; k > 0; k -= 16, xp += 192, wp += 128) { STEP(xp, wp); STEP(xp + 96, wp + 64); }
#undef STEP
    PUT4(0, out); PUT4(1, out); PUT4(2, out); PUT4(3, out);
}
/* 4 rows x both halves of a weight panel; the second half is `half` bytes after the first */
PANEL_NOINLINE void tile_4x16(const int8_t *xp, const int8_t *wp, size_t half, int K, int32_t *out, ptrdiff_t ldo,
                              int add) {
    ZERO4(0) ZERO4(1) ZERO4(2) ZERO4(3)
    for (int k = K; k > 0; k -= 8, xp += 96, wp += 64) {
        const int8x16_t x0 = vld1q_s8(xp), x1 = vld1q_s8(xp + 16);
        const int8_t *v = wp + half;
#define COL2(s, at0, at1) do {                                                                                         \
    const int8x16_t w = vld1q_s8(at0), u = vld1q_s8(at1);                                                              \
    s##0 = vmmlaq_s32(s##0, x0, w), s##1 = vmmlaq_s32(s##1, x1, w);                                                    \
    s##2 = vmmlaq_s32(s##2, x0, u), s##3 = vmmlaq_s32(s##3, x1, u);                                                    \
} while (0)
        COL2(a, wp, v); COL2(b, wp + 16, v + 16); COL2(c, wp + 32, v + 32); COL2(d, wp + 48, v + 48);
#undef COL2
    }
    PUT4(0, out); PUT4(1, out);
    put2(a2, b2, c2, d2, out + 8, ldo, add);
    put2(a3, b3, c3, d3, out + 8 + 2 * ldo, ldo, add);
}
/* ------------------------------------------------------------------ packing and product */
static void pack_x(const int8_t *x, int rows, int K, void *out) {
    static const int8_t zero[TSTT_PANEL_MAX_K];
    const int8_t *s[MR];
    int8_t *d = (int8_t *)out;
    for (int r = 0; r < MR; r++) s[r] = r < rows ? x + (size_t)r * (size_t)K : zero;
    for (int k = 0; k < K; k += 16, d += 16 * MR) {
        pack4(s, k, 0, MR, d); pack4(s, k, 4, MR, d); pack4(s, k, 8, MR, d);
    }
}

/* The rows are contiguous in the model file. Four rows per pass keep the number of read streams small, and the prefetch
 * goes on into the four rows of the next pass, because each stream is only K bytes long. */
static void pack_w(const int8_t *w, int npan, int K, void *out) {
    int8_t *half = (int8_t *)out;
    for (int h = 0; h < 2 * npan; h++, half += (size_t)8 * (size_t)K)
        for (int r0 = 0; r0 < 8; r0 += 4, w += (size_t)4 * (size_t)K) {
            const int8_t *s[4];
            int8_t *d = half + r0 * UNIT;
            for (int r = 0; r < 4; r++) s[r] = w + (size_t)r * (size_t)K;
            for (int k = 0; k < K; k += 16, d += 128) {
                if (!(k & (PANELS_LINE - 1))) {
                    const size_t at = (size_t)k + PANELS_AHEAD + (k + PANELS_AHEAD < K ? 0 : (size_t)3 * (size_t)K);
                    __builtin_prefetch(s[0] + at); __builtin_prefetch(s[1] + at);
                    __builtin_prefetch(s[2] + at); __builtin_prefetch(s[3] + at);
                }
                pack4(s, k, 0, 8, d);
            }
        }
}

/* one activation panel (rows <= 12) x one weight panel, K block [k0, k0 + kc) */
PANEL_INLINE void tile_row(const int8_t *xp, int rows, const int8_t *wp, int K, int kc, int32_t *out, ptrdiff_t ldo,
                           int add) {
    const size_t half = (size_t)8 * (size_t)K;
    int32_t t[MR * 16];
    const int full = rows == 4 || rows == 8 || rows == 12;
    int32_t *o = full ? out : t;
    const ptrdiff_t ld = full ? ldo : 16;
    const int ad = full && add;
    if (rows > 8) tile_12x8(xp, wp, kc, o, ld, ad), tile_12x8(xp, wp + half, kc, o + 8, ld, ad);
    else if (rows > 4) tile_8x8(xp, wp, kc, o, ld, ad), tile_8x8(xp, wp + half, kc, o + 8, ld, ad);
    else tile_4x16(xp, wp, half, kc, o, ld, ad);
    if (full) return;
    for (int r = 0; r < rows; r++)
        for (int c = 0; c < 16; c += 4) put(out + r * ldo + c, vld1q_s32(t + 16 * r + c), add);
}

static void product(const void *xp, int rows, const void *wp, int npan, int K, int32_t *out, int ldo) {
    const int8_t *x = (const int8_t *)xp, *w = (const int8_t *)wp;
    const int blocks = (K + PANELS_KC - 1) / PANELS_KC, kb = ((K + blocks - 1) / blocks + 15) & ~15;
    for (int p0 = 0; p0 < npan; p0 += 4) {
        const int p1 = p0 + 4 < npan ? p0 + 4 : npan;
        for (int k = 0; k < K; k += kb) {
            const int kc = K - k < kb ? K - k : kb;
            for (int m = 0; m < rows; m += MR) {
                const int8_t *xk = x + (size_t)m * (size_t)K + (size_t)MR * (size_t)k;
                for (int p = p0; p < p1; p++)
                    tile_row(xk, rows - m < MR ? rows - m : MR, w + (size_t)p * w_bytes(K) + (size_t)8 * (size_t)k, K,
                             kc, out + (ptrdiff_t)m * ldo + 16 * p, ldo, k > 0);
            }
        }
    }
}

/* with fewer than 48 rows, kernels_arm64_i8mm.c is faster: it reads row-major weights */
extern const tstt_panels tstt_panels_i8mm;
const tstt_panels tstt_panels_i8mm = {"i8mm", MR, 48, 64, x_bytes, w_bytes, pack_x, pack_w, product, panel_finish};
#else
typedef int tstt_arm64_i8mm_panels_unused;
#endif
