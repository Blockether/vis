/* x86-64 int8 products in packed panels (tstt_panels). Compiled once per instruction set, TSTT_PNAME is the table:
 *   -mavx512f -mavx512bw -mavx512vl -mavx512vnni   vpdpbusd on zmm, tiles of 14 rows x 32 columns
 *   -mavx2 -mfma                                   vpmaddwd on ymm, tiles of 4 rows x 16 columns
 * There is no AVX-VNNI table: kernels_x86_vnni.c already does 2 vpdpbusd per cycle, and packing eats the rest.
 *
 * A panel holds 4 consecutive k of each row or column side by side (one "step"), so a tile broadcasts 4 bytes of a
 * row of x and multiplies them with whole vectors of columns. No horizontal sums, and the panel of W stays in L1
 * while all rows of x pass by.
 *
 * AVX-512: vpdpbusd wants an unsigned and a signed operand. W is stored as w + 128, so
 *   sum x * w = sum x * (w + 128) - 128 * sum x: one correction per row, computed by pack_x.
 *
 * AVX2: vpmaddubsw would need the signs of x moved into w for every single product, and it saturates otherwise.
 * Winograd's inner product needs half the multiplications instead. For each pair of k:
 *   (x0 + w1) * (x1 + w0) = x0 * w0 + x1 * w1 + x0 * x1 + w0 * w1
 * The last two terms depend on one side only: pack_x and pack_w sum them once per row and per column. The sums
 * x + w need 9 bits, so both sides are stored as int16. A vpmaddwd lane is at most 2 * 254 * 254, and 1024 steps
 * (K = 4096) stay below 2^27. */
#include <immintrin.h>
#include <string.h>
#include "panels.h"

#if defined(__AVX512F__) && defined(__AVX512VNNI__)
typedef __m512i vec;
#define VL 16   /* int32 lanes of a vector */
#define VP 2    /* weight panels of a full tile */
#define MR 14
#define KC 640  /* k per pass: the sub-panels of W and x of one tile fit in 32 KB of L1 */
#define XB 1    /* bytes per element of a packed x, W */
#define WB 1
#define v_load(p) _mm512_loadu_si512(p)
#define v_store(p, a) _mm512_storeu_si512(p, a)
#define v_set1(a) _mm512_set1_epi32(a)
#define v_dot(acc, u, s) _mm512_dpbusd_epi32(acc, u, s)
typedef __m512 vecf;
#define v_float(p) _mm512_cvtepi32_ps(v_load(p))
#define v_loadf(p) _mm512_loadu_ps(p)
#define v_storef(p, a) _mm512_storeu_ps(p, a)
#define v_set1f(a) _mm512_set1_ps(a)
#define v_mulf(a, b) _mm512_mul_ps(a, b)
#define v_fma(a, b, c) _mm512_fmadd_ps(a, b, c)
#elif defined(__AVX2__)
typedef __m256i vec;
#define VL 8
#define VP 1
#define MR 4
#define KC 640
#define XB 2
#define WB 2
#define v_load(p) _mm256_loadu_si256((const __m256i *)(p))
#define v_store(p, a) _mm256_storeu_si256((__m256i *)(p), a)
#define v_set1(a) _mm256_set1_epi32(a)
typedef __m256 vecf;
#define v_float(p) _mm256_cvtepi32_ps(v_load(p))
#define v_loadf(p) _mm256_loadu_ps(p)
#define v_storef(p, a) _mm256_storeu_ps(p, a)
#define v_set1f(a) _mm256_set1_ps(a)
#define v_mulf(a, b) _mm256_mul_ps(a, b)
#define v_fma(a, b, c) _mm256_fmadd_ps(a, b, c)
#else
#error "compile this file with the flags of one of the two tables"
#endif

/* A packed panel starts with the int32 corrections of its rows (x) or of its columns (W, AVX2 only). */
#define HEAD 64
#define WHEAD (VL == 8 ? HEAD : 0)

static inline int32_t rd32(const uint8_t *p) {
    int32_t v;
    memcpy(&v, p, 4);
    return v;
}
static size_t x_bytes(int K) { /* the last store of pack_x may reach 8 bytes past the steps */
    return (HEAD + (size_t)MR * XB * (size_t)K + 8 + 63) & ~(size_t)63;
}
static size_t w_bytes(int K) { return WHEAD + (size_t)16 * WB * (size_t)K; }

/* ------------------------------------------------------------------ tiles
 * R rows x C vectors of columns (C = 1 or 2). w0, w1: the steps of vector 0 and 1. With cx (first pass over k) the
 * sums start at the corrections, without it they continue from out. */
#define ROWS_1(F) F(0)
#define ROWS_2(F) ROWS_1(F) F(1)
#define ROWS_3(F) ROWS_2(F) F(2)
#define ROWS_4(F) ROWS_3(F) F(3)
#define ROWS_5(F) ROWS_4(F) F(4)
#define ROWS_6(F) ROWS_5(F) F(5)
#define ROWS_7(F) ROWS_6(F) F(6)
#define ROWS_8(F) ROWS_7(F) F(7)
#define ROWS_9(F) ROWS_8(F) F(8)
#define ROWS_10(F) ROWS_9(F) F(9)
#define ROWS_11(F) ROWS_10(F) F(10)
#define ROWS_12(F) ROWS_11(F) F(11)
#define ROWS_13(F) ROWS_12(F) F(12)
#define ROWS_14(F) ROWS_13(F) F(13)

#define DECL_1(r) vec a##r;
#define DECL_2(r) vec a##r, b##r;
#define NEXT_1(r) a##r = v_load(out + (r) * ldo);
#define NEXT_2(r) NEXT_1(r) b##r = v_load(out + (r) * ldo + VL);
#define STORE_1(r) v_store(out + (r) * ldo, a##r);
#define STORE_2(r) STORE_1(r) v_store(out + (r) * ldo + VL, b##r);

#if VL == 8
/* vbroadcastss, not the vpbroadcastd that compilers choose: on Zen 3 that one also takes a vector pipe, and all
 * four are full here. */
static inline vec spread(const uint8_t *p) {
    vec v;
    __asm__("vbroadcastss %1, %0" : "=x"(v) : "m"(*(const uint8_t(*)[4])p));
    return v;
}
#define FIRST_2(r) a##r = _mm256_add_epi32(v_load(cw), v_set1(rd32(cx + 4 * (r))));                                    \
    b##r = _mm256_add_epi32(v_load(cw + 32), v_set1(rd32(cx + 4 * (r))));
#define PAIR(acc, i) _mm256_add_epi32(acc, _mm256_madd_epi16(_mm256_add_epi16(p, w##i), _mm256_add_epi16(q, w##i##q)))
#define LOADS_2 const vec w0 = v_load(w), w0q = v_load(w + 32), w1 = v_load(w + 64), w1q = v_load(w + 96);
#define STEP_2(r) {                                                                                                    \
    const vec p = spread(x + 8 * (r)), q = spread(x + 8 * (r) + 4);                                                    \
    a##r = PAIR(a##r, 0);                                                                                              \
    b##r = PAIR(b##r, 1);                                                                                              \
}
/* two steps per round: the loop counters cost a slot of the four that Skylake issues per cycle */
#define ROUND 2
#define REPEAT(body) body body
#else
#define FIRST_1(r) a##r = v_set1(rd32(cx + 4 * (r)));
#define FIRST_2(r) a##r = b##r = v_set1(rd32(cx + 4 * (r)));
#define LOADS_1 const vec w0 = v_load(w);
#define LOADS_2 const vec w0 = v_load(w), w1 = v_load(w + next);
#define STEP_1(r) a##r = v_dot(a##r, w0, v_set1(rd32(x + 4 * (r))));
#define STEP_2(r) {                                                                                                    \
    const vec p = v_set1(rd32(x + 4 * (r)));                                                                           \
    a##r = v_dot(a##r, w0, p);                                                                                         \
    b##r = v_dot(b##r, w1, p);                                                                                         \
}
#define ROUND 1
#define REPEAT(body) body
#endif

/* next: distance in bytes from the first to the second vector of columns. steps: a multiple of 4. */
typedef void (*tile_fn)(const uint8_t *x, const uint8_t *w, size_t next, int steps, const uint8_t *cx,
                        const uint8_t *cw, int32_t *out, size_t ldo);
#define TILE(R, C)                                                                                                     \
static void tile_##R##x##C(const uint8_t *x, const uint8_t *w, size_t next, int steps, const uint8_t *cx,              \
                           const uint8_t *cw, int32_t *out, size_t ldo) {                                              \
    ROWS_##R(DECL_##C)                                                                                                 \
    (void)next, (void)cw, (void)ldo;                                                                                   \
    if (cx) { ROWS_##R(FIRST_##C) }                                                                                    \
    else { ROWS_##R(NEXT_##C) }                                                                                        \
    do {                                                                                                               \
        REPEAT({ LOADS_##C ROWS_##R(STEP_##C) x += 4 * MR * XB; w += 64 * WB; })                                       \
    } while (steps -= ROUND);                                                                                          \
    ROWS_##R(STORE_##C)                                                                                                \
}
TILE(1, 2) TILE(2, 2) TILE(3, 2) TILE(4, 2)
#if MR == 14
TILE(5, 2) TILE(6, 2) TILE(7, 2) TILE(8, 2) TILE(9, 2) TILE(10, 2) TILE(11, 2) TILE(12, 2) TILE(13, 2) TILE(14, 2)
TILE(1, 1) TILE(2, 1) TILE(3, 1) TILE(4, 1) TILE(5, 1) TILE(6, 1) TILE(7, 1) TILE(8, 1) TILE(9, 1) TILE(10, 1)
TILE(11, 1) TILE(12, 1) TILE(13, 1) TILE(14, 1)
#define LIST(C) {tile_1x##C, tile_2x##C, tile_3x##C, tile_4x##C, tile_5x##C, tile_6x##C, tile_7x##C, tile_8x##C,       \
                 tile_9x##C, tile_10x##C, tile_11x##C, tile_12x##C, tile_13x##C, tile_14x##C}
static const tile_fn tiles[VP][MR] = {LIST(1), LIST(2)};
#else
static const tile_fn tiles[VP][MR] = {{tile_1x2, tile_2x2, tile_3x2, tile_4x2}};
#endif

static void product(const void *xp, int rows, const void *wp, int npan, int K, int32_t *out, int ldo) {
    const size_t xs = x_bytes(K), ws = w_bytes(K), next = VP == 2 ? ws : 32;
    const int passes = (K + KC - 1) / KC, kc = ((K + passes - 1) / passes + 15) & ~15;
    for (int k = 0; k < K; k += kc) {
        const int steps = (K - k < kc ? K - k : kc) / 4;
        for (int p = 0; p < npan; p += VP) {
            const uint8_t *w = (const uint8_t *)wp + (size_t)p * ws;
            const tile_fn *tile = tiles[npan - p < VP ? 0 : VP - 1];
            for (int r = 0; r < rows; r += MR) {
                const uint8_t *x = (const uint8_t *)xp + (size_t)(r / MR) * xs;
                const int n = rows - r < MR ? rows - r : MR;
                tile[n - 1](x + HEAD + (size_t)k * MR * XB, w + WHEAD + (size_t)k * 16 * WB, next, steps,
                            k ? NULL : x, w, out + (size_t)r * (size_t)ldo + 16 * p, (size_t)ldo);
            }
        }
    }
}

/* ------------------------------------------------------------------ packing
 * Transpose of 4-byte groups, 16 bytes of k at a time: load 4 (8) rows apart into the 128-bit lanes of a vector, then
 * two rounds of unpack inside the lanes. */
#if VL == 16
/* 4 steps of 16 rows, s[r] = 16 bytes of row r; o[i] = step i */
static inline void turn16(const __m128i s[16], __m512i o[4]) {
    __m512i z[4];
    for (int i = 0; i < 4; i++) {
        z[i] = _mm512_inserti32x4(_mm512_castsi128_si512(s[i]), s[i + 4], 1);
        z[i] = _mm512_inserti32x4(z[i], s[i + 8], 2);
        z[i] = _mm512_inserti32x4(z[i], s[i + 12], 3);
    }
    const __m512i a = _mm512_unpacklo_epi32(z[0], z[1]), b = _mm512_unpackhi_epi32(z[0], z[1]);
    const __m512i c = _mm512_unpacklo_epi32(z[2], z[3]), d = _mm512_unpackhi_epi32(z[2], z[3]);
    o[0] = _mm512_unpacklo_epi64(a, c);
    o[1] = _mm512_unpackhi_epi64(a, c);
    o[2] = _mm512_unpacklo_epi64(b, d);
    o[3] = _mm512_unpackhi_epi64(b, d);
}
static void pack_x(const int8_t *x, int rows, int K, void *out) {
    uint8_t *o = (uint8_t *)out;
    const __m512i ones = _mm512_set1_epi8(1);
    __m512i sum = _mm512_setzero_si512(), t[4];
    __m128i s[16];
    for (int r = 0; r < 16; r++) s[r] = _mm_setzero_si128();
    for (int k = 0; k < K; k += 16) {
        for (int r = 0; r < rows; r++) s[r] = _mm_loadu_si128((const __m128i *)(x + (size_t)r * (size_t)K + k));
        turn16(s, t);
        for (int i = 0; i < 4; i++) { /* 56 bytes count, the next store overwrites the other 8 */
            v_store(o + HEAD + (k / 4 + i) * 4 * MR, t[i]);
            sum = v_dot(sum, ones, t[i]);
        }
    }
    v_store(o, _mm512_sub_epi32(_mm512_setzero_si512(), _mm512_slli_epi32(sum, 7)));
}
static void pack_w(const int8_t *w, int npan, int K, void *out) {
    uint8_t *o = (uint8_t *)out;
    const __m512i flip = _mm512_set1_epi8((char)0x80);
    for (int p = 0; p < npan; p++, w += (size_t)16 * (size_t)K)
        for (int k = 0; k < K; k += 16, o += 256) {
            __m128i s[16];
            __m512i t[4];
            for (int r = 0; r < 16; r++) s[r] = _mm_loadu_si128((const __m128i *)(w + (size_t)r * (size_t)K + k));
            turn16(s, t);
            for (int i = 0; i < 4; i++) v_store(o + 64 * i, _mm512_xor_si512(t[i], flip));
        }
}
#else
/* 4 steps of 8 rows, s[r] = 16 bytes of row r; o[i] = step i */
static inline void turn8(const __m128i s[8], __m256i o[4]) {
    __m256i z[4];
    for (int i = 0; i < 4; i++) z[i] = _mm256_inserti128_si256(_mm256_castsi128_si256(s[i]), s[i + 4], 1);
    const __m256i a = _mm256_unpacklo_epi32(z[0], z[1]), b = _mm256_unpackhi_epi32(z[0], z[1]);
    const __m256i c = _mm256_unpacklo_epi32(z[2], z[3]), d = _mm256_unpackhi_epi32(z[2], z[3]);
    o[0] = _mm256_unpacklo_epi64(a, c);
    o[1] = _mm256_unpackhi_epi64(a, c);
    o[2] = _mm256_unpacklo_epi64(b, d);
    o[3] = _mm256_unpackhi_epi64(b, d);
}
/* the bytes k + 0, k + 2 (even) or k + 1, k + 3 (odd) of each 4-byte group as int16 */
static inline __m256i even16(__m256i v) { return _mm256_srai_epi16(_mm256_slli_epi16(v, 8), 8); }
static inline __m256i odd16(__m256i v) { return _mm256_srai_epi16(v, 8); }
static void pack_x(const int8_t *x, int rows, int K, void *out) {
    uint8_t *o = (uint8_t *)out;
    __m256i sum = _mm256_setzero_si256(), t[4];
    __m128i s[8];
    for (int r = 0; r < 8; r++) s[r] = _mm_setzero_si128();
    for (int k = 0; k < K; k += 16) {
        for (int r = 0; r < rows; r++) s[r] = _mm_loadu_si128((const __m128i *)(x + (size_t)r * (size_t)K + k));
        turn8(s, t);
        for (int i = 0; i < 4; i++) { /* per row: its two even bytes, then its two odd bytes */
            const __m256i e = even16(t[i]), d = odd16(t[i]);
            const __m128i e4 = _mm256_castsi256_si128(e), d4 = _mm256_castsi256_si128(d);
            _mm_storeu_si128((__m128i *)(o + HEAD + (k / 4 + i) * 32), _mm_unpacklo_epi32(e4, d4));
            _mm_storeu_si128((__m128i *)(o + HEAD + (k / 4 + i) * 32 + 16), _mm_unpackhi_epi32(e4, d4));
            sum = _mm256_sub_epi32(sum, _mm256_madd_epi16(e, d));
        }
    }
    v_store(o, sum);
}
static void pack_w(const int8_t *w, int npan, int K, void *out) {
    uint8_t *o = (uint8_t *)out;
    for (int p = 0; p < npan; p++, w += (size_t)16 * (size_t)K, o += w_bytes(K))
        for (int h = 0; h < 2; h++) { /* columns 0-7, 8-15 */
            const int8_t *row = w + (size_t)h * 8 * (size_t)K;
            __m256i sum = _mm256_setzero_si256();
            for (int k = 0; k < K; k += 16) {
                __m128i s[8];
                __m256i t[4];
                for (int r = 0; r < 8; r++) s[r] = _mm_loadu_si128((const __m128i *)(row + (size_t)r * (size_t)K + k));
                turn8(s, t);
                for (int i = 0; i < 4; i++) { /* the odd bytes first: they meet the even bytes of x */
                    const __m256i d = odd16(t[i]), e = even16(t[i]);
                    uint8_t *q = o + WHEAD + (size_t)(k / 4 + i) * 128 + 64 * h;
                    v_store(q, d);
                    v_store(q + 32, e);
                    sum = _mm256_sub_epi32(sum, _mm256_madd_epi16(d, e));
                }
            }
            v_store(o + 32 * h, sum);
        }
}
#endif

/* The same operations per element as the plain kernels, on wider vectors. */
static void finish(const int32_t *sum, int n, const float *s, const float *bias, float xs, float *y) {
    const vecf x = v_set1f(xs), zero = v_set1f(0.f);
    for (int i = 0; i < n; i += VL)
        v_storef(y + i, v_fma(v_mulf(v_float(sum + i), v_loadf(s + i)), x, bias ? v_loadf(bias + i) : zero));
}

/* The fewest rows that pay for packing W. AVX-512 replaces the AVX2 kernel (or AVX-VNNI: from 8 rows), the AVX2 panels
 * replace the same instructions without panels. */
#define MIN_ROWS (VL == 16 ? 4 : 32)
#define WAIT 64

extern const tstt_panels TSTT_PNAME;
const tstt_panels TSTT_PNAME = {VL == 16 ? "avx512-vnni" : "avx2", MR, MIN_ROWS, WAIT, x_bytes, w_bytes,
                                pack_x, pack_w, product, finish};
