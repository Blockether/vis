/* x86-64 AVX-VNNI int8 GEMMs (gemm_q8 and gemm_q8u, compiled once with -mavx2 -mfma -mavxvnni).
 * Attached to tstt_kernels_vnni while reusing all AVX2 elementwise/f32/quantize/conv/q4/lstm kernels from kernels_avx2. */
#include "internal.h"

#if defined(__AVXVNNI__) && !defined(TSTT_SCALAR)
#include "simd.h"

#if defined(__GNUC__) || defined(__clang__)
#define VNNI_AI static inline __attribute__((always_inline))
#else
#define VNNI_AI static inline
#endif
#if defined(__clang__)
#define VNNI_UNROLL _Pragma("unroll")
#elif defined(__GNUC__) && __GNUC__ >= 8
#define VNNI_UNROLL _Pragma("GCC unroll 32")
#else
#define VNNI_UNROLL
#endif

VNNI_AI __m128i x86_hsum4(__m256i a, __m256i b, __m256i c, __m256i d) {
    const __m256i t = _mm256_hadd_epi32(_mm256_hadd_epi32(a, b), _mm256_hadd_epi32(c, d));
    return _mm_add_epi32(_mm256_castsi256_si128(t), _mm256_extracti128_si256(t, 1));
}
VNNI_AI __m256i x86_load(const int8_t *p, int full) {
    return full ? _mm256_loadu_si256((const __m256i *)p) : _mm256_zextsi128_si256(_mm_loadu_si128((const __m128i *)p));
}

static float dot_q_vnni(const int8_t *x, const int8_t *w, const float *ws, int K, int G) {
    float acc = 0.f;
    for (int g = 0; g < K / G; g++) {
        vi a = vi_zero();
        for (int k = g * G; k < (g + 1) * G; k += 16) a = vi_dot(a, vb_load(x + k), vb_load(w + k));
        acc += (float)vi_sum(a) * ws[g];
    }
    return acc;
}

VNNI_AI void tile_q8_vnni(const int8_t *x, int K, const int8_t *w, const float *ws, const float *xs, const float *bias,
                          float *y, int ldy, const int MR, const int NR) {
    __m256i c[8];
    VNNI_UNROLL
    for (int i = 0; i < MR * NR; i++) c[i] = _mm256_setzero_si256();
    for (int k = 0; k < K; k += 32) {
        const int full = k + 32 <= K;
        __m256i a[2], ua[2];
        VNNI_UNROLL
        for (int i = 0; i < MR; i++) a[i] = x86_load(x + (size_t)i * K + k, full), ua[i] = _mm256_abs_epi8(a[i]);
        VNNI_UNROLL
        for (int j = 0; j < NR; j++) {
            const __m256i b = x86_load(w + (size_t)j * K + k, full);
            VNNI_UNROLL
            for (int i = 0; i < MR; i++)
                c[i * NR + j] = _mm256_dpbusd_avx_epi32(c[i * NR + j], ua[i], _mm256_sign_epi8(b, a[i]));
        }
    }
    VNNI_UNROLL
    for (int j = 0; j < NR; j += 4) {
        const vf wsv = vf_load(ws + j), bv = bias ? vf_load(bias + j) : vf_zero();
        VNNI_UNROLL
        for (int i = 0; i < MR; i++) {
            const vf t = vf_mul(vi_to_vf(x86_hsum4(c[i * NR + j], c[i * NR + j + 1], c[i * NR + j + 2], c[i * NR + j + 3])), wsv);
            vf_store(y + (size_t)i * ldy + j, vf_fma_s(bv, t, xs[i]));
        }
    }
}

#define VNNI_ROWS(MR, NR) do {                                                                                         \
    const int8_t *x = X + (size_t)m * K;                                                                               \
    float *y = Y + (size_t)m * N;                                                                                      \
    int n = n0;                                                                                                        \
    for (; n + (NR) <= n1; n += (NR))                                                                                  \
        tile_q8_vnni(x, K, W->q + (size_t)n * K, W->s + n, xs + m, bias ? bias + n : NULL, y + n, N, MR, NR);          \
    if ((NR) > 4)                                                                                                      \
        for (; n + 4 <= n1; n += 4)                                                                                    \
            tile_q8_vnni(x, K, W->q + (size_t)n * K, W->s + n, xs + m, bias ? bias + n : NULL, y + n, N, MR, 4);       \
    for (; n < n1; n++)                                                                                                \
        for (int i = 0; i < (MR); i++)                                                                                 \
            y[(size_t)i * N + n] = TSTT_FMAF(dot_q_vnni(x + (size_t)i * K, W->q + (size_t)n * K, W->s + n, K, K),      \
                                             xs[m + i], bias ? bias[n] : 0.f);                                         \
} while (0)

#ifndef TSTT_NO_Q4_GROUPED
extern void tstt_gemm_q8_grouped_avx2(const mat_t *W, const float *bias, const int8_t *X, const float *xs, int M, float *Y,
                                      int n0, int n1);
#endif

void tstt_gemm_q8_vnni(const mat_t *W, const float *bias, const int8_t *X, const float *xs, int M, float *Y, int n0, int n1) {
#ifndef TSTT_NO_Q4_GROUPED
    if (W->G != W->K) { tstt_gemm_q8_grouped_avx2(W, bias, X, xs, M, Y, n0, n1); return; }
#endif
    const int N = W->N, K = W->K;
    int m = 0;
    for (; m + 2 <= M; m += 2) VNNI_ROWS(2, 4);
    if (m < M) VNNI_ROWS(1, 8);
}

#ifndef Q8U_MR
#define Q8U_MR 3
#endif
#ifndef Q8U_NR
#define Q8U_NR 4
#endif
#ifndef Q8U_NR2
#define Q8U_NR2 4
#endif
#ifndef Q8U_NR1
#define Q8U_NR1 8
#endif
#define Q8U_NB 64

VNNI_AI void q8u_step(__m256i *c, const uint8_t *x, int K, const int8_t *w, int k, int full, const int MR, const int NR) {
    __m256i a[4];
    VNNI_UNROLL
    for (int i = 0; i < MR; i++)
        a[i] = full ? _mm256_loadu_si256((const __m256i *)(x + (size_t)i * K + k))
                    : _mm256_zextsi128_si256(_mm_loadu_si128((const __m128i *)(x + (size_t)i * K + k)));
    VNNI_UNROLL
    for (int j = 0; j < NR; j++) {
        const __m256i b = full ? _mm256_loadu_si256((const __m256i *)(w + (size_t)j * K + k))
                               : _mm256_zextsi128_si256(_mm_loadu_si128((const __m128i *)(w + (size_t)j * K + k)));
        VNNI_UNROLL
        for (int i = 0; i < MR; i++) c[i * NR + j] = _mm256_dpbusd_avx_epi32(c[i * NR + j], a[i], b);
    }
}

VNNI_AI void tile_q8u(const uint8_t *x, int K, const int8_t *w, const int32_t *wsum, const float *ws, const float *xs,
                      const float *bias, float *y, int ldy, const int MR, const int NR) {
    __m256i c[16];
    VNNI_UNROLL
    for (int i = 0; i < MR * NR; i++) c[i] = _mm256_setzero_si256();
    int k = 0;
    for (; k + 32 <= K; k += 32) q8u_step(c, x, K, w, k, 1, MR, NR);
    if (k < K) q8u_step(c, x, K, w, k, 0, MR, NR);
    VNNI_UNROLL
    for (int j = 0; j < NR; j += 4) {
        const vf wsv = vf_load(ws + j), bv = bias ? vf_load(bias + j) : vf_zero();
        const __m128i off = _mm_slli_epi32(_mm_loadu_si128((const __m128i *)(wsum + j)), 7);
        VNNI_UNROLL
        for (int i = 0; i < MR; i++) {
            const __m128i s = _mm_sub_epi32(x86_hsum4(c[i * NR + j], c[i * NR + j + 1], c[i * NR + j + 2], c[i * NR + j + 3]), off);
            vf_store(y + (size_t)i * ldy + j, vf_fma_s(bv, vf_mul(vi_to_vf(s), wsv), xs[i]));
        }
    }
}

#define Q8U_LD32(p) _mm256_loadu_si256((const __m256i *)(p))
#define Q8U_LD16(p) _mm256_zextsi128_si256(_mm_loadu_si128((const __m128i *)(p)))
#define Q8U_STEP34(LD, k) do {                                                                                         \
    const __m256i a0 = LD(x0 + (k)), a1 = LD(x1 + (k)), a2 = LD(x2 + (k));                                             \
    __m256i b = LD(w0 + (k));                                                                                          \
    c00 = _mm256_dpbusd_avx_epi32(c00, a0, b); c10 = _mm256_dpbusd_avx_epi32(c10, a1, b);                              \
    c20 = _mm256_dpbusd_avx_epi32(c20, a2, b);                                                                         \
    b = LD(w1 + (k));                                                                                                  \
    c01 = _mm256_dpbusd_avx_epi32(c01, a0, b); c11 = _mm256_dpbusd_avx_epi32(c11, a1, b);                              \
    c21 = _mm256_dpbusd_avx_epi32(c21, a2, b);                                                                         \
    b = LD(w2 + (k));                                                                                                  \
    c02 = _mm256_dpbusd_avx_epi32(c02, a0, b); c12 = _mm256_dpbusd_avx_epi32(c12, a1, b);                              \
    c22 = _mm256_dpbusd_avx_epi32(c22, a2, b);                                                                         \
    b = LD(w3 + (k));                                                                                                  \
    c03 = _mm256_dpbusd_avx_epi32(c03, a0, b); c13 = _mm256_dpbusd_avx_epi32(c13, a1, b);                              \
    c23 = _mm256_dpbusd_avx_epi32(c23, a2, b);                                                                         \
} while (0)

static void tile_q8u_3x4(const uint8_t *x, int K, const int8_t *w, const int32_t *wsum, const float *ws, const float *xs,
                         const float *bias, float *y, int ldy) {
    const uint8_t *x0 = x, *x1 = x + K, *x2 = x1 + K;
    const int8_t *w0 = w, *w1 = w + K, *w2 = w1 + K, *w3 = w2 + K;
    __m256i c00 = _mm256_setzero_si256(), c01 = c00, c02 = c00, c03 = c00, c10 = c00, c11 = c00, c12 = c00, c13 = c00;
    __m256i c20 = c00, c21 = c00, c22 = c00, c23 = c00;
    int k = 0;
#if defined(__GNUC__) && defined(__x86_64__) && !defined(TSTT_NO_ASM)
    __m256i acc[12];
    {
        const int64_t K32 = (int64_t)(K & ~31);
        int64_t kk = 0;
#define Q8U_ASM_STEP(LD, R)                                                                                            \
    LD " (%[x0],%[k]), %%" R "12\n\t" LD " (%[x1],%[k]), %%" R "13\n\t" LD " (%[x2],%[k]), %%" R "14\n\t"               \
    LD " (%[w0],%[k]), %%" R "15\n\t"                                                                                  \
    "%{vex%} vpdpbusd %%ymm15, %%ymm12, %%ymm0\n\t%{vex%} vpdpbusd %%ymm15, %%ymm13, %%ymm1\n\t"                       \
    "%{vex%} vpdpbusd %%ymm15, %%ymm14, %%ymm2\n\t"                                                                    \
    LD " (%[w1],%[k]), %%" R "15\n\t"                                                                                  \
    "%{vex%} vpdpbusd %%ymm15, %%ymm12, %%ymm3\n\t%{vex%} vpdpbusd %%ymm15, %%ymm13, %%ymm4\n\t"                       \
    "%{vex%} vpdpbusd %%ymm15, %%ymm14, %%ymm5\n\t"                                                                    \
    LD " (%[w2],%[k]), %%" R "15\n\t"                                                                                  \
    "%{vex%} vpdpbusd %%ymm15, %%ymm12, %%ymm6\n\t%{vex%} vpdpbusd %%ymm15, %%ymm13, %%ymm7\n\t"                       \
    "%{vex%} vpdpbusd %%ymm15, %%ymm14, %%ymm8\n\t"                                                                    \
    LD " (%[w3],%[k]), %%" R "15\n\t"                                                                                  \
    "%{vex%} vpdpbusd %%ymm15, %%ymm12, %%ymm9\n\t%{vex%} vpdpbusd %%ymm15, %%ymm13, %%ymm10\n\t"                      \
    "%{vex%} vpdpbusd %%ymm15, %%ymm14, %%ymm11\n\t"
        __asm__ volatile(
            "vpxor %%xmm0, %%xmm0, %%xmm0\n\tvpxor %%xmm1, %%xmm1, %%xmm1\n\tvpxor %%xmm2, %%xmm2, %%xmm2\n\t"
            "vpxor %%xmm3, %%xmm3, %%xmm3\n\tvpxor %%xmm4, %%xmm4, %%xmm4\n\tvpxor %%xmm5, %%xmm5, %%xmm5\n\t"
            "vpxor %%xmm6, %%xmm6, %%xmm6\n\tvpxor %%xmm7, %%xmm7, %%xmm7\n\tvpxor %%xmm8, %%xmm8, %%xmm8\n\t"
            "vpxor %%xmm9, %%xmm9, %%xmm9\n\tvpxor %%xmm10, %%xmm10, %%xmm10\n\tvpxor %%xmm11, %%xmm11, %%xmm11\n\t"
            "cmp %[kend], %[k]\n\tjae 2f\n\t1:\n\t"
            Q8U_ASM_STEP("vmovdqu", "ymm")
            "add $32, %[k]\n\tcmp %[kend], %[k]\n\tjb 1b\n\t2:\n\tcmp %[K], %[k]\n\tjae 3f\n\t"
            Q8U_ASM_STEP("vmovdqu", "xmm")
            "3:\n\t"
            "vmovdqu %%ymm0, 0(%[acc])\n\tvmovdqu %%ymm1, 32(%[acc])\n\tvmovdqu %%ymm2, 64(%[acc])\n\t"
            "vmovdqu %%ymm3, 96(%[acc])\n\tvmovdqu %%ymm4, 128(%[acc])\n\tvmovdqu %%ymm5, 160(%[acc])\n\t"
            "vmovdqu %%ymm6, 192(%[acc])\n\tvmovdqu %%ymm7, 224(%[acc])\n\tvmovdqu %%ymm8, 256(%[acc])\n\t"
            "vmovdqu %%ymm9, 288(%[acc])\n\tvmovdqu %%ymm10, 320(%[acc])\n\tvmovdqu %%ymm11, 352(%[acc])\n\t"
            : [k] "+r"(kk)
            : [x0] "r"(x0), [x1] "r"(x1), [x2] "r"(x2), [w0] "r"(w0), [w1] "r"(w1), [w2] "r"(w2), [w3] "r"(w3),
              [kend] "r"(K32), [K] "r"((int64_t)K), [acc] "r"(acc)
            : "cc", "memory", "xmm0", "xmm1", "xmm2", "xmm3", "xmm4", "xmm5", "xmm6", "xmm7", "xmm8", "xmm9", "xmm10",
              "xmm11", "xmm12", "xmm13", "xmm14", "xmm15");
#undef Q8U_ASM_STEP
    }
    c00 = acc[0], c10 = acc[1], c20 = acc[2], c01 = acc[3], c11 = acc[4], c21 = acc[5];
    c02 = acc[6], c12 = acc[7], c22 = acc[8], c03 = acc[9], c13 = acc[10], c23 = acc[11];
    k = K;
#else
    for (; k + 32 <= K; k += 32) Q8U_STEP34(Q8U_LD32, k);
#endif
    if (k < K) Q8U_STEP34(Q8U_LD16, k);
    const vf wsv = vf_load(ws), bv = bias ? vf_load(bias) : vf_zero();
    const __m128i off = _mm_slli_epi32(_mm_loadu_si128((const __m128i *)wsum), 7);
    vf_store(y, vf_fma_s(bv, vf_mul(vi_to_vf(_mm_sub_epi32(x86_hsum4(c00, c01, c02, c03), off)), wsv), xs[0]));
    vf_store(y + ldy, vf_fma_s(bv, vf_mul(vi_to_vf(_mm_sub_epi32(x86_hsum4(c10, c11, c12, c13), off)), wsv), xs[1]));
    vf_store(y + 2 * (size_t)ldy, vf_fma_s(bv, vf_mul(vi_to_vf(_mm_sub_epi32(x86_hsum4(c20, c21, c22, c23), off)), wsv), xs[2]));
}

static int32_t dot_q8u(const uint8_t *x, const int8_t *w, int K) {
    __m256i c = _mm256_setzero_si256();
    int k = 0;
    for (; k + 32 <= K; k += 32) q8u_step(&c, x, K, w, k, 1, 1, 1);
    if (k < K) q8u_step(&c, x, K, w, k, 0, 1, 1);
    const __m128i h = _mm_add_epi32(_mm256_castsi256_si128(c), _mm256_extracti128_si256(c, 1));
    return vi_sum(h);
}

#define Q8U_ROWS(MR, NR) do {                                                                                          \
    const uint8_t *x = X + (size_t)m * K;                                                                              \
    float *y = Y + (size_t)m * N;                                                                                      \
    int n = n0;                                                                                                        \
    if ((MR) == 3 && (NR) == 4)                                                                                        \
        for (; n + 4 <= n1; n += 4)                                                                                    \
            tile_q8u_3x4(x, K, W->q + (size_t)n * K, W->wsum + n, W->s + n, xs + m, bias ? bias + n : NULL, y + n, N); \
    for (; n + (NR) <= n1; n += (NR))                                                                                  \
        tile_q8u(x, K, W->q + (size_t)n * K, W->wsum + n, W->s + n, xs + m, bias ? bias + n : NULL, y + n, N, MR, NR); \
    if ((NR) > 4)                                                                                                      \
        for (; n + 4 <= n1; n += 4)                                                                                    \
            tile_q8u(x, K, W->q + (size_t)n * K, W->wsum + n, W->s + n, xs + m, bias ? bias + n : NULL, y + n, N, MR, 4); \
    for (; n < n1; n++)                                                                                                \
        for (int i = 0; i < (MR); i++) {                                                                               \
            const int32_t s = dot_q8u(x + (size_t)i * K, W->q + (size_t)n * K, K) - 128 * W->wsum[n];                  \
            y[(size_t)i * N + n] = TSTT_FMAF((float)s * W->s[n], xs[m + i], bias ? bias[n] : 0.f);                     \
        }                                                                                                              \
} while (0)

void tstt_gemm_q8u_vnni(const mat_t *W, const float *bias, const uint8_t *X, const float *xs, int M, float *Y, int n0, int n1) {
    const int N = W->N, K = W->K;
    if (M >= 2 * Q8U_MR && n1 - n0 > Q8U_NB) {
        for (int p = n0; p < n1; p += Q8U_NB) tstt_gemm_q8u_vnni(W, bias, X, xs, M, Y, p, p + Q8U_NB < n1 ? p + Q8U_NB : n1);
        return;
    }
    int m = 0;
    for (; m + Q8U_MR <= M; m += Q8U_MR) Q8U_ROWS(Q8U_MR, Q8U_NR);
    for (; m + 2 <= M; m += 2) Q8U_ROWS(2, Q8U_NR2);
    if (m < M) Q8U_ROWS(1, Q8U_NR1);
}
#else
typedef int tstt_x86_vnni_unused;
#endif
