/* vw_exp for giga_loops.c: the same bits as expf of glibc, for a whole vector. vd is a vector of doubles; vw_low and
 * vw_high widen the halves of a vw, vw_narrow joins them again. */
#ifndef TSTT_GIGA_EXP_H
#define TSTT_GIGA_EXP_H

/* 2^(i / 32) without the bits that i adds to the exponent */
static const uint64_t powers[32] = {
    0x3ff0000000000000, 0x3fefd9b0d3158574, 0x3fefb5586cf9890f, 0x3fef9301d0125b51,
    0x3fef72b83c7d517b, 0x3fef54873168b9aa, 0x3fef387a6e756238, 0x3fef1e9df51fdee1,
    0x3fef06fe0a31b715, 0x3feef1a7373aa9cb, 0x3feedea64c123422, 0x3feece086061892d,
    0x3feebfdad5362a27, 0x3feeb42b569d4f82, 0x3feeab07dd485429, 0x3feea47eb03a5585,
    0x3feea09e667f3bcd, 0x3fee9f75e8ec5f74, 0x3feea11473eb0187, 0x3feea589994cce13,
    0x3feeace5422aa0db, 0x3feeb737b0cdc5e5, 0x3feec49182a3f090, 0x3feed503b23e255d,
    0x3feee89f995ad3ad, 0x3feeff76f2fb5e47, 0x3fef199bdd85529c, 0x3fef3720dcef9069,
    0x3fef5818dcfba487, 0x3fef7c97337b9b5f, 0x3fefa4afa2a490da, 0x3fefd0765b6e4540,
};

#if defined(__AVX512F__)
typedef __m512d vd;
#define vd_set1 _mm512_set1_pd
#define vd_sub _mm512_sub_pd
#define vd_mul _mm512_mul_pd
#define vd_fma(acc, a, b) _mm512_fmadd_pd(a, b, acc)
static inline vd vd_power(vd z) { /* 2^(k / 32) for the k in the low bits of z */
    const __m512i k = _mm512_castpd_si512(z);
    const __m512i t = _mm512_i64gather_epi64(_mm512_and_si512(k, _mm512_set1_epi64(31)), powers, 8);
    return _mm512_castsi512_pd(_mm512_add_epi64(t, _mm512_slli_epi64(k, 47)));
}
#define vw_low(x) _mm512_cvtps_pd(_mm512_castps512_ps256(x))
#define vw_high(x) _mm512_cvtps_pd(_mm512_extractf32x8_ps(x, 1))
#define vw_narrow(a, b) _mm512_insertf32x8(_mm512_castps256_ps512(_mm512_cvtpd_ps(a)), _mm512_cvtpd_ps(b), 1)
#elif defined(TSTT_X86_256)
typedef __m256d vd;
#define vd_set1 _mm256_set1_pd
#define vd_sub _mm256_sub_pd
#define vd_mul _mm256_mul_pd
#define vd_fma(acc, a, b) _mm256_fmadd_pd(a, b, acc)
static inline vd vd_power(vd z) {
    const __m256i k = _mm256_castpd_si256(z);
    const __m256i t = _mm256_i64gather_epi64((const long long *)powers, _mm256_and_si256(k, _mm256_set1_epi64x(31)), 8);
    return _mm256_castsi256_pd(_mm256_add_epi64(t, _mm256_slli_epi64(k, 47)));
}
#define vw_low(x) _mm256_cvtps_pd(_mm256_castps256_ps128(x))
#define vw_high(x) _mm256_cvtps_pd(_mm256_extractf128_ps(x, 1))
#define vw_narrow(a, b) _mm256_insertf128_ps(_mm256_castps128_ps256(_mm256_cvtpd_ps(a)), _mm256_cvtpd_ps(b), 1)
#elif defined(__ARM_NEON) && !defined(TSTT_SCALAR_PATH)
typedef float64x2_t vd;
#define vd_set1 vdupq_n_f64
#define vd_sub vsubq_f64
#define vd_mul vmulq_f64
#define vd_fma vfmaq_f64
static inline vd vd_power(vd z) {
    const uint64x2_t k = vreinterpretq_u64_f64(z);
    const uint64x2_t t = vcombine_u64(vld1_u64(powers + vgetq_lane_u64(k, 0) % 32), vld1_u64(powers + vgetq_lane_u64(k, 1) % 32));
    return vreinterpretq_f64_u64(vaddq_u64(t, vshlq_n_u64(k, 47)));
}
#define vw_low(x) vcvt_f64_f32(vget_low_f32(x))
#define vw_high(x) vcvt_high_f64_f32(x)
#define vw_narrow(a, b) vcvt_high_f32_f64(vcvt_f32_f64(a), b)
#else
typedef struct { double v[2]; } vd;
#define VD_EACH(value) for (int i = 0; i < 2; i++) r.v[i] = value; return r
static inline vd vd_set1(double s) { vd r; VD_EACH(s); }
static inline vd vd_sub(vd a, vd b) { vd r; VD_EACH(a.v[i] - b.v[i]); }
static inline vd vd_mul(vd a, vd b) { vd r; VD_EACH(a.v[i] * b.v[i]); }
static inline vd vd_fma(vd acc, vd a, vd b) { vd r; VD_EACH(acc.v[i] + a.v[i] * b.v[i]); }
static inline vd vd_power(vd z) {
    uint64_t k[2];
    memcpy(k, &z, sizeof k);
    for (int i = 0; i < 2; i++) k[i] = powers[k[i] % 32] + (k[i] << 47);
    memcpy(&z, k, sizeof k);
    return z;
}
static inline vd vw_low(vw x) { vd r; VD_EACH(x.v[i]); }
static inline vd vw_high(vw x) { vd r; VD_EACH(x.v[2 + i]); }
static inline vw vw_narrow(vd a, vd b) { const vw r = {{(float)a.v[0], (float)a.v[1], (float)b.v[0], (float)b.v[1]}}; return r; }
#endif

/* e^x with the steps of expf in glibc (Arm Optimized Routines, see NOTICE): k = round(32 x / ln 2) sits in the low bits
 * of z, 2^(k / 32) comes from the table and a cubic polynomial gives the rest. */
static inline vd vd_exp(vd x) {
    const vd scale = vd_set1(0x1.71547652b82fep+5), shift = vd_set1(0x1.8p52), z = vd_fma(shift, x, scale);
    const vd r = vd_fma(vd_sub(shift, z), x, scale);
    const vd p = vd_fma(vd_set1(0x1.ebfce50fac4f3p-13), r, vd_set1(0x1.c6af84b912394p-20));
    const vd q = vd_fma(vd_set1(1.), r, vd_set1(0x1.62e42ff0c52d6p-6));
    return vd_mul(vd_fma(q, p, vd_mul(r, r)), vd_power(z));
}
/* The clamp keeps the exponent of a double in its range: the result still turns into 0 or infinity. */
static inline vw vw_exp(vw x) {
    x = vw_sub(vw_set1(0.f), vw_max(vw_sub(vw_set1(0.f), vw_max(x, vw_set1(-700.f))), vw_set1(-700.f)));
    return vw_narrow(vd_exp(vw_low(x)), vd_exp(vw_high(x)));
}
#endif
