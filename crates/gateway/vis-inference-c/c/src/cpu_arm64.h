#ifndef TSTT_CPU_ARM64_H
#define TSTT_CPU_ARM64_H
/* CPU features of arm64 that select a kernel. Every query returns 0 when the system does not know the feature.
 * Windows reports dotprod from Windows 11 / Server 2022 on, and FP16, I8MM and SVE from 24H2 / Server 2025 on. */
#if defined(_WIN32)
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
/* Values from the documentation of IsProcessorFeaturePresent: an older SDK lacks the names. */
#ifndef PF_ARM_V82_DP_INSTRUCTIONS_AVAILABLE
#define PF_ARM_V82_DP_INSTRUCTIONS_AVAILABLE 43
#endif
#ifndef PF_ARM_SVE_INSTRUCTIONS_AVAILABLE
#define PF_ARM_SVE_INSTRUCTIONS_AVAILABLE 46
#endif
#ifndef PF_ARM_V82_I8MM_INSTRUCTIONS_AVAILABLE
#define PF_ARM_V82_I8MM_INSTRUCTIONS_AVAILABLE 66
#endif
#ifndef PF_ARM_V82_FP16_INSTRUCTIONS_AVAILABLE
#define PF_ARM_V82_FP16_INSTRUCTIONS_AVAILABLE 67
#endif
static inline int cpu_has_dotprod(void) { return IsProcessorFeaturePresent(PF_ARM_V82_DP_INSTRUCTIONS_AVAILABLE) != 0; }
static inline int cpu_has_fp16(void) { return IsProcessorFeaturePresent(PF_ARM_V82_FP16_INSTRUCTIONS_AVAILABLE) != 0; }
static inline int cpu_has_i8mm(void) { return IsProcessorFeaturePresent(PF_ARM_V82_I8MM_INSTRUCTIONS_AVAILABLE) != 0; }
static inline int cpu_has_sve(void) { return IsProcessorFeaturePresent(PF_ARM_SVE_INSTRUCTIONS_AVAILABLE) != 0; }

#elif defined(__APPLE__)
#include <stddef.h>
#include <sys/sysctl.h>
static inline int cpu_flag(const char *name) {
    int v = 0;
    size_t n = sizeof v;
    return sysctlbyname(name, &v, &n, NULL, 0) == 0 && v;
}
static inline int cpu_has_dotprod(void) { return cpu_flag("hw.optional.arm.FEAT_DotProd"); }
static inline int cpu_has_fp16(void) { return cpu_flag("hw.optional.arm.FEAT_FP16"); } /* vector arithmetic */
static inline int cpu_has_i8mm(void) { return cpu_flag("hw.optional.arm.FEAT_I8MM"); }
static inline int cpu_has_sve(void) { return 0; } /* no Apple CPU has it outside the streaming mode */
/* The kernels need SME2 with streaming vectors of 64 bytes and the int8 and float outer products. */
static inline int cpu_has_sme2(void) {
    int bytes = 0;
    size_t n = sizeof bytes;
    return cpu_flag("hw.optional.arm.FEAT_SME2") && cpu_flag("hw.optional.arm.SME_I8I32") &&
           cpu_flag("hw.optional.arm.SME_F32F32") &&
           sysctlbyname("hw.optional.arm.sme_max_svl_b", &bytes, &n, NULL, 0) == 0 && bytes == 64;
}

#elif defined(__linux__)
#include <sys/auxv.h>
/* bits of the kernel interface (asm/hwcap.h), written out because an old header lacks the newer names */
static inline int cpu_has_dotprod(void) { return (int)(getauxval(AT_HWCAP) >> 20 & 1); } /* HWCAP_ASIMDDP */
static inline int cpu_has_fp16(void) { return (int)(getauxval(AT_HWCAP) >> 10 & 1); }    /* HWCAP_ASIMDHP */
static inline int cpu_has_sve(void) { return (int)(getauxval(AT_HWCAP) >> 22 & 1); }     /* HWCAP_SVE */
static inline int cpu_has_i8mm(void) { return (int)(getauxval(26) >> 13 & 1); }          /* AT_HWCAP2, HWCAP2_I8MM */

#else
static inline int cpu_has_dotprod(void) { return 0; }
static inline int cpu_has_fp16(void) { return 0; }
static inline int cpu_has_i8mm(void) { return 0; }
static inline int cpu_has_sve(void) { return 0; }
#endif

/* smmla is worth it only where it has the rate of sdot: Neoverse V1, V2, N2 and later, which all have SVE.
 * Apple M4 (measured), Qualcomm Oryon and AmpereOne (LLVM scheduling models) run it at half the rate of sdot, so it
 * does the same number of products per cycle; none of them has SVE. */
static inline int cpu_has_fast_i8mm(void) { return cpu_has_i8mm() && cpu_has_sve(); }
#endif
