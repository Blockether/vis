/* Runtime kernel selection and the GEMM entry point.
 *
 * arm64 (TSTT_DISPATCH_ARM64): tstt_kernels_neon (ARMv8.0: vmull/vpadal int8 path), tstt_kernels_dotprod (ARMv8.2
 *   sdot), tstt_kernels_fp16 (sdot + FP16 vector arithmetic: the f16 GEMM) and tstt_kernels_i8mm (also smmla).
 *   The rest of the library is built for plain ARMv8.0, so one binary runs on a Cortex-A53/A72 (Raspberry Pi 3/4)
 *   and uses sdot / f16 FMA where the CPU has them. Without FP16 arithmetic, f16 weights are widened to f32 at load.
 * x86-64 (TSTT_DISPATCH_X86): tstt_kernels_vnni (AVX2+FMA+AVX-VNNI), tstt_kernels_avx2 (AVX2+FMA) and
 *   tstt_kernels_base (baseline x86-64, scalar code that the compiler may auto-vectorize with SSE2).
 * Otherwise: the single table tstt_kernels_default, built with whatever flags the compiler was given.
 * Two more choices sit beside the kernel table: packed int8 products (panels.h) with SME2, smmla, AVX-512 or AVX2, and
 * the GigaAM float loops (giga_loops.h) with SME2, FP16, NEON, AVX-512, AVX2 or plain C.
 *
 * TSTT_ACCELERATE (Apple, optional): f32 GEMMs go through Accelerate's cblas_sgemm (AMX / SME), int8 stays on the
 * kernel table. Off by default so the default build has no dependency at all. */
#include <stdlib.h>
#include <string.h>
#include "giga_loops.h"
#include "internal.h"
#include "panels.h"
#include "tstt.h"

#ifdef TSTT_ACCELERATE
#define ACCELERATE_NEW_LAPACK
#include <Accelerate/Accelerate.h>
#endif

#if defined(TSTT_DISPATCH_ARM64)
#include "cpu_arm64.h"
extern const tstt_kernels tstt_kernels_neon, tstt_kernels_dotprod, tstt_kernels_fp16, tstt_kernels_i8mm;
static const tstt_kernels *const all_tables[] = {&tstt_kernels_neon, &tstt_kernels_dotprod, &tstt_kernels_fp16,
                                                 &tstt_kernels_i8mm};
static int supported(int i) {
    return i == 0 || (cpu_has_dotprod() && (i == 1 || (cpu_has_fp16() && (i == 2 || cpu_has_i8mm()))));
}
const tstt_kernels *tstt_pick_kernels(int flags) {
    if ((flags & TSTT_FLAG_BASELINE_KERNELS) || !cpu_has_dotprod()) return &tstt_kernels_neon;
    if ((flags & TSTT_FLAG_NO_FP16) || !cpu_has_fp16()) return &tstt_kernels_dotprod;
    return cpu_has_fast_i8mm() ? &tstt_kernels_i8mm : &tstt_kernels_fp16;
}

#elif defined(TSTT_DISPATCH_X86)
extern const tstt_kernels tstt_kernels_base, tstt_kernels_avx2, tstt_kernels_vnni;
#include <cpuid.h>
/* CPUID + XGETBV directly instead of __builtin_cpu_supports, which needs the compiler runtime's CPU model data: in
 * a static zig/musl build (the release binaries) it reports no AVX2 at all and the baseline table (~20x slower) ran. */
static int os_saves(unsigned state) { /* the OS saves these registers: bits of XCR0 */
    unsigned a = 0, b = 0, c = 0, d = 0, lo, hi;
    if (!__get_cpuid(1, &a, &b, &c, &d) || !((c >> 27) & 1)) return 0; /* OSXSAVE */
    __asm__ volatile("xgetbv" : "=a"(lo), "=d"(hi) : "c"(0));
    (void)hi;
    return (lo & state) == state;
}
static int cpu_has_avx2(void) {
    unsigned a = 0, b = 0, c = 0, d = 0;
    if (!os_saves(0x06) || !__get_cpuid(1, &a, &b, &c, &d)) return 0; /* XMM, YMM */
    if (!((c >> 28) & 1) || !((c >> 12) & 1)) return 0;               /* AVX, FMA */
    return __get_cpuid_count(7, 0, &a, &b, &c, &d) && ((b >> 5) & 1);
}
static int cpu_has_avx512vnni(void) {
    const unsigned need = 1u << 16 | 1u << 17 | 1u << 30 | 1u << 31; /* F, DQ, BW, VL */
    unsigned a = 0, b = 0, c = 0, d = 0;
#if !defined(__APPLE__) /* macOS shows the state of the wide registers only after a program first uses them */
    if (!os_saves(0xe6)) return 0; /* and the mask registers and both parts of ZMM */
#endif
    if (!cpu_has_avx2() || !__get_cpuid_count(7, 0, &a, &b, &c, &d)) return 0;
    return (b & need) == need && ((c >> 11) & 1);
}
static int cpu_has_avxvnni(void) { /* AVX-VNNI (VEX-encoded vpdpbusd): CPUID.(EAX=7,ECX=1):EAX bit 4; needs AVX2 + OS YMM */
    unsigned a = 0, b = 0, c = 0, d = 0;
    if (!cpu_has_avx2() || !__get_cpuid_count(7, 1, &a, &b, &c, &d)) return 0;
    return (a >> 4) & 1;
}
static const tstt_kernels *const all_tables[] = {&tstt_kernels_base, &tstt_kernels_avx2, &tstt_kernels_vnni};
static int supported(int i) { return i == 0 || (i == 1 && cpu_has_avx2()) || (i == 2 && cpu_has_avxvnni()); }
const tstt_kernels *tstt_pick_kernels(int flags) {
    if (flags & TSTT_FLAG_BASELINE_KERNELS) return &tstt_kernels_base;
    if (!(flags & TSTT_FLAG_NO_VNNI) && cpu_has_avxvnni()) return &tstt_kernels_vnni;
    return cpu_has_avx2() ? &tstt_kernels_avx2 : &tstt_kernels_base;
}

#else
static const tstt_kernels *const all_tables[] = {&tstt_kernels_default};
static int supported(int i) { (void)i; return 1; }
const tstt_kernels *tstt_pick_kernels(int flags) { (void)flags; return &tstt_kernels_default; }
#endif

/* ------------------------------------------------------------------ packed products and GigaAM loops */
#if defined(TSTT_DISPATCH_ARM64)
extern const tstt_panels tstt_panels_i8mm;
extern const giga_loops tstt_giga_loops_neon, tstt_giga_loops_fp16;
#ifdef TSTT_SME
extern const tstt_panels tstt_panels_sme;
extern const giga_loops tstt_giga_loops_sme;
#endif
#elif defined(TSTT_DISPATCH_X86)
extern const tstt_panels tstt_panels_avx2, tstt_panels_avx512;
extern const giga_loops tstt_giga_loops_base, tstt_giga_loops_avx2, tstt_giga_loops_avx512;
#else
extern const giga_loops tstt_giga_loops_default;
#endif

/* The tables of this CPU, slowest first. */
int tstt_panel_tables(const tstt_panels **out, int cap) {
    int n = 0;
#if defined(TSTT_DISPATCH_ARM64)
    if (n < cap && cpu_has_i8mm()) out[n++] = &tstt_panels_i8mm;
#ifdef TSTT_SME
    if (n < cap && cpu_has_sme2()) out[n++] = &tstt_panels_sme;
#endif
#elif defined(TSTT_DISPATCH_X86)
    if (n < cap && cpu_has_avx2()) out[n++] = &tstt_panels_avx2;
    if (n < cap && cpu_has_avx512vnni()) out[n++] = &tstt_panels_avx512;
#endif
    (void)out, (void)cap;
    return n;
}
int tstt_giga_loop_tables(const giga_loops **out, int cap) {
    int n = 0;
#if defined(TSTT_DISPATCH_ARM64)
    if (n < cap) out[n++] = &tstt_giga_loops_neon;
    if (n < cap && cpu_has_fp16()) out[n++] = &tstt_giga_loops_fp16;
#ifdef TSTT_SME
    if (n < cap && cpu_has_fp16() && cpu_has_sme2()) out[n++] = &tstt_giga_loops_sme;
#endif
#elif defined(TSTT_DISPATCH_X86)
    if (n < cap) out[n++] = &tstt_giga_loops_base;
    if (n < cap && cpu_has_avx2()) out[n++] = &tstt_giga_loops_avx2;
    if (n < cap && cpu_has_avx512vnni()) out[n++] = &tstt_giga_loops_avx512;
#else
    if (n < cap) out[n++] = &tstt_giga_loops_default;
#endif
    return n;
}
#define MAX_TABLES 8
const tstt_panels *tstt_pick_panels(int flags) {
    if (flags & (TSTT_FLAG_BASELINE_KERNELS | TSTT_FLAG_NO_PANELS)) return NULL;
#if defined(TSTT_DISPATCH_ARM64)
#ifdef TSTT_SME
    if (cpu_has_sme2()) return &tstt_panels_sme;
#endif
    if (cpu_has_fast_i8mm()) return &tstt_panels_i8mm;
#elif defined(TSTT_DISPATCH_X86)
    if (cpu_has_avx512vnni()) return &tstt_panels_avx512;
    if (tstt_pick_kernels(flags) == &tstt_kernels_avx2) return &tstt_panels_avx2; /* AVX-VNNI needs no panels */
#endif
    return NULL;
}
const giga_loops *tstt_pick_giga_loops(int flags) {
    const giga_loops *t[MAX_TABLES];
    const int n = tstt_giga_loop_tables(t, MAX_TABLES);
    return (flags & TSTT_FLAG_BASELINE_KERNELS) ? t[0] : t[n - 1];
}

/* Every kernel table compiled into this binary that the CPU can run (used by the unit tests). */
int tstt_kernel_tables(const tstt_kernels **out, int cap) {
    int n = 0;
    for (int i = 0; i < (int)(sizeof all_tables / sizeof all_tables[0]); i++)
        if (supported(i) && n < cap) out[n++] = all_tables[i];
    return n;
}

const char *tstt_gemm_backend(void) {
#ifdef TSTT_ACCELERATE
    return " f32-gemm=accelerate";
#else
    return "";
#endif
}

int tstt_qbuf_reserve(qbuf_t *qb, int M, int K) {
    const size_t need = (size_t)M * K;
    if (need <= qb->cap && (size_t)M <= qb->cap / 16) return 0; /* xs holds cap/16 + 1 floats */
    free(qb->xq);
    free(qb->xs);
    qb->cap = need + (size_t)M * 16 + 4096;
    qb->xq = (int8_t *)malloc(qb->cap);
    qb->xs = (float *)malloc(sizeof(float) * (qb->cap / 16 + 1));
    if (!qb->xq || !qb->xs) {
        free(qb->xq);
        free(qb->xs);
        qb->xq = NULL, qb->xs = NULL, qb->cap = 0;
        return -1;
    }
    return 0;
}

/* ------------------------------------------------------------------ parallel helpers */
#define PAR_MIN_MACS (1 << 17) /* smallest GEMM task worth handing to another thread (~1 us of int8 work) */
#ifndef PAR_MIN_GEMV
#define PAR_MIN_GEMV (1 << 20) /* M <= 2 (decoder / streaming matvecs): below this many MACs, stay on the calling thread */
#endif

typedef struct { void (*fn)(void *, int, int); void *arg; int n, chunk; } pfor_t;
static void pfor_task(void *a, int t, int th) {
    const pfor_t *p = (const pfor_t *)a;
    const int i0 = t * p->chunk, i1 = i0 + p->chunk < p->n ? i0 + p->chunk : p->n;
    (void)th;
    p->fn(p->arg, i0, i1);
}
void tstt_parallel_for(tstt_pool *pool, int n, int align, int grain, void (*fn)(void *, int, int), void *arg) {
    const int size = tstt_pool_size(pool);
    if (n <= 0) return;
    if (size < 2 || n < 2 * grain) { fn(arg, 0, n); return; }
    int pieces = (n + grain - 1) / grain;
    if (pieces > 4 * size) pieces = 4 * size;
    int chunk = (n + pieces - 1) / pieces;
    chunk = (chunk + align - 1) / align * align;
    pfor_t p = {fn, arg, n, chunk};
    tstt_pool_run(pool, (n + chunk - 1) / chunk, pfor_task, &p);
}

void tstt_qbuf_free(qbuf_t *qb) {
    free(qb->xq);
    free(qb->xs);
    free(qb->xh);
    free(qb->panels);
    memset(qb, 0, sizeof *qb);
}

void tstt_row_sums(const int8_t *q, int N, int K, int32_t *out) {
    for (int n = 0; n < N; n++) {
        const int8_t *r = q + (size_t)n * K;
        int32_t s = 0;
        for (int k = 0; k < K; k++) s += r[k];
        out[n] = s;
    }
}

typedef struct {
    const tstt_kernels *k;
    const mat_t *W;
    const float *bias, *X;
    const qbuf_t *qb; /* int8 or f16 weights: the quantized / converted activations; NULL: f32 weights */
    int M, cols, rows; /* cols: columns per task (a multiple of 16), rows: rows per task (a multiple of 12) */
    int nct;          /* column tasks per row block */
    float *Y;
    int u8;           /* int8: activations stored as x + 128 for gemm_q8u */
    float *acc;       /* optional: acc += Y over the computed columns (the residual add, while Y is in cache) */
} gjob_t;

/* rows [m0, m1) x columns [n0, n1) of one job. Every output is computed the same way for any block (the kernels'
 * row / column invariance), so the split never changes results. */
static void gemm_block(const gjob_t *j, int m0, int m1, int n0, int n1) {
    const int K = j->W->K, N = j->W->N, M = m1 - m0;
    float *Y = j->Y + (size_t)m0 * N;
    if (j->qb && j->W->h) j->k->gemm_f16(j->W, j->bias, j->qb->xh + (size_t)m0 * K, M, Y, n0, n1);
    else if (j->u8) j->k->gemm_q8u(j->W, j->bias, (const uint8_t *)j->qb->xq + (size_t)m0 * K, j->qb->xs + m0, M, Y, n0, n1);
    else if (j->qb) j->k->gemm_q8(j->W, j->bias, j->qb->xq + (size_t)m0 * K, j->qb->xs + m0, M, Y, n0, n1);
    else {
#ifdef TSTT_ACCELERATE
        cblas_sgemm(CblasRowMajor, CblasNoTrans, CblasTrans, M, n1 - n0, K, 1.f, j->X + (size_t)m0 * K, K,
                    j->W->f + (size_t)n0 * K, K, 0.f, Y + n0, N);
        if (j->bias)
            for (int m = 0; m < M; m++)
                for (int n = n0; n < n1; n++) Y[(size_t)m * N + n] += j->bias[n];
#else
        j->k->gemm_f32(j->W, j->bias, j->X + (size_t)m0 * K, M, Y, n0, n1);
#endif
    }
    if (j->acc) /* x + y per element, as the kernel table's add */
        for (int m = m0; m < m1; m++) {
            float *a = j->acc + (size_t)m * N;
            const float *y = j->Y + (size_t)m * N;
            for (int n = n0; n < n1; n++) a[n] = a[n] + y[n];
        }
}

typedef struct { const tstt_kernels *k; const float *X; int K; qbuf_t *qb; int u8; } qjob_t;
static void quant_rows(void *a, int i0, int i1) {
    const qjob_t *q = (const qjob_t *)a;
    int8_t *xq = q->qb->xq + (size_t)i0 * q->K;
    /* u8: x + 128 as an unsigned byte (gemm_q8u), stored by the quantizer itself */
    (q->u8 ? q->k->quantize_rows_u8 : q->k->quantize_rows)(q->X + (size_t)i0 * q->K, i1 - i0, q->K, xq, q->qb->xs + i0);
}
static void f16_rows(void *a, int i0, int i1) {
    const qjob_t *q = (const qjob_t *)a;
    q->k->to_f16(q->X + (size_t)i0 * q->K, (i1 - i0) * q->K, q->qb->xh + (size_t)i0 * q->K);
}

int tstt_gemm_q8(const mat_t *W) { return W->q && !W->f && !W->h; }
int tstt_gemm_u8(const tstt_ctx *c, const mat_t *W) { return tstt_gemm_q8(W) && c->k->gemm_q8u && W->wsum && W->G == W->K; }

int tstt_quantize(tstt_ctx *c, const float *X, int M, int K, int u8, qbuf_t *qb) {
    if (tstt_qbuf_reserve(qb, M, K)) return -1;
    qjob_t q = {c->k, X, K, qb, u8};
    tstt_parallel_for(c->pool, M, 1, (1 << 13) / K + 1, quant_rows, &q);
    return 0;
}

/* Activations for W: quantized (int8 weights, into c->qb unless pre-quantized `xq` is given) or converted to f16. */
static int gemm_input(tstt_ctx *c, gjob_t *j, const qbuf_t *xq) {
    const mat_t *W = j->W;
    const int M = j->M, K = W->K;
    if (W->h) { /* f16 weights: activations to f16 */
        const size_t need = (size_t)M * K;
        if (need > c->qb.hcap) {
            uint16_t *p = (uint16_t *)malloc(sizeof(uint16_t) * need);
            if (!p) return -1;
            free(c->qb.xh);
            c->qb.xh = p;
            c->qb.hcap = need;
        }
        qjob_t q = {c->k, j->X, K, &c->qb, 0};
        tstt_parallel_for(c->pool, M, 1, (1 << 15) / K + 1, f16_rows, &q);
        j->qb = &c->qb;
    } else if (!W->f) {
        j->u8 = tstt_gemm_u8(c, W);
        if (xq) j->qb = xq;
        else {
            if (tstt_quantize(c, j->X, M, K, j->u8, &c->qb)) return -1;
            j->qb = &c->qb;
        }
    }
    return 0;
}

/* Split of one GEMM job into tasks: 16-column blocks, about 4 tasks per thread, none under PAR_MIN_MACS; when that
 * leaves too few column tasks for the threads (small N, e.g. 176 or 256), the rows are split too, in blocks of 12
 * (a multiple of every kernel's row tile). Returns the number of tasks (1: run on the calling thread). */
static int gemm_tasks(const tstt_ctx *c, gjob_t *j) {
    const int N = j->W->N, K = j->W->K, M = j->M, size = tstt_pool_size(c->pool), nblk = (N + 15) / 16;
    const int64_t macs = (int64_t)M * N * K;
    j->cols = N, j->rows = M, j->nct = 1;
#ifdef TSTT_ACCELERATE
    if (j->W->f) return 1; /* f32 on AMX: one call is faster than column blocks on several threads (measured) */
#endif
    if (size < 2 || macs < 2 * (int64_t)PAR_MIN_MACS || (M <= 2 && macs < PAR_MIN_GEMV)) return 1;
    int per = (nblk + 4 * size - 1) / (4 * size); /* 16-column blocks per task: ~4 tasks per thread ... */
    const int64_t mk16 = (int64_t)M * 16 * K;
    const int minb = mk16 > 0 ? (int)(PAR_MIN_MACS / mk16) + 1 : 1; /* ... but none too small */
    if (per < minb) per = minb;
    if (per > nblk) per = nblk;
    j->cols = 16 * per;
    j->nct = (N + j->cols - 1) / j->cols;
    if (j->nct < 2 * size && M >= 24) { /* 2-D: row blocks as well */
        const int want = (4 * size + j->nct - 1) / j->nct;            /* row blocks for ~4 tasks per thread */
        int rows = ((M + want - 1) / want + 11) / 12 * 12;
        const int64_t per_row = (int64_t)j->cols * K;
        if (per_row > 0 && (int64_t)rows * per_row < PAR_MIN_MACS) rows = ((int)(PAR_MIN_MACS / per_row) + 12) / 12 * 12;
        if (rows < M) j->rows = rows;
    }
    return j->nct * ((M + j->rows - 1) / j->rows);
}

#define MAXJ 4
typedef struct { gjob_t *j; int n, first[MAXJ + 1]; } mjob_t;
static void gemm_task(void *a, int t, int th) {
    const mjob_t *mj = (const mjob_t *)a;
    int i = 0;
    while (t >= mj->first[i + 1]) i++;
    const gjob_t *j = &mj->j[i];
    t -= mj->first[i];
    const int r = t / j->nct, cb = t % j->nct, N = j->W->N, M = j->M;
    const int m0 = r * j->rows, m1 = m0 + j->rows < M ? m0 + j->rows : M;
    const int n0 = cb * j->cols, n1 = n0 + j->cols < N ? n0 + j->cols : N;
    (void)th;
    gemm_block(j, m0, m1, n0, n1);
}
/* Run several independent GEMM jobs as one parallel job (one barrier). */
static void gemm_run(tstt_ctx *c, gjob_t *j, int n) {
    mjob_t mj = {j, n, {0}};
    for (int i = 0; i < n; i++) mj.first[i + 1] = mj.first[i] + gemm_tasks(c, &j[i]);
    if (mj.first[n] > n) tstt_pool_run(c->pool, mj.first[n], gemm_task, &mj);
    else
        for (int i = 0; i < n; i++) gemm_block(&j[i], 0, j[i].M, 0, j[i].W->N);
}

/* ------------------------------------------------------------------ packed int8 product
 * The rows of X are quantized and packed first. Then each task packs up to 64 rows of W, multiplies them with all rows
 * of X while they are in cache, and scales the sums. The model file stays as it is. A second file can hold the packed
 * weights (tstt_panels_write), then nothing is packed here. */
#define PANEL_COLS 64        /* columns packed at a time */
#define PANEL_ROWS 32        /* rows of X per call of the product, rounded up to whole panels */
#define PANEL_BLOCK 512      /* rows of sums that wait before they are scaled */
#define PANEL_MIN_MACS 200000
#define PANEL_TASK_MACS (8 << 20)
#define PANEL_SHARES 12 /* tasks per thread when the weights are packed: rows of X are split too */
typedef struct {
    const tstt_ctx *c;
    const tstt_panels *p;
    const mat_t *W;
    const float *bias, *X;
    float *Y, *acc, *xs;
    void (*post)(float *, size_t);
    uint8_t *x, *local; /* packed X, and `stride` bytes per thread: `sums` bytes of sums, then packed W or rows of X */
    size_t xb, sums, stride;
    int M, step, block, cols, share; /* share: rows of X in one task */
} pjob_t;

static void panel_pack(void *a, int t, int th) {
    const pjob_t *j = (const pjob_t *)a;
    const int K = j->W->K, m = t * j->p->mr, rows = j->M - m < j->p->mr ? j->M - m : j->p->mr;
    int8_t *q = (int8_t *)(j->local + (size_t)th * j->stride + j->sums);
    j->c->k->quantize_rows(j->X + (size_t)m * K, rows, K, q, j->xs + m);
    j->p->pack_x(q, rows, K, j->x + (size_t)t * j->xb);
}
static void panel_task(void *a, int t, int th) {
    const pjob_t *j = (const pjob_t *)a;
    const tstt_panels *p = j->p;
    const int N = j->W->N, K = j->W->K, across = (N + j->cols - 1) / j->cols, ct = t % across;
    const int end = (ct + 1) * j->cols < N ? (ct + 1) * j->cols : N;
    const int first = t / across * j->share, last = first + j->share < j->M ? first + j->share : j->M;
    /* The sums of a block are scaled after its last product: the matrix unit of Apple chips writes past the core, which
     * would wait for every read that follows at once. Their own memory also keeps rows of Y, often a power of two apart,
     * from competing for the same cache lines. */
    int32_t *sums = (int32_t *)(void *)(j->local + (size_t)th * j->stride);
    uint8_t *w = j->local + (size_t)th * j->stride + j->sums;
    for (int n = ct * j->cols; n < end; n += p->wait) {
        const int cols = end - n < p->wait ? end - n : p->wait;
        for (int m0 = first; m0 < last; m0 += j->block) {
            const int rows = last - m0 < j->block ? last - m0 : j->block;
            for (int b = 0; b < cols; b += PANEL_COLS) { /* packing W again for each block costs little */
                const int npan = (cols - b < PANEL_COLS ? cols - b : PANEL_COLS) / 16;
                const void *panels = w;
                if (j->W->p) panels = j->W->p + (size_t)(n + b) * K;
                else p->pack_w(j->W->q + (size_t)(n + b) * K, npan, K, w);
                for (int m = 0; m < rows; m += j->step)
                    p->product(j->x + (size_t)((m0 + m) / p->mr) * j->xb, rows - m < j->step ? rows - m : j->step, panels, npan, K,
                               sums + (size_t)m * p->wait + b, p->wait);
            }
            for (int m = 0; m < rows; m++) {
                float *y = j->Y + (size_t)(m0 + m) * N + n;
                p->finish(sums + (size_t)m * p->wait, cols, j->W->s + n, j->bias ? j->bias + n : NULL, j->xs[m0 + m], y);
                if (j->post) j->post(y, (size_t)cols);
                if (j->acc) j->c->k->add(j->acc + (size_t)(m0 + m) * N + n, y, cols);
            }
        }
    }
}
int tstt_panels_fit(const mat_t *W) {
    return tstt_gemm_q8(W) && W->G == W->K && W->N % 16 == 0 && W->K % 16 == 0 && W->K <= TSTT_PANEL_MAX_K;
}
static int panel_gemm(tstt_ctx *c, const mat_t *W, const float *bias, const float *X, int M, float *Y, float *acc,
                      void (*post)(float *, size_t)) {
    const tstt_panels *p = c->p;
    const int N = W->N, K = W->K, size = tstt_pool_size(c->pool);
    const int64_t macs = (int64_t)M * N * K;
    if (!p || !tstt_panels_fit(W)) return 1;
    /* Weights that are packed already pay off for every size. */
    if (!W->p && (M < p->min_rows || macs < PANEL_MIN_MACS)) return 1;
    const int panels = (M + p->mr - 1) / p->mr;
    pjob_t j = {c, p, W, bias, X, Y, acc, NULL, post, NULL, NULL, p->x_bytes(K), 0, 0, M, (PANEL_ROWS + p->mr - 1) / p->mr * p->mr, 0, N, M};
    j.block = PANEL_BLOCK / j.step * j.step;
    const size_t rows = (size_t)p->mr * K, weights = PANEL_COLS / 16 * p->w_bytes(K);
    j.sums = ((size_t)(M < j.block ? M : j.block) * p->wait * sizeof(int32_t) + 127) & ~(size_t)127;
    j.stride = j.sums + (((rows > weights ? rows : weights) + 127) & ~(size_t)127);
    const size_t xs = (sizeof(float) * (size_t)M + 127) & ~(size_t)127, x = ((size_t)panels * j.xb + 127) & ~(size_t)127;
    const size_t need = xs + x + (size_t)size * j.stride + 128;
    if (need > c->qb.pcap) {
        free(c->qb.panels);
        c->qb.pcap = 0;
        c->qb.panels = (uint8_t *)malloc(need);
        if (!c->qb.panels) return -1;
        c->qb.pcap = need;
    }
    uint8_t *mem = (uint8_t *)(((uintptr_t)c->qb.panels + 127) & ~(uintptr_t)127);
    j.xs = (float *)(void *)mem, j.x = mem + xs, j.local = j.x + x;
    if (size > 1 && macs >= 2 * PANEL_MIN_MACS) {
        int64_t cols = PANEL_TASK_MACS / ((int64_t)M * K) + 1;
        const int64_t most = (N + 8 * size - 1) / (8 * size); /* at most 8 tasks per thread */
        cols = ((cols > most ? cols : most) + PANEL_COLS - 1) / PANEL_COLS * PANEL_COLS;
        if (cols < N) j.cols = (int)cols;
        tstt_pool_run(c->pool, panels, panel_pack, &j);
    } else
        for (int i = 0; i < panels; i++) panel_pack(&j, i, 0);
    const int across = (N + j.cols - 1) / j.cols;
    /* Few column blocks leave most threads waiting for the last one. Packed weights cost nothing to read again, so the
     * rows are split too, on a multiple of the rows of one product. */
    if (size > 1 && W->p && macs >= 2 * PANEL_MIN_MACS) {
        const int down = (PANEL_SHARES * size + across - 1) / across;
        const int share = ((M + down - 1) / down + j.step - 1) / j.step * j.step;
        if (share < M) j.share = share;
    }
    tstt_pool_run(c->pool, across * ((M + j.share - 1) / j.share), panel_task, &j);
    return 0;
}

typedef struct { void (*post)(float *, size_t); float *y; int N; } postjob_t;
static void post_rows(void *a, int i0, int i1) {
    const postjob_t *j = (const postjob_t *)a;
    j->post(j->y + (size_t)i0 * j->N, (size_t)(i1 - i0) * j->N);
}
int tstt_gemm_post(tstt_ctx *c, const mat_t *W, const float *bias, const float *X, int M, float *Y, void (*post)(float *, size_t)) {
    if (M <= 0) return 0;
    const int r = panel_gemm(c, W, bias, X, M, Y, NULL, post);
    if (r <= 0) return r;
    if (tstt_gemm(c, W, bias, X, M, Y)) return -1;
    postjob_t j = {post, Y, W->N};
    tstt_parallel_for(c->pool, M, 1, (1 << 12) / W->N + 1, post_rows, &j);
    return 0;
}

int tstt_gemm_ex(tstt_ctx *c, const mat_t *W, const float *bias, const float *X, const qbuf_t *xq, int M, float *Y, float *acc) {
    if (M <= 0) return 0;
    if (!xq) {
        const int r = panel_gemm(c, W, bias, X, M, Y, acc, NULL);
        if (r <= 0) return r;
    }
    gjob_t j = {c->k, W, bias, X, NULL, M, W->N, M, 1, Y, 0, acc};
    if (gemm_input(c, &j, xq)) return -1;
    gemm_run(c, &j, 1);
    return 0;
}
int tstt_gemm(tstt_ctx *c, const mat_t *W, const float *bias, const float *X, int M, float *Y) {
    return tstt_gemm_ex(c, W, bias, X, NULL, M, Y, NULL);
}

/* n GEMMs of the same X (attention Q, K, V): X is quantized once when all weights are int8 of the same kind, and all
 * column blocks run as one parallel job. Otherwise one tstt_gemm each. */
int tstt_gemm_multi(tstt_ctx *c, int n, const mat_t *const *W, const float *const *bias, const float *X, int M, float *const *Y) {
    if (M <= 0) return 0;
    int same = n >= 1 && n <= MAXJ;
    for (int i = 0; i < n && same; i++)
        same = tstt_gemm_q8(W[i]) && W[i]->K == W[0]->K && tstt_gemm_u8(c, W[i]) == tstt_gemm_u8(c, W[0]);
    if (!same) {
        for (int i = 0; i < n; i++)
            if (tstt_gemm(c, W[i], bias[i], X, M, Y[i])) return -1;
        return 0;
    }
    gjob_t j[MAXJ];
    for (int i = 0; i < n; i++) {
        gjob_t t = {c->k, W[i], bias[i], X, &c->qb, M, W[i]->N, M, 1, Y[i], tstt_gemm_u8(c, W[i]), NULL};
        j[i] = t;
    }
    if (tstt_quantize(c, X, M, W[0]->K, tstt_gemm_u8(c, W[0]), &c->qb)) return -1;
    gemm_run(c, j, n);
    return 0;
}

/* silu(X W^T + b), quantized per row into `out` (u8: as x + 128) for the next GEMM, in strips of `rows` rows: each strip
 * is computed, activated and quantized while it is in cache (strip[thread]: rows x N floats), so the T x N hidden
 * activation is never written out. Every element is computed as tstt_gemm + silu + quantize_rows would (outputs do not
 * depend on the row tiling), so the result is the same. W must be int8 (tstt_gemm_q8). */
typedef struct { const tstt_kernels *k; const mat_t *W; const float *bias; const qbuf_t *in; int u8in, M, rows; qbuf_t *out; int u8out; float *const *strip; } fjob_t;
static void ffn_task(void *a, int t, int th) {
    const fjob_t *f = (const fjob_t *)a;
    const int m0 = t * f->rows, n = f->M - m0 < f->rows ? f->M - m0 : f->rows, K = f->W->K, N = f->W->N;
    float *y = f->strip[th];
    if (f->u8in) f->k->gemm_q8u(f->W, f->bias, (const uint8_t *)f->in->xq + (size_t)m0 * K, f->in->xs + m0, n, y, 0, N);
    else f->k->gemm_q8(f->W, f->bias, f->in->xq + (size_t)m0 * K, f->in->xs + m0, n, y, 0, N);
    f->k->silu(y, n * N);
    (f->u8out ? f->k->quantize_rows_u8 : f->k->quantize_rows)(y, n, N, f->out->xq + (size_t)m0 * N, f->out->xs + m0);
}
int tstt_gemm_silu_quant(tstt_ctx *c, const mat_t *W, const float *bias, const float *X, int M, int u8out, qbuf_t *out,
                         float *const *strip, int rows) {
    if (M <= 0) return 0;
    const int u8in = tstt_gemm_u8(c, W), size = tstt_pool_size(c->pool);
    if (tstt_quantize(c, X, M, W->K, u8in, &c->qb) || tstt_qbuf_reserve(out, M, W->N)) return -1;
    while (size > 1 && rows > 4 && (M + rows - 1) / rows < 2 * size) rows /= 2; /* enough strips for the threads */
    fjob_t f = {c->k, W, bias, &c->qb, u8in, M, rows, out, u8out, strip};
    tstt_pool_run(c->pool, (M + rows - 1) / rows, ffn_task, &f);
    return 0;
}
