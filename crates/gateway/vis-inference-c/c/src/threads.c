/* Optional thread pool (pthreads). Off by default: a model runs on the calling thread until tstt_set_threads(m, n)
 * with n > 1. Build with -DTSTT_NO_THREADS (WASM, bare-metal, the plain `cc -DTSTT_SCALAR` one-liner, platforms
 * without pthreads) to compile it out; tstt_pool_new then returns NULL and everything runs serially.
 *
 * Work is a list of independent tasks [0, ntasks) handed out dynamically through an atomic counter, so a slow core
 * (an efficiency core on Apple / Intel hybrid CPUs) just takes fewer tasks. Which thread runs a task never changes
 * its result: the callers split work only along boundaries where every output is computed the same way, so results
 * are bit-identical for any thread count (tests/run_tests.sh checks this).
 *
 * A job ends when its last task ends, not when every worker has reported. So a worker that sleeps, or that lost its
 * core to another program, holds up only the task that it has taken.
 *
 * Workers spin for SPIN_US after each job (the forward pass issues jobs every few microseconds), then sleep on a
 * condition variable, so an idle loaded model costs no CPU. The clock ends the spin, because one poll takes 1 cycle on
 * Apple M4 and about 140 on Intel since Skylake. */
#if !defined(__APPLE__) && !defined(_WIN32)
#define _POSIX_C_SOURCE 200809L /* clock_gettime with -std=c11 */
#endif
#include <stdlib.h>
#include "internal.h"

/* WASM: threads only in the wasm32-wasip1-threads build (-pthread defines _REENTRANT; wasm/build.sh "mt" variants). */
#if defined(TSTT_NO_THREADS) || (defined(__wasm__) && !defined(_REENTRANT)) || defined(TSTT_SCALAR)
struct tstt_pool { int n; };
tstt_pool *tstt_pool_new(int n) { (void)n; return NULL; }
void tstt_pool_free(tstt_pool *p) { (void)p; }
int tstt_pool_size(const tstt_pool *p) { (void)p; return 1; }
void tstt_pool_run(tstt_pool *p, int ntasks, void (*fn)(void *, int, int), void *arg) {
    (void)p;
    for (int t = 0; t < ntasks; t++) fn(arg, t, 0);
}
void *tstt_caller_begin(void) { return NULL; }
void tstt_caller_end(void *mark) { (void)mark; }
#else
#if defined(_WIN32)
#include "winthreads.h"
#else
#include <pthread.h>
#include <time.h>
#endif
#if defined(__APPLE__)
#include <pthread/qos.h>
#endif
#if defined(__x86_64__) || defined(__i386__)
#include <immintrin.h>
#define CPU_RELAX() _mm_pause()
#elif defined(__aarch64__) || defined(__arm__)
#define CPU_RELAX() __asm__ __volatile__("yield")
#else
#define CPU_RELAX() ((void)0)
#endif
#define LD(p) __atomic_load_n(p, __ATOMIC_ACQUIRE)
#define ST(p, v) __atomic_store_n(p, v, __ATOMIC_RELEASE)
#define RLX_LD(p) __atomic_load_n(p, __ATOMIC_RELAXED)
#define RLX_ST(p, v) __atomic_store_n(p, v, __ATOMIC_RELAXED)
#define ADD(p, v) __atomic_fetch_add(p, v, __ATOMIC_ACQ_REL)
#define SC_ADD(p, v) __atomic_fetch_add(p, v, __ATOMIC_SEQ_CST)
#define SC_LD(p) __atomic_load_n(p, __ATOMIC_SEQ_CST)
#define SC_ST(p, v) __atomic_store_n(p, v, __ATOMIC_SEQ_CST)
/* Longer than the serial code between two jobs (at most 30 us on Apple M4). macOS chooses a better core for a thread
 * only when it wakes up: with 50 us a worker stayed on a slow core and held up every job. */
#if defined(__APPLE__)
#define SPIN_US 20
#else
#define SPIN_US 50
#endif
#define POLLS 64 /* polls between two looks at the clock */
#define LINE 64

/* Fields that different threads write at the same time are on separate cache lines. */
struct tstt_pool {
    int n; /* threads including the caller */
    pthread_t *th;
    pthread_mutex_t mu;
    pthread_cond_t cv;
    char pad0[LINE];
    /* current job; the caller writes it while no task is open */
    void (*fn)(void *, int, int);
    void *arg;
    int ntasks;
    char pad1[LINE];
    uint64_t open; /* job number << 32 | tasks that no thread has taken yet (atomic) */
    char pad2[LINE];
    int done; /* finished tasks of this job (atomic) */
    char pad3[LINE];
    int sleeping; /* workers in (or about to enter) the condition wait (atomic; changed under mu) */
    int stop;
    char pad4[LINE];
};

typedef struct { tstt_pool *p; int id; } wstart_t;

static uint64_t now_us(void) {
#if defined(_WIN32)
    LARGE_INTEGER t, f;
    QueryPerformanceCounter(&t);
    QueryPerformanceFrequency(&f);
    return (uint64_t)(t.QuadPart / f.QuadPart * 1000000 + t.QuadPart % f.QuadPart * 1000000 / f.QuadPart);
#else
    struct timespec t;
    clock_gettime(CLOCK_MONOTONIC, &t);
    return (uint64_t)t.tv_sec * 1000000 + (uint64_t)t.tv_nsec / 1000;
#endif
}

/* The system puts a thread without a mark on slow cores when the process has no window in front. */
static void prefer_fast_cores(void) {
#if defined(__APPLE__)
    pthread_set_qos_class_self_np(QOS_CLASS_USER_INTERACTIVE, 0);
#elif defined(_WIN32)
    THREAD_POWER_THROTTLING_STATE s = {THREAD_POWER_THROTTLING_CURRENT_VERSION,
                                       THREAD_POWER_THROTTLING_EXECUTION_SPEED, 0};
    SetThreadInformation(GetCurrentThread(), ThreadPowerThrottling, &s, sizeof s);
#endif
}

/* The caller takes tasks too, and the workers wait for it. Without this a busy system leaves it behind them. The mark
 * ends with the reading, because the thread belongs to the program. */
void *tstt_caller_begin(void) {
#if defined(__APPLE__)
    return pthread_override_qos_class_start_np(pthread_self(), QOS_CLASS_USER_INTERACTIVE, 0);
#else
    return NULL;
#endif
}

void tstt_caller_end(void *mark) {
#if defined(__APPLE__)
    if (mark) pthread_override_qos_class_end_np((pthread_override_t)mark);
#else
    (void)mark;
#endif
}

/* Runs tasks until all are taken. The exchange fails when the job number has changed, so a late thread never runs a
 * task of an old job, and the job fields it read belong to the task it took. */
static void work(tstt_pool *p, int id) {
    uint64_t w = LD(&p->open);
    int ran = 0;
    while ((uint32_t)w) {
        void (*fn)(void *, int, int) = RLX_LD(&p->fn);
        void *arg = RLX_LD(&p->arg);
        const int n = RLX_LD(&p->ntasks);
        if (!__atomic_compare_exchange_n(&p->open, &w, w - 1, 0, __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) continue;
        fn(arg, n - (int)(uint32_t)w, id);
        ran++;
        w = LD(&p->open);
    }
    if (ran) ADD(&p->done, ran); /* until then the job cannot end, so all tasks above are from one job */
}

/* Waits up to SPIN_US for a job (or for the end of the pool). */
static int spin(const tstt_pool *p) {
    const uint64_t t0 = now_us();
    do
        for (int i = 0; i < POLLS; i++) {
            if ((uint32_t)LD(&p->open) || LD(&p->stop)) return 1;
            CPU_RELAX();
        }
    while (now_us() - t0 < SPIN_US);
    return 0;
}

static void *worker(void *a) {
    tstt_pool *p = ((wstart_t *)a)->p;
    const int id = ((wstart_t *)a)->id;
    free(a);
    prefer_fast_cores();
    while (!LD(&p->stop)) {
        work(p, id);
        if (spin(p)) continue;
        /* Going to sleep. sleeping++ then re-check the job, both sequentially consistent; the caller opens a job then
         * reads sleeping. One of the two sees the other. After a wake-up the worker spins again. */
        pthread_mutex_lock(&p->mu);
        SC_ADD(&p->sleeping, 1);
        if (!(uint32_t)SC_LD(&p->open) && !LD(&p->stop)) pthread_cond_wait(&p->cv, &p->mu);
        SC_ADD(&p->sleeping, -1);
        pthread_mutex_unlock(&p->mu);
    }
    return NULL;
}

tstt_pool *tstt_pool_new(int n) {
    if (n < 2) return NULL;
    if (n > 64) n = 64;
    tstt_pool *p = (tstt_pool *)calloc(1, sizeof *p);
    if (!p) return NULL;
    p->th = (pthread_t *)calloc((size_t)n, sizeof(pthread_t));
    if (!p->th || pthread_mutex_init(&p->mu, NULL) || pthread_cond_init(&p->cv, NULL)) {
        free(p->th);
        free(p);
        return NULL;
    }
    p->n = 1;
    for (int i = 1; i < n; i++) {
        wstart_t *s = (wstart_t *)malloc(sizeof *s);
        if (!s) break;
        s->p = p, s->id = i;
        pthread_attr_t at, *pa = NULL;
#if defined(__wasm__)
        /* WebAssembly has no guard pages: an overflowing thread stack silently overwrites the heap. wasi-libc's
         * default thread stack is small, so give workers 1 MiB, like the main thread (wasm/build.sh). */
        if (!pthread_attr_init(&at)) { pthread_attr_setstacksize(&at, 1 << 20); pa = &at; }
#else
        (void)at;
#endif
        int err = pthread_create(&p->th[i], pa, worker, s);
        if (pa) pthread_attr_destroy(pa);
        if (err) { free(s); break; }
        p->n++;
    }
    if (p->n < 2) { tstt_pool_free(p); return NULL; }
    return p;
}

void tstt_pool_free(tstt_pool *p) {
    if (!p) return;
    pthread_mutex_lock(&p->mu);
    ST(&p->stop, 1);
    pthread_cond_broadcast(&p->cv);
    pthread_mutex_unlock(&p->mu);
    for (int i = 1; i < p->n; i++) pthread_join(p->th[i], NULL);
    pthread_cond_destroy(&p->cv);
    pthread_mutex_destroy(&p->mu);
    free(p->th);
    free(p);
}

int tstt_pool_size(const tstt_pool *p) { return p ? p->n : 1; }

void tstt_pool_run(tstt_pool *p, int ntasks, void (*fn)(void *, int, int), void *arg) {
    if (!p || ntasks <= 1) {
        for (int t = 0; t < ntasks; t++) fn(arg, t, 0);
        return;
    }
    RLX_ST(&p->fn, fn);
    RLX_ST(&p->arg, arg);
    RLX_ST(&p->ntasks, ntasks);
    RLX_ST(&p->done, 0);
    SC_ST(&p->open, ((RLX_LD(&p->open) >> 32) + 1) << 32 | (uint32_t)ntasks); /* publish the job */
    /* Wake sleepers only for tasks that the caller and the spinning workers leave over. */
    const int asleep = SC_LD(&p->sleeping), wake = asleep - (ntasks < p->n ? p->n - ntasks : 0);
    if (wake > 0) {
        pthread_mutex_lock(&p->mu); /* a worker about to sleep holds mu until it waits */
        pthread_mutex_unlock(&p->mu);
        if (wake == asleep) pthread_cond_broadcast(&p->cv);
        else
            for (int i = 0; i < wake; i++) pthread_cond_signal(&p->cv);
    }
    work(p, 0);
    while (LD(&p->done) != ntasks) CPU_RELAX();
}
#endif
