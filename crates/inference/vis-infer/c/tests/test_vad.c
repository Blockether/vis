/* VAD check and benchmark.
 *
 *   test_vad MODEL.vvad [WAV REF.prob]...
 *
 * 1. Robustness: bad arguments, NaN input and a too small output buffer are refused; truncated and mutated images
 *    fail to load or load cleanly (run it under ASan + UBSan).
 * 2. For each WAV: probabilities fed in random pieces equal the ones fed at once, bit for bit. With a reference
 *    (float32 probabilities of the PyTorch model) it prints the largest difference and the decision agreement at 0.5.
 * Exit status 1 when a check fails. */
#define _POSIX_C_SOURCE 200809L
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include "../src/tstt.h"

static int failures = 0;
#define CHECK(c, what) do { if (!(c)) { fprintf(stderr, "FAIL: %s\n", what); failures++; } } while (0)

static double now(void) { struct timespec t; clock_gettime(CLOCK_MONOTONIC, &t); return t.tv_sec + t.tv_nsec * 1e-9; }

static void *alloc64(size_t n) {
    void *p = NULL;
    return posix_memalign(&p, 64, n ? n : 64) ? NULL : p;
}

static uint8_t *read_file(const char *path, size_t *n) {
    FILE *f = fopen(path, "rb");
    if (!f) return NULL;
    fseek(f, 0, SEEK_END);
    const long e = ftell(f);
    fseek(f, 0, SEEK_SET);
    uint8_t *raw = (uint8_t *)alloc64(((size_t)e + 63) & ~(size_t)63);
    if (raw && fread(raw, 1, (size_t)e, f) != (size_t)e) { free(raw); raw = NULL; }
    fclose(f);
    *n = (size_t)e;
    return raw;
}

/* All probabilities of pcm, fed at once (pieces == 0), in seeded random pieces of 1..2000 samples (1), or in
 * 20 ms pieces as a microphone delivers them (2). */
static float *run(tstt_vad_stream *s, const float *pcm, int n, int pieces, int *frames) {
    tstt_vad_stream_reset(s);
    const long cap = tstt_vad_frames(s, n);
    float *p = (float *)malloc(sizeof(float) * (size_t)(cap + 1));
    int done = 0, pos = 0;
    uint32_t r = 12345;
    while (pos < n) {
        int k = n - pos;
        if (pieces == 2) k = k < 320 ? k : 320;
        else if (pieces) {
            r = r * 1103515245u + 12345u;
            k = (int)(1 + (r >> 8) % 2000);
            if (k > n - pos) k = n - pos;
        }
        const int got = tstt_vad_feed(s, pcm + pos, k, p + done, (int)(cap - done));
        CHECK(got >= 0, "feed");
        if (got < 0) break;
        done += got;
        pos += k;
    }
    *frames = done;
    return p;
}


static void robustness(const uint8_t *img, size_t size) {
    tstt_vad *v = tstt_vad_load_from_memory(img, size);
    CHECK(v != NULL, "model loads");
    if (!v) return;
    tstt_vad_stream *s = tstt_vad_stream_new(v);
    float pcm[800] = {0}, p[8];
    CHECK(tstt_vad_feed(NULL, pcm, 400, p, 8) == -1, "NULL stream");
    CHECK(tstt_vad_feed(s, pcm, 800, p, 1) == -1, "small cap is refused");
    CHECK(tstt_vad_frames(s, 0) == 0, "nothing was taken");
    pcm[3] = NAN;
    CHECK(tstt_vad_feed(s, pcm, 800, p, 8) == -1, "NaN is refused");
    pcm[3] = 0;
    CHECK(tstt_vad_feed(s, pcm, 399, p, 0) == 0, "399 samples: no frame");
    CHECK(tstt_vad_feed(s, pcm, 1, p, 1) == 1, "400 samples: one frame");
    CHECK(tstt_vad_feed(s, NULL, 0, NULL, 0) == 0, "empty feed");
    tstt_vad_stream_free(s);
    tstt_vad_free(v);
    uint8_t *m = (uint8_t *)alloc64((size + 63) & ~(size_t)63);
    for (size_t cut = 0; cut < size; cut += cut < 4096 ? 7 : 4093) { /* truncated images: exact-size copies */
        uint8_t *t = (uint8_t *)alloc64((cut + 64) & ~(size_t)63);
        memcpy(t, img, cut);
        tstt_vad *x = tstt_vad_load_from_memory(t, cut);
        CHECK(x == NULL, "truncated image is refused");
        tstt_vad_free(x);
        free(t);
    }
    uint32_t r = 99;
    for (int i = 0; i < 3000; i++) { /* header and directory mutations: refused, or a clean load and run */
        memcpy(m, img, size);
        r = r * 1103515245u + 12345u;
        const size_t at = (r >> 4) % (76 + 128 * 41 < size ? 76 + 128 * 41 : size);
        r = r * 1103515245u + 12345u;
        m[at] ^= (uint8_t)(1u << (r >> 28 & 7));
        tstt_vad *x = tstt_vad_load_from_memory(m, size);
        if (x) {
            tstt_vad_stream *xs = tstt_vad_stream_new(x);
            float q[8];
            (void)tstt_vad_feed(xs, pcm, 800, q, 8);
            tstt_vad_stream_free(xs);
        }
        tstt_vad_free(x);
    }
    free(m);
}

int main(int argc, char **argv) {
    if (argc < 2 || argc % 2) { fprintf(stderr, "usage: test_vad MODEL.vvad [WAV REF.prob]...\n"); return 2; }
    size_t size = 0;
    uint8_t *img = read_file(argv[1], &size);
    if (!img) { fprintf(stderr, "cannot read %s\n", argv[1]); return 2; }
    robustness(img, size);
    tstt_vad *v = tstt_vad_load_from_memory(img, size);
    if (!v) return 1;
    printf("%s, %zu bytes\n", tstt_vad_info(v), size);
    tstt_vad_stream *s = tstt_vad_stream_new(v);
    double audio = 0, spent = 0, live = 0;
    for (int a = 2; a + 1 < argc; a += 2) {
        float *pcm = NULL;
        int n = 0, nf = 0, nf2 = 0;
        if (tstt_read_wav(argv[a], &pcm, &n)) { fprintf(stderr, "cannot read %s\n", argv[a]); failures++; continue; }
        const double t0 = now();
        float *p = run(s, pcm, n, 0, &nf);
        const double dt = now() - t0;
        float *q = run(s, pcm, n, 1, &nf2);
        CHECK(nf == nf2 && !memcmp(p, q, sizeof(float) * (size_t)nf), "pieces equal one feed");
        free(q);
        const double t1 = now();
        q = run(s, pcm, n, 2, &nf2);
        live += now() - t1;
        CHECK(nf == nf2 && !memcmp(p, q, sizeof(float) * (size_t)nf), "20 ms pieces equal one feed");
        size_t rb = 0;
        float *ref = (float *)read_file(argv[a + 1], &rb);
        const int nr = ref ? (int)(rb / 4) : 0;
        double maxd = 0;
        int agree = 0;
        for (int i = 0; i < nf && i < nr; i++) {
            const double d = fabs((double)p[i] - ref[i]);
            if (d > maxd) maxd = d;
            agree += (p[i] >= 0.5f) == (ref[i] >= 0.5f);
        }
        CHECK(nr == nf, "frame count matches the reference");
        printf("%-42s %6.2f s  %5d frames  max|d| %.4f  agree %6.2f%%  %.1f us/frame\n", argv[a], n / 16000.0, nf, maxd,
               nf ? 100.0 * agree / nf : 0, nf ? 1e6 * dt / nf : 0);
        audio += n / 16000.0;
        spent += dt;
        free(ref); free(p); free(q); free(pcm);
    }
    if (audio > 0)
        printf("total %.1f s audio: one feed %.2f ms (%.0fx real time), 20 ms feeds %.2f ms (%.1f us per 20 ms), one thread\n",
               audio, spent * 1e3, audio / spent, live * 1e3, 1e6 * live / (audio * 50));
    tstt_vad_stream_free(s);
    tstt_vad_free(v);
    free(img);
    if (failures) fprintf(stderr, "%d failures\n", failures);
    return failures ? 1 : 0;
}

