#ifndef TSTT_GIGA_LOOPS_H
#define TSTT_GIGA_LOOPS_H
#include <stddef.h>

/* Float loops of the GigaAM encoder, one table per instruction set. giga_loops.c is compiled once for each.
 * Lengths and widths are multiples of 16.
 *
 * A panel holds 16 rows of n values, transposed to [n][16]. Attention heads are 64 wide. */
typedef struct giga_loops {
    const char *name;
    int group; /* query panels per call of scores */
    /* log-mel rows [t0, t1) of 64 bins: frames of 320 samples, hop 160. dft: [320][384], fb: [161][64] */
    void (*mel)(const float *audio, const float *window, const float *dft, const float *fb, int t0, int t1, float *out);
    /* first convolution, 1 -> 16 channels, for one mel row with `before` (at most 2) readable rows in front of it:
     * out[64][16] = swish_r(b + 3 x 3 taps). w: [9][16] */
    void (*conv1)(const float *mel, int before, const float *w, const float *b, float *out);
    void (*swish_r)(float *x, size_t n);
    void (*swish_l)(float *x, size_t n);
    void (*gate)(float *x, const float *g, size_t n);                              /* x *= sigmoid(g) */
    void (*swish_gate)(float *y, const float *add, const float *g, size_t n);      /* y = swish_r((y + add) * sigmoid(g)) */
    void (*scale_add)(float *y, const float *x, float s, size_t n);                /* y += s * x */
    void (*mul_add)(float *y, const float *w, const float *x, size_t n);           /* y += w * x */
    void (*add_rows)(float *y, const float *x, int rows, size_t ld, size_t n);     /* y += each row of x, in order */
    void (*rope)(float *x, const float *c, const float *s, int heads);             /* rotates one row of heads * 64 */
    void (*rms)(float *out, const float *in, const float *w, size_t n);            /* out = in / rms(in) * w */
    /* h = rms(res + (h - res) / 4) * w, then h * (1 + film[c]) + film[n + c] unless film is NULL */
    void (*layer_out)(float *h, const float *res, const float *w, const float *film, size_t n);
    void (*pack)(const float *x, size_t ld, int rows, int n, float *out); /* at most 16 rows into one panel, the rest is zero */
    /* nq query panels times nk key panels: out[nq][16 * nk][16] */
    void (*scores)(const float *q, int nq, const float *k, int nk, float *out);
    /* softmax over n keys for 16 queries, s[n][16]. Query t starts at key begin[t], which never falls; NULL: 0 */
    void (*softmax)(float *s, int n, const int *begin);
    void (*mix)(const float *a, int n, const float *v, size_t ld, float *out); /* out[16][64] = a[n][16]^T v[n][64] */
    int (*argmax)(const float *x, int n); /* first index of the largest value */
    /* Product of 16 packed rows and 16 packed columns as four sums over k mod 4, out[4][16][16]. NULL: use the plain
     * f32 kernel, which has the same order of additions. */
    void (*product4)(const float *x, const float *w, int K, float *out);
} giga_loops;

const giga_loops *tstt_pick_giga_loops(int flags); /* flags = TSTT_FLAG_* from tstt.h */
int tstt_giga_loop_tables(const giga_loops **out, int cap); /* all tables this CPU can run (tests) */
#endif
