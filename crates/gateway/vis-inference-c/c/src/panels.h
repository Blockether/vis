#ifndef TSTT_PANELS_H
#define TSTT_PANELS_H
#include <stddef.h>
#include <stdint.h>

/* Exact products of int8 matrices in packed panels, one table per instruction set.
 *
 * out[r * ldo + 16 * p + c] = sum over k of x[r][k] * w[16 * p + c][k], an exact int32.
 * All input bytes lie in [-127, 127] (never -128). K is a multiple of 16, at most TSTT_PANEL_MAX_K.
 * The packed formats are private to a table: only its own functions read them. */
#define TSTT_PANEL_MAX_K 4096
typedef struct tstt_panels {
    const char *name;
    int mr;       /* rows of one activation panel */
    int min_rows; /* fewer rows do not pay for the packing */
    int wait; /* columns whose sums wait before they are scaled */
    size_t (*x_bytes)(int K); /* size of one packed activation panel, a multiple of 64 */
    size_t (*w_bytes)(int K); /* size of one packed weight panel (16 rows of W), a multiple of 64 */
    /* rows <= mr rows of x (row stride K) into one panel; missing rows count as zero */
    void (*pack_x)(const int8_t *x, int rows, int K, void *out);
    /* 16 * npan rows of W (row stride K) into npan panels */
    void (*pack_w)(const int8_t *w, int npan, int K, void *out);
    /* rows from consecutive activation panels against npan weight panels. Writes exactly rows x (16 * npan) sums.
     * The panels are 64-byte aligned. */
    void (*product)(const void *xp, int rows, const void *wp, int npan, int K, int32_t *out, int ldo);
    /* y[i] = bias[i] + (sum[i] * s[i]) * xs for n outputs, a multiple of 16, with the operations of the plain kernels */
    void (*finish)(const int32_t *sum, int n, const float *s, const float *bias, float xs, float *y);
} tstt_panels;

/* The table for this CPU, or NULL when the plain kernels are as fast. flags = TSTT_FLAG_* from tstt.h */
const tstt_panels *tstt_pick_panels(int flags);
int tstt_panel_tables(const tstt_panels **out, int cap); /* all tables this CPU can run (tests) */
#endif
