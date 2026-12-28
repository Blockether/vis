// Windowed-sinc resampling. Each output is the same sum, in the same order, as the plain formula, so the bits do not
// depend on the compiler or the CPU. The weights depend only on the fraction of the input position, which repeats for
// the usual sample rates, so sin and cos run once for each fraction and not once for each tap.
#include <math.h>
#include <stddef.h>
#include <stdint.h>
#include <string.h>

// A fused multiply and add rounds once and would change the bits.
#pragma STDC FP_CONTRACT OFF

#define PI 3.14159265358979323846264338327950288
#define MAX_SLOTS 1024
// Slots tried for one fraction. A rate such as 44.1 kHz has 160 of them at once.
#define PROBES 8
// Outputs summed side by side. One sum is a chain of additions, several chains fill the pipeline.
#define LANES 8
// The bits of a NaN, which no fraction has.
#define EMPTY UINT64_MAX

typedef double pair __attribute__((vector_size(16)));

typedef struct {
    const float *x;
    const double *sinc, *window;
    size_t taps;
} lane;

// Weights of the taps `-reach..=reach` around an input position with this fraction.
static void weights(double *sinc, double *window, ptrdiff_t reach, double frac, double cutoff, double width) {
    for (ptrdiff_t k = -reach; k <= reach; k++) {
        const double d = (double)k - frac;
        const double x = PI * cutoff * d;
        sinc[k + reach] = x == 0.0 ? 1.0 : sin(x) / x;
        window[k + reach] = 0.5 + 0.5 * cos(PI * d / width);
    }
}

static double tail(const lane *l, size_t from, double cutoff, double sum) {
    for (size_t i = from; i < l->taps; i++) sum += (double)l->x[i] * cutoff * l->sinc[i] * l->window[i];
    return sum;
}

static void sum_lanes(const lane *l, int lanes, double cutoff, float *out) {
    if (lanes < LANES) {
        for (int n = 0; n < lanes; n++) out[n] = (float)tail(&l[n], 0, cutoff, -0.0);
        return;
    }
    size_t common = l[0].taps;
    for (int n = 1; n < LANES; n++) common = l[n].taps < common ? l[n].taps : common;
    pair sum[LANES / 2];
    for (int n = 0; n < LANES / 2; n++) sum[n] = (pair){-0.0, -0.0};
    for (size_t i = 0; i < common; i++) {
        for (int n = 0; n < LANES / 2; n++) {
            const lane *a = &l[2 * n], *b = &l[2 * n + 1];
            const pair x = {a->x[i], b->x[i]};
            const pair sinc = {a->sinc[i], b->sinc[i]};
            const pair window = {a->window[i], b->window[i]};
            sum[n] += x * cutoff * sinc * window;
        }
    }
    for (int n = 0; n < LANES; n++) out[n] = (float)tail(&l[n], common, cutoff, sum[n / 2][n % 2]);
}

// Room for the output samples from index `first` whose position in the input is before `limit`.
size_t tstt_resample_room(size_t first, double ratio, double limit) {
    if (!((double)first / ratio < limit)) return 0;
    return (size_t)ceil(limit * ratio) + 2 - first;
}

// Weight sets for `cap` outputs: a power of two, and no more than the usual rates have fractions.
static size_t slots_for(size_t cap) {
    size_t slots = 1;
    while (slots < cap && slots < MAX_SLOTS) slots *= 2;
    return slots;
}

// A tap is at most `width + 1` from its position.
static size_t reach_for(double width) { return (size_t)ceil(width) + 2; }

// Values in the scratch table of `tstt_resample`.
size_t tstt_resample_table(double width, size_t cap) { return slots_for(cap) * 2 * (2 * reach_for(width) + 1); }

// Writes the output samples from index `first` whose position in the input is before `limit`, at most `cap`, and
// returns their count. `in` holds the input samples `base..base + n`.
size_t tstt_resample(const float *in, size_t n, size_t base, size_t first, double ratio, double cutoff, double width,
                     double limit, double *table, float *out, size_t cap) {
    const size_t slots = slots_for(cap), reach = reach_for(width);
    uint64_t key[MAX_SLOTS];
    size_t claimed[MAX_SLOTS];
    memset(key, 0xff, slots * sizeof *key);
    memset(claimed, 0, slots * sizeof *claimed);
    const size_t size = 2 * reach + 1, end = base + n;
    unsigned shift = 64;
    for (size_t s = slots; s > 1; s >>= 1) shift--;
    size_t done = 0, batch = 1;
    lane l[LANES];
    int more = 1;
    while (more) {
        int lanes = 0;
        while (lanes < LANES) {
            const double t = (double)(first + done + lanes) / ratio;
            if (done + lanes >= cap || !(t < limit)) {
                more = 0;
                break;
            }
            const double whole = floor(t), frac = t - whole;
            uint64_t bits;
            memcpy(&bits, &frac, sizeof bits);
            const size_t home = slots > 1 ? (size_t)((bits * UINT64_C(0x9e3779b97f4a7c15)) >> shift) : 0;
            size_t slot = home;
            for (int probe = 1; probe < PROBES && key[slot] != bits && key[slot] != EMPTY; probe++)
                slot = (home + (size_t)probe) & (slots - 1);
            if (key[slot] != bits && key[slot] != EMPTY) slot = home;
            double *sinc = table + slot * 2 * size, *window = sinc + size;
            if (key[slot] != bits) {
                if (claimed[slot] == batch) break; // an earlier lane still reads this slot
                weights(sinc, window, (ptrdiff_t)reach, frac, cutoff, width);
                key[slot] = bits;
            }
            claimed[slot] = batch;
            const double from = ceil(t - width);
            size_t lo = from > 0.0 ? (size_t)from : 0;
            size_t hi = (size_t)(t + width) + 1;
            lo = lo > base ? lo : base;
            hi = hi < end ? hi : end;
            lane *o = &l[lanes++];
            *o = (lane){in, sinc, window, 0};
            if (lo < hi) {
                const ptrdiff_t k = (ptrdiff_t)lo - (ptrdiff_t)whole + (ptrdiff_t)reach;
                *o = (lane){in + (lo - base), sinc + k, window + k, hi - lo};
            }
        }
        sum_lanes(l, lanes, cutoff, out + done);
        done += (size_t)lanes;
        batch++;
    }
    return done;
}
