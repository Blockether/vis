/* tstt_panels.finish for the instruction set of the including file. */
#include "simd.h"
static void panel_finish(const int32_t *sum, int n, const float *s, const float *bias, float xs, float *y) {
    for (int i = 0; i < n; i += 4) {
        const vf t = vf_mul(vi_to_vf(vi_load(sum + i)), vf_load(s + i));
        vf_store(y + i, vf_fma_s(bias ? vf_load(bias + i) : vf_zero(), t, xs));
    }
}
