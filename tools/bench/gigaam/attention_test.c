/* Compare the stream mask with an explicit row-by-row attention reference.
 * Use zero queries for uniform weights over the valid values. */
#include "model.c"

int main(void) {
    enum { W = 2 * GIGA_HD, T = 16, N = GIGA_LEFT + T };
    static float query[T * 2 * W], key[N * W], value[N * W], gate[T * 3 * W];
    static float out[T * W], score[2 * N];
    giga_layer_t layer = {.heads = 2};
    for (int s = 0; s < N; s++)
        for (int i = 0; i < W; i++)
            value[s * W + i] = (float)((s * 73 + i * 31) % 97 - 48);
    int cases = 0;
    for (int ds = 1; ds <= 2; ds++)
        for (int chunk = 4; chunk <= T; chunk *= 2)
            for (int np = 0; np <= GIGA_LEFT / ds; np++)
                for (int valid = 1; valid <= chunk / ds; valid++) {
                    giga_sattjob_t job = {&layer, query, key, value, gate, out, score, chunk / ds, np, valid, ds};
                    for (int h = 0; h < layer.heads; h++) giga_satt_head(&job, h, h);
                    for (int t = 0; t < job.T; t++) {
                        float sum[W] = {0};
                        int count = 0;
                        for (int s = 0; s < np + job.T; s++) {
                            if (s < np ? (np - s + t) * ds > GIGA_LEFT : s - np >= valid) continue;
                            for (int i = 0; i < W; i++) sum[i] += value[s * W + i];
                            count++;
                        }
                        for (int i = 0; i < W; i++) {
                            const float expected = giga_sig(0.f) * sum[i] / count;
                            if (!(fabsf(out[t * W + i] - expected) < 1e-4f)) {
                                fprintf(stderr, "ds=%d chunk=%d history=%d valid=%d row=%d col=%d\n", ds, chunk, np, valid, t, i);
                                return 1;
                            }
                        }
                    }
                    cases++;
                }
    printf("%d attention masks passed\n", cases);
    return 0;
}
